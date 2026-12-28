;;;; The heap, and lists on it.
;;;;
;;;; A block has no header: its size is known from its type wherever it is
;;;; taken and given back. There is a list of free blocks for each size,
;;;; threaded through the blocks, and a pointer that moves up through the
;;;; memory after the program when a list is empty.
;;;;
;;;; The routines here work in V0, V1, VC, VD, VE and VF, and leave V2 to VB
;;;; alone, since those hold variables.
(in-package #:xo-lisp)

(defun owned-type-p (type)
  "Whether a value of TYPE is a block on the heap, which something owns."
  (let ((type (prune type)))
    (and (consp type)
         (or (member (first type) '(:list :struct :array))
             ;; A closure, which a place that is wide holds.
             (wide-type-p type))
         t)))

;;; --- Reaching memory through a pointer ----------------------------------

(define-routine "%POINT" ()
  ;; I := V0:V1. The address stays in the instruction, and %REPOINT puts I
  ;; back there without it being given again.
  %point
  (ld i %point-address)
  (save v0 v1)
  %repoint
  (bytes #xF0 #x00)
  %point-address
  (bytes 0 0)
  (ret))

(define-routine "%POINT-CELL" (:needs ("%POINT" "%STOP"))
  ;; I := V0:V1, which is a cell of a list: if it is the empty list the
  ;; program stops, since there is nothing there to read as a number, or
  ;; to write.
  %point-cell
  (ld vc v0)
  (or vc v1)
  (sne vc 0)
  (jp %no-element)
  (jp %point))

(define-routine "%POINT-STRUCT" (:needs ("%POINT" "%STOP"))
  ;; I := V0:V1, which is a structure: if it is NIL the program stops,
  ;; since there is no field there to read or to write.
  %point-struct
  (ld vc v0)
  (or vc v1)
  (sne vc 0)
  (jp %no-structure)
  (jp %point))

(define-routine "%POINT-DE" ()
  ;; I := VD:VE.
  %point-de
  (ld i %point-de-address)
  (save vd ve)
  (bytes #xF0 #x00)
  %point-de-address
  (bytes 0 0)
  (ret))

(define-routine "%HEAP-P" ()
  ;; VF := 1 if V0:V1 points into the heap, and 0 if it is NIL or points
  ;; at a constant in the ROM. Changes VC.
  %heap-p
  (ld vc (:high %heap-start))
  (se v0 vc)
  (jp %heap-p-high)
  (ld vc (:low %heap-start))
  (subn vc v1)
  (ret)
  %heap-p-high
  (subn vc v0)
  (ret))

;;; --- Where a program stops ----------------------------------------------
;;;
;;; A program that can't go on stops in one place, which says why. VB is
;;; why: 1 for no memory left, 2 for an index outside its array, 3 for a
;;; division by nought, 4 for a number too big or too small for its type,
;;; 5 for the first of an empty list where a number was wanted, or a
;;; write to the empty list, 6 for NIL where a number is used, 7 for NIL
;;; where a field of a structure is read or written. VD:VE is the number
;;; that goes with it: how many bytes were wanted, the index, or what was
;;; to be divided.
;;; Both are drawn, the reason first, and the machine is left going round
;;; at %HALTED with the registers as they are, for whoever looks.

(define-routine "%STOP" ()
  %divide-by-nought-8
  (ld v1 v0)
  (ld v0 0)
  %divide-by-nought
  (ld vd v0)
  (ld ve v1)
  (ld vb 3)
  (jp %stop)
  %out-of-bounds-8
  (ld vd 0)
  %out-of-bounds
  (ld vb 2)
  (jp %stop)
  %no-element
  (ld vb 5)
  (jp %no-number-with-it)
  %no-number
  (ld vb 6)
  (jp %no-number-with-it)
  %no-structure
  (ld vb 7)
  (jp %no-number-with-it)
  %overflow
  (ld vb 4)
  %no-number-with-it
  (ld vd 0)
  (ld ve 0)
  (jp %stop)
  %out-of-memory
  (ld vb 1)
  %stop
  (cls)
  (ld v0 0)
  (ld v1 0)
  (ld f vb)
  (drw v0 v1 5)
  (add v0 10)
  (ld vc vd)
  (shr vc vc) (shr vc vc) (shr vc vc) (shr vc vc)
  (ld f vc)
  (drw v0 v1 5)
  (add v0 5)
  (ld vc 15)
  (and vc vd)
  (ld f vc)
  (drw v0 v1 5)
  (add v0 5)
  (ld vc ve)
  (shr vc vc) (shr vc vc) (shr vc vc) (shr vc vc)
  (ld f vc)
  (drw v0 v1 5)
  (add v0 5)
  (ld vc 15)
  (and vc ve)
  (ld f vc)
  (drw v0 v1 5)
  %halted
  (jp %halted))

(define-routine "%BUMP" (:needs ("%STOP"))
  ;; Take VD:VE bytes from the pointer that moves up: the block into V0:V1.
  ;; If there is no room, stop, and show how many bytes were wanted.
  %bump
  (ld i %heap-top)
  (ld v1 [i])
  (ld i #.+bumped-block+)
  (ld [i] v1)
  (add v1 ve)
  (add v0 vf)
  (se vf 0)
  (jp %out-of-memory)
  (add v0 vd)
  (se vf 0)
  (jp %out-of-memory)
  (ld i %heap-top)
  (ld [i] v1)
  (ld i #.+bumped-block+)
  (ld v1 [i])
  (ret)
  %heap-top
  (bytes (:high %heap-start) (:low %heap-start)))

(defun call-entry (routine label)
  "Call LABEL, which is a way into ROUTINE."
  (use-routine routine)
  (pushnew routine (fn-uses *fn*) :test #'string=)
  (emit 'call label))

(defun label (control &rest arguments)
  (intern (apply #'format nil control arguments) '#:xo-lisp))

;;; --- Blocks of each size ------------------------------------------------

(defun head-routine (size)
  "The two bytes that hold the first free block of SIZE bytes."
  (ensure-routine (format nil "%HEAD-~D" size) 0 '()
                  (list (label "%HEAD-~D" size) '(bytes 0 0))))

(defun alloc-routine (size)
  "The routine that gives a block of SIZE bytes, in V0:V1."
  (let ((head (label "%HEAD-~D" size))
        (new (label "%ALLOC-~D-NEW" size)))
    (ensure-routine
     (format nil "%ALLOC-~D" size) 2 (list "%POINT" "%BUMP" (head-routine size))
     `(,(label "%ALLOC-~D" size)
       (ld i ,head)
       (ld v1 [i])
       (ld vc v0)
       (or vc v1)
       (sne vc 0)
       (jp ,new)
       ;; Take the first of the list, which holds the address of the next.
       (call %point)
       (ld vd v0)
       (ld ve v1)
       (ld v1 [i])
       (ld i ,head)
       (ld [i] v1)
       (ld v0 vd)
       (ld v1 ve)
       (ret)
       ,new
       (ld vd ,(byte-of size :high))
       (ld ve ,(byte-of size :low))
       (jp %bump)))))

(defun give-back (size)
  "The forms that put the block at VD:VE first in the list for SIZE."
  (let ((head (label "%HEAD-~D" size)))
    `((ld i ,head)
      (ld v1 [i])
      (call %point-de)
      (ld [i] v1)
      (ld i ,head)
      (save vd ve))))

(defun free-block-routine (size)
  "The routine that gives back the block of SIZE bytes at V0:V1."
  (ensure-routine
   (format nil "%FREE-BLOCK-~D" size) 2 (list "%POINT-DE" (head-routine size))
   `(,(label "%FREE-BLOCK-~D" size)
     (ld vd v0)
     (ld ve v1)
     ,@(give-back size)
     (ret))))

;;; --- Freeing a value and all it owns ------------------------------------

(defvar *freeing* '() "The types whose freeing is being written.")

(defun free-routine (type)
  "The routine that frees the value of TYPE at V0:V1 and all that it owns.
It does nothing for NIL, or for a constant in the ROM."
  (let* ((type (resolve type))
         (key (list :free type))
         (table (program-routines *program*)))
    (or (gethash key table)
        (progn
          (when (member type *freeing* :test #'equal)
            (refuse 'not-built nil
                    "A value of the type ~A can own another of the same type, ~
                     and freeing such a type is not built yet."
                    (type-words type)))
          (let* ((*freeing* (cons type *freeing*))
                 (name (format nil "%FREE-~D" (incf (program-labels *program*)))))
            (multiple-value-bind (depth needs forms) (free-forms type name)
              (ensure-routine name depth needs forms))
            (setf (gethash key table) name))))))

(defgeneric free-forms-of (kind type name)
  (:documentation "The depth, the routines needed and the forms of the
routine called NAME that frees a value of TYPE, whose first word is KIND."))

(defun free-forms (type name) (free-forms-of (first type) type name))

(defun only-on-heap ()
  "How a routine that frees begins: with nothing to do for a pointer that
is not into the heap, which is NIL, or something in the ROM."
  '((call %heap-p)
    (sne vf 0)
    (ret)))

(defmethod free-forms-of ((kind (eql :list)) type name)
  (let* ((element (second type))
         (inner (and (owned-type-p element) (free-routine element)))
         (loop (label "~A-LOOP" name))
         (cell (label "~A-CELL" name))
         (next (label "~A-NEXT" name)))
    (values
     (+ 1 (if inner (routine-depth inner) 1))
     (append (list "%HEAP-P" "%POINT" "%POINT-DE" (head-routine 4))
             (and inner (list inner)))
     `(,(label "~A" name)
       ,loop
       ,@(only-on-heap)
       (call %point)
       ,@(when inner
           ;; Free what the car owns, keeping the cell meanwhile.
           `((ld i ,cell)
             (ld [i] v1)
             (call %repoint)
             (ld v1 [i])
             (call ,(routine-label inner))
             (ld i ,cell)
             (ld v1 [i])
             (call %point)))
       (ld vd v0)
       (ld ve v1)
       (ld vf 2)
       (add i vf)
       (ld v1 [i])
       (ld i ,next)
       (ld [i] v1)
       ,@(give-back 4)
       (ld i ,next)
       (ld v1 [i])
       (jp ,loop)
       ,cell
       (bytes 0 0)
       ,next
       (bytes 0 0)))))

(defun gen-release (node)
  (let ((var (release-var node)))
    (load-var var)
    (call-routine (free-routine (var-type var)))))

(defun clear-var (var)
  "Make VAR NIL, leaving V0 and V1 as they are."
  (let ((registers (var-registers var)))
    (cond (registers (dolist (register registers) (emit 'ld (v register) 0)))
          (t (emit 'ld (v +vd+) 0)
             (emit 'ld (v +ve+) 0)
             (emit 'ld 'i (var-address var))
             (emit 'save (v +vd+) (v +ve+))))))

;;; --- Cons cells ---------------------------------------------------------
;;;
;;; Four bytes: the car, then the cdr, each of 16 bits. A number of 8 bits
;;; is in the second byte of its slot.

(defun point () (call-routine "%POINT"))
(defun point-cell () (call-routine "%POINT-CELL"))
(defun point-struct () (call-routine "%POINT-STRUCT"))

(defun skip-if-nil (label)
  "Go to LABEL if V0:V1 is NIL, which it then is still."
  (emit 'ld (v +vc+) (v 0))
  (emit 'or (v +vc+) (v 1))
  (emit 'sne (v +vc+) 0)
  (emit 'jp label))
(defun repoint () (call-entry "%POINT" '%repoint))

(defun offset-i (offset)
  (unless (zerop offset)
    (emit 'ld 'vf offset)
    (emit 'add 'i 'vf)))

(defun load-slot (size)
  "The slot at I, into V0 or V0:V1."
  (emit 'ld (v 1) '[i])
  (when (= size 1) (emit 'ld (v 0) (v 1))))

(defun store-slot (node offset)
  "Put the simple NODE in the slot at OFFSET from where %POINT last pointed."
  (let ((registers (cond ((= 2 (node-size node)) (fetch node 2))
                         (t (if (zerop (node-size node))
                                (emit 'ld (v +ve+) 0)
                                (fetch node 1 :copy t))
                            (emit 'ld (v +vd+) 0)
                            (list +vd+ +ve+)))))
    (repoint)
    (offset-i offset)
    (emit 'save (v (first registers)) (v (second registers)))))

(defun gen-cons (node)
  (destructuring-bind (car cdr) (primitive-arguments node)
    (call-routine (alloc-routine 4))
    (point)
    (store-slot car 0)
    (store-slot cdr 2)
    (emit 'ld 'i '%point-address)
    (emit 'ld (v 1) '[i])))

;;; The empty list has no cells. Its CAR and its CDR are NIL, as Common
;;; Lisp has them, and nothing is read. Where the CAR is a number, NIL is
;;; not one: a test of it is false, and anything else that wants it stops
;;; the program, as using NIL for a number is an error there. Writing to
;;; the empty list stops the program too.

(defun number-node-p (node) (integer-type-p (resolve (node-type node))))

(defun gen-slot-reader (offset)
  (lambda (node)
    (gen (first (primitive-arguments node)))
    (cond ((number-node-p node)
           (point-cell)
           (offset-i offset)
           (load-slot (node-size node)))
          (t (let ((end (make-label)))
               (skip-if-nil end)
               (point)
               (offset-i offset)
               (load-slot (node-size node))
               (emit-label end))))))

(defun test-car (node label sense)
  "The tester of CAR: a number is there to be had unless the list is empty."
  (cond ((number-node-p node)
         (gen (first (primitive-arguments node)))
         (emit 'or (v 0) (v 1))
         (emit (if sense 'se 'sne) (v 0) 0)
         (emit 'jp label))
        (t (gen-test-value node label sense))))

(defun gen-slot-writer (offset)
  (lambda (node)
    (destructuring-bind (cell value) (primitive-arguments node)
      (when (owned-type-p (node-type value))
        ;; What was there is owned by the cell, and goes.
        (gen cell)
        (point-cell)
        (offset-i offset)
        (emit 'ld (v 1) '[i])
        (call-routine (free-routine (node-type value))))
      (gen cell)
      (point-cell)
      (store-slot value offset))))

(defun gen-pop (node &optional (wanted :value) label sense)
  "Take the first off the list in the variable. WANTED is :VALUE; :MAYBE,
for a number or NIL; :EFFECT, if what was first is not wanted; or :TEST, to go to LABEL if it is true,
when SENSE, or if it is false, when not. An empty list is left as it is,
and what it gives is NIL."
  (let ((var (reference-var (first (primitive-arguments node))))
        (kept +popped-cell+)
        (end (make-label)))
    (load-var var)
    (cond ((eq wanted :test)
           (emit 'ld (v +vc+) (v 0))
           (emit 'or (v +vc+) (v 1))
           (emit 'sne (v +vc+) 0)
           (emit 'jp (if sense end label))
           (point))
          ((and (eq wanted :value) (number-node-p node))
           (point-cell))
          (t (skip-if-nil end)
             (point)))
    (offset-i 2)
    (emit 'ld (v 1) '[i])
    (store-var var)
    (repoint)
    (emit 'ld (v 1) '[i])
    (emit 'ld 'i kept)
    (emit 'ld '[i] (v 1))
    (emit 'ld 'i '%point-address)
    (emit 'ld (v 1) '[i])
    (call-routine "%HEAP-P")
    (emit 'se 'vf 0)
    (call-routine (free-block-routine 4))
    (ecase wanted
      (:value (emit 'ld 'i kept)
       (load-slot (node-size node)))
      (:maybe (emit 'ld 'i kept)
       (emit 'ld (v 1) '[i])
       (emit 'ld (v 0) 1))
      (:effect)
      (:test (when sense (emit 'jp label))))
    (emit-label end)))

(defun test-pop (node label sense)
  (cond ((number-node-p node) (gen-pop node :test label sense))
        (t (gen-test-value node label sense))))

(defun list-of (node)
  "The type of the elements of NODE, which is made a list."
  (let ((element (make-tvar)))
    (unify (list :list element) (node-type node) (node-form node))
    element))

(define-primitive "CONS" (2)
  :typer (lambda (node)
           (destructuring-bind (car cdr) (primitive-arguments node)
             (unify (list-of cdr) (node-type car) (node-form car))
             (setf (node-type node) (node-type cdr))))
  :generator #'gen-cons
  :hold-all-p t
  :takes '(:take)
  :gives :fresh
  :pure-p t)

(define-primitive "CAR" (1)
  :typer (lambda (node)
           (setf (node-type node) (list-of (first (primitive-arguments node)))))
  :generator (gen-slot-reader 0)
  :tester #'test-car
  :gives :borrow
  :pure-p t)

;;; The CAR of a cell that is known to be one, as DOLIST's is: nothing is
;;; looked at, and what it gives is a number always.
(define-primitive "%FIRST" (1)
  :typer (lambda (node)
           (setf (node-type node) (list-of (first (primitive-arguments node)))))
  :generator (lambda (node)
               (gen (first (primitive-arguments node)))
               (point)
               (load-slot (node-size node)))
  :gives :borrow
  :pure-p t)

(define-primitive "CDR" (1)
  :typer (lambda (node)
           (list-of (first (primitive-arguments node)))
           (setf (node-type node) (node-type (first (primitive-arguments node)))))
  :generator (gen-slot-reader 2)
  :gives :borrow
  :pure-p t)

(define-primitive "%SET-CAR" (2)
  :typer (lambda (node)
           (destructuring-bind (cell value) (primitive-arguments node)
             (unify (list-of cell) (node-type value) (node-form value))
             (setf (node-type node) :void)))
  :generator (gen-slot-writer 0)
  :hold-all-p t
  :takes '(:mutate :take))

(define-primitive "%SET-CDR" (2)
  :typer (lambda (node)
           (destructuring-bind (cell value) (primitive-arguments node)
             (list-of cell)
             (unify (node-type cell) (node-type value) (node-form value))
             (setf (node-type node) :void)))
  :generator (gen-slot-writer 2)
  :hold-all-p t
  :takes '(:mutate :take))

(define-primitive "%POP" (1)
  :typer (lambda (node)
           (let ((place (first (primitive-arguments node))))
             (unless (reference-p place)
               (refuse 'malformed-form (node-form node)
                       "POP takes a variable that holds a list."))
             (setf (var-assigned-p (reference-var place)) t)
             (setf (node-type node) (list-of place))))
  :generator #'gen-pop
  :tester #'test-pop
  :takes '(:pop)
  :gives :fresh)

(define-setter car (cell) (value) `(%set-car ,cell ,value))
(define-setter cdr (cell) (value) `(%set-cdr ,cell ,value))

(define-function-macro list (&rest items)
  (if items `(cons ,(first items) (list ,@(rest items))) nil))
(define-function-macro first (list) `(car ,list))
(define-function-macro rest (list) `(cdr ,list))
(define-function-macro second (list) `(car (cdr ,list)))
(define-function-macro third (list) `(car (cdr (cdr ,list))))
(define-function-macro cadr (list) `(car (cdr ,list)))
(define-function-macro cddr (list) `(cdr (cdr ,list)))
(define-function-macro endp (list) `(not ,list))
(define-function-macro consp (list) `(not (not ,list)))
(define-macro pop (place) `(%pop ,place))
(define-macro push (item place)
  (if (symbolp place)
      `(setq ,place (cons ,item (move ,place)))
      (refuse 'malformed-form `(push ,item ,place)
              "PUSH takes a variable to push on to.")))

;;; --- Lists that are written out: constants in the ROM -------------------

(defun convert-quoted (thing form)
  (unless (and (listp thing) (proper-list-p thing))
    (refuse 'malformed-form form
            "Only numbers, and lists of them, can be quoted so far."))
  (let ((element (make-tvar))
        (next '(0 0))
        (first nil))
    (dolist (item (reverse thing))
      (let ((label (make-label "Q"))
            (slot (cond ((integerp item)
                         (check-number-fits item form)
                         (unify element (make-integer-tvar item) form)
                         (list (byte-of item :high) (byte-of item :low)))
                        ((listp item)
                         (let ((inner (convert-quoted item form)))
                           (unify element (node-type inner) form)
                           (if (address-p inner)
                               (list (list :high (address-label inner))
                                     (list :low (address-label inner)))
                               (list 0 0))))
                        (t (refuse 'malformed-form form
                                   "~S can't be in a quoted list so far." item)))))
        (push (cons label (append slot next)) (program-data *program*))
        (setf next (list (list :high label) (list :low label))
              first label)))
    (if first
        (make-address :label first :type (list :list element) :form form)
        (nil-node form))))
