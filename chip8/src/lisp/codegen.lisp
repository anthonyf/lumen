;;;; From the tree to assembler forms, as chip8:assemble takes them.
;;;;
;;;; A value is worked out into V0, or into V0 and V1 with the high byte in
;;;; V0 if it is of 16 bits. VC, VD and VE are for working in, and hold
;;;; nothing from one form to the next. V2 to VB and memory hold variables.
(in-package #:xo-lisp)

(defvar *code* '() "The forms made so far, last first.")
(defvar *used* '() "The routines the program calls.")

(defun emit (&rest form) (push form *code*))
(defun emit-label (label) (push label *code*))

(defun v (number)
  (aref #(v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 va vb vc vd ve vf) number))

(defconstant +vc+ 12)
(defconstant +vd+ 13)
(defconstant +ve+ 14)

(defvar *wrapping* nil
  "Whether what is being worked out is for a LOGAND that keeps only its
low bits, so that a sum or a product may wrap as the machine's does: the
low bits are the same.")

(defvar *checking* nil
  "How the arithmetic being made is held to its type: NIL if it may wrap,
:UNSIGNED or :SIGNED if a number the type does not hold stops the program.")

;;; --- Routines -----------------------------------------------------------

(defvar *routines* (make-hash-table :test #'equal)
  "The routines that are put in a program that uses them: name -> (depth
needs forms). DEPTH is how many calls deep it goes, itself counted.")

(defmacro define-routine (name (&key (depth 1) needs) &body forms)
  `(setf (gethash ,name *routines*) (list ,depth ',needs ',forms)))

(defun routine (name)
  (or (gethash name *routines*)
      (gethash name (program-routines *program*))
      (error "There is no routine ~A." name)))

(defun routine-depth (name) (first (routine name)))

(defun ensure-routine (name depth needs forms)
  "Have a routine made for this program alone, such as one for a size of
block or a type."
  (unless (gethash name (program-routines *program*))
    (setf (gethash name (program-routines *program*)) (list depth needs forms)))
  name)

(defun routine-label (name) (intern name '#:xo-lisp))

(defun use-routine (name)
  (unless (member name *used* :test #'string=)
    (push name *used*)
    (mapc #'use-routine (second (routine name)))))

(defun call-routine (name)
  "Call the routine NAME, and see that the program has it."
  (use-routine name)
  (pushnew name (fn-uses *fn*) :test #'string=)
  (emit 'call (routine-label name)))

(define-routine "%MUL8" ()
  ;; V0 times VE, into V0.
  %mul8
  (ld vc 0)
  %mul8-loop
  (sne ve 0)
  (jp %mul8-done)
  (shr ve ve)
  (se vf 0)
  (add vc v0)
  (shl v0 v0)
  (jp %mul8-loop)
  %mul8-done
  (ld v0 vc)
  (ret))

(define-routine "%MUL16" ()
  ;; V0:V1 times VD:VE, into V0:V1.
  %mul16
  (ld i #.+saved-registers+)
  (save v2 v3)
  (ld v2 0)
  (ld v3 0)
  %mul16-loop
  (ld vc vd)
  (or vc ve)
  (sne vc 0)
  (jp %mul16-done)
  (shr ve ve)
  (ld vc vf)
  (shr vd vd)
  (se vf 0)
  (add ve 128)
  (sne vc 0)
  (jp %mul16-next)
  (add v3 v1)
  (add v2 vf)
  (add v2 v0)
  %mul16-next
  (shl v0 v0)
  (shl v1 v1)
  (or v0 vf)
  (jp %mul16-loop)
  %mul16-done
  (ld v0 v2)
  (ld v1 v3)
  (ld i #.+saved-registers+)
  (load v2 v3)
  (ret))

;;; The same, for numbers that are to be what Common Lisp makes them: a
;;; product that its type does not hold stops the program.

(define-routine "%MUL8C" (:needs ("%STOP"))
  ;; V0 times VE, into V0, without a sign.
  %mul8c
  (ld vc 0)
  %mul8c-loop
  (shr ve ve)
  (sne vf 0)
  (jp %mul8c-next)
  (add vc v0)
  (se vf 0)
  (jp %overflow)
  %mul8c-next
  (sne ve 0)
  (jp %mul8c-done)
  (shl v0 v0)
  (se vf 0)
  (jp %overflow)
  (jp %mul8c-loop)
  %mul8c-done
  (ld v0 vc)
  (ret))

(define-routine "%MUL16C" (:needs ("%STOP"))
  ;; V0:V1 times VD:VE, into V0:V1, without a sign.
  %mul16c
  (ld i #.+saved-registers+)
  (save v2 v3)
  (ld v2 0)
  (ld v3 0)
  %mul16c-loop
  (shr ve ve)
  (ld vc vf)
  (shr vd vd)
  (se vf 0)
  (add ve 128)
  (sne vc 0)
  (jp %mul16c-next)
  (add v3 v1)
  (add v2 vf)
  (se vf 0)
  (jp %overflow)
  (add v2 v0)
  (se vf 0)
  (jp %overflow)
  %mul16c-next
  (ld vc vd)
  (or vc ve)
  (sne vc 0)
  (jp %mul16c-done)
  (shl v0 v0)
  (se vf 0)
  (jp %overflow)
  (shl v1 v1)
  (or v0 vf)
  (jp %mul16c-loop)
  %mul16c-done
  (ld v0 v2)
  (ld v1 v3)
  (ld i #.+saved-registers+)
  (load v2 v3)
  (ret))

(define-routine "%MULS8C" (:depth 2 :needs ("%MUL16" "%STOP"))
  ;; V0 times VE, into V0, with a sign: each is made of two bytes, whose
  ;; product can't be too big for two, and that is to be one byte's.
  %muls8c
  (ld v1 v0)
  (shl v0 v0)
  (ld v0 0)
  (se vf 0)
  (ld v0 255)
  (ld vc ve)
  (shl vc vc)
  (ld vd 0)
  (se vf 0)
  (ld vd 255)
  (call %mul16)
  (ld vc v1)
  (shl vc vc)
  (ld vc 0)
  (se vf 0)
  (ld vc 255)
  (se v0 vc)
  (jp %overflow)
  (ld v0 v1)
  (ret))

(define-routine "%MULS16C" (:depth 2 :needs ("%MUL16C" "%STOP"))
  ;; V0:V1 times VD:VE, into V0:V1, with a sign: the product of what they
  ;; are without one, which is then below nought if one of them was.
  %muls16c
  (ld vc v0)
  (xor vc vd)
  (shl vc vc)
  (se vf 0)
  (jp %muls16c-below)
  (call %muls16c-bare)
  (call %mul16c)
  (ld vc v0)
  (shl vc vc)
  (se vf 0)
  (jp %overflow)
  (ret)
  %muls16c-below
  (call %muls16c-bare)
  (call %mul16c)
  (ld vc 0)
  (subn v1 vc)
  (se vf 1)
  (add v0 1)
  (subn v0 vc)
  (ld vc v0)
  (or vc v1)
  (sne vc 0)
  (ret)
  (ld vc v0)
  (shl vc vc)
  (se vf 1)
  (jp %overflow)
  (ret)
  ;; Each of the two without its sign.
  %muls16c-bare
  (ld vc v0)
  (shl vc vc)
  (sne vf 0)
  (jp %muls16c-second)
  (ld vc 0)
  (subn v1 vc)
  (se vf 1)
  (add v0 1)
  (subn v0 vc)
  %muls16c-second
  (ld vc vd)
  (shl vc vc)
  (sne vf 0)
  (ret)
  (ld vc 0)
  (subn ve vc)
  (se vf 1)
  (add vd 1)
  (subn vd vc)
  (ret))

(define-routine "%DIV8" (:needs ("%STOP"))
  ;; V0 by VE: the quotient into V0, the remainder into V1. By nought,
  ;; the program stops.
  %div8
  (ld vc 0)
  (sne ve 0)
  (jp %divide-by-nought-8)
  %div8-loop
  (ld vd v0)
  (sub vd ve)
  (sne vf 0)
  (jp %div8-done)
  (ld v0 vd)
  (add vc 1)
  (jp %div8-loop)
  %div8-done
  (ld v1 v0)
  (ld v0 vc)
  (ret))

(define-routine "%DIV16" (:needs ("%STOP"))
  ;; V0:V1 by VD:VE: the quotient into V0:V1, the remainder into VD:VE.
  ;; By nought, the program stops.
  %div16
  (se vd 0)
  (jp %div16-divide)
  (sne ve 0)
  (jp %divide-by-nought)
  %div16-divide
  (ld i #.+saved-registers+)
  (save v2 v5)
  (ld v2 0)
  (ld v3 0)
  (ld vc 16)
  %div16-loop
  (shl v0 v0)
  (ld v4 vf)
  (shl v1 v1)
  (or v0 vf)
  (shl v2 v2)
  (shl v3 v3)
  (or v2 vf)
  (or v3 v4)
  (se v2 vd)
  (jp %div16-high)
  (ld v4 v3)
  (sub v4 ve)
  (jp %div16-decided)
  %div16-high
  (ld v4 v2)
  (sub v4 vd)
  %div16-decided
  (se vf 1)
  (jp %div16-next)
  (sub v3 ve)
  (se vf 1)
  (add v2 255)
  (sub v2 vd)
  (add v1 1)
  %div16-next
  (add vc 255)
  (se vc 0)
  (jp %div16-loop)
  (ld vd v2)
  (ld ve v3)
  (ld i #.+saved-registers+)
  (load v2 v5)
  (ret))

(define-routine "%LESS16" ()
  ;; V0 = 1 if V0:V1 is less than VD:VE, as numbers without a sign, else 0.
  %less16
  (se v0 vd)
  (jp %less16-high)
  (sub v1 ve)
  (jp %less16-decided)
  %less16-high
  (sub v0 vd)
  %less16-decided
  (ld v0 1)
  (xor v0 vf)
  (ret))

(define-routine "%GREATER16" (:needs ("%LESS16"))
  ;; V0 = 1 if V0:V1 is greater than VD:VE.
  %greater16
  (xor v0 vd)
  (xor vd v0)
  (xor v0 vd)
  (xor v1 ve)
  (xor ve v1)
  (xor v1 ve)
  (jp %less16))

;;; --- Constants and variables --------------------------------------------

(defun byte-of (value which)
  "The high or the low byte of VALUE, as a number from 0 to 255."
  (ecase which
    (:high (ldb (byte 8 8) value))
    (:low (ldb (byte 8 0) value))))

(defun load-constant (value size &optional (high 0) (low (if (= size 1) high (+ high 1))))
  "Put VALUE, of SIZE bytes, in the registers numbered HIGH and LOW."
  (ecase size
    (0)
    (1 (emit 'ld (v low) (byte-of value :low)))
    (2 (emit 'ld (v high) (byte-of value :high))
       (emit 'ld (v low) (byte-of value :low)))))

(defun load-address (label &optional (high 0) (low (+ high 1)))
  (emit 'ld (v high) (list :high label))
  (emit 'ld (v low) (list :low label)))

(defun var-registers (var)
  "The registers VAR lives in, high byte first, or NIL if it is in memory."
  (destructuring-bind (kind at) (var-place var)
    (and (eq kind :register)
         (if (= 2 (var-slots var)) (list at (+ at 1)) (list at)))))

(defun var-address (var) (second (var-place var)))

(defun load-var (var &optional (high 0))
  "Put VAR in the register numbered HIGH, and the next if it is of 16 bits."
  (let ((size (var-slots var))
        (registers (var-registers var)))
    (cond ((zerop size))
          (registers
           (loop for from in registers
                 for to from high
                 unless (= from to) do (emit 'ld (v to) (v from))))
          (t
           (emit 'ld 'i (var-address var))
           (if (zerop high)
               (emit 'ld (v (- size 1)) '[i])
               (emit 'load (v high) (v (+ high size -1))))))))

(defun store-var (var &optional (high 0))
  "Put what is in the register numbered HIGH, and the next, in VAR."
  (let ((size (var-slots var))
        (registers (var-registers var)))
    (cond ((zerop size))
          (registers
           (loop for to in registers
                 for from from high
                 unless (= from to) do (emit 'ld (v to) (v from))))
          (t
           (emit 'ld 'i (var-address var))
           (if (zerop high)
               (emit 'ld '[i] (v (- size 1)))
               (emit 'save (v high) (v (+ high size -1))))))))

(defun scratch-registers (size)
  (if (= size 1) (list +ve+) (list +vd+ +ve+)))

(defun fetch (node size &key copy)
  "The registers that hold the simple NODE, high byte first. They are the
variable's own where they can be, unless COPY, and VD and VE otherwise.
V0 and V1 are left alone."
  (let ((scratch (scratch-registers size)))
    (multiple-value-bind (value known) (constant-value node)
      (cond (known
             (check-known value node)
             (load-constant value size (first scratch))
             scratch)
            ((constant-address node)
             (load-address (constant-address node) +vd+)
             scratch)
            (t
             (let ((var (etypecase node
                          (reference (reference-var node))
                          (moved (moved-var node)))))
               (cond ((var-alias var) (fetch (var-alias var) size :copy copy))
                     ((and (var-registers var) (not copy)) (var-registers var))
                     (t (load-var var (first scratch))
                        scratch))))))))

;;; --- Values -------------------------------------------------------------

(defun transparent-p (node)
  "Whether the low bits of NODE are made of the low bits of its arguments
and no more, so that it may wrap where they are all that is kept."
  (when (and (binding-p node) (binding-held-p node))
    ;; The primitive, with its arguments held in variables of its own.
    (setf node (binding-body node)))
  (and (primitive-p node)
       (or (member (primitive-name node) '("+" "-" "*" "LOGAND" "LOGIOR" "LOGXOR")
                   :test #'string=)
           (and (string= (primitive-name node) "ASH")
                (multiple-value-bind (by known)
                    (constant-value (second (primitive-arguments node)))
                  (and known (integerp by) (>= by 0)))))))

(defun gen (node)
  "Work NODE out, into V0 or V0:V1."
  (let ((*wrapping* (and *wrapping* (transparent-p node))))
    (gen-1 node)))

(defun gen-1 (node)
  (multiple-value-bind (value known) (constant-value node)
    (when known
      (check-known value node)
      (load-constant value (node-size node))
      (return-from gen-1)))
  (etypecase node
    (address (load-address (address-label node)))
    (reference
     (let ((var (reference-var node)))
       (if (var-alias var) (gen (var-alias var)) (load-var var))))
    (moved
     (let ((var (moved-var node)))
       (cond ((var-alias var) (gen (var-alias var)))
             (t (load-var var)
                ;; What is moved is gone from the variable.
                (when (owned-type-p (var-type var)) (clear-var var))))))
    (assignment
     (gen (assignment-value node))
     (store-var (assignment-var node)))
    (conditional (gen-conditional node #'gen))
    (binding
     (gen-bindings node)
     (gen (binding-body node)))
    (series
     (loop for (each . more) on (series-forms node)
           do (if more (gen-effect each) (gen each))))
    (tags
     (gen-tags node)
     (load-constant 0 (node-size node)))
    (jump (emit 'jp (jump-label node)))
    (call (gen-call node))
    (primitive
     (funcall (primitive-info-generator (primitive-info (primitive-name node)))
              node))
    (assembly (gen-assembly node))
    (release (gen-release node))))

(defun gen-effect (node)
  "Run NODE for what it does. Its value is not wanted."
  (let ((*wrapping* nil))
    (gen-effect-1 node)))

(defun masked-p (node)
  "Whether NODE is a LOGAND that keeps only low bits, perhaps with its
arguments held in variables of its own."
  (let ((node (if (and (binding-p node) (binding-held-p node))
                  (binding-body node)
                  node)))
    (and (primitive-p node)
         (string= "LOGAND" (primitive-name node))
         (= 2 (length (primitive-arguments node)))
         (apply #'mask-p (primitive-arguments node)))))

(defun gen-effect-wrapping (node)
  "Run NODE for what it does, where what it gives would have been wrapped
and is not wanted: arithmetic that only makes its bits is left out, and
does not stop the program."
  (cond ((not (transparent-p node)) (gen-effect node))
        ((binding-p node)
         (dolist (var (binding-vars node))
           (when (var-init var)
             ;; What is held for the arithmetic is used as a number by it.
             (if (may-end-in-empty-read-p (var-init var))
                 (gen (var-init var))
                 (gen-effect-wrapping (var-init var)))))
         (gen-effect-wrapping (binding-body node)))
        (t (dolist (argument (primitive-arguments node))
             (if (may-end-in-empty-read-p argument)
                 (gen argument)
                 (gen-effect-wrapping argument))))))

(defun gen-effect-arguments (node)
  "Run the arguments of NODE, a primitive that only works something out
and is not wanted. One that may be the first of a list of numbers is
worked out: it is used as a number here, and of an empty list there is
none, so the program stops as it does where what NODE gives is wanted.
Not what only passes it on, or asks whether it is NIL or the same as
something: Common Lisp makes nothing of NIL there."
  (let ((passes-p (member (primitive-name node) '("%FLOW" "%VALUE" "NOT" "EQ")
                          :test #'string=)))
    (dolist (argument (primitive-arguments node))
      (if (and (not passes-p) (may-end-in-empty-read-p argument))
          (gen argument)
          (gen-effect argument)))))

(defun gen-effect-1 (node)
  (when (masked-p node)
    (return-from gen-effect-1 (gen-effect-wrapping node)))
  (typecase node
    ((or literal address reference moved))
    (assignment (gen-into (assignment-value node) (assignment-var node)))
    (conditional (gen-conditional node #'gen-effect))
    (binding
     (gen-bindings node)
     (gen-effect (binding-body node)))
    (series (mapc #'gen-effect (series-forms node)))
    (tags (gen-tags node))
    (primitive
     (let ((info (primitive-info (primitive-name node))))
       (cond ((and (primitive-info-pure-p info) (not (primitive-info-stops-p info)))
              (gen-effect-arguments node))
             ;; What a POP gives is not wanted: of an empty list it is
             ;; NIL, and nothing is the matter.
             ((string= "%POP" (primitive-name node)) (gen-pop node :effect))
             (t (gen node)))))
    (t (gen node))))

(defun gen-tail (node)
  "Work NODE out as the last thing its function does, and return."
  (flet ((plain () (gen node) (emit 'ret)))
    (typecase node
      (call (if (call-tail-p node) (gen-tail-call node) (plain)))
      (conditional
       (if (nth-value 1 (constant-truth (conditional-test node)))
           (gen-tail (first (live-branches node)))
           (gen-conditional node #'gen-tail :returns t)))
      (binding
       (gen-bindings node)
       (gen-tail (binding-body node)))
      (series
       (loop for (each . more) on (series-forms node)
             do (if more (gen-effect each) (gen-tail each))))
      (t (plain)))))

(defun gen-into (node var)
  "Work NODE out and put it in VAR."
  (let ((registers (var-registers var))
        (size (var-slots var)))
    (multiple-value-bind (value known) (constant-value node)
      (cond ((zerop size) (gen-effect node))
            ((and known registers)
             (check-known value node)
             (load-constant value size (first registers) (first (last registers))))
            ((and registers (increment-in-place node var registers)))
            (t (gen node) (store-var var))))))

(defun increment-in-place (node var registers)
  "If NODE is VAR plus or minus a constant, and VAR is one register, do it
there. Says whether it did."
  (when (and (primitive-p node)
             (member (primitive-name node) '("+" "-") :test #'string=)
             (null (rest registers)))
    (destructuring-bind (a b) (primitive-arguments node)
      (multiple-value-bind (value known) (constant-value b)
        (when (and known (reference-p a) (eq var (reference-var a))
                   ;; With a sign it is done the long way, which looks
                   ;; at the signs.
                   (not (signed-type-p (resolve (node-type node)))))
          (let ((by (if (string= "+" (primitive-name node)) value (- value)))
                (mine (v (first registers))))
            ;; One more is too many when it comes to nought, and one
            ;; fewer when it was nought. Others are told by the flag.
            (cond ((zerop by))
                  ((not (<= -255 by 255))
                   (use-routine "%STOP")
                   (emit 'jp '%overflow))
                  ((= by 1)
                   (use-routine "%STOP")
                   (emit 'add mine 1)
                   (emit 'sne mine 0)
                   (emit 'jp '%overflow))
                  ((= by -1)
                   (use-routine "%STOP")
                   (emit 'sne mine 0)
                   (emit 'jp '%overflow)
                   (emit 'add mine 255))
                  (t
                   (emit 'ld (v +ve+) (abs by))
                   (emit (if (plusp by) 'add 'sub) mine (v +ve+))
                   (stop-unless-flag (if (plusp by) 0 1))))
            t))))))

(defun gen-bindings (node)
  (dolist (var (binding-vars node))
    (unless (var-alias var)
      (gen-into (var-init var) var))))

(defun gen-tags (node)
  (dolist (item (tags-items node))
    (if (node-p item) (gen-effect item) (emit-label item))))

(defun gen-conditional (node generator &key returns)
  "The conditional NODE, with GENERATOR for the branch that is taken.
RETURNS says that each branch ends by leaving the function."
  (multiple-value-bind (test known) (constant-truth (conditional-test node))
    (cond (known
           (funcall generator (if test (conditional-then node) (conditional-else node))))
          ((and (eq generator #'gen-effect) (nothing-p (conditional-else node)))
           (let ((end (make-label)))
             (gen-test (conditional-test node) end nil)
             (gen-effect (conditional-then node))
             (emit-label end)))
          ((and (eq generator #'gen-effect) (nothing-p (conditional-then node)))
           (let ((end (make-label)))
             (gen-test (conditional-test node) end t)
             (gen-effect (conditional-else node))
             (emit-label end)))
          (t
           (let ((else (make-label)) (end (make-label)))
             (gen-test (conditional-test node) else nil)
             (funcall generator (conditional-then node))
             (unless (or returns (leaves-p (conditional-then node)))
               (emit 'jp end))
             (emit-label else)
             (funcall generator (conditional-else node))
             (emit-label end))))))

(defun nothing-p (node)
  "Whether running NODE for effect does nothing."
  (or (literal-p node) (reference-p node)))

(defun leaves-p (node)
  "Whether NODE always ends by jumping away."
  (typecase node
    (jump t)
    (series (leaves-p (first (last (series-forms node)))))
    (t nil)))

;;; --- Tests --------------------------------------------------------------

(defun gen-test (node label sense)
  "Go to LABEL if NODE is true, when SENSE, or if it is false, when not.
Otherwise go on."
  (let ((*wrapping* nil))
    (gen-test-1 node label sense)))

(defun gen-test-1 (node label sense)
  (multiple-value-bind (truth known) (constant-truth node)
    (when known
      (when (eq (and truth t) (and sense t)) (emit 'jp label))
      (return-from gen-test-1)))
  (typecase node
    (primitive
     (let ((tester (primitive-info-tester (primitive-info (primitive-name node)))))
       (if tester
           (funcall tester node label sense)
           (gen-test-value node label sense))))
    ;; What ends in the first of a list is tested as that is: it is NIL
    ;; if the list is empty.
    (binding
     (cond ((may-end-in-empty-read-p node)
            (gen-bindings node)
            (gen-test (binding-body node) label sense))
           (t (gen-test-value node label sense))))
    (series
     (cond ((may-end-in-empty-read-p node)
            (loop for (each . more) on (series-forms node)
                  do (if more (gen-effect each) (gen-test each label sense))))
           (t (gen-test-value node label sense))))
    (conditional
     ;; (if a b c) as a test: AND and OR come to this.
     (multiple-value-bind (truth known) (constant-truth (conditional-test node))
       (if known
           ;; Only the arm that can run has places for its variables.
           (gen-test (if truth (conditional-then node) (conditional-else node))
                     label sense)
           (let ((else (make-label)) (end (make-label)))
             (gen-test (conditional-test node) else nil)
             (gen-test (conditional-then node) label sense)
             (emit 'jp end)
             (emit-label else)
             (gen-test (conditional-else node) label sense)
             (emit-label end)))))
    (t (gen-test-value node label sense))))

(defun gen-test-value (node label sense)
  (let ((type (resolve (node-type node))))
    (cond ((integer-type-p type)
           ;; A number is never NIL. What may be the first of a list is
           ;; worked out, and not only run: if the list is empty there is
           ;; no number, and the program stops there.
           (if (may-end-in-empty-read-p node)
               (gen node)
               (gen-effect node))
           (when sense (emit 'jp label)))
          (t
           (gen node)
           (when (= 2 (type-size type)) (emit 'or (v 0) (v 1)))
           (emit (if sense 'se 'sne) (v 0) 0)
           (emit 'jp label)))))

(defun gen-boolean (node)
  "The truth of NODE, which is tested and not worked out, as 1 or 0 in V0."
  (let ((false (make-label)) (end (make-label)))
    (gen-test node false nil)
    (emit 'ld (v 0) 1)
    (emit 'jp end)
    (emit-label false)
    (emit 'ld (v 0) 0)
    (emit-label end)))

;;; --- Calls --------------------------------------------------------------

(defun gen-call (node)
  ;; What has to be worked out comes first, and what only has to be fetched
  ;; is put in its parameter after: a call made while working an argument
  ;; out uses the same memory as the parameters of this one. NORMALIZE has
  ;; seen that nothing worked out is followed by a call.
  (flet ((pass (simple)
           (loop for argument in (call-arguments node)
                 for parameter in (fn-parameters (call-fn node))
                 when (eq simple (and (simple-p argument) t))
                   do (gen-into argument parameter))))
    (pass nil)
    (pass t))
  (emit 'call (fn-label (call-fn node))))

(defun place-bytes (var)
  "Where each byte of VAR is, high byte first: (:REGISTER n) or (:MEMORY a)."
  (destructuring-bind (kind at) (var-place var)
    (loop for i below (var-slots var) collect (list kind (+ at i)))))

(defun source-bytes (node size)
  "Where each byte of the simple NODE is to be had from, high byte first:
a place, or (:CONSTANT byte)."
  (multiple-value-bind (value known) (constant-value node)
    (cond (known
           (check-known value node)
           (if (= size 1)
               (list (list :constant (byte-of value :low)))
               (list (list :constant (byte-of value :high))
                     (list :constant (byte-of value :low)))))
          ((constant-address node)
           (list (list :constant (list :high (constant-address node)))
                 (list :constant (list :low (constant-address node)))))
          (t (let ((var (etypecase node
                          (reference (reference-var node))
                          (moved (moved-var node)))))
               (if (var-alias var)
                   (source-bytes (var-alias var) size)
                   (place-bytes var)))))))

(defun move-byte (to from)
  (flet ((register (place) (v (second place))))
    (ecase (first to)
      (:register
       (ecase (first from)
         (:register (unless (equal to from) (emit 'ld (register to) (register from))))
         (:constant (emit 'ld (register to) (second from)))
         (:memory (emit 'ld 'i (second from))
          (emit 'load (register to) (register to)))))
      (:memory
       (unless (equal to from)
         (ecase (first from)
           (:register (emit 'ld 'i (second to))
            (emit 'save (register from) (register from)))
           (:constant (emit 'ld (v +ve+) (second from))
            (emit 'ld 'i (second to))
            (emit 'save (v +ve+) (v +ve+)))
           (:memory (emit 'ld 'i (second from))
            (emit 'load (v +ve+) (v +ve+))
            (emit 'ld 'i (second to))
            (emit 'save (v +ve+) (v +ve+)))))))))

(defun move-all (moves)
  "Make every move of MOVES, each (to from), as if all at once: nothing is
written while it is still wanted for another."
  (let ((pending (remove-if (lambda (move) (equal (first move) (second move)))
                            moves)))
    (loop while pending
          do (let ((free (find-if (lambda (move)
                                    (notany (lambda (other)
                                              (and (not (eq other move))
                                                   (equal (second other) (first move))))
                                            pending))
                                  pending)))
               (cond (free
                      (move-byte (first free) (second free))
                      (setf pending (remove free pending)))
                     (t
                      ;; They go round. Keep one aside in VC.
                      (let ((kept (first (first pending))))
                        (move-byte (list :register +vc+) kept)
                        (setf pending
                              (mapcar (lambda (move)
                                        (if (equal (second move) kept)
                                            (list (first move) (list :register +vc+))
                                            move))
                                      pending)))))))))

(defun gen-tail-call (node)
  (move-all (loop for argument in (call-arguments node)
                  for parameter in (fn-parameters (call-fn node))
                  append (mapcar #'list (place-bytes parameter)
                                 (source-bytes argument (var-slots parameter)))))
  (emit 'jp (fn-label (call-fn node))))

;;; --- Arithmetic ---------------------------------------------------------

(defun gen-pair (a b size)
  "Work out A into V0, or V0:V1, and say where B is: (:CONSTANT n), or
(:REGISTERS high low). One of them is simple."
  (cond ((simple-p b)
         (gen a)
         (multiple-value-bind (value known) (constant-value b)
           (cond (known (check-known value b)
                        (list :constant value))
                 (t (cons :registers (fetch b size))))))
        (t
         (gen b)
         (let ((scratch (scratch-registers size)))
           (loop for to in scratch
                 for from from 0
                 do (emit 'ld (v to) (v from)))
           (gen a)
           (cons :registers scratch)))))

(defun in-registers (operand size &key copy)
  "The registers of OPERAND, as GEN-PAIR gave it, loading a constant. With
COPY they are VD and VE, and can be changed."
  (let ((scratch (scratch-registers size)))
    (ecase (first operand)
      (:constant (load-constant (second operand) size (first scratch))
       scratch)
      (:registers
       (cond ((or (not copy) (equal (rest operand) scratch)) (rest operand))
             (t (loop for to in scratch
                      for from in (rest operand)
                      do (emit 'ld (v to) (v from)))
                scratch))))))

;;; Each operator has a function that makes its code from SIZE, 1 or 2
;;; bytes, and OPERAND, the second argument as GEN-PAIR left it: the first
;;; is in V0, or V0 and V1. The table of them is DEFINE-ARITHMETIC, below.

(defun operand-registers (operand size &key copy)
  (mapcar #'v (in-registers operand size :copy copy)))

(defun byte-constant-p (operand size)
  (and (= size 1) (eq :constant (first operand))))

(defun add-byte (value)
  "Add VALUE to V0, if that does anything."
  (unless (zerop (logand 255 value))
    (emit 'add (v 0) (logand 255 value))))

(defun stop-unless-flag (flag)
  "Stop the program for a number too big, unless VF is FLAG."
  (use-routine "%STOP")
  (emit 'se 'vf flag)
  (emit 'jp '%overflow))

(defun stop-if-top-bit (register)
  "Stop the program if the top bit of REGISTER, which is lost, is set."
  (emit 'shl (v register) (v register))
  (stop-unless-flag 0))

(defun fits-type-p (value type)
  (let ((row (assoc (resolve type) *integers*)))
    (or (null row) (<= (third row) value (fourth row)))))

(defun check-known (value node)
  "VALUE is what NODE is known to come to. If its type does not hold it,
the program stops here."
  (unless (or *wrapping* (fits-type-p value (node-type node)))
    (use-routine "%STOP")
    (emit 'jp '%overflow)))

;;; With a sign, a sum is wrong when the two had the same sign and it has
;;; the other, and a difference when they had different signs and it has
;;; not the first's. The second is a copy in VD and VE, which is used up.

(defun gen-add (size operand)
  (ecase *checking*
    ((nil)
     (cond ((byte-constant-p operand size) (add-byte (second operand)))
           ((= size 1) (emit 'add (v 0) (first (operand-registers operand 1))))
           (t (destructuring-bind (high low) (operand-registers operand 2)
                (emit 'add (v 1) low)
                (emit 'add (v 0) 'vf)
                (emit 'add (v 0) high)))))
    (:unsigned
     (cond ((and (byte-constant-p operand size) (zerop (second operand))))
           ((= size 1)
            (emit 'add (v 0) (first (operand-registers operand 1)))
            (stop-unless-flag 0))
           (t (destructuring-bind (high low) (operand-registers operand 2)
                (emit 'add (v 1) low)
                (emit 'add (v 0) 'vf)
                (stop-unless-flag 0)
                (emit 'add (v 0) high)
                (stop-unless-flag 0)))))
    (:signed
     (let* ((mine (operand-registers operand size :copy t))
            (high (first mine)))
       (emit 'ld (v +vc+) (v 0))
       (emit 'xor (v +vc+) high)
       (cond ((= size 1) (emit 'add (v 0) high))
             (t (emit 'add (v 1) (second mine))
                (emit 'add (v 0) 'vf)
                (emit 'add (v 0) high)))
       ;; The top bit of: the second's and the sum's differ, and the
       ;; two's did not.
       (emit 'xor high (v 0))
       (emit 'or high (v +vc+))
       (emit 'xor high (v +vc+))
       (stop-if-top-bit (first (scratch-registers size)))))))

(defun gen-subtract (size operand)
  (ecase *checking*
    ((nil)
     (cond ((byte-constant-p operand size) (add-byte (- (second operand))))
           ((= size 1) (emit 'sub (v 0) (first (operand-registers operand 1))))
           (t (destructuring-bind (high low) (operand-registers operand 2)
                (emit 'sub (v 1) low)
                (emit 'se 'vf 1)
                (emit 'add (v 0) 255)
                (emit 'sub (v 0) high)))))
    (:unsigned
     (cond ((and (byte-constant-p operand size) (zerop (second operand))))
           ((= size 1)
            (emit 'sub (v 0) (first (operand-registers operand 1)))
            (stop-unless-flag 1))
           (t (destructuring-bind (high low) (operand-registers operand 2)
                (emit 'sub (v 1) low)
                ;; VC is what is borrowed.
                (emit 'ld (v +vc+) 1)
                (emit 'sub (v +vc+) 'vf)
                (emit 'sub (v 0) (v +vc+))
                (stop-unless-flag 1)
                (emit 'sub (v 0) high)
                (stop-unless-flag 1)))))
    (:signed
     (let* ((mine (operand-registers operand size :copy t))
            (high (first mine)))
       (emit 'ld (v +vc+) (v 0))
       (cond ((= size 1) (emit 'sub (v 0) high))
             (t (emit 'sub (v 1) (second mine))
                (emit 'se 'vf 1)
                (emit 'add (v 0) 255)
                (emit 'sub (v 0) high)))
       (emit 'xor high (v +vc+))
       (emit 'xor (v +vc+) (v 0))
       (emit 'and (v +vc+) high)
       (stop-if-top-bit +vc+)))))

(defun bitwise (instruction)
  "What makes the code of an operator that is INSTRUCTION on each byte."
  (lambda (size operand)
    (loop for register in (operand-registers operand size)
          for mine from 0
          do (emit instruction (v mine) register))))

(defun gen-multiply (size operand)
  (operand-registers operand size :copy t)
  (call-routine (ecase *checking*
                  ((nil) (if (= size 1) "%MUL8" "%MUL16"))
                  (:unsigned (if (= size 1) "%MUL8C" "%MUL16C"))
                  (:signed (if (= size 1) "%MULS8C" "%MULS16C")))))

(defun division (remainder-p)
  "What makes the code of a division that gives the quotient, or the
remainder if REMAINDER-P."
  (lambda (size operand)
    (operand-registers operand size :copy t)
    (cond ((= size 1)
           (call-routine "%DIV8")
           (when remainder-p (emit 'ld (v 0) (v 1))))
          (t
           (call-routine "%DIV16")
           (when remainder-p
             (emit 'ld (v 0) (v +vd+))
             (emit 'ld (v 1) (v +ve+)))))))

(defun mask-p (a b)
  "Whether a LOGAND of A and B keeps only low bits: one of them is a
number known not to be below nought."
  (flet ((mask (node)
           (multiple-value-bind (value known) (constant-value node)
             (and known (integerp value) (>= value 0)))))
    (or (mask a) (mask b))))

(defun arithmetic-generator (operator &key unsigned-only masks)
  "The generator of a primitive of two numbers whose code OPERATOR makes.
With MASKS it is LOGAND, under which arithmetic may wrap."
  (lambda (node)
    (when (and unsigned-only (signed-type-p (resolve (node-type node))))
      (refuse 'not-built (node-form node)
              "Division of numbers with a sign is not built yet."))
    (destructuring-bind (a b) (primitive-arguments node)
      (let* ((size (node-size node))
             (*wrapping* (or *wrapping* (and masks (mask-p a b))))
             (operand (gen-pair a b size))
             (*checking* (cond (*wrapping* nil)
                               ((signed-type-p (resolve (node-type node))) :signed)
                               (t :unsigned))))
        ;; UNSIGNED-ONLY is what the divisions are. One by a number
        ;; known to be nought stops the program where it is come to, and
        ;; is not refused: a test may keep the program from it.
        (if (and unsigned-only (eq :constant (first operand))
                 (zerop (ldb (byte (* 8 size) 0) (second operand))))
            (progn (use-routine "%STOP")
                   (emit 'jp (if (= size 1) '%divide-by-nought-8 '%divide-by-nought)))
            (funcall operator size operand))))))

(defun stop-unless-top-bits-clear (registers bits)
  "Stop the program unless the top BITS bits of the number in REGISTERS,
high byte first, are nought. VC is used."
  (use-routine "%STOP")
  (loop for register in registers
        for mine = (min 8 bits)
        do (cond ((<= mine 0))
                 ((= mine 8)
                  (emit 'se (v register) 0)
                  (emit 'jp '%overflow))
                 (t
                  (emit 'ld (v +vc+) (logand 255 (ash 255 (- 8 mine))))
                  (emit 'and (v +vc+) (v register))
                  (emit 'se (v +vc+) 0)
                  (emit 'jp '%overflow)))
           (decf bits 8)))

(defun check-shift (size signed by)
  "Stop the program if the number in V0, or V0:V1, shifted up BY places is
more than its type holds. Without a sign, the bits that would go have to
be nought. With one, they and the one below have to be all alike, which
they are when the number and half of what is left over make a number
whose top bits are nought."
  (let ((bits (* 8 size)))
    (cond ((or (>= by bits) (not signed))
           (stop-unless-top-bits-clear (if (= size 1) '(0) '(0 1)) (min by bits)))
          (t
           (let ((copy (scratch-registers size))
                 (bias (ash 1 (- bits 1 by))))
             (loop for to in copy
                   for from from 0
                   do (emit 'ld (v to) (v from)))
             (cond ((= size 1) (emit 'add (v (first copy)) bias))
                   ((>= bias 256) (emit 'add (v (first copy)) (ash bias -8)))
                   (t (emit 'ld (v +vc+) bias)
                      (emit 'add (v (second copy)) (v +vc+))
                      (emit 'add (v (first copy)) 'vf)))
             (stop-unless-top-bits-clear copy by))))))

(defun gen-shift (node)
  (destructuring-bind (value count) (primitive-arguments node)
    (multiple-value-bind (by known) (constant-value count)
      (unless known
        (refuse 'not-constant (node-form count)
                "ASH shifts by a number that is known when the program is compiled."))
      (gen value)
      (let ((size (node-size node))
            (signed (signed-type-p (node-type node))))
        (when (and (plusp by) (not *wrapping*))
          (check-shift size signed by))
        (dotimes (i (min (abs by) 16))
          (cond ((and (plusp by) (= size 1)) (emit 'shl (v 0) (v 0)))
                ((plusp by)
                 (emit 'shl (v 0) (v 0))
                 (emit 'shl (v 1) (v 1))
                 (emit 'or (v 0) 'vf))
                (t
                 (when signed
                   (emit 'ld (v +ve+) 128)
                   (emit 'and (v +ve+) (v 0)))
                 (when (= size 2)
                   (emit 'shr (v 1) (v 1)))
                 (emit 'shr (v 0) (v 0))
                 (when (= size 2)
                   (emit 'se 'vf 0)
                   (emit 'add (v 1) 128))
                 (when signed (emit 'or (v 0) (v +ve+))))))))))

(defun gen-coerce (node)
  (let* ((argument (first (primitive-arguments node)))
         (from (node-size argument))
         (to (node-size node)))
    (gen argument)
    (cond ((= from to))
          ((= to 1) (emit 'ld (v 0) (v 1)))
          ((signed-type-p (node-type argument))
           (emit 'ld (v 1) (v 0))
           (emit 'shl (v 0) (v 0))
           (emit 'ld (v 0) 0)
           (emit 'se 'vf 0)
           (emit 'ld (v 0) 255))
          (t (emit 'ld (v 1) (v 0))
             (emit 'ld (v 0) 0)))))

;;; --- Comparison ---------------------------------------------------------

(defun jump-on-flag (register truth label sense)
  "Go to LABEL if REGISTER is TRUTH, when SENSE, or if it isn't, when not."
  (emit (if sense 'sne 'se) register truth)
  (emit 'jp label))

(defun test-equal (size operand label sense)
  "Go to LABEL if V0, or V0 and V1, is OPERAND, when SENSE, or if it isn't."
  (cond ((= size 1)
         (emit (if sense 'sne 'se) (v 0)
               (if (eq :constant (first operand))
                   (logand 255 (second operand))
                   (v (second operand))))
         (emit 'jp label))
        (t
         (destructuring-bind (high low) (operand-registers operand 2)
           (cond (sense
                  (let ((differ (make-label)))
                    (emit 'se (v 0) high)
                    (emit 'jp differ)
                    (emit 'sne (v 1) low)
                    (emit 'jp label)
                    (emit-label differ)))
                 (t
                  (emit 'se (v 0) high)
                  (emit 'jp label)
                  (emit 'se (v 1) low)
                  (emit 'jp label)))))))

(defun flip-signs (size operand)
  "Turn over the top bit of V0 and of OPERAND, so that numbers with a sign
compare as numbers without. Gives back the operand as it then is."
  (prog1 (if (eq :constant (first operand))
             (list :constant (logxor (logand (second operand) (if (= size 1) #xFF #xFFFF))
                                     (if (= size 1) #x80 #x8000)))
             (let ((mine (in-registers operand size :copy t)))
               (emit 'ld (v +vc+) 128)
               (emit 'xor (v (first mine)) (v +vc+))
               (cons :registers mine)))
    (emit 'ld (v +vc+) 128)
    (emit 'xor (v 0) (v +vc+))))

(defun equality-tester (&key differ)
  "The tester of a primitive that is true when its two arguments are the
same, or when they are not if DIFFER."
  (lambda (node label sense)
    (destructuring-bind (a b) (primitive-arguments node)
      (let ((size (node-size a)))
        (test-equal size (gen-pair a b size) label (if differ (not sense) sense))))))

(defun ordering-tester (instruction borrow routine truth)
  "The tester of a primitive that puts its two arguments in order. For a
byte, INSTRUCTION subtracts one from the other and the primitive is true
when VF is then BORROW. For two, ROUTINE leaves TRUTH in V0 when it is."
  (lambda (node label sense)
    (destructuring-bind (a b) (primitive-arguments node)
      (let* ((size (node-size a))
             (operand (gen-pair a b size)))
        (when (signed-type-p (node-type a))
          (setf operand (flip-signs size operand)))
        (cond ((= size 1)
               (emit instruction (v 0) (first (operand-registers operand 1)))
               (jump-on-flag 'vf borrow label sense))
              (t
               (in-registers operand 2 :copy t)
               (call-routine routine)
               (jump-on-flag (v 0) truth label sense)))))))

;;; --- The primitives -----------------------------------------------------

(defun type-arithmetic (node)
  (let ((type (make-integer-tvar)))
    (dolist (argument (primitive-arguments node))
      (unify type (node-type argument) (node-form argument)))
    (setf (node-type node) type)))

(defun type-comparison (node)
  (let ((type (make-integer-tvar)))
    (dolist (argument (primitive-arguments node))
      (unify type (node-type argument) (node-form argument)))
    (setf (node-type node) :boolean)))

(defun folder (function)
  "A folder that applies FUNCTION to the values of the arguments."
  (lambda (values) (values (apply function values) t)))

(defun truth-folder (function)
  (lambda (values) (values (if (apply function values) 1 0) t)))

(defmacro define-arithmetic (&body rows)
  "Each of ROWS is (name function generator [spreader [stops-p]]): a
primitive of two numbers that gives a number, which may stop the program
if STOPS-P. FUNCTION works it out when both are known, if
there is one that can; GENERATOR makes its code; and SPREADER says what it
means with more arguments or fewer."
  `(progn
     ,@(loop for (name function generator spreader stops-p) in rows
             collect `(define-primitive ,name (2)
                        :typer #'type-arithmetic
                        :folder ,(and function `(folder ,function))
                        :generator ,generator
                        :spreader ,spreader
                        :pure-p t
                        :stops-p ,stops-p))))

(define-arithmetic
  ("+"        #'+      (arithmetic-generator #'gen-add)       (any-number 0) t)
  ("-"        #'-      (arithmetic-generator #'gen-subtract)  (one-or-more 0) t)
  ("*"        #'*      (arithmetic-generator #'gen-multiply)  (any-number 1) t)
  ("LOGAND"   #'logand (arithmetic-generator (bitwise 'and) :masks t) (any-number -1))
  ("LOGIOR"   #'logior (arithmetic-generator (bitwise 'or))   (any-number 0))
  ("LOGXOR"   #'logxor (arithmetic-generator (bitwise 'xor))  (any-number 0))
  ("FLOOR"    nil      (arithmetic-generator (division nil) :unsigned-only t) nil t)
  ("TRUNCATE" nil      (arithmetic-generator (division nil) :unsigned-only t) nil t)
  ("MOD"      nil      (arithmetic-generator (division t) :unsigned-only t) nil t)
  ("REM"      nil      (arithmetic-generator (division t) :unsigned-only t) nil t))

(defmacro define-comparisons (&body rows)
  "Each of ROWS is (name function tester): a primitive of two numbers that
is true or false. FUNCTION works it out when both are known, and TESTER
makes the code that jumps on it."
  `(progn
     ,@(loop for (name function tester) in rows
             collect `(define-primitive ,name (2)
                        :typer #'type-comparison
                        :folder (truth-folder ,function)
                        :generator #'gen-boolean
                        :tester ,tester
                        :pure-p t))))

;;; V0 - x leaves VF 0 if it borrowed, which is V0 < x; x - V0 the same for
;;; V0 > x.
(define-comparisons
  ("="  #'=  (equality-tester))
  ("/=" #'/= (equality-tester :differ t))
  ("<"  #'<  (ordering-tester 'sub 0 "%LESS16" 1))
  (">=" #'>= (ordering-tester 'sub 1 "%LESS16" 0))
  (">"  #'>  (ordering-tester 'subn 0 "%GREATER16" 1))
  ("<=" #'<= (ordering-tester 'subn 1 "%GREATER16" 0)))

(define-primitive "EQ" (2)
  :typer (lambda (node)
           (destructuring-bind (a b) (primitive-arguments node)
             (unify (node-type a) (node-type b) (node-form node))
             (setf (node-type node) :boolean)))
  :folder (truth-folder #'eql)
  :generator #'gen-boolean
  :tester (equality-tester)
  :pure-p t)

(define-primitive "NOT" (1)
  :typer (lambda (node) (setf (node-type node) :boolean))
  :generator #'gen-boolean
  :tester (lambda (node label sense)
            (gen-test (first (primitive-arguments node)) label (not sense)))
  ;; Known where what it is of is known: a test of (NOT (= z 0)) with z
  ;; known leaves out the branch that is never taken, as one of (= z 0)
  ;; does.
  :teller (lambda (node)
            (multiple-value-bind (truth known)
                (constant-truth (first (primitive-arguments node)))
              (if known
                  (values (if truth 0 1) t)
                  (values nil nil))))
  :pure-p t)

(define-primitive "ASH" (2)
  :typer (lambda (node)
           (destructuring-bind (value count) (primitive-arguments node)
             (let ((type (make-integer-tvar)))
               (unify type (node-type value) (node-form value))
               (unify (make-integer-tvar) (node-type count) (node-form count))
               (setf (node-type node) type))))
  :folder (folder #'ash)
  :generator #'gen-shift
  :pure-p t
  :stops-p t)

(defun gen-first-or-nil (node)
  "NODE, which ends in the first of a list of numbers, as a number or NIL:
NIL if the list is empty."
  (etypecase node
    (binding (gen-bindings node)
     (gen-first-or-nil (binding-body node)))
    (series (loop for (each . more) on (series-forms node)
                  do (if more (gen-effect each) (gen-first-or-nil each))))
    (primitive
     (if (string= "%POP" (primitive-name node))
         (gen-pop node :maybe)
         (let ((end (make-label)))
           (gen (first (primitive-arguments node)))
           (skip-if-nil end)
           (point)
           (emit 'ld (v 1) '[i])
           (emit 'ld (v 0) 1)
           (emit-label end))))))

;;; What is given to a place that holds a number or NIL, and one of those
;;; read as the number it has been found to be. The byte that says which
;;; comes first. SETTLE-NODE leaves only those that do something.
(define-primitive "%FLOW" (1)
  :generator (lambda (node)
               (let ((argument (first (primitive-arguments node))))
                 (ecase (primitive-data node)
                   (:some (if (empty-read argument)
                              (gen-first-or-nil argument)
                              (progn (gen argument)
                                     (emit 'ld (v 1) (v 0))
                                     (emit 'ld (v 0) 1))))
                   (:none (gen-effect argument)
                    (load-constant 0 2)))))
  ;; While the program is converted, a number is what it is.
  :teller (lambda (node)
            (let ((argument (first (primitive-arguments node))))
              (cond ((eq (primitive-data node) :none)
                     ;; NIL, if working it out does nothing.
                     (if (literal-p argument) (values 0 t) (values nil nil)))
                    ((or (eq (primitive-data node) :some)
                         (eq t (null-of argument)))
                     (values nil nil))
                    (t (constant-value argument))))))

;;; A number or NIL where a number is wanted: the number, or the program
;;; stops, as Common Lisp signals an error for NIL there.
(define-primitive "%NUMBER" (1)
  :generator (lambda (node)
               (gen (first (primitive-arguments node)))
               (use-routine "%STOP")
               (emit 'sne (v 0) 0)
               (emit 'jp '%no-number)
               (emit 'ld (v 0) (v 1)))
  :stops-p t)

;;; The first of a list that a THE says is a number: worked out wherever
;;; it is come to, so that the program stops if the list is empty.
(define-primitive "%THE" (1)
  :generator (lambda (node) (gen (first (primitive-arguments node))))
  :stops-p t)

(define-primitive "%VALUE" (1)
  :generator (lambda (node)
               (gen (first (primitive-arguments node)))
               (emit 'ld (v 0) (v 1)))
  :teller (lambda (node)
            (let ((argument (first (primitive-arguments node))))
              (if (maybe-type-p (node-type argument))
                  (values nil nil)
                  (constant-value argument))))
  :pure-p t)

(define-primitive "COERCE" (1)
  :folder (lambda (values) (values (first values) t))
  :generator #'gen-coerce
  :pure-p t)
