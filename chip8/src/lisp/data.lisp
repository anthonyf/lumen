;;;; Structures, arrays and sprites.
(in-package #:xo-lisp)

;;; --- Structures ---------------------------------------------------------
;;;
;;; The fields one after another in the order written, with no gaps: a
;;; byte for a number of 8 bits, two for one of 16 bits or a pointer. A
;;; field that holds a function is a byte, or two if a closure can come to
;;; it, which isn't known until the whole program has been looked at: so
;;; where the fields are is said then, by LAY-OUT, and not here.

(defun block-size (bytes)
  "A block has to hold an address while it is free."
  (max 2 bytes))

(defun program-package-p (package)
  "Whether PACKAGE is one a program's own names can be put in: not Lisp's
own, nor the keywords, nor none at all."
  (and package
       (not (member package (list (find-package '#:common-lisp)
                                  (find-package '#:keyword))))))

(define-definer "DEFSTRUCT" (form library-p)
  (with-parts (name &rest fields) ((rest form) form)
    (unless (and name (symbolp name))
      (refuse 'malformed-form form "DEFSTRUCT takes a name, then fields."))
    ;; What makes one and reads its fields is named after it, where its name
    ;; is from: so that has to be somewhere a program can put names.
    (unless (program-package-p (symbol-package name))
      (refuse 'malformed-form form
              "A structure can't be called ~A: ~[that is a name of Lisp's ~
               own~;a keyword is not a name~;it is a name in no package~]. Call ~
               it something else."
              ;; Written out, so that a keyword is not taken for one that
              ;; says something more of the refusal.
              (prin1-to-string name)
              (cond ((null (symbol-package name)) 2)
                    ((eq (symbol-package name) (find-package '#:keyword)) 1)
                    (t 0))))
    ;; Lisp's own packages take no definitions: SBCL refuses one there
    ;; whether or not the names it would make are there already. Those
    ;; are the locked packages that came with it, which are named SB-;
    ;; one that a program locked is the program's own. A Lisp that has no
    ;; such packages has nothing here to refuse.
    #+sbcl
    (when (and (sb-ext:package-locked-p (symbol-package name))
               (eql 0 (search "SB-" (package-name (symbol-package name)))))
      (refuse 'malformed-form form
              "A structure can't be called ~S: no name can be made in the ~
               package it is from. Call it something else."
              name))
    (when (stringp (first fields)) (pop fields))
    (let ((info (make-struct-info :name name))
          (*definition* name))
      (setf (gethash name (program-structs *program*)) info)
      (setf (struct-info-fields info)
            (loop for field in fields
                  collect (progn
                            (unless (and (consp field) (proper-list-p field)
                                         (symbolp (first field))
                                         (evenp (length (cddr field)))
                                         (getf (cddr field) :type))
                              (refuse 'malformed-form form
                                      "A field is written (name value :type type), ~
                                       and the type has to be given: ~S" field))
                            (let ((type (parse-type (getf (cddr field) :type)
                                                    form)))
                              ;; What the type leaves unsaid is settled
                              ;; here, as the least that will do.
                              (resolve type)
                              (list (first field) type nil (second field))))))
      (flet ((name-of (control &rest arguments)
               ;; What a structure defines is the program's to define
               ;; as any function is: MAKE-ARRAY, of a field ARRAY of a
               ;; structure MAKE, is not.
               (let* ((spelled (apply #'format nil control
                                      ;; As they are spelled, however
                                      ;; symbols are printed just now.
                                      (mapcar #'symbol-name arguments)))
                      (made (handler-case (intern spelled (symbol-package name))
                              (package-error ()
                                (refuse 'malformed-form form
                                        "A structure can't be called ~S: no name ~
                                         can be made in the package it is from. ~
                                         Call it something else."
                                        name)))))
                 (check-function-name made form)
                 made)))
        ;; Common Lisp's DEFSTRUCT defines these two as well, so they
        ;; can't be names of its own either: COPY-TREE is, of a TREE.
        (dolist (control '("COPY-~A" "~A-P"))
          (let ((there (find-symbol (format nil control (symbol-name name))
                                    (symbol-package name))))
            (when there (check-function-name there form))))
        ;; The constructor takes each field by name.
        (setf (gethash (name-of "MAKE-~A" name) (program-readers *program*)) t)
        (setf (gethash (name-of "MAKE-~A" name) (program-macros *program*))
              (lambda (whole)
                (let ((given (rest whole)))
                  (unless (evenp (length given))
                    (refuse 'malformed-form whole "A name here has no value after it."))
                  (loop for (key nil) on given by #'cddr
                        unless (and (keywordp key)
                                    (find (symbol-name key) (struct-info-fields info)
                                          :key (lambda (field) (symbol-name (first field)))
                                          :test #'string=))
                          do (refuse 'malformed-form whole "~A has no field ~S." name key))
                  (in-written-order
                   given
                   (lambda (given)
                     `(%make-struct
                       ,name
                       ,@(loop for (field nil nil init) in (struct-info-fields info)
                               collect (let ((found (loop for (key value) on given by #'cddr
                                                          when (string= (symbol-name key)
                                                                        (symbol-name field))
                                                            return (list value))))
                                         (if found
                                             (first found)
                                             ;; As for a parameter left
                                             ;; out: it is of where the
                                             ;; structure is written.
                                             (left-out name init '()))))))))))
        (dolist (field (struct-info-fields info))
          (let ((reader (name-of "~A-~A" name (first field)))
                (field-name (first field)))
            (setf (gethash reader (program-readers *program*)) t)
            (setf (gethash reader (program-macros *program*))
                  (lambda (whole)
                    (unless (= 2 (length whole))
                      (refuse 'malformed-form whole "~A takes a ~A." reader name))
                    `(%field ,name ,field-name ,(second whole))))
            (setf (gethash reader (program-setters *program*))
                  (lambda (place value)
                    `(%set-field ,name ,field-name ,(second place) ,value)))))))))

(defun lay-out (info)
  "Say where each field of the structure INFO is, and how big INFO is."
  (let ((offset 0))
    (dolist (field (struct-info-fields info))
      (setf (third field) offset)
      (incf offset (type-size (second field))))
    (setf (struct-info-size info) (block-size offset))))

(defun find-field (struct-name field-name form)
  "The field of the structure STRUCT-NAME that is called FIELD-NAME."
  (let ((info (or (gethash struct-name (program-structs *program*))
                  (refuse 'unknown-name form "There is no structure ~A." struct-name))))
    (or (assoc field-name (struct-info-fields info))
        (refuse 'unknown-name form "~A has no field ~A." struct-name field-name))))

(define-special "%MAKE-STRUCT" (form context)
  (with-parts (name &rest values) ((rest form) form)
    (let* ((info (gethash name (program-structs *program*)))
           (nodes (loop for value in values
                        for (nil type) in (struct-info-fields info)
                        collect (let ((node (convert value :any)))
                                  (flow node type (maybe-type-p type)
                                        (node-form node))))))
      (make-primitive :name "%MAKE-STRUCT" :arguments nodes :data info :form form
                      :type (list :struct name)))))

(define-special "%FIELD" (form context)
  (with-parts (name field-name value) ((rest form) form)
    (let ((field (find-field name field-name form)))
      (let ((node (convert value)))
        (unify (list :struct name) (node-type node) (node-form node))
        (make-primitive :name "%FIELD" :arguments (list node) :data field :form form
                        :type (second field))))))

(define-special "%SET-FIELD" (form context)
  (with-parts (name field-name structure value) ((rest form) form)
    (let ((field (find-field name field-name form)))
      (let ((structure (convert structure))
            (value (convert value :any)))
        (unify (list :struct name) (node-type structure) (node-form structure))
        (setf value (flow value (second field) (maybe-type-p (second field))
                          (node-form value)))
        (make-primitive :name "%SET-FIELD" :arguments (list structure value)
                        :data field :form form :type :void)))))

(defun store-bytes (node offset)
  "Put the simple NODE, in as many bytes as its type takes, at OFFSET from
where %POINT last pointed."
  (let* ((size (node-size node))
         (registers (if (zerop size)
                        (progn (emit 'ld (v +ve+) 0) (list +ve+))
                        (fetch node size))))
    (repoint)
    (offset-i offset)
    (emit 'save (v (first registers)) (v (first (last registers))))))

(defun load-bytes (size)
  "As many bytes as SIZE from I, into V0 or V0:V1."
  (emit 'ld (v (- (max size 1) 1)) '[i]))

(define-primitive "%MAKE-STRUCT" (0 nil)
  :generator (lambda (node)
               (let ((info (primitive-data node)))
                 (call-routine (alloc-routine (struct-info-size info)))
                 (point)
                 (loop for argument in (primitive-arguments node)
                       for (nil nil offset) in (struct-info-fields info)
                       do (store-bytes argument offset))
                 (emit 'ld 'i '%point-address)
                 (emit 'ld (v 1) '[i])))
  :hold-all-p t
  :takes '(:take)
  :gives :fresh
  :pure-p t)

;;; A field of NIL, as of the first of an empty list of structures, is an
;;; error in Common Lisp, and here the program stops: it is looked at
;;; wherever the field is read or written.
(define-primitive "%FIELD" (1)
  :generator (lambda (node)
               (gen (first (primitive-arguments node)))
               (point-struct)
               (offset-i (third (primitive-data node)))
               (load-bytes (node-size node)))
  :gives :borrow
  :pure-p t
  :stops-p t)

(define-primitive "%SET-FIELD" (2)
  :generator (lambda (node)
               (destructuring-bind (structure value) (primitive-arguments node)
                 (let ((offset (third (primitive-data node))))
                   (when (owned-type-p (node-type value))
                     (gen structure)
                     (point-struct)
                     (offset-i offset)
                     (emit 'ld (v 1) '[i])
                     (call-routine (free-routine (node-type value))))
                   (gen structure)
                   (point-struct)
                   (store-bytes value offset))))
  :hold-all-p t
  :stops-p t
  :takes '(:mutate :take))

(defmethod free-forms-of ((kind (eql :struct)) type name)
  (let* ((info (gethash (second type) (program-structs *program*)))
         (owned (loop for (nil field-type offset) in (struct-info-fields info)
                      when (owned-type-p field-type)
                        collect (cons (free-routine field-type) offset)))
         (cell (label "~A-CELL" name)))
    (values
     (+ 1 (loop for (routine) in owned maximize (routine-depth routine) into most
                finally (return (max 1 (or most 0)))))
     (append (list "%HEAP-P" "%POINT" "%POINT-DE"
                   (head-routine (struct-info-size info)))
             (mapcar #'car owned))
     `(,(label "~A" name)
       ,@(only-on-heap)
       ,@(when owned
           `((ld i ,cell)
             (ld [i] v1)
             ,@(loop for (routine . offset) in owned
                     append `((ld i ,cell)
                              (ld v1 [i])
                              (call %point)
                              ,@(unless (zerop offset) `((ld vf ,offset) (add i vf)))
                              (ld v1 [i])
                              (call ,(routine-label routine))))
             (ld i ,cell)
             (ld v1 [i])))
       (ld vd v0)
       (ld ve v1)
       ,@(give-back (struct-info-size info))
       (ret)
       ,@(when owned `(,cell (bytes 0 0)))))))

;;; --- Arrays -------------------------------------------------------------
;;;
;;; A fixed number of elements, one after another. The elements are numbers.

(defun array-of (node)
  "The type of NODE, which has to be an array whose size is known."
  (let ((type (prune (node-type node))))
    (unless (and (consp type) (eq (first type) :array))
      (refuse 'type-mismatch (node-form node)
              "This is ~A, and an array is wanted." (type-words type)
              :found type))
    type))

(defun array-bytes (type)
  (* (third type) (type-size (second type))))

(define-special-function "MAKE-ARRAY" (form context)
  (with-parts (size &key (initial-element 0) element-type) ((rest form) form)
    (let ((size (let ((size (as-given size)))
                  (if (quoted-p size) (second size) size))))
      ;; The size may be a list of the one number, as Common Lisp has it.
      (when (consp size)
        (unless (and (proper-list-p size) (null (rest size)))
          (refuse 'malformed-form form
                  "An array has one size, a number or a list of one number, ~
                   and ~S is neither."
                  size))
        (setf size (first size)))
      (let ((count (constant-form-value size form))
            (element (if element-type
                         (parse-type (if (quoted-p element-type)
                                         (second element-type)
                                         element-type)
                                     form)
                         (make-tvar)))
            (initial (convert initial-element)))
        (unless (<= 1 count 32767)
          (refuse 'too-many form "An array has from 1 to 32767 elements."
                  :limit 32767 :count count))
        (unify element (node-type initial) form)
        (unify (make-integer-tvar) element form)
        (make-primitive :name "%MAKE-ARRAY" :arguments (list initial) :form form
                        :type (list :array element count))))))

(define-primitive "%MAKE-ARRAY" (1)
  :generator
  (lambda (node)
    (let* ((type (resolve (node-type node)))
           (size (type-size (second type)))
           (initial (first (primitive-arguments node)))
           (loop (make-label "FILL")))
      (call-routine (alloc-routine (block-size (array-bytes type))))
      (point)
      ;; Fill it, counting the elements down in V0:V1. Where the block is
      ;; stays in the instruction that points at it.
      (let ((registers (fetch initial size :copy t)))
        ;; Reading a variable that is kept in memory points I at it, and
        ;; the array is filled through I: so I is put back at the block.
        (repoint)
        (load-constant (third type) 2)
        (emit-label loop)
        (emit 'save (v (first registers)) (v (first (last registers))))
        (emit 'ld 'vf size)
        (emit 'add 'i 'vf)
        (emit 'ld (v +vc+) 1)
        (emit 'sub (v 1) (v +vc+))
        (emit 'se 'vf 1)
        (emit 'add (v 0) 255)
        (emit 'ld (v +vc+) (v 0))
        (emit 'or (v +vc+) (v 1))
        (emit 'se (v +vc+) 0)
        (emit 'jp loop))
      (emit 'ld 'i '%point-address)
      (emit 'ld (v 1) '[i])))
  :hold-all-p t
  :gives :fresh
  :pure-p t)

(defun gen-index-check (registers length)
  "Stop the program unless the index in REGISTERS, high byte first, is less
than LENGTH, how many elements the array has. Nothing is made where the
index is of a type that can't pass the end. The index is left in VD:VE,
or in VE, for the stop to show."
  (let* ((last (- length 1))
         (high (ldb (byte 8 8) last))
         (low (ldb (byte 8 0) last))
         (wide-p (rest registers)))
    (unless (>= last (if wide-p 65535 255))
      (use-routine "%STOP")
      (unless (eql (first (last registers)) +ve+)
        (emit 'ld (v +ve+) (v (first (last registers)))))
      (when (and wide-p (not (eql (first registers) +vd+)))
        (emit 'ld (v +vd+) (v (first registers))))
      (let ((inside (make-label)))
        (when wide-p
          (cond ((zerop high)
                 (emit 'se (v +vd+) 0)
                 (emit 'jp '%out-of-bounds))
                (t
                 ;; Past the end if the high byte is more than the last
                 ;; index has, inside if it is less.
                 (emit 'ld (v +vc+) high)
                 (emit 'sub (v +vc+) (v +vd+))
                 (emit 'se 'vf 1)
                 (emit 'jp '%out-of-bounds)
                 (emit 'se (v +vc+) 0)
                 (emit 'jp inside))))
        (emit 'ld (v +vc+) low)
        (emit 'sub (v +vc+) (v +ve+))
        (emit 'se 'vf 1)
        (emit 'jp (if wide-p '%out-of-bounds '%out-of-bounds-8))
        (when (and wide-p (plusp high))
          (emit-label inside))))))

(defun gen-element-address (array index)
  "Point I at the element of ARRAY numbered INDEX, which is simple. An
index outside the array stops the program. One that is known now and
outside it stops the program too, and is not refused: the form may be
one that a test keeps the program from, which the compiler can't always
see, as where a function that looks at its index first is put in place
with an index written out."
  (let* ((type (resolve (node-type array)))
         (size (type-size (second type)))
         (length (third type)))
    (multiple-value-bind (value known) (constant-value index)
      (when (and known (not (< -1 value length)))
        (gen-effect array)
        (use-routine "%STOP")
        ;; What is shown is a number of 16 bits: one past that is shown
        ;; as the most there is, and not as one inside the array.
        (load-constant (if (minusp value) (ldb (byte 16 0) value) (min value 65535))
                       2 +vd+)
        (emit 'jp '%out-of-bounds)
        (return-from gen-element-address)))
    (gen array)
    (multiple-value-bind (value known) (constant-value index)
      (cond (known
             (let ((offset (* value size)))
               (unless (zerop offset)
                 (load-constant offset 2 +vd+)
                 (emit 'add (v 1) (v +ve+))
                 (emit 'add (v 0) 'vf)
                 (emit 'add (v 0) (v +vd+)))))
            (t
             (let ((registers (fetch index (node-size index))))
               (gen-index-check registers length)
               (dotimes (i size)
                 (emit 'add (v 1) (v (first (last registers))))
                 (emit 'add (v 0) 'vf)
                 (when (rest registers)
                   (emit 'add (v 0) (v (first registers)))))))))
    (point)))

(defun type-element (node)
  (destructuring-bind (array index &rest more) (primitive-arguments node)
    (declare (ignore more))
    (unify (make-integer-tvar) (node-type index) (node-form index))
    (when (signed-type-p (node-type index))
      (refuse 'type-mismatch (node-form index)
              "An array is not counted along with a number that has a sign."))
    (second (array-of array))))

(define-primitive "AREF" (2)
  :typer (lambda (node) (setf (node-type node) (type-element node)))
  :generator (lambda (node)
               (destructuring-bind (array index) (primitive-arguments node)
                 (gen-element-address array index)
                 (load-bytes (node-size node))))
  :hold-all-p t
  :pure-p t
  :stops-p t)

(define-primitive "%SET-AREF" (3)
  :typer (lambda (node)
           (let ((value (third (primitive-arguments node))))
             (unify (type-element node) (node-type value) (node-form value))
             (setf (node-type node) :void)))
  :generator (lambda (node)
               (destructuring-bind (array index value) (primitive-arguments node)
                 (gen-element-address array index)
                 (store-bytes value 0)))
  :hold-all-p t
  :takes '(:mutate :borrow))

(define-setter aref (array index) (value) `(%set-aref ,array ,index ,value))

;;; How long an array is, is in its type, and the array itself is not
;;; looked at. It is a function all the same: its argument is worked out,
;;; for whatever that does. Where the argument is only a name there is
;;; nothing to work out, and the length is a number known when the program
;;; is compiled.
(define-primitive "ARRAY-LENGTH" (1)
  :typer (lambda (node)
           (let ((count (third (array-of (first (primitive-arguments node))))))
             (setf (node-type node) (make-integer-tvar count))))
  :teller (lambda (node)
            (let ((array (first (primitive-arguments node))))
              (if (typep array '(or literal address reference))
                  (values (third (array-of array)) t)
                  (values nil nil))))
  :generator (lambda (node)
               (let ((array (first (primitive-arguments node))))
                 (gen-effect array)
                 (load-constant (third (array-of array)) (node-size node))))
  :pure-p t)

(defmethod free-forms-of ((kind (eql :array)) type name)
  (let ((size (block-size (array-bytes type))))
    (values 2
            (list "%HEAP-P" "%POINT-DE" (head-routine size))
            `(,(label "~A" name)
              ,@(only-on-heap)
              (ld vd v0)
              (ld ve v1)
              ,@(give-back size)
              (ret)))))

;;; --- Sprites ------------------------------------------------------------

(defun sprite-bytes (rows form)
  "The bytes of a sprite drawn as ROWS, how many rows it has, and how many
planes."
  (unless (every #'stringp rows)
    (refuse 'malformed-form form "The rows of a sprite are strings."))
  (let* ((width (length (first rows)))
         (count (length rows))
         (characters (remove-duplicates (apply #'concatenate 'string rows)))
         (planes (if (intersection (coerce characters 'list) '(#\1 #\2 #\3)) 2 1)))
    (unless (and (every (lambda (row) (= width (length row))) rows)
                 (or (and (= width 8) (<= 1 count 15))
                     (and (= width 16) (= count 16))))
      (refuse 'malformed-form form
              "A sprite is from 1 to 15 rows of 8, or 16 rows of 16."))
    (let ((allowed (if (= planes 2) ".123" ".#")))
      (dolist (character (coerce characters 'list))
        (unless (find character allowed)
          (refuse 'malformed-form form
                  "A sprite is drawn with . and #, or with . 1 2 and 3 for two ~
                   planes, and this has ~S." character))))
    (flet ((plane (lit)
             (loop for row in rows
                   append (loop for start from 0 below width by 8
                                collect (loop for at from start below (+ start 8)
                                              for bit downfrom 7
                                              sum (if (find (char row at) lit)
                                                      (ash 1 bit)
                                                      0))))))
      (values (if (= planes 2)
                  (append (plane "13") (plane "23"))
                  (plane "#"))
              count planes))))

(define-definer ("DEFSPRITE" :kind "VALUE") (form library-p)
  (with-parts (name &rest rows) ((rest form) form)
    (unless (and name (symbolp name) rows)
      (refuse 'malformed-form form "DEFSPRITE takes a name, then the rows."))
    (check-variable-name name form :global t)
    (let ((*definition* name))
      (multiple-value-bind (bytes count planes) (sprite-bytes rows form)
        (let ((label (make-label "SPRITE"))
              (type (list :sprite count planes)))
          (when (= planes 2) (setf (program-planes-p *program*) t))
          (push (cons label bytes) (program-data *program*))
          (setf (gethash name (program-constants *program*))
                (lambda (form) (make-address :label label :type type :form form))))))))

;;; What kind a sprite is, is read from its type, which may not be known
;;; until the whole program has been looked at: a parameter's is found from
;;; what it is called with. So these are worked out when they are asked for.

;;; They are functions all the same: an argument that is more than a name
;;; is worked out, for whatever that does.

(defun sprite-type-of (node)
  "The type of the sprite that NODE, a call of one of these, is given, or
NIL if it isn't known to be one."
  (let ((type (prune (node-type (first (primitive-arguments node))))))
    (and (consp type) (eq (first type) :sprite) type)))

(defun sprite-teller (function)
  (lambda (node)
    (let ((type (sprite-type-of node)))
      (if (and type
               (typep (first (primitive-arguments node))
                      '(or literal address reference)))
          (values (funcall function type) t)
          (values nil nil)))))

(defun sprite-generator (function)
  (lambda (node)
    (let ((type (sprite-type-of node)))
      (unless type
        (refuse 'not-constant (node-form node)
                "What kind of sprite this is isn't known: it is ~A. Say its ~
                 type, as in (declare (type (sprite 8) name))."
                (type-words (node-type (first (primitive-arguments node))))))
      (gen-effect (first (primitive-arguments node)))
      (load-constant (funcall function type) (node-size node)))))

(defmacro define-sprite-tellers (&body rows)
  "Each of ROWS is (name type function): a primitive that tells something
of a sprite, of TYPE, which FUNCTION reads from the sprite's own type."
  `(progn
     ,@(loop for (name type function) in rows
             collect `(define-primitive ,name (1)
                        :typer (lambda (node) (setf (node-type node) ,type))
                        :teller (sprite-teller ,function)
                        :generator (sprite-generator ,function)
                        :pure-p t))))

(define-sprite-tellers
  ("SPRITE-ROWS"    :u8      #'second)
  ("SPRITE-PLANES"  :u8      #'third)
  ("SPRITE-LARGE-P" :boolean (lambda (type) (if (= 16 (second type)) 1 0))))

;;; --- Planes -------------------------------------------------------------
;;;
;;; A program that never draws in the second plane has no PLANE instruction
;;; in it at all.

(define-primitive "%PLANE" (1)
  :typer (lambda (node) (setf (node-type node) :void))
  :generator (lambda (node)
               (when (program-planes-p *program*)
                 (multiple-value-bind (planes known)
                     (constant-value (first (primitive-arguments node)))
                   (unless known
                     (refuse 'not-constant (node-form node)
                             "Which planes to draw in has to be known when the ~
                              program is compiled."))
                   (emit 'plane planes)))))

(defun second-plane-p (node)
  "Whether NODE sets the planes to anything but the first."
  (and (primitive-p node)
       (string= "%PLANE" (primitive-name node))
       (multiple-value-bind (planes known)
           (constant-value (first (primitive-arguments node)))
         (not (and known (= planes 1))))))

(define-primitive "%ALL-PLANES" (0)
  :typer (lambda (node) (setf (node-type node) :void))
  :generator (lambda (node)
               (declare (ignore node))
               (when (program-planes-p *program*) (emit 'plane 3))))

(define-primitive "%MASK" (1)
  ;; The least number that is all ones in binary and not less than N - 1.
  :typer #'type-arithmetic
  :folder (lambda (values)
            (values (1- (ash 1 (integer-length (1- (max 1 (first values)))))) t))
  :generator (lambda (node)
               (refuse 'not-constant (node-form node)
                       "RANDOM takes a number that is known when the program ~
                        is compiled."))
  :pure-p t)
