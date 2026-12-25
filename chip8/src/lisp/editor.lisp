;;;; A program as a Lisp file. In the package XO-LISP-USER, DEFUN, DEFVAR,
;;;; DEFSTRUCT and the rest are macros of this compiler's, so compiling a
;;;; file of them in the editor, or one definition, checks the program, and
;;;; what is refused comes back as a note of the Common Lisp compiler at
;;;; the form that is wrong.
;;;;
;;;;     (in-package #:xo-lisp-user)
;;;;     (defprogram snake)
;;;;     (defun main () ...)
;;;;     (build-rom "snake.ch8")
(in-package #:xo-lisp)

(defpackage #:xo-lisp-user
  (:use #:cl)
  (:shadow #:defun #:defmacro #:defvar #:defparameter #:defconstant
           #:declaim #:defstruct #:deftype)
  (:import-from #:xo-lisp #:move #:asm #:owned #:mutable #:defsprite #:sprite
                #:defprogram #:build-rom)
  (:documentation "Where a program is written, and where one in a file is
read."))

(defvar *editing* '()
  "The definitions of the program being written, in order: (key form place).")

(defvar *reported* '()
  "What has been reported of them: (definition . message).")

(defun definition-name (form)
  (let ((name (second form)))
    (if (or (symbolp name) (and (consp name) (named-p (first name) "SETF")))
        name
        nil)))

(defun definition-key (form)
  "What tells one definition from another: defining it again replaces it."
  (let ((word (symbol-name (first form))))
    (cond ((string= word "DECLAIM") (list word (rest form)))
          ((member word '("DEFVAR" "DEFPARAMETER" "DEFCONSTANT" "DEFSPRITE")
                   :test #'string=)
           (list "VALUE" (definition-name form)))
          (t (list word (definition-name form))))))

(defun start-program ()
  (setf *editing* '()
        *reported* '())
  nil)

(defun note-definition (form &optional place)
  "Make FORM one of the definitions of the program being written."
  (let* ((key (definition-key form))
         (found (find key *editing* :key #'first :test #'equal)))
    (if found
        (setf (second found) form
              (third found) place)
        (setf *editing* (append *editing* (list (list key form place)))))
    ;; What was said of it before is said again if it is still so.
    (setf *reported* (remove (definition-name form) *reported*
                             :key #'car :test #'equal))
    (definition-name form)))

(defun check-editing (&key (main "MAIN") partial)
  "The refusals of the program being written."
  (let ((*places* (make-hash-table :test #'eq)))
    (loop for (nil form place) in *editing*
          do (setf (gethash form *places*) place))
    (check-program (mapcar #'second *editing*) :main main :partial partial)))

(defun source-place ()
  "The file being compiled and which of its forms, if that can be told."
  #+sbcl
  (ignore-errors
   (let ((location (sb-c::make-definition-source-location)))
     (and (sb-c:definition-source-location-namestring location)
          (list (sb-c:definition-source-location-namestring location)
                (sb-c:definition-source-location-toplevel-form-number location)))))
  #-sbcl nil)

(defmacro at-source ((refusal whole) &body body)
  "Do BODY so that what it signals is reported at the form REFUSAL is
about, if that is part of WHOLE, and at WHOLE if not."
  #+sbcl `(sb-ext:with-current-source-form ((refusal-form ,refusal)
                                            (refusal-within ,refusal)
                                            ,whole)
            ,@body)
  #-sbcl `(progn ,refusal ,whole ,@body))

(defun report-refusals (refusals whole &key final)
  "Signal what of REFUSALS has not been reported yet, at WHOLE, the form
being compiled. A function that is not defined is no mistake until FINAL."
  (let ((new (remove-if
              (lambda (refusal)
                (or (and (not final) (typep refusal 'unknown-function))
                    (member (cons (refusal-definition refusal)
                                  (refusal-message refusal))
                            *reported* :test #'equal)))
              refusals)))
    (dolist (refusal new)
      (push (cons (refusal-definition refusal) (refusal-message refusal))
            *reported*))
    (cond (new
           (dolist (refusal (rest new))
             (at-source (refusal whole) (warn "~A" refusal)))
           (at-source ((first new) whole) (error (first new))))
          ((and final refusals)
           (error "The program has mistakes, which were reported at their ~
                   definitions, and no ROM was made. The first: ~A"
                  (first refusals))))))

(defun define-in-editor (whole)
  "What a definition's macro does: note it, check the program as it now
stands, and expand to a form that notes it again when the file is loaded."
  (let ((place (source-place)))
    (note-definition whole place)
    (report-refusals (check-editing :partial t) whole)
    `(note-definition ',whole ',place)))

(defmacro define-definition-macros (&rest names)
  `(progn
     ,@(loop for name in names
             collect `(defmacro ,name (&whole whole &rest rest)
                        (declare (ignore rest))
                        (define-in-editor whole)))))

(define-definition-macros
  xo-lisp-user::defun xo-lisp-user::defmacro xo-lisp-user::defvar
  xo-lisp-user::defparameter xo-lisp-user::defconstant xo-lisp-user::declaim
  xo-lisp-user::defstruct xo-lisp-user::deftype defsprite)

(defmacro defprogram (name)
  "Begin the program called NAME: forget the definitions of the one before."
  (declare (ignore name))
  (start-program)
  '(start-program))

(defun write-rom (path &key (main "MAIN") source)
  "Compile the program being written, and write its ROM to PATH, which is
taken from where SOURCE is."
  (let* ((compiled (let ((*places* (make-hash-table :test #'eq)))
                     (loop for (nil form place) in *editing*
                           do (setf (gethash form *places*) place))
                     (compile-program (mapcar #'second *editing*) :main main)))
         (output (merge-pathnames (or path (make-pathname :type "ch8"))
                                  (or source *default-pathname-defaults*))))
    (with-open-file (stream output :direction :output :if-exists :supersede
                                   :element-type '(unsigned-byte 8))
      (write-sequence (compiled-bytes compiled) stream))
    (format t "~&; ~A: ~D bytes.~%" output (length (compiled-bytes compiled)))
    (values output compiled)))

(defmacro build-rom (&whole whole &optional path (main "MAIN"))
  "Compile the program, and when the file is loaded write its ROM to PATH,
beside the file. What takes the whole program to find is reported here."
  (report-refusals (check-editing :main main) whole :final t)
  `(write-rom ,path :main ,main
                    :source ,(or *compile-file-truename* *load-truename*)))
