;;;; XO-Lisp: a small Lisp that compiles to programs for XO-CHIP. The design
;;;; is in docs/lisp-design.md, and this is the compiler it describes. It
;;;; runs here, in Common Lisp; only what it makes runs on the machine.
;;;;
;;;;     source --macroexpand--> core forms --compile--> assembler forms
;;;;            --chip8:assemble--> bytes
;;;;
;;;; A program is a list of forms: DEFUN, DEFMACRO, DEFVAR and the rest. The
;;;; words of the language are told by their names, whatever package they
;;;; are read in, as the assembler's are.
(defpackage #:xo-lisp
  (:use #:cl)
  (:nicknames #:xo)
  (:export #:compile-program #:compiled #:compiled-bytes #:compiled-assembly
           #:compiled-labels #:compiled-functions #:compiled-variables
           #:compiled-result
           #:read-program #:compile-rom #:check-program
           #:defprogram #:build-rom #:unknown-function
           ;; words of the language that Common Lisp doesn't have
           #:move #:asm #:owned #:mutable #:defsprite #:sprite #:long
           ;; and those of the design that the compiler doesn't take yet
           #:resident #:together #:preload #:defsound #:deffont
           ;; what a program is refused with
           #:xo-lisp-error #:refusal-form #:refusal-definition #:refusal-place
           #:refusal-about #:refusal-message #:refusal-within
           #:malformed-form #:unknown-name #:type-mismatch
           #:used-after-move #:borrow-conflict #:move-missing #:borrow-outlives
           #:recursion #:recursion-loop #:calls-too-deep #:calls-chain
           #:not-constant #:too-many #:too-big #:missing-character
           #:bad-assembly #:bad-assembly-cause))
(in-package #:xo-lisp)

;;; --- What a program is refused with -------------------------------------

(defvar *definition* nil
  "The name of the definition being compiled, for a refusal to carry.")

(defvar *place* nil
  "Where the definition being compiled was written, if that is known.")

(defvar *within* nil
  "The innermost form, of those that are lists, that is being looked at. A
refusal about a name alone carries it, so that the editor has a place to
go to: only a list can be found again in the file.")

(define-condition xo-lisp-error (error)
  ((form :initarg :form :initform nil :reader refusal-form)
   (definition :initarg :definition :initform nil :reader refusal-definition)
   (place :initarg :place :initform nil :reader refusal-place)
   (about :initarg :about :initform nil :reader refusal-about)
   (within :initarg :within :initform nil :reader refusal-within)
   (message :initarg :message :initform "" :reader refusal-message))
  (:report (lambda (condition stream)
             (let ((*print-circle* t) (*print-pretty* nil))
               (format stream "~@[In ~A~]~@[, in ~A~]~:[~;: ~]~A~@[~%  ~S~]"
                       (refusal-definition condition)
                       (and (refusal-definition condition)
                            (first (refusal-place condition)))
                       (refusal-definition condition)
                       (refusal-message condition)
                       (refusal-form condition))))))

(defmacro define-refusals (&body classes)
  "Each of CLASSES is (name documentation slot ...), a kind of XO-LISP-ERROR.
A slot is (name reader)."
  `(progn
     ,@(loop for (name documentation . slots) in classes
             collect `(define-condition ,name (xo-lisp-error)
                        ,(loop for (slot reader) in slots
                               collect `(,slot :initarg ,(intern (symbol-name slot) :keyword)
                                               :initform nil :reader ,reader))
                        (:documentation ,documentation)))))

(define-refusals
  (malformed-form "A form is not written as the language has it.")
  (unknown-name "A variable or function is not defined.")
  (type-mismatch "A value is not of the type wanted."
   (wanted mismatch-wanted) (found mismatch-found))
  (used-after-move "A variable is used after it was moved."
   (moved-at moved-at))
  (borrow-conflict "Something is changed, moved or freed while it is borrowed."
   (borrower conflict-borrower))
  (move-missing "An owned parameter is given a value without MOVE.")
  (borrow-outlives "A borrow would outlast what it borrows.")
  (recursion "A function could be entered while it waits."
   (calls recursion-loop))
  (calls-too-deep "The longest chain of calls is more than the machine holds."
   (chain calls-chain))
  (not-constant "A number that goes into an instruction is not known when compiled.")
  (too-many "A limit of the design is passed."
   (limit too-many-limit) (count too-many-count))
  (too-big "The program, or a part kept together, doesn't fit.")
  (missing-character "A string has a character its font lacks.")
  (bad-assembly "The assembler refused what an ASM form came to."
   (cause bad-assembly-cause)))

(define-condition unknown-function (unknown-name) ()
  (:documentation "A function is not defined. In a file that is still being
written it may be, further on."))

(defun refuse (class form control &rest arguments)
  "Refuse the program: signal CLASS about FORM. ARGUMENTS are for CONTROL,
and after them can come keywords for the slots of CLASS."
  (let* ((cut (position-if (lambda (argument)
                             (member argument '(:about :calls :chain :wanted :found
                                                :cause :moved-at :borrower :limit
                                                :count)))
                           arguments))
         (for-message (if cut (subseq arguments 0 cut) arguments))
         (initargs (and cut (subseq arguments cut))))
    (apply #'error class
           :form form :definition *definition* :place *place*
           :within *within*
           :message (apply #'format nil control for-message)
           initargs)))

;;; --- Small things used everywhere ---------------------------------------

(defun named-p (thing &rest names)
  "Whether THING is a symbol with one of NAMES, in any package."
  (and (symbolp thing)
       (member (symbol-name thing) names :test #'string=)
       t))

(defun proper-list-p (thing)
  (and (listp thing) (handler-case (list-length thing) (error () nil)) t))
