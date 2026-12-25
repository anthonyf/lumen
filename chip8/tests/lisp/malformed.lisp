;;;; Forms that are not written as they should be, and programs too big.
(in-package #:xo-lisp/tests)

(tests-of "malformed")

(define-refusal-tests
  ("coerce with no type"                (coerce 1) xo-lisp:malformed-form)
  ("quote with nothing"                 (quote) xo-lisp:malformed-form)
  ("make-array with no size"            (make-array) xo-lisp:malformed-form)
  ("make-array with a name it hasn't"   (let ((a (make-array 4 :foo 1))) (aref a 0)) xo-lisp:malformed-form)
  ("move of two things"                 (let ((x 1)) (move x x)) xo-lisp:malformed-form)
  ("a structure with no name"           ((defstruct) (defun main () 0)) xo-lisp:malformed-form)
  ("a variable with no name"            ((defvar) (defun main () 0)) xo-lisp:malformed-form)
  ("a type with no body"                ((deftype small) (defun main () 0)) xo-lisp:malformed-form)
  ("a sprite whose row is not a string" ((defsprite s 5) (defun main () 0)) xo-lisp:malformed-form)
  ("a macro that expands to itself"
   ((defmacro m () '(m)) (defun main () (m)))
   xo-lisp:malformed-form))

(define-test "more global variables than there is memory for"
  (refused `(,@(loop for i below 130
                     collect `(defvar ,(intern (format nil "*V~D*" i) '#:xo-lisp/tests)
                                1000))
             (defun main () 0))
           'xo-lisp:too-big))

(define-refusal-tests
  ("a macro outside a function that goes on expanding to itself"
   ((defmacro again () '(again))
    (again)
    (defun main () 1))
   xo-lisp:malformed-form))
