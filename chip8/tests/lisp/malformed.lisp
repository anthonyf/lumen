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
  ("a structure named as Lisp names something"
   ((defstruct pop (x 0 :type (unsigned-byte 8))) (defun main () 0))
   xo-lisp:malformed-form)
  ("a structure named by a keyword"
   ((defstruct :thing (x 0 :type (unsigned-byte 8))) (defun main () 0))
   xo-lisp:malformed-form)
  ("a structure named by a keyword that a refusal knows"
   ((defstruct :about (x 0 :type (unsigned-byte 8))) (defun main () 0))
   xo-lisp:malformed-form nil "can't be called :ABOUT")
  ("a structure named by a name in no package"
   ((defstruct #:thing (x 0 :type (unsigned-byte 8))) (defun main () 0))
   xo-lisp:malformed-form)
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

(define-refusal-tests
  ("what the design has and the compiler doesn't yet is its own kind of refusal"
   ((defun f (a b) (declare (type (signed-byte 16) a b)) (floor a b))
    (defun main () (f 7 -2)))
   xo-lisp:not-built)
  ("a SETF function name with nothing after SETF"
   (let ((f (function (setf)))) 0)
   xo-lisp:malformed-form nil "doesn't name a function")
  ("a SETF function name of a number"
   (let ((f (function (setf 3)))) 0)
   xo-lisp:malformed-form nil "doesn't name a function")
  ("a SETF function name with too much in it"
   (let ((f (function (setf car extra)))) 0)
   xo-lisp:malformed-form nil "doesn't name a function")
  ("a LAMBDA in FUNCTION with no list of parameters"
   (let ((f (function (lambda 42)))) 0)
   xo-lisp:malformed-form nil "doesn't name a function")
  ("a function kept as a value is of that kind"
   (let ((f (lambda (x) x))) (funcall f 1))
   xo-lisp:not-built)
  ("a let with a binding of three parts"
   (let ((x 1 2)) x)
   xo-lisp:malformed-form)
  ("a parameter with a default and more"
   ((defun f (&optional (a 1 2 3)) a) (defun main () (f)))
   xo-lisp:malformed-form)
  ("a sprite type with too many parts"
   ((defun f (s) (declare (type (sprite 8 1 1) s)) 0) (defun main () 0))
   xo-lisp:malformed-form))

(define-refusal-tests
  ("a type of the program's given the wrong parts"
   ((deftype small (bits) (list 'unsigned-byte bits))
    (defun main () (the (small) 0)))
   xo-lisp:malformed-form)
  ("function with nothing"      (function) xo-lisp:malformed-form nil "parts it takes")
  ("function of two things"     (function car cdr) xo-lisp:malformed-form nil "parts it takes")
  ("function of a number"       (function 3) xo-lisp:malformed-form nil "name a function")
  ("a lambda with nothing"      (lambda) xo-lisp:malformed-form nil "parts it takes")
  ("a lambda with no parameters list" (lambda 42) xo-lisp:malformed-form nil "list of parameters"))

(define-refusal-tests
  ("funcall of a number"   (funcall 3) xo-lisp:malformed-form nil "is not a function")
  ("funcall of a string"   (funcall "f" 1) xo-lisp:malformed-form nil "is not a function")
  ("funcall of nil"        (funcall nil) xo-lisp:malformed-form nil "is not a function"))
