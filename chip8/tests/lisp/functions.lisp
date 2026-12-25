;;;; Functions kept as values: in a variable, a parameter, or a field of a
;;;; structure, and called from there.
(in-package #:xo-lisp/tests)

(tests-of "functions")

(define-run-tests
  ("a function given to a function that isn't inline, and called twice"
   ((defun square (n) (* n n))
    (defun twice (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f (funcall f n)))
    (defun main () (twice #'square 3)))
   81)
  ("which of two functions is called is found when the program runs"
   ((defun square (n) (* n n))
    (defun next (n) (+ n 1))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun main () (+ (call-it #'square 3) (call-it #'next 3))))
   13)
  ("a function kept in a variable, and another put in its place"
   ((defun square (n) (* n n))
    (defun next (n) (+ n 1))
    (defun main ()
      (let ((f #'square) (total 0))
        (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
        (dotimes (i 2)
          (setq total (+ total (funcall f 4)))
          (setq f #'next))
        total)))
   21)
  ("functions of two types are kept apart"
   ((defun square (n) (* n n))
    (defun sum (a b) (+ a b))
    (defun one (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun two (f a b)
      (declare (type (function ((unsigned-byte 8) (unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f a b))
    (defun main () (+ (one #'square 5) (two #'sum 1 2))))
   28)
  ("a variable that holds no function is false"
   ((defun square (n) (* n n))
    (defun maybe (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (if f (funcall f n) 7))
    (defun main () (+ (maybe #'square 3) (maybe nil 3))))
   16))

;;; A structure whose fields are functions that take the structure: each
;;; one made can do the same thing its own way.

(define-heap-tests
  ("a structure that holds the function to call with it"
   ((defstruct shape
      (area nil :type (function (shape) (unsigned-byte 8)))
      (side 0 :type (unsigned-byte 8)))
    (defun square-area (s) (* (shape-side s) (shape-side s)))
    (defun strip-area (s) (+ (shape-side s) 1))
    (defun area (s) (funcall (shape-area s) s))
    (defun main ()
      (let ((a (make-shape :area #'square-area :side 3))
            (b (make-shape :area #'strip-area :side 3)))
        (+ (* 10 (area a)) (area b)))))
   94 4)
  ("a function called through a field may change the structure, if it says so"
   ((defstruct counter
      (step nil :type (function (counter)))
      (count 0 :type (unsigned-byte 8)))
    (defun by-one (c) (declare (mutable c)) (incf (counter-count c)))
    (defun by-ten (c) (declare (mutable c)) (setf (counter-count c) (+ 10 (counter-count c))))
    (defun main ()
      (let ((a (make-counter :step #'by-one))
            (b (make-counter :step #'by-ten)))
        (dotimes (i 3)
          (funcall (counter-step a) a)
          (funcall (counter-step b) b))
        (+ (counter-count a) (counter-count b)))))
   33 4)
  ("what a function called through a value gives back may be part of what it was lent"
   ((defun rest-of (xs) (cdr xs))
    (defun through (f xs)
      (declare (type (function ((list (unsigned-byte 8))) (list (unsigned-byte 8))) f))
      (funcall f xs))
    (defun main ()
      (let ((xs (list 1 2 3)))
        (car (through #'rest-of xs)))))
   2 12))

(define-refusal-tests
  ("a call through a variable whose type isn't said"
   ((defun apply-it (f x) (funcall f x))
    (defun square (n) (* n n))
    (defun main () (apply-it #'square 2)))
   xo-lisp:type-mismatch)
  ("a call through a value with too few arguments"
   ((defun sum (a b) (+ a b))
    (defun main ()
      (let ((f #'sum))
        (declare (type (function ((unsigned-byte 8) (unsigned-byte 8)) (unsigned-byte 8)) f))
        (funcall f 1))))
   xo-lisp:malformed-form)
  ("the value of a function there isn't"
   (let ((f #'nothing)) f)
   xo-lisp:unknown-function nothing)
  ("a call through a type of function the program keeps none of"
   ((defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun main () (call-it nil 1)))
   xo-lisp:unknown-function)
  ("a function of the wrong type put in a field"
   ((defstruct shape
      (area nil :type (function (shape) (unsigned-byte 8))))
    (defun sum (a b) (+ a b))
    (defun main () (let ((s (make-shape :area #'sum))) 0)))
   xo-lisp:type-mismatch)
  ("a function that keeps what it is given can't be kept as a value yet"
   ((defun eat (xs) (declare (owned xs)) (car xs))
    (defun main () (let ((f #'eat)) 0)))
   xo-lisp:not-built)
  ("a lambda can't be kept as a value yet"
   (let ((f (lambda (x) x))) 0)
   xo-lisp:not-built)
  ("a function kept as a value can't call through a value of its own type"
   ((defun again (n)
      (let ((f #'again))
        (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
        (if (= n 0) 0 (+ 1 (funcall f (- n 1))))))
    (defun main () (again 3)))
   xo-lisp:recursion)
  ("what a call through a value gives back can't outlast what it was lent"
   ((defun rest-of (xs) (cdr xs))
    (defun through (f xs)
      (declare (type (function ((list (unsigned-byte 8))) (list (unsigned-byte 8))) f))
      (funcall f xs))
    (defun main ()
      (let ((r nil))
        (let ((xs (list 1 2 3)))
          (setq r (through #'rest-of xs)))
        (car r))))
   xo-lisp:borrow-outlives xs))
