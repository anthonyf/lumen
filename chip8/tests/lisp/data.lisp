;;;; Structures and arrays.
(in-package #:xo-lisp/tests)

(tests-of "data")

(define-heap-tests
  ("a structure and its fields"
   ((defstruct player
      (x 0 :type (unsigned-byte 8))
      (y 0 :type (unsigned-byte 8))
      (score 0 :type (unsigned-byte 16)))
    (defun main ()
      (let ((p (make-player :x 10 :score 500)))
        (+ (player-score p) (coerce (+ (player-x p) (player-y p)) '(unsigned-byte 16))))))
   510 4)
  ("setf and incf of a field"
   ((defstruct player
      (x 0 :type (unsigned-byte 8))
      (score 0 :type (unsigned-byte 16)))
    (defun main ()
      (let ((p (make-player)))
        (setf (player-x p) 20)
        (incf (player-score p) 300)
        (incf (player-score p) 300)
        (+ (player-score p) (coerce (player-x p) '(unsigned-byte 16))))))
   620 3)
  ("a structure is freed, and its block used again"
   ((defstruct point (x 0 :type (unsigned-byte 8)) (y 0 :type (unsigned-byte 8)))
    (defun main ()
      (let ((total 0))
        (dotimes (i 20)
          (let ((p (make-point :x i :y 1)))
            (incf total (point-y p))))
        total)))
   20 2)
  ("a structure owns the list in its field"
   ((defstruct bag
      (count 0 :type (unsigned-byte 8))
      (items nil :type (list (unsigned-byte 8))))
    (defun main ()
      (let ((total 0))
        (dotimes (i 10)
          (let ((b (make-bag :count 2 :items (list 1 2))))
            (incf total (second (bag-items b)))))
        total)))
   20 11)
  ("setting a field that owns something frees what was there"
   ((defstruct bag (items nil :type (list (unsigned-byte 8))))
    (defun main ()
      (let ((b (make-bag :items (list 1 2))))
        (dotimes (i 10)
          (setf (bag-items b) (list i i)))
        (car (bag-items b)))))
   9 18)
  ("a function is lent a structure to change"
   ((defstruct point (x 0 :type (unsigned-byte 8)) (y 0 :type (unsigned-byte 8)))
    (defun step-right (p) (declare (mutable p)) (incf (point-x p)))
    (defun main ()
      (let ((p (make-point :x 5)))
        (step-right p)
        (step-right p)
        (point-x p))))
   7 2)
  ("a list of structures"
   ((defstruct point (x 0 :type (unsigned-byte 8)) (y 0 :type (unsigned-byte 8)))
    (defun main ()
      (let ((total 0))
        (dotimes (i 5)
          (let ((ps (list (make-point :x 1) (make-point :x 2) (make-point :x 3))))
            (dolist (p ps) (incf total (point-x p)))))
        total)))
   30 18)
  ("an array of bytes"
   (let ((a (make-array 10)))
     (dotimes (i 10) (setf (aref a i) (* i 2)))
     (+ (aref a 3) (aref a 9)))
   24 10)
  ("an array starts with what it is told to"
   (let ((a (make-array 8 :initial-element 7)))
     (+ (aref a 0) (aref a 7)))
   14 8)
  ("an array of 16-bit numbers"
   (let ((a (make-array 4 :initial-element 1000)))
     (setf (aref a 2) 3000)
     (+ (aref a 2) (aref a 3)))
   4000 8)
  ("an array is freed, and its block used again"
   (let ((total 0))
     (dotimes (i 10)
       (let ((a (make-array 16 :initial-element 1)))
         (incf total (aref a 15))))
     total)
   10 16)
  ("an array of more than 255 elements"
   (let ((a (make-array 600)) (i 0))
     (declare (type (unsigned-byte 16) i))
     (loop (when (= i 600) (return))
           (setf (aref a i) 1)
           (incf i))
     (+ (aref a 0) (aref a 599) (aref a 300)))
   3 600)
  ("a global array"
   ((defvar *cells* (make-array 8))
    (defun fill-cells () (dotimes (i 8) (setf (aref *cells* i) i)))
    (defun main () (fill-cells) (+ (aref *cells* 7) (array-length *cells*))))
   15 8)
  ("a function is lent an array to change"
   ((defun zero (a) (declare (mutable a) (type (array (unsigned-byte 8) (4)) a))
      (dotimes (i 4) (setf (aref a i) 0)))
    (defun main ()
      (let ((a (make-array 4 :initial-element 9)))
        (zero a)
        (+ 1 (aref a 2)))))
   1 4))

(define-run-tests
  ("ARRAY-LENGTH works its argument out, as a function does"
   ((defvar *cells* (make-array 12 :element-type '(unsigned-byte 8)))
    (defvar *calls* 0)
    (defun cells ()
      (setq *calls* (+ *calls* 1))
      *cells*)
    (defun main ()
      (let ((n (array-length (cells))))
        (array-length (cells))
        (+ n (* 100 *calls*)))))
   212))

;;; --- Names of Lisp's own, shadowed ---------------------------------------
;;;
;;; A program in a package that shadows a name of Lisp's own has a name of
;;; its own there, and can call a structure, a function or a variable that.
;;; The word of the language is still there, by its name in COMMON-LISP.

(defpackage #:xo-lisp/tests/own
  (:use #:cl)
  (:shadow #:pop #:list #:first #:if))

(define-run-tests
  ("a structure called by a shadowed name of Lisp's own"
   ((defstruct xo-lisp/tests/own::pop (x 3 :type (unsigned-byte 8)))
    (defun main ()
      (xo-lisp/tests/own::pop-x (xo-lisp/tests/own::make-pop :x 5))))
   5)
  ("a structure called POP, and Lisp's POP beside it"
   ((defstruct xo-lisp/tests/own::pop (x 3 :type (unsigned-byte 8)))
    (defun main ()
      (let ((l (list 1 2 3))
            (p (xo-lisp/tests/own::make-pop :x 5)))
        (+ (pop l) (pop l) (xo-lisp/tests/own::pop-x p)))))
   8)
  ("a structure called LIST, as a type beside Lisp's LIST"
   ((defstruct xo-lisp/tests/own::list (x 3 :type (unsigned-byte 8)))
    (defstruct box
      (items nil :type (list (unsigned-byte 8)))
      (one (xo-lisp/tests/own::make-list) :type xo-lisp/tests/own::list))
    (defun main ()
      (let ((b (make-box :items (list 1 2))))
        (+ (first (box-items b)) (xo-lisp/tests/own::list-x (box-one b))))))
   4)
  ("a function called by a shadowed name, and Lisp's beside it"
   ((defun xo-lisp/tests/own::pop (n) (+ n 10))
    (defun xo-lisp/tests/own::first (n) (+ n 20))
    (defun main ()
      (let ((l (list 1 2 3)))
        (+ (pop l) (first l) (xo-lisp/tests/own::pop 1) (xo-lisp/tests/own::first 1)))))
   35)
  ("a function called by the shadowed name of a form of the language"
   ((defun xo-lisp/tests/own::if (a b c) (+ a b c))
    (defun main () (+ (if (> 2 1) 1 2) (xo-lisp/tests/own::if 1 2 3))))
   7)
  ("a variable called by a shadowed name of Lisp's own"
   ((defvar xo-lisp/tests/own::pop 4)
    (defun main ()
      (let ((l (list 1 2)))
        (+ (pop l) xo-lisp/tests/own::pop))))
   5)
  ("a function called by a shadowed name, kept as a value"
   ((defun xo-lisp/tests/own::pop (n) (declare (type (unsigned-byte 8) n)) (+ n 10))
    (defun main () (funcall #'xo-lisp/tests/own::pop 1)))
   11))
