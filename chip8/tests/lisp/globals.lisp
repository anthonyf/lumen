;;;; What is borrowed from a global variable, and what is borrowed while
;;;; something else is still being worked out: neither may be freed
;;;; meanwhile, by a function that is called or by a later argument.
(in-package #:xo-lisp/tests)

(tests-of "globals")

(define-heap-tests
  ("a global lent to a function that only reads it"
   ((defvar *xs* (list 1 2 3))
    (defun sum (xs) (+ (car xs) (car (cdr xs))))
    (defun main () (sum *xs*)))
   3 12)
  ("a global given a new value, and then read"
   ((defvar *xs* (list 1 2 3))
    (defun renew () (setq *xs* (list 7 7 7)) 0)
    (defun main () (renew) (car *xs*)))
   7 24)
  ("a global lent while a function changes another global"
   ((defvar *xs* (list 1 2 3))
    (defvar *ys* (list 4))
    (defun renew (xs) (setq *ys* (list (car xs) 9)) (car (cdr xs)))
    (defun main () (+ (renew *xs*) (car *ys*))))
   3 24)
  ("a number taken of a global before the function that changes it is called"
   ((defvar *xs* (list 1 2 3))
    (defun put (n) (setq *xs* (list n n)) 0)
    (defun main () (put (car (cdr *xs*))) (car *xs*)))
   2 20)
  ("a borrow of a global that is over before it is changed"
   ((defvar *xs* (list 1 2 3))
    (defun renew () (setq *xs* (list 7 7 7)) 0)
    (defun main ()
      (let ((n (let ((p (cdr *xs*))) (car p))))
        (renew)
        (+ n (car *xs*)))))
   9 24)
  ("an argument that changes a variable no earlier argument borrows"
   ((defun two (a b) (+ (car a) b))
    (defun main ()
      (let ((xs (list 1 2 3)) (ys (list 4)))
        (two (cdr xs) (progn (setq ys (list 7 7)) (car ys))))))
   9 24))

(define-refusal-tests
  ("a global lent to a function that gives it a new value"
   ((defvar *xs* (list 1 2 3))
    (defun renew (xs) (setq *xs* (list 7 7 7)) (car (cdr xs)))
    (defun main () (renew *xs*)))
   xo-lisp:borrow-conflict *xs* "RENEW may give it a new value")
  ("part of a global lent to a function that gives the global a new value"
   ((defvar *xs* (list 1 2 3))
    (defun renew (xs) (setq *xs* (list 7 7 7)) (car xs))
    (defun main () (renew (cdr *xs*))))
   xo-lisp:borrow-conflict *xs*)
  ("a global lent to a function that calls one that gives it a new value"
   ((defvar *xs* (list 1 2 3))
    (defun renew (xs) (setq *xs* (list 7 7 7)) (car (cdr xs)))
    (defun between (ys) (renew ys))
    (defun main () (between *xs*)))
   xo-lisp:borrow-conflict *xs* "BETWEEN may give it a new value")
  ("a variable that borrows from a global, across a call that renews the global"
   ((defvar *xs* (list 1 2 3))
    (defun renew () (setq *xs* (list 7 7 7)) 0)
    (defun main () (let ((p (cdr *xs*))) (renew) (car p))))
   xo-lisp:borrow-conflict *xs*)
  ("what a function gave back of a global, across a call that renews the global"
   ((defvar *xs* (list 1 2 3))
    (defun part () (cdr *xs*))
    (defun renew () (setq *xs* (list 7 7 7)) 0)
    (defun main () (let ((p (part))) (renew) (car p))))
   xo-lisp:borrow-conflict *xs*)
  ("a global lent to a function that pops it"
   ((defvar *xs* (list 1 2 3))
    (defun shorten (xs) (pop *xs*) (pop *xs*) (car xs))
    (defun main () (shorten *xs*)))
   xo-lisp:borrow-conflict *xs*)
  ("part of a global lent to a function that cuts the global short"
   ((defvar *xs* (list 1 2 3))
    (defun cut (xs) (setf (cdr *xs*) nil) (car xs))
    (defun main () (cut (cdr *xs*))))
   xo-lisp:borrow-conflict *xs*)
  ("a global lent to a function that gives the global away"
   ((defvar *xs* (list 1 2 3))
    (defun eat (ys) (declare (owned ys)) 0)
    (defun lose (xs) (eat (move *xs*)) (car xs))
    (defun main () (lose *xs*)))
   xo-lisp:borrow-conflict *xs*)
  ("an argument borrowed from a global that a later argument's call renews"
   ((defvar *xs* (list 1 2 3))
    (defun renew () (setq *xs* (list 7 7 7)) 1)
    (defun two (a b) (+ (car a) b))
    (defun main () (two (cdr *xs*) (renew))))
   xo-lisp:borrow-conflict *xs*)
  ("an argument borrowed from a variable that a later argument gives a new value"
   ((defun two (a b) (+ (car a) b))
    (defun main ()
      (let ((xs (list 1 2 3)))
        (two (cdr xs) (progn (setq xs (list 7 7 7)) 1)))))
   xo-lisp:borrow-conflict xs "worked out just before")
  ("an argument borrowed from a variable that a later argument pops"
   ((defun two (a b) (+ (car a) b))
    (defun main ()
      (let ((xs (list 1 2 3)))
        (two (cdr xs) (pop xs)))))
   xo-lisp:borrow-conflict xs)
  ("a variable of a LET borrowed from one that a later variable's value changes"
   ((defun main ()
      (let ((xs (list 1 2 3)))
        (let ((p (cdr xs))
              (n (progn (setq xs (list 7 7 7)) 1)))
          (+ n (car p))))))
   xo-lisp:borrow-conflict xs))
