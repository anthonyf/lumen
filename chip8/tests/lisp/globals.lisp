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

(define-heap-tests
  ("a global given to be changed, to a function that holds nothing of it by name"
   ((defvar *xs* (list 1 2 3))
    (defun cut (p) (declare (mutable p)) (setf (cdr p) nil) 0)
    (defun main () (cut *xs*) (car *xs*)))
   1 12)
  ("a number put in a global while it is gone through"
   ;; Nothing is freed by it, so the borrow is none the worse.
   ((defvar *xs* (list 1 2 3))
    (defun bump () (setf (car *xs*) (+ 1 (car *xs*))) 0)
    (defun main () (dolist (e *xs*) (bump)) (car *xs*)))
   4 12)
  ("a score kept in the structure whose list is gone through"
   ((defstruct enemy (hp 3 :type (unsigned-byte 8)))
    (defstruct game
      (score 0 :type (unsigned-byte 8))
      (enemies nil :type (list enemy)))
    (defvar *game* (make-game :enemies (list (make-enemy))))
    (defun tally (e)
      (setf (game-score *game*) (+ (enemy-hp e) (game-score *game*)))
      0)
    (defun main ()
      (dolist (e (game-enemies *game*)) (tally e))
      (game-score *game*)))
   3 9))

(define-refusal-tests
  ("a global given to be changed, to a function that borrows from it by name"
   ((defvar *xs* (list 1 2 3))
    (defun cut (p)
      (declare (mutable p))
      (let ((q (cdr *xs*))) (setf (cdr p) nil) (car q)))
    (defun main () (cut *xs*)))
   xo-lisp:borrow-conflict *xs* "given to CUT here to be changed")
  ("the same, where the function that borrows gives it on to be changed"
   ((defvar *xs* (list 1 2 3))
    (defun cut (p) (declare (mutable p)) (setf (cdr p) nil) 0)
    (defun between (p)
      (declare (mutable p))
      (let ((q (cdr *xs*))) (cut p) (car q)))
    (defun main () (between *xs*)))
   xo-lisp:borrow-conflict *xs*)
  ("the same, where the function that borrows is called by the one given it"
   ((defvar *xs* (list 1 2 3))
    (defun cut (p)
      (declare (mutable p))
      (let ((q (cdr *xs*))) (setf (cdr p) nil) (car q)))
    (defun between (p) (declare (mutable p)) (cut p))
    (defun main () (between *xs*)))
   xo-lisp:borrow-conflict *xs*)
  ("a later argument's call that renews a global, defined after its caller"
   ;; It is said of the call, in the caller.
   ((defvar *xs* (list 1 2 3))
    (defun two (a b) (+ (car a) (car b)))
    (defun main () (two (cdr *xs*) (helper)))
    (defun helper () (setq *xs* (list 7 7 7)) (list 4)))
   xo-lisp:borrow-conflict *xs* "HELPER, which is called")
  ("a global lent to a function that gives it a new value"
   ((defvar *xs* (list 1 2 3))
    (defun renew (xs) (setq *xs* (list 7 7 7)) (car (cdr xs)))
    (defun main () (renew *xs*)))
   xo-lisp:borrow-conflict *xs* "is lent to RENEW here")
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
   xo-lisp:borrow-conflict *xs* "is lent to BETWEEN here")
  ("a variable that borrows from a global, across a call that renews the global"
   ((defvar *xs* (list 1 2 3))
    (defun renew () (setq *xs* (list 7 7 7)) 0)
    (defun main () (let ((p (cdr *xs*))) (renew) (car p))))
   xo-lisp:borrow-conflict *xs* "still borrows from *XS*")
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

;;; What a function is given to change may be part of a global variable
;;; that something else it is given, or holds by name, borrows from.

(define-heap-tests
  ("a global given to a helper that only puts numbers in it, while it is gone through"
   ((defstruct enemy (hp 3 :type (unsigned-byte 8)))
    (defstruct game
      (score 0 :type (unsigned-byte 8))
      (enemies nil :type (list enemy)))
    (defvar *game* (make-game :enemies (list (make-enemy))))
    (defun add (gm n)
      (declare (mutable gm))
      (setf (game-score gm) (+ n (game-score gm)))
      0)
    (defun tally (e) (add *game* (enemy-hp e)))
    (defun main ()
      (dolist (e (game-enemies *game*)) (tally e))
      (game-score *game*)))
   3 9)
  ("a number put in a global through a parameter, while a variable borrows from it"
   ((defvar *xs* (list 1 2 3))
    (defun bump (p) (declare (mutable p)) (setf (car p) 9) 0)
    (defun between () (bump *xs*))
    (defun main () (let ((q (cdr *xs*))) (between) (car q))))
   2 12))

(define-refusal-tests
  ("a global cut through a parameter, while a variable borrows from it"
   ((defvar *xs* (list 1 2 3))
    (defun cut (p) (declare (mutable p)) (setf (cdr p) nil) 0)
    (defun between () (cut *xs*))
    (defun main () (let ((q (cdr *xs*))) (between) (car q))))
   xo-lisp:borrow-conflict *xs*)
  ("what is given to be changed, with part of the same global as another argument"
   ((defvar *xs* (list 1 2 3))
    (defun cut (p q)
      (declare (mutable p))
      (setf (cdr p) nil)
      (let ((z (list 9 9))) (+ (car z) (car q))))
    (defun between (p) (declare (mutable p)) (cut p (cdr *xs*)))
    (defun main () (between *xs*)))
   xo-lisp:borrow-conflict *xs*)
  ("the same, a function further up"
   ((defvar *xs* (list 1 2 3))
    (defun cut (p q)
      (declare (mutable p))
      (setf (cdr p) nil)
      (let ((z (list 9 9))) (+ (car z) (car q))))
    (defun between (p q) (declare (mutable p)) (cut p q))
    (defun above (p) (declare (mutable p)) (between p (cdr *xs*)))
    (defun main () (above *xs*)))
   xo-lisp:borrow-conflict *xs*)
  ("the same, of a structure whose list is emptied"
   ((defstruct box (items nil :type (list (unsigned-byte 8))))
    (defvar *b* (make-box :items (list 1 2)))
    (defun clear (b q)
      (declare (mutable b))
      (setf (box-items b) nil)
      (let ((z (list 9 9))) (+ (car z) (car q))))
    (defun between (b) (declare (mutable b)) (clear b (box-items *b*)))
    (defun main () (between *b*)))
   xo-lisp:borrow-conflict *b*))

(define-heap-tests
  ("an argument that has a number put in what an earlier argument borrows from"
   ((defvar *xs* (list 1 2 3 4))
    (defun two (a b) (+ (car a) b))
    (defun bump (p) (declare (mutable p)) (setf (car p) 9) 1)
    (defun main () (two (cdr *xs*) (bump (cdr *xs*)))))
   10 16))

(define-refusal-tests
  ("an argument that has what an earlier argument borrows from cut"
   ((defvar *xs* (list 1 2 3 4))
    (defun two (a b) (+ (car a) b))
    (defun cut (p) (declare (mutable p)) (setf (cdr p) nil) 1)
    (defun main () (two (cdr (cdr *xs*)) (cut *xs*))))
   xo-lisp:borrow-conflict *xs* "given to CUT to be changed")
  ;; The whole of a global variable is one thing: a field of it is not told
  ;; from another.
  ("one list of a global structure gone through while another is emptied"
   ((defstruct game
      (enemies nil :type (list (unsigned-byte 8)))
      (shots nil :type (list (unsigned-byte 8))))
    (defvar *game* (make-game :enemies (list 1 2) :shots (list 3)))
    (defun clear-shots () (setf (game-shots *game*) nil) 0)
    (defun main ()
      (dolist (e (game-enemies *game*)) (clear-shots))
      0))
   xo-lisp:borrow-conflict *game*))
