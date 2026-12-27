;;;; Lists on the heap: what they hold, and that what is freed is used again.
(in-package #:xo-lisp/tests)

(tests-of "lists")

(define-heap-tests
  ("a cons and its car"                 (let ((xs (cons 7 nil))) (car xs))  7 4)
  ("a list and its second"              (let ((xs (list 1 2 3))) (second xs)) 2 12)
  ("the third of a list"                (let ((xs (list 1 2 3))) (third xs)) 3 12)
  ("a list of 16-bit numbers"           (let ((xs (list 1000 2000))) (+ (first xs) (second xs))) 3000 8)
  ("the cdr of the last cell is nil"    (let ((xs (list 1))) (if (cdr xs) 1 0)) 0 4)
  ("the car of nil is nil"              (let ((xs (list 1))) (if (car (cdr xs)) 1 0)) 0 4)
  ("null"                               (let ((xs (list 1))) (if (null (cdr xs)) 1 0)) 1 4)
  ("dolist adds a list up"
   (let ((xs (list 1 2 3 4)) (total 0)) (dolist (x xs) (incf total x)) total)
   10 16)
  ("dolist over a list made in place frees it"
   (let ((total 0))
     (dotimes (i 5) (dolist (x (list 1 2 3)) (incf total x)))
     total)
   30 12)
  ("a list is freed when its let ends, and its cells used again"
   (let ((total 0))
     (dotimes (i 50)
       (let ((xs (list i i i)))
         (setq total (logand (+ total (car xs)) 255))))
     total)
   201 12)
  ("push builds a list"
   (let ((xs nil))
     (dotimes (i 5) (push i xs))
     (car xs))
   4 20)
  ("pop takes from a list and frees the cell"
   (let ((xs (list 1 2 3)))
     (let ((a (pop xs)) (b (pop xs)))
       (push 9 xs)
       (+ a b (car xs))))
   12 12)
  ("pop on an empty list gives nil"
   (let ((xs (list 5)))
     (pop xs)
     (if (pop xs) 1 0))
   0 4)
  ("setf of a car"
   (let ((xs (list 1 2 3)))
     (setf (car xs) 10)
     (setf (second xs) 20)
     (+ (first xs) (second xs) (third xs)))
   33 12)
  ("setf of a cdr frees what was there"
   (let ((xs (list 1 2 3)))
     (setf (cdr xs) nil)
     (let ((ys (list 4 5)))
       (+ (car xs) (second ys))))
   6 12)
  ("setf of a cdr puts a new tail on"
   (let ((xs (list 1)))
     (setf (cdr xs) (list 2 3))
     (third xs))
   3 12)
  ("a list is changed once a borrow of part of it has ended"
   (let ((xs (list 1 2 3)))
     (let ((tail (cdr xs)))
       (car tail))
     (setf (cdr xs) nil)
     (if (cdr xs) 1 0))
   0 12)
  ("a quoted list is in the ROM"
   (let ((total 0)) (dolist (x '(1 2 3 4)) (incf total x)) total)
   10 0)
  ("a quoted list of 16-bit numbers"
   (second '(1000 2000 3000))
   2000 0)
  ("a quoted list of lists"
   (let ((total 0))
     (dolist (row '((1 2) (3 4) (5 6)))
       (dolist (x row) (incf total x)))
     total)
   21 0)
  ("a function borrows a list"
   ((defun sum (xs) (let ((total 0)) (dolist (x xs) (incf total x)) total))
    (defun main () (let ((xs (list 1 2 3))) (+ (sum xs) (sum xs)))))
   12 12)
  ("a function is given a new list, which is freed after"
   ((defun sum (xs) (let ((total 0)) (dolist (x xs) (incf total x)) total))
    (defun main ()
      (let ((total 0))
        (dotimes (i 10) (incf total (sum (list 1 2 3))))
        total)))
   60 12)
  ("a function makes a list and gives it back"
   ((defun range (n)
      (let ((xs nil))
        (dotimes (i n) (push i xs))
        xs))
    (defun main ()
      (let ((total 0))
        (dotimes (i 4)
          (let ((xs (range 5)))
            (dolist (x xs) (incf total x))))
        total)))
   40 20)
  ("a function keeps what it is given"
   ((defvar *saved* nil)
    (defun remember (xs) (declare (owned xs)) (setq *saved* (move xs)))
    (defun main ()
      (dotimes (i 5)
        (let ((xs (list i i)))
          (remember (move xs))))
      (car *saved*)))
   ;; The new list is made before the old one is let go.
   4 16)
  ("an owned parameter that is not kept is freed"
   ((defun use-up (xs) (declare (owned xs)) (car xs))
    (defun main ()
      (let ((total 0))
        (dotimes (i 5) (incf total (use-up (list i 9))))
        total)))
   10 8)
  ("a function changes the list it is lent"
   ((defun bump-all (xs)
      (declare (mutable xs))
      (let ((cell xs))
        (loop (when (null cell) (return))
              (setf (car cell) (+ (car cell) 1))
              (setq cell (cdr cell)))))
    (defun main ()
      (let ((xs (list 1 2 3)))
        (bump-all xs)
        (+ (first xs) (second xs) (third xs)))))
   9 12)
  ("a function gives back part of what it borrowed"
   ((defun skip (xs) (cdr (cdr xs)))
    (defun main () (let ((xs (list 1 2 3))) (car (skip xs)))))
   3 12)
  ("a list of lists frees the inner lists"
   (let ((total 0))
     (dotimes (i 10)
       (let ((rows (list (list 1 2) (list 3 4))))
         (incf total (car (second rows)))))
     total)
   30 24)
  ("a list built in a tail call"
   ((defun build (n acc)
      (declare (owned acc))
      (if (= n 0) acc (build (- n 1) (cons n (move acc)))))
    (defun main () (let ((xs (build 5 nil))) (+ (first xs) (second xs)))))
   3 20)
  ("a global list is replaced, and the old one freed"
   ((defvar *xs* (list 1 2))
    (defun main ()
      (dotimes (i 5) (setq *xs* (list i i)))
      (car *xs*)))
   4 16)
  ("return-from inside a let frees what the let owns"
   ((defun find-big (limit)
      (dotimes (i 10)
        (let ((xs (list i i)))
          (when (> (car xs) limit) (return-from find-big (car xs)))))
      0)
    (defun main () (+ (find-big 3) (find-big 5))))
   10 8)
  ("an if that makes a list on each side"
   (let ((n 3))
     (let ((xs (if (> n 2) (list 1 2) (list 3))))
       (car xs)))
   1 8)
  ("a new value that is only tested is freed"
   (let ((n 0))
     (dotimes (i 5) (when (list 1) (incf n)))
     n)
   5 4)
  ("a new value that nothing wants is freed"
   (let ((n 0))
     (dotimes (i 5) (list 1 2) (incf n))
     n)
   5 8))

(define-test "a program that takes memory for ever is stopped"
  (handler-case
      (progn (run-program '((defvar *all* nil)
                            (defun main () (loop (push 1 *all*)))))
             (values nil "It ended."))
    (out-of-memory () t)))

(define-heap-tests
  ("length"                             (let ((xs (list 1 2 3))) (length xs)) 3 12)
  ("nth"                                (let ((xs (list 10 20 30))) (nth 2 xs)) 30 12)
  ("last"                               (let ((xs (list 10 20 30))) (car (last xs))) 30 12)
  ("member finds the cell"              (let ((xs (list 10 20 30))) (second (member 20 xs))) 30 12)
  ("member finds nothing"               (let ((xs (list 10 20 30))) (if (member 5 xs) 1 0)) 0 12)
  ("reduce with a function by name"     (let ((xs (list 1 2 3 4))) (reduce #'+ xs 0)) 10 16)
  ("reduce with a lambda"
   (let ((xs (list 1 2 3 4))) (reduce (lambda (a b) (+ a (* b b))) xs 0))
   30 16)
  ("mapc with a lambda that changes a variable outside it"
   (let ((xs (list 1 2 3)) (total 0))
     (mapc (lambda (x) (incf total x)) xs)
     total)
   6 12)
  ("a lambda reads a variable from where it is written"
   (let ((xs (list 1 2 3)) (offset 10))
     (reduce (lambda (a b) (+ a b offset)) xs 0))
   36 12)
  ("count-if"
   (let ((xs (list 1 5 2 8))) (count-if (lambda (x) (> x 3)) xs))
   2 16)
  ("some and every"
   (let ((xs (list 1 5 2 8)))
     (+ (if (some (lambda (x) (> x 7)) xs) 1 0)
        (if (every (lambda (x) (> x 1)) xs) 2 0)))
   1 16)
  ("mapcar makes a new list"
   (let ((xs (list 1 2 3)))
     (let ((ys (mapcar (lambda (x) (* x 10)) xs)))
       (+ (first ys) (third ys))))
   40 24)
  ("reverse makes a new list"
   (let ((xs (list 1 2 3)))
     (let ((ys (reverse xs)))
       (+ (* 10 (first ys)) (first xs))))
   31 24)
  ("nreverse takes the list it is given"
   (let ((xs (list 1 2 3)))
     (let ((ys (nreverse (move xs))))
       (first ys)))
   3 12)
  ("a function of my own that takes a function"
   ((declaim (inline twice))
    (defun twice (function x) (funcall function (funcall function x)))
    (defun main () (twice (lambda (n) (* n 3)) 2)))
   18 0)
  ("a function is passed on to another"
   ((declaim (inline sum-with))
    (defun sum-with (function list) (reduce (lambda (a b) (+ a (funcall function b))) list 0))
    (defun main () (let ((xs (list 1 2 3))) (sum-with (lambda (n) (* n n)) xs))))
   14 12)
  ("a lambda returns from the function it is written in"
   ((defun first-over (limit xs)
      (mapc (lambda (x) (when (> x limit) (return-from first-over x))) xs)
      0)
    (defun main () (let ((xs (list 1 5 2 8))) (first-over 4 xs))))
   5 16)
  ("funcall of a function by name"      (funcall #'+ 1 2) 3 0))

(define-refusal-tests
  ("a function kept in a variable"
   (let ((f (lambda (x) x))) (funcall f 1))
   xo-lisp:type-mismatch nil "say its type")
  ("a function called that is only a variable"
   ((defun apply-it (f x) (funcall f x))
    (defun main () (apply-it 1 2)))
   xo-lisp:type-mismatch)
  ("nreverse given a list without move"
   (let ((xs (list 1 2 3))) (let ((ys (nreverse xs))) (first ys)))
   xo-lisp:move-missing xs))
