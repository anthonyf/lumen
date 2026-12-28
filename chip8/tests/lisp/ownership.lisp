;;;; Owning, lending and moving: what is refused, and what is given on.
(in-package #:xo-lisp/tests)

(tests-of "ownership")

(define-refusal-tests
  ("a list used after it was moved"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun main () (let ((xs (list 1 2))) (keep (move xs)) (car xs))))
   xo-lisp:used-after-move xs)
  ("an owned parameter given a variable without move"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun main () (let ((xs (list 1 2))) (keep xs))))
   xo-lisp:move-missing xs)
  ("a list changed while part of it is borrowed"
   (let ((xs (list 1 2 3)))
     (let ((tail (cdr xs)))
       (setf (cdr xs) nil)
       (car tail)))
   xo-lisp:borrow-conflict xs)
  ("a list moved while part of it is borrowed"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun main ()
      (let ((xs (list 1 2 3)))
        (let ((tail (cdr xs)))
          (keep (move xs))
          (car tail)))))
   xo-lisp:borrow-conflict xs)
  ("a borrowed list that is changed"
   ((defun zero (xs) (setf (car xs) 0))
    (defun main () (let ((xs (list 1))) (zero xs) (car xs))))
   xo-lisp:borrow-conflict xs)
  ("part of a list that is about to be freed"
   ((defun tail () (let ((xs (list 1 2))) (cdr xs)))
    (defun main () (car (tail))))
   xo-lisp:borrow-outlives xs)
  ("part of a list that nothing owns"
   (car (cdr (cdr (list 1 2 3))))
   xo-lisp:borrow-outlives)
  ("a borrowed part kept in a global"
   ((defvar *saved* nil)
    (defun main () (let ((xs (list 1 2))) (setq *saved* (cdr xs)) 0)))
   xo-lisp:borrow-outlives)
  ("a parameter that is only borrowed can't be moved"
   ((defvar *saved* nil)
    (defun keep (xs) (setq *saved* (move xs)))
    (defun main () (keep (list 1)) 0))
   xo-lisp:borrow-conflict xs)
  ("a list moved inside a loop"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun main ()
      (let ((xs (list 1 2)))
        (dotimes (i 3) (keep (move xs)))
        0)))
   xo-lisp:used-after-move xs)
  ("a list moved on one side of an if, and used after"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun main ()
      (let ((xs (list 1 2)) (n 1))
        (when (= n 1) (keep (move xs)))
        (car xs))))
   xo-lisp:used-after-move xs)
  ("a list given up and borrowed in one call"
   ((defun both (a b) (declare (owned b)) (+ (car a) (car b)))
    (defun main () (let ((xs (list 1))) (both xs (move xs)))))
   xo-lisp:borrow-conflict xs)
  ("a number where a list is wanted"
   (car 5)
   xo-lisp:type-mismatch)
  ("a list of numbers given a list"
   (let ((xs (list 1 2))) (push (list 1) xs) 0)
   xo-lisp:type-mismatch))

(define-heap-tests
  ("a let gives back the list it owns"
   ((defun make () (let ((xs (list 1 2))) xs))
    (defun main ()
      (let ((total 0))
        (dotimes (i 3) (let ((xs (make))) (incf total (car xs))))
        total)))
   3 8)
  ("on both sides of an if"
   ((defun make (n)
      (let ((xs (list 1 2)) (ys (list 5)))
        (if (= n 0) xs ys)))
    (defun main ()
      (let ((total 0))
        (dotimes (i 4) (let ((zs (make (logand i 1)))) (incf total (car zs))))
        total)))
   12 12)
  ("through a let further in"
   ((defun make ()
      (let ((xs (list 4 2)))
        (let ((n (car xs))) (setf (car xs) (+ n 1)) xs)))
    (defun main () (let ((xs (make))) (car xs))))
   5 8)
  ("an owned parameter given straight back"
   ((defun same (xs) (declare (owned xs)) xs)
    (defun main () (let ((ys (same (list 7 8)))) (car ys))))
   7 8)
  ("return gives what was bound inside the block"
   ((defun make (n)
      (let ((xs (list 1 2)))
        (when (= n 0) (return-from make xs))
        (setf (car xs) 9)
        xs))
    (defun main ()
      (let ((a (make 0)) (b (make 1))) (+ (car a) (car b)))))
   10 16)
  ("a let whose list is given on is not freed where it ends"
   (let ((ys (let ((xs (list 3 4))) xs))) (second ys))
   4 8))

(define-refusal-tests
  ("part of a list is not given back for the whole"
   ((defun make () (let ((xs (list 1 2))) (cdr xs)))
    (defun main () (car (make))))
   xo-lisp:borrow-outlives xs)
  ("what prog1 keeps of a variable is only lent"
   ((defun make () (let ((xs (list 1 2))) (prog1 xs (car xs))))
    (defun main () (car (make))))
   xo-lisp:borrow-outlives))

(define-heap-tests
  ("return lends what is bound outside the block, which stays"
   (let ((xs (list 1 2)))
     (block b (return-from b xs))
     (car xs))
   1 8))

;;; A variable given on as the value of its scope. Each is done three times
;;; over, so that what leaked would show in how far the heap grew.

(define-heap-tests
  ("a let given on to a variable is freed with that variable"
   (let ((total 0))
     (dotimes (i 3)
       (let ((ys (let ((xs (list 3 4))) xs))) (incf total (second ys))))
     total)
   12 8)
  ("so is what reverse makes"
   (let ((q (list 1 2 3)) (total 0))
     (dotimes (i 3) (let ((r (reverse q))) (incf total (car r))))
     total)
   9 24)
  ("and nreverse"
   (let ((total 0))
     (dotimes (i 3)
       (let ((q (list 1 2 3)))
         (let ((r (nreverse (move q)))) (incf total (car r)))))
     total)
   9 12)
  ("and mapcar"
   (let ((q (list 1 2 3)) (total 0))
     (dotimes (i 3)
       (let ((r (mapcar (lambda (x) (+ x 1)) q))) (incf total (car r))))
     total)
   6 24)
  ("and an inline function of one's own"
   ((declaim (inline make))
    (defun make () (let ((xs (list 4 5))) xs))
    (defun main ()
      (let ((total 0))
        (dotimes (i 3) (let ((z (make))) (incf total (car z))))
        total)))
   12 8)
  ("a let given on by setq"
   (let ((total 0))
     (dotimes (i 3)
       (let ((p nil))
         (setq p (let ((xs (list 1 2))) xs))
         (incf total (car p))))
     total)
   3 8)
  ("a let given on from one side of an if"
   (let ((total 0))
     (dotimes (i 3)
       (let ((ys (if (= i 0) (let ((xs (list 1))) xs) (list 2))))
         (incf total (car ys))))
     total)
   5 4)
  ("what reverse makes given back by a function"
   ((defun backwards (q) (let ((r (reverse q))) r))
    (defun main ()
      (let ((q (list 1 2 3)) (total 0))
        (dotimes (i 3) (let ((r (backwards q))) (incf total (car r))))
        total)))
   9 24)
  ("a let whose value nothing wants frees it"
   (let ((total 0))
     (dotimes (i 3) (let ((xs (list 3 4))) xs) (incf total))
     total)
   3 8)
  ("so does an inline function called for what it does"
   ((declaim (inline eat))
    (defun eat (xs) (declare (owned xs)) (setf (car xs) 1) xs)
    (defun main ()
      (let ((total 0))
        (dotimes (i 3) (eat (list 4 5)) (incf total))
        total)))
   3 8)
  ("an owned parameter is the value of a function that also returns early"
   ((defun same (xs n)
      (declare (owned xs))
      (when (= n 9) (return-from same nil))
      xs)
    (defun main ()
      (let ((total 0))
        (dotimes (i 3) (let ((a (same (list 1 2) i))) (incf total (car a))))
        total)))
   3 8)
  ("an owned parameter is returned early, and changed if it is not"
   ((defun two (xs n)
      (declare (owned xs))
      (when (= n 0) (return-from two xs))
      (setf (car xs) 2)
      xs)
    (defun main ()
      (let ((total 0))
        (dotimes (i 3) (let ((a (two (list 1) i))) (incf total (car a))))
        total)))
   5 4)
  ("a variable is the value of a block that is its let's value"
   (let ((total 0))
     (dotimes (i 3)
       (let ((ys (let ((xs (list 1 2)))
                   (block b (when (= i 9) (return-from b nil)) xs))))
         (incf total (car ys))))
     total)
   3 8)
  ("a number that is the value of its let is only a number"
   (let ((total 0))
     (dotimes (i 3) (let ((n 5)) (incf total (let ((m (+ n i))) m))))
     total)
   18 0))

(define-refusal-tests
  ("a variable is not given on while another still borrows from it"
   (let ((xs (list 1 2)))
     (let ((ys (cdr xs))) (car ys) xs))
   xo-lisp:borrow-conflict xs))

(define-heap-tests
  ("return gives a variable bound round the loop, when the loop is the let's value"
   ((defun build (n)
      (let ((acc nil) (i 0))
        (loop (when (= i n) (return acc))
              (push i acc)
              (incf i))))
    (defun main ()
      (let ((total 0))
        (dotimes (k 3) (let ((xs (build 3))) (incf total (car xs))))
        total)))
   6 12)
  ("a block that is its let's value gives the variable wherever it returns it"
   (let ((total 0))
     (dotimes (i 3)
       (let ((ys (let ((xs (list 1 2)))
                   (block b
                     (when (= i 0) (return-from b xs))
                     (setf (car xs) 9)
                     xs))))
         (incf total (car ys))))
     total)
   19 8))

(define-refusal-tests
  ("part of a list kept in a variable that outlasts it"
   (let ((p nil))
     (let ((xs (list 1 2))) (setq p (cdr xs)) 0)
     (car p))
   xo-lisp:borrow-outlives xs)
  ("part of a list returned from a block the list ends in"
   (let ((n 0))
     (let ((p (block b
                (let ((xs (list 5 6)))
                  (when (= n 0) (return-from b (cdr xs)))
                  nil))))
       (car p)))
   xo-lisp:borrow-outlives xs)
  ("a parameter that is lent can't be given something new to own"
   ((defun f (xs) (setq xs (list 9)) (car xs))
    (defun main () (let ((a (list 1))) (+ (f a) (car a)))))
   xo-lisp:borrow-conflict xs))

(define-heap-tests
  ("return gives a variable from one side of an if"
   (let ((total 0))
     (dotimes (i 3)
       (let ((ys (block b
                   (let ((xs (list 1 2)))
                     (return-from b (if (= i 0) xs nil)))
                   nil)))
         (incf total (if ys (car ys) 5))))
     total)
   11 8))

(define-heap-tests
  ("a borrower bound before the list, whose scope ends where the list's does"
   (let ((total 0))
     (dotimes (i 3)
       (let* ((p nil) (xs (list 1 2)))
         (setq p (cdr xs))
         (incf total (car p))))
     total)
   6 8)
  ("two cursors, each given the other, in a list that outlasts them"
   (let ((xs (list 1 2 3)))
     (let ((prev xs))
       (let ((cur (cdr prev)))
         (loop (when (null (cdr cur)) (return))
               (setq prev cur)
               (setq cur (cdr cur)))
         (+ (car prev) (car cur)))))
   5 12)
  ("a loop that returns its list, where nothing wants the value"
   (let ((count 0))
     (dotimes (i 3)
       (let ((acc (list 1 2)))
         (loop (incf count) (return acc))))
     count)
   3 8))

(define-refusal-tests
  ("a cursor given another cursor is still part of the list"
   ((defun f ()
      (let ((xs (list 1 2 3)))
        (let ((p xs))
          (let ((q (cdr p))) (setq p q) q))))
    (defun main () (car (f))))
   xo-lisp:borrow-outlives xs)
  ("so a list is not changed through one while the other is in use"
   (let ((xs (list 1 2 3)))
     (let ((p xs))
       (let ((q (cdr p)))
         (when (null q) (setq p q))
         (setf (cdr p) nil)
         (car q))))
   xo-lisp:borrow-conflict xs))

(define-heap-tests
  ("a function given to an inline function lends the caller's variable, which stays"
   ((declaim (inline through))
    (defun through (g) (return-from through (funcall g)))
    (defun main ()
      (let ((total 0))
        (dotimes (i 3)
          (let ((xs (list 7)))
            (through (lambda () xs))
            (incf total (car xs))))
        total)))
   21 4))

(define-heap-tests
  ("a list taken out of a variable and put back, or another put in its place"
   ((defun body (c)
      (let ((acc nil))
        (dotimes (i 3)
          (let ((old (move acc)))
            (setq acc (if (= i c) (move old) (list i 7)))))
        (if acc (car acc) 9)))
    (defun main () (+ (body 0) (body 1) (body 5))))
   6 16)
  ("lists moved round three variables, whatever order they are bound in"
   (let* ((w nil) (x nil) (v nil))
     (setq w (list 1 2 3))
     (setq v (move w))
     (setq x (move v))
     (setq w (list 4))
     (setq x (move w))
     (setq w (move x))
     (car w))
   4 16))

(define-refusal-tests
  ("a let that only looks like a block still wants its move written"
   (let ((x (list 1 2 3)) (n 0))
     (let ((r (list 0)))
       (tagbody
        top
          (setq n (+ n 1))
          (when (< n 3) (go top))
          (setq r x))
       (move r)))
   xo-lisp:move-missing x))

(define-refusal-tests
  ("a lent parameter can't keep part of a list that is freed before it is read"
   ((defun f (p)
      (let ((xs (list 1 2)))
        (setq p (cdr xs))
        0)
      (car p))
    (defun main () (let ((ys (list 5))) (f ys))))
   xo-lisp:borrow-outlives xs))

(define-heap-tests
  ("a lent parameter may hold part of a list that lasts as long as it does"
   ((defun f (p)
      (let ((xs (list 1 2)))
        (setq p (cdr xs))
        (car p)))
    (defun g (p ys)
      (declare (owned ys))
      (setq p (cdr ys))
      (car p))
    (defun main ()
      (let ((ys (list 5)))
        (+ (f ys) (g ys (list 3 4))))))
   6 12)
  ("a list from one side of an if or from a variable that is given one later"
   ((defun f (n)
      (let ((p nil) (q nil))
        (setq p (if (= n 0) (list 1) (move q)))
        (setq q (move p))
        (if q (car q) 9)))
    (defun main () (+ (f 0) (f 1))))
   10 4)
  ("lists moved round three variables in one setq"
   (let ((a nil) (b nil) (c nil))
     (setq a (list 1) c (move a) a (move c) b (move a) a (move b))
     (car a))
   1 4))

(define-heap-tests
  ("a borrower outside a block may hold part of a list bound at the block's end"
   ((defun f (n)
      (let ((p nil))
        (block b
          (when (= n 0) (return-from b 0))
          (let ((xs (list 1 2)))
            (setq p (cdr xs))
            (car p)))))
    (defun main () (+ (f 0) (f 1) (f 2))))
   4 8))

(define-refusal-tests
  ("but not if the block is not the last thing in the borrower's scope"
   ((defun f (n)
      (let ((p nil))
        (block b
          (when (= n 0) (return-from b 0))
          (let ((xs (list 1 2)))
            (setq p (cdr xs))
            (car p)))
        (car p)))
    (defun main () (f 1)))
   xo-lisp:borrow-outlives xs))

(define-heap-tests
  ("lists moved round three variables, bound last first"
   (let* ((v nil) (x nil) (w nil))
     (setq w (list 1 2 3))
     (setq v (move w))
     (setq x (move v))
     (setq w (list 4))
     (setq x (move w))
     (setq w (move x))
     (car w))
   4 16)
  ("lists moved round three variables, bound another way"
   (let* ((x nil) (w nil) (v nil))
     (setq w (list 1 2 3))
     (setq v (move w))
     (setq x (move v))
     (setq w (list 4))
     (setq x (move w))
     (setq w (move x))
     (car w))
   4 16))

(define-refusal-tests
  ("a lent parameter moved along a list can't have the list cut behind it"
   ((defun f (p)
      (declare (mutable p))
      (let ((q p))
        (setq p (cdr p))
        (setf (cdr q) nil)
        (car p)))
    (defun main () (let ((xs (list 1 2 3))) (f xs))))
   xo-lisp:borrow-conflict p)
  ("a let that looks like a block, and goes round, is not taken for one"
   ((defun f (c)
      (let ((p nil) (n 0))
        (let ((#1=#:g 0))
          (tagbody
           again
             (when p (setq n (+ n (car p))))
             (setq #1# (let ((xs (list 1 2))) (setq p (cdr xs)) (+ n (car p))))
             (when (< n c) (go again)))
          (move #1#))))
    (defun main () (f 1)))
   xo-lisp:borrow-outlives xs)
  ("functions that end by calling each other and give back a pointer"
   ((defun f (p n) (if (= n 0) p (g p (- n 1))))
    (defun g (p n) (if (= n 9) nil (f (cdr p) n)))
    (defun main ()
      (let ((q nil))
        (let ((xs (list 1 2 3))) (setq q (g xs 0)))
        (if q (car q) 0))))
   xo-lisp:borrow-outlives))

(define-run-tests
  ("a function that ends by calling itself may give back part of what it was lent"
   ((defun last-cell (p) (if (cdr p) (last-cell (cdr p)) p))
    (defun main () (let ((xs (list 1 2 3))) (car (last-cell xs)))))
   3)
  ("functions that end by calling each other and give back a number"
   ((defun even-p (n) (if (= n 0) 1 (odd-p (- n 1))))
    (defun odd-p (n) (if (= n 0) 0 (even-p (- n 1))))
    (defun main () (+ (even-p 4) (even-p 3))))
   1))

(define-run-tests
  ("a function that calls itself with what it was lent the other way round"
   ((defun f (p q n) (if (= n 0) p (f q p (- n 1))))
    (defun main ()
      (let ((a (list 1)) (b (list 2)))
        (+ (car (f a b 0)) (* 10 (car (f a b 1)))))))
   21))

(define-refusal-tests
  ("and what it gives back may be part of either"
   ((defun f (p q n) (if (= n 0) p (f q p (- n 1))))
    (defun main ()
      (let ((a (list 1)) (r nil))
        (let ((b (list 2)))
          (setq r (f a b 1)))
        (car r))))
   xo-lisp:borrow-outlives b)
  ("functions that end by calling each other and give back a pointer, the other first"
   ((defun g (p n) (if (= n 9) nil (f (cdr p) n)))
    (defun f (p n) (if (= n 0) p (g p (- n 1))))
    (defun main ()
      (let ((q nil))
        (let ((xs (list 1 2 3))) (setq q (g xs 0)))
        (if q (car q) 0))))
   xo-lisp:borrow-outlives))

(define-heap-tests
  ("a return from a function leaves a lent parameter that pointed into a list of its own"
   ((defun f (p)
      (let ((xs (list 1 2)))
        (setq p (cdr xs))
        (return-from f (car p))))
    (defun g (n)
      (let ((q nil))
        (block b
          (let ((xs (list 3 4)))
            (setq q (cdr xs))
            (when (= n 0) (return-from b (car q)))
            (car xs)))))
    (defun main () (let ((ys (list 5))) (+ (f ys) (g 0) (g 1)))))
   9 12))

(define-refusal-tests
  ("but not a return from a block the borrower outlasts"
   ((defun g (n)
      (let ((q nil))
        (block b
          (let ((xs (list 3 4)))
            (setq q (cdr xs))
            (when (= n 0) (return-from b 0))
            (car xs)))
        (car q)))
    (defun main () (g 0)))
   xo-lisp:borrow-outlives xs)
  ("nor a go round a loop, with the borrower still pointing into the last turn's list"
   ((defun g ()
      (let ((q nil) (n 0))
        (loop
          (let ((xs (list n 4)))
            (when q (setq n (+ n (car q))))
            (setq q (cdr xs))
            (when (> n 9) (return n))
            (setq n (+ n 1))))))
    (defun main () (g)))
   xo-lisp:borrow-outlives xs))

(define-refusal-tests
  ("a return can't give part of a list that it frees, though the block ends a let"
   ((defun g (n)
      (let ((r (let ((q 5))
                 (block b
                   (let ((xs (list 3 4)))
                     (when (= n 0) (return-from b (cdr xs)))
                     nil)))))
        (let ((z (list 9 9))) (+ (car z) (if r (car r) 0)))))
    (defun main () (g 0)))
   xo-lisp:borrow-outlives xs)
  ("nor can an inline function's return"
   ((declaim (inline hh))
    (defun hh (n) (let ((xs (list 3 n))) (return-from hh (cdr xs))))
    (defun g (n) (let ((r (hh n))) (let ((z (list 8 8))) (+ (car z) (car r)))))
    (defun main () (g 0)))
   xo-lisp:borrow-outlives xs)
  ("a go back to a tag, with a borrower still pointing into the list it leaves"
   ;; The LET ends with the block, so only the check at the GO refuses this.
   ((defun g ()
      (let ((q nil) (n 0))
        (block b
          (tagbody
           top
             (return-from b
               (let ((xs (list n 4)))
                 (when q (setq n (+ n (car q))))
                 (setq q (cdr xs))
                 (setq n (+ n 1))
                 (when (< n 9) (go top))
                 n))))))
    (defun main () (g)))
   xo-lisp:borrow-outlives xs))

(define-run-tests
  ("a function that calls itself with nine things it was lent, each moved along one"
   ((defun f (a b c d e g h i j n)
      (if (= n 0) a (f b c d e g h i j a (- n 1))))
    (defun main ()
      (let ((x (list 1)) (y (list 2)))
        (car (f x y x y x y x y x 1)))))
   2))

;;; --- A jump out of an argument -------------------------------------------
;;;
;;; What was made for an argument, or for a variable of a LET, is freed if
;;; one after it jumps away before the call or the LET is come to.

(define-leak-tests
  ("a list made for an argument is freed when the next one returns from the function"
   ((defun k (l a) (+ (car l) a))
    (defun f () (k (list 1) (return-from f 5)))
    (defun main ()
      (let ((s 0))
        (dotimes (i rounds) (setq s (f)))
        s)))
   5)
  ("a list made for an argument that is kept is freed when the next returns"
   ((defun k (l a) (declare (owned l)) (+ (car l) a))
    (defun f () (k (list 1) (return-from f 5)))
    (defun main ()
      (let ((s 0))
        (dotimes (i rounds) (setq s (f)))
        s)))
   5)
  ("a variable moved to an argument is freed when the next one returns"
   ((defun k (l a) (declare (owned l)) (+ (car l) a))
    (defun f ()
      (let ((xs (list 1)))
        (k (move xs) (return-from f 5))))
    (defun main ()
      (let ((s 0))
        (dotimes (i rounds) (setq s (f)))
        s)))
   5)
  ("a list made for an argument of a function put in place is freed when the next returns"
   ((declaim (inline k))
    (defun k (l a) (+ (car l) a))
    (defun f () (k (list 1) (return-from f 5)))
    (defun main ()
      (let ((s 0))
        (dotimes (i rounds) (setq s (f)))
        s)))
   5)
  ("a list made for an argument is freed when one by name after it returns"
   ((defun k (l &key (a 0)) (+ (car l) a))
    (defun f () (k (list 1) :a (return-from f 5)))
    (defun main ()
      (let ((s 0))
        (dotimes (i rounds) (setq s (f)))
        s)))
   5)
  ("a list a variable of a LET was given is freed when the next returns"
   ((defun f ()
      (let ((x (list 1))
            (y (return-from f 5)))
        (+ (car x) y)))
    (defun main ()
      (let ((s 0))
        (dotimes (i rounds) (setq s (f)))
        s)))
   5)
  ("a list made for a field is freed when the next field returns"
   ((defstruct bag
      (items nil :type (list (unsigned-byte 8)))
      (n 0 :type (unsigned-byte 8)))
    (defun f ()
      (let ((b (make-bag :items (list 1) :n (return-from f 5))))
        (bag-n b)))
    (defun main ()
      (let ((s 0))
        (dotimes (i rounds) (setq s (f)))
        s)))
   5)
  ("a list made for an argument is freed when the next leaves a loop"
   ((defun k (l a) (+ (car l) a))
    (defun f ()
      (let ((s 0))
        (dotimes (j 3)
          (setq s (+ s (k (list 1) (if (= j 1) (return 0) 2)))))
        s))
    (defun main ()
      (let ((s 0))
        (dotimes (i rounds) (setq s (f)))
        s)))
   3)
  ("a list made for an argument is freed whether the next returns or not"
   ((defvar *c* 0)
    (defun k (l a) (+ (car l) a))
    (defun f ()
      (setq *c* (if (= *c* 1) 0 1))
      (k (list 1) (if (= *c* 1) (return-from f 5) 2)))
    (defun main ()
      (let ((s 0))
        (dotimes (i rounds) (setq s (+ (f) (f))))
        s)))
   8))

(define-run-tests
  ("arguments are still worked out in order when a later one may return"
   ((defvar *n* 0)
    (defun tick () (setq *n* (+ *n* 1)) *n*)
    (defun k (l a b) (+ (* 100 (car l)) (* 10 a) b))
    (defun f (stop)
      (k (list (tick)) (tick) (if stop (return-from f 0) (tick))))
    (defun main () (f nil)))
   123))

(define-leak-tests
  ("a list made for an argument is freed when one by name after it leaves a block"
   ((defun k (l &key (a 0)) (+ (car l) a))
    (defun f (n) (block b (k (list 1 2) :a (if n (return-from b 7) 0))))
    (defun main ()
      (let ((s 0))
        (dotimes (i rounds) (setq s (f t)))
        s)))
   7))

;;; Holding the arguments before a jump changes nothing else of the call.
(define-run-tests
  ("a variable lent before an argument that points it elsewhere and may return"
   ((defun k (l p a) (+ (car l) (car p) a))
    (defun f (stop)
      (let ((xs (list 1)) (ys (list 5)))
        (let ((p xs))
          (k (list 0) p (progn (setq p ys) (if stop (return-from f 0) 0))))))
    (defun main () (f nil)))
   1)
  ("a number put in a list while part of it is lent, before an argument that may return"
   ((defun k (l a) (+ (car l) a))
    (defun f (stop)
      (let ((xs (list 1 2)))
        (k (cdr xs) (progn (setf (car xs) 9) (if stop (return-from f 0) 1)))))
    (defun main () (f nil)))
   3)
  ("the same, of the variables of a LET"
   ((defun f (stop)
      (let ((xs (list 1 2)))
        (let ((c (cdr xs))
              (a (progn (setf (car xs) 9) (if stop (return-from f 0) 1))))
          (+ (car c) a))))
    (defun main () (f nil)))
   3)
  ("a variable given before an argument that changes it and may return"
   ((defun k (l v a) (+ (car l) (* 10 v) a))
    (defun f (stop)
      (let ((v 1))
        (k (list 1) v (if stop (return-from f 0) (setq v 5)))))
    (defun main () (f nil)))
   16)
  ("an IF whose first arm may return, inside another"
   ((defun f (a b) (+ 10 (if a (if b (return-from f 1) 2) 3)))
    (defun main () (f t nil)))
   12))

(define-run-tests
  ("an IF whose first arm may return and then goes on"
   ((defun f (a b)
      (let ((x 0))
        (if (= a 1)
            (progn (when (= b 1) (return-from f 9)) (setq x 1))
            (setq x 2))
        x))
    (defun main () (f 1 0)))
   1)
  ("a list given to be changed, before an argument that may return"
   ((defun k (z l a) (declare (mutable l)) (setf (car l) 7) (+ (car z) (car l) a))
    (defun f (c)
      (let ((xs (list 1 2 3)))
        (k (list 9) xs (if c (return-from f 0) 1))))
    (defun main () (f nil)))
   17))

;;; What is lent before an argument that may return is still lent while
;;; that argument is worked out.
(define-refusal-tests
  ("a list lent, and given a new value by an argument after it that may return"
   ((defun k (z l a) (+ (car z) (car l) a))
    (defun f (c)
      (let ((xs (list 1 2 3)))
        (k (list 9) xs (if c (return-from f 0) (progn (setq xs (list 5)) 1)))))
    (defun main () (f nil)))
   xo-lisp:borrow-conflict xs)
  ("a list lent, and cut by a function called in an argument after it that may return"
   ((defun k (z l a) (+ (car z) (car l) a))
    (defun cut (l) (declare (mutable l)) (setf (cdr l) nil) 1)
    (defun f (c)
      (let ((xs (list 1 2 3)))
        (k (list 9) xs (if c (return-from f 0) (cut xs)))))
    (defun main () (f nil)))
   xo-lisp:borrow-conflict xs)
  ("a list given to keep without MOVE, before an argument that may return"
   ((defun eat (z l a) (declare (owned l)) (+ (car z) (car l) a))
    (defun f (c)
      (let ((xs (list 1)))
        (eat (list 1) xs (if c (return-from f 5) 1))))
    (defun main () (f nil)))
   xo-lisp:move-missing xs))

(define-run-tests
  ("a variable that borrows nothing, given to keep before an argument that points it elsewhere"
   ((defun k (z l a) (declare (owned l)) (+ (car z) (if l (car l) 0) a))
    (defun f (stop)
      (let ((p '(1)))
        (k (list 0) p (progn (setq p '(5)) (if stop (return-from f 0) 0)))))
    (defun main () (f nil)))
   1)
  ("a number put in a list while part of it is lent, by an argument after one that may return"
   ((defun k (z l a b) (+ (car z) (car l) a b))
    (defun f (stop)
      (let ((xs (list 1 2)))
        (k (list 0) (cdr xs) (if stop (return-from f 0) 0) (progn (setf (car xs) 9) 1))))
    (defun main () (f nil)))
   3)
  ("a list made for an argument after one that may return"
   ((defun k (z a m) (+ (car z) a (car m)))
    (defun f (stop) (k (list 1) (if stop (return-from f 0) 2) (list 4)))
    (defun main () (f nil)))
   7))

(define-run-tests
  ("a variable that borrows, given to be changed before an argument that may return"
   ((defun k (z l a) (declare (mutable l)) (setf (car l) 7) (+ (car z) (car l) a))
    (defun f (c)
      (let ((xs (list 1 2)))
        (let ((p xs))
          (k (list 9) p (if c (return-from f 0) 1)))))
    (defun main () (f nil)))
   17))

(define-run-tests
  ("the same, while another variable borrows from the list: K puts a number in it, and frees nothing"
   ((defun k (z l a) (declare (mutable l)) (setf (car l) 7) (+ (car z) (car l) a))
    (defun f (c)
      (let ((xs (list 1 2)))
        (let ((p xs) (q (cdr xs)))
          (+ (k (list 9) p (if c (return-from f 0) 1)) (car q)))))
    (defun main () (f nil)))
   19))

(define-refusal-tests
  ("the same, where K cuts the list short"
   ((defun k (z l a) (declare (mutable l)) (setf (cdr l) nil) (+ (car z) (car l) a))
    (defun f (c)
      (let ((xs (list 1 2)))
        (let ((p xs) (q (cdr xs)))
          (+ (k (list 9) p (if c (return-from f 0) 1)) (car q)))))
    (defun main () (f nil)))
   xo-lisp:borrow-conflict xs))

;;; A variable that a later argument points further into the list is not
;;; where the list is changed through any more.
(define-refusal-tests
  ("a list cut through a variable that an argument by name after it has pointed further in"
   ((defun k (&key (l nil) (a 0))
      (declare (type (list (unsigned-byte 8)) l) (mutable l))
      (setf (cdr l) nil)
      (+ (car l) a))
    (defun f ()
      (let ((xs (list 1 2 3 4)))
        (let ((p xs))
          (let ((r (k :l p :a (progn (setq p (cdr (cdr p))) 1))))
            (+ r (car p))))))
    (defun main () (f)))
   xo-lisp:borrow-conflict xs)
  ("a list cut through a variable that an argument which may return has pointed further in"
   ((defun k (z l a) (declare (mutable l)) (setf (cdr l) nil) (+ (car z) (car l) a))
    (defun f (c)
      (let ((xs (list 1 2 3 4)))
        (let ((p xs))
          (let ((r (k (list 9) p (progn (setq p (cdr (cdr p)))
                                        (if c (return-from f 0) 1)))))
            (+ r (car p))))))
    (defun main () (f nil)))
   xo-lisp:borrow-conflict xs))

;;; Something made for a parameter that only borrows it is owned by a
;;; variable of the compiler's. It is still worked out in its turn.
(define-run-tests
  ("a list made for a borrowing parameter, after an argument that counts"
   ((defvar *n* 0)
    (defun tick () (setq *n* (+ *n* 1)) *n*)
    (defun k (a m) (+ (* 10 a) (car m)))
    (defun main () (k (tick) (list (tick)))))
   12)
  ("a list made for a borrowing parameter, between two arguments that count"
   ((defvar *n* 0)
    (defun tick () (setq *n* (+ *n* 1)) *n*)
    (defun k (a m b) (+ (* 100 a) (* 10 (car m)) b))
    (defun main () (k (tick) (list (tick)) (tick))))
   123)
  ("a variable read before the list made after it gives it a new value"
   ((defun k (a m) (+ (* 10 a) (car m)))
    (defun main ()
      (let ((x 1))
        (k x (progn (setq x 5) (list x))))))
   15)
  ("a list made for a parameter that changes it, after an argument that counts"
   ((defvar *n* 0)
    (defun tick () (setq *n* (+ *n* 1)) *n*)
    (defun k (a m) (declare (mutable m)) (setf (car m) (+ (car m) 0)) (+ (* 10 a) (car m)))
    (defun main () (k (tick) (list (tick)))))
   12)
  ("a structure made for a borrowing parameter, after an argument that counts"
   ((defstruct pt (x 0 :type (unsigned-byte 8)))
    (defvar *n* 0)
    (defun tick () (setq *n* (+ *n* 1)) *n*)
    (defun k (a m) (+ (* 10 a) (pt-x m)))
    (defun main () (k (tick) (make-pt :x (tick)))))
   12))

(define-leak-tests
  ("a list made for a borrowing parameter, after an argument that returns"
   ((defun k (a m) (+ a (car m)))
    (defun f (c) (k (if c (return-from f 5) 2) (list 1)))
    (defun main ()
      (let ((s 0))
        (dotimes (i rounds) (setq s (f t)))
        s)))
   5)
  ("a list moved to a borrowing parameter, after an argument that returns"
   ((defun k (a m) (+ a (car m)))
    (defun f (c)
      (let ((ys (list 1)))
        (k (if c (return-from f 5) 2) (move ys))))
    (defun main ()
      (let ((s 0))
        (dotimes (i rounds) (setq s (f t)))
        s)))
   5))

(define-run-tests
  ("a list made from a variable that the argument before it gave a new value"
   ((defun k (a m) (+ (* 10 a) (car m)))
    (defun main ()
      (let ((x 1))
        (k (setq x 5) (list x)))))
   55)
  ("a list moved to a borrowing parameter, after an argument that gave it a new value"
   ((defun k (a m) (+ a (car m)))
    (defun main ()
      (let ((ys (list 1)))
        (k (progn (setq ys (list 5)) 0) (move ys)))))
   5))

(define-run-tests
  ("a list read by one argument and given up by the next, to a borrowing parameter"
   ((defun k (a m) (+ (* 10 a) (car m)))
    (defun main ()
      (let ((ys (list 7)))
        (k (car ys) (move ys)))))
   77)
  ("a list popped by one argument and read by the list made for the next"
   ((defun k (a m) (+ (* 10 a) (car m)))
    (defun main ()
      (let ((xs (list 1 2 3)))
        (k (pop xs) (list (car xs))))))
   12))

(define-refusal-tests
  ("a list changed by one argument and borrowed by another, in a call held in order"
   ((defvar *n* 0)
    (defun tick () (setq *n* (+ *n* 1)) *n*)
    (defun k (m n o) (declare (mutable m)) (setf (car m) 1) (+ (car m) (car n) (car o)))
    (defun main ()
      (let ((ys (list 7 8)))
        (k ys (cdr ys) (list (tick))))))
   xo-lisp:borrow-conflict ys "another of the same call")
  ("part of a list made for an argument, kept after the call"
   ((defvar *n* 0)
    (defun tick () (setq *n* (+ *n* 1)) *n*)
    (defun pass (a m) m)
    (defun main ()
      (let ((z (list 0)))
        (setq z (pass (tick) (list (tick))))
        (car z))))
   xo-lisp:borrow-outlives nil "something made here"))

;;; A variable given to be changed, and pointed elsewhere by what is worked
;;; out after it, is not what the change is made through: it would be left
;;; pointing at what the change freed.
(define-refusal-tests
  ("a list cut through a variable that a later argument has pointed further in"
   ((defun k (l a) (declare (mutable l)) (setf (cdr l) nil) (+ (car l) a))
    (defun f ()
      (let ((xs (list 1 2 3 4)))
        (let ((p xs))
          (+ (k p (progn (setq p (cdr (cdr p))) 1)) (car p)))))
    (defun main () (f)))
   xo-lisp:borrow-conflict xs)
  ("a list cut by SETF through a variable that the new value has pointed further in"
   ((defun f ()
      (let ((xs (list 1 2 3 4)))
        (let ((p xs))
          (setf (cdr p) (progn (setq p (cdr (cdr p))) nil))
          (car p))))
    (defun main () (f)))
   xo-lisp:borrow-conflict xs)
  ("a list given a new rest through a variable that the new rest has pointed further in"
   ((defun f ()
      (let ((xs (list 1 2 3 4)))
        (let ((p xs))
          (setf (cdr p) (progn (setq p (cdr p)) (list 9)))
          (car p))))
    (defun main () (f)))
   xo-lisp:borrow-conflict xs))

(define-run-tests
  ("a number put in a list through a variable that the number has pointed further in"
   ((defun f ()
      (let ((xs (list 1 2 3 4)))
        (let ((p xs))
          (setf (car p) (progn (setq p (cdr (cdr p))) 9))
          (+ (car p) (car xs)))))
    (defun main () (f)))
   12)
  ("a list cut through a variable that nothing points elsewhere"
   ((defun k (l a) (declare (mutable l)) (setf (cdr l) nil) (+ (car l) a))
    (defun f ()
      (let ((xs (list 1 2 3 4)))
        (let ((p xs))
          (+ (k p 1) (car p)))))
    (defun main () (f)))
   3))

;;; --- What a call does to a global variable ------------------------------

(define-refusal-tests
  ("a global variable read after a function called has moved out of it"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main () (setq *g* (list 3 4)) (stash) (car *g*)))
   xo-lisp:used-after-move *g* "holds nothing now: STASH, which is called at")
  ("a function that reads a global variable, called after it is moved out of"
   ((defvar *g* nil) (defvar *k* nil)
    (defun show () (car *g*))
    (defun main () (setq *g* (list 3 4)) (setq *k* (move *g*)) (show)))
   xo-lisp:used-after-move *g* "holds nothing where SHOW is called here")
  ("a function that reads a global variable in what it calls, called after it is moved out of"
   ((defvar *g* nil) (defvar *k* nil)
    (defun show () (car *g*))
    (defun outer () (show))
    (defun main () (setq *g* (list 3 4)) (setq *k* (move *g*)) (outer)))
   xo-lisp:used-after-move *g* "holds nothing where OUTER is called here")
  ("a function that moves out of a global variable, called twice"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main () (setq *g* (list 3 4)) (stash) (stash) (car *k*)))
   xo-lisp:used-after-move *g* "holds nothing where STASH is called here")
  ("a function that moves out of a global variable, called in a loop"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main () (setq *g* (list 3 4)) (dotimes (i 2) (stash)) (car *k*)))
   xo-lisp:used-after-move *g* "holds nothing where STASH is called here")
  ("a global variable read at the top of a loop that a function called moves it in"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main ()
      (setq *g* (list 3 4))
      (let ((s 0)) (dotimes (i 2) (setq s (+ s (car *g*))) (setq *g* (list i)) (stash)) s)))
   xo-lisp:used-after-move *g*
   "is moved by STASH, which is called here, inside a loop, and once the loop has gone round")
  ("a list read at the top of a loop that it is moved in"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun main ()
      (let ((xs (list 1 2)) (s 0))
        (dotimes (i 3) (setq s (+ s (car xs))) (setq xs (list i)) (keep (move xs)))
        s)))
   xo-lisp:used-after-move xs "is moved here, inside a loop, and once the loop has gone round")
  ("a global variable read after a loop that a function called moves it in"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main () (dotimes (i 3) (setq *g* (list i)) (stash)) (car *g*)))
   xo-lisp:used-after-move *g* "inside a loop")
  ("a global variable read after a call to a function with a loop that moves it"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun work () (dotimes (i 3) (setq *g* (list i)) (stash)) 0)
    (defun main () (work) (car *g*)))
   xo-lisp:used-after-move *g* "WORK, which is called at")
  ("a global variable given to a function to keep, by a function called, and read after"
   ((defvar *g* nil)
    (defun eat (l) (declare (owned l)) (car l))
    (defun take () (eat (move *g*)))
    (defun main () (setq *g* (list 5)) (take) (if *g* 1 2)))
   xo-lisp:used-after-move *g*))

(define-run-tests
  ("a global variable filled again by a function called, after it is moved out of"
   ((defvar *g* nil) (defvar *k* nil)
    (defun refill () (setq *g* (list 9)) 0)
    (defun main () (setq *g* (list 3 4)) (setq *k* (move *g*)) (refill) (+ (car *g*) (car *k*))))
   12)
  ("a global variable filled again by what a function called calls, after it is moved out of"
   ((defvar *g* nil) (defvar *k* nil)
    (defun refill () (setq *g* (list 9)) 0)
    (defun outer () (refill) 1)
    (defun main () (setq *g* (list 3 4)) (setq *k* (move *g*)) (outer) (+ (car *g*) (car *k*))))
   12)
  ("a global variable given something new after a function called has moved out of it"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main ()
      (let ((s 0))
        (setq *g* (list 0 4))
        (dotimes (i 3) (stash) (setq s (+ s (car *k*))) (setq *g* (list (+ i 1) 4)))
        s)))
   3))

(define-leak-tests
  ("what a function called puts in a global variable that was moved out of is freed when it is given something new"
   ((defvar *g* nil) (defvar *k* nil)
    (defun refill () (setq *g* (list 9 8 7)) 0)
    (defun main ()
      (dotimes (i rounds)
        (setq *g* (list 3 4))
        (setq *k* (move *g*))
        (refill)
        (setq *g* (list 1)))
      (car *g*)))
   1)
  ("what a function called may put in a global variable that was moved out of is freed when it is given something new"
   ((defvar *g* nil) (defvar *k* nil)
    (defun maybe (n) (when (= n 1) (setq *g* (list 9 8 7))) 0)
    (defun main ()
      (dotimes (i rounds)
        (setq *g* (list 3 4))
        (setq *k* (move *g*))
        (maybe (logand i 1))
        (setq *g* (list 1)))
      (car *g*)))
   1)
  ("a global variable moved out of by a function called and given something new, each time round"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main ()
      (setq *g* (list 3 4))
      (dotimes (i rounds) (stash) (setq *g* (list 3 4)))
      (car *k*)))
   3))

(define-run-tests
  ("a global variable filled at the top of a loop, and moved out of by a function called after"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main ()
      (let ((s 0))
        (dotimes (i 3) (setq *g* (list i 4)) (stash) (setq s (+ s (car *k*))))
        s)))
   3)
  ("a list filled at the top of a loop and moved after, in a loop written with tags"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun main ()
      (let ((xs nil) (i 0) (s 0))
        (declare (type (list (unsigned-byte 8)) xs))
        (tagbody
         top
           (setq xs (list i))
           (setq s (+ s (keep (move xs))))
           (setq i (+ i 1))
           (when (< i 4) (go top)))
        s)))
   6)
  ("a global variable a function with a loop leaves moved, given something new by the caller"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun work () (dotimes (i 3) (setq *g* (list i)) (stash)) 0)
    (defun main () (work) (setq *g* (list 5)) (+ (car *g*) (car *k*))))
   7))

(define-leak-tests
  ("a global variable filled at the top of a loop and moved out of by a function called, each time round"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main ()
      (dotimes (i rounds) (setq *g* (list 3 4 5)) (stash))
      (car *k*)))
   3)
  ("a list filled at the top of a loop and given to a function to keep, each time round"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun main ()
      (let ((xs nil) (s 0))
        (declare (type (list (unsigned-byte 8)) xs))
        (dotimes (i rounds) (setq xs (list 3 4)) (setq s (keep (move xs))))
        s)))
   3))

(define-test "a mistake in a function called does not hide the mistakes of what calls it"
  (let ((refusals (xo-lisp:check-program
                   '((defun f (n) (let ((xs (list 1 2)) (k nil)) (setq k (move xs)) (+ n (car xs))))
                     (defun g (n) (let ((ys (list 1 2)) (k nil)) (setq k (move ys)) (+ n (car ys))))
                     (defun main ()
                       (let ((zs (list 1 2)) (k nil))
                         (+ (f 1) (g 1)) (setq k (move zs)) (car zs)))))))
    (values (= 3 (length refusals))
            (format nil "~D mistakes were found, and there are 3." (length refusals)))))

(define-test "a form in a message of what was moved is not broken over lines"
  (handler-case
      (progn (xo-lisp:compile-program
              '((defvar *g* nil) (defvar *k* nil)
                (defun show () (car *g*))
                (defun main () (setq *g* (list 3 4)) (setq *k* (move *g*)) (show)))
              :main "MAIN")
             (values nil "It was compiled."))
    (xo-lisp:used-after-move (condition)
      (let ((text (princ-to-string condition)))
        ;; The form is written out, and the sentence goes on after it.
        (values (and (search "*G*). Call SHOW before that" text) t) text)))))

(define-refusal-tests
  ("a list read after a loop it is moved in, by a function it is given to"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun len (xs) (length xs))
    (defun main ()
      (let ((g (list 1)))
        (dotimes (i 2) (setq g (list i)) (keep (move g)))
        (len g))))
   xo-lisp:used-after-move g "it would hold nothing where it is used at (")
  ("a list moved before a loop that is entered from below, and moved in it"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun main ()
      (let ((xs (list 1 2)) (ys (list 3)) (i 0) (s 0))
        (dotimes (j 2) (setq s (+ s (keep (move ys)))))
        (tagbody (go b)
         a (setq s (+ s 1))
         b (setq s (+ s (keep (move xs))))
           (when (< i 3) (setq i (+ i 1)) (go a)))
        s)))
   xo-lisp:used-after-move ys))

(define-leak-tests
  ("a list filled and moved after a label that is only come to from below, each time round"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun main ()
      (let ((xs nil) (i 0) (s 0))
        (declare (type (list (unsigned-byte 8)) xs))
        (tagbody (go test)
         body (setq xs (list 3 9 9)) (setq s (keep (move xs)))
         test (when (< i rounds) (setq i (+ i 1)) (go body)))
        s)))
   3))
