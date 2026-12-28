;;;; A catalogue of what the checkers of types and of ownership accept and
;;;; refuse: one small program for each situation, with what becomes of it
;;;; and why.
;;;;
;;;; An entry is accepted, and gives what Common Lisp gives. Or it is
;;;; refused and has to be: run, it would read or free what is gone, or
;;;; give another answer than Common Lisp, or it is wrong in Common Lisp
;;;; too. Or it is refused by a rule of the language. Or it is refused and
;;;; need not be: nothing would go wrong, and the entry says what would let
;;;; the compiler take it. Or it is accepted and does not do what Common
;;;; Lisp does, which is a mistake kept here until it is put right.
;;;;
;;;; A variable that is moved from holds nothing after: it is NIL. So what
;;;; goes wrong after a move is the answer, and not the heap.
;;;;
;;;; What an entry says of Common Lisp is checked: the program is run as
;;;; Common Lisp, by the Lisp that runs the tests. (xo-lisp/tests:catalog)
;;;; prints the catalogue.
;;;;
;;;; Several of the situations are the problem cases of Rust's RFC 2094,
;;;; "Non-lexical lifetimes", written for lists.
(in-package #:xo-lisp/tests)

(tests-of "catalog")
(setf *catalog* '())

(define-catalog "One owner"
  ("a list is bound, read, and freed where its LET ends"
   (let ((xs (list 1 2 3))) (+ (car xs) (car (cdr xs))))
   :gives 3)
  ("a list moved to a function that keeps it"
   ((defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main () (let ((xs (list 4 5))) (keep (move xs)) (car *kept*))))
   :gives 4)
  ("a list used after it was moved"
   ((defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main () (let ((xs (list 4 5))) (keep (move xs)) (car xs))))
   :refused xo-lisp:used-after-move :about xs
   :differs "XS holds nothing after the move, and the first of nothing is 0."
   :lisp-gives 4)
  ("a variable moved, given a new list, and used"
   ((defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main () (let ((xs (list 4 5))) (keep (move xs)) (setq xs (list 7)) (car xs))))
   :gives 7)
  ("a list given to be kept, with no MOVE written"
   ((defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main () (let ((xs (list 4 5))) (keep xs) 1)))
   :refused xo-lisp:move-missing :about xs
   :decided "A list that is given up is to be seen to be, where it is: MOVE is written."
   :lisp-gives 1)
  ("a list moved twice"
   ((defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main () (let ((xs (list 4 5))) (keep (move xs)) (keep (move xs)) (car *kept*))))
   :refused xo-lisp:used-after-move :about xs
   :differs "The second time XS holds nothing, and that is what would be kept."
   :lisp-gives 4)
  ("a list moved down one arm of an IF, and used after"
   ((defvar *n* 2) (defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main ()
      (let ((xs (list 4 5))) (when (= *n* 2) (keep (move xs))) (car xs))))
   :refused xo-lisp:used-after-move :about xs
   :differs "Down the arm that moves it, XS holds nothing after."
   :lisp-gives 4)
  ("a list moved down one arm, and freed down the other"
   ((defvar *n* 1) (defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main ()
      (let ((xs (list 4 5))) (when (= *n* 2) (keep (move xs))) 7)))
   :gives 7)
  ("a list moved down one arm and given anew there, and used after"
   ((defvar *n* 2) (defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main ()
      (let ((xs (list 4 5)))
        (when (= *n* 2) (keep (move xs)) (setq xs (list 9)))
        (car xs))))
   :gives 9)
  ("a list moved in a loop"
   ((defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main () (let ((xs (list 4 5))) (dotimes (i 2) (keep (move xs))) (car *kept*))))
   :refused xo-lisp:used-after-move :about xs
   :differs "The second time round XS holds nothing, and that is what would be kept."
   :lisp-gives 4)
  ("a list moved in a loop, and given anew each time round"
   ((defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main ()
      (let ((xs (list 4 5))) (dotimes (i 2) (keep (move xs)) (setq xs (list i))) (car xs))))
   :gives 1)
  ("one list read through two variables"
   (let ((xs (list 1 2))) (let ((ys xs)) (+ (car xs) (car ys))))
   :gives 2)
  ("a list moved to another variable, and the first one read"
   (let ((xs (list 1 2))) (let ((ys (move xs))) (+ (car xs) (car ys))))
   :refused xo-lisp:used-after-move :about xs
   :differs "XS holds nothing after the move. Without MOVE, YS borrows, and both can be read."
   :lisp-gives 2)
  ("a list given back by the function that made it"
   ((defun make () (list 6 7)) (defun main () (let ((xs (make))) (car xs))))
   :gives 6)
  ("a parameter that is owned, given straight back"
   ((defun same (xs) (declare (owned xs)) xs)
    (defun main () (let ((xs (same (list 3 4)))) (car xs))))
   :gives 3)
  ("a global variable given a new list, which frees the old one"
   ((defvar *g* nil) (defun main () (setq *g* (list 1)) (setq *g* (list 2)) (car *g*)))
   :gives 2)
  ("a global variable moved out of, and a new list put in"
   ((defvar *g* nil)
    (defun main ()
      (setq *g* (list 3 4))
      (let ((xs (move *g*))) (setq *g* (list 8)) (+ (car xs) (car *g*)))))
   :gives 11)
  ("a global variable moved out of, and read by a function called after"
   ((defvar *g* nil) (defun rd () (car *g*))
    (defun main ()
      (setq *g* (list 3 4))
      (let ((xs (move *g*))) (+ (car xs) (rd)))))
   :refused xo-lisp:used-after-move :about *g*
   :differs "The variable is empty once it is moved out of, and RD would read the first of nothing."
   :lisp-gives 6 :lifts "a global variable that still holds what was moved out of it, with something kept as the program runs to say which owns")
  ("a list given anew at the top of a loop, and moved after, each time round"
   ((defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main ()
      (let ((xs nil)) (dotimes (i 2) (setq xs (list i)) (keep (move xs))) (car *kept*))))
   :gives 1)
  ("a list moved in a loop, and read the next time round before it is given anew"
   ((defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main ()
      (let ((xs (list 9)) (s 0))
        (dotimes (i 2) (setq s (+ s (car xs))) (keep (move xs)) (setq s (+ s 1)))
        s)))
   :refused xo-lisp:used-after-move :about xs
   :differs "The second time round XS holds nothing, and its first would be NIL."
   :lisp-gives 20)
  ("a list moved in a loop, given anew on one side of an IF at the top"
   ((defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main ()
      (let ((xs (list 9)))
        (dotimes (i 2) (when (= i 1) (setq xs (list i))) (keep (move xs)))
        (car *kept*))))
   :refused xo-lisp:used-after-move :about xs
   :right 1 :lifts "a check that follows what a number is known to be")
  ("a list moved in a loop and read after the loop"
   ((defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main ()
      (let ((xs nil))
        (dotimes (i 2) (setq xs (list i)) (keep (move xs)))
        (if xs 1 2))))
   :refused xo-lisp:used-after-move :about xs
   :differs "XS holds nothing once the loop is done, and Common Lisp still has the list."
   :lisp-gives 1)
  ("a TAGBODY with the same tag twice"
   ((defun main () (let ((i 0)) (tagbody again (setq i (+ i 1)) again (when (< i 3) (go again))) i)))
   :refused xo-lisp:malformed-form
   :wrong "A GO could mean either place.")
  ("a list moved before a loop whose first label is only come to from below"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun main ()
      (let ((xs (list 1 2)) (i 0) (s 0))
        (setq s (keep (move xs)))
        (tagbody (go b) a (setq s (+ s 1)) b (when (< i 3) (setq i (+ i 1)) (go a)))
        s)))
   :gives 4)
  ("a list moved after a label that is only come to from below, each time round"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun main ()
      (let ((xs (list 1 2)) (i 0) (s 0))
        (tagbody (go test)
         body (setq s (+ s (keep (move xs))))
         test (when (< i 3) (setq i (+ i 1)) (go body)))
        s)))
   :refused xo-lisp:used-after-move :about xs
   :differs "The second time round XS holds nothing, and KEEP would read the first of nothing."
   :lisp-gives 3)
  ("a list filled and moved after a label that is only come to from below, each time round"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun main ()
      (let ((xs nil) (i 0) (s 0))
        (declare (type (list (unsigned-byte 8)) xs))
        (tagbody (go test)
         body (setq xs (list i 9)) (setq s (+ s (keep (move xs))))
         test (when (< i 3) (setq i (+ i 1)) (go body)))
        s)))
   :gives 6)
  ("a global variable moved out of by a function called after a label that is only come to from below"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main ()
      (let ((r 0))
        (setq *g* (list 1 2))
        (tagbody (go start) body (stash) (go end) start (go body) end)
        (+ r (car *g*)))))
   :refused xo-lisp:used-after-move :about *g*
   :differs "STASH leaves the variable empty, and its first would be NIL."
   :lisp-gives 1)
  ("a list moved in a loop, and given anew the next time round only if it is empty"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun main ()
      (let ((xs nil) (s 0))
        (declare (type (list (unsigned-byte 8)) xs))
        (dotimes (i 3) (when (null xs) (setq xs (list i))) (setq s (+ s (keep (move xs)))))
        s)))
   :refused xo-lisp:used-after-move :about xs
   :differs "XS holds nothing each time round, where Common Lisp still has the first list."
   :lisp-gives 0)
  ("a list read at a label that a jump comes back to without passing where the list is filled"
   ((defvar *k* nil)
    (defun sum (xs) (let ((s 0)) (dolist (x xs) (setq s (+ s x))) s))
    (defun main ()
      (let ((x (list 5 6)) (s 0))
        (dotimes (i 2)
          (tagbody
             (when (= i 1) (go c))
             (setq x (list 7 8))
           b (setq s (+ s (sum x)))
             (go e)
           c (go b)
           e)
          (setq *k* (move x)))
        s)))
   :refused xo-lisp:used-after-move :about x
   :differs "The second time round the jump to B passes over the filling, and X holds nothing."
   :lisp-gives 30)
  ("a list moved before a label that is only come to from below, and read at a label before it that the program comes back to"
   ((defun sum (xs) (let ((s 0)) (dolist (x xs) (setq s (+ s x))) s))
    (defun keep (xs) (declare (owned xs)) (car xs))
    (defun f (p)
      (let ((x (list 5 6)) (s 0) (m 0))
        (tagbody
           (when (= p 1) (go b))
           (setq s (+ s (keep (move x))))
           (go a2)
         b (setq s (+ s (* 10 (sum x))))
           (go tt)
         a (go tt)
         a2 (go a)
         tt (setq m (+ m 1)) (when (< m 2) (go b)))
        s))
    (defun main () (f 0)))
   :refused xo-lisp:used-after-move :about x
   :differs "X is moved, and then the program comes back to B, which reads it."
   :lisp-gives 115)
  ("a function left from a label that is only come to from below, called after a global variable is moved out of"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun f ()
      (let ((m 0)) (tagbody (go tt) b (return-from f 1) tt (setq m (+ m 1)) (go b)) 0))
    (defun main () (setq *g* (list 1 2)) (stash) (f) (length *g*)))
   :refused xo-lisp:used-after-move :about *g*
   :differs "F puts nothing in the variable, which is still empty after it."
   :lisp-gives 2)
  ("a global variable read after a label that is only come to from below, in a function called after it is moved out of"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun f ()
      (let ((s 0) (m 0))
        (tagbody (go tt) b (setq s (+ s (length *g*))) tt (setq m (+ m 1)) (when (< m 2) (go b)))
        s))
    (defun main () (setq *g* (list 1 2)) (stash) (f)))
   :refused xo-lisp:used-after-move :about *g*
   :differs "F reads the variable, which is empty."
   :lisp-gives 2)
  ("a loop that moves a list twice, after the function has returned"
   ((defun keep (xs) (declare (owned xs)) (car xs))
    (defun f (x) (declare (owned x)) (return-from f 0) (dotimes (i 2) (keep (move x))) 1)
    (defun main () (f (list 1))))
   :refused xo-lisp:used-after-move :about x
   :right 0 :lifts "a check that knows the program never comes to a loop, as it knows of what is not a loop")
  ("a list moved in a loop inside another, and given anew at the top of the outer one"
   ((defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main ()
      (let ((xs nil) (s 0))
        (dotimes (j 2)
          (setq xs (list 7))
          (setq s (+ s (car xs)))
          (dotimes (i 2) (setq xs (list i)) (keep (move xs))))
        s)))
   :gives 14)
  ("a list moved in a loop inside another, and read at the top of the outer one"
   ((defvar *kept* nil)
    (defun keep (xs) (declare (owned xs)) (setq *kept* (move xs)) 0)
    (defun main ()
      (let ((xs (list 7)) (s 0))
        (dotimes (j 2)
          (setq s (+ s (car xs)))
          (dotimes (i 2) (setq xs (list i)) (keep (move xs))))
        s)))
   :refused xo-lisp:used-after-move :about xs
   :differs "The second time round the outer loop XS holds nothing."
   :lisp-gives 8)
  ("a new cell put before a list that a variable still owns"
   (let ((xs (list 1 2))) (let ((ys (cons 0 xs))) (+ (car ys) (car xs))))
   :refused xo-lisp:move-missing :about xs
   :unsafe "Two would own the cells of XS, and each would free them.")
  ("a list made its own tail"
   (let ((xs (list 1 2))) (setf (cdr xs) xs) (car (cdr xs)))
   :refused xo-lisp:move-missing :about xs
   :unsafe "The list would go round, and freeing it would never end.")
  ("a variable that owns a list given the list's own tail"
   (let ((xs (list 1 2 3))) (setq xs (cdr xs)) (car xs))
   :refused xo-lisp:borrow-outlives
   :right 2 :lifts "a variable given part of its own list freeing only the cells before that part, as POP does for one: as the code is made now, the whole list is freed"))

(define-catalog "Lending"
  ("a list lent to a function, and used after"
   ((defun sum (xs) (+ (car xs) (car (cdr xs))))
    (defun main () (let ((xs (list 4 5))) (+ (sum xs) (car xs)))))
   :gives 13)
  ("a list lent to two parameters of one call"
   ((defun both (a b) (+ (car a) (car b))) (defun main () (let ((xs (list 4 5))) (both xs xs))))
   :gives 8)
  ("a list changed by a function that says it may"
   ((defun zero (xs) (declare (mutable xs)) (setf (car xs) 0))
    (defun main () (let ((xs (list 4 5))) (zero xs) (+ (car xs) (car (cdr xs))))))
   :gives 5)
  ("a list changed by a function that does not say so"
   ((defun zero (xs) (setf (car xs) 0)) (defun main () (let ((xs (list 4 5))) (zero xs) (car xs))))
   :refused xo-lisp:borrow-conflict :about xs
   :decided "A function that changes what it is lent is to say so."
   :lisp-gives 0)
  ("a list lent twice to one call, once to be changed"
   ((defun copy1 (a b) (declare (mutable a)) (setf (car a) (car b)))
    (defun main () (let ((xs (list 4 5))) (copy1 xs xs) (car xs))))
   :refused xo-lisp:borrow-conflict :about xs
   :right 4 :lifts "telling a number put in a list from a change to which cells it has")
  ("a list lent and given up in one call"
   ((defun both (a b) (declare (owned b)) (+ (car a) (car b)))
    (defun main () (let ((xs (list 1))) (both xs (move xs)))))
   :refused xo-lisp:borrow-conflict :about xs
   :differs "XS holds nothing once it is moved, so A is lent nothing."
   :lisp-gives 2)
  ("a parameter that is only lent, moved away"
   ((defvar *s* nil) (defun keep (xs) (setq *s* (move xs)) 0) (defun main () (keep (list 1))))
   :refused xo-lisp:borrow-conflict :about xs
   :unsafe "The caller still owns the list, and frees it: the global would point at what is gone."))

(define-catalog "A borrower and the list it points into"
  ("a list read while a variable points into it"
   (let ((xs (list 1 2 3))) (let ((tail (cdr xs))) (+ (car xs) (car tail))))
   :gives 3)
  ("a number put in a list while a variable points into it"
   (let ((xs (list 1 2 3))) (let ((tail (cdr xs))) (setf (car xs) 9) (+ (car xs) (car tail))))
   :gives 11)
  ("a list cut short while a variable points into what is cut off"
   (let ((xs (list 1 2 3))) (let ((tail (cdr xs))) (setf (cdr xs) nil) (car tail)))
   :refused xo-lisp:borrow-conflict :about xs
   :unsafe "The cells cut off are freed, and TAIL points at them.")
  ("a list cut short after the last use of the variable that points into it"
   (let ((xs (list 1 2 3)))
     (let ((tail (cdr xs)))
       (let ((n (car tail))) (setf (cdr xs) nil) (+ n (car xs)))))
   :refused xo-lisp:borrow-conflict :about xs
   :right 3 :lifts "a borrow that ends where its borrower is last used, and not where the borrower's LET ends")
  ("a number pushed on a list while a variable points into it"
   (let ((xs (list 1 2 3))) (let ((tail (cdr xs))) (push 0 xs) (+ (car xs) (car tail))))
   :refused xo-lisp:borrow-conflict :about xs
   :right 2 :lifts "a PUSH counting as a change to the variable alone: the cells it had stay")
  ("a list given a new value while a variable points into the old"
   (let ((xs (list 1 2 3))) (let ((tail (cdr xs))) (setq xs (list 8)) (car tail)))
   :refused xo-lisp:borrow-conflict :about xs
   :unsafe "The old list is freed, and TAIL points into it.")
  ("a list moved while a variable points into it"
   ((defun drop (xs) (declare (owned xs)) 0)
    (defun main ()
      (let ((xs (list 1 2 3))) (let ((tail (cdr xs))) (drop (move xs)) (car tail)))))
   :refused xo-lisp:borrow-conflict :about xs
   :unsafe "What is given the list frees it, and TAIL points into it.")
  ("a variable goes along a list, which is changed when its LET has ended"
   (let ((xs (list 1 2 3)) (s 0))
     (let ((p xs))
       (loop (when (null p) (return)) (setq s (+ s (car p))) (setq p (cdr p))))
     (setf (car xs) 9)
     (+ s (car xs)))
   :gives 15)
  ("a variable goes along a list, which is changed after its last use"
   (let ((xs (list 1 2 3)) (s 0))
     (let ((p xs))
       (dotimes (i 2) (setq s (+ s (car p))) (setq p (cdr p)))
       (setf (car xs) 5)
       (+ s (car xs))))
   :gives 8)
  ("a list cut short in a loop that reads through a variable from before"
   (let ((xs (list 1 2 3)) (s 0))
     (let ((p (cdr xs)))
       (dotimes (i 2) (setq s (+ s (car p))) (setf (cdr xs) nil)))
     s)
   :refused xo-lisp:borrow-conflict :about xs
   :unsafe "The second time round P is read after what it points at was freed.")
  ("a borrow down one arm of an IF, and a change down the other"
   ((defvar *n* 1)
    (defun main ()
      (let ((xs (list 1 2 3)) (s 0))
        (if (= *n* 1)
            (let ((p (cdr xs))) (setq s (car p)))
            (setf (cdr xs) nil))
        (+ s (car xs)))))
   :gives 3)
  ("a list looked through, and added to if the thing is not there"
   ((defvar *g* nil)
    (defun find1 (k)
      (let ((p *g*))
        (loop (when (null p) (return 0))
              (when (= (car p) k) (return 1))
              (setq p (cdr p)))))
    (defun main ()
      (setq *g* (list 1 2))
      (when (= 0 (find1 5)) (push 5 *g*))
      (car *g*)))
   :gives 5)
  ("a list popped while a variable points past its first cell"
   (let ((xs (list 1 2 3))) (let ((tail (cdr xs))) (pop xs) (car tail)))
   :refused xo-lisp:borrow-conflict :about xs
   :right 2 :lifts "a POP counting as the freeing of the first cell alone: a borrower that points past it is left whole")
  ("the second cell of a list cut out, by giving the first the tail of the second"
   (let ((xs (list 1 2 3))) (setf (cdr xs) (cdr (cdr xs))) (car (cdr xs)))
   :refused xo-lisp:borrow-outlives
   :unsafe "The old tail is freed whole, the third cell with it, and the list would keep that cell: it is read when gone, and freed twice.")
  ("a number put in a list inside a DOLIST over it"
   (let ((xs (list 1 2 3)) (s 0))
     (dolist (x xs) (setf (car xs) (+ x 1)) (setq s (+ s x)))
     (+ s (car xs)))
   :gives 10)
  ("a field of each structure of a list changed inside a DOLIST over it"
   ((defstruct pt (x 0 :type (unsigned-byte 8)))
    (defun main ()
      (let ((ps (list (make-pt :x 1) (make-pt :x 5))) (s 0))
        (dolist (p ps) (incf (pt-x p)))
        (dolist (p ps) (setq s (+ s (pt-x p))))
        s)))
   :gives 8)
  ("each structure of a list given to a function that puts a number in it, inside a DOLIST"
   ((defstruct pt (x 0 :type (unsigned-byte 8)))
    (defvar *ps* nil)
    (defun bump (p) (declare (mutable p)) (incf (pt-x p)))
    (defun main ()
      (setq *ps* (list (make-pt :x 1) (make-pt :x 5)))
      (let ((s 0))
        (dolist (p *ps*) (bump p))
        (dolist (p *ps*) (setq s (+ s (pt-x p))))
        s)))
   :gives 8)
  ("the same, through a function that gives it on to the one that puts the number in"
   ((defstruct pt (x 0 :type (unsigned-byte 8)))
    (defun bump (p) (declare (mutable p)) (incf (pt-x p)))
    (defun via (p) (declare (mutable p)) (bump p))
    (defun main ()
      (let ((ps (list (make-pt :x 1) (make-pt :x 5))) (s 0))
        (dolist (p ps) (via p))
        (dolist (p ps) (setq s (+ s (pt-x p))))
        s)))
   :gives 8)
  ("a list in a field of each structure given anew inside a DOLIST over them"
   ((defstruct bag (items nil :type list))
    (defun main ()
      (let ((bs (list (make-bag :items (list 1 2)))) (s 0))
        (dolist (b bs) (setf (bag-items b) (list 9)))
        (dolist (b bs) (setq s (+ s (car (bag-items b)))))
        s)))
   :refused xo-lisp:borrow-conflict :about bs
   :right 9 :lifts "telling what borrows from the list itself from what borrows from inside one of its structures")
  ("a list in a field given anew by a function, while a variable points into the old one"
   ((defstruct bag (items nil :type list))
    (defun reset (b) (declare (mutable b)) (setf (bag-items b) (list 9)))
    (defun main ()
      (let ((bs (list (make-bag :items (list 1 2)))) (s 0))
        (dolist (b bs) (let ((it (bag-items b))) (reset b) (setq s (+ s (car it)))))
        s)))
   :refused xo-lisp:borrow-conflict :about bs
   :unsafe "The old list is freed, and IT points into it.")
  ("the same, through a function that gives it on to the one that frees"
   ((defstruct bag (items nil :type list))
    (defun reset (b) (declare (mutable b)) (setf (bag-items b) nil))
    (defun via (b) (declare (mutable b)) (reset b))
    (defun main ()
      (let ((bs (list (make-bag :items (list 1 2)))) (s 0))
        (dolist (b bs) (let ((it (bag-items b))) (via b) (setq s (+ s (car it)))))
        s)))
   :refused xo-lisp:borrow-conflict :about bs
   :unsafe "The old list is freed, and IT points into it.")
  ("a list cut short by a function inside a DOLIST over it"
   ((defun cut (l) (declare (mutable l)) (setf (cdr l) nil))
    (defun main ()
      (let ((l (list 1 2 3)) (n 0)) (dolist (x l) (cut l) (setq n (+ n x))) n)))
   :refused xo-lisp:borrow-conflict :about l
   :unsafe "The cells cut off are freed, and the DOLIST goes on to them.")
  ("a list of lists popped while a variable points at the list it held first"
   (let ((xss (list (list 1) (list 2)))) (let ((in (car xss))) (pop xss) (car in)))
   :refused xo-lisp:borrow-conflict :about xss
   :unsafe "The cell popped owns the inner list, which is freed with it, and IN points at it.")
  ("a number put in a list that has been popped empty"
   (let ((xs (list 1)) (ys (list 2))) (pop xs) (setf (car xs) 5) (pop ys) (car ys))
   :stops "There is no cell to put it in."
   :lisp-signals t))

(define-catalog "A borrow that would outlast what it borrows"
  ("part of a list given back from the LET that owns the list"
   ((defun tail () (let ((xs (list 1 2))) (cdr xs))) (defun main () (car (tail))))
   :refused xo-lisp:borrow-outlives :about xs
   :unsafe "The list is freed where its LET ends, and its tail is given back.")
  ("part of a list that nothing owns"
   (car (cdr (list 1 2 3)))
   :refused xo-lisp:borrow-outlives
   :right 2 :lifts "freeing a list made for one form after the whole form, where only a number comes out of it: as the code is made now, it is freed before it is read")
  ("a number out of a list that nothing owns"
   (car (list 7 8))
   :gives 7)
  ("part of a list kept in a global variable"
   ((defvar *s* nil) (defun main () (let ((xs (list 1 2))) (setq *s* (cdr xs)) 0)))
   :refused xo-lisp:borrow-outlives
   :unsafe "The list is freed where its LET ends, and the global still points into it.")
  ("part of a list kept in a variable that outlasts the list, and read"
   (let ((p nil)) (let ((xs (list 1 2))) (setq p (cdr xs))) (car p))
   :refused xo-lisp:borrow-outlives :about xs
   :unsafe "P is read after the list it points into was freed.")
  ("part of a list kept in a variable that outlasts it, and not read after"
   (let ((p nil) (n 0)) (let ((xs (list 1 2))) (setq p (cdr xs)) (setq n (car p))) n)
   :refused xo-lisp:borrow-outlives :about xs
   :right 2 :lifts "a borrow that ends where its borrower is last used, and not where the borrower's LET ends")
  ("part of a list that was lent, given back to the caller"
   ((defun rest1 (xs) (cdr xs)) (defun main () (let ((xs (list 1 2 3))) (car (rest1 xs)))))
   :gives 2)
  ("the same, and the list cut short while the part is held"
   ((defun rest1 (xs) (cdr xs))
    (defun main ()
      (let ((xs (list 1 2 3))) (let ((p (rest1 xs))) (setf (cdr xs) nil) (car p)))))
   :refused xo-lisp:borrow-conflict :about xs
   :unsafe "What a function gives back of a list it was lent still points into it.")
  ("a value that is part of a parameter down one arm, and a new list down the other"
   ((defvar *n* 3)
    (defun f (xs) (if (= *n* 3) (cdr xs) (list 0)))
    (defun main () (let ((xs (list 1 2))) (car (f xs)))))
   :refused xo-lisp:move-missing
   :right 2 :lifts "a value that says, as it runs, whether it is owned"))

(define-catalog "Global variables and the functions that use them"
  ("a global list read by a function"
   ((defvar *g* nil) (defun top () (car *g*)) (defun main () (setq *g* (list 3 4)) (top)))
   :gives 3)
  ("a global list lent to a function that only reads the global"
   ((defvar *g* nil) (defun f (xs) (+ (car *g*) (car xs)))
    (defun main () (setq *g* (list 3 4)) (f *g*)))
   :gives 6)
  ("a global list lent to a function that gives the global a new one"
   ((defvar *g* nil) (defun f (xs) (setq *g* (list 9)) (car xs))
    (defun main () (setq *g* (list 3 4)) (f *g*)))
   :refused xo-lisp:borrow-conflict :about *g*
   :unsafe "The function frees the list it was lent, and then reads it.")
  ("part of a global list held across a call that gives the global a new one"
   ((defvar *g* nil) (defun renew () (setq *g* (list 9)))
    (defun main () (setq *g* (list 1 2)) (let ((p (cdr *g*))) (renew) (car p))))
   :refused xo-lisp:borrow-conflict :about *g*
   :unsafe "The call frees the list that P points into.")
  ("part of a global list held across a call that only reads it"
   ((defvar *g* nil) (defun rd () (car *g*))
    (defun main () (setq *g* (list 1 2)) (let ((p (cdr *g*))) (+ (rd) (car p)))))
   :gives 3)
  ("numbers pushed on a global list in a loop"
   ((defvar *g* nil) (defun main () (dotimes (i 3) (push i *g*)) (car *g*)))
   :gives 2)
  ("a global variable moved out of by a function, and read after the call"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main () (setq *g* (list 3 4)) (stash) (car *g*)))
   :refused xo-lisp:used-after-move :about *g*
   :differs "STASH leaves the variable empty, and its first would be NIL."
   :lisp-gives 3 :lifts "a global variable that still holds what was moved out of it, with something kept as the program runs to say which owns")
  ("a function that moves out of a global variable, called twice"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main () (setq *g* (list 3 4)) (stash) (stash) (car *k*)))
   :refused xo-lisp:used-after-move :about *g*
   :differs "The second call would move nothing, and free what the first kept."
   :lisp-gives 3 :lifts "a global variable that still holds what was moved out of it, with something kept as the program runs to say which owns")
  ("a global variable moved out of by a function that another calls"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun outer () (stash) 1)
    (defun main () (setq *g* (list 3 4)) (outer) (car *g*)))
   :refused xo-lisp:used-after-move :about *g*
   :differs "OUTER leaves the variable empty, as STASH does."
   :lisp-gives 3 :lifts "a global variable that still holds what was moved out of it, with something kept as the program runs to say which owns")
  ("a global variable moved out of by a function, and given something new after the call"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main () (setq *g* (list 3 4)) (stash) (setq *g* (list 8)) (+ (car *g*) (car *k*))))
   :gives 11)
  ("a global variable moved out of, and filled again by a function called"
   ((defvar *g* nil) (defvar *k* nil)
    (defun refill () (setq *g* (list 9)) 0)
    (defun main () (setq *g* (list 3 4)) (setq *k* (move *g*)) (refill) (car *g*)))
   :gives 9)
  ("a global variable moved out of, and filled again on one way through a function called"
   ((defvar *g* nil) (defvar *k* nil)
    (defun maybe (n) (when (= n 1) (setq *g* (list 9))) 0)
    (defun main () (setq *g* (list 3 4)) (setq *k* (move *g*)) (maybe 1) (car *g*)))
   :refused xo-lisp:used-after-move :about *g*
   :right 9 :lifts "a check that follows what a number is known to be")
  ("a function called that fills a global variable before it reads it, after the variable is moved out of"
   ((defvar *g* nil) (defvar *k* nil)
    (defun fresh () (setq *g* (list 7)) (car *g*))
    (defun main () (setq *g* (list 3 4)) (setq *k* (move *g*)) (+ (fresh) (car *k*))))
   :gives 10)
  ("a function called that uses another global variable, after one is moved out of"
   ((defvar *g* nil) (defvar *k* nil)
    (defun other () (car *k*))
    (defun main () (setq *g* (list 3 4)) (setq *k* (move *g*)) (other)))
   :gives 3)
  ("a function that ends by calling itself, and puts each number before a global list"
   ((defvar *g* nil)
    (defun fill-up (n) (if (= n 0) 0 (progn (setq *g* (cons n (move *g*))) (fill-up (- n 1)))))
    (defun main () (fill-up 3) (car *g*)))
   :gives 1)
  ("a function that ends by calling itself, and moves out of a global variable each time"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash-all (n) (if (= n 0) 0 (progn (setq *k* (move *g*)) (stash-all (- n 1)))))
    (defun main () (setq *g* (list 1 2)) (stash-all 2) (car *k*)))
   :refused xo-lisp:used-after-move :about *g*
   :differs "The second time round it would move nothing, and free what the first kept."
   :lisp-gives 1 :lifts "a global variable that still holds what was moved out of it, with something kept as the program runs to say which owns")
  ("two functions that end by calling each other, one of which moves out of a global variable"
   ((defvar *g* nil) (defvar *k* nil)
    (defun a (n) (if (= n 0) (progn (setq *k* (move *g*)) 0) (b (- n 1))))
    (defun b (n) (if (= n 0) 0 (a (- n 1))))
    (defun main () (setq *g* (list 1 2)) (b 3) (car *g*)))
   :refused xo-lisp:used-after-move :about *g*
   :differs "B may leave the variable empty, since A does."
   :lisp-gives 1 :lifts "a global variable that still holds what was moved out of it, with something kept as the program runs to say which owns")
  ("three functions that end by calling each other in a ring, one of which moves out of a global variable"
   ((defvar *g* nil) (defvar *k* nil)
    (defun c (n) (if (= n 0) (progn (setq *k* (move *g*)) 0) (b (- n 1))))
    (defun b (n) (if (= n 1) (a 0) (if (= n 2) (c 0) 0)))
    (defun a (n) (if (= n 7) (b 2) 0))
    (defun main () (setq *g* (list 5 6)) (c 9) (setq *g* (list 1 2)) (a 7) (car *g*)))
   :refused xo-lisp:used-after-move :about *g*
   :differs "A may leave the variable empty, since B calls C, which does."
   :lisp-gives 1 :lifts "a global variable that still holds what was moved out of it, with something kept as the program runs to say which owns")
  ("a function that fills a global variable and ends by calling one of a ring that may move out of it"
   ((defvar *g* nil) (defvar *k* nil)
    (defun c (n) (if (= n 0) (progn (setq *k* (move *g*)) 0) (if (= n 5) (b 4) (x 0))))
    (defun b (n) (if (= n 1) (a 0) (if (= n 2) (c 0) 0)))
    (defun a (n) (if (= n 7) (b 2) 0))
    (defun x (n) (setq *g* (list 8 8)) (a 7))
    (defun main ()
      (setq *g* (list 5 6)) (c 5) (setq *g* (list 1 2)) (setq *k* (move *g*)) (x 0) (car *g*)))
   :refused xo-lisp:used-after-move :about *g*
   :right 8 :lifts "a check that follows what a number is known to be")
  ("a function that ends by calling itself, and fills a global variable on the way that does not"
   ((defvar *g* nil) (defvar *k* nil)
    (defun reset (n) (if (= n 0) (progn (setq *g* (list 9)) 0) (reset (- n 1))))
    (defun fresh () (reset 2) (car *g*))
    (defun main () (setq *g* (list 3 4)) (setq *k* (move *g*)) (fresh)))
   :gives 9)
  ("a function that ends by calling itself, and fills a global variable on only one of the ways that do not"
   ((defvar *g* nil) (defvar *k* nil)
    (defun reset (n)
      (if (= n 0) (progn (setq *g* (list 9)) 0) (if (= n 9) 1 (reset (- n 1)))))
    (defun main () (setq *g* (list 3 4)) (setq *k* (move *g*)) (reset 9) (car *g*)))
   :refused xo-lisp:used-after-move :about *g*
   :differs "RESET gives 1 when it is given 9, and has filled nothing."
   :lisp-gives 3 :lifts "a global variable that still holds what was moved out of it, with something kept as the program runs to say which owns")
  ("a function that fills a global variable, and moves out of it before it ends by calling itself"
   ((defvar *g* nil) (defvar *k* nil)
    (defun b (n)
      (setq *g* (list 7 8))
      (if (= n 0) 0 (progn (setq *k* (move *g*)) (b (- n 1)))))
    (defun main () (b 3) (car *g*)))
   :refused xo-lisp:used-after-move :about *g*
   :right 7 :lifts "what a function leaves moved being worked out with what the function it ends by calling fills")
  ("two functions that end by calling each other, each of which fills a global variable on the way that does not"
   ((defvar *g* nil) (defvar *k* nil)
    (defun a (n) (if (= n 0) (progn (setq *g* (list 9)) 0) (b (- n 1))))
    (defun b (n) (if (= n 0) (progn (setq *g* (list 7)) 0) (a (- n 1))))
    (defun main () (setq *g* (list 3 4)) (setq *k* (move *g*)) (a 1) (car *g*)))
   :refused xo-lisp:used-after-move :about *g*
   :right 7 :lifts "what a function fills being worked out for functions that end by calling each other, as it is for one that ends by calling itself")
  ("a function called that fills a global variable and reads it, each only if it is given 1"
   ((defvar *g* nil) (defvar *k* nil)
    (defun fresh (n) (when (= n 1) (setq *g* (list 9))) (if (= n 1) (car *g*) 0))
    (defun main () (setq *g* (list 3 4)) (setq *k* (move *g*)) (fresh 1)))
   :refused xo-lisp:used-after-move :about *g*
   :right 9 :lifts "a check that follows what a number is known to be")
  ("a function that moves out of a global variable, called in a loop"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main () (setq *g* (list 3 4)) (dotimes (i 2) (stash)) (car *k*)))
   :refused xo-lisp:used-after-move :about *g*
   :differs "The second time round the call would move nothing, and free what the first kept."
   :lisp-gives 3 :lifts "a global variable that still holds what was moved out of it, with something kept as the program runs to say which owns")
  ("a global variable filled at the end of a loop, after a function called moves out of it"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main ()
      (let ((s 0))
        (setq *g* (list 0 4))
        (dotimes (i 3) (stash) (setq s (+ s (car *k*))) (setq *g* (list (+ i 1) 4)))
        s)))
   :gives 3)
  ("a global variable filled at the top of a loop, and moved out of by a function called after"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun main ()
      (let ((s 0))
        (dotimes (i 3) (setq *g* (list i 4)) (stash) (setq s (+ s (car *k*))))
        s)))
   :gives 3)
  ("a global variable filled at the top of a loop, and moved out of after"
   ((defvar *g* nil) (defvar *k* nil)
    (defun main ()
      (let ((s 0))
        (dotimes (i 3) (setq *g* (list i 4)) (setq *k* (move *g*)) (setq s (+ s (car *k*))))
        s)))
   :gives 3)
  ("a function kept as a value that moves out of a global variable, and the variable read after it is called"
   ((defvar *g* nil) (defvar *k* nil)
    (defun stash () (setq *k* (move *g*)) 0)
    (defun keep () 0)
    (defun main ()
      (setq *g* (list 3 4))
      (let ((f (if (car *g*) #'stash #'keep)))
        (declare (type (function () (unsigned-byte 8)) f))
        (funcall f))
      (car *g*)))
   :refused xo-lisp:used-after-move :about *g*
   :differs "What F holds may be STASH, which leaves the variable empty."
   :lisp-gives 3 :lifts "a global variable that still holds what was moved out of it, with something kept as the program runs to say which owns"))


(define-catalog "Leaving early"
  ("a block left early, inside the LET that owns a list"
   ((defun pick (n)
      (let ((xs (list 1 2))) (block b (when (= n 0) (return-from b 0)) (car xs))))
    (defun main () (pick 1)))
   :gives 1)
  ("a function left early frees what its LET owns"
   ((defvar *n* 3)
    (defun f () (let ((xs (list 1 2))) (when (= *n* 3) (return-from f 9)) (car xs)))
    (defun main () (f)))
   :gives 9)
  ("a list that is the value of its LET is given on, and not freed"
   ((defun make () (let ((xs (list 5 6))) xs)) (defun main () (let ((ys (make))) (car ys))))
   :gives 5)
  ("a list given back early, and at the end"
   ((defvar *n* 3)
    (defun make () (let ((xs (list 5 6))) (when (= *n* 3) (return-from make xs)) xs))
    (defun main () (let ((ys (make))) (car ys))))
   :gives 5)
  ("one of two lists is the value, and the other is freed"
   ((defvar *n* 3)
    (defun make () (let ((xs (list 5)) (ys (list 6))) (if (= *n* 3) xs ys)))
    (defun main () (let ((zs (make))) (car zs))))
   :gives 5)
  ("a list bound inside a loop is freed each time round"
   (let ((s 0)) (dotimes (i 3) (let ((xs (list i i))) (setq s (+ s (car xs))))) s)
   :gives 3))

(define-catalog "Structures and arrays"
  ("a structure is made, read, and freed"
   ((defstruct pt (x 0 :type (unsigned-byte 8)) (y 0 :type (unsigned-byte 8)))
    (defun main () (let ((p (make-pt :x 3 :y 4))) (+ (pt-x p) (pt-y p)))))
   :gives 7)
  ("a structure changed by a function that says it may"
   ((defstruct pt (x 0 :type (unsigned-byte 8)))
    (defun bump (p) (declare (mutable p)) (incf (pt-x p)))
    (defun main () (let ((p (make-pt :x 3))) (bump p) (pt-x p))))
   :gives 4)
  ("a list kept in a field of a structure"
   ((defstruct bag (items nil :type list))
    (defun main () (let ((b (make-bag :items (list 1 2)))) (car (bag-items b)))))
   :gives 1)
  ("a variable moved into a field, and used after"
   ((defstruct bag (items nil :type list))
    (defun main ()
      (let ((xs (list 1 2)))
        (let ((b (make-bag :items (move xs)))) (+ (car (bag-items b)) (car xs))))))
   :refused xo-lisp:used-after-move :about xs
   :differs "XS holds nothing after the move: the structure owns the list."
   :lisp-gives 2)
  ("a field's list held while the field is given a new one"
   ((defstruct bag (items nil :type list))
    (defun main ()
      (let ((b (make-bag :items (list 1 2))))
        (let ((p (bag-items b))) (setf (bag-items b) (list 9)) (car p)))))
   :refused xo-lisp:borrow-conflict :about b
   :unsafe "The old list is freed, and P points at it.")
  ("an array of numbers, changed and read"
   (let ((a (make-array 3 :initial-element 2))) (setf (aref a 1) 5) (+ (aref a 0) (aref a 1)))
   :gives 7)
  ("one field's list held while another field is given a new one"
   ((defstruct two (a nil :type list) (b nil :type list))
    (defun main ()
      (let ((s (make-two :a (list 1) :b (list 2))))
        (let ((p (two-a s))) (setf (two-b s) (list 9)) (+ (car p) (car (two-b s)))))))
   :refused xo-lisp:borrow-conflict :about s
   :right 10 :lifts "a borrow of one field that leaves the other fields free to be changed"))

(define-catalog "Types"
  ("a number where a list is wanted"
   (car 5)
   :refused xo-lisp:type-mismatch
   :wrong "CAR of a number is an error.")
  ("true where a number is wanted"
   (+ 1 (= 1 1))
   :refused xo-lisp:type-mismatch
   :wrong "T is no number.")
  ("a number too big for the byte a parameter is declared to be"
   ((defun f (a) (declare (type (unsigned-byte 8) a)) a) (defun main () (f 300)))
   :refused xo-lisp:type-mismatch
   :wrong "300 is no (unsigned-byte 8).")
  ("a function given too few arguments"
   ((defun f (a b) (+ a b)) (defun main () (f 1)))
   :refused xo-lisp:malformed-form
   :wrong "F takes two.")
  ("a function of two arguments where one of one is wanted"
   ((defun ap (f)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f 1))
    (defun two (a b) (+ a b))
    (defun main () (ap #'two)))
   :refused xo-lisp:type-mismatch
   :wrong "TWO would be called with one argument.")
  ("a structure of one kind read as another"
   ((defstruct pt (x 0 :type (unsigned-byte 8)))
    (defstruct sz (w 0 :type (unsigned-byte 8)))
    (defun main () (let ((s (make-sz :w 2))) (pt-x s))))
   :refused xo-lisp:type-mismatch
   :wrong "An SZ is no PT.")
  ("a list of numbers given a list to hold"
   (let ((xs (list 1 2))) (push (list 7) xs) (car (car xs)))
   :refused xo-lisp:type-mismatch
   :right 7 :lifts "a place that holds a number or a list, with something kept as the program runs to say which: what is freed goes by the type so far")
  ("a variable given a number, and then a list"
   (let ((x 1)) (setq x (list 4)) (car x))
   :refused xo-lisp:type-mismatch
   :right 4 :lifts "giving the variable a type for each stretch between one SETQ and the next")
  ("an IF that is a number down one arm and a list down the other"
   ((defvar *n* 1) (defun main () (let ((x (if (= *n* 1) 5 (list 1)))) (if (listp x) 0 x))))
   :refused xo-lisp:type-mismatch
   :right 5 :lifts "a place that holds a number or a list, with something kept as the program runs to say which: what is freed goes by the type so far")
  ("a function that waits on itself"
   ((defun down (n) (if (= n 0) 0 (+ 1 (down (- n 1))))) (defun main () (down 3)))
   :refused xo-lisp:recursion :about down
   :decided "Every variable has one place, so a function can't be entered while it waits."
   :lisp-gives 3)
  ("a function that calls itself as its last thing"
   ((defun down (n acc) (if (= n 0) acc (down (- n 1) (+ acc 2)))) (defun main () (down 3 0)))
   :gives 6))

;;; A number or NIL. Whether a place may hold NIL is worked out from the
;;; whole program; a test makes a variable a number only if no SETQ in
;;; the function gives it NIL.

(define-catalog "A number or NIL"
  ("a number or NIL, tested and then used"
   ((defvar *n* 1) (defun f () (when (= *n* 1) 7))
    (defun main () (let ((r (f))) (if r (+ r 1) 0))))
   :gives 8)
  ("the function that gives it defined after the one that uses it"
   ((defvar *n* 1) (defun main () (let ((r (f))) (if r (+ r 1) 0)))
    (defun f () (when (= *n* 1) 7)))
   :gives 8)
  ("nought is true, and NIL is not"
   ((defvar *n* 1) (defun f (c) (when (= c *n*) 0))
    (defun main () (+ (if (f 1) 1 2) (if (f 2) 10 20))))
   :gives 21)
  ("a variable given a number, and then NIL"
   (let ((x 5)) (setq x nil) (if x 1 2))
   :gives 2)
  ("NIL that comes through two functions defined later"
   ((defun main () (let ((x (c))) (setq x nil) (if x 1 2))) (defun c () (b)) (defun b () 5))
   :gives 2)
  ("a function given what it gave"
   ((defun f (x) x) (defun main () (if (f (f nil)) 1 (f (f 3)))))
   :gives 3)
  ("a test for NIL that leaves, and the number after it"
   ((defvar *n* 1) (defun f () (when (= *n* 1) 5))
    (defun main () (let ((k (f))) (when (null k) (return-from main 0)) (+ k 1))))
   :gives 6)
  ("tested again after it is given NIL"
   ((defvar *n* 1)
    (defun main ()
      (let ((x (when (= *n* 1) 5))) (if (and x (progn (setq x nil) t)) (if x 1 2) 3))))
   :gives 2)
  ("used as a number with no test"
   ((defvar *n* 2) (defun f () (when (= *n* 1) 7)) (defun main () (+ 1 (f))))
   :stops "F gives NIL, which is no number, and the program stops where it is added to."
   :lisp-signals t)
  ("given NIL within the test, and used as a number where it came out true"
   ((defvar *n* 1)
    (defun main ()
      (let ((x (when (= *n* 1) 5))) (if (and x (progn (setq x nil) t)) (+ x 1) 3))))
   :stops "X is NIL where it is added to: the SETQ is seen, and X is looked at there."
   :lisp-signals t)
  ("used past a tag that is gone to round the test"
   ((defvar *n* 2) (defun f () (when (= *n* 1) 5))
    (defun main ()
      (let ((k (f)) (s 0))
        (tagbody (go a) (when (null k) (return-from main 9)) a (setq s (+ k 1)))
        s)))
   :stops "K is NIL at the tag, and is looked at where it is added to."
   :lisp-signals t)
  ("given NIL in one arm and used as a number in the other"
   (let ((x nil) (s 0))
     (dolist (e (list 1 2 3 4)) (if x (progn (incf s x) (setq x nil)) (setq x e)))
     s)
   :gives 4)
  ("a number or NIL in a list"
   ((defvar *n* 1)
    (defun main () (let ((v (list (when (= *n* 1) 0) nil))) (if (car v) 1 2))))
   :refused xo-lisp:type-mismatch
   :right 1 :lifts "a list that holds a number or NIL")
  ("a number or NIL compared with a number"
   ((defvar *n* 1) (defun main () (let ((x (when (= *n* 1) 4))) (if (eq x 4) 1 2))))
   :gives 1)
  ("a number of two bytes or NIL"
   ((defvar *n* 1) (defun f () (when (= *n* 1) 300)) (defun main () (if (f) 1 2)))
   :refused xo-lisp:not-built
   :right 1 :lifts "a number of 16 bits or NIL, which is three bytes"))

;;; The first of an empty list is NIL, as it is in Common Lisp. For a list
;;; of numbers that is false where it is tested, and what a variable that
;;; is tested holds; used as a number, it stops the program, where Common
;;; Lisp signals an error.

(define-catalog "NIL where a number is used"
  ("a parameter left out with no value, used as a number"
   ((defun f (a &optional b) (+ a b))
    (defun main () (f 5)))
   :stops "B is NIL, and the program stops where it is added."
   :lisp-signals t)
  ("what a function gives, where it gives a number"
   ((defun f (c) (when c 5))
    (defun main () (+ 1 (f t))))
   :gives 6)
  ("what a function gives, where it gives NIL"
   ((defun f (c) (when c 5))
    (defun main () (+ 1 (f nil))))
   :stops "F gives NIL, and the program stops where it is added to."
   :lisp-signals t)
  ("a variable given NIL after the test that found it a number"
   (let ((x (when (= 1 1) 1))) (when x (setq x nil) (+ x 1)))
   :stops "The SETQ is seen, and X is looked at again where it is added to."
   :lisp-signals t)
  ("a variable used past a loop that the test for NIL only leaves"
   ((defun f (c) (when c 5))
    (defun main ()
      (let ((k (f nil))) (when (null k) (loop (return))) (+ k 1))))
   :stops "K is NIL past the loop."
   :lisp-signals t)
  ("a LAMBDA given NIL where the type of the function says a number"
   ((declaim (inline ap))
    (defun ap (g a)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) g))
      (funcall g a))
    (defun main () (ap (lambda (e) (if e 1 7)) nil)))
   :stops "What the type says is a number is NIL."
   :lisp-signals t)
  ("an AND whose first part is a number, used as a number"
   ((defun f (a b) (+ 1 (and a b)))
    (defun g (c) (when (> c 0) c))
    (defun main () (f (g 1) 7)))
   :gives 8)
  ("an AND whose first part is NIL, used as a number"
   ((defun f (a b) (+ 1 (and a b)))
    (defun g (c) (when (> c 0) c))
    (defun main () (f (g 0) 7)))
   :stops "The AND gives NIL."
   :lisp-signals t)
  ("an AND whose first part is a test that holds, used as a number"
   ((defun f (a b) (+ 1 (and (> a 1) b)))
    (defun main () (f 3 7)))
   :gives 8)
  ("an AND whose first part is a test that fails, used as a number"
   ((defun f (a b) (+ 1 (and (> a 1) b)))
    (defun main () (f 1 7)))
   :stops "The AND gives NIL."
   :lisp-signals t)
  ("an AND of a variable that a SETQ gives NIL further down, used as a number"
   (let ((a 1) (r 0)) (setq r (+ 1 (and a 5))) (setq a nil) r)
   :gives 6)
  ("a variable given NIL beside the variable it is known through"
   (let ((x (when (= 1 1) 1)))
     (let ((none (null x)) (z (progn (setq x nil) 1)))
       (if none z (+ x 1))))
   :stops "X is NIL by the time it is added to."
   :lisp-signals t)
  ("a variable known through another that is given a new value, where it is a number"
   (let ((x (when (= 1 1) 1)))
     (let ((none (null x)))
       (setq none nil)
       (if none 0 (+ x 1))))
   :gives 2)
  ("a variable known through another that is given a new value, where it is NIL"
   (let ((x (when (= 1 2) 1)))
     (let ((none (null x)))
       (setq none nil)
       (if none 0 (+ x 1))))
   :stops "NONE no longer says whether X is NIL, and X is."
   :lisp-signals t)
  ("a number or NIL compared with a number by <"
   ((defvar *n* 2)
    (defun main () (let ((x (when (= *n* 1) 4))) (if (< x 4) 1 2))))
   :stops "NIL is no number to compare."
   :lisp-signals t)
  ("a number or NIL counted up"
   ((defvar *n* 2)
    (defun main () (let ((x (when (= *n* 1) 4))) (incf x) 3)))
   :stops "NIL is no number to add to."
   :lisp-signals t)
  ("a number or NIL as how many times a DOTIMES goes round"
   ((defvar *n* 2)
    (defun main () (let ((x (when (= *n* 1) 4)) (s 0)) (dotimes (i x) (incf s)) s)))
   :stops "NIL is no number of times."
   :lisp-signals t)
  ("a number or NIL given to a parameter declared a number, where it is a number"
   ((defvar *n* 1)
    (defun g (a) (declare (type (unsigned-byte 8) a)) (+ a 3))
    (defun main () (let ((x (when (= *n* 1) 4))) (g x))))
   :gives 7)
  ("a number or NIL given to a parameter declared a number, where it is NIL"
   ((defvar *n* 2)
    (defun g (a) (declare (type (unsigned-byte 8) a)) 7)
    (defun main () (let ((x (when (= *n* 1) 4))) (g x))))
   :stops "What is declared a number is given NIL."
   :lisp-signals t)
  ("a number or NIL given to a variable declared a number, where it is a number"
   ((defvar *n* 1)
    (defun main ()
      (let ((y (when (= *n* 1) 4)))
        (let ((x y)) (declare (type (unsigned-byte 8) x)) (+ x 1)))))
   :gives 5)
  ("a number or NIL given to a parameter that only tests it"
   ((defvar *n* 2)
    (defun g (a) (if a 1 7))
    (defun main () (let ((x (when (= *n* 1) 4))) (g x))))
   :gives 7)
  ("a number or NIL that is never used as a number"
   ((defvar *n* 2)
    (defun main () (let ((x (when (= *n* 1) 4))) (if (eq x nil) 1 2))))
   :gives 1)
  ("a number or NIL used as a number in a loop, till a SETQ gives it NIL"
   ((defvar *n* 1)
    (defun main ()
      (let ((x (when (= *n* 1) 4)) (s 0))
        (dotimes (i 3) (when x (incf s x) (when (= i 1) (setq x nil))))
        s)))
   :gives 8)
  ("a variable given what is popped at the foot of a loop, tested at its head"
   (let ((l (list 3 4 5)) (n 0))
     (let ((x (pop l)))
       (loop (unless x (return n)) (incf n x) (setq x (pop l)))))
   :gives 12)
  ("what is used as a number and thrown away"
   ((defvar *n* 2)
    (defun main () (let ((x (when (= *n* 1) 4))) (+ x 1) 9)))
   :stops "The sum is worked out though it is not wanted, as Common Lisp works it out."
   :lisp-signals t)
  ;; What is only given on is not looked at.
  ("a variable given NIL after the test, and copied to another that is tested"
   (let ((x 5) (y 0)) (when x (setq x nil) (setq y x)) (if y 1 2))
   :gives 2)
  ("a variable given NIL after the test, as a part of an OR"
   (let ((x 5)) (when x (setq x nil) (or x 7)))
   :gives 7)
  ("a variable given NIL after the test, given to a function that tests it"
   ((defun g (a) (if a 1 2))
    (defun main () (let ((x 5)) (when x (setq x nil) (g x)))))
   :gives 2)
  ("a variable given NIL after the test, and given back by its function"
   ((defun f () (let ((x 5)) (when x (setq x nil) x)))
    (defun main () (if (f) 1 2)))
   :gives 2)
  ("a variable known through another that is given a new value, and given back"
   (let ((z 1)) (let ((none (null z))) (setq z nil) (if none 1 z)))
   :gives nil)
  ("a variable known through another that is given a new value, as the last of an AND"
   (let* ((x nil) (y x)) (setq y 1) (and y x))
   :gives nil)
  ("a variable given what is popped after the test at the head of a loop, and copied"
   (let ((l (list 1 2 3)) (x 0) (last 0) (n 0))
     (loop (unless x (return)) (setq x (pop l)) (setq last x) (incf n))
     (if last 100 n))
   :gives 4)
  ("a number or NIL looked for in a list by MEMBER, where it is NIL"
   ((defvar *n* 2)
    (defun main () (let ((x (when (= *n* 1) 4)) (l (list 1 2))) (if (member x l) 1 2))))
   :stops "MEMBER compares what it looks for as a number."
   :lisp-gives 2 :lifts "a MEMBER that looks for a number or NIL")
  ("NIL added to what leaves the function before the sum is made"
   ((defvar *n* 2)
    (defun run () (let ((x (when (= *n* 1) 4))) (+ x (return-from run 7))))
    (defun main () (run)))
   :stops "It is looked at where it is worked out, before what leaves is come to."
   :lisp-gives 7 :lifts "looking at a number or NIL where it is used, and not where it is worked out")
  ("a number or NIL compared with a number by EQ, where it is NIL"
   ((defvar *n* 2)
    (defun main () (let ((x (when (= *n* 1) 4))) (if (eq x 0) 1 2))))
   :stops "EQ takes two numbers."
   :lisp-gives 2 :lifts "an EQ of a number or NIL with a number")
  ;; Where only numbers are held, NIL can't be put, and the program stops
  ;; though Common Lisp goes on.
  ("NIL put in a list of numbers"
   ((defvar *n* 2)
    (defun main () (let ((v (list (when (= *n* 1) 0) 3))) (if (car v) 1 2))))
   :stops "A list of numbers holds no NIL."
   :lisp-gives 2 :lifts "a list that holds a number or NIL")
  ("NIL put at the front of a list of numbers by CONS"
   ((defvar *n* 2)
    (defun main () (let ((x (when (= *n* 1) 4))) (let ((l (cons x nil))) (if (car l) 1 2)))))
   :stops "A list of numbers holds no NIL."
   :lisp-gives 2 :lifts "a list that holds a number or NIL")
  ("NIL put in an array of numbers"
   ((defvar *n* 2)
    (defun main ()
      (let ((a (make-array 2 :initial-element 1)) (x (when (= *n* 1) 4)))
        (setf (aref a 0) x)
        (if (aref a 0) 1 2))))
   :stops "An array of numbers holds no NIL."
   :lisp-gives 2 :lifts "an array that holds a number or NIL")
  ("a number or NIL as the key of a CASE"
   ((defvar *n* 2)
    (defun main () (let ((x (when (= *n* 1) 4))) (case x (4 1) (t 2)))))
   :stops "CASE compares its key as a number."
   :lisp-gives 2 :lifts "a CASE whose key is a number or NIL"))

(define-catalog "The first of an empty list"
  ("the first of an empty list as the arm of an IF that a THE says is a number, thrown away"
   (let ((g (list 4)) (h (list 2))) (pop g) (the (unsigned-byte 8) (if (car h) (car g) 1)) 3)
   :stops "The THE says there is a number, and down that arm there is none."
   :lisp-signals t)
  ("the first of an empty list as the arm of an IF that a THE says is a number, tested"
   (let ((g (list 4)) (h (list 2))) (pop g) (if (the (unsigned-byte 8) (if (car h) (car g) 1)) 1 2))
   :stops "The THE says there is a number, and down that arm there is none."
   :lisp-signals t)
  ("an IF that a THE says is a number, down the arm that is one"
   (let ((g (list 4)) (h (list 2))) (pop g) (pop h) (the (unsigned-byte 8) (if (car h) (car g) 1)))
   :gives 1)
  ("the first of an empty list that a THE says is a number, thrown away"
   (let ((g (list 1))) (pop g) (the (unsigned-byte 8) (car g)) 3)
   :stops "The THE says there is a number, and there is none."
   :lisp-signals t)
  ("the first of an empty list that a THE says is a number, tested"
   (let ((g (list 1))) (pop g) (if (the (unsigned-byte 8) (car g)) 1 2))
   :stops "The THE says there is a number, and there is none."
   :lisp-signals t)
  ("what is popped from an empty list that a THE says is a number, in a variable that is tested"
   (let ((g (list 1))) (pop g) (let ((x (the (unsigned-byte 8) (pop g)))) (if x 1 2)))
   :stops "The THE says there is a number, and there is none."
   :lisp-signals t)
  ("the first of a list that a THE says is a number"
   (let ((g (list 4 5))) (pop g) (+ (the (unsigned-byte 8) (car g)) (if (the (unsigned-byte 8) (car g)) 1 2)))
   :gives 6)
  ("the first of an empty list and of another, in a sum that is cut to its bits and only tested"
   (let ((g (list 1)) (h (list 1))) (pop g) (if (logand (+ (car g) (car h)) 3) 1 2))
   :stops "Each is held for the sum, and is used as a number by it."
   :lisp-signals t)
  ("the first of an empty list and a SETQ, in a sum that is cut to its bits and thrown away"
   (let ((g (list 1)) (x 2)) (pop g) (logand (+ (car g) (setq x 3)) 255) x)
   :stops "It is held for the sum, and is used as a number by it."
   :lisp-signals t)
  ("a sum of two firsts cut to its bits, last in a LET that owns the list and is thrown away"
   (let ((acc 0))
     (dotimes (r 2)
       (let ((g (list 113 31))) (pop g) (logand (+ (car (cdr g)) (nth 0 g)) 255)))
     acc)
   :stops "The LET gives nothing, and the sum is worked as far as its firsts all the same."
   :lisp-signals t)
  ("what is popped from an empty list last in a LET that owns it, and thrown away"
   (let ((n 0)) (dotimes (r 2) (let ((l (list 1))) (pop l) (pop l))) n)
   :gives 0)
  ("the first of an empty list in a sum that is cut to its bits and thrown away"
   (let ((l (list 1))) (pop l) (logand (+ (car l) 1) 255) 3)
   :stops "It is used as a number, though what is made of it is not wanted."
   :lisp-signals t)
  ("what is popped from an empty list in a sum that is cut to its bits and thrown away"
   (let ((l (list 1))) (pop l) (logand (+ (pop l) 1) 255) 3)
   :stops "It is used as a number, though what is made of it is not wanted."
   :lisp-signals t)
  ("the first of an empty list compared, and the answer thrown away"
   (let ((l (list 1))) (pop l) (< (car l) 1) 3)
   :stops "It is used as a number, though the answer is not wanted."
   :lisp-signals t)
  ("the first of an empty list in bits that are only tested"
   (let ((l (list 1))) (pop l) (if (logand (car l) 3) 1 2))
   :stops "It is used as a number, though only whether the bits are NIL is asked."
   :lisp-signals t)
  ("the first of an empty list asked whether it is NIL, and the answer thrown away"
   (let ((l (list 1))) (pop l) (not (car l)) 3)
   :gives 3)
  ("two popped in a sum that is cut to its bits and thrown away"
   (let ((l (list 1 2 3))) (logand (+ (pop l) (pop l)) 255) (car l))
   :gives 3)
  ("the car of an empty list of numbers, tested"
   ((defun f (xs) (if (car xs) 1 2))
    (defun main () (let ((l (list 1))) (pop l) (f l))))
   :gives 2)
  ("the car of a list whose first is nought, tested"
   (let ((l (list 0 5))) (if (car l) 1 2))
   :gives 1)
  ("the car of NIL written out, tested"
   (if (car nil) 1 2)
   :gives 2)
  ("the car of an empty list of numbers of 16 bits, tested"
   (let ((l (list 1000))) (+ (if (car l) 1 2) (progn (pop l) (if (car l) 10 20))))
   :gives 21)
  ("the car of an empty list of lists"
   (let ((l (list (list 1 2)))) (pop l) (if (car l) 1 2))
   :gives 2)
  ("the cdr of an empty list"
   (let ((l (list 7))) (pop l) (if (cdr l) 1 2))
   :gives 2)
  ("NOT and NULL of the car of a list"
   (let ((l (list 7))) (+ (if (not (car (cdr l))) 10 20) (if (null (car l)) 1 2)))
   :gives 12)
  ("AND of the firsts of two lists, one empty"
   (let ((l (list 7)) (e (list 1))) (pop e) (if (and (car l) (car e)) 1 2))
   :gives 2)
  ("OR of the first of an empty list and a number"
   (let ((e (list 1))) (pop e) (or (car e) 30))
   :gives 30)
  ("OR of the first of a list and a number"
   (let ((e (list 1))) (or (car e) 30))
   :gives 1)
  ("WHEN of the first of an empty list, which gives NIL"
   (let ((e (list 1))) (pop e) (let ((r (when (car e) 5))) (if r 1 2)))
   :gives 2)
  ("SECOND and THIRD past the end, tested"
   (let ((l (list 7))) (+ (if (second l) 1 2) (if (third l) 10 20) (if (first l) 100 200)))
   :gives 122)
  ("NTH past the end, tested"
   (let ((l (list 7 8))) (+ (if (nth 5 l) 1 2) (if (nth 1 l) 10 20)))
   :gives 12)
  ("NTH past the end, in variables that are tested"
   (let ((l (list 3 4))) (let ((a (nth 1 l)) (b (nth 2 l))) (+ (if a a 100) (if b b 50))))
   :gives 54)
  ("a pop of an empty list, tested"
   (let ((l (list 0 7)) (n 0)) (loop (if (pop l) (incf n) (return n))))
   :gives 2)
  ("a pop of an empty list, which stays empty"
   (let ((l (list 7))) (pop l) (pop l) (pop l) (if l 1 2))
   :gives 2)
  ("a pop into a variable that is tested, until the list is empty"
   (let ((l (list 0 7 9)) (n 0))
     (loop (let ((x (pop l))) (if x (incf n (+ x 1)) (return n)))))
   :gives 19)
  ("a pop into a variable, left by a test when the list is empty"
   (let ((l (list 3 7 9)) (n 0))
     (loop (let ((x (pop l))) (unless x (return n)) (incf n x))))
   :gives 19)
  ("a pop into a variable set again and again, copied to be tested"
   (let ((l (list 3 4)) (x 0) (n 0))
     (loop (setq x (pop l)) (let ((k x)) (when (null k) (return n)) (incf n k))))
   :gives 7)
  ("the first of a list given to a parameter that is tested"
   ((defun f (x) (if x (+ x 1) 0))
    (defun main () (let ((l (list 3))) (+ (f (car l)) (f (car (cdr l))) (f 5)))))
   :gives 10)
  ("the first of an empty list in a variable declared a number or NIL"
   ((defun f (xs)
      (let ((x (car xs))) (declare (type (or null (unsigned-byte 8)) x)) (if x x 99)))
    (defun main () (let ((l (list 1))) (+ (f l) (progn (pop l) (f l))))))
   :gives 100)
  ("the first of an empty list in a variable used in a closure after a test"
   (let ((l (list 3))) (let ((x (car l))) (if x (funcall (lambda (y) (+ x y)) 1) 0)))
   :gives 4)
  ("the variable of a DOLIST, tested and used as a number"
   (let ((l (list 3 0 9)) (n 0)) (dolist (x l) (when x (incf n)) (incf n x)) n)
   :gives 15)
  ("DOLIST and LENGTH of an empty list"
   (let ((l (list 1)) (n 0)) (pop l) (dolist (x l) (incf n)) (+ n (length l)))
   :gives 0)
  ("the car of an empty list of numbers, used as a number"
   ((defun f (xs) (+ 1 (car xs)))
    (defun main () (let ((l (list 1))) (pop l) (f l))))
   :stops "NIL is no number." :lisp-signals t)
  ("a pop of an empty list, used as a number"
   (let ((l (list 7))) (pop l) (+ 1 (pop l)))
   :stops "NIL is no number." :lisp-signals t)
  ("NTH past the end, used as a number"
   (let ((l (list 7 8))) (+ 1 (nth 5 l)))
   :stops "NIL is no number." :lisp-signals t)
  ("a number put in the car of an empty list"
   (let ((l (list 1))) (pop l) (setf (car l) 5) 3)
   :stops "There is no cell to put it in." :lisp-signals t)
  ("a list put in the cdr of an empty list"
   (let ((l (list 1))) (pop l) (setf (cdr l) nil) 3)
   :stops "There is no cell to put it in." :lisp-signals t)
  ("the first of a list in a variable that is tested, and used without the test"
   (let ((l (list 3 7 9))) (let ((x (car l))) (when x (setf (car l) 1)) (+ x 1)))
   :gives 4)
  ("the first of an empty list of numbers of 16 bits, in a variable that is tested"
   (let ((l (list 1000))) (pop l) (let ((x (car l))) (if x 1 2)))
   :stops "A number of 16 bits or NIL is not held, so the variable is a number."
   :lisp-gives 2 :lifts "a number of 16 bits or NIL, which is three bytes")
  ("the first of an empty list given back by a function, and tested by its caller"
   ((defun f (l) (car l)) (defun main () (let ((l (list 3))) (pop l) (if (f l) 1 2))))
   :gives 2)
  ("a SETQ of what is popped, tested, until the list is empty"
   ((defvar *cur* nil)
    (defun main ()
      (let ((n 0) (q (list 1 2))) (loop (unless (setq *cur* (pop q)) (return n)) (incf n)))))
   :gives 2)
  ("a SETQ of the first of an empty list, tested, and the variable tested after"
   (let ((l (list 1)) (x 0)) (pop l) (+ (if (setq x (car l)) 1 2) (if x 10 20)))
   :gives 22)
  ("a SETQ of a SETQ of the first of an empty list"
   (let ((l (list 1)) (x 0) (y 0))
     (pop l) (setq y (setq x (car l))) (+ (if x 10 20) (if y 1 2)))
   :gives 22)
  ("a SETQ of the first of an empty list, tested, of a variable tested nowhere else"
   (let ((l (list 1)) (x 5)) (pop l) (if (setq x (car l)) 1 2))
   :gives 2)
  ("a variable tested, then given the first of an empty list by SETQ and used as a number"
   (let ((l (list 3 4)) (x 5)) (when x (setq x (nth 3 l)) (+ x 1)))
   :stops "The test was of what it held before, and it is looked at again where it is added to."
   :lisp-signals t)
  ("a variable given what is popped by SETQ at the top of a loop, tested, and used as a number"
   (let ((l (list 3 4 5)) (x 0) (n 0))
     (loop (setq x (pop l)) (when (null x) (return n)) (incf n x)))
   :gives 12)
  ("the variable of a DO stepped by what is popped, tested, and used as a number"
   (let ((l (list 3 4 5)) (n 0)) (do ((x (pop l) (pop l))) ((not x) n) (incf n x)))
   :gives 12)
  ("a SETQ of the first of an empty list, used as a number"
   (let ((l (list 1)) (x 0)) (pop l) (+ (if x 10 20) (setq x (pop l))))
   :stops "NIL is no number, and the program stops where it is added."
   :lisp-signals t)
  ("an IF with the first of an empty list for an arm, as the test of a WHEN"
   (let ((l (list 1)) (c 1)) (pop l) (let ((r (when (if (= c 1) (car l) 5) 7))) (if r 1 2)))
   :gives 2)
  ("an IF with what is popped from an empty list for an arm, as a test"
   (let ((l (list 1)) (c 1)) (pop l) (let ((r (if (if (= c 1) (pop l) 5) 7 nil))) (if r 1 2)))
   :gives 2)
  ("a LET that ends in an IF with the first of an empty list for an arm, as a test"
   (let ((l (list 1)) (c 1)) (pop l) (if (let ((q 1)) (if (= c q) (car l) 5)) 1 2))
   :gives 2)
  ("a PROGN that ends in an IF with the first of an empty list for an arm, as a test"
   (let ((l (list 1)) (c 1)) (pop l) (if (progn (incf c) (if (= c 2) (car l) 5)) 1 2))
   :gives 2)
  ("an inline function that ends in an IF with the first of an empty list, tested"
   ((declaim (inline head))
    (defun head (l) (let ((c 1)) (if (= c 1) (car l) 5)))
    (defun main () (let ((l (list 1))) (pop l) (if (head l) 1 2))))
   :gives 2)
  ("a variable declared a number, given the first of a list, and tested"
   (let ((l (list 3))) (let ((x (car l))) (declare (type (unsigned-byte 8) x)) (if x (+ x 1) 2)))
   :gives 4)
  ("a variable declared a number, given the first of an empty list"
   (let ((l (list 3)))
     (pop l)
     (let ((x (car l))) (declare (type (unsigned-byte 8) x)) (if x (+ x 1) 2)))
   :stops "It is declared a number, and NIL is none." :lisp-signals t)
  ("the first of an empty list in a variable, where the list is tested and not the variable"
   (let ((l (list 1))) (pop l) (let ((x (car l))) (if (null l) 0 (+ x 1))))
   :gives 0)
  ("the first of an empty list given by name to a parameter that is tested"
   ((defun f (x &key (y 3)) (if y (+ x 1) x))
    (defun main () (let ((l (list 1))) (pop l) (f 1 :y (car l)))))
   :gives 1)
  ("the first of an empty list copied to a variable that is tested"
   (let ((l (list 1))) (pop l) (let ((x (car l)) (y 0)) (setq y x) (if y 1 2)))
   :gives 2)
  ("the first of an empty list as the key of a CASE"
   (let ((l (list 1))) (pop l) (case (car l) (1 5) (t 7)))
   :stops "The key is compared as a number."
   :lisp-gives 7 :lifts "a CASE on a number or NIL")
  ("the first of an empty list given for a field that holds a number or NIL"
   ((defstruct s (f nil :type (or null (unsigned-byte 8))))
    (defun main () (let ((l (list 1))) (pop l) (let ((s (make-s :f (car l)))) (if (s-f s) 1 2)))))
   :gives 2)
  ("the first of an empty list left by RETURN-FROM, and tested"
   (let ((l (list 1)) (c 2)) (pop l) (if (block b (if (= c 2) (return-from b (car l)) 5)) 1 2))
   :gives 2)
  ("a field of the first of an empty list of structures"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((l (list (make-s :f 3)))) (pop l) (s-f (car l)))))
   :stops "There is no structure to read the field of." :lisp-signals t)
  ("a field of the first of an empty list of structures, read and not used"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((l (list (make-s :f 3)))) (pop l) (s-f (car l)) 9)))
   :stops "The field is read, though nothing uses it." :lisp-signals t)
  ("a field of the first of an empty list of structures, written"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((l (list (make-s :f 3)))) (pop l) (setf (s-f (car l)) 4) 1)))
   :stops "There is no structure to write the field of." :lisp-signals t)
  ("a list put in a field of the first of an empty list of structures"
   ((defstruct bag (items nil :type list))
    (defun main () (let ((l (list (make-bag)))) (pop l) (setf (bag-items (car l)) (list 1)) 1)))
   :stops "There is no structure to write the field of." :lisp-signals t)
  ("a field of a structure past the end of a list"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((l (list (make-s :f 3)))) (s-f (nth 2 l)))))
   :stops "There is no structure to read the field of." :lisp-signals t)
  ("a field of the first of a list of structures that is tested first"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((l (list (make-s :f 3)))) (pop l) (if (car l) (s-f (car l)) 7))))
   :gives 7)
  ("the first of an empty list as the arm of an IF, in a variable that is tested"
   (let ((l (list 3)) (c 1)) (pop l) (let ((x (if (= c 1) (car l) 0))) (if x 1 2)))
   :gives 2))
