;;;; Programs made at random, to find what the tests didn't think of.
;;;;
;;;; A test says what one program gives. This makes programs by number, and
;;;; knows what each should give without being told: a program that the
;;;; compiler takes has to give what the same forms give as Common Lisp,
;;;; and has to use no more of the heap for going round three times than
;;;; for going round once. One the compiler refuses is neither right nor
;;;; wrong here: whether it should have been is for a test to say.
;;;;
;;;; The same number always makes the same program, in any Lisp, so a
;;;; failure can be had again:
;;;;
;;;;   (asdf:load-system "chip8/lisp/fuzz")
;;;;   (xo-lisp/fuzz:fuzz)                       ; the first 2000
;;;;   (xo-lisp/fuzz:fuzz :from 2000 :count 500) ; some others
;;;;   (xo-lisp/fuzz:program 1234)               ; the forms of one
;;;;   (xo-lisp/fuzz:check 1234)                 ; what became of it
;;;;
;;;; It is slow next to the tests, and is run when wanted, not with them.
;;;; What it finds is made a test, of the smallest program that shows it.
;;;;
;;;; The programs are all of one shape, which is where the ownership check
;;;; has the most to get wrong: a function F with two lists, XS and YS, two
;;;; variables P and Q that point into them, and one call of a function K
;;;; that is given five arguments. The arguments read, change, cut, move
;;;; and point elsewhere what the others are given, some of them leave F or
;;;; a block in the middle of the call, and F reads what is left
;;;; afterwards. The tables below say what an argument can be.

(defpackage #:xo-lisp/fuzz
  (:use #:cl)
  (:import-from #:xo-lisp #:move #:owned #:mutable)
  (:export #:fuzz #:program #:check))
(in-package #:xo-lisp/fuzz)

;;; --- Chance -------------------------------------------------------------

(defvar *state* 1 "Where the numbers have got to: 32 bits, never 0.")

(defun roll (n)
  "A whole number from 0 up to but not N. The numbers are worked out here,
and not by RANDOM, so that they are the same in every Lisp."
  (let ((x *state*))
    (setf x (logand #xFFFFFFFF (logxor x (ash x 13)))
          x (logxor x (ash x -17))
          x (logand #xFFFFFFFF (logxor x (ash x 5)))
          *state* x)
    (mod x n)))

(defun start-rolling (number)
  "Begin the numbers that program NUMBER is made from."
  (setf *state* (1+ (mod (* 2654435761 (1+ number)) #xFFFFFFFE)))
  ;; The first few of numbers that are near each other are alike.
  (dotimes (i 8) (roll 2)))

(defun chance (percent) (< (roll 100) percent))

(defun one-of (choices) (nth (roll (length choices)) choices))

(defun shuffled (list)
  (let ((vector (coerce list 'vector)))
    (loop for i from (1- (length vector)) downto 1
          do (rotatef (aref vector i) (aref vector (roll (1+ i)))))
    (coerce vector 'list)))

(defmacro define-choices (name documentation &body choices)
  "A function NAME that gives one of CHOICES, each as likely as the others:
one written twice is twice as likely."
  `(defun ,name () ,documentation (one-of ',choices)))

;;; --- What an argument can be --------------------------------------------

(define-choices change-inside
    "Something that changes, cuts or points elsewhere what F has of its own."
  (setq p (cdr p)) (setq p (cdr (cdr p))) (setq p ys) (setq p xs)
  (setq p (cdr xs)) (setq q (cdr q)) (setq q p) (setq q (cdr (cdr xs)))
  (setf (car xs) 50) (setf (car p) 51)
  (setf (cdr xs) nil) (setf (cdr p) nil) (setf (cdr (cdr q)) nil)
  (cut xs) (cut p) (cut q)
  (pop xs) (push 70 xs)
  (setq xs (list 60 61 62)) (setq ys (list 80 81)))

(define-choices change-outside
    "The same, of a global variable and of a structure's field."
  (setq *g* (list 90 91 92)) (bump) (cutg) (pop *g*) (cut *g*)
  (setf (cdr *g*) nil) (setq p *g*) (setq q (cdr *g*))
  (setf (bag-items bg) (list 40 41 42)) (setq p (bag-items bg))
  (setf (cdr (bag-items bg)) nil) (cut (bag-items bg)) (setf (bag-n bg) 5))

(define-choices list-inside
    "A list for K: one of F's, part of one, one given up, or a new one."
  xs ys p p q q (cdr xs) (cdr p) (cdr q) (cdr (cdr p))
  (move xs) (move ys) (list 7 8 9) (list 7 8 9)
  (progn (setq p (cdr p)) p) (progn (setq q (cdr q)) xs))

(define-choices list-outside
    "A list for K from a global variable or a structure's field."
  *g* (cdr *g*) (bag-items bg) (cdr (bag-items bg)) (move *g*))

(define-choices jump
    "A way out of the call: out of F, or out of the block round the call."
  (return-from f 0) (return-from f 0) (return-from b 0))

(define-choices kept-as
    "What K does with a list: reads it, cuts it, puts a number in it, keeps
it, or cuts it further in."
  :borrow :cut :cut :number :owned :deep)

;;; --- A program ----------------------------------------------------------

(defvar *outside-p* nil "Whether the program has a global and a structure.")
(defvar *wild* 0
  "From 0 to 3: how much the arguments do. At the least the numbers change
nothing and M is only read.")

(defun a-change ()
  (if (and *outside-p* (chance 40)) (change-outside) (change-inside)))

(defun a-number (jumping)
  "A number for K, which JUMPING times in a hundred may leave instead."
  (let ((plain (case (roll 6)
                 (0 1)
                 (1 '(hd p))
                 (2 '(hd xs))
                 (3 '(h2 q))
                 (4 (if (< *wild* 3)
                        (one-of '(1 2 (hd ys)))
                        `(progn ,(a-change) 1)))
                 (t `(progn ,(a-change)
                            ,@(when (chance 25) (list (a-change)))
                            1)))))
    (cond ((not (chance jumping)) plain)
          ;; Leave after the changes, or in place of them.
          ((and (consp plain) (eq (first plain) 'progn) (chance 50))
           `(progn ,@(butlast (rest plain)) (if (= c 1) ,(jump) 1)))
          (t `(if (= c 1) ,(jump) ,plain)))))

(defun a-list (jumping)
  "A list for K, which a third as often as a number may leave instead."
  (let ((plain (if (and *outside-p* (chance 35)) (list-outside) (list-inside))))
    (if (chance (floor jumping 3))
        `(if (= c 1) ,(jump) ,plain)
        plain)))

(defun what-k-does (name kept)
  "The forms in K that do to the list NAME what KEPT says."
  (ecase kept
    ((:borrow :owned) '())
    (:cut `((when ,name (setf (cdr ,name) nil))))
    (:number `((when ,name (setf (car ,name) 77))))
    (:deep `((when ,name (when (cdr ,name) (setf (cdr (cdr ,name)) nil)))))))

(defun declared (name kept)
  (ecase kept
    (:borrow '())
    (:owned `((owned ,name)))
    ((:cut :number :deep) `((mutable ,name)))))

(defun k-definition (order by-name-p kept-l kept-m)
  "K, with its parameters in ORDER. It adds up what it is given, does what
it does to L and M, makes a list of its own, and adds up what is left: if
it was left a pointer to what it freed, the new list is what that reads."
  (let ((declarations (append (declared 'l kept-l) (declared 'm kept-m)))
        (body `((let ((r (logand (+ (hd z) (hd l) (h2 m) a b) 255)))
                  ,@(what-k-does 'l kept-l)
                  ,@(what-k-does 'm kept-m)
                  (let ((j (list 201 202 203 204)))
                    (logand (+ r (hd j) (hd l) (h2 l) (h3 l) (hd m) (h2 m) (h3 m)) 255))))))
    (if by-name-p
        `(defun k (&key ,@(loop for name in order
                                collect `(,name ,(if (member name '(a b)) 0 nil))))
           (declare (type (list (unsigned-byte 8)) z l m) ,@declarations)
           ,@body)
        `(defun k ,order
           ,@(when declarations `((declare ,@declarations)))
           ,@body))))

(defparameter *helpers*
  '((defun hd (l) (if l (car l) 0))
    (defun h2 (l) (if l (if (cdr l) (car (cdr l)) 0) 0))
    (defun h3 (l) (if l (if (cdr l) (if (cdr (cdr l)) (car (cdr (cdr l))) 0) 0) 0))
    (defun cut (l) (declare (mutable l)) (when l (setf (cdr l) nil)) 1))
  "What every program has: reading the first three of a list that may be
shorter, and a function that cuts one.")

(defparameter *outside*
  '((defstruct bag
      (items nil :type (list (unsigned-byte 8)))
      (n 0 :type (unsigned-byte 8)))
    (defvar *g* (list 21 22 23 24 25))
    (defun bump () (setq *g* (list 95 96 97)) 1)
    (defun cutg () (when *g* (setf (cdr *g*) nil)) 1))
  "What a program with a global and a structure has as well.")

(defparameter *reads-inside*
  '((hd p) (h2 p) (h3 p) (hd q) (h2 q) (h3 q)
    (hd xs) (h2 xs) (h3 xs) (hd ys) (h2 ys)))

(defparameter *reads-outside*
  '((hd *g*) (h2 *g*) (h3 *g*) (hd (bag-items bg)) (h2 (bag-items bg)) (bag-n bg)))

(defun program (number)
  "The forms of program NUMBER. ROUNDS in them stands for how many times
MAIN goes round."
  (start-rolling number)
  (let* ((*wild* (roll 4))
         (*outside-p* (chance 35))
         ;; XS is F's own, or is given to F to keep or to change.
         (given (and (chance 20) (one-of '(owned mutable))))
         (by-name-p (chance 25))
         (inline-p (chance 15))
         (kept-l (kept-as))
         (kept-m (if (< *wild* 2) :borrow (one-of '(:borrow :borrow :cut :number :owned))))
         (order (shuffled '(z l m a b)))
         (jumping (one-of '(30 60 60 90)))
         (arguments
           (list (cons 'z (if (chance 80) '(list 9 8) (a-list 0)))
                 (cons 'l (a-list jumping))
                 (cons 'm (if (< *wild* 1)
                              (one-of '(ys (list 4 5 6) ys))
                              (a-list jumping)))
                 (cons 'a (a-number jumping))
                 (cons 'b (a-number jumping))))
         (call (if by-name-p
                   `(k ,@(loop for name in (shuffled order)
                               append (list (intern (string name) :keyword)
                                            (cdr (assoc name arguments)))))
                   `(k ,@(loop for name in order
                               collect (cdr (assoc name arguments))))))
         (keep (one-of '(55 30 10)))
         ;; One at a time and in order: which is kept is by chance.
         (reads (loop for read in (append (when *outside-p* *reads-outside*)
                                          *reads-inside*)
                      when (chance keep) collect read))
         (p-from (if (and *outside-p* (chance 40))
                     (one-of '(*g* (cdr *g*) (bag-items bg)))
                     (one-of '(xs (cdr xs) ys xs (cdr (cdr xs))))))
         (q-from (one-of '(p (cdr p) xs (cdr xs) p))))
    `(,@(when inline-p '((declaim (inline k))))
      ,@*helpers*
      ,(k-definition order by-name-p kept-l kept-m)
      ,@(when *outside-p* *outside*)
      (defun f (c ,@(when given '(xs)))
        ,@(when given `((declare (,given xs))))
        (let (,@(unless given '((xs (list 1 2 3 4 5 6))))
              (ys (list 11 12 13 14))
              ,@(when *outside-p* '((bg (make-bag :items (list 31 32 33 34) :n 1)))))
          (let ((p ,p-from))
            (let ((q ,q-from))
              (let ((r (block b ,call)))
                ;; As in K: a pointer to what was freed reads this.
                (let ((j (list 101 102 103 104 105 106)))
                  (logand (+ r (hd j) ,@reads) 255)))))))
      (defun main ()
        (let ((s 0))
          (dotimes (i rounds)
            ;; Once with no way out of the call taken, once with the first
            ;; that is come to.
            ,(ecase given
               ((nil) '(setq s (logand (+ s (f 0) (f 1)) 255)))
               (owned '(setq s (logand (+ s (f 0 (list 1 2 3 4 5 6)) (f 1 (list 1 2 3 4 5 6))) 255)))
               (mutable '(let ((w (list 1 2 3 4 5 6)))
                          (setq s (logand (+ s (f 0 w) (f 1 w) (hd w) (h2 w)) 255))))))
          s)))))

;;; --- What a program should give -----------------------------------------

;;; The program's structure and global, for when its forms are Common Lisp.
(defstruct bag items n)
(defvar *g*)

(defun as-common-lisp (form)
  "FORM without what only XO-Lisp has. Giving a variable up is no more
than reading it: the compiler has seen to it that it isn't read again, by
the function or by one that is called, before something new is put in it."
  (cond ((atom form) form)
        ((eq (first form) 'move) (second form))
        (t (loop for each in form
                 unless (and (consp each) (member (first each) '(declare declaim)))
                   collect (as-common-lisp each)))))

(defun expected (forms)
  "What FORMS give as Common Lisp, as a byte, or :UNKNOWN if they can't be
run as that."
  (handler-case
      (let ((functions (loop for form in (as-common-lisp forms)
                             when (eq (first form) 'defun) collect (rest form)))
            (*error-output* (make-broadcast-stream)))
        (mod (funcall (compile nil `(lambda ()
                                      ;; Writing through NIL has to be an
                                      ;; error here, and not done.
                                      (declare (optimize (safety 3)))
                                      (let ((*g* (list 21 22 23 24 25)))
                                        (labels ,functions (main))))))
             256))
    (error () :unknown)))

;;; --- What became of it --------------------------------------------------

(defun run (forms rounds)
  "What FORMS give going round ROUNDS times, and how much heap they used;
or :REFUSED, if the ownership check refused them; or :BROKE and what was
said, if the compiler or the program stopped in a way that neither is
meant to. The programs are well formed and of the right types, so any
other refusal is the compiler's mistake."
  (handler-case
      (multiple-value-bind (value machine compiled)
          (xo-lisp/tests::run-program (subst rounds 'rounds forms))
        (values (mod value 256) (xo-lisp/tests::heap-used compiled machine)))
    ((or xo-lisp:borrow-conflict xo-lisp:borrow-outlives
         xo-lisp:used-after-move xo-lisp:move-missing)
      () :refused)
    ;; It read or wrote the first of an empty list, as a number, or a
    ;; field of NIL: right, if that is an error in Common Lisp.
    ((or xo-lisp/tests::nothing-there xo-lisp/tests::nil-as-number
         xo-lisp/tests::no-structure)
     () :stopped)
    (error (condition) (values :broke (princ-to-string condition)))))

(defun check (number)
  "What became of program NUMBER: :RAN, :REFUSED, :UNKNOWN if it ran and
what it should give can't be worked out, or :BROKE, :WRONG or :LEAKED, with
what to say of it. It is run going round once and going round three times,
and each has to give what it gives as Common Lisp."
  (let ((forms (program number))
        (xo-lisp/tests::*test* nil))
    (multiple-value-bind (once used) (run forms 1)
      (multiple-value-bind (thrice more) (if (numberp once) (run forms 3) once)
        (when (or (eq once :stopped) (eq thrice :stopped))
          (return-from check
            (let ((rounds (if (eq once :stopped) 1 3)))
              (if (eq :unknown (expected (subst rounds 'rounds forms)))
                  :ran
                  (values :broke (format nil "Going round ~D time~:P it stopped at the ~
                                              first of an empty list or at NIL, and ~
                                              as Common Lisp it does not."
                                         rounds))))))
        (let ((expected-once (and (numberp thrice) (expected (subst 1 'rounds forms))))
              (expected-thrice (and (numberp thrice) (expected (subst 3 'rounds forms)))))
          (flet ((wrong (value expected rounds)
                   (and (numberp expected)
                        (/= value expected)
                        (format nil "Going round ~D time~:P it gave ~D, and ~
                                     as Common Lisp it gives ~D."
                                rounds value expected))))
            (cond ((eq once :refused) :refused)
                  ((eq once :broke) (values :broke used))
                  ;; The two differ only in a number.
                  ((eq thrice :refused)
                   (values :broke "It was taken going round once, and refused going round three times."))
                  ((eq thrice :broke) (values :broke more))
                  ((wrong once expected-once 1)
                   (values :wrong (wrong once expected-once 1)))
                  ((wrong thrice expected-thrice 3)
                   (values :wrong (wrong thrice expected-thrice 3)))
                  ;; A leak shows whether or not the value could be judged.
                  ((/= used more)
                   (values :leaked (format nil "It used ~D bytes of heap going ~
                                                round once, and ~D going round ~
                                                three times."
                                           used more)))
                  ((eq expected-once :unknown) :unknown)
                  (t :ran))))))))

(defun fuzz (&key (from 0) (count 2000))
  "Make COUNT programs, from number FROM, and say what became of them. True
if none broke, gave the wrong thing or leaked."
  (let ((tally '()))
    (loop for number from from below (+ from count)
          do (multiple-value-bind (verdict detail) (check number)
               (incf (getf tally verdict 0))
               (when (member verdict '(:broke :wrong :leaked))
                 (format t "FAIL program ~D ~(~A~): ~A~%" number verdict detail))))
    (let ((failed (+ (getf tally :broke 0) (getf tally :wrong 0) (getf tally :leaked 0))))
      (format t "~&~D programs from ~D: ~D ran as they should, ~D were refused, ~
                 ~D could not be judged, ~D failed.~%"
              count from (getf tally :ran 0) (getf tally :refused 0)
              (getf tally :unknown 0) failed)
      (zerop failed))))
