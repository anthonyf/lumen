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
  ("functions of two types are kept apart, with their numbers mixed"
   ;; Kept in the order square, sum, next, difference: each type has to
   ;; tell its own two apart.
   ((defun square (n) (* n n))
    (defun sum (a b) (+ a b))
    (defun next (n) (+ n 1))
    (defun difference (a b) (- a b))
    (defun one (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun two (f a b)
      (declare (type (function ((unsigned-byte 8) (unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f a b))
    (defun main ()
      (let ((a (one #'square 5)) (b (two #'sum 1 2)))
        (+ a b (* 10 (one #'next 5)) (* 100 (two #'difference 3 2))))))
   188)
  ("three functions of one type, with numbers of 16 bits"
   ((defun double (n) (declare (type (unsigned-byte 16) n)) (+ n n))
    (defun far (n) (declare (type (unsigned-byte 16) n)) (+ n 1000))
    (defun same (n) (declare (type (unsigned-byte 16) n)) n)
    (defun through (f n)
      (declare (type (function ((unsigned-byte 16)) (unsigned-byte 16)) f))
      (funcall f n))
    (defun main ()
      (+ (through #'double 300) (through #'far 300) (through #'same 300))))
   2200)
  ("more arguments than there are registers for"
   ((defun weigh (a b c d e f g h i j k)
      (+ a (* 2 b) c d e f g h i j (* 3 k)))
    (defun flat (a b c d e f g h i j k)
      (+ a b c d e f g h i j k))
    (defun main ()
      (let ((f #'weigh) (total 0))
        (declare (type (function ((unsigned-byte 8) (unsigned-byte 8) (unsigned-byte 8)
                                  (unsigned-byte 8) (unsigned-byte 8) (unsigned-byte 8)
                                  (unsigned-byte 8) (unsigned-byte 8) (unsigned-byte 8)
                                  (unsigned-byte 8) (unsigned-byte 8))
                                 (unsigned-byte 8))
                       f))
        (dotimes (i 2)
          (setq total (+ total (funcall f 1 2 3 4 5 6 7 8 9 10 11)))
          (setq f #'flat))
        total)))
   156)
  ("a function kept as a value, and called by name from deeper"
   ((defun square (n) (* n n))
    (defun through (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun deeper (n) (+ (square n) (through #'square n)))
    (defun deep (n) (+ 1 (deeper n)))
    (defun main () (deep 3)))
   19)
  ("a function kept as a value may call through one as its last thing"
   ((defun count-down (n)
      (let ((f #'count-down))
        (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
        (if (= n 0) 7 (funcall f (- n 1)))))
    (defun main () (count-down 200)))
   7)
  ("an inline function passes on the function it was given"
   ((defun square (n) (* n n))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (declaim (inline twice))
    (defun twice (f n) (call-it f (call-it f n)))
    (defun main () (twice #'square 3)))
   81)
  ("a function of the library kept as a value"
   ((defun measure (f xs)
      (declare (type (function ((list (unsigned-byte 8))) (unsigned-byte 8)) f))
      (funcall f xs))
    (defun main () (measure #'length '(1 2 3))))
   3)
  ("a program that gives = another meaning still calls the right function"
   ((defun = (a b) nil)
    (defun square (n) (* n n))
    (defun next (n) (+ n 1))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun main () (+ (call-it #'square 3) (call-it #'next 3))))
   13)
  ("an inline function gives back the function it was given"
   ((defun square (n) (* n n))
    (declaim (inline pass))
    (defun pass (x) x)
    (defun main ()
      (let ((f (pass #'square)))
        (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
        (funcall f 4))))
   16)
  ("a global of the same name doesn't hide the function an inline function was given"
   ((defun square (n) (declare (type (unsigned-byte 8) n)) (* n n))
    (defun next (n) (declare (type (unsigned-byte 8) n)) (+ n 1))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defvar f #'next)
    (declaim (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
    (declaim (inline twice))
    (defun twice (f n) (call-it f n))
    (defun main () (twice #'square 3)))
   9)
  ("an inline function says the type of the function it is given"
   ((declaim (inline call-it))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f)
               (type (unsigned-byte 8) n))
      (funcall f n))
    (defun square (n) (* n n))
    (defun main () (+ (call-it #'square 3) (call-it (lambda (x) (+ x 1)) 3))))
   13)
  ("a lambda isn't held to the type of an inner parameter of the same name"
   ((declaim (inline inner outer))
    (defun inner (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun outer (f n)
      (declare (type (function ((unsigned-byte 16)) (unsigned-byte 16)) f))
      ;; the lambda calls OUTER's F, which gives 16 bits
      (+ (funcall f n)
         (coerce (inner (lambda (x) (if (= 0 (funcall f 1000)) x 7)) 3)
                 '(unsigned-byte 16))))
    (defun main () (outer (lambda (y) (+ y 1000)) 1000)))
   2007)
  ("one inline function given to parameters of two types"
   ((declaim (inline same small large))
    (defun same (n) n)
    (defun small (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun large (f n)
      (declare (type (function ((unsigned-byte 16)) (unsigned-byte 16)) f))
      (funcall f n))
    (defun main () (+ (large #'same 1000) (coerce (small #'same 7) '(unsigned-byte 16)))))
   1007)
  ("a function that calls through a value with nothing kept, never come to"
   ((defun user (g xs)
      (declare (type (function ((list (unsigned-byte 8))) (list (unsigned-byte 8))) g))
      (let ((r (funcall g xs))) (pop r) (car r)))
    (defun main () 1))
   1)
  ("a function that calls through a value, and is never called"
   ((defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun main () 1))
   1)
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

(define-heap-tests
  ("a kept function that gives a global a list doesn't make the start free it"
   ;; The global's first value is the one the start gives it: nothing is
   ;; freed before, whatever order the functions are checked in.
   ((defvar *g* (list 1 2))
    (defun keep (xs) (setq *g* (list 5 6 7)) (cdr xs))
    (defun through (g xs)
      (declare (type (function ((list (unsigned-byte 8))) (list (unsigned-byte 8))) g))
      (car (funcall g xs)))
    (defun use (xs) (through #'keep xs))
    (defun main () (let ((xs (list 9 8))) (car xs))))
   9 16))

(define-refusal-tests
  ("a mistake in a kept function is said of that function"
   ((defun make (xs) (let ((ys (list 1 2))) (let ((zs (cons 0 ys))) zs)))
    (defun through (g xs)
      (declare (type (function ((list (unsigned-byte 8))) (list (unsigned-byte 8))) g))
      (let ((r (funcall g xs))) (car r)))
    (defun main () (let ((xs (list 1 2))) (through #'make xs))))
   xo-lisp:move-missing ys "(move YS)")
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
  ("a function that gives back itself has a type with no end"
   ((defun self () #'self)
    (defun main () (self) 0))
   xo-lisp:type-mismatch nil "itself as a part")
  ("a function given itself has a type with no end"
   ((defun same (x) x)
    (defun main () (same #'same) 0))
   xo-lisp:type-mismatch nil "itself as a part")
  ("two functions that give back each other have types with no end"
   ((defun one () #'other)
    (defun other () #'one)
    (defun main () (one) 0))
   xo-lisp:type-mismatch nil "itself as a part")
  ("a list of itself has a type with no end"
   (let ((xs nil)) (setq xs (list xs)) 0)
   xo-lisp:type-mismatch nil "itself as a part")
  ("an inline function given a function that isn't of the type it declares"
   ((declaim (inline call-it))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun wide (n) (declare (type (unsigned-byte 16) n)) (+ n 1000))
    (defun main () (call-it #'wide 3)))
   xo-lisp:type-mismatch)
  ("an inline function given a lambda that doesn't give what it declares"
   ((declaim (inline call-it))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun main () (call-it (lambda (x) 1000) 3)))
   xo-lisp:type-mismatch)
  ("an inline function given a lambda that doesn't take what it declares"
   ((declaim (inline call-it))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun main () (call-it (lambda (x) (declare (type (unsigned-byte 16) x)) 1) 3)))
   xo-lisp:type-mismatch)
  ("a lambda held to its declared type when its value isn't wanted"
   ((declaim (inline call-it))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n)
      0)
    (defun main () (call-it (lambda (x) 1000) 3)))
   xo-lisp:type-mismatch)
  ("a lambda held to its declared type through another inline function"
   ((declaim (inline inner outer))
    (defun inner (g n) (funcall g n))
    (defun outer (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (inner f n))
    (defun main () (outer (lambda (x) 1000) 3)))
   xo-lisp:type-mismatch)
  ("a lambda held to the type of each inline function it passes through"
   ((declaim (inline inner outer))
    (defun inner (g n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 16)) g))
      (funcall g n))
    (defun outer (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (inner f n))
    (defun main () (outer (lambda (x) 1000) 3)))
   xo-lisp:type-mismatch)
  ("a built-in function given where its result isn't what is declared"
   ((declaim (inline call-it))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun main () (car (call-it #'list 3))))
   xo-lisp:type-mismatch)
  ("an inline function given where its result isn't what is declared"
   ((declaim (inline call-it wide))
    (defun wide (n) 1000)
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun main () (call-it #'wide 3)))
   xo-lisp:type-mismatch)
  ("an inline function held to what is declared when its value isn't wanted"
   ((declaim (inline call-it wide))
    (defun wide (n) 1000)
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n)
      0)
    (defun main () (call-it #'wide 3)))
   xo-lisp:type-mismatch)
  ("a function with a name given more arguments than its parameter declares"
   ((declaim (inline call-it))
    (defun add (a b) (+ a b))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n n))
    (defun main () (call-it #'add 3)))
   xo-lisp:type-mismatch)
  ("a function given where the declared type takes a number"
   ((declaim (inline call-it ignore-it))
    (defun ignore-it (x) 1)
    (defun call-it (f)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f #'ignore-it))
    (defun main () (call-it #'ignore-it)))
   xo-lisp:type-mismatch)
  ("a function type whose arguments are not a list"
   (let ((a 1)) (declare (type (function 8) a)) 3)
   xo-lisp:malformed-form)
  ("a function type with too much in it"
   (let ((a nil)) (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8) 3) a)) 3)
   xo-lisp:malformed-form)
  ("a call through a value with too many arguments"
   ((defun square (n) (* n n))
    (defun main ()
      (let ((f #'square))
        (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
        (funcall f 1 2))))
   xo-lisp:malformed-form)
  ("a function with &optional can't be kept as a value yet"
   ((defun more (n &optional (by 1)) (+ n by))
    (defun main () (let ((f #'more)) 0)))
   xo-lisp:not-built)
  ("what is built into the compiler can't be kept as a value"
   (let ((f #'car)) 0)
   xo-lisp:not-built nil "built into the compiler")
  ("a lambda given to an inline function can't be passed on"
   ((defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (declaim (inline twice))
    (defun twice (f n) (call-it f n))
    (defun main () (twice (lambda (x) x) 3)))
   xo-lisp:not-built nil "LAMBDA")
  ("a call through a value may change what it is given, if any function of the type does"
   ((defun head (xs) (car xs))
    (defun bump (xs) (declare (mutable xs)) (setf (car xs) 9) 0)
    (defun through (f xs)
      (declare (type (function ((list (unsigned-byte 8))) (unsigned-byte 8)) f))
      (funcall f xs))
    (defun main ()
      (let ((xs (list 1 2)))
        (+ (through #'head xs) (through #'bump xs)))))
   xo-lisp:borrow-conflict)
  ("functions of one type that give back something new and something lent"
   ((defun rest-of (xs) (cdr xs))
    (defun copy (xs) (reverse xs))
    (defun through (f xs)
      (declare (type (function ((list (unsigned-byte 8))) (list (unsigned-byte 8))) f))
      (funcall f xs))
    (defun main ()
      (let ((xs (list 1 2 3)))
        (through #'rest-of xs)
        (through #'copy xs)
        0)))
   xo-lisp:move-missing nil "REST-OF, COPY")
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

;;; While mistakes are gathered, one mistake is not to bring others that
;;; are only its consequence.

(define-test "a mistake elsewhere doesn't make a call through a value seem wrong"
  (let ((refusals
          (xo-lisp:check-program
           '((defun fresh (xs) (list (car xs) 2))
             (defun user (g xs)
               (declare (type (function ((list (unsigned-byte 8))) (list (unsigned-byte 8))) g))
               (let ((r (funcall g xs))) (pop r) (car r)))
             (defun broken () (+ 1 nosuch))
             (defun main () (let ((xs (list 1 2))) (user #'fresh xs)))))))
    (values (and (= 1 (length refusals))
                 (typep (first refusals) 'xo-lisp:unknown-name))
            (format nil "~{~A~^; ~}" refusals))))

(define-test "a file half written, that calls through a value nothing is kept for yet"
  (let ((refusals
          (xo-lisp:check-program
           '((defun user (g xs)
               (declare (type (function ((list (unsigned-byte 8))) (list (unsigned-byte 8))) g))
               (let ((r (funcall g xs))) (pop r) (car r))))
           :partial t)))
    (values (null refusals) (format nil "~{~A~^; ~}" refusals))))

(define-refusal-tests
  ("a function called through a value that cuts a list something borrows from"
   ((defvar *xs* (list 1 2 3 4))
    (defstruct op (run #'keep :type (function () (unsigned-byte 8))))
    (defun keep () 1)
    (defun cut () (setf (cdr *xs*) nil) 2)
    (defun main ()
      (let ((o (make-op :run #'cut))
            (r (cdr (cdr *xs*))))
        (funcall (op-run o))
        (car r))))
   xo-lisp:borrow-conflict *xs*))

;;; What an inline function declares of a function it is given holds
;;; however that function is used.

(define-refusal-tests
  ("a function passed on as a value that isn't of the type declared for it"
   ((declaim (inline outer wide))
    (defun wide (n) (declare (type (unsigned-byte 16) n)) (+ n 1000))
    (defun real (g n)
      (declare (type (function ((unsigned-byte 16)) (unsigned-byte 16)) g))
      (funcall g n))
    (defun outer (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (real f n))
    (defun main () (outer #'wide 3)))
   xo-lisp:type-mismatch)
  ("a function given as an argument that isn't of the type declared for it"
   ((declaim (inline call-it apply3 wide))
    (defun wide (n) (declare (type (unsigned-byte 16) n)) (+ n 1000))
    (defun apply3 (g) (funcall g 3))
    (defun call-it (f)
      (declare (type (function ((function ((unsigned-byte 8)) (unsigned-byte 8)))
                               (unsigned-byte 16))
                     f))
      (funcall f #'wide))
    (defun main () (call-it #'apply3)))
   xo-lisp:type-mismatch)
  ("a lambda given as an argument that takes more than is declared for it"
   ((declaim (inline call-it apply2))
    (defun apply2 (g) (funcall g 3 4))
    (defun call-it (f)
      (declare (type (function ((function ((unsigned-byte 8)) (unsigned-byte 8)))
                               (unsigned-byte 8))
                     f))
      (funcall f (lambda (a b) (+ a b))))
    (defun main () (call-it #'apply2)))
   xo-lisp:type-mismatch)
  ("the value of a lambda that is declared to give none"
   ((declaim (inline call-it))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8))) f))
      (+ 1 (funcall f n)))
    (defun main () (call-it (lambda (x) (* x x)) 3)))
   xo-lisp:type-mismatch nil "no value")
  ("the value of a function with a name that is declared to give none"
   ((declaim (inline call-it sq))
    (defun sq (x) (* x x))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8))) f))
      (+ 1 (funcall f n)))
    (defun main () (call-it #'sq 3)))
   xo-lisp:type-mismatch nil "no value")
  ("FUNCALL of a function that SETF calls"
   ((defun main () (funcall #'(setf car) 3 (list 1))))
   xo-lisp:not-built)
  ("FUNCALL of a list that names no function"
   ((defun main () (funcall #'(foo bar) 3)))
   xo-lisp:malformed-form)
  ("FUNCALL of a LAMBDA whose parameters are not a list"
   ((defun main () (funcall (lambda x x) 3)))
   xo-lisp:malformed-form)
  ("FUNCALL of a LAMBDA whose parameters don't end"
   ((defun main () (funcall (lambda (x . y) x) 3)))
   xo-lisp:malformed-form))

(define-run-tests
  ("a function given as an argument that is of the type declared for it"
   ((declaim (inline call-it apply3))
    (defun apply3 (g) (funcall g 3))
    (defun call-it (f)
      (declare (type (function ((function ((unsigned-byte 8)) (unsigned-byte 8)))
                               (unsigned-byte 8))
                     f))
      (funcall f (lambda (a) (+ a 1))))
    (defun main () (call-it #'apply3)))
   4)
  ("a function declared to give nothing, called for what it does"
   ((defvar *n* 0)
    (declaim (inline call-it))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8))) f))
      (funcall f n)
      (funcall f n))
    (defun main () (call-it (lambda (x) (setq *n* (+ *n* x))) 3) *n*))
   6)
  ("a function with a parameter that can be left out, under a declared type"
   ((declaim (inline call-it))
    (defun more (n &optional (by 1)) (+ n by))
    (defun call-it (f)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f 1))
    (defun main () (call-it #'more)))
   2)
  ("a lambda given by name beside a value that is worked out"
   ((declaim (inline b))
    (defun b (&key g n) (funcall g n))
    (defun main () (b :g (lambda (x) (* x x)) :n (+ 1 2))))
   9)
  ("a function given by name beside a value that is worked out"
   ((declaim (inline b))
    (defun sq (x) (* x x))
    (defun b (&key g n) (funcall g n))
    (defun main () (b :g #'sq :n (+ 1 2))))
   9))

(define-test "what is refused shows the program as it was written"
  (let ((refusals
          (xo-lisp:check-program
           '((declaim (inline call-it))
             (defun call-it (f n)
               (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
               (funcall f n))
             (defun main () (call-it #'list 3))))))
    (values (and refusals
                 (notany (lambda (refusal) (search "HELD" (princ-to-string refusal)))
                         refusals))
            (format nil "~{~A~^; ~}" refusals))))

(define-refusal-tests
  ("the value of a function declared to give none, as the test of an IF"
   ((declaim (inline call-it))
    (defun call-it (f)
      (declare (type (function ((unsigned-byte 8))) f))
      (if (funcall f 3) 1 2))
    (defun main () (call-it (lambda (x) (list x x x)))))
   xo-lisp:type-mismatch nil "no value")
  ("the value of a function declared to give none, bound by a LET"
   ((declaim (inline call-it))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8))) f))
      (let ((x (funcall f n))) 1))
    (defun main () (call-it (lambda (x) x) 3)))
   xo-lisp:type-mismatch nil "no value")
  ("the value of a function declared to give none, as what a function gives"
   ((declaim (inline call-it))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8))) f))
      (funcall f n))
    (defun main () (call-it (lambda (x) 1000) 3)))
   xo-lisp:type-mismatch nil "no value")
  ("a function given by name that is not written as one"
   ((declaim (inline c))
    (defun c (&key f n) (funcall f n))
    (defun main () (c :f (function . x) :n (+ 1 2))))
   xo-lisp:malformed-form)
  ("a LAMBDA called where it is written, whose parameters are not a list"
   ((defun main () ((lambda x x) 3)))
   xo-lisp:malformed-form)
  ("FUNCTION with more than a name"
   ((defun main () (funcall (function foo bar) 3)))
   xo-lisp:malformed-form)
  ("a LAMBDA with a parameter that can be left out"
   ((defun main () (funcall (lambda (&optional x) x) 1 2)))
   xo-lisp:not-built)
  ("a LAMBDA with a parameter twice"
   ((defun main () (funcall (lambda (x x) x) 1 2)))
   xo-lisp:malformed-form)
  ("a function that can't take as many arguments as are declared"
   ((declaim (inline call-it))
    (defun more (n &optional (by 1)) (+ n by))
    (defun call-it (f)
      (declare (type (function ((unsigned-byte 8) (unsigned-byte 8) (unsigned-byte 8))
                               (unsigned-byte 8))
                     f))
      1)
    (defun main () (call-it #'more)))
   xo-lisp:type-mismatch nil "takes 1 to 2"))

(define-run-tests
  ("a function declared to give nothing, put where nothing is wanted of it"
   ((defvar *n* 0)
    (declaim (inline call-it))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8))) f))
      (funcall f n))
    (defun main () (call-it (lambda (x) (setq *n* x)) 3) *n*))
   3)
  ("a function that gives a value, given where none is declared"
   ((defvar *n* 0)
    (declaim (inline call-it))
    (defun bump (x) (setq *n* (+ *n* x)) *n*)
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8))) f))
      (funcall f n)
      (funcall f n))
    (defun main () (call-it #'bump 3) *n*))
   6)
  ("the reader of a structure given where that structure is declared"
   ((defstruct pt (x 0 :type (unsigned-byte 8)))
    (declaim (inline call-it))
    (defun call-it (f p)
      (declare (type (function (pt) (unsigned-byte 8)) f))
      (funcall f p))
    (defun main () (let ((p (make-pt :x 7))) (call-it #'pt-x p))))
   7)
  ("a function given both the parameter it needs and one it can leave out"
   ((declaim (inline call-it))
    (defun more (n &optional (by 1)) (+ n by))
    (defun call-it (f)
      (declare (type (function ((unsigned-byte 8) (unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f 1 5))
    (defun main () (call-it #'more)))
   6)
  ("LAMBDAs with no parameters, written with FUNCTION, and called in place"
   ((defun main ()
      (+ (funcall (lambda () 1)) (funcall #'(lambda (x) x) 2) ((lambda (y) y) 3))))
   6))

;;; A macro, or a form of the language, is no function.

(define-refusal-tests
  ("a macro of the language given as a function"
   ((declaim (inline call-it))
    (defun call-it (f)
      (let ((xs (list 1 2))) (funcall f 3 xs) (car xs)))
    (defun main () (call-it #'push)))
   xo-lisp:unknown-function push "no function")
  ("a form of the language given as a function, where a type is declared"
   ((declaim (inline call-it))
    (defun call-it (f a b)
      (declare (type (function ((unsigned-byte 8) (unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f a b))
    (defun main () (call-it #'and 3 4)))
   xo-lisp:unknown-function and)
  ("a macro the program defines given as a function"
   ((defmacro twice (x) (list '+ x x))
    (declaim (inline call-it))
    (defun call-it (f n) (funcall f n))
    (defun main () (call-it #'twice 3)))
   xo-lisp:unknown-function twice)
  ("a macro given as a function that is never called"
   ((declaim (inline call-it))
    (defun call-it (f n) n)
    (defun main () (call-it #'when 3)))
   xo-lisp:unknown-function when)
  ("FUNCALL of a macro"
   ((defun main () (funcall #'when 1 2)))
   xo-lisp:unknown-function when)
  ("the reader of one structure given where another is declared"
   ((defstruct pt (x 0 :type (unsigned-byte 8)))
    (defstruct op (n 0 :type (unsigned-byte 8)))
    (declaim (inline call-it))
    (defun call-it (f p)
      (declare (type (function (op) (unsigned-byte 8)) f))
      (funcall f p))
    (defun main () (let ((p (make-pt :x 7))) (call-it #'pt-x p))))
   xo-lisp:type-mismatch)
  ("a function the compiler has as a macro, given what isn't of the type declared"
   ((declaim (inline call-it))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun main ()
      (let ((n 300))
        (declare (type (unsigned-byte 16) n))
        (call-it #'1+ n))))
   xo-lisp:type-mismatch))

(define-run-tests
  ("functions the compiler has as macros, given as functions"
   ((declaim (inline call-it))
    (defun call-it (f n) (funcall f n))
    (defun main ()
      (let ((xs (list 5 6)))
        (+ (call-it #'1+ 3) (call-it #'first xs) (call-it #'second xs)
           (if (call-it #'zerop 0) 100 0)))))
   115)
  ("ARRAY-LENGTH given as a function"
   ((defvar *cells* (make-array 12 :element-type '(unsigned-byte 8)))
    (declaim (inline call-it))
    (defun call-it (f a) (funcall f a))
    (defun main () (call-it #'array-length *cells*)))
   12)
  ("a function the compiler has as a macro, under a declared type"
   ((declaim (inline call-it))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun main () (call-it #'1+ 3)))
   4)
  ("a LAMBDA with a parameter whose name is empty"
   ((defun main () (funcall (lambda (||) 1) 2)))
   1)
  ("a LAMBDA with a parameter whose name begins with an ampersand"
   ((defun main () (funcall (lambda (&x) &x) 2)))
   2)
  ("a function declared to give a value, passed on where none is declared"
   ((defvar *n* 0)
    (declaim (inline inner outer))
    (defun inner (g n)
      (declare (type (function ((unsigned-byte 8))) g))
      (funcall g n)
      *n*)
    (defun outer (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (inner f n))
    (defun main () (outer (lambda (x) (setq *n* x)) 9)))
   9))

(define-run-tests
  ("FUNCALL given as a function"
   ((declaim (inline ap2))
    (defun ap2 (f g x) (funcall f g x))
    (defun main () (ap2 #'funcall #'1+ 3)))
   4)
  ("a function that gives a value, tested for where none is declared"
   ((defvar *n* 0)
    (defun note (y) (setq *n* y))
    (declaim (inline run))
    (defun run (x &key on-done)
      (declare (type (function ((unsigned-byte 8))) on-done))
      (when on-done (funcall on-done x))
      x)
    (defun main () (+ (run 4 :on-done #'note) *n*)))
   8))

(define-refusal-tests
  ("a lambda held to what it was declared to give, passed on where none is"
   ((declaim (inline inner outer))
    (defun inner (g n)
      (declare (type (function ((unsigned-byte 8))) g))
      (funcall g n)
      0)
    (defun outer (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (inner f n))
    (defun main () (outer (lambda (x) 1000) 3)))
   xo-lisp:type-mismatch)
  ("a lambda held to what it was declared to give, passed on twice"
   ((declaim (inline inmost inner outer))
    (defun inmost (h n)
      (declare (type (function ((unsigned-byte 8))) h))
      (funcall h n)
      0)
    (defun inner (g n)
      (declare (type (function ((unsigned-byte 8))) g))
      (inmost g n))
    (defun outer (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (inner f n))
    (defun main () (outer (lambda (x) 1000) 3)))
   xo-lisp:type-mismatch)
  ("a function parameter declared twice, to give two things"
   ((declaim (inline call-it))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f)
               (type (function ((unsigned-byte 8)) (unsigned-byte 16)) f))
      (funcall f n))
    (defun main () (call-it (lambda (x) 1000) 3)))
   xo-lisp:type-mismatch)
  ("a macro that takes the name of a structure's reader given as a function"
   ((defstruct pt (x 0 :type (unsigned-byte 8)))
    (defmacro pt-x (p) (list 'quote p))
    (defun main () (funcall #'pt-x nil)))
   xo-lisp:unknown-function pt-x))

(define-test "a form that comes back to itself is refused, and reported"
  (let* ((form (list 'unknown-thing 1))
         (refusals (progn
                     (setf (cdr (last form)) form)
                     (xo-lisp:check-program (list (list 'defun 'main '() form))))))
    (values (and refusals (every (lambda (refusal) (typep refusal 'xo-lisp:malformed-form))
                                 refusals))
            (let ((*print-circle* t)) (format nil "~{~A~^; ~}" refusals)))))

(define-test "what is said to be a function, though the compiler has it otherwise, is one it has"
  (let ((stray (loop for name being the hash-keys of xo-lisp::*functions*
                     unless (or (gethash name xo-lisp::*specials*)
                                (gethash name xo-lisp::*macros*))
                       collect name)))
    (values (null stray) (format nil "~{~A~^ ~}" stray))))

(define-run-tests
  ("COERCE given as a function"
   ((declaim (inline call-it))
    (defun call-it (f n) (funcall f n '(unsigned-byte 16)))
    (defun main ()
      (let ((wide (call-it #'coerce 200)))
        (if (= 400 (+ wide wide)) 1 0))))
   1))

(define-refusal-tests
  ("a function given through FUNCALL where a number is declared"
   ((declaim (inline call-it))
    (defun call-it (f)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f (lambda () 3)))
    (defun main () (call-it #'funcall)))
   xo-lisp:type-mismatch)
  ("a function given through FUNCALL that isn't of the type declared"
   ((declaim (inline call-it))
    (defun call-it (f)
      (declare (type (function ((function () (unsigned-byte 8))) (unsigned-byte 8)) f))
      (funcall f (lambda () 1000)))
    (defun main () (call-it #'funcall)))
   xo-lisp:type-mismatch))

(define-run-tests
  ("a function given through FUNCALL that is of the type declared"
   ((declaim (inline call-it))
    (defun call-it (f)
      (declare (type (function ((function () (unsigned-byte 8))) (unsigned-byte 8)) f))
      (funcall f (lambda () 3)))
    (defun main () (call-it #'funcall)))
   3))

(define-run-tests
  ("MAKE-ARRAY given as a function where its type is declared"
   ((declaim (inline call-it))
    (defun call-it (f)
      (declare (type (function ((unsigned-byte 8)) (array (unsigned-byte 8) (3))) f))
      (funcall f 3))
    (defun main ()
      (let ((a (call-it #'make-array)))
        (setf (aref a 2) 9)
        (+ (aref a 2) (array-length a)))))
   12)
  ("COERCE given as a function where its type is declared"
   ((declaim (inline call-it))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8) (unsigned-byte 16)) (unsigned-byte 16)) f))
      (funcall f n '(unsigned-byte 16)))
    (defun main ()
      (let ((wide (call-it #'coerce 200)))
        (if (= 400 (+ wide wide)) 1 0))))
   1))

(define-refusal-tests
  ("MAKE-ARRAY given as a function, of a size its declared type doesn't have"
   ((declaim (inline call-it))
    (defun call-it (f)
      (declare (type (function ((unsigned-byte 8)) (array (unsigned-byte 8) (3))) f))
      (funcall f 4))
    (defun main ()
      (let ((a (call-it #'make-array)))
        (aref a 0))))
   xo-lisp:type-mismatch))
