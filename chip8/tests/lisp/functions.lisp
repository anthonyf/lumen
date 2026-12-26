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
  ("a function given to an inline function, beside a global that holds one"
   ((defun square (n) (declare (type (unsigned-byte 8) n)) (* n n))
    (defun next (n) (declare (type (unsigned-byte 8) n)) (+ n 1))
    (defun call-it (f n)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defvar g #'next)
    (declaim (type (function ((unsigned-byte 8)) (unsigned-byte 8)) g))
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

;;; A type that gives nothing back, of a function that is kept.

(define-run-tests
  ("a function that gives a value, kept where none is given back"
   ((defvar *n* 0)
    (defstruct op (run #'note :type (function ((unsigned-byte 8)))))
    (defun note (x) (setq *n* x))
    (defun main ()
      (let ((o (make-op :run #'note)))
        (funcall (op-run o) 7)
        *n*)))
   7)
  ("functions that give different things, kept where none is given back"
   ((defvar *n* 0)
    (defstruct op (run #'note :type (function ((unsigned-byte 8)))))
    (defun note (x) (setq *n* x))
    (defun twice (x) (setq *n* (+ x x)) 300)
    (defun main ()
      (let ((o (make-op)))
        (funcall (op-run o) 3)
        (setf (op-run o) #'twice)
        (funcall (op-run o) 8)
        *n*)))
   16)
  ("one of two functions that give different things, kept where none is given back"
   ((defvar *n* 0)
    (defstruct op (run #'note :type (function ((unsigned-byte 8)))))
    (defun note (x) (setq *n* x))
    (defun twice (x) (setq *n* (+ x x)) 300)
    (defun main ()
      (let ((o (make-op :run (if (= *n* 0) #'twice #'note))))
        (funcall (op-run o) 5)
        *n*)))
   10)
  ("a function kept both for its value and where none is given back"
   ((defvar *n* 0)
    (defstruct op (run #'note :type (function ((unsigned-byte 8)))))
    (defun note (x) (setq *n* x))
    (defun main ()
      (let ((o (make-op :run #'note))
            (f #'note))
        (funcall (op-run o) 5)
        (+ (funcall f 7) *n*))))
   14)
  ("a variable that holds a function, put where none is given back"
   ((defvar *n* 0)
    (defstruct op (run #'note :type (function ((unsigned-byte 8)))))
    (defun note (x) (setq *n* x))
    (defun main ()
      (let ((o (make-op))
            (f #'note))
        (setf (op-run o) f)
        (funcall (op-run o) 9)
        *n*)))
   9)
  ("a list of functions that give nothing back"
   ((defvar *n* 0)
    (defstruct ops (all nil :type (list (function ((unsigned-byte 8))))))
    (defun note (x) (setq *n* (+ *n* x)))
    (defun twice (x) (setq *n* (+ *n* x x)) 300)
    (defun main ()
      (let ((o (make-ops :all (list #'note #'twice))))
        (dolist (f (ops-all o)) (funcall f 3))
        *n*)))
   9)
  ("a global declared to hold a function that gives nothing back"
   ((defvar *n* 0)
    (defun note (x) (setq *n* x))
    (defvar *on-done* #'note)
    (declaim (type (function ((unsigned-byte 8))) *on-done*))
    (defun main () (funcall *on-done* 4) *n*))
   4)
  ("a parameter declared to take a function that gives nothing back"
   ((defvar *n* 0)
    (defun note (x) (setq *n* x))
    (defun run (f)
      (declare (type (function ((unsigned-byte 8))) f))
      (funcall f 5)
      0)
    (defun main () (run #'note) *n*))
   5)
  ("a kept function that calls one kept where none is given back"
   ((defvar *n* 0)
    (defstruct op (run #'note :type (function ((unsigned-byte 8)))))
    (defun note (x) (setq *n* x))
    (defun relay (x)
      (declare (type (unsigned-byte 8) x))
      (let ((o (make-op))) (funcall (op-run o) x))
      x)
    (defun main ()
      (let ((g #'relay))
        (+ (funcall g 4) *n*))))
   8))

(define-refusal-tests
  ("the value of a call through a type that gives nothing back, as the test of an IF"
   ((defvar *n* 0)
    (defstruct op (run #'note :type (function ((unsigned-byte 8)))))
    (defun note (x) (setq *n* x))
    (defun main ()
      (let ((o (make-op)))
        (if (funcall (op-run o) 7) 1 2))))
   xo-lisp:type-mismatch)
  ("the value of a call through a type that gives nothing back, bound by a LET"
   ((defvar *n* 0)
    (defstruct op (run #'note :type (function ((unsigned-byte 8)))))
    (defun note (x) (setq *n* x))
    (defun main ()
      (let ((o (make-op)))
        (let ((v (funcall (op-run o) 7))) v))))
   xo-lisp:type-mismatch)
  ("a function kept where none is given back, put where a value is"
   ((defvar *n* 0)
    (defstruct op (run #'note :type (function ((unsigned-byte 8)))))
    (defstruct calc (run #'note :type (function ((unsigned-byte 8)) (unsigned-byte 8))))
    (defun note (x) (setq *n* x))
    (defun main ()
      (let ((o (make-op))
            (c (make-calc)))
        (setf (calc-run c) (op-run o))
        (funcall (calc-run c) 1))))
   xo-lisp:type-mismatch)
  ("a function that takes too many, kept where none is given back"
   ((defvar *n* 0)
    (defstruct op (run #'note :type (function ((unsigned-byte 8)))))
    (defun note (x) (setq *n* x))
    (defun two (a b) (+ a b))
    (defun main ()
      (let ((o (make-op :run #'two))) (funcall (op-run o) 1) 1)))
   xo-lisp:type-mismatch)
  ("one of two functions that give different things, called for its value"
   ((defvar *n* 0)
    (defun note (x) (declare (type (unsigned-byte 8) x)) (setq *n* x))
    (defun wide (x) (declare (type (unsigned-byte 8) x)) (setq *n* x) 300)
    (defun main ()
      (let ((f (if (= *n* 0) #'wide #'note)))
        (funcall f 5))))
   xo-lisp:type-mismatch)
  ("a function that calls itself through a type that gives nothing back"
   ((defvar *n* 0)
    (defstruct op (run #'note :type (function ((unsigned-byte 8)))))
    (defun note (x) (setq *n* x))
    (defun again (x)
      (declare (type (unsigned-byte 8) x))
      (let ((o (make-op :run #'again))) (funcall (op-run o) x))
      x)
    (defun main () (again 1)))
   xo-lisp:recursion))

;;; What is let go of there is freed, if the function made it.

(define-leak-tests
  ("what a function made and gave, kept where none is given back, is freed"
   ((defvar *n* 0)
    (defstruct op (run #'make-two :type (function ((unsigned-byte 8)))))
    (defun make-two (x) (setq *n* x) (list x x))
    (defun main ()
      (let ((o (make-op)))
        (dotimes (i rounds) (funcall (op-run o) 3))
        *n*)))
   3)
  ("a structure that holds a list, made and given where none is given back, is freed"
   ((defvar *n* 0)
    (defstruct inner (l nil :type (list (unsigned-byte 8))))
    (defstruct op (run #'make-inner-of :type (function ((unsigned-byte 8)))))
    (defun make-inner-of (x) (setq *n* x) (make-inner :l (list x x x)))
    (defun main ()
      (let ((o (make-op)))
        (dotimes (i rounds) (funcall (op-run o) 3))
        *n*)))
   3)
  ("what a function was lent and gave back, kept where none is given back, is not freed"
   ((defvar *n* 0)
    (defstruct op (run #'same :type (function ((list (unsigned-byte 8))))))
    (defun same (l) (setq *n* (first l)) l)
    (defun main ()
      (let ((o (make-op))
            (l (list 4 5)))
        (dotimes (i rounds) (funcall (op-run o) l))
        (+ *n* (second l)))))
   9)
  ("one that gives what it made and one what it was lent, kept where none is given back"
   ((defvar *n* 0)
    (declaim (type (unsigned-byte 16) *n*))
    (defstruct op (run #'same :type (function ((list (unsigned-byte 8))))))
    (defun same (l) (setq *n* (+ *n* 4)) l)
    (defun copy (l) (setq *n* (+ *n* 1)) (list (first l) (second l)))
    (defun main ()
      (let ((o (make-op))
            (l (list 4 5)))
        (dotimes (i rounds)
          (setf (op-run o) #'copy)
          (funcall (op-run o) l)
          (setf (op-run o) #'same)
          (funcall (op-run o) l))
        *n*)))
   (* 5 rounds)))

;;; A kept function that takes or gives a function.

(define-run-tests
  ("a kept function that gives a function, called for what it gives"
   ((defvar *n* 0)
    (defun note (x) (declare (type (unsigned-byte 8) x)) (setq *n* x) x)
    (defun pick () #'note)
    (defun main ()
      (let ((p #'pick))
        (funcall (funcall p) 3))))
   3)
  ("a kept function in a list that gives a function"
   ((defvar *n* 0)
    (defun note (x) (declare (type (unsigned-byte 8) x)) (setq *n* x) x)
    (defun pick () #'note)
    (defun main ()
      (let ((ps (list #'pick)))
        (funcall (funcall (first ps)) 3))))
   3)
  ("a kept function that takes a function and keeps it"
   ((defvar *n* 0)
    (defun note (x) (declare (type (unsigned-byte 8) x)) (setq *n* x) x)
    (defvar *cb* #'note)
    (defun store (g x) (declare (type (unsigned-byte 8) x)) (setq *cb* g) x)
    (defun main ()
      (let ((h #'store)) (funcall h #'note 1))
      (funcall *cb* 5)))
   5)
  ("a kept function that takes a list of functions"
   ((defvar *n* 0)
    (defun note (x) (declare (type (unsigned-byte 8) x)) (setq *n* x) x)
    (defun cnt (l x) (declare (type (unsigned-byte 8) x)) (if (null l) 0 x))
    (defun main ()
      (let ((fs (list #'note)))
        (cnt fs 1)
        (let ((h #'cnt)) (funcall h fs 4)))))
   4))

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

(define-run-tests
  ("a function kept only where none is given back isn't one a call for a value may reach"
   ;; NOTE and SIMPLE are of one type. If the call through *F* could come
   ;; to NOTE, NOTE would call itself.
   ((defvar *n* 0)
    (defstruct op (run #'note :type (function ((unsigned-byte 8)))))
    (defun simple (x) (declare (type (unsigned-byte 8) x)) (+ x 1))
    (defvar *f* #'simple)
    (defun note (x) (declare (type (unsigned-byte 8) x)) (setq *n* (funcall *f* x)))
    (defun main ()
      (let ((o (make-op)))
        (funcall (op-run o) 2)
        *n*)))
   3))

(define-refusal-tests
  ("a kept function that gives what comes to hold it"
   ((defvar *g* nil)
    (defun f () *g*)
    (defun g () 1)
    (defun main ()
      (let ((h #'f))
        (setq *g* #'g)
        (setq *g* h)
        0)))
   xo-lisp:type-mismatch))

(define-run-tests
  ("a parameter declared to give nothing back, put where none is given back"
   ((defvar *n* 0)
    (defstruct op (run #'note :type (function ((unsigned-byte 8)))))
    (defun note (x) (declare (type (unsigned-byte 8) x)) (setq *n* x))
    (defun twice (x) (declare (type (unsigned-byte 8) x)) (setq *n* (+ x x)) 300)
    (defvar *o* (make-op))
    (declaim (inline register))
    (defun register (f)
      (declare (type (function ((unsigned-byte 8))) f))
      (setf (op-run *o*) f)
      0)
    (defun main ()
      (register #'twice)
      (funcall (op-run *o*) 3)
      *n*))
   6))

(define-refusal-tests
  ("a parameter declared to give nothing back, put where a value is given back"
   ((defvar *n* 0)
    (defstruct calc (run #'note :type (function ((unsigned-byte 8)) (unsigned-byte 8))))
    (defun note (x) (declare (type (unsigned-byte 8) x)) (setq *n* x))
    (defvar *c* (make-calc))
    (declaim (inline register))
    (defun register (f)
      (declare (type (function ((unsigned-byte 8))) f))
      (setf (calc-run *c*) f)
      0)
    (defun main ()
      (register #'note)
      (funcall (calc-run *c*) 3)))
   xo-lisp:type-mismatch))

;;; What a function was declared to give where it came from, it still has
;;; to give when it is kept by a parameter that is declared to give nothing.
(define-refusal-tests
  ("a function put in place, kept through a parameter that gives nothing, giving more than was declared"
   ((defstruct box (f nil :type (function ((unsigned-byte 8)))))
    (declaim (inline outer inner big))
    (defun big (n) (declare (type (unsigned-byte 8) n)) (if (> n 9) 300 301))
    (defun inner (g)
      (declare (type (function ((unsigned-byte 8))) g))
      (make-box :f g))
    (defun outer (f)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (inner f))
    (defun main ()
      (let ((b (outer #'big)))
        (funcall (box-f b) 1)
        1)))
   xo-lisp:type-mismatch))

(define-run-tests
  ("a parameter declared to give a value, put where none is given back"
   ((defvar *n* 0)
    (defstruct box (f nil :type (function ((unsigned-byte 8)))))
    (declaim (inline outer small))
    (defun small (n) (declare (type (unsigned-byte 8) n)) (setq *n* n) (+ n 1))
    (defun outer (f)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (make-box :f f))
    (defun main ()
      (let ((b (outer #'small)))
        (funcall (box-f b) 7)
        *n*)))
   7))

;;; --- The order arguments are worked out in --------------------------------
;;;
;;; As written, left to right: those given by where they are before those
;;; given by name after them.

(define-run-tests
  ("an argument by where it is, worked out before one by name"
   ((defvar *n* 0)
    (defun tick () (setq *n* (+ *n* 1)) *n*)
    (defun k (x &key (a 0)) (+ (* 10 x) a))
    (defun main () (k (tick) :a (tick))))
   12)
  ("two arguments by where they are, then one by name"
   ((defvar *n* 0)
    (defun tick () (setq *n* (+ *n* 1)) *n*)
    (defun k (x y &key (a 0)) (+ (* 100 x) (* 10 y) a))
    (defun main () (k (tick) (tick) :a (tick))))
   123)
  ("one that can be left out, then one by name"
   ((defvar *n* 0)
    (defun tick () (setq *n* (+ *n* 1)) *n*)
    (defun k (x &optional (o 0) &key (a 0)) (+ (* 100 x) (* 10 o) a))
    (defun main () (k (tick) (tick) :a (tick))))
   123)
  ("the same of a function put in place"
   ((defvar *n* 0)
    (defun tick () (setq *n* (+ *n* 1)) *n*)
    (declaim (inline k))
    (defun k (x &key (a 0)) (+ (* 10 x) a))
    (defun main () (k (tick) :a (tick))))
   12)
  ("a variable given, that an argument by name after it changes"
   ((defvar *x* 1)
    (defun k (x &key (a 0)) (+ (* 10 x) a))
    (defun main () (k *x* :a (setq *x* 5))))
   15)
  ("a call with arguments by name, as an argument of one"
   ((defvar *n* 0)
    (defun tick () (setq *n* (+ *n* 1)) *n*)
    (defun k (x &key (a 0)) (+ (* 10 x) a))
    (defun main () (k (k (tick) :a (tick)) :a (tick))))
   123)
  ("a function written out, given before an argument by name"
   ((defvar *n* 0)
    (defun tick () (setq *n* (+ *n* 1)) *n*)
    (declaim (inline k))
    (defun k (f &key (a 0)) (+ (funcall f 1) a))
    (defun main () (k (lambda (x) (+ x 10)) :a (tick))))
   12)
  ("a list that is lent, given before an argument by name"
   ((defvar *n* 0)
    (defun tick () (setq *n* (+ *n* 1)) *n*)
    (defun k (l &key (a 0)) (+ (first l) a))
    (defun main ()
      (let ((l (list 7 8)))
        (+ (k l :a (tick)) (first l)))))
   15))

(define-leak-tests
  ("a list made for an argument, before one by name, is freed"
   ((defun one () 1)
    (defun k (l &key (a 0)) (+ (first l) (second l) a))
    (defun main ()
      (let ((s 0))
        (dotimes (i rounds) (setq s (k (list 1 2) :a (one))))
        s)))
   4)
  ("a structure made for an argument, before one by name, is freed"
   ((defun one () 1)
    (defstruct p (x 0 :type (unsigned-byte 8)))
    (defun k (q &key (a 0)) (+ (p-x q) a))
    (defun main ()
      (let ((s 0))
        (dotimes (i rounds) (setq s (k (make-p :x 5) :a (one))))
        s)))
   6))

;;; A value written out stays where it is in the call, so NIL can still be
;;; given where a list is taken to keep.
(define-run-tests
  ("an empty list given to keep, before an argument by name that is worked out"
   ((defun one () 1)
    (defun k (l &key (a 0)) (declare (owned l)) (if l (+ (car l) a) a))
    (defun main () (+ (k (list 1) :a 1) (k nil :a (one)))))
   3)
  ("an empty list given by name to keep, beside one that is worked out"
   ((defun one () 1)
    (defun k (&key l (a 0)) (declare (owned l)) (if l (+ (car l) a) a))
    (defun main () (+ (k :l (list 1) :a 1) (k :l nil :a (one)))))
   3)
  ("a structure made with an empty list and a value that is worked out"
   ((defun one () 1)
    (defstruct bag
      (items nil :type (list (unsigned-byte 8)))
      (n 0 :type (unsigned-byte 8)))
    (defun main ()
      (let ((b (make-bag :items nil :n (one))))
        (bag-n b))))
   1))

;;; What is refused of an argument is shown as it was written, not as the
;;; compiler wrote it to work the arguments out in order.
(defun refusal-shows (forms shown)
  "Whether compiling FORMS is refused, showing the form SHOWN."
  (handler-case (progn (xo-lisp:compile-program forms) nil)
    (xo-lisp:xo-lisp-error (condition)
      (values (equal shown (xo-lisp:refusal-form condition))
              (format nil "It showed ~S." (xo-lisp:refusal-form condition))))))

(define-test "a refused argument by where it is, is shown as written"
  (refusal-shows '((defvar *n* 0)
                   (defun tick () (setq *n* (+ *n* 1)) *n*)
                   (defun k (x &key (a 0)) (declare (type (unsigned-byte 8) x)) (+ x a))
                   (defun main () (k 1000 :a (tick))))
                 1000))

(define-test "a call refused for a name it hasn't, is shown as written"
  (refusal-shows '((defvar *n* 0)
                   (defun tick () (setq *n* (+ *n* 1)) *n*)
                   (defun k (x &key (a 0)) (+ x a))
                   (defun main () (k (tick) :zz (tick))))
                 '(k (tick) :zz (tick))))

(define-test "a variable given to keep without MOVE, is shown as written"
  (refusal-shows '((defvar *n* 0)
                   (defun tick () (setq *n* (+ *n* 1)) *n*)
                   (defun k (l &key (a 0)) (declare (owned l)) (+ (car l) a))
                   (defun main () (let ((xs (list 1))) (k xs :a (tick)))))
                 'xs))

;;; What the compiler holds an argument in, to work the arguments out in
;;; order, borrows nothing once it has passed the argument on.
(define-run-tests
  ("a function put in place changes what it was lent, beside an argument that is worked out"
   ((defun one () 1)
    (declaim (inline k))
    (defun k (l &key (a 0)) (declare (mutable l)) (setf (car l) a) (car l))
    (defun main ()
      (let ((xs (list 0)))
        (+ (k xs :a (one)) (car xs)))))
   2)
  ("the same, lent by name"
   ((defun one () 1)
    (declaim (inline k))
    (defun k (&key l (a 0)) (declare (mutable l)) (setf (car l) a) (car l))
    (defun main ()
      (let ((xs (list 0)))
        (+ (k :l xs :a (one)) (car xs)))))
   2))

(define-refusal-tests
  ("an argument by name that takes from the list lent before it"
   ((declaim (inline k))
    (defun k (l &key (a 0)) (declare (mutable l)) (setf (car l) a) (car l))
    (defun main ()
      (let ((xs (list 0 1)))
        (k xs :a (pop xs)))))
   xo-lisp:borrow-conflict xs)
  ("a list changed in a function put in place, while a variable borrows from it"
   ((defun one () 1)
    (declaim (inline k))
    (defun k (l &key (a 0)) (declare (mutable l)) (setf (car l) a) (car l))
    (defun main ()
      (let ((xs (list 0 1)))
        (let ((r (rest xs)))
          (+ (k xs :a (one)) (car r))))))
   xo-lisp:borrow-conflict xs))

;;; What gives an empty list is nothing borrowed, through the compiler's
;;; variable as without it.
(define-run-tests
  ("what a function gave as an empty list, given to keep beside an argument that is worked out"
   ((defun one () 1)
    (defun empty () (let ((l (list 1))) (declare (ignorable l)) nil))
    (defun k (l &key (a 0)) (declare (owned l)) (if l (+ (car l) a) a))
    (defun main () (+ (k (list 0) :a 0) (k (empty) :a (one)))))
   1)
  ("a quoted empty list, given to keep beside an argument that is worked out"
   ((defun one () 1)
    (defun k (l &key (a 0)) (declare (owned l)) (if l (+ (car l) a) a))
    (defun main () (+ (k (list 0) :a 0) (k '() :a (one)))))
   1))

;;; Only the compiler's own variables for arguments are done with what they
;;; were lent once it is passed on: one a macro names is read again.
(define-refusal-tests
  ("a variable a macro named, read again after what it borrows from is cut"
   ((defmacro peek (xs)
      (let ((g (gensym)))
        `(let ((,g (cdr ,xs)))
           (+ (car (move ,g))
              (progn (setf (cdr ,xs) nil) 0)
              (car ,g)))))
    (defun main ()
      (let ((xs (list 1 2 3)))
        (peek xs))))
   xo-lisp:borrow-conflict xs))

;;; The value a parameter has when it is left out is of the function it
;;; is written in, and sees no variable of the function that calls.
(define-run-tests
  ("a value for a parameter left out, that names a global variable"
   ((defvar *g* 10)
    (defun more (a &optional (b *g*)) (+ a b))
    (defun main () (let ((b 50)) (+ b (more 3)))))
   63)
  ("a LAMBDA for a parameter left out has variables of its own"
   ((defun more (n &optional (f (lambda (x) (+ x 1))))
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun main () (let ((x 40)) (+ x (more 6)))))
   47)
  ("a LAMBDA for a parameter left out of an inline function"
   ((declaim (inline app))
    (defun app (n &optional (f (lambda (x) (+ x 2)))) (funcall f n))
    (defun main () (let ((x 9)) (+ x (app 6)))))
   17)
  ("a value for a parameter left out binds variables of its own"
   ((defun more (n &optional (b (let ((n 4)) (+ n 1)))) (+ n b))
    (defun main () (more 4)))
   9)
  ("a value for a field left out, that names a global variable"
   ((defvar *g* 7)
    (defstruct point (x (+ *g* 1) :type (unsigned-byte 8)))
    (defun main () (let ((x 100)) (+ x (point-x (make-point))))))
   108)
  ("a closure in a value for a parameter left out, with a variable of its own"
   ((defun app (f)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f 1))
    (defun more (n &optional (b (let ((n 5)) (app (lambda (x) (+ x n))))))
      (+ n b))
    (defun main () (more 3)))
   9)
  ("a value for a parameter left out calls what has a parameter's name"
   ((defun c () 4)
    (defmacro w () 4)
    (defun wide (a &optional (w (w))) (+ a w))
    (defun later (a &optional (b (c)) (c 2)) (+ a b c))
    (defun main () (+ (wide 3) (wide 3 1) (later 3))))
   20)
  ("a call for a parameter left out, by name"
   ((defun five () 5)
    (defun k (&key (a (five)) (b 1)) (+ a b))
    (defun main () (let ((a 100)) (+ a (k) (k :a 1 :b 2)))))
   109))

(define-refusal-tests
  ("a value for a parameter left out, that uses another parameter"
   ((defun more (a &optional (b (+ a 1))) (+ a b))
    (defun main () (let ((a 50)) (+ a (more 3)))))
   xo-lisp:not-built a "another parameter of MORE")
  ("a value for a parameter left out, that uses a variable of the caller"
   ((defun more (a &optional (b (+ zz 1))) (+ a b))
    (defun main () (let ((zz 50)) (+ zz (more 3)))))
   xo-lisp:unknown-name zz "where MORE is written")
  ("a LAMBDA for a parameter left out, that uses a variable of the caller"
   ((defun more (m &optional (f (lambda () (setq n (+ n 1)) n)))
      (declare (type (function () (unsigned-byte 8)) f))
      (+ m (funcall f)))
    (defun main () (let ((n 50)) (+ n (more 3)))))
   xo-lisp:unknown-name n "where MORE is written")
  ("a LAMBDA for a parameter left out of an inline function, the same"
   ((declaim (inline app))
    (defun app (n &optional (f (lambda (x) (+ x q)))) (funcall f n))
    (defun main () (let ((q 9)) (+ q (app 6)))))
   xo-lisp:unknown-name q "where APP is written")
  ("a value for a parameter left out can't leave a block of the caller"
   ((defun more (a &optional (b (return-from out 9))) (+ a b))
    (defun main () (block out (more 3))))
   xo-lisp:unknown-name)
  ("a value for a parameter left out, that names one a global is named as"
   ((defun more (n &optional (b n)) (+ n b))
    (defun main () (more 3)))
   xo-lisp:not-built n "another parameter of MORE")
  ("a LAMBDA for a parameter left out, that names another parameter"
   ((defun more (n &optional (f (lambda (x) (+ x n))))
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun main () (more 3)))
   xo-lisp:not-built n "another parameter of MORE")
  ("a mistake in a function that a value for a parameter left out calls"
   ((declaim (inline helper))
    (defun helper () (+ a 1))
    (defun more (a &optional (b (helper))) (+ a b))
    (defun main () (more 3)))
   xo-lisp:unknown-name nil "There is no variable A.")
  ("a value for a field left out, that uses a variable of the caller"
   ((defstruct point (x zz :type (unsigned-byte 8)))
    (defun main () (let ((zz 3)) (point-x (make-point)))))
   xo-lisp:unknown-name zz "where the structure POINT is written")
  ("a closure in a value for a parameter left out, that names another"
   ((defun app (f)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f 1))
    (defun more (n &optional (b (app (lambda (x) (+ x n))))) (+ n b))
    (defun main () (more 3)))
   xo-lisp:not-built n "another parameter of MORE")
  ("assembly in a value for a parameter left out, that names another"
   ((defun more (n &optional (b (progn (asm (ld v0 n)) 1))) (+ n b))
    (defun main () (more 4)))
   xo-lisp:not-built n "another parameter of MORE")
  ("a mistake in a function called from a value that binds the same name"
   ((declaim (inline helper))
    (defun helper () (+ a 1))
    (defun more (a &optional (b (let ((a 2)) (+ a (helper))))) (+ a b))
    (defun main () (more 3)))
   xo-lisp:unknown-name nil "There is no variable A.")
  ("a LAMBDA given to an inline function in a value left out, the same"
   ((declaim (inline app))
    (defun app (f) (funcall f 1))
    (defun more (n &optional (b (app (lambda (x) (+ x n))))) (+ n b))
    (defun main () (more 3)))
   xo-lisp:not-built n "another parameter of MORE")
  ("a LAMBDA given to a function of the library in a value left out"
   ((defun more (n &optional (b (count-if (lambda (x) (= x n))
                                          (list 1 2 3 3))))
      (+ n b))
    (defun main () (more 3)))
   xo-lisp:not-built n "another parameter of MORE")
  ("a LAMBDA of several forms for a parameter left out is shown as written"
   ((defun more (n &optional (f (lambda (x) (+ x 1) (list x))))
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f n))
    (defun main () (more 3)))
   xo-lisp:type-mismatch)
  ("the same, of a LAMBDA that takes nothing, put in place"
   ((defvar *g* 0)
    (declaim (inline more))
    (defun more (n &optional (f (lambda () (setq *g* 1) (list 1))))
      (+ n (funcall f)))
    (defun main () (more 3)))
   xo-lisp:type-mismatch nil "This is (list")
  ("what the compiler writes for a parameter left out can't be written"
   (%left-out 1 2 3)
   xo-lisp:malformed-form nil "the compiler's own"))

;;; A LET of a global variable gives the variable itself the value, for as
;;; long as the LET's forms run.

(define-run-tests
  ("a LET of a global is what a function called in it reads"
   ((defvar *g* 10)
    (defun rd () *g*)
    (defun main () (+ (let ((*g* 3)) (rd)) (rd))))
   13)
  ("a LET works its values out before it binds a global"
   ((defvar *g* 10)
    (defun rd () *g*)
    (defun main () (let ((*g* (+ *g* 1)) (x *g*)) (+ x (rd)))))
   21)
  ("a LET of a global whose value is not used"
   ((defvar *g* 10)
    (defvar *h* 0)
    (defun note () (setq *h* *g*))
    (defun main () (let ((*g* 3)) (note)) (+ *h* (- *g* 3))))
   10)
  ("a global given a new value in its LET has its old one afterwards"
   ((defvar *g* 10)
    (defun rd () *g*)
    (defun main () (+ (let ((*g* 3)) (setq *g* 5) (rd)) (rd))))
   15)
  ("a LET of a global in a LET of it"
   ((defvar *g* 10)
    (defun rd () *g*)
    (defun main ()
      (+ (let ((*g* 3)) (+ (rd) (let ((*g* 4)) (rd)) (rd))) (rd))))
   20)
  ("a LET* of a global, and a DOTIMES that counts in one"
   ((defvar *g* 10)
    (defvar *i* 9)
    (defun rd () *g*)
    (defun at () *i*)
    (defun main ()
      (let ((s 0))
        (dotimes (*i* 3) (setq s (+ s (at))))
        (+ s (- *i* 9) (let* ((*g* 3) (y (rd))) (+ y (rd)))))))
   9)
  ("a global defined after the LET of it"
   ((defun rd () *g*)
    (defun main () (let ((*g* 3)) (rd)))
    (defvar *g* 10))
   3))

(define-run-tests
  ("a variable of the library is its own, whatever the program names"
   ((defvar count 2)
    (defvar list 5)
    (defun main ()
      (+ (count-if (lambda (x) (< x count)) (list 0 1 5))
         (length '(1 2 3)) count list)))
   12)
  ("a block and a loop in a LET of a global are left as ever"
   ((defvar *g* 10)
    (defun rd () *g*)
    (declaim (inline app))
    (defun app (f) (funcall f 1))
    (defun main ()
      (+ (let ((*g* 3))
           (dotimes (i 5) (when (= i 2) (return)))
           (block b (app (lambda (x) (return-from b (+ x (rd)))))))
         (rd))))
   14))

(define-refusal-tests
  ("a parameter with the name of a global"
   ((defvar *g* 10)
    (defun f (*g*) *g*)
    (defun main () (f 1)))
   xo-lisp:not-built *g* "a parameter can't have its name yet")
  ("a parameter of a LAMBDA with the name of a global"
   ((defvar *g* 10)
    (declaim (inline app))
    (defun app (f) (funcall f 2))
    (defun main () (app (lambda (*g*) *g*))))
   xo-lisp:not-built *g* "a parameter can't have its name yet")
  ("a RETURN-FROM out of a LET of a global"
   ((defvar *g* 10)
    (defun main ()
      (let ((*g* 3)) (when (= *g* 3) (return-from main 1)) 2)))
   xo-lisp:not-built nil "the block MAIN is outside it")
  ("a GO out of a LET of a global"
   ((defvar *g* 10)
    (defun main ()
      (let ((n 0))
        (tagbody top
           (let ((*g* 3)) (setq n (+ n 1)) (when (< n 3) (go top))))
        n)))
   xo-lisp:not-built nil "the tag TOP is outside it")
  ("a LET of a global that holds a list"
   ((defvar *xs* (list 1 2))
    (defun rd () (car *xs*))
    (defun main () (let ((*xs* (list 7 8))) (rd))))
   xo-lisp:not-built *xs* "holds what is on the heap")
  ("a LAMBDA written outside a LET of a global, that leaves it"
   ((defvar *g* 10)
    (defun rd () *g*)
    (declaim (inline app))
    (defun app (f) (let ((*g* 3)) (funcall f (rd))))
    (defun main ()
      (+ (block outer (app (lambda (x) (return-from outer x))) 50) (rd))))
   xo-lisp:not-built nil "the block OUTER is outside it")
  ("the same, out of a DOTIMES that counts in a global"
   ((defvar *g* 10)
    (defun rd () *g*)
    (declaim (inline app))
    (defun app (f) (dotimes (*g* 5) (funcall f (rd))))
    (defun main ()
      (block out (app (lambda (x) (when (= x 2) (return-from out 0)))))
      (rd)))
   xo-lisp:not-built nil "the block OUT is outside it")
  ("a LET that gives a global that holds a number NIL"
   ((defvar *g* 10)
    (defun main () (let (*g*) (if *g* 1 2))))
   xo-lisp:type-mismatch *g* "gives it NIL")
  ("a parameter with the name of a global defined after it"
   ((defun rd () *g*)
    (defun f (*g*) (rd))
    (defun main () (f 1))
    (defvar *g* 10))
   xo-lisp:not-built *g* "a parameter can't have its name yet")
  ("a LET of a global that is only known later to hold a list"
   ((defvar *xs* nil)
    (defun main () (fill-it) (let ((*xs* (list 7 8))) (car *xs*)))
    (defun fill-it () (setq *xs* (list 1 2))))
   xo-lisp:not-built *xs* "holds what is on the heap")
  ("a LET of a global given what is not of its type, as it was written"
   ((defvar *g* 10)
    (defun main () (let ((*g* (list 1))) *g*)))
   xo-lisp:type-mismatch)
  ("a LET that gives a global that holds a number what is NIL"
   ((defvar *g* 10)
    (defun main () (let ((n nil)) (let ((*g* n)) (if *g* 1 2)))))
   xo-lisp:type-mismatch *g* "gives it NIL")
  ("the same, NIL quoted"
   ((defvar *g* 10)
    (defun main () (let ((*g* 'nil)) (if *g* 1 2))))
   xo-lisp:type-mismatch *g* "gives it NIL")
  ("a LET that gives NIL to a global only known later to hold a number"
   ((defvar *g*)
    (defun main () (setg) (let ((*g* nil)) (if *g* 1 2)))
    (defun setg () (setq *g* 10)))
   xo-lisp:type-mismatch *g* "gives it NIL")
  ("the same, of a variable that holds NIL"
   ((defvar *g*)
    (defun main () (setg) (let ((n nil)) (let ((*g* n)) (if *g* 1 2))))
    (defun setg () (setq *g* 10)))
   xo-lisp:type-mismatch *g* "gives it NIL")
  ("a LET of a global given what is not of its type shows the LET"
   ((defvar *g* 10)
    (defun main () (let ((*g* (= 1 2))) *g*)))
   xo-lisp:type-mismatch nil "This is boolean")
  ("a LET of a global that holds a closure"
   ((defun mk (a) (lambda (x) (+ x a)))
    (defvar *op* (mk 1))
    (declaim (type (function ((unsigned-byte 8)) (unsigned-byte 8)) *op*))
    (defun ap (n) (funcall *op* n))
    (defun main () (+ (let ((*op* (mk 20))) (ap 5)) (ap 5))))
   xo-lisp:not-built *op* "holds what is on the heap")
  ("a DOLIST with a global, that has a form for its value"
   ((defvar *g* 10)
    (defun rd () *g*)
    (defun main () (+ (dolist (*g* (list 1 2 3) (if *g* 50 60))) (rd))))
   xo-lisp:not-built *g* "can't have a form for its value yet")
  ("what the compiler writes round a LET of a global can't be written"
   (%rebound (a) 1)
   xo-lisp:malformed-form nil "the compiler's own"))

(define-test "a LET that gives a number global NIL is refused once"
  (let ((refusals (xo-lisp:check-program
                   '((defvar *g* 10)
                     (defun main () (let ((*g* nil)) (if *g* 1 2)))))))
    (values (= 1 (length refusals))
            (format nil "~{~A~^; ~}" refusals))))

(define-test "a LET that gives NIL to a global known later to hold a list is refused once for that"
  (let ((refusals (xo-lisp:check-program
                   '((defvar *l*)
                     (defun main () (let ((*l* nil)) (length *l*)))
                     (defun s () (setq *l* (list 1 2)))))))
    (values (= 1 (count-if (lambda (refusal)
                             (typep refusal 'xo-lisp:not-built))
                           refusals))
            (format nil "~{~A~^; ~}" refusals))))
