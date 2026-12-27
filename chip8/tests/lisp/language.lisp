;;;; The language itself: numbers, variables, control, functions and calls,
;;;; and what is refused of them.
(in-package #:xo-lisp/tests)

(tests-of "language")

(define-run-tests
  ("a number is itself"                 42                                42)
  ("a sum"                              (+ 1 2)                           3)
  ("a sum of bytes kept to a byte wraps" (let ((x 250)) (logand (+ x 10) 255)) 4)
  ("a sum that is known carries"        (+ 250 10)                        260)
  ("a difference"                       (let ((x 10)) (- x 3))            7)
  ("a difference kept to a byte wraps"  (let ((x 3)) (logand (- x 10) 255)) 249)
  ("several are added in turn"          (let ((x 1)) (+ x 2 3 4))         10)
  ("if takes the true branch"           (if t 10 20)                      10)
  ("if takes the false branch"          (if nil 10 20)                    20)
  ("0 is true, as in Common Lisp"       (if 0 10 20)                      10)
  ("let binds"                          (let ((x 3)) (+ x 4))             7)
  ("let binds side by side"             (let ((x 3) (y 4)) (- y x))       1)
  ("let* binds in turn"                 (let* ((x 3) (y (+ x 1))) (+ x y)) 7)
  ("an inner let hides an outer"        (let ((x 1)) (let ((x 2)) x))     2)
  ("setq changes a variable"            (let ((x 1)) (setq x 5) x)        5)
  ("setq gives the value"               (let ((x 1)) (setq x 9))          9)
  ("= is true"                          (let ((x 3)) (if (= x 3) 1 0))    1)
  ("= is false"                         (let ((x 3)) (if (= x 4) 1 0))    0)
  ("/= "                                (let ((x 3)) (if (/= x 4) 1 0))   1)
  ("< is true"                          (let ((x 3)) (if (< x 4) 1 0))    1)
  ("< is false when equal"              (let ((x 4)) (if (< x 4) 1 0))    0)
  ("> "                                 (let ((x 5)) (if (> x 4) 1 0))    1)
  ("> is false when equal"              (let ((x 4)) (if (> x 4) 1 0))    0)
  ("<= when equal"                      (let ((x 4)) (if (<= x 4) 1 0))   1)
  ("<= is false"                        (let ((x 5)) (if (<= x 4) 1 0))   0)
  (">= when equal"                      (let ((x 4)) (if (>= x 4) 1 0))   1)
  (">= is false"                        (let ((x 3)) (if (>= x 4) 1 0))   0)
  ("two variables are compared"         (let ((x 3) (y 9)) (if (< x y) 1 0)) 1)
  ("a comparison is a value"            (let ((x 3)) (= x 3))             1)
  ("not"                                (let ((x 3)) (not (= x 3)))       0)
  ("and stops at the first false"       (let ((x 3)) (if (and (= x 3) (= x 4)) 1 0)) 0)
  ("and of two truths"                  (let ((x 3)) (if (and (= x 3) (< x 4)) 1 0)) 1)
  ("or takes the first truth"           (let ((x 3)) (if (or (= x 4) (= x 3)) 1 0)) 1)
  ("or of two falsehoods"               (let ((x 3)) (if (or (= x 4) (= x 5)) 1 0)) 0)
  ("when"                               (let ((x 3) (y 0)) (when (= x 3) (setq y 7)) y) 7)
  ("unless"                             (let ((x 3) (y 0)) (unless (= x 3) (setq y 7)) y) 0)
  ("cond takes the first that is true"  (let ((x 3)) (cond ((= x 1) 10) ((= x 3) 30) (t 99))) 30)
  ("cond falls to the last"             (let ((x 7)) (cond ((= x 1) 10) ((= x 3) 30) (t 99))) 99)
  ("case"                               (let ((x 2)) (case x (1 10) ((2 3) 20) (t 30))) 20)
  ("logand"                             (let ((x #b1100)) (logand x #b1010)) 8)
  ("logior"                             (let ((x #b1100)) (logior x #b1010)) 14)
  ("logxor"                             (let ((x #b1100)) (logxor x #b1010)) 6)
  ("a product"                          (let ((x 6)) (* x 7))             42)
  ("a product of variables"             (let ((x 12) (y 11)) (* x y))     132)
  ("a quotient"                         (let ((x 47)) (floor x 5))        9)
  ("a remainder"                        (let ((x 47)) (mod x 5))          2)
  ("a shift to the left"                (let ((x 3)) (ash x 2))           12)
  ("a shift to the right"               (let ((x 200)) (ash x -3))        25)
  ("tagbody and go make a loop"
   (let ((i 0) (total 0))
     (tagbody
      top
        (when (< i 5)
          (setq total (+ total i))
          (setq i (+ i 1))
          (go top)))
     total)
   10)
  ("dotimes"                            (let ((n 0)) (dotimes (i 10) (setq n (+ n i))) n) 45)
  ("loop and return"
   (let ((i 0)) (loop (when (= i 7) (return i)) (incf i)))
   7)
  ("do"
   (do ((i 0 (+ i 1)) (total 0 (+ total i))) ((= i 5) total))
   10)
  ("block and return-from"              (block out (return-from out 5) 6) 5)
  ("incf and decf"                      (let ((x 5)) (incf x 3) (decf x) x) 7)
  ("a 16-bit number"                    1000                              1000)
  ("a 16-bit sum"                       (let ((x 1000)) (+ x 2000))       3000)
  ("a 16-bit sum carries from the low byte" (let ((x 255)) (declare (type (unsigned-byte 16) x)) (+ x 1)) 256)
  ("a 16-bit sum kept to 16 bits wraps" (let ((x 65535)) (logand (+ x 2) 65535)) 1)
  ("a 16-bit difference"                (let ((x 3000)) (- x 1000))       2000)
  ("a 16-bit difference borrows"        (let ((x 256)) (- x 1))           255)
  ("a 16-bit difference of variables"   (let ((x 1000) (y 999)) (- x y))  1)
  ("a 16-bit product"                   (let ((x 300)) (* x 200))         60000)
  ("a 16-bit quotient"                  (let ((x 60000)) (floor x 7))     8571)
  ("a 16-bit remainder"                 (let ((x 60000)) (mod x 7))       3)
  ("16-bit ="                           (let ((x 1000)) (if (= x 1000) 1 0)) 1)
  ("16-bit = differs in the low byte"   (let ((x 1000)) (if (= x 1001) 1 0)) 0)
  ("16-bit = differs in the high byte"  (let ((x 1000)) (if (= x 744) 1 0)) 0)
  ("16-bit /="                          (let ((x 1000)) (if (/= x 744) 1 0)) 1)
  ("16-bit <"                           (let ((x 1000)) (if (< x 1001) 1 0)) 1)
  ("16-bit < by the high byte"          (let ((x 255)) (declare (type (unsigned-byte 16) x)) (if (< x 256) 1 0)) 1)
  ("16-bit < is false"                  (let ((x 1000)) (if (< x 1000) 1 0)) 0)
  ("16-bit >"                           (let ((x 1000)) (if (> x 999) 1 0)) 1)
  ("16-bit > is false"                  (let ((x 1000)) (if (> x 1000) 1 0)) 0)
  ("16-bit <="                          (let ((x 1000)) (if (<= x 1000) 1 0)) 1)
  ("16-bit >="                          (let ((x 1000)) (if (>= x 1001) 1 0)) 0)
  ("a 16-bit shift to the left"         (let ((x 300)) (ash x 3))         2400)
  ("a 16-bit shift to the right"        (let ((x 2400)) (ash x -3))       300)
  ("a number below nought"              (let ((x -5)) (+ x 2))            -3)
  ("with a sign, -1 is less than 1"     (let ((x -1)) (if (< x 1) 1 0))   1)
  ("with a sign, 1 is not less than -1" (let ((x 1) (y -1)) (if (< x y) 1 0)) 0)
  ("with a sign, in 16 bits"            (let ((x -1000)) (if (< x 1000) 1 0)) 1)
  ("a signed 16-bit sum"                (let ((x -1000)) (+ x 300))       -700)
  ("coerce widens"                      (let ((x 200)) (+ (coerce x '(unsigned-byte 16)) 100)) 300)
  ("coerce widens with a sign"          (let ((x -2)) (coerce x '(signed-byte 16))) -2)
  ("coerce narrows"                     (let ((x 513)) (coerce x '(unsigned-byte 8))) 1)
  ("a function is called"
   ((defun double (x) (+ x x))
    (defun main () (double 21)))
   42)
  ("a function of two arguments"
   ((defun minus (a b) (- a b))
    (defun main () (minus 10 3)))
   7)
  ("calls inside calls"
   ((defun add (a b) (+ a b))
    (defun main () (add (add 1 2) (add 3 4))))
   10)
  ("an argument is kept while a later one is worked out by a call"
   ((defun f (a b) (- a b))
    (defun main () (f 10 (f 5 2))))
   7)
  ("a function calls a function"
   ((defun square (x) (* x x))
    (defun sum-of-squares (a b) (+ (square a) (square b)))
    (defun main () (sum-of-squares 3 4)))
   25)
  ("a 16-bit function"
   ((defun scale (x) (* x 100))
    (defun main () (scale 300)))
   30000)
  ("a tail call that goes round"
   ((defun count-down (n) (if (= n 0) 77 (count-down (- n 1))))
    (defun main () (count-down 200)))
   77)
  ("a tail call carries a total along"
   ((defun sum-to (n total)
      (if (= n 0) total (sum-to (- n 1) (+ total (coerce n '(unsigned-byte 16))))))
    (defun main () (sum-to 100 0)))
   5050)
  ("a tail call swaps its arguments"
   ((defun swap-down (a b n) (if (= n 0) a (swap-down b a (- n 1))))
    (defun main () (swap-down 1 2 3)))
   2)
  ("tail calls go round through two functions"
   ((defun ping (n) (if (= n 0) 1 (pong (- n 1))))
    (defun pong (n) (if (= n 0) 2 (ping (- n 1))))
    (defun main () (ping 7)))
   2)
  ("a tail call goes round sixty thousand times"
   ((defun spin (n) (if (= n 0) 9 (spin (- n 1))))
    (defun main () (spin 60000)))
   9)
  ("optional parameters"
   ((defun f (a &optional (b 10) (c 100)) (+ a b c))
    (defun main () (f 1 2)))
   103)
  ("an optional parameter with no value is NIL"
   ((defun f (a &optional b) (if b (+ a 1) a))
    (defun main () (+ (f 5) (f 5 t))))
   11)
  ("NIL written first in an OR is passed over"
   ((defun main () (or nil 6)))
   6)
  ("a form that is a number or NIL can be worked out for what it does"
   ((defvar *g* 1)
    (defun f (c) (cond ((= c 1) (setq *g* 7)) ((= c 2) (setq *g* 8))))
    (defun main () (f 2) *g*))
   8)
  ("a function left early with nothing, that ends with a number, can be called for what it does"
   ((defvar *g* 1)
    (defun f (c) (when c (return-from f)) (setq *g* 9))
    (defun main () (f nil) (f t) *g*))
   9)
  ("a TAGBODY that every way out of leaves is never NIL"
   ((defvar *c* 0)
    (defun main ()
      (block b
        (+ 1 (tagbody
                (incf *c*)
                (if (= *c* 1) (return-from b 3) (return-from b 4)))))))
   3)
  ("a loop that is only left by RETURN gives what is returned"
   ((defun main () (let ((i 0)) (loop (when (= i 7) (return i)) (incf i)))))
   7)
  ("key parameters"
   ((defun f (a &key (x 1) (y 2)) (+ a (* x 10) y))
    (defun main () (f 100 :y 5)))
   115)
  ("a global variable"
   ((defvar *count* 5)
    (defun bump () (setq *count* (+ *count* 1)))
    (defun main () (bump) (bump) *count*))
   7)
  ("a constant"
   ((defconstant +width+ 64)
    (defconstant +half+ (/ +width+ 2))
    (defun main () (+ +half+ 1)))
   33)
  ("a macro"
   ((defmacro twice (form) `(progn ,form ,form))
    (defun main () (let ((x 0)) (twice (incf x 5)) x)))
   10)
  ("an inline function"
   ((declaim (inline half))
    (defun half (n) (ash n -1))
    (defun main () (let ((x 20)) (half (half x)))))
   5)
  ("an inline function works its argument out once"
   ((defvar *calls* 0)
    (defun next () (incf *calls*) 4)
    (declaim (inline square))
    (defun square (n) (* n n))
    (defun main () (+ (square (next)) *calls*)))
   17)
  ("many variables spill into memory"
   (let ((a 1) (b 2) (c 3) (d 4) (e 5) (f 6) (g 7) (h 8) (i 9) (j 10) (k 11) (l 12) (m 13))
     (setq m (+ m a))
     (+ a b c d e f g h i j k l m))
   92)
  ("16-bit variables spill into memory"
   (let ((a 1000) (b 2000) (c 3000) (d 4000) (e 5000) (f 6000) (g 7000))
     (setq g (+ g a))
     (- (+ a b c d e f g) 20000))
   9000))

;;; A number or NIL. What a place is given says what it holds, and one
;;; that is given a number and NIL holds either: it is tested, and where
;;; it has been found not to be NIL it is the number.
(define-run-tests
  ("a function that gives a number or NIL, tested and then used"
   ((defun f (c) (when c 5))
    (defun main () (let ((v (f t))) (if v (+ v 1) 0))))
   6)
  ("the same, when it gives NIL"
   ((defun f (c) (when c 5))
    (defun main () (let ((v (f nil))) (if v (+ v 1) 0))))
   0)
  ("the same, with the function written after the call"
   ((defun main () (let ((v (g 1))) (if v 1 2)))
    (defun g (k) (when (< k 2) 0)))
   1)
  ("nought is a number, and true, where NIL could be"
   ((defvar *c* 1)
    (defun main () (if (when (= *c* 1) 0) 1 2)))
   1)
  ("a variable that is NIL and then a number"
   ((defun main ()
      (let ((found nil))
        (dolist (x (list 1 2 3)) (when (= x 2) (setq found x)))
        (if found (+ found 4) 0))))
   6)
  ("a variable that is a number and then NIL"
   ((defun main () (let ((n 5)) (setq n nil) (if n 1 2))))
   2)
  ("a global variable that is a number and then NIL"
   ((defvar *g* 10)
    (defun main () (setq *g* nil) (if *g* 1 2)))
   2)
  ("a loop that may come to its end, left with a number"
   ((defun index-of (xs v)
      (let ((i 0)) (dolist (x xs) (when (= x v) (return i)) (incf i))))
    (defun main ()
      (let ((at (index-of (list 5 6 7) 7))
            (not-there (index-of (list 5 6 7) 9)))
        (+ (if at (+ at 2) 99) (if not-there 100 0)))))
   4)
  ("a number or NIL, with OR to say what NIL is to be"
   ((defun main ()
      (+ 1 (or (dolist (x (list 1 2 3)) (when (> x 5) (return x))) 9))))
   10)
  ("an optional parameter that is given or not"
   ((defun f (a &optional b) (if b (+ a b) a))
    (defun main () (+ (f 1) (f 2 3))))
   6)
  ("the greatest of a list, starting from NIL"
   ((defun main ()
      (let ((best nil))
        (dolist (x (list 3 9 4))
          (when (or (null best) (> x best)) (setq best x)))
        (or best 0))))
   9)
  ("AND tests a variable for what comes after it"
   ((defun f (c) (when c 7))
    (defun main () (let ((v (f t))) (if (and v (> v 5)) 1 2))))
   1)
  ("a number or NIL kept in another variable where it is a number"
   ((defun main ()
      (let ((x (when (= 1 1) 1)) (y nil))
        (when x (setq y x))
        (if y (+ y 1) 0))))
   2)
  ("a number below nought, or NIL"
   ((defun main () (let ((x (if (= 1 1) -3 nil))) (if x x 0))))
   -3)
  ("a number or NIL that is declared"
   ((defun f (x) (declare (type (or null (unsigned-byte 8)) x)) (if x x 1))
    (defun main () (+ (f nil) (f 0))))
   1)
  ("NIL compared with a number or NIL"
   ((defun main () (let ((x (when (= 1 1) 0))) (if (eq x nil) 2 1))))
   1)
  ("NIL compared with a number is not it, nought either"
   ((defun main () (if (eq nil 0) 1 2)))
   2)
  ("a function that gives a number or NIL, defined after what uses it"
   ((defvar *c* 1)
    (defun main () (let ((r (f))) (if r (+ r 1) 0)))
    (defun f () (when (= *c* 1) 7)))
   8)
  ("NIL through two functions defined later is still NIL"
   ((defun main () (let ((x (c))) (setq x nil) (if x 1 2)))
    (defun c () (b))
    (defun b () 5))
   2)
  ("a variable that only ever holds NIL is false"
   ((defun main () (let ((x nil)) (if (or x nil) 1 2))))
   2)
  ("a function given what it gave"
   ((defun f (x) x)
    (defun main () (f (f 3))))
   3)
  ("a function given the NIL it gave"
   ((defun f (x) x)
    (defun main () (if (f (f nil)) 1 2)))
   2)
  ("a number or NIL given a number where it was found not to be NIL"
   ((defun main ()
      (let ((x (when (= 1 1) 1)))
        (if x (progn (setq x 5) (+ x 1)) 0))))
   6)
  ("a number or NIL tested again after it is given NIL"
   ((defun main ()
      (let ((x (when (= 1 1) 1)))
        (if (and x (progn (setq x nil) t)) (if x 1 2) 3))))
   2)
  ("a number or NIL after a test for NIL that leaves"
   ((defun f (c) (when c 5))
    (defun main ()
      (let ((k (f t))) (when (null k) (return-from main 0)) (+ k 1))))
   6)
  ("a number or NIL walked along in a loop"
   ((defun nx (k) (when (< k 3) (+ k 1)))
    (defun main ()
      (let ((x (nx 0)) (s 0))
        (loop (let ((k x))
                (when (null k) (return s))
                (incf s k)
                (setq x (nx k)))))))
   6)
  ("a field of a structure that is a number or NIL"
   ((defstruct cell (v nil :type (or null (unsigned-byte 8))))
    (defun main ()
      (let ((c (make-cell :v 6)) (d (make-cell)))
        (let ((k (cell-v c)) (m (cell-v d)))
          (+ (if k (+ k 1) 0) (if m 100 0))))))
   7)
  ("a LAMBDA called where it is written, whose parameter is given NIL"
   ((defvar *c* 1)
    (defun main ()
      (funcall (lambda (x) (when (= *c* 2) (setq x nil)) (if x 1 2)) 0)))
   1)
  ("a LAMBDA called where it is written, given a number or NIL"
   ((defun mb (k) (when (= k 1) 5))
    (defun main () (funcall (lambda (x) (if x (+ x 1) 2)) (mb 1))))
   6)
  ("an arm that can't run, with a variable of its own, in a test"
   ((defvar *c* 1)
    (defun main () (if (and nil (let ((u *c*)) u)) 1 2)))
   2)
  ("a list that starts as NIL, tested, used and emptied"
   ((defun main ()
      (let ((xs nil) (s 0))
        (dotimes (i 4)
          (if xs (progn (incf s (car xs)) (setq xs nil)) (setq xs (list i))))
        s)))
   2)
  ("a function kept where one that gives nothing is wanted, ending in WHEN"
   ((defvar *n* 0) (defvar *h* nil)
    (declaim (type (function ((unsigned-byte 8))) *h*))
    (defun tick (k) (when (> k 1) (setq *n* k)))
    (defun main () (setq *h* #'tick) (funcall *h* 2) *n*))
   2)
  ("a test for NIL that leaves, within a LET"
   ((defun f (c) (when c 5))
    (defun main ()
      (let ((k (f t)))
        (let ((q 1)) (when (null k) (return-from main q)))
        (+ k 1))))
   6)
  ("a long chain of variables, each known through the one before"
   ((defun mb (k) (when (= k 1) 5))
    (defun main ()
      (let* ((a0 (mb 2)) (a1 (or a0 (mb 1))) (a2 (or a1 (mb 1))) (a3 (or a2 (mb 1))) (a4 (or a3 (mb 1))) (a5 (or a4 (mb 1))) (a6 (or a5 (mb 1))) (a7 (or a6 (mb 1))) (a8 (or a7 (mb 1))) (a9 (or a8 (mb 1))) (a10 (or a9 (mb 1))) (a11 (or a10 (mb 1))) (a12 (or a11 (mb 1))) (a13 (or a12 (mb 1))) (a14 (or a13 (mb 1))) (a15 (or a14 (mb 1))) (a16 (or a15 (mb 1))) (a17 (or a16 (mb 1))) (a18 (or a17 (mb 1))) (a19 (or a18 (mb 1))) (a20 (or a19 (mb 1))) (a21 (or a20 (mb 1))) (a22 (or a21 (mb 1))) (a23 (or a22 (mb 1))) (a24 (or a23 (mb 1))) (a25 (or a24 (mb 1))) (a26 (or a25 (mb 1))) (a27 (or a26 (mb 1))) (a28 (or a27 (mb 1))))
        (if a28 1 2))))
   1)
  ("nought or NIL as a test is true"
   ((defvar *c* 1)
    (defun main () (if (or (when (= *c* 2) 3) 0) 1 2)))
   1)
  ("a list made within a test is freed"
   ((defun mk (i) (list i i))
    (defun main ()
      (let ((n 0))
        (dotimes (k 250)
          (dotimes (i 40) (when (and (> i 3) (mk i)) (setq n (logand (+ n 1) 255)))))
        n)))
   40)
  ("a LAMBDA whose type says a number, that gives its own variable NIL"
   ((declaim (inline ap))
    (defun ap (g a)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) g))
      (funcall g a))
    (defun main () (ap (lambda (e) (setq e nil) (if e 1 2)) 3)))
   2)
  ("a list popped where a test found it not empty, in a function before its caller"
   ((defun f (xs) (declare (owned xs)) (when xs (pop xs)) (length xs))
    (defun main () (f (list 1 2 3))))
   2)
  ("a list from a function defined later, popped until it is empty"
   ((defun main ()
      (let ((r 0) (zs (g 5)))
        (do () ((null zs)) (incf r (pop zs)))
        r))
    (defun g (c) (if (> c 1) (list c c) nil)))
   10)
  ("a list from a function defined later, reversed"
   ((defun f (c) (nreverse (g c)))
    (defun g (c) (if (> c 1) (list c c 3) nil))
    (defun main () (car (f 2))))
   3)
  ("a list from a function defined later, returned where it is not empty"
   ((defun f (c) (let ((zs (g c))) (when zs (return-from f zs)) (list 1)))
    (defun g (c) (if (> c 1) (list c c) nil))
    (defun main () (+ (length (f 2)) (length (f 0)))))
   3)
  ("what a SETQ of a number gives is a number, though the variable may hold NIL"
   ((defun main ()
      (let ((best nil) (r 0))
        (dolist (x (list 3 9 4))
          (when (or (null best) (> x best)) (incf r (setq best x))))
        r)))
   12)
  ("what a SETQ of a number gives is a number, where the variable is declared a number or NIL"
   ((defun f (c)
      (let ((k nil) (m 0))
        (declare (type (or null (unsigned-byte 8)) k))
        (setq m (setq k c))
        (+ m (if k k 100))))
    (defun main () (f 5)))
   10)
  ("what a SETQ of what may be NIL gives may be NIL, where the variable is declared so"
   ((defun g (c) (when (> c 0) c))
    (defun f (c)
      (let ((k 1))
        (declare (type (or null (unsigned-byte 8)) k))
        (if (setq k (g c)) 1 2)))
    (defun main () (+ (f 0) (* 10 (f 3)))))
   12)
  ("a variable that starts as a number written out, tested, and then given one of 16 bits"
   ((defun main ()
      (let ((lives 3) (score 0))
        (dotimes (i 4) (unless (null lives) (setq score (+ score 1))))
        (setq lives 300)
        (if (> lives 255) score 0))))
   4)
  ("a function kept in a variable that is tested, and called with more than a byte"
   ((defun inc (n) (+ n 1))
    (defun main ()
      (let ((h #'inc) (r 0))
        (when h (setq r 1))
        (if (> (inc 300) 300) r 0))))
   1)
  ("an AND of two numbers is a number, since a number is never NIL"
   ((defun f (a b) (+ 1 (and a b)))
    (defun main () (f 3 7)))
   8)
  ("a WHEN whose test is a number, and an AND within an AND"
   ((defun f (a b c) (+ (when a b) (and (and a b) c)))
    (defun main () (f 0 7 9)))
   16)
  ("a COND whose test is a number written out, and an AND of a number of 16 bits"
   ((defun main ()
      (let ((x 5) (a 1) (s 300))
        (+ (cond (1 x)) (if (> (+ 1 (and a s)) 300) 1 0)))))
   6)
  ("a long chain of ANDs, each of the one before, that starts as a number written out"
   ((defun main ()
      (let* #.(cons '(v0 1)
                    (loop for i from 1 to 40
                          collect (list (intern (format nil "V~D" i))
                                        (list 'and (intern (format nil "V~D" (1- i))) i))))
        v40)))
   40)
  ("a long chain of variables, each of which names the one before twice"
   ((defun main ()
      (let* #.(cons '(v0 1)
                    (loop for i from 1 to 60
                          for before = (intern (format nil "V~D" (1- i)))
                          collect (list (intern (format nil "V~D" i))
                                        `(if ,before (logand (+ ,before ,before) 7) 0))))
        v60)))
   0)
  ("an AND whose first part is NIL as the program runs gives NIL"
   ((defun g (c) (when (> c 0) c))
    (defun main ()
      (+ (let ((r (and (g 0) 5))) (if r 1 2))
         (* 10 (let ((r (and (g 1) 5))) (if r 1 2))))))
   12)
  ("an arm that may be NIL, of an IF whose test is a number, is never come to"
   ((defun g (c) (when (> c 0) c))
    (defun f (a b) (+ 1 (if a b (g 0))))
    (defun main () (f 3 6)))
   7)
  ("a COND clause that is T alone gives T"
   ((defun f (b) (if (cond (t) (b b)) 1 2))
    (defun main () (+ (f nil) (* 10 (if (cond ((> 1 2) nil) (t)) 1 2)))))
   11)
  ("a COND clause with no forms gives what its test gives"
   ((defun g (c) (when (> c 0) c))
    (defun f (c) (let ((v (cond ((g c)) (t 9)))) v))
    (defun main () (+ (f 4) (f 0))))
   13)
  ("a CASE clause with no forms gives NIL, whichever clause it is"
   ((defun f (k) (if (case k (1) (2 t) (t)) 1 2))
    (defun g (k) (if (case k (1 t) (otherwise)) 1 2))
    (defun main () (+ (f 1) (* 3 (f 2)) (* 10 (f 5)) (* 30 (g 1)) (* 100 (g 7)))))
   255)
  ("two that are neither NIL"
   ((defun f (c) (when c 3))
    (defun main ()
      (let ((x (f t)) (y (f t)))
        (if (or (null x) (null y)) 0 (+ x y)))))
   6)
  ("a main that gives a number"
   ((defvar *g* 1)
    (defun main () (when (= *g* 1) 5)))
   5)
  ("a main that gives NIL"
   ((defvar *g* 2)
    (defun main () (when (= *g* 1) 5)))
   nil))

(define-refusal-tests
  ("a parameter left out with no value, used as a number"
   ((defun f (a &optional b) (+ a b))
    (defun main () (f 5)))
   xo-lisp:type-mismatch nil "it may be NIL here")
  ("a number or NIL, used as a number"
   ((defun f (c) (when c 5))
    (defun main () (+ 1 (f t))))
   xo-lisp:type-mismatch nil "it may be NIL here")
  ("a number or NIL, used as a number after it is given a new value"
   ((defun main ()
      (let ((x (when (= 1 1) 1))) (when x (setq x nil) (+ x 1)))))
   xo-lisp:type-mismatch nil "so a test doesn't make it a number")
  ("a number or NIL given NIL within the test that finds it is not"
   ((defun main ()
      (let ((x (when (= 1 1) 1)))
        (if (and x (progn (setq x nil) t)) (+ x 1) 3))))
   xo-lisp:type-mismatch nil "so a test doesn't make it a number")
  ("a number or NIL used past a loop that the test for NIL only leaves"
   ((defun f (c) (when c 5))
    (defun main ()
      (let ((k (f nil))) (when (null k) (loop (return))) (+ k 1))))
   xo-lisp:type-mismatch nil "it may be NIL here")
  ("a number or NIL used at a tag that is gone to past the test"
   ((defun f (c) (when c 5))
    (defun main ()
      (let ((k (f nil)) (s 0))
        (tagbody (go a)
           (when (null k) (return-from main 9))
         a (setq s (+ k 1)))
        s)))
   xo-lisp:type-mismatch nil "it may be NIL here")
  ("a number or NIL in the type of a list"
   ((defun main ()
      (let ((v nil))
        (declare (type (list (or null (unsigned-byte 8))) v))
        (if v 1 2))))
   xo-lisp:not-built nil "not yet by a list")
  ("a function kept as a value that gives a number or NIL"
   ((defun mb (k) (when (= k 1) 0))
    (defun main ()
      (let ((f #'mb))
        (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
        (funcall f 1))))
   xo-lisp:not-built nil "kept as a value can't give or take a number or NIL")
  ("a LAMBDA given NIL where the type of the function says a number"
   ((declaim (inline ap))
    (defun ap (g a)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) g))
      (funcall g a))
    (defun main () (ap (lambda (e) (if e 1 7)) nil)))
   xo-lisp:type-mismatch nil "it may be NIL here")
  ("NIL given to what goes into an instruction"
   ((defun main () (buzz nil) 7))
   xo-lisp:type-mismatch nil "N is NIL here, and an ASM takes a variable that holds a number")
  ("NIL given to a function that puts it into an instruction"
   ((defun f (n) (buzz n) 7)
    (defun main () (f nil)))
   xo-lisp:type-mismatch nil "N is NIL here")
  ("a number or NIL, or a test, as a test"
   ((defun mb (k) (when (= k 1) 5))
    (defun main ()
      (let ((d (mb 2)) (y 3)) (if (or d (> y 0)) 1 2))))
   xo-lisp:type-mismatch)
  ("an AND whose first part may be NIL, used as a number"
   ((defun f (a b) (+ 1 (and a b)))
    (defun g (c) (when (> c 0) c))
    (defun main () (f (g 1) 7)))
   xo-lisp:type-mismatch nil "it may be NIL here")
  ("an AND whose first part is a test, used as a number"
   ((defun f (a b) (+ 1 (and (> a 1) b)))
    (defun main () (f 3 7)))
   xo-lisp:type-mismatch nil "it may be NIL here")
  ("an AND of a variable that a SETQ gives NIL further down, used as a number"
   ((defun main ()
      (let ((a 1) (r 0)) (setq r (+ 1 (and a 5))) (setq a nil) r)))
   xo-lisp:type-mismatch nil "it may be NIL here")
  ("a number or NIL given to what goes into an instruction"
   ((defun main ()
      (let ((d nil))
        (declare (type (or null (unsigned-byte 8)) d))
        (buzz d)
        7)))
   xo-lisp:type-mismatch nil "N is a number or NIL here")
  ("a global variable declared a number that starts as NIL"
   ((defvar *g* nil)
    (declaim (type (unsigned-byte 8) *g*))
    (defun main () (setq *g* 4) (+ *g* 1)))
   xo-lisp:type-mismatch nil "is declared (unsigned-byte 8), and is given NIL")
  ("a variable declared a number, and given NIL"
   ((defun f (x) (declare (type (unsigned-byte 8) x)) (if x 1 2))
    (defun main () (f nil)))
   xo-lisp:type-mismatch nil "is declared (unsigned-byte 8), and is given NIL")
  ("a number or NIL given NIL beside the variable it is known through"
   ((defun main ()
      (let ((x (when (= 1 1) 1)))
        (let ((none (null x)) (z (progn (setq x nil) 1)))
          (if none z (+ x 1))))))
   xo-lisp:type-mismatch nil "so a test doesn't make it a number")
  ("a number or NIL in a list"
   ((defun main ()
      (let ((v (list (when (= 1 1) 1) 2)))
        (if (car v) 1 2))))
   xo-lisp:type-mismatch nil "it may be NIL here")
  ("a number or NIL known through a variable, after it is given a new value"
   ((defun main ()
      (let ((x (when (= 1 1) 1)))
        (let ((none (null x)))
          (setq none nil)
          (if none 0 (+ x 1))))))
   xo-lisp:type-mismatch nil "NONE is given a new value")
  ("a number of two bytes or NIL"
   ((defun f (c) (when c 300))
    (defun main () (if (f t) 1 2)))
   xo-lisp:not-built nil "the number is one of 16 bits")
  ("a function that waits on itself is refused"
   ((defun sum-to (n) (if (= n 0) 0 (+ n (sum-to (- n 1)))))
    (defun main () (sum-to 5)))
   xo-lisp:recursion sum-to)
  ("so is a loop of two, where one waits"
   ((defun a (n) (if (= n 0) 0 (+ 1 (b (- n 1)))))
    (defun b (n) (a n))
    (defun main () (a 5)))
   xo-lisp:recursion)
  ("a variable that isn't there"
   (+ x 1)
   xo-lisp:unknown-name)
  ("a function that isn't there"
   (frob 1)
   xo-lisp:unknown-name)
  ("a list where a number is wanted"
   (let ((x 1)) (declare (type list x)) (+ x 1))
   xo-lisp:type-mismatch)
  ("a number too big for its type"
   (let ((x 300)) (declare (type (unsigned-byte 8) x)) x)
   xo-lisp:type-mismatch)
  ("bytes and 16-bit numbers aren't mixed"
   (let ((x 1) (y 1000)) (declare (type (unsigned-byte 8) x)) (+ x y))
   xo-lisp:type-mismatch)
  ("too few arguments"
   ((defun f (a b) (+ a b))
    (defun main () (f 1)))
   xo-lisp:malformed-form)
  ("too many arguments"
   ((defun f (a b) (+ a b))
    (defun main () (f 1 2 3)))
   xo-lisp:malformed-form)
  ("a key that the function doesn't have"
   ((defun f (a &key (x 1)) (+ a x))
    (defun main () (f 1 :z 2)))
   xo-lisp:malformed-form)
  ("&rest in a function"
   ((defun f (&rest xs) 1)
    (defun main () (f)))
   xo-lisp:malformed-form)
  ("a program with no main"
   ((defun f () 1))
   xo-lisp:unknown-name)
  ("calls more than sixteen deep"
   #.(chain-of-calls 17)
   xo-lisp:calls-too-deep))

(define-run-tests
  ("calls sixteen deep are taken"
   #.(chain-of-calls 16)
   16))

(define-run-tests
  ("an argument is kept while a later one makes a call, in a call that is not the last thing"
   ((defun f (a b) (- a b))
    (defun main () (+ 0 (f 10 (f 5 2)))))
   7)
  ("a variable given to a call whose later argument makes a call"
   ((defun id (a) a)
    (defun sub (a b) (- a b))
    (defun main () (let ((x 10) (y 3)) (+ 0 (sub x (id y))))))
   7)
  ("calls in the first and the last of three arguments"
   ((defun g (q) (+ q 1))
    (defun sub3 (a b c) (- a b c))
    (defun main () (let ((x 20)) (let ((r (sub3 (g x) 15 (g 2)))) r))))
   3)
  ("arguments given by name are worked out in the order written"
   ((defvar *c* 0)
    (defun next () (incf *c*) *c*)
    (defun f (&key (x 0) (y 0)) (+ (* 10 x) y))
    (defun main () (+ 0 (f :y (next) :x (next)))))
   21)
  ("so are the fields of a structure"
   ((defvar *c* 0)
    (defun next () (incf *c*) *c*)
    (defstruct pt (x 0 :type (unsigned-byte 8)) (y 0 :type (unsigned-byte 8)))
    (defun main ()
      (let ((p (make-pt :y (next) :x (next))))
        (+ (* 10 (pt-x p)) (pt-y p)))))
   21)
  ("a list given by name to a parameter that keeps it"
   ((defun keep (&key (n 0) (xs nil)) (declare (owned xs)) (+ n (car xs)))
    (defun main () (+ 0 (keep :xs (list 5 6) :n (+ 1 1)))))
   7))

;;; Operators that take any number of arguments, with fewer than two.

(define-run-tests
  ("operators with no arguments are what leaves the other alone"
   (+ (+) (* 10 (*)) (logior) (logxor) (logand 100 (logand)))
   110)
  ("operators with one argument are that argument"
   (let ((x 5)) (+ (+ x) (* x) (logand x) (logior x) (logxor x)))
   25)
  ("minus of one thing takes it from nothing"
   (let ((x 5)) (declare (type (signed-byte 8) x)) (+ 12 (- x)))
   7)
  ("minus of three things takes each in turn"
   (let ((x 20)) (- x 5 3))
   12))

(define-refusal-tests
  ("division of a number below zero, whose type was never said"
   (floor -5 2)
   xo-lisp:malformed-form nil "with a sign")
  ("the remainder of a number below zero, whose type was never said"
   (mod -5 2)
   xo-lisp:malformed-form nil "with a sign")
  ("minus of nothing" (-) xo-lisp:malformed-form))

;;; INCF and DECF work out the parts of the place once and in their turn,
;;; then the amount, and read the place after that, as Common Lisp does.
(define-run-tests
  ("incf reads its variable after the amount is worked out"
   (let ((k 10)) (incf k (setq k 50)) k)
   100)
  ("decf reads its variable after the amount is worked out"
   (let ((k 10)) (decf k (progn (setq k 50) 1)) k)
   49)
  ("incf of a global variable that the amount changes"
   ((defvar *g* 10)
    (defun bump () (setq *g* 50) 1)
    (defun main () (incf *g* (bump)) *g*))
   51)
  ("incf of 16 bits reads its variable after the amount"
   (let ((n 1000))
     (declare (type (unsigned-byte 16) n))
     (incf n (progn (setq n 5000) 1))
     (if (= n 5001) 1 0))
   1)
  ("incf works out a part of its place once"
   ((defvar *k* 0)
    (defun bump () (setq *k* (+ *k* 1)) *k*)
    (defun main ()
      (let ((a (make-array 4 :initial-element 0)))
        (incf (aref a (bump)) 5)
        (+ (* 100 *k*) (* 10 (aref a 1)) (aref a 2)))))
   150)
  ("incf holds a part of its place that the amount changes"
   (let ((a (make-array 4 :initial-element 10)) (i 1))
     (incf (aref a i) (progn (setq i 3) 1))
     (+ (* 10 (- (aref a 1) 10)) (- (aref a 3) 10)))
   10)
  ("incf of a part of a list, by another part of it"
   (let ((xs (list 1 20 3)))
     (incf (car (cdr xs)) (car xs))
     (decf (car (cdr xs)) 2)
     (car (cdr xs)))
   19)
  ("incf of a global array, by what a function gives"
   ((defvar *a* (make-array 4 :initial-element 0))
    (defun four () 4)
    (defun main ()
      (let ((i 2))
        (incf (aref *a* i) (four))
        (incf (aref *a* i) (four))
        (aref *a* 2))))
   8))

(define-run-tests
  ("incf through a variable that borrows, by what it reads through it"
   (let ((zs (list 1 2 3)))
     (let ((xs zs)) (incf (car xs) (+ (car xs) 1)))
     (do ((xs zs (cdr xs))) ((null xs)) (incf (car xs) (* 2 (car xs))))
     (+ (car zs) (second zs) (third zs)))
   24)
  ("incf of a place that the amount writes to"
   (let ((a (make-array 4 :initial-element 1)) (i 1))
     (incf (aref a i) (progn (setf (aref a i) 20) 3))
     (aref a 1))
   23)
  ("incf by an incf of the same variable"
   (let ((k 10)) (incf k (incf k (incf k))) k)
   44)
  ("incf at an index that a closure in the amount changes its copy of"
   ((defun app (f)
      (declare (type (function () (unsigned-byte 8)) f))
      (funcall f))
    (defun main ()
      (let ((k 1) (a (make-array 4 :initial-element 0)))
        (incf (aref a k) (app (lambda () (setq k 3) 5)))
        (aref a 1))))
   5)
  ("incf of a place that functions put in place read and set by a LAMBDA"
   ((defvar *a* (make-array 4 :initial-element 3))
    (defun four () 4)
    (declaim (inline pick (setf pick)))
    (defun pick (f) (aref *a* (funcall f)))
    (defun (setf pick) (v f) (setf (aref *a* (funcall f)) v))
    (defun main ()
      (incf (pick (lambda () 1)))
      (incf (pick (lambda () 1)) (four))
      (aref *a* 1)))
   8)
  ("incf of a place whose reader changes the variable it is given"
   ((defvar *a* (make-array 4 :initial-element 3))
    (defvar *g* 1)
    (defun rd (i) (setq *g* 2) (aref *a* i))
    (defun (setf rd) (v i) (setf (aref *a* i) v))
    (defun main () (incf (rd *g*)) (+ (aref *a* 1) (* 10 (aref *a* 2)))))
   34)
  ("incf by a variable that the place's reader changes"
   ((defvar *a* (make-array 4 :initial-element 3))
    (defvar *g* 1)
    (defun rd (i) (setq *g* 2) (aref *a* i))
    (defun (setf rd) (v i) (setf (aref *a* i) v))
    (defun main () (incf (rd 1) *g*) (decf (rd 2) *g*) (+ (aref *a* 1) (* 10 (aref *a* 2)))))
   14)
  ("incf by a variable that a LAMBDA in the place changes when it is called"
   ((defvar *a* (make-array 4 :initial-element 3))
    (declaim (inline pick (setf pick)))
    (defun pick (f) (aref *a* (funcall f)))
    (defun (setf pick) (v f) (setf (aref *a* (funcall f)) v))
    (defun main ()
      (let ((k 0))
        (incf (pick (lambda () (setq k (+ k 1)) k)) k)
        (+ (aref *a* 0) (* 4 (aref *a* 1)) (* 16 (aref *a* 2)) (* 2 (aref *a* 3))))))
   69)
  ("incf of a place that a function put in place sets in a global list"
   ((defvar *xs* (list 1 2 3))
    (declaim (inline (setf rd)))
    (defun rd (xs) (car xs))
    (defun (setf rd) (v xs) (setf (car xs) v))
    (defun main () (incf (rd *xs*)) (incf (rd *xs*) (second *xs*)) (car *xs*)))
   4)
  ("incf of a place given a list and a function, set by a function put in place"
   ((declaim (inline pk (setf pk)))
    (defun one () 1)
    (defun pk (xs f) (+ (car xs) (funcall f)))
    (defun (setf pk) (v xs f)
      (declare (mutable xs))
      (setf (car xs) (+ v (funcall f))))
    (defun main ()
      (let ((xs (list 1 2 3)) (k 0))
        (incf (pk xs #'one) 1)
        (incf (pk xs (lambda () (setq k (+ k 1)) k)) k)
        (car xs))))
   7)
  ("incf of a place in a global list, by what a function gives"
   ((defvar *xs* (list 1 2 3))
    (declaim (inline (setf rd)))
    (defun one () 1)
    (defun rd (xs) (car xs))
    (defun (setf rd) (v xs) (setf (car xs) v))
    (defun main () (incf (rd *xs*) (one)) (incf (rd *xs*) (rd *xs*)) (car *xs*)))
   4)
  ("incf through a parameter whose type is not written"
   ((defun one () 1)
    (defun bump (ys)
      (declare (mutable ys))
      (let ((xs ys)) (incf (car xs) (one)) 0))
    (defun main () (let ((l (list 2 3))) (bump l) (car l))))
   3))

(define-refusal-tests
  ("incf of a list by an amount that gives its variable another, in a macro"
   ((defmacro reset () '(progn (setq xs (list 9 9)) 1))
    (defun main () (let ((xs (list 1 2 3))) (incf (car xs) (reset)) (car xs))))
   xo-lisp:borrow-conflict)
  ("incf of the first of a list by what is popped off it"
   (let ((xs (list 1 2 3))) (incf (car xs) (pop xs)) (car xs))
   xo-lisp:borrow-conflict)
  ("the same, of a global, popped in a function put in place"
   ((defvar *xs* (list 1 2 3))
    (declaim (inline off))
    (defun off () (pop *xs*))
    (defun main () (incf (car *xs*) (off)) (car *xs*)))
   xo-lisp:borrow-conflict)
  ("incf of a place written with too much shows it as written"
   ((defun one () 1)
    (defun main ()
      (let ((a (make-array 4 :initial-element 1)))
        (incf (aref a (one) (one)) (one)))))
   xo-lisp:malformed-form nil "too many elements")
  ("incf of a place in a global list by a function that gives it another"
   ((defvar *xs* (list 1 2 3))
    (defun swap () (setq *xs* (list 9 9)) 1)
    (defun main () (incf (car *xs*) (swap)) (car *xs*)))
   xo-lisp:borrow-conflict)
  ("incf of what is no place"
   ((defun one () 1)
    (defun main () (incf (one) (one))))
   xo-lisp:malformed-form nil "is not a place that can be set")
  ("incf by what is no number names what was written"
   (let ((xs (list 1 2)) (k 1)) (incf k (cdr xs)) k)
   xo-lisp:type-mismatch))

(define-test "a mistake in what an INCF calls brings no refusal of the INCF"
  (let ((refusals (xo-lisp:check-program
                   '((defvar *xs* (list 1 2 3))
                     (declaim (inline (setf rd)))
                     (defun rd (xs) (car xs))
                     (defun (setf rd) (v xs) (setf (car xs) v))
                     (defun one () (+ 1 nosuch))
                     (defun main () (incf (rd *xs*) (one)) (car *xs*))))))
    (values (and (= 1 (length refusals))
                 (typep (first refusals) 'xo-lisp:unknown-name))
            (format nil "~{~A~^; ~}" refusals))))

;;; --- What a CASE is for is written, not worked out ------------------------

(define-run-tests
  ("the keys of a CASE: one, several, none, and whatever is left"
   ((defun f (k) (case k (1 10) ((2 3) 20) (nil 30) (() 40) (otherwise 50)))
    (defun main () (+ (f 1) (f 2) (f 3) (f 0))))
   100)
  ("a key past what a number of 8 bits holds is never met"
   ((defun f (k) (case k (300 3) (-1 4) (t 1)))
    (defun main () (+ (f 44) (* 10 (f 255)))))
   11)
  ("the same key twice: the first clause is the one"
   ((defun f (k) (case k (1 5) (1 6) (t 7)))
    (defun main () (f 1)))
   5))

(define-refusal-tests
  ("a variable as the key of a CASE"
   ((defun f (k) (let ((j 5)) (case k (j 2) (t 3))))
    (defun main () (f 5)))
   xo-lisp:not-built nil "only a whole number can")
  ("a constant as the key of a CASE"
   ((defconstant up 5)
    (defun f (k) (case k (up 2) (t 3)))
    (defun main () (f 5)))
   xo-lisp:not-built)
  ("a keyword as the key of a CASE"
   ((defun f (k) (case k (1 2) (:otherwise 3)))
    (defun main () (f 5)))
   xo-lisp:not-built nil "begins with T or OTHERWISE itself")
  ("T in a list as the key of a CASE"
   ((defun f (k) (case k (1 2) ((t) 3)))
    (defun main () (f 5)))
   xo-lisp:not-built nil "begins with T alone")
  ("NIL in a list as the key of a CASE"
   ((defun f (k) (case (when (> k 1) k) ((nil) 1) (t 2)))
    (defun main () (f 5)))
   xo-lisp:not-built nil "Test it with IF or COND")
  ("a number that is not whole as the key of a CASE"
   ((defun f (k) (case k (1.0 2) (t 3)))
    (defun main () (f 5)))
   xo-lisp:not-built)
  ("a clause for whatever is left that is not the last"
   ((defun f (k) (case k (t 2) (1 3)))
    (defun main () (f 5)))
   xo-lisp:malformed-form nil "has to be the last one")
  ("OTHERWISE before another clause"
   ((defun f (k) (case k (otherwise 2) (1 3)))
    (defun main () (f 5)))
   xo-lisp:malformed-form)
  ("a clause of a CASE that is no list"
   ((defun f (k) (case k 5 (1 3)))
    (defun main () (f 5)))
   xo-lisp:malformed-form)
  ("keys of a CASE in a list that doesn't end"
   ((defun f (k) (case k ((1 . 2) 3) (t 1)))
    (defun main () (f 5)))
   xo-lisp:malformed-form)
  ("a clause of a COND that is no list, after a clause of T"
   ((defun f (k) (cond ((= k 1) 2) (t 3) 5))
    (defun main () (f 5)))
   xo-lisp:malformed-form nil "A clause of COND is a list")
  ("a clause of a COND that is no list"
   ((defun f (k) (cond 5 (t k)))
    (defun main () (f 5)))
   xo-lisp:malformed-form)
  ("an empty clause of a COND"
   ((defun f (k) (cond (nil k) () (t k)))
    (defun main () (f 5)))
   xo-lisp:malformed-form nil "and NIL is not one")
  ("an empty clause of a CASE"
   ((defun f (k) (case k (1 2) () (t k)))
    (defun main () (f 5)))
   xo-lisp:malformed-form nil "and NIL is not one"))

;;; --- Dividing by nought ----------------------------------------------------

(defun stops-dividing-p (forms dividend)
  "Whether the program FORMS stops itself dividing DIVIDEND by nought."
  (handler-case (progn (run-program forms) (values nil "It ran to its end."))
    (divided-by-nought (stopped)
      (values (eql dividend (stopped-dividend stopped))
              (format nil "It stopped dividing ~D." (stopped-dividend stopped))))))

(defmacro define-division-stop-tests (&body tests)
  "Each of TESTS is (name operator dividend [wide-p]): dividing DIVIDEND by
nought with OPERATOR, as numbers of 16 bits if WIDE-P, stops the program."
  `(progn
     ,@(loop for (name operator dividend wide-p) in tests
             collect `(define-test ,name
                        (stops-dividing-p
                         '((defun f (a b)
                             ,@(and wide-p '((declare (type (unsigned-byte 16) a b))))
                             (,operator a b))
                           (defun main () (f ,dividend 0)))
                         ,dividend)))))

(define-division-stop-tests
  ("FLOOR by nought stops the program"             floor 7)
  ("MOD by nought stops the program"               mod 7)
  ("TRUNCATE by nought stops the program"          truncate 9)
  ("REM by nought stops the program"               rem 9)
  ("nought by nought stops the program"            floor 0)
  ("FLOOR of 16 bits by nought stops the program"  floor 700 t)
  ("MOD of 16 bits by nought stops the program"    mod 700 t)
  ("REM of 16 bits by nought stops the program"    rem 256 t))

(define-run-tests
  ("dividing by a number of 16 bits whose low byte is nought"
   ((defun f (a b) (declare (type (unsigned-byte 16) a b)) (+ (floor a b) (mod a b)))
    (defun main () (f 700 256)))
   190)
  ("dividing by a number of 16 bits whose high byte is nought"
   ((defun f (a b) (declare (type (unsigned-byte 16) a b)) (+ (floor a b) (mod a b)))
    (defun main () (f 700 3)))
   234)
  ("a division that is not come to, by nought"
   ((defun f (a b) (if (= b 0) 99 (floor a b)))
    (defun main () (f 7 0)))
   99))

(define-test "dividing by nought, written, stops the program"
  (stops-dividing-p '((defun f (a) (floor a 0)) (defun main () (f 3))) 3))

(define-test "the remainder by a variable known to be nought stops the program"
  (stops-dividing-p '((defun f (a) (let ((z 0)) (mod a z))) (defun main () (f 3))) 3))

(define-test "dividing a number of 16 bits by nought, written, stops the program"
  (stops-dividing-p '((defun f (a) (declare (type (unsigned-byte 16) a)) (rem a 0))
                      (defun main () (f 700)))
                    700))

(define-run-tests
  ("a division by nought, written, behind a test known only as the program runs"
   ((defun f (a) (if (> a 250) (floor a 0) 5))
    (defun main () (f 200)))
   5))

(define-test "a division by nought whose value is not wanted stops the program"
  (stops-dividing-p '((defun f (a b) (floor a b) 5) (defun main () (f 200 0))) 200))

(define-run-tests
  ("a division by nought in a branch that NOT of what is known leaves out"
   ((defun f (a) (let ((z 0)) (if (not (= z 0)) (mod a z) 9)))
    (defun main () (f 7)))
   9)
  ("NOT of what is known is known"
   ((defun main () (let ((z 3)) (if (not (not (= z 3))) 1 2))))
   1))

(define-test "dividing by nought, written, where the value is not wanted, stops the program"
  (stops-dividing-p '((defun f (a) (floor a 0) 5) (defun main () (f 3))) 3))


;;; --- A number that no type holds --------------------------------------------

(define-run-tests
  ("the largest number and the least that can be written"
   ((defun f (a b) (declare (type (unsigned-byte 16) a) (type (signed-byte 16) b))
      (if (and (= a 65535) (= b -32768)) 1 2))
    (defun main () (f 65535 -32768)))
   1))

(define-refusal-tests
  ("a number more than 16 bits hold, compared"
   ((defun f (k) (if (= k 65541) 7 1))
    (defun main () (f 5)))
   xo-lisp:type-mismatch nil "the numbers go from -32768 to 65535")
  ("a number one more than 16 bits hold"
   ((defun main () 65536))
   xo-lisp:type-mismatch nil "65536 is more than a number can be")
  ("a number less than 16 bits with a sign hold"
   ((defun main () -32769))
   xo-lisp:type-mismatch nil "-32769 is less than a number can be")
  ("a number too big as the first value of a variable"
   ((defun main () (let ((x 70000)) x)))
   xo-lisp:type-mismatch)
  ("a number too big in a quoted list"
   ((defun main () (let ((l '(1 70000))) (car (cdr l)))))
   xo-lisp:type-mismatch)
  ("a number too big as a global variable's value"
   ((defvar *x* 70000) (defun main () *x*))
   xo-lisp:type-mismatch)
  ("a number too big as the key of a CASE"
   ((defun f (k) (case k (65536 7) (t 1)))
    (defun main () (f 0)))
   xo-lisp:type-mismatch))

(define-refusal-tests
  ("a constant too big"
   ((defconstant big (* 7 10000))
    (defun main () 1))
   xo-lisp:type-mismatch nil "70000 is more than a number can be"))

(define-test "a division by nought written before an index outside is what stops the program"
  (stops-dividing-p '((defun k (x l) (declare (type (unsigned-byte 8) x)) (+ x (car l)))
                      (defun f (p z i)
                        (let ((a (make-array 3 :initial-element 1)))
                          (k (floor p z) (list (aref a i) 2))))
                      (defun main () (f 9 0 7)))
                    9))


(define-refusal-tests
  ("a variable given a number less than nought and one past 32767"
   ((defun main () (let ((x -5)) (setq x 40000) (if (> x 0) 1 2))))
   xo-lisp:type-mismatch nil "No type of number holds both -5 and 40000")
  ("a quoted list of a number less than nought and one past 32767"
   ((defun main () (let ((l '(40000 -1))) (if (> (car l) 0) 1 2))))
   xo-lisp:type-mismatch)
  ("an IF that gives a number less than nought or one past 32767"
   ((defun f (c) (if c 40000 -1))
    (defun main () (if (> (f t) 0) 1 2)))
   xo-lisp:type-mismatch)
  ("a number past 32767 compared with a variable that is less than nought"
   ((defun main () (let ((y -5)) (if (> 40000 y) 1 2))))
   xo-lisp:type-mismatch))

(define-run-tests
  ("a number less than nought and one past 127 in one variable"
   ((defun main () (let ((x -5)) (setq x 200) (if (> x 0) 1 2))))
   1)
  ("the least number with a sign and the most, in one variable"
   ((defun main () (let ((x -32768)) (setq x 32767) (if (> x 0) 1 2))))
   1))

(define-refusal-tests
  ("a number past 32767 and one worked out to be past 65535, in one place"
   ((defun f (c) (if c 40000 (* 300 300)))
    (defun main () (if (> (f t) 0) 1 2)))
   xo-lisp:type-mismatch nil "No type of number holds both 40000 and 90000"))

;;; --- A number too big for its type ------------------------------------------

;;; Arithmetic gives what Common Lisp gives, or stops the program: it does
;;; not wrap unless a LOGAND or an LDB keeps only the low bits of it.

(defun outcome (forms)
  "What the program FORMS gives, or :STOPS if it stops itself for a number
that its type does not hold."
  (handler-case (values (run-program forms))
    (number-too-big () :stops)))

(defparameter *number-types*
  ;; what Common Lisp calls it, the least, the greatest, numbers to try
  '(((unsigned-byte 8) 0 255 (0 1 2 16 127 128 200 255))
    ((signed-byte 8) -128 127 (-128 -127 -64 -1 0 1 2 64 127))
    ((unsigned-byte 16) 0 65535 (0 1 2 255 256 300 32768 65535))
    ((signed-byte 16) -32768 32767 (-32768 -32767 -300 -1 0 1 2 181 32767))))

(defun arithmetic-mistakes (operator)
  "The cases in which OPERATOR, of two numbers of each type, gives neither
what Common Lisp gives nor, where the type does not hold that, a stop."
  (loop for (type least greatest numbers) in *number-types*
        append (loop for a in numbers
                     append (loop for b in numbers
                                  for right = (funcall operator a b)
                                  for expected = (if (<= least right greatest) right :stops)
                                  for got = (let ((*test* nil))
                                              (outcome `((defun f (a b)
                                                           (declare (type ,type a b))
                                                           (,operator a b))
                                                         (defun main () (f ,a ,b)))))
                                  unless (eql got expected)
                                    collect (list type a b got expected)))))

(defmacro define-arithmetic-tests (&body tests)
  "Each of TESTS is (name operator)."
  `(progn
     ,@(loop for (name operator) in tests
             collect `(define-test ,name
                        (let ((mistakes (arithmetic-mistakes ',operator)))
                          (values (null mistakes)
                                  (format nil "~D wrong, the first ~S."
                                          (length mistakes) (first mistakes))))))))

(define-arithmetic-tests
  ("a sum is Common Lisp's, or the program stops"        +)
  ("a difference is Common Lisp's, or the program stops" -)
  ("a product is Common Lisp's, or the program stops"    *))

(define-test "a shift up is Common Lisp's, or the program stops"
  (let ((mistakes
          (loop for (type least greatest numbers) in *number-types*
                append (loop for a in numbers
                             append (loop for by in '(1 2 7 8 9 15 16)
                                          for right = (ash a by)
                                          for expected = (if (<= least right greatest) right :stops)
                                          for got = (let ((*test* nil))
                                                      (outcome `((defun f (a)
                                                                   (declare (type ,type a))
                                                                   (ash a ,by))
                                                                 (defun main () (f ,a)))))
                                          unless (eql got expected)
                                            collect (list type a by got expected))))))
    (values (null mistakes)
            (format nil "~D wrong, the first ~S." (length mistakes) (first mistakes)))))

(define-test "arithmetic kept to its low bits wraps, as Common Lisp's does"
  (let ((mistakes
          (loop for (type mask numbers) in '(((unsigned-byte 8) 255 (0 1 16 128 200 255))
                                             ((unsigned-byte 8) 15 (0 1 16 128 200 255))
                                             ((unsigned-byte 16) 65535 (0 1 256 300 32768 65535))
                                             ((unsigned-byte 16) 255 (0 1 256 300 32768 65535)))
                append (loop for a in numbers
                             append (loop for b in numbers
                                          append (loop for form in `((logand (+ a b) ,mask)
                                                                     (logand (- a b) ,mask)
                                                                     (logand (* a b) ,mask)
                                                                     (logand ,mask (+ a (* b 3)))
                                                                     (logand (- (* a b) (+ a b)) ,mask)
                                                                     (logand (ash (+ a b) 3) ,mask)
                                                                     (ldb (byte ,(integer-length mask) 0)
                                                                          (+ (* a a) b)))
                                                       for right = (funcall (compile nil `(lambda (a b) ,form)) a b)
                                                       for got = (let ((*test* nil))
                                                                   (outcome `((defun f (a b)
                                                                                (declare (type ,type a b))
                                                                                ,form)
                                                                              (defun main () (f ,a ,b)))))
                                                       unless (eql got right)
                                                         collect (list type form a b got right)))))))
    (values (null mistakes)
            (format nil "~D wrong, the first ~S." (length mistakes) (first mistakes)))))

(define-run-tests
  ("LDB takes bits from the middle of a number"
   ((defun f (n) (declare (type (unsigned-byte 16) n)) (ldb (byte 4 8) n))
    (defun main () (f #xABCD)))
   #xB)
  ("a number worked out ahead comes back within its type"
   (let ((x 5)) (+ 12 (- x)))
   7)
  ("one more in a loop, short of too many"
   (let ((n 0)) (dotimes (i 255) (incf n)) n)
   255)
  ("one fewer, down to nought"
   (let ((n 3)) (dotimes (i 3) (decf n)) n)
   0)
  ("a known number cut down by COERCE is the cut number in a comparison"
   (let ((x 513)) (if (< (coerce x '(unsigned-byte 8)) 100) 1 2))
   1)
  ("a known number cut down by COERCE is the cut number in a shift"
   (let ((x 513)) (ash (coerce x '(unsigned-byte 8)) -2))
   0)
  ("a known number cut down by COERCE, and made wide again"
   (let ((x 513)) (coerce (coerce x '(unsigned-byte 8)) '(unsigned-byte 16)))
   1)
  ("a known number given a sign by COERCE is below nought"
   (let ((x 200)) (if (< (coerce x '(signed-byte 8)) 0) 1 2))
   1)
  ("a masked sum that is not wanted does not stop the program"
   ((defun f (a b) (logand (+ a b) 255) 5) (defun main () (f 200 100)))
   5)
  ("a masked sum that is not wanted, after what is given back"
   ((defun f (a b) (prog1 a (logand (+ a b) 255))) (defun main () (f 200 100)))
   200)
  ("a masked sum that is not wanted still calls what it is made of"
   ((defvar *n* 0)
    (defun g (x) (incf *n*) x)
    (defun f (a b) (logand (+ (g a) (* (g b) (g b))) 255) *n*)
    (defun main () (f 200 100)))
   3))

(defmacro define-too-big-tests (&body tests)
  "Each of TESTS is (name program): it stops for a number too big."
  `(progn
     ,@(loop for (name program) in tests
             collect `(define-test ,name
                        (eq :stops (outcome ',(if (and (consp program) (consp (first program))
                                                       (member (first (first program))
                                                               '(defun defvar)))
                                                  program
                                                  `((defun main () ,program)))))))))

(define-too-big-tests
  ("one more than a byte holds stops the program"
   (let ((n 0)) (dotimes (i 255) (incf n)) (incf n) n))
  ("one fewer than nought stops the program"
   (let ((n 1)) (decf n) (decf n) n))
  ("ten more, past a byte, stops the program"
   ((defun f (n) (incf n 10) n) (defun main () (f 250))))
  ("ten fewer, past nought, stops the program"
   ((defun f (n) (decf n 10) n) (defun main () (f 3))))
  ("a sum that is thrown away still stops the program"
   ((defun f (a b) (+ a b) 5) (defun main () (f 200 100))))
  ("a sum past its type in a global stops the program"
   ((defvar *n* 250) (defun main () (incf *n* 10) *n*)))
  ("a sum of numbers known ahead, past 16 bits, stops the program"
   ((defun main () (let ((x 65535)) (+ x 6)))))
  ("a part of a sum that is below nought stops the program"
   ((defun f (x) (+ 12 (- x))) (defun main () (f 5))))
  ("a sum under a LOGAND with a number that is not known still stops"
   ((defun f (a b m) (logand (+ a b) m)) (defun main () (f 200 100 255))))
  ("a sum under a LOGAND, but used first, stops the program"
   ((defun f (a b) (logand (let ((y (+ a b))) (if (< y 5) 1 y)) 255))
    (defun main () (f 200 100)))))

(define-refusal-tests
  ("LDB with bits that are not written as BYTE"
   ((defun main () (ldb 3 5)))
   xo-lisp:malformed-form nil "LDB takes its bits as (byte size position)"))
