;;;; Tests of XO-Lisp. Every one compiles a program; most then run it on
;;;; the machine, which needs no window, and check what it leaves.
;;;;
;;;; A test is a line of a table, and a macro makes the tests from it.
(defpackage #:xo-lisp/tests
  (:use #:cl)
  (:import-from #:xo-lisp #:move #:asm #:owned #:mutable)
  (:export #:run-tests))
(in-package #:xo-lisp/tests)

(defvar *failures* 0)
(defvar *checks* 0)
(defvar *tests* '() "Functions of no arguments, last first.")

(defun report (name ok &optional detail)
  (incf *checks*)
  (unless ok (incf *failures*))
  (format t "~:[FAIL~;  ok~] ~A~@[~%       ~A~]~%" ok name (and (not ok) detail)))

(defparameter *most-instructions* 2000000
  "A program that runs longer than this has gone wrong.")

(defun run-program (forms &key keys)
  "Compile FORMS and run them until the program ends. Gives back what MAIN
returned, and the machine."
  (let* ((compiled (xo-lisp:compile-program forms))
         (machine (chip8:make-machine :platform :xo-chip)))
    (chip8:load-rom machine (xo-lisp:compiled-bytes compiled))
    (dolist (key keys) (chip8:set-key machine key t))
    (loop repeat *most-instructions*
          until (chip8:machine-fault machine)
          do (chip8:step-machine machine))
    (let ((fault (chip8:machine-fault machine)))
      (cond ((null fault) (error "The program was still running after ~D instructions."
                                 *most-instructions*))
            ((not (search "The program ended" fault))
             (error "The machine stopped: ~A" fault))))
    (let* ((v (chip8:machine-v machine))
           (type (xo-lisp::compiled-result compiled)))
      (values (case type
                ((:u8 :boolean) (aref v 0))
                (:s8 (let ((n (aref v 0))) (if (> n 127) (- n 256) n)))
                (:u16 (+ (* 256 (aref v 0)) (aref v 1)))
                (:s16 (let ((n (+ (* 256 (aref v 0)) (aref v 1))))
                        (if (> n 32767) (- n 65536) n)))
                (:void nil)
                (t (+ (* 256 (aref v 0)) (aref v 1))))
              machine))))

(defun as-program (program)
  "PROGRAM is either a list of definitions, or one form to be MAIN's body."
  (if (and (consp program) (consp (first program))
           (member (symbol-name (first (first program)))
                   '("DEFUN" "DEFVAR" "DEFPARAMETER" "DEFCONSTANT" "DEFMACRO"
                     "DECLAIM" "DEFSTRUCT" "DEFSPRITE" "DEFTYPE" "DEFSOUND" "DEFFONT")
                   :test #'string=))
      program
      `((defun main () ,program))))

(defmacro define-run-tests (&body tests)
  "Each of TESTS is (name program expected): the program is compiled and
run, and what MAIN returns is compared with EXPECTED. PROGRAM is one form,
or a list of definitions with a MAIN among them."
  `(progn
     ,@(loop for (name program expected) in tests
             collect `(push (lambda ()
                              (handler-case
                                  (let ((value (run-program (as-program ',program))))
                                    (report ,name (eql value ,expected)
                                            (format nil "It gave ~S, and ~S was expected."
                                                    value ,expected)))
                                (error (condition)
                                  (report ,name nil (princ-to-string condition)))))
                            *tests*))))

(defmacro define-refusal-tests (&body tests)
  "Each of TESTS is (name program class [about]): the program must be
refused with a condition of CLASS, and, if ABOUT is given, one that is
about that."
  `(progn
     ,@(loop for (name program class about) in tests
             collect `(push (lambda ()
                              (handler-case
                                  (progn
                                    (xo-lisp:compile-program (as-program ',program))
                                    (report ,name nil "It was compiled."))
                                (xo-lisp:xo-lisp-error (condition)
                                  (report ,name
                                          (and (typep condition ',class)
                                               ,(if about
                                                    `(string= (princ-to-string ',about)
                                                              (princ-to-string
                                                               (xo-lisp:refusal-about condition)))
                                                    t))
                                          (format nil "It was refused with ~S: ~A"
                                                  (type-of condition) condition)))
                                (error (condition)
                                  (report ,name nil
                                          (format nil "The compiler broke: ~A" condition)))))
                            *tests*))))

(define-run-tests
  ("a number is itself"                 42                                42)
  ("a sum"                              (+ 1 2)                           3)
  ("a sum of bytes wraps"               (let ((x 250)) (+ x 10))          4)
  ("a sum that is known carries"        (+ 250 10)                        260)
  ("a difference"                       (let ((x 10)) (- x 3))            7)
  ("a difference below nought wraps"    (let ((x 3)) (- x 10))            249)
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
  ("a 16-bit sum wraps"                 (let ((x 65535)) (+ x 2))         1)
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
  ("an optional parameter with no value is nought"
   ((defun f (a &optional b) (+ a b))
    (defun main () (f 5)))
   5)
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

(define-refusal-tests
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
   ((defun f1 () 1) (defun f2 () (+ 1 (f1))) (defun f3 () (+ 1 (f2)))
    (defun f4 () (+ 1 (f3))) (defun f5 () (+ 1 (f4))) (defun f6 () (+ 1 (f5)))
    (defun f7 () (+ 1 (f6))) (defun f8 () (+ 1 (f7))) (defun f9 () (+ 1 (f8)))
    (defun f10 () (+ 1 (f9))) (defun f11 () (+ 1 (f10))) (defun f12 () (+ 1 (f11)))
    (defun f13 () (+ 1 (f12))) (defun f14 () (+ 1 (f13))) (defun f15 () (+ 1 (f14)))
    (defun f16 () (+ 1 (f15))) (defun f17 () (+ 1 (f16)))
    (defun main () (f17)))
   xo-lisp:calls-too-deep))

(define-run-tests
  ("calls sixteen deep are taken"
   ((defun f1 () 1) (defun f2 () (+ 1 (f1))) (defun f3 () (+ 1 (f2)))
    (defun f4 () (+ 1 (f3))) (defun f5 () (+ 1 (f4))) (defun f6 () (+ 1 (f5)))
    (defun f7 () (+ 1 (f6))) (defun f8 () (+ 1 (f7))) (defun f9 () (+ 1 (f8)))
    (defun f10 () (+ 1 (f9))) (defun f11 () (+ 1 (f10))) (defun f12 () (+ 1 (f11)))
    (defun f13 () (+ 1 (f12))) (defun f14 () (+ 1 (f13))) (defun f15 () (+ 1 (f14)))
    (defun main () (f15)))
   15))

(defun run-tests ()
  (setf *failures* 0 *checks* 0)
  (mapc #'funcall (reverse *tests*))
  (format t "~D checks of XO-Lisp, ~D failed.~%" *checks* *failures*)
  (when (plusp *failures*)
    (error "~D test~:P of XO-Lisp failed." *failures*)))
