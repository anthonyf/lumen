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

(define-condition out-of-memory (error) ()
  (:report "The program ran out of memory."))

(defun label-address (compiled name)
  (cdr (assoc name (xo-lisp:compiled-labels compiled) :test #'string-equal)))

(defun heap-used (compiled machine)
  "How many bytes of the heap have been taken from the pointer that moves
up, or 0 if the program has no heap."
  (let ((top (label-address compiled "%HEAP-TOP"))
        (memory (chip8:machine-memory machine)))
    (if top
        (- (+ (* 256 (aref memory top)) (aref memory (+ top 1)))
           (label-address compiled "%HEAP-START"))
        0)))

(defvar *compiled* nil "The program that was run last.")
(defvar *compile-main* "MAIN" "The function a test's program begins in.")

(defun score-address ()
  "Where the program that was run last keeps the variable *SCORE*."
  (cdr (assoc "*SCORE*" (xo-lisp:compiled-variables *compiled*)
              :key #'symbol-name :test #'string=)))

(defun run-program (forms &key keys)
  "Compile FORMS and run them until the program ends. Gives back what MAIN
returned, and the machine."
  (let* ((compiled (xo-lisp:compile-program forms :main *compile-main*))
         (machine (chip8:make-machine :platform :xo-chip))
         (halted (label-address compiled "%HALTED")))
    (setf *compiled* compiled)
    (chip8:load-rom machine (xo-lisp:compiled-bytes compiled))
    (dolist (key keys) (chip8:set-key machine key t))
    (loop for count from 1 to *most-instructions*
          until (chip8:machine-fault machine)
          do (chip8:step-machine machine)
             ;; The timers count down as they would at 1800 instructions a
             ;; second.
             (when (zerop (mod count 30)) (chip8:tick-timers machine))
             (when (eql halted (chip8:machine-pc machine))
               (error 'out-of-memory)))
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
     ,@(loop for (name program expected . options) in tests
             collect `(push (lambda ()
                              (handler-case
                                  (let ((value (run-program (as-program ',program)
                                                            ,@options)))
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

(defmacro define-heap-tests (&body tests)
  "Each of TESTS is (name program expected bytes): as DEFINE-RUN-TESTS, and
then the heap must have grown to BYTES and no more, which shows that what
was freed was used again."
  `(progn
     ,@(loop for (name program expected bytes) in tests
             collect `(push (lambda ()
                              (handler-case
                                  (multiple-value-bind (value machine)
                                      (run-program (as-program ',program))
                                    (let ((used (heap-used *compiled* machine)))
                                      (report ,name
                                              (and (eql value ,expected) (eql used ,bytes))
                                              (format nil "It gave ~S and took ~D bytes of heap; ~S and ~D were expected."
                                                      value used ,expected ,bytes))))
                                (error (condition)
                                  (report ,name nil (princ-to-string condition)))))
                            *tests*))))

(define-heap-tests
  ("a cons and its car"                 (let ((xs (cons 7 nil))) (car xs))  7 4)
  ("a list and its second"              (let ((xs (list 1 2 3))) (second xs)) 2 12)
  ("the third of a list"                (let ((xs (list 1 2 3))) (third xs)) 3 12)
  ("a list of 16-bit numbers"           (let ((xs (list 1000 2000))) (+ (first xs) (second xs))) 3000 8)
  ("the cdr of the last cell is nil"    (let ((xs (list 1))) (if (cdr xs) 1 0)) 0 4)
  ("the car of nil is nought"           (let ((xs (list 1))) (car (cdr xs))) 0 4)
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
         (incf total (car xs))))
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
  ("pop on an empty list gives nought"
   (let ((xs (list 5)))
     (pop xs)
     (pop xs))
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

(push (lambda ()
        (handler-case
            (progn (run-program '((defvar *all* nil)
                                  (defun main ()
                                    (loop (push 1 *all*)))))
                   (report "a program that takes memory for ever is stopped" nil
                           "It ended."))
          (out-of-memory () (report "a program that takes memory for ever is stopped" t))
          (error (condition)
            (report "a program that takes memory for ever is stopped" nil
                    (princ-to-string condition)))))
      *tests*)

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

(defmacro define-screen-tests (&body tests)
  "Each of TESTS is (name program row ...): the program is run, and the top
left of the screen must show the rows, with nothing lit anywhere else. A row
is drawn as the machine's SCREEN-ROWS draws it: . # o and @."
  `(progn
     ,@(loop for (name program . rows) in tests
             collect `(push (lambda ()
                              (handler-case
                                  (multiple-value-bind (value machine)
                                      (run-program (as-program ',program))
                                    (declare (ignore value))
                                    (let* ((screen (chip8:screen-rows machine))
                                           (lit (lambda (rows)
                                                  (loop for row in rows
                                                        sum (count #\. row :test #'char/=)))))
                                      (report ,name
                                              (and (loop for row in ',rows
                                                         for shown in screen
                                                         always (string= row shown :end2 (length row)))
                                                   (= (funcall lit ',rows) (funcall lit screen)))
                                              (format nil "The screen shows~%~{       ~A~%~}"
                                                      (mapcar (lambda (row) (subseq row 0 24))
                                                              (subseq screen 0 ,(+ 2 (length rows))))))))
                                (error (condition)
                                  (report ,name nil (princ-to-string condition)))))
                            *tests*))))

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

(define-heap-tests
  ("a structure and its fields"
   ((defstruct player
      (x 0 :type (unsigned-byte 8))
      (y 0 :type (unsigned-byte 8))
      (score 0 :type (unsigned-byte 16)))
    (defun main ()
      (let ((p (make-player :x 10 :score 500)))
        (+ (player-score p) (coerce (+ (player-x p) (player-y p)) '(unsigned-byte 16))))))
   510 4)
  ("setf and incf of a field"
   ((defstruct player
      (x 0 :type (unsigned-byte 8))
      (score 0 :type (unsigned-byte 16)))
    (defun main ()
      (let ((p (make-player)))
        (setf (player-x p) 20)
        (incf (player-score p) 300)
        (incf (player-score p) 300)
        (+ (player-score p) (coerce (player-x p) '(unsigned-byte 16))))))
   620 3)
  ("a structure is freed, and its block used again"
   ((defstruct point (x 0 :type (unsigned-byte 8)) (y 0 :type (unsigned-byte 8)))
    (defun main ()
      (let ((total 0))
        (dotimes (i 20)
          (let ((p (make-point :x i :y 1)))
            (incf total (point-y p))))
        total)))
   20 2)
  ("a structure owns the list in its field"
   ((defstruct bag
      (count 0 :type (unsigned-byte 8))
      (items nil :type (list (unsigned-byte 8))))
    (defun main ()
      (let ((total 0))
        (dotimes (i 10)
          (let ((b (make-bag :count 2 :items (list 1 2))))
            (incf total (second (bag-items b)))))
        total)))
   20 11)
  ("setting a field that owns something frees what was there"
   ((defstruct bag (items nil :type (list (unsigned-byte 8))))
    (defun main ()
      (let ((b (make-bag :items (list 1 2))))
        (dotimes (i 10)
          (setf (bag-items b) (list i i)))
        (car (bag-items b)))))
   9 18)
  ("a function is lent a structure to change"
   ((defstruct point (x 0 :type (unsigned-byte 8)) (y 0 :type (unsigned-byte 8)))
    (defun step-right (p) (declare (mutable p)) (incf (point-x p)))
    (defun main ()
      (let ((p (make-point :x 5)))
        (step-right p)
        (step-right p)
        (point-x p))))
   7 2)
  ("a list of structures"
   ((defstruct point (x 0 :type (unsigned-byte 8)) (y 0 :type (unsigned-byte 8)))
    (defun main ()
      (let ((total 0))
        (dotimes (i 5)
          (let ((ps (list (make-point :x 1) (make-point :x 2) (make-point :x 3))))
            (dolist (p ps) (incf total (point-x p)))))
        total)))
   30 18)
  ("an array of bytes"
   (let ((a (make-array 10)))
     (dotimes (i 10) (setf (aref a i) (* i 2)))
     (+ (aref a 3) (aref a 9)))
   24 10)
  ("an array starts with what it is told to"
   (let ((a (make-array 8 :initial-element 7)))
     (+ (aref a 0) (aref a 7)))
   14 8)
  ("an array of 16-bit numbers"
   (let ((a (make-array 4 :initial-element 1000)))
     (setf (aref a 2) 3000)
     (+ (aref a 2) (aref a 3)))
   4000 8)
  ("an array is freed, and its block used again"
   (let ((total 0))
     (dotimes (i 10)
       (let ((a (make-array 16 :initial-element 1)))
         (incf total (aref a 15))))
     total)
   10 16)
  ("an array of more than 255 elements"
   (let ((a (make-array 600)) (i 0))
     (declare (type (unsigned-byte 16) i))
     (loop (when (= i 600) (return))
           (setf (aref a i) 1)
           (incf i))
     (+ (aref a 0) (aref a 599) (aref a 300)))
   3 600)
  ("a global array"
   ((defvar *cells* (make-array 8))
    (defun fill-cells () (dotimes (i 8) (setf (aref *cells* i) i)))
    (defun main () (fill-cells) (+ (aref *cells* 7) (array-length *cells*))))
   15 8)
  ("a function is lent an array to change"
   ((defun zero (a) (declare (mutable a) (type (array (unsigned-byte 8) (4)) a))
      (dotimes (i 4) (setf (aref a i) 0)))
    (defun main ()
      (let ((a (make-array 4 :initial-element 9)))
        (zero a)
        (+ 1 (aref a 2)))))
   1 4))

(define-run-tests
  ("asm leaves its value in V0"         (the (unsigned-byte 8) (asm (ld v0 42))) 42)
  ("asm reads a variable by its name"   (let ((x 5)) (the (unsigned-byte 8) (asm (ld v0 x) (add v0 x)))) 10)
  ("asm changes a variable"             (let ((x 5)) (asm (add x 3)) x) 8)
  ("asm takes a form that comes to a number" (the (unsigned-byte 8) (asm (ld v0 (+ 40 2)))) 42)
  ("asm has labels of its own"
   (let ((n 5))
     (the (unsigned-byte 8)
          (asm (ld v0 0) again (add v0 2) (add n 255) (se n 0) (jp again))))
   10)
  ("a key that is down"                 (if (key-down-p 5) 1 0) 1 :keys '(5))
  ("a key that is up"                   (if (key-down-p 6) 1 0) 0 :keys '(5))
  ("the key is worked out as the program runs"
   (let ((n 0)) (dotimes (key 16) (when (key-down-p key) (incf n key))) n)
   12 :keys '(5 7))
  ("the delay timer counts down"
   (progn (setf (delay-timer) 10)
          (loop (when (< (delay-timer) 5) (return (delay-timer)))))
   4)
  ("wait waits"
   (progn (wait 3) (delay-timer))
   0)
  ("random of a power of two is under it"
   (let ((most 0))
     (dotimes (i 100) (let ((r (random 8))) (when (> r most) (setq most r))))
     (if (< most 8) 1 0))
   1)
  ("random of any other number is under it too"
   (let ((most 0))
     (dotimes (i 100) (let ((r (random 6))) (when (> r most) (setq most r))))
     (if (< most 6) 1 0))
   1)
  ("draw says whether it hit something"
   ((defsprite dot "#.......")
    (defun main () (+ (if (draw dot 0 0) 1 0) (if (draw dot 0 0) 2 0))))
   2)
  ("the rows of a sprite are known when the program is compiled"
   ((defsprite ball "..####.." ".######." "..####..")
    (defun main () (+ (sprite-rows ball) (sprite-planes ball))))
   4)
  ("a function takes its sprite's kind from what it is called with"
   ((defsprite ball "..####.." ".######." "..####..")
    (defun rows (sprite) (sprite-rows sprite))
    (defun main () (rows ball)))
   3)
  ("exit ends the program at once"
   (progn (exit) 5)
   0))

(define-screen-tests
  ("a sprite is drawn"
   ((defsprite ball
      "..####.."
      ".######."
      "########"
      ".######."
      "..####..")
    (defun main () (clear-screen) (draw ball 0 0) 0))
   "..####.."
   ".######."
   "########"
   ".######."
   "..####..")
  ("a sprite is drawn where it is told"
   ((defsprite dot "##......" "##......")
    (defun main () (let ((x 2)) (draw dot (+ x 1) 1) 0)))
   "........"
   "...##..."
   "...##...")
  ("a sprite of two planes"
   ((defsprite flag
      "113322.."
      "113322..")
    (defun main () (draw flag 0 0) 0))
   "##@@oo.."
   "##@@oo..")
  ("a sprite passed to a function"
   ((defsprite dot "#.......")
    (defun twice (sprite x) (draw sprite x 0) (draw sprite (+ x 2) 0))
    (defun main () (twice dot 1) 0))
   ".#.#....")
  ("a pixel"
   (progn (draw-pixel 3 2) 0)
   "........"
   "........"
   "...#....")
  ("a digit from the machine's font"
   (progn (draw-digit 1 0 0) 0)
   "..#....."
   ".##....."
   "..#....."
   "..#....."
   ".###....")
  ("clearing the screen"
   ((defsprite dot "#.......")
    (defun main () (draw dot 5 5) (clear-screen) (draw dot 0 0) 0))
   "#.......")
  ("draw-on draws a sprite of one colour in the second plane"
   ((defsprite dot "##......")
    (defun main () (draw-on 2 dot 0 0) (draw dot 0 1) 0))
   "oo......"
   "##......")
  ("a sprite moved by a loop"
   ((defsprite dot "#.......")
    (defun main () (dotimes (i 4) (draw dot (* i 2) i)) 0))
   "#......."
   "..#....."
   "....#..."
   "......#."))

(define-refusal-tests
  ("a sprite of the wrong shape"
   ((defsprite bad "####")
    (defun main () 0))
   xo-lisp:malformed-form)
  ("a sprite drawn with a character it can't have"
   ((defsprite bad "..xx....")
    (defun main () 0))
   xo-lisp:malformed-form)
  ("random of a number not known"
   (let ((n 5)) (setq n 6) (random n))
   xo-lisp:not-constant)
  ("a field that the structure doesn't have"
   ((defstruct point (x 0 :type (unsigned-byte 8)))
    (defun main () (let ((p (make-point :z 1))) (point-x p))))
   xo-lisp:malformed-form)
  ("a field with no type"
   ((defstruct point (x 0))
    (defun main () 0))
   xo-lisp:malformed-form)
  ("a field given a value of the wrong type"
   ((defstruct point (x 0 :type (unsigned-byte 8)))
    (defun main () (let ((p (make-point :x 1000))) (point-x p))))
   xo-lisp:type-mismatch)
  ("a structure changed through a borrow that only reads"
   ((defstruct point (x 0 :type (unsigned-byte 8)))
    (defun reset (p) (setf (point-x p) 0))
    (defun main () (let ((p (make-point))) (reset p) (point-x p))))
   xo-lisp:borrow-conflict p)
  ("an array whose size is worked out as the program runs"
   (let ((n 5)) (setq n 6) (let ((a (make-array n))) (aref a 0)))
   xo-lisp:not-constant)
  ("an array of more elements than there can be"
   (let ((a (make-array 40000))) (aref a 0))
   xo-lisp:too-many)
  ("an instruction the assembler doesn't have"
   (progn (asm (frob v0)) 0)
   xo-lisp:bad-assembly))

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
   xo-lisp:malformed-form)
  ("a function called that is only a variable"
   ((defun apply-it (f x) (funcall f x))
    (defun main () (apply-it 1 2)))
   xo-lisp:malformed-form)
  ("nreverse given a list without move"
   (let ((xs (list 1 2 3))) (let ((ys (nreverse xs))) (first ys)))
   xo-lisp:move-missing xs))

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

;;; --- A whole program ----------------------------------------------------

(defun example-with (name &rest more)
  "The forms of the example called NAME, and those written in MORE after."
  (append (xo-lisp:read-program
           (asdf:system-relative-pathname "chip8" (format nil "examples/~A.lisp" name)))
          (let ((*package* (find-package '#:xo-lisp-user)))
            (mapcar #'read-from-string more))))

(push (lambda ()
        (let ((name "Snake is played for sixty turns, and all of it is still on the screen"))
          (handler-case
              (multiple-value-bind (value machine)
                  (let ((*compile-main* "TEST-MAIN"))
                    (run-program
                     (example-with
                      "snake"
                      "(defun count-segments ()
                         (let ((n 0)) (dolist (each *snake*) (incf n)) n))"
                      ;; With no key down it goes to the right for ever, round
                      ;; the screen, and eats whatever food is in its row.
                      "(defun test-main ()
                         (start)
                         (dotimes (i 60) (turn))
                         (if *alive* (- (count-segments) *score*) 99))")))
                (let ((lit (loop for row in (chip8:screen-rows machine)
                                 sum (count #\# row)))
                      (segments (+ value (aref (chip8:machine-memory machine)
                                               (score-address)))))
                  ;; Each segment is a square of 16 pixels, and so is the food.
                  (report name (and (eql value 3) (= lit (* 16 (+ segments 1))))
                          (format nil "~S segments more than the score, ~D segments and ~D pixels lit."
                                  value segments lit))))
            (error (condition) (report name nil (princ-to-string condition))))))
      *tests*)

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
    (defun main () (let ((x 20)) (let ((r (sub3 (g x) x (g 2)))) r))))
   254)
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

(define-screen-tests
  ("scrolling down"
   (progn (draw-pixel 0 0) (scroll-down 2) 0)
   "........"
   "........"
   "#......."))

(define-refusal-tests
  ("coerce with no type"                (coerce 1) xo-lisp:malformed-form)
  ("quote with nothing"                 (quote) xo-lisp:malformed-form)
  ("make-array with no size"            (make-array) xo-lisp:malformed-form)
  ("make-array with a name it hasn't"   (let ((a (make-array 4 :foo 1))) (aref a 0)) xo-lisp:malformed-form)
  ("move of two things"                 (let ((x 1)) (move x x)) xo-lisp:malformed-form)
  ("a structure with no name"           ((defstruct) (defun main () 0)) xo-lisp:malformed-form)
  ("a variable with no name"            ((defvar) (defun main () 0)) xo-lisp:malformed-form)
  ("a type with no body"                ((deftype small) (defun main () 0)) xo-lisp:malformed-form)
  ("a sprite whose row is not a string" ((defsprite s 5) (defun main () 0)) xo-lisp:malformed-form)
  ("a macro that expands to itself"
   ((defmacro m () '(m)) (defun main () (m)))
   xo-lisp:malformed-form))

(push (lambda ()
        (let ((name "more global variables than there is memory for"))
          (handler-case
              (progn
                (xo-lisp:compile-program
                 `(,@(loop for i below 130
                           collect `(defvar ,(intern (format nil "*V~D*" i) '#:xo-lisp/tests)
                                      1000))
                   (defun main () 0)))
                (report name nil "It was compiled."))
            (xo-lisp:too-big () (report name t))
            (error (condition) (report name nil (princ-to-string condition))))))
      *tests*)

;;; --- Every mistake in one go, and the editor ----------------------------

(defmacro check (name form)
  `(handler-case (report ,name ,form)
     (error (condition) (report ,name nil (princ-to-string condition)))))

(defun read-bytes (path)
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence bytes stream)
      bytes)))

(defun text-file (directory name &rest lines)
  (let ((path (merge-pathnames name directory)))
    (with-open-file (stream path :direction :output :if-exists :supersede)
      (format stream "~{~A~%~}" lines))
    path))

(defun compile-quietly (path)
  "Compile the file at PATH. Gives back what the compiler said, and whether
it failed."
  (let* ((failed nil)
         (said (with-output-to-string (*error-output*)
                 (let ((*standard-output* *error-output*))
                   (setf failed (nth-value 2 (compile-file path)))))))
    (values said failed)))

(push
 (lambda ()
   (check "the mistakes of two definitions are both found"
     (let ((refusals (xo-lisp:check-program
                      '((defun good () 1)
                        (defun one () (+ x 1))
                        (defun two () (let ((xs (list 1))) (cdr xs)))
                        (defun main () (good))))))
       (and (= 2 (length refusals))
            (typep (first refusals) 'xo-lisp:unknown-name)
            (eq 'one (xo-lisp:refusal-definition (first refusals)))
            (typep (second refusals) 'xo-lisp:borrow-outlives)
            (eq 'two (xo-lisp:refusal-definition (second refusals))))))
   (check "a program with no mistakes is compiled by the same"
     (multiple-value-bind (refusals compiled)
         (xo-lisp:check-program '((defun main () 1)))
       (and (null refusals) (plusp (length (xo-lisp:compiled-bytes compiled))))))
   (uiop:with-temporary-file (:pathname marker :type "lisp")
     (let ((directory (uiop:pathname-directory-pathname marker)))
       (let ((bad (text-file directory "xo-lisp-test-bad.lisp"
                             "(in-package #:xo-lisp-user)"
                             "(defprogram bad)"
                             "(defun good () 1)"
                             ";; KEEP is not defined yet, which is no mistake yet."
                             "(defun bad (xs) (declare (owned xs)) (keep (move xs)) (car xs))"
                             "(defun wrong () (+ nothing 1))"
                             "(defun keep (xs) (declare (owned xs)) (car xs))"
                             "(defun loops (n) (if (= n 0) 0 (+ 1 (loops (- n 1)))))"
                             "(defun main () (good))"
                             "(build-rom \"xo-lisp-test-bad.ch8\")")))
         (multiple-value-bind (said failed) (compile-quietly bad)
           (check "a file with mistakes fails to compile" failed)
           (check "a mistake is reported at its definition"
             (search "There is no variable NOTHING" said))
           (check "a definition that waited for another is looked at again"
             (search "XS was moved" said))
           (check "recursion is found among the definitions so far"
             (search "LOOPS would be entered again" said))
           (check "and the definitions after a mistake are still taken"
             (= 6 (length xo-lisp::*editing*)))
           (check "no ROM is made of a program with mistakes"
             (search "no ROM was made" said))))
       (let* ((good (text-file directory "xo-lisp-test-good.lisp"
                               "(in-package #:xo-lisp-user)"
                               "(defprogram good)"
                               "(defvar *total* 0)"
                               "(defun add (n) (setq *total* (+ *total* n)))"
                               "(defun main () (add 40) (add 2) *total*)"
                               "(build-rom \"xo-lisp-test-good.ch8\")"))
              (rom (merge-pathnames "xo-lisp-test-good.ch8" directory)))
         (multiple-value-bind (said failed) (compile-quietly good)
           (check "a file with no mistakes compiles" (and (not failed) said t)))
         (check "loading it writes the ROM"
           (progn (when (probe-file rom) (delete-file rom))
                  (let ((*standard-output* (make-broadcast-stream)))
                    (load (compile-file-pathname good)))
                  (probe-file rom)))
         (check "and the ROM runs"
           (let ((machine (chip8:make-machine :platform :xo-chip)))
             (chip8:load-rom machine (read-bytes rom))
             (loop repeat 10000 until (chip8:machine-fault machine)
                   do (chip8:step-machine machine))
             (= 42 (aref (chip8:machine-v machine) 0))))
         (xo-lisp::start-program)))))
 *tests*)

(defun run-tests ()
  (setf *failures* 0 *checks* 0)
  (mapc #'funcall (reverse *tests*))
  (format t "~D checks of XO-Lisp, ~D failed.~%" *checks* *failures*)
  (when (plusp *failures*)
    (error "~D test~:P of XO-Lisp failed." *failures*)))
