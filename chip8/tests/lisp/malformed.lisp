;;;; Forms that are not written as they should be, and programs too big.
(in-package #:xo-lisp/tests)

(tests-of "malformed")

(define-refusal-tests
  ("coerce with no type"                (coerce 1) xo-lisp:malformed-form)
  ("quote with nothing"                 (quote) xo-lisp:malformed-form)
  ("make-array with no size"            (make-array) xo-lisp:malformed-form)
  ("make-array with a name it hasn't"   (let ((a (make-array 4 :foo 1))) (aref a 0)) xo-lisp:malformed-form)
  ("move of two things"                 (let ((x 1)) (move x x)) xo-lisp:malformed-form)
  ("a structure with no name"           ((defstruct) (defun main () 0)) xo-lisp:malformed-form)
  ("a structure named as Lisp names something"
   ((defstruct pop (x 0 :type (unsigned-byte 8))) (defun main () 0))
   xo-lisp:malformed-form)
  ("a structure named by a keyword"
   ((defstruct :thing (x 0 :type (unsigned-byte 8))) (defun main () 0))
   xo-lisp:malformed-form)
  ("a structure named by a keyword that a refusal knows"
   ((defstruct :about (x 0 :type (unsigned-byte 8))) (defun main () 0))
   xo-lisp:malformed-form nil "can't be called :ABOUT")
  ("a structure named by a name in no package"
   ((defstruct #:thing (x 0 :type (unsigned-byte 8))) (defun main () 0))
   xo-lisp:malformed-form)
  ("a variable with no name"            ((defvar) (defun main () 0)) xo-lisp:malformed-form)
  ("a type with no body"                ((deftype small) (defun main () 0)) xo-lisp:malformed-form)
  ("a sprite whose row is not a string" ((defsprite s 5) (defun main () 0)) xo-lisp:malformed-form)
  ("a macro that expands to itself"
   ((defmacro m () '(m)) (defun main () (m)))
   xo-lisp:malformed-form))

(define-test "more global variables than there is memory for"
  (refused `(,@(loop for i below 130
                     collect `(defvar ,(intern (format nil "*V~D*" i) '#:xo-lisp/tests)
                                1000))
             (defun main () 0))
           'xo-lisp:too-big))

(define-refusal-tests
  ("a macro outside a function that goes on expanding to itself"
   ((defmacro again () '(again))
    (again)
    (defun main () 1))
   xo-lisp:malformed-form))

(define-refusal-tests
  ("what the design has and the compiler doesn't yet is its own kind of refusal"
   ((defun f (a b) (declare (type (signed-byte 16) a b)) (floor a b))
    (defun main () (f 7 -2)))
   xo-lisp:not-built)
  ("a SETF function name with nothing after SETF"
   (let ((f (function (setf)))) 0)
   xo-lisp:malformed-form nil "doesn't name a function")
  ("a SETF function name of a number"
   (let ((f (function (setf 3)))) 0)
   xo-lisp:malformed-form nil "doesn't name a function")
  ("a SETF function name with too much in it"
   (let ((f (function (setf car extra)))) 0)
   xo-lisp:malformed-form nil "doesn't name a function")
  ("a LAMBDA in FUNCTION with no list of parameters"
   (let ((f (function (lambda 42)))) 0)
   xo-lisp:malformed-form nil "doesn't name a function")
  ("a function kept as a value is of that kind"
   (let ((f (function (setf car)))) 0)
   xo-lisp:not-built)
  ("a let with a binding of three parts"
   (let ((x 1 2)) x)
   xo-lisp:malformed-form)
  ("a parameter with a default and more"
   ((defun f (&optional (a 1 2 3)) a) (defun main () (f)))
   xo-lisp:malformed-form)
  ("a sprite type with too many parts"
   ((defun f (s) (declare (type (sprite 8 1 1) s)) 0) (defun main () 0))
   xo-lisp:malformed-form))

(define-refusal-tests
  ("a type of the program's given the wrong parts"
   ((deftype small (bits) (list 'unsigned-byte bits))
    (defun main () (the (small) 0)))
   xo-lisp:malformed-form)
  ("function with nothing"      (function) xo-lisp:malformed-form nil "parts it takes")
  ("function of two things"     (function car cdr) xo-lisp:malformed-form nil "parts it takes")
  ("function of a number"       (function 3) xo-lisp:malformed-form nil "name a function")
  ("a lambda with nothing"      (lambda) xo-lisp:malformed-form nil "parts it takes")
  ("a lambda with no parameters list" (lambda 42) xo-lisp:malformed-form nil "list of parameters"))

(define-refusal-tests
  ("funcall of a number"   (funcall 3) xo-lisp:malformed-form nil "is not a function")
  ("funcall of a string"   (funcall "f" 1) xo-lisp:malformed-form nil "is not a function")
  ("funcall of nil"        (funcall nil) xo-lisp:malformed-form nil "is not a function"))

;;; --- What used to stop the compiler, or keep it for ever ---------------------

(defun refuses-text-p (text says)
  "Whether the program written in TEXT, which may hold itself, is refused
as malformed, in words that have SAYS in them."
  (let* ((forms (let ((*package* (find-package '#:xo-lisp/tests)))
                  (read-from-string text)))
         (condition (nth-value 1 (ignore-errors (xo-lisp:compile-program forms)))))
    (and (typep condition 'xo-lisp:malformed-form)
         (search says (let ((*print-circle* t)) (princ-to-string condition)))
         t)))

(define-test "a form that holds itself is refused"
  (refuses-text-p "((defun main () #1=(+ 1 #1#)))" "holds itself"))

(define-test "a list of parameters that holds itself is refused"
  (refuses-text-p "((defun main #1=(a . #1#) 1))" "holds itself"))

(define-test "the size of an array that holds itself is refused"
  (refuses-text-p "((defun main () (let ((a (make-array '#1=(3 . #1#)))) 1)))"
                  "holds itself"))

(defun nested (depth)
  "A program whose MAIN adds one to 1, DEPTH times over."
  (list (list 'defun 'main ()
              (let ((form 1))
                (dotimes (i depth) (setf form (list '1+ form)))
                form))))

(defun refusal-of (forms)
  "What refuses FORMS, if it is refused as malformed."
  (let ((condition (nth-value 1 (ignore-errors (xo-lisp:compile-program forms)))))
    (and (typep condition 'xo-lisp:malformed-form)
         (xo-lisp:refusal-message condition))))

(define-test "a form nested five thousand deep is refused, by the count and not by the stack"
  (let ((message (refusal-of (nested 5000))))
    (values (and message (search "nested too deep" message)
                 ;; What is said when the stack runs out is not this.
                 (not (search "for the compiler to follow" message)))
            (format nil "It says ~S." message))))

(define-test "a form nested two hundred deep is compiled"
  (plusp (length (xo-lisp:compiled-bytes (compile-test (nested 200))))))

(define-test "a COND of fifteen hundred clauses, each inside the last when put in place, is refused by the count"
  (let ((message
          (refusal-of
           (let ((x (intern "X" '#:xo-lisp-user)))
             `((defun main ()
                 (let ((,x (random 4)))
                   (cond ,@(loop for i below 1500 collect `((= ,x ,(mod i 250)) 1))
                         (t 0)))))))))
    (values (and message (search "deeper than the compiler follows" message))
            (format nil "It says ~S." message))))

(defun chain (count &optional (lets 0))
  "A program of COUNT functions, each of which ends by calling the one
before it, inside LETS bindings of its own, and a MAIN that calls the
last."
  (flet ((name (i) (intern (format nil "F~D" i) '#:xo-lisp-user)))
    (let ((y (intern "Y" '#:xo-lisp-user))
          (k (intern "K" '#:xo-lisp-user))
          (main (intern "MAIN" '#:xo-lisp-user)))
      (flet ((inside (call)
               (dotimes (i lets call) (setf call `(let ((,k 1)) ,call)))))
        `((defun ,(name 0) (,y) (logand ,y 3))
          ,@(loop for i from 1 below count
                  collect `(defun ,(name i) (,y) ,(inside `(,(name (1- i)) ,y))))
          (defun ,main () (,(name (1- count)) (random 4))))))))

(defun too-deep-p (forms words)
  "Whether FORMS are refused as too many, in WORDS, and are one mistake
of that kind when mistakes are gathered."
  (let ((condition (nth-value 1 (ignore-errors (xo-lisp:compile-program forms))))
        (gathered (xo-lisp:check-program forms)))
    (values (and (typep condition 'xo-lisp:too-many)
                 (search words (xo-lisp:refusal-message condition))
                 (= 1 (length gathered))
                 (typep (first gathered) 'xo-lisp:too-many)
                 (search words (xo-lisp:refusal-message (first gathered))))
            (format nil "It is ~S, and ~D gathered~@[, the first saying ~S~]."
                    condition (length gathered)
                    (and gathered (xo-lisp:refusal-message (first gathered)))))))

(define-test "a chain of five thousand functions is refused by the count, once"
  (too-deep-p (chain 5000) "longer chain of calls"))

(define-test "a chain of five thousand functions written the last first is refused by the count, once"
  (too-deep-p (reverse (chain 5000)) "longer chain of calls"))

(define-test "a chain of five hundred functions, each call ten bindings deep, is refused by the count, once"
  ;; The chain is not too long, and nothing in it is nested too deep: it
  ;; is the two together that the check of what is owned goes down.
  (too-deep-p (chain 500 10) "with what each is nested in"))

(define-test "a chain of seven hundred functions is compiled"
  (plusp (length (xo-lisp:compiled-bytes (compile-test (chain 700))))))

(defun chain-of-arguments (count deep)
  "A program of COUNT functions, each of which calls the one before it as
an argument DEEP calls of LOGAND deep, and a MAIN that calls the last."
  (flet ((name (i) (intern (format nil "F~D" i) '#:xo-lisp-user)))
    (let ((y (intern "Y" '#:xo-lisp-user))
          (main (intern "MAIN" '#:xo-lisp-user)))
      (flet ((inside (call)
               (dotimes (i deep call) (setf call `(logand 3 ,call)))))
        `((defun ,(name 0) (,y) (logand ,y 3))
          ,@(loop for i from 1 below count
                  collect `(defun ,(name i) (,y) ,(inside `(,(name (1- i)) ,y))))
          (defun ,main () (,(name (1- count)) (random 4))))))))

(define-test "three functions, each call an argument two hundred deep, are compiled"
  ;; Nothing is called while another call waits for more than a moment:
  ;; the machine's stack of calls is not passed.
  (plusp (length (xo-lisp:compiled-bytes (compile-test (chain-of-arguments 3 200))))))

(define-test "eight functions, each call an argument four hundred and sixty deep, are refused by the count, once"
  ;; The form that takes the most of the stack to follow.
  (too-deep-p (chain-of-arguments 8 460) "with what each is nested in"))

(define-test "a chain of fifty functions, each call ten bindings deep, is compiled"
  (plusp (length (xo-lisp:compiled-bytes (compile-test (chain 50 10))))))

(define-test "a mistake beside a list of twenty-six thousand is still said as what it is"
  ;; What is said of it shows the form as it was written, and that was
  ;; worked out by going down the list, to the end of the stack.
  (flet ((said (forms)
           (let ((condition (nth-value 1 (ignore-errors (xo-lisp:compile-program forms)))))
             (and (typep condition 'xo-lisp:xo-lisp-error)
                  (xo-lisp:refusal-message condition)))))
    (let* ((main (intern "MAIN" '#:xo-lisp-user))
           (nosuch (intern "NOSUCH" '#:xo-lisp-user))
           (ones (make-list 26000 :initial-element 1))
           (quoted (said `((defun ,main () (,nosuch ',ones)))))
           (given (said `((defun ,main () (,nosuch ,@ones))))))
      (values (and quoted (search "There is no function NOSUCH" quoted)
                   given (search "There is no function NOSUCH" given))
              (format nil "It says ~S, and ~S." quoted given)))))

(define-test "a sum of twenty-nine thousand is refused for how deep it is, and is said to be"
  ;; The compiler makes one sum inside another of it, and what is said of
  ;; that was worked out by going down them all.
  (let ((message
          (refusal-of
           `((defun ,(intern "MAIN" '#:xo-lisp-user) ()
               (+ ,@(make-list 29000 :initial-element 1)))))))
    (values (and message (search "deeper than the compiler follows" message))
            (format nil "It says ~S." message))))

(define-test "what is shown of a form is the form, where the compiler wrote nothing into it"
  ;; Shared and circular parts, and a list that ends in something.
  (let* ((shared (list 1 2))
         (form (list* 'a shared shared 'b))
         (round (list 1 2 3)))
    (setf (cdr (last round)) round)
    (values (and (eq form (xo-lisp::as-written form))
                 (eq round (xo-lisp::as-written round))
                 (equal '(1 (2 . 3) . 4) (xo-lisp::as-written '(1 (2 . 3) . 4)))
                 (let ((held (list xo-lisp::*held* 'type '(x y))))
                   (equal '(f (x y) 2)
                          (xo-lisp::as-written (list 'f held 2)))))
            "A form is not shown as it was written.")))

(define-test "every word of the compiler's own is one a program is seen not to write"
  ;; A word added to the compiler has to be added to the tests below.
  (let ((tried '("%FIELD" "%SET-FIELD" "%MAKE-STRUCT" "%FIRST" "%POP" "%SET-CAR"
                 "%SET-CDR" "%SET-AREF" "%MAKE-ARRAY" "%MASK" "%PLANE"
                 "%ALL-PLANES" "%NUMBER" "%VALUE" "%THE" "%FLOW" "%CLOSURE"
                 "%CAPTURED" "%SET-CAPTURED" "%CLOSURE-NUMBER" "%LEFT-OUT"))
        (missed '()))
    (dolist (table (list xo-lisp::*specials* xo-lisp::*primitives*))
      (maphash (lambda (name value)
                 (declare (ignore value))
                 (when (and (char= #\% (char name 0))
                            (not (member name tried :test #'string=)))
                   (pushnew name missed :test #'string=)))
               table))
    (values (null missed) (format nil "Not tried: ~{~A~^, ~}" missed))))

(define-run-tests
  ("a function of the program's own whose name begins with %"
   ((defun %first (a) (+ a 1)) (defun main () (%first 2)))
   3)
  ("a variable whose name begins with %"
   ((defun main () (let ((%v 3)) %v)))
   3))

(define-refusal-tests
  ("a word of the compiler's own, written by the program"
   ((defun main () (%flow 1)))
   xo-lisp:unknown-function nil "a word of the compiler's own")
  ("another word of the compiler's own"
   ((defun main () (%make-struct 1)))
   xo-lisp:unknown-function)
  ("%FIELD, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((x (make-s :f 3))) (%field s f x))))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%SET-FIELD, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((x (make-s :f 3))) (%set-field s f x 9) (s-f x))))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%MAKE-STRUCT, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((x (%make-struct s 4))) (s-f x))))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%FIRST, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((l (list 1 2))) (%first l))))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%POP, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((l (list 1 2))) (%pop l))))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%SET-CAR, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((l (list 1 2))) (%set-car l 5) (car l))))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%SET-CDR, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((l (list 1 2))) (%set-cdr l nil) (length l))))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%SET-AREF, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((a (make-array 3))) (%set-aref a 1 5) (aref a 1))))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%MAKE-ARRAY, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((a (%make-array 3))) (aref a 1))))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%MASK, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (%mask 5)))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%PLANE, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (progn (%plane 1) 1)))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%ALL-PLANES, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (progn (%all-planes) 1)))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%NUMBER, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((l (list 1))) (let ((x (car l))) (%number x)))))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%VALUE, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((l (list 1))) (let ((x (car l))) (%value x)))))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%THE, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (let ((l (list 1))) (%the (car l)))))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%FLOW, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (%flow 1)))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%CLOSURE, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (%closure 1)))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%CAPTURED, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (%captured 3)))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%SET-CAPTURED, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (%set-captured 1 2)))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%CLOSURE-NUMBER, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (%closure-number 1)))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("%LEFT-OUT, as the compiler writes it, written by the program"
   ((defstruct s (f 0 :type (unsigned-byte 8)))
    (defun main () (%left-out 1 2 3)))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("a word of the compiler's own, written by a macro of the program's"
   ((defmacro fst (x) (list '%first x))
    (defun main () (let ((l (list 1 2))) (fst l))))
   xo-lisp:unknown-function nil "can't be written in a program")
  ("a constant that is not arithmetic"
   ((defconstant k (progn (print 1) 1)) (defun main () k))
   xo-lisp:not-constant)
  ("a constant that would never be worked out"
   ((defconstant k (loop)) (defun main () k))
   xo-lisp:not-constant)
  ("a constant shifted past any size"
   ((defconstant k (ash 1 100000000)) (defun main () 1))
   xo-lisp:not-constant)
  ("a type written with itself"
   ((deftype ty () 'ty)
    (defun main () (let ((x 1)) (declare (type ty x)) x)))
   xo-lisp:malformed-form nil "This type has no end")
  ("a macro that makes twice itself, for ever"
   ((defmacro m (x) `(m (,x ,x))) (defun main () (m 1)))
   xo-lisp:malformed-form))

(define-run-tests
  ("a constant worked out with the arithmetic of Common Lisp"
   ((defconstant w 64)
    (defconstant h (- (floor w 2) 1))
    (defconstant m (logand (ash w -2) (max 3 (min 20 (* 2 h)))))
    (defun main () (+ h m)))
   47))

(define-test "a program that is no list is refused"
  (and (typep (nth-value 1 (ignore-errors (xo-lisp:compile-program 3)))
              'xo-lisp:malformed-form)
       (typep (nth-value 1 (ignore-errors
                            (xo-lisp:compile-program '((defun main () 1)) :main 3)))
              'xo-lisp:malformed-form)))

(define-test "a file with a bracket left open is refused"
  (let ((path (merge-pathnames "xo-lisp-open-bracket.lisp" (uiop:temporary-directory))))
    (with-open-file (stream path :direction :output :if-exists :supersede)
      (write-string "(defun main () (+ 1 2)" stream))
    (unwind-protect
         (typep (nth-value 1 (ignore-errors (xo-lisp:read-program path)))
                'xo-lisp:malformed-form)
      (delete-file path))))

(define-refusal-tests
  ("a keyword the program wrote, where the refusal is to show it"
   ((defun f (a) a) (defun main () (f :count 1)))
   xo-lisp:xo-lisp-error)
  ("a keyword as a place"
   ((defun main () (setf :count 2) 1))
   xo-lisp:xo-lisp-error)
  ("a keyword as a tag to go to"
   ((defun main () (go :count)))
   xo-lisp:xo-lisp-error)
  ("a macro that makes two of itself, twenty-five deep"
   ((defmacro m (n) (if (= n 0) 1 `(progn (m ,(1- n)) (m ,(1- n)))))
    (defun main () (m 25)))
   xo-lisp:malformed-form nil "than 200,000 times in this program")
  ("a constant worked out with what is not arithmetic"
   ((defconstant k (char-code #\a)) (defun main () k))
   xo-lisp:not-constant nil "only the arithmetic of Common Lisp can"))

(define-run-tests
  ("a constant from a power, a fraction and the length of a number"
   ((defconstant k (+ (expt 2 6) (round 5/2) (integer-length 255) (ash 5 -70)))
    (defun main () k))
   74))

(define-test "a definition that holds itself is the one thing refused, and named"
  (let* ((form (list 'unknown-thing 1))
         (refusals (progn
                     (setf (cdr (last form)) form)
                     (xo-lisp:check-program
                      (list (list 'defun 'bad '() form)
                            '(defun other () (bad))
                            '(defun main () (other)))))))
    (and (= 1 (length refusals))
         (eq 'bad (xo-lisp:refusal-definition (first refusals))))))

(define-refusal-tests
  ("a constant through a power far below nought"
   ((defconstant k (floor (expt 3 -30000000))) (defun main () k))
   xo-lisp:not-constant nil "more than a constant can be worked out through")
  ("a constant through a fraction of a hundred thousand bits"
   ((defconstant k (floor (expt 2 -100000))) (defun main () k))
   xo-lisp:not-constant)
  ("a constant that is not whole"
   ((defconstant k (/ 7 2)) (defun main () k))
   xo-lisp:not-constant nil "comes to 7/2, and a constant is a whole number")
  ("a type that makes three of itself, fourteen deep"
   ((deftype t0 () '(unsigned-byte 8))
    (deftype t1 () '(function (t0 t0) t0)) (deftype t2 () '(function (t1 t1) t1))
    (deftype t3 () '(function (t2 t2) t2)) (deftype t4 () '(function (t3 t3) t3))
    (deftype t5 () '(function (t4 t4) t4)) (deftype t6 () '(function (t5 t5) t5))
    (deftype t7 () '(function (t6 t6) t6)) (deftype t8 () '(function (t7 t7) t7))
    (deftype t9 () '(function (t8 t8) t8)) (deftype t10 () '(function (t9 t9) t9))
    (deftype t11 () '(function (t10 t10) t10)) (deftype t12 () '(function (t11 t11) t11))
    (deftype t13 () '(function (t12 t12) t12)) (deftype t14 () '(function (t13 t13) t13))
    (defun main () (let ((x 1)) (declare (type t14 x)) x)))
   xo-lisp:malformed-form nil "than 200,000 times in this program"))

(define-refusal-tests
  ("a constant that is past 128 bits on the way, among many"
   ((defconstant k (* 170141183460469231731687303715884105728
                      170141183460469231731687303715884105728 0))
    (defun main () k))
   xo-lisp:not-constant nil "more than a constant can be worked out through")
  ("a constant from a number written past 128 bits"
   ((defconstant k (min 0 680564733841876926926749214863536422912)) (defun main () k))
   xo-lisp:not-constant nil "A number written here is more than"))

(define-run-tests
  ("a constant of many numbers taken two at a time"
   ((defconstant k (+ (* 2 3 4) (- 100 1 2 3) (max 1 9 4) (logior 1 2 4) (/ 120 2 3)))
    (defun main () k))
   154))

(define-test "a type that makes too many of itself is refused once, and no more after it"
  (let ((refusals
          (xo-lisp:check-program
           (append
            '((deftype t0 () '(unsigned-byte 8)))
            (loop for i from 1 to 14
                  collect `(deftype ,(intern (format nil "TY~D" i) '#:xo-lisp/tests) ()
                             '(function (,(if (= i 1) 't0
                                              (intern (format nil "TY~D" (1- i)) '#:xo-lisp/tests))
                                         ,(if (= i 1) 't0
                                              (intern (format nil "TY~D" (1- i)) '#:xo-lisp/tests)))
                               ,(if (= i 1) 't0
                                    (intern (format nil "TY~D" (1- i)) '#:xo-lisp/tests)))))
            '((defun f (x) (declare (type ty14 x)) 1)
              (defun h (x) (the (unsigned-byte 8) x))
              (defun main () (h 3)))))))
    (= 1 (length refusals))))

(define-refusal-tests
  ("a macro at the top that makes two of itself"
   ((defmacro m (n) (if (= n 0) '(progn) `(progn (m ,(1- n)) (m ,(1- n)))))
    (m 40)
    (defun main () 1))
   xo-lisp:malformed-form nil "than 200,000 times in this program"))

(define-test "a macro at the top that makes two of itself is refused once when gathering"
  (= 1 (length (xo-lisp:check-program
                '((defmacro m (n) (if (= n 0) '(progn) `(progn (m ,(1- n)) (m ,(1- n)))))
                  (m 40)
                  (defun main () 1))))))

;;; --- Names that are Common Lisp's ---------------------------------------

(define-refusal-tests
  ("a global variable called T"
   ((defvar t 1) (defun main () 1))
   xo-lisp:malformed-form nil "T is a constant of Common Lisp's")
  ("a constant called PI"
   ((defconstant pi 3) (defun main () pi))
   xo-lisp:malformed-form nil "PI is a constant of Common Lisp's")
  ("a parameter called T"
   ((defun f (t) 1) (defun main () (f 2)))
   xo-lisp:malformed-form nil "T is a constant of Common Lisp's")
  ("a LET of a constant of Common Lisp's"
   ((defun main () (let ((pi 3)) pi)))
   xo-lisp:malformed-form nil "PI is a constant of Common Lisp's")
  ("a LET of a variable of Common Lisp's"
   ((defun main () (let ((*print-base* 3)) *print-base*)))
   xo-lisp:malformed-form nil "*PRINT-BASE* is a variable of Common Lisp's")
  ("a global variable that is Common Lisp's"
   ((defvar *package* 3) (defun main () *package*))
   xo-lisp:malformed-form nil "*PACKAGE* is a variable of Common Lisp's")
  ("the variable of a DOTIMES that is Common Lisp's"
   ((defun main () (let ((n 0)) (dotimes (pi 3) (incf n)) n)))
   xo-lisp:malformed-form nil "PI is a constant of Common Lisp's")
  ("the parameter of a LAMBDA that is Common Lisp's"
   ((defun main () ((lambda (pi) pi) 3)))
   xo-lisp:malformed-form nil "PI is a constant of Common Lisp's")
  ("a sprite called by a constant of Common Lisp's"
   ((defsprite pi "#.......") (defun main () 1))
   xo-lisp:malformed-form nil "PI is a constant of Common Lisp's")
  ("a function called CAR"
   ((defun car (x) 5) (defun main () (car 1)))
   xo-lisp:malformed-form nil "CAR is a function of Common Lisp's")
  ("a function called by one that the language does not have"
   ((defun gensym (x) (+ x 1)) (defun main () (gensym 1)))
   xo-lisp:malformed-form nil "GENSYM is a function of Common Lisp's")
  ("a function called IF"
   ((defun if (x) 5) (defun main () (if 1)))
   xo-lisp:malformed-form nil "IF is a special form of Common Lisp's")
  ("a function called WHEN"
   ((defun when (x) 5) (defun main () (when 1)))
   xo-lisp:malformed-form nil "WHEN is a macro of Common Lisp's")
  ("a function that sets what a function of Common Lisp's reads"
   ((defun (setf car) (value x) value) (defun main () 1))
   xo-lisp:malformed-form nil "CAR is a function of Common Lisp's")
  ("a macro called PUSH"
   ((defmacro push (x) x) (defun main () (push 1)))
   xo-lisp:malformed-form nil "PUSH is a macro of Common Lisp's")
  ("a macro called by a function of Common Lisp's"
   ((defmacro print (x) x) (defun main () (print 1)))
   xo-lisp:malformed-form nil "PRINT is a function of Common Lisp's")
  ("a type called FIXNUM"
   ((deftype fixnum () '(unsigned-byte 8)) (defun main () 1))
   xo-lisp:malformed-form nil "FIXNUM is a type of Common Lisp's")
  ("a type called MOD, which is a type only with what it takes"
   ((deftype mod (n) '(unsigned-byte 8)) (defun main () 1))
   xo-lisp:malformed-form nil "MOD is a type of Common Lisp's")
  ("a parameter of a LAMBDA that is kept, called by a constant of Common Lisp's"
   ((defun adder (k) (lambda (pi) (+ pi k)))
    (defun main () (funcall (adder 1) 2)))
   xo-lisp:malformed-form nil "PI is a constant of Common Lisp's")
  ("a parameter of a LAMBDA that is given, called by a variable of Common Lisp's"
   ((defun app (f) (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (funcall f 2))
    (defun main () (app (lambda (*print-base*) (+ *print-base* 1)))))
   xo-lisp:malformed-form nil "*PRINT-BASE* is a variable of Common Lisp's")
  ("a structure whose constructor is a function of Common Lisp's"
   ((defstruct instance (x 0 :type (unsigned-byte 8))) (defun main () 1))
   xo-lisp:malformed-form nil "MAKE-INSTANCE is a function of Common Lisp's")
  ("a structure with a reader that is a function of Common Lisp's"
   ((defstruct make (array 0 :type (unsigned-byte 8))) (defun main () 1))
   xo-lisp:malformed-form nil "MAKE-ARRAY is a function of Common Lisp's")
  ("a structure with a reader that is a special form of Common Lisp's"
   ((defstruct unwind (protect 0 :type (unsigned-byte 8))) (defun main () 1))
   xo-lisp:malformed-form nil "UNWIND-PROTECT is a special form of Common Lisp's")
  ("a structure that Common Lisp would give a copier of its own name"
   ((defstruct tree (x 0 :type (unsigned-byte 8))) (defun main () 1))
   xo-lisp:malformed-form nil "COPY-TREE is a function of Common Lisp's")
  ("a structure that Common Lisp would give a test of its own name"
   ((defstruct alpha-char (x 0 :type (unsigned-byte 8))) (defun main () 1))
   xo-lisp:malformed-form nil "ALPHA-CHAR-P is a function of Common Lisp's")
  ("a structure called by a name in a package that takes no more names"
   ((defstruct sb-ext:word (x 0 :type (unsigned-byte 8))) (defun main () 1))
   xo-lisp:malformed-form nil "no name can be made in the package")
  ("a structure called by a name in such a package, where all it would define is there"
   ((defstruct sb-ext:weak-pointer (value 0 :type (unsigned-byte 8))) (defun main () 1))
   xo-lisp:malformed-form nil "no name can be made in the package")
  ("a global variable called by a keyword"
   ((defvar :k 1) (defun main () 1))
   xo-lisp:malformed-form nil "is a keyword")
  ("a function called by a name of Common Lisp's that is no function there"
   ((defun otherwise (x) x) (defun main () (otherwise 1)))
   xo-lisp:malformed-form nil "OTHERWISE is a name of Common Lisp's")
  ("a function called by a type of Common Lisp's"
   ((defun fixnum (x) x) (defun main () (fixnum 1)))
   xo-lisp:malformed-form nil "FIXNUM is a type of Common Lisp's")
  ("a global variable called by a function of Common Lisp's"
   ((defvar length 3) (defun main () length))
   xo-lisp:malformed-form nil "LENGTH is a function of Common Lisp's")
  ("a constant called by a function of Common Lisp's"
   ((defconstant count 3) (defun main () count))
   xo-lisp:malformed-form nil "COUNT is a function of Common Lisp's"))

(define-run-tests
  ("a variable called by a function of Common Lisp's"
   (let ((list 3) (count 4) (first 5)) (+ list count first))
   12)
  ("a function and a variable of one name"
   ((defun score () 5) (defun main () (let ((score 2)) (+ score (score)))))
   7)
  ("a parameter called by a function of Common Lisp's"
   ((defun f (list length) (+ list length)) (defun main () (f 1 2)))
   3))
