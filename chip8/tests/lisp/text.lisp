;;;; A program as text: what is wrong with it, and where in the text.
(in-package #:xo-lisp/tests)

(tests-of "text")

(defun problems-of (text)
  "What CHECK-TEXT finds wrong with TEXT, each as (start-line start-column
end-line end-column message), and whether a ROM came of it."
  (multiple-value-bind (problems compiled) (xo-lisp:check-text text)
    (values (loop for problem in problems
                  collect (list (xo-lisp:problem-start-line problem)
                                (xo-lisp:problem-start-column problem)
                                (xo-lisp:problem-end-line problem)
                                (xo-lisp:problem-end-column problem)
                                (xo-lisp:problem-message problem)))
            (and compiled t))))

(defmacro define-text-tests (&body tests)
  "Each of TESTS is (name text problem ...): the program in TEXT, lines and
all, has just those problems, in that order. A problem is (start-line
start-column end-line end-column says), where SAYS is part of its message,
or (nil says) for one that has no place. With no problems the text is to
compile."
  `(progn
     ,@(loop for (name text . wanted) in tests
             collect
             `(define-test ,name
                (multiple-value-bind (found compiled) (problems-of ,text)
                  (values
                   (and (eq compiled ,(null wanted))
                        (= (length found) ,(length wanted))
                        (every (lambda (found wanted)
                                 (let ((says (first (last wanted)))
                                       (place (butlast wanted)))
                                   (and (search says (fifth found))
                                        (equal (subseq found 0 4)
                                               (if (first place)
                                                   place
                                                   '(nil nil nil nil))))))
                               found ',wanted))
                   (format nil "It has ~S~:[~;, and compiles~]." found compiled)))))))

(define-text-tests
  ("text with nothing wrong in it compiles"
   "(defun main () 1)")
  ("a call of a function that isn't there is shown where the call is"
   "(defun main ()
  (let ((l (list 1 2)))
    (frob l)
    (first l)))"
   (3 4 3 12 "There is no function FROB"))
  ("a name that isn't there is shown where it is written, if that is once"
   "(defun helper (a) (+ a nope))
(defun main () (helper 1))"
   (1 23 1 27 "There is no variable NOPE"))
  ("a name written more than once is shown as the definition it is in"
   "(defun main ()
  (let ((l (list 1 2)))
    (let ((m (move l)))
      (+ (first l) (first m)))))"
   (1 0 4 32 "L was moved"))
  ("each definition's problem is shown, in the order they are written"
   ";; Two mistakes.
(defun one () (zip))

(defun main () (one) (zap))"
   (2 14 2 19 "There is no function ZIP")
   (4 21 4 26 "There is no function ZAP"))
  ("a wrong type is shown at the form that has it"
   "(defun main () (car 5))"
   (1 15 1 22 "is wanted"))
  ("what a macro of the program's was given is shown where it was written"
   "(defmacro twice (x) `(progn ,x ,x))
(defun main () (twice (zap 1)))"
   (2 22 2 29 "There is no function ZAP"))
  ("a bracket left open is shown at the definition it is missing from"
   "(defun fine () 1)
(defun main () (list 1 2)
(defun other () 3)"
   (2 0 2 1 "is left open"))
  ("a bracket too many is shown where it is"
   "(defun main () 1))"
   (1 17 1 18 "This can't be read"))
  ("a package that isn't there is shown at the end of the name"
   "(defun main () foo:bar)"
   (1 21 1 22 "This can't be read"))
  ("what is read when the program is can't be written"
   "(defun main () #.(+ 1 2))"
   (1 23 1 24 "This can't be read"))
  ("a form that is no list is shown where it is, after a comment"
   "; A stray word.
  main
(defun main () 1)"
   (2 2 2 6 "This is not a definition"))
  ("the same word twice outside a definition is shown at each"
   "foo
bar
foo
(defun main () 1)"
   (1 0 1 3 "This is not a definition")
   (2 0 2 3 "This is not a definition")
   (3 0 3 3 "This is not a definition"))
  ("a form that is no list is shown after a long comment, and not with it"
   "#| A long #| comment |# here. |# foo
(defun main () 1)"
   (1 33 1 36 "This is not a definition"))
  ("an empty list outside a definition is shown, and doesn't give the want of MAIN its place"
   "() (defun other () 1)"
   (1 0 1 2 "This is not a definition")
   (nil "There is no function MAIN"))
  ("NIL and a word outside a definition, twice each, are each shown where they are"
   "nil foo nil foo (defun main () 1)"
   (1 0 1 3 "This is not a definition")
   (1 4 1 7 "This is not a definition")
   (1 8 1 11 "This is not a definition")
   (1 12 1 15 "This is not a definition"))
  ("a name written twice, after a name between bars that holds a bar, is not shown at the first"
   "(defun main () (list nope '|a\\|b| nope))"
   (1 0 1 40 "There is no variable NOPE"))
  ("what a global begins with is not shown at another form of its name"
   "(progn (defvar *a* nope))
(defun *a* () 1)
(defun main () *a*)"
   (nil "There is no variable NOPE"))
  ("a word that ends in an escaped backslash is shown without the blank after it"
   "foo\\\\ 
(defun main () 1)"
   (1 0 1 5 "This is not a definition"))
  ("a word that ends in an escaped blank is shown with it"
   "foo\\  
(defun main () 1)"
   (1 0 1 5 "This is not a definition"))
  ("a quoted form outside a definition is shown where it is"
   "(defun main () 1)
  '(a b)"
   (2 2 2 8 "Only definitions"))
  ("a name is not looked for in a comment"
   "(defun main () ; nope is not there
  #| nor is nope |#
  (list 1 nope))"
   (3 10 3 14 "There is no variable NOPE"))
  ("a keyword is not taken for the variable of its name"
   "(defun main () (let ((x 1)) (+ :x x)))"
   (1 31 1 33 "keyword"))
  ("a name between bars is not taken for the one without"
   "(defun main () (let ((foo 1)) (+ foo |foo|)))"
   (1 30 1 43 "There is no variable"))
  ("a name written with its package is shown, and one that is quoted too is not told from it"
   "(defun main () (let ((a 1)) (+ a xo-lisp-user::nope)))"
   (1 33 1 51 "There is no variable NOPE"))
  ("a name alone as what a global begins with is shown as its definition"
   "(defvar *a* nope)
(defun main () *a*)"
   (1 12 1 16 "There is no variable NOPE"))
  ("a string left open is shown where it begins"
   "(defun main () 1)
\"abc
(defun other () 2)"
   (2 0 2 1 "is left open"))
  ("a long comment left open is shown where it begins"
   "(defun main () 1)
  #| abc
more"
   (2 2 2 3 "is left open"))
  ("a message shows the program's names as the program writes them"
   "(defun main ()
  (let ((l (list 1 2)))
    (let ((m (move l)))
      (+ (first l) (first m)))))"
   (1 0 4 32 "(MOVE L)"))
  ("a program with no MAIN has that as a problem with no place"
   "(defun other () 1)"
   (nil "There is no function MAIN"))
  ("nothing at all has no MAIN"
   ""
   (nil "There is no function MAIN")))

(define-test "the text of each example compiles to what the file does"
  (let ((differ
          (loop for name in '("snake" "swarm")
                for path = (asdf:system-relative-pathname
                            "chip8" (format nil "examples/~A.lisp" name))
                for text = (with-open-file (stream path)
                             (let ((text (make-string (file-length stream))))
                               (subseq text 0 (read-sequence text stream))))
                unless (multiple-value-bind (problems compiled)
                           (xo-lisp:check-text text)
                         (and (null problems)
                              (equalp (xo-lisp:compiled-bytes compiled)
                                      (xo-lisp:compiled-bytes
                                       (xo-lisp:compile-program
                                        (xo-lisp:read-program path))))))
                  collect name)))
    (values (null differ) (format nil "Not so of ~{~A~^, ~}." differ))))

(define-test "a stray NIL doesn't give its place to what is wrong with the name to begin in"
  (multiple-value-bind (problems compiled)
      (xo-lisp:check-text "(defun main () 1) nil" :main 5)
    (values (and (null compiled)
                 (= 1 (length problems))
                 (null (xo-lisp:problem-start-line (first problems))))
            (format nil "It has ~S." problems))))
