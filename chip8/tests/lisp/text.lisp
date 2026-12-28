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
   (2 0 2 1 "a bracket left open"))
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
