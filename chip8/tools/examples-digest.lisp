;;;; What each example program compiles to, a line for each: its name, how
;;;; many bytes, and a number made from them. tools/check-clysm.sh runs this
;;;; in SBCL and in Clysm, and the lines have to be the same. So do those
;;;; of what is wrong with some texts, and where.
(defpackage #:xo-lisp/digest
  (:use #:cl)
  (:export #:digest-examples #:digest-problems))
(in-package #:xo-lisp/digest)

(defun digest (bytes)
  "A number that differs if BYTES do, as near as makes no difference."
  (let ((sum 0))
    (loop for byte across bytes
          do (setf sum (mod (+ (* sum 31) byte 1) 4294967291)))
    sum))

(defun digest-examples (&rest paths)
  "Print a line for the program at each of PATHS."
  (dolist (path paths)
    (handler-case
        (let ((bytes (xo-lisp:compiled-bytes
                      (xo-lisp:compile-program (xo-lisp:read-program path)))))
          (format t "digest ~A ~D ~D~%" (pathname-name path) (length bytes) (digest bytes)))
      (error (condition)
        (format t "digest ~A stopped: ~A~%" (pathname-name path) condition)))))

(defparameter *texts*
  '("(defun main () 1)"
    "(defun main ()
  (let ((l (list 1 2)))
    (frob l)
    (first l)))"
    "(defun helper (a) (+ a nope))
(defun main () (helper 1))"
    "(defun main ()
  (let ((l (list 1 2)))
    (let ((m (move l)))
      (+ (first l) (first m)))))"
    "(defmacro twice (x) `(progn ,x ,x))
(defun main () (twice (zap 1)))"
    "(defun fine () 1)
(defun main () (list 1 2)
(defun other () 3)"
    "(defun main () 1))"
    "(defun main () foo:bar)"
    "(defun main () #.(+ 1 2))"
    "; A stray word.
  main
(defun main () 1)"
    "(defun other () 1)"
    ""
    ;; What a name of Common Lisp's is called, which each Lisp is asked.
    "(defun car (x) x)
(defun main () 1)"
    "(deftype car () '(unsigned-byte 8))
(defun main () 1)"
    "(deftype fixnum () '(unsigned-byte 8))
(defun main () 1)"
    "(defstruct list a)
(defun main () 1)"
    "(defvar pi 3)
(defun main () 1)"
    "foo
foo
(defun main () \"abc")
  "Programs as text, most with something wrong.")

(defun digest-problems ()
  "Print a line for each problem of each of *TEXTS*: where it is, and what
it says, but for what the reader says, which is the Lisp's own words."
  (loop for text in *texts*
        for n from 0
        do (multiple-value-bind (problems compiled) (xo-lisp:check-text text)
             (format t "digest text ~D ~:[no ROM~;a ROM~]~%" n compiled)
             (dolist (problem problems)
               (let ((message (xo-lisp:problem-message problem)))
                 (format t "digest text ~D at ~A:~A-~A:~A ~A~%" n
                         (xo-lisp:problem-start-line problem)
                         (xo-lisp:problem-start-column problem)
                         (xo-lisp:problem-end-line problem)
                         (xo-lisp:problem-end-column problem)
                         (if (eql 0 (search "This can't be read: " message))
                             (if (search "is left open" message)
                                 message
                                 "This can't be read.")
                             message)))))))
