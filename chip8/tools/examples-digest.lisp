;;;; What each example program compiles to, a line for each: its name, how
;;;; many bytes, and a number made from them. tools/check-clysm.sh runs this
;;;; in SBCL and in Clysm, and the lines have to be the same.
(defpackage #:xo-lisp/digest
  (:use #:cl)
  (:export #:digest-examples))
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
