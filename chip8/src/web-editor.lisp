;;;; The emulator in a browser page, with the XO-Lisp compiler beside it: the
;;;; page holds a program as text, and has it compiled here.
(defpackage #:chip8/web-editor
  (:use #:cl)
  (:export #:main #:check))
(in-package #:chip8/web-editor)

(defun check (text)
  "Compile the program in TEXT. Gives back a list of two: its problems,
each as (message definition start-line start-column end-line end-column),
and the bytes of its ROM, or NIL if it has problems. Lines are counted
from 1 and columns from 0; a problem with no place has NIL for all four.
Nothing is signaled: a compiler that stops is a problem of the program's."
  (handler-case
      (multiple-value-bind (problems compiled) (xo-lisp:check-text text)
        (list (loop for problem in problems
                    collect (list (xo-lisp:problem-message problem)
                                  (let ((definition (xo-lisp:problem-definition problem))
                                        (*package* (find-package '#:xo-lisp-user)))
                                    (and definition (princ-to-string definition)))
                                  (xo-lisp:problem-start-line problem)
                                  (xo-lisp:problem-start-column problem)
                                  (xo-lisp:problem-end-line problem)
                                  (xo-lisp:problem-end-column problem)))
              (and compiled
                   (coerce (xo-lisp:compiled-bytes compiled) 'list))))
    ((or error storage-condition) (condition)
      (list (list (list (format nil "The compiler stopped, which is a mistake ~
                                     of its own: ~A"
                                (remove #\Newline (princ-to-string condition)))
                        nil nil nil nil nil))
            nil))))

(defun main ()
  "Start the emulator with no program, and give the page the functions that
CHIP8/WEB does and one more: xoLispCheck(text), which compiles a program
and gives back [problems, bytes] as CHECK has them, with arrays for the
lists and null for NIL."
  (multiple-value-bind (session game) (chip8/web:make-emulator)
    (chip8/web:give-page-functions session game)
    (js:set (js:global) "xoLispCheck"
            (js:to-js (lambda (text &rest ignore)
                        (declare (ignore ignore))
                        (check (if (stringp text) text "")))))
    (lumen/web:run game)))
