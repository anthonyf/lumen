;;;; What is not built yet. Each of these says so.
(in-package #:xo-lisp)

(defun not-yet (form what)
  (refuse 'malformed-form form "~A ~:[is~;are~] not built yet." what
          (char= #\s (char what (1- (length what))))))

(defun convert-string (form) (not-yet form "Strings"))
(defun character-number (character form) (declare (ignore character)) (not-yet form "Characters"))
(defun gen-prelude ())
