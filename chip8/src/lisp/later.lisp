;;;; What is not built yet. Each of these says so.
(in-package #:xo-lisp)

(defvar *library* '() "The definitions that come with the language.")

(defun not-yet (form what)
  (refuse 'malformed-form form "~A ~:[is~;are~] not built yet." what
          (char= #\s (char what (1- (length what))))))

(defun convert-quoted (thing form) (declare (ignore thing)) (not-yet form "Quoted lists"))
(defun convert-string (form) (not-yet form "Strings"))
(defun character-number (character form) (declare (ignore character)) (not-yet form "Characters"))
(defun gen-assembly (node) (not-yet (node-form node) "ASM"))
(defun gen-release (node) (not-yet (node-form node) "Freeing"))
(defun check-ownership (fn) (declare (ignore fn)))
(defun gen-prelude ())
