;;;; XO-Lisp: a small Lisp that compiles to programs for XO-CHIP. The design
;;;; is in docs/lisp-design.md, and this is the compiler it describes. It
;;;; runs here, in Common Lisp; only what it makes runs on the machine.
;;;;
;;;;     source --macroexpand--> core forms --compile--> assembler forms
;;;;            --chip8:assemble--> bytes
;;;;
;;;; A program is a list of forms: DEFUN, DEFMACRO, DEFVAR and the rest. The
;;;; words of the language are told by their names, whatever package they
;;;; are read in, as the assembler's are.
(defpackage #:xo-lisp
  (:use #:cl)
  (:nicknames #:xo)
  (:export #:compile-program #:compiled #:compiled-bytes #:compiled-assembly
           #:compiled-labels #:compiled-functions #:compiled-variables
           #:compiled-result
           #:read-program #:compile-rom #:check-program
           #:defprogram #:build-rom #:unknown-function
           ;; a program as text, and what is wrong with it and where
           #:check-text #:read-text #:problem #:problem-message
           #:problem-definition #:problem-start-line #:problem-start-column
           #:problem-end-line #:problem-end-column
           ;; words of the language that Common Lisp doesn't have
           #:move #:asm #:owned #:mutable #:defsprite #:sprite #:long
           ;; and those of the design that the compiler doesn't take yet
           #:resident #:together #:preload #:defsound #:deffont
           ;; what a program is refused with
           #:xo-lisp-error #:refusal-form #:refusal-definition #:refusal-place
           #:refusal-about #:refusal-message #:refusal-within
           #:malformed-form #:unknown-name #:type-mismatch
           #:used-after-move #:borrow-conflict #:move-missing #:borrow-outlives
           #:changed-capture
           #:recursion #:recursion-loop #:calls-too-deep #:calls-chain
           #:not-constant #:too-many #:too-big #:missing-character
           #:not-built #:bad-assembly #:bad-assembly-cause))
(in-package #:xo-lisp)

;;; --- Small things used everywhere ---------------------------------------

(defun named-p (thing &rest names)
  "Whether THING is a symbol with one of NAMES, in any package."
  (and (symbolp thing)
       (member (symbol-name thing) names :test #'string=)
       t))

(defun proper-list-p (thing)
  (and (listp thing) (handler-case (list-length thing) (error () nil)) t))
