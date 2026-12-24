;;;; Open a real window, play each example briefly and look at what it drew.
;;;; sbcl --non-interactive --load tests/desktop.lisp
(load (merge-pathnames "../setup.lisp" *load-truename*))
(asdf:load-system "lumen/examples")

(defpackage #:lumen/desktop-test
  (:use #:cl #:lumen))
(in-package #:lumen/desktop-test)

(defvar *colors* nil "How many different colors the last checked frame had.")

(defun count-colors ()
  (uiop:with-temporary-file (:pathname path)
    (lumen/gl:save-screenshot path)
    (with-open-file (in path :element-type '(unsigned-byte 8))
      (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8)))
            (colors (make-hash-table)))
        (read-sequence bytes in)
        ;; Skip the header: three lines.
        (loop with start = (loop with lines = 0
                                 for i from 0
                                 when (= 10 (aref bytes i)) do (incf lines)
                                 when (= lines 3) return (1+ i))
              for i from start below (- (length bytes) 2) by 3
              do (setf (gethash (logior (ash (aref bytes i) 16)
                                        (ash (aref bytes (+ i 1)) 8)
                                        (aref bytes (+ i 2)))
                                colors)
                       t))
        (hash-table-count colors)))))

(defmethod render :after ((game game) backend width height alpha)
  (declare (ignore width height alpha))
  (flush-batch backend (game-batch game))
  (setf *colors* (count-colors)))

(loop for (function least) in '((lumen/examples:quad 4)
                                (lumen/examples:sprites 100)
                                (lumen/examples:play 20))
      do (setf *colors* 0)
         (funcall function :max-frames 20 :vsync nil)
         (format t "~&~A drew ~D colors~%" function *colors*)
         (when (< *colors* least)
           (format t "Expected at least ~D.~%" least)
           (uiop:quit 1)))
