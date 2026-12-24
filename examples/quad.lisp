;;;; One textured quad. Esc quits. Portable: no backend is named here.
(defpackage #:lumen/examples
  (:use #:cl #:lumen)
  (:export #:quad-game #:sprites-game #:breakout
           #:quad #:sprites #:play))
(in-package #:lumen/examples)

(defun make-pixels (width height function)
  "RGBA bytes. FUNCTION maps x and y to four values from 0 to 255."
  (let ((pixels (make-array (* 4 width height)
                            :element-type '(unsigned-byte 8))))
    (dotimes (y height pixels)
      (dotimes (x width)
        (loop for value in (multiple-value-list (funcall function x y))
              for i from (* 4 (+ x (* y width)))
              do (setf (aref pixels i) value))))))

(defclass quad-game (game)
  ((texture :accessor quad-texture)
   (angle :initform 0f0 :accessor quad-angle)))

(defmethod setup ((game quad-game) backend)
  ;; A checkerboard with a red top-left square, so a flipped image is obvious.
  (setf (quad-texture game)
        (make-texture backend 8 8
                      (make-pixels 8 8
                                   (lambda (x y)
                                     (cond ((and (< x 2) (< y 2))
                                            (values 230 60 60 255))
                                           ((evenp (+ x y))
                                            (values 240 240 240 255))
                                           (t (values 60 90 160 255))))))))

(defmethod update ((game quad-game) backend dt)
  (when (key-down-p backend :escape) (quit backend))
  (setf (quad-angle game)
        (mod (+ (quad-angle game) (* dt 0.5f0)) (float (* 2 pi) 1f0))))

(defmethod render ((game quad-game) backend width height alpha)
  (declare (ignore alpha))
  (clear-screen backend 0.08f0 0.09f0 0.12f0)
  (draw-sprite backend (game-batch game) (quad-texture game)
               (- (/ width 2) 128f0) (- (/ height 2) 128f0) 256f0 256f0
               :rotation (quad-angle game)))
