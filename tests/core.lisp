;;;; Core tests with a fake backend that only records draw calls.
(defpackage #:lumen/tests
  (:use #:cl #:lumen)
  (:export #:run-tests))
(in-package #:lumen/tests)

(defclass fake-backend (backend)
  ((draws :initform '() :accessor draws)))   ; (texture-id . sprites), newest first

(defmethod begin-frame ((b fake-backend)) (values 100f0 100f0))
(defmethod present ((b fake-backend)))
(defmethod draw-batch ((b fake-backend) texture batch)
  (push (cons (texture-id texture) (batch-sprites batch)) (draws b)))
(defmethod make-texture ((b fake-backend) width height pixels)
  (new-texture :id (aref pixels 0) :width width :height height))

(defun tex (backend id)
  (make-texture backend 1 1
                (make-array 4 :element-type '(unsigned-byte 8)
                              :initial-element id)))

(defclass counting-game (game) ((updates :initform 0 :accessor updates)))
(defmethod update ((g counting-game) backend dt) (incf (updates g)))
(defmethod render ((g counting-game) backend width height alpha)
  (assert (<= 0f0 alpha 1f0)))

(defun near (a b) (< (abs (- a b)) 1f-3))

(defun record (batch n)
  (let ((i (* n +floats-per-sprite+)))
    (coerce (subseq (batch-data batch) i (+ i +floats-per-sprite+)) 'list)))
