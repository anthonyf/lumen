;;;; Core tests with a fake backend that only records draw calls.
(defpackage #:lumen/tests
  (:use #:cl #:lumen)
  (:export #:run-tests))
(in-package #:lumen/tests)

(defclass fake-backend ()
  ((draws :initform '() :accessor draws)))   ; (texture-id . quads), newest first

(defmethod begin-frame ((b fake-backend)) (values 100f0 100f0))
(defmethod present ((b fake-backend)))
(defmethod draw-batch ((b fake-backend) texture batch)
  (push (cons (texture-id texture) (batch-quads batch)) (draws b)))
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

(defun vertex (batch n)
  (let ((i (* n +floats-per-vertex+)))
    (coerce (subseq (batch-data batch) i (+ i +floats-per-vertex+)) 'list)))

(defmacro check (name form)
  `(let ((ok ,form))
     (format t "~:[FAIL~;ok  ~] ~A~%" ok ,name)
     (unless ok (incf failures))))

(defun run-tests ()
  (let ((failures 0))
    (let* ((b (make-instance 'fake-backend))
           (batch (make-batch :capacity 4))
           (one (tex b 1)) (two (tex b 2)))
      (draw-sprite b batch one 10f0 20f0 4f0 6f0 :u1 0.5f0 :r 0.25f0)
      (check "corners, UVs and tint"
             (and (every #'near (vertex batch 0) '(10f0 20f0 0f0 0f0 0.25f0 1f0 1f0 1f0))
                  (every #'near (vertex batch 2) '(14f0 26f0 0.5f0 1f0 0.25f0 1f0 1f0 1f0))))
      (reset-batch batch)
      (draw-sprite b batch one 0f0 0f0 2f0 2f0 :rotation (float (/ pi 2) 1f0))
      (check "a quarter turn moves top left to top right"
             (every #'near (subseq (vertex batch 0) 0 2) '(2f0 0f0)))
      (reset-batch batch)
      (flet ((put (texture n)
               (loop repeat n do (draw-sprite b batch texture 0f0 0f0 1f0 1f0))))
        (put one 6) (put two 1) (put one 1)
        (flush-batch b batch)
        (check "flushes when full and when the texture changes"
               (equal (reverse (draws b)) '((1 . 4) (1 . 2) (2 . 1) (1 . 1))))
        (check "counters" (and (= 4 (batch-draw-calls batch))
                               (= 8 (batch-total-quads batch))))
        (setf (draws b) '())
        (flush-batch b batch)
        (check "an empty flush draws nothing" (null (draws b)))))
    (let ((b (make-instance 'fake-backend)) (g (make-instance 'counting-game)))
      (loop repeat 288 do (frame g b (/ 1f0 144f0)))
      (check "about 120 updates in 2 s at 144 Hz" (<= 119 (updates g) 121))
      (setf (updates g) 0)
      (frame g b 10f0)
      (check "a long stall is capped" (<= (updates g) 16)))
    (check "wrong pixel count is rejected"
           (handler-case
               (progn (make-texture (make-instance 'fake-backend) 2 2
                                    (make-array 4 :element-type '(unsigned-byte 8)))
                      nil)
             (error () t)))
    (check "shader headers"
           (and (eql 0 (search "#version 330 core" (sprite-shader :vertex :gl33)))
                (eql 0 (search "#version 300 es" (sprite-shader :fragment :webgl2)))))
    (when (plusp failures) (error "~D test~:P failed." failures))
    t))
