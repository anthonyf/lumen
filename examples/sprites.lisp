;;;; 10,000 bouncing sprites through the batcher.
;;;; Hold Up or Down to change how many. Esc quits.
(in-package #:lumen/examples)

(defconstant +max-sprites+ 100000)

(deftype floats () '(simple-array single-float (*)))

(defun random-floats (low high)
  (let ((array (make-array +max-sprites+ :element-type 'single-float)))
    (dotimes (i +max-sprites+ array)
      (setf (aref array i) (+ low (random (- high low)))))))

(defclass sprites-game (game)
  ((texture :accessor sprites-texture)
   (count :initarg :count :initform 10000 :type fixnum :accessor sprites-count)
   (width :initform 960f0 :accessor sprites-width)
   (height :initform 540f0 :accessor sprites-height)
   ;; One array per field: no object per sprite, so nothing for the GC to trace.
   (xs :initform (random-floats 0f0 940f0) :reader sprites-xs)
   (ys :initform (random-floats 0f0 520f0) :reader sprites-ys)
   (vxs :initform (random-floats -120f0 120f0) :reader sprites-vxs)
   (vys :initform (random-floats -120f0 120f0) :reader sprites-vys)
   (hues :initform (random-floats 0.3f0 1f0) :reader sprites-hues)))

(defconstant +size+ 16f0)

(defmethod setup ((game sprites-game) backend)
  (setf (sprites-texture game)           ; a soft white disc
        (make-texture backend 16 16
                      (make-pixels 16 16
                                   (lambda (x y)
                                     (let ((d (sqrt (+ (expt (- x 7.5) 2)
                                                       (expt (- y 7.5) 2)))))
                                       (values 255 255 255
                                               (round (* 255 (max 0 (min 1 (- 7.5 d))))))))))))

(defun move (positions velocities count limit dt)
  (declare (type floats positions velocities) (type fixnum count)
           (type single-float limit dt) (optimize (speed 3)))
  (dotimes (i (min count (length positions)))
    (let ((p (+ (aref positions i) (* (aref velocities i) dt))))
      (cond ((< p 0f0)
             (setf p 0f0
                   (aref velocities i) (abs (aref velocities i))))
            ((> p limit)
             (setf p limit
                   (aref velocities i) (- (abs (aref velocities i))))))
      (setf (aref positions i) p))))

(defmethod update ((game sprites-game) backend dt)
  (when (key-down-p backend :escape) (quit backend))
  (when (key-down-p backend :up)
    (setf (sprites-count game) (min +max-sprites+ (+ (sprites-count game) 250))))
  (when (key-down-p backend :down)
    (setf (sprites-count game) (max 0 (- (sprites-count game) 250))))
  (let ((count (sprites-count game)))
    (move (sprites-xs game) (sprites-vxs game) count
          (max 0f0 (- (sprites-width game) +size+)) dt)
    (move (sprites-ys game) (sprites-vys game) count
          (max 0f0 (- (sprites-height game) +size+)) dt)))

(defun draw-sprites (backend batch texture count xs ys vxs vys hues ahead)
  (declare (type floats xs ys vxs vys hues) (type fixnum count)
           (type single-float ahead))
  (dotimes (i count)
    (let ((hue (aref hues i)))
      ;; AHEAD nudges sprites along their path to where they are "now".
      (draw-sprite backend batch texture
                   (+ (aref xs i) (* ahead (aref vxs i)))
                   (+ (aref ys i) (* ahead (aref vys i)))
                   +size+ +size+
                   :r hue :g (- 1.3f0 hue) :b 1f0 :a 0.8f0))))

(defmethod render ((game sprites-game) backend width height alpha)
  (setf (sprites-width game) width
        (sprites-height game) height)
  (clear-screen backend 0.05f0 0.05f0 0.08f0)
  (draw-sprites backend (game-batch game) (sprites-texture game)
                (sprites-count game)
                (sprites-xs game) (sprites-ys game)
                (sprites-vxs game) (sprites-vys game)
                (sprites-hues game) (* alpha +step+)))
