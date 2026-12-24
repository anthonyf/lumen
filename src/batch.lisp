;;;; Sprite batcher. Sprites pile up in one float array and go to the GPU
;;;; together. Nothing in here should allocate per sprite.
;;;;
;;;; Each sprite is one record, and the GPU works out its four corners
;;;; (instancing). A corner is center +/- right +/- down, so rotation costs
;;;; the GPU nothing extra:
;;;;
;;;;   0-1    center x, y
;;;;   2-3    right: from the center to the middle of the right edge
;;;;   4-5    down: from the center to the middle of the bottom edge
;;;;   6-9    u0 v0 u1 v1
;;;;   10-13  r g b a
(in-package #:lumen)

(defconstant +floats-per-sprite+ 14)

;;; All access to the records goes through these three definitions. JavaScript can't
;;; look directly inside a WebAssembly GC array, so the web build may need a
;;; different kind of storage. If so, this is the only place to change.
(deftype float-storage () '(simple-array single-float (*)))

(defun make-float-storage (floats)
  (make-array floats :element-type 'single-float :initial-element 0f0))

;;; Declare STORAGE as VERTEX-STORAGE where you use this. A THE form in here
;;; would do it for you, but Clysm then checks the array's type on every access.
(defmacro vref (storage index)
  `(aref ,storage ,index))

(defstruct (batch (:constructor %make-batch))
  (data (make-float-storage 0) :type float-storage)
  (capacity 0 :type fixnum)             ; in sprites
  (sprites 0 :type fixnum)                ; waiting to be drawn
  (texture nil :type (or null texture))
  ;; the view: drawing coordinates are scaled, then shifted
  (scale 1f0 :type single-float)
  (left 0f0 :type single-float)
  (top 0f0 :type single-float)
  ;; per-frame counters
  (draw-calls 0 :type fixnum)
  (total-sprites 0 :type fixnum))

(defun make-batch (&key (capacity 16384))
  "CAPACITY is in sprites. A full batch is drawn and started again."
  (check-type capacity (integer 1 65536))
  (%make-batch :capacity capacity
               :data (make-float-storage (* capacity +floats-per-sprite+))))

(defun reset-batch (batch)
  "Forget queued sprites, the view and the counters. Called at the start of a
frame."
  (setf (batch-scale batch) 1f0
        (batch-left batch) 0f0
        (batch-top batch) 0f0
        (batch-sprites batch) 0
        (batch-texture batch) nil
        (batch-draw-calls batch) 0
        (batch-total-sprites batch) 0)
  batch)

(defun fit-view (batch width height view-width view-height)
  "From here to the end of the frame, draw in a space VIEW-WIDTH by
VIEW-HEIGHT, as large as fits in the middle of a WIDTH by HEIGHT screen."
  (let ((scale (min (/ width view-width) (/ height view-height))))
    (setf (batch-scale batch) scale
          (batch-left batch) (* 0.5f0 (- width (* scale view-width)))
          (batch-top batch) (* 0.5f0 (- height (* scale view-height))))
    batch))

(defun to-view (batch x y)
  "Turn a screen position, such as the pointer's, into view coordinates."
  (values (/ (- x (batch-left batch)) (batch-scale batch))
          (/ (- y (batch-top batch)) (batch-scale batch))))

(defun flush-batch (backend batch)
  "Draw whatever is queued, if anything."
  (when (plusp (batch-sprites batch))
    (draw-batch backend (batch-texture batch) batch)
    (incf (batch-draw-calls batch))
    (incf (batch-total-sprites batch) (batch-sprites batch))
    (setf (batch-sprites batch) 0)))

(defun draw-sprite (backend batch texture x y w h
                    &key (u0 0f0) (v0 0f0) (u1 1f0) (v1 1f0)
                      (r 1f0) (g 1f0) (b 1f0) (a 1f0)
                      (rotation 0f0))
  "Queue a W by H sprite with its top-left corner at X,Y.
U0..V1 pick a region of TEXTURE, R..A tint it, and ROTATION (radians,
clockwise on screen) turns it about its center. Flushes by itself when the
texture changes or the batch is full."
  (declare (type batch batch) (type texture texture)
           (type single-float x y w h u0 v0 u1 v1 r g b a)
           (type (single-float -1f5 1f5) rotation)
           (optimize (speed 3) (safety 1))
           #+sbcl (sb-ext:muffle-conditions sb-ext:compiler-note))
  (unless (and (eq texture (batch-texture batch))
               (< (batch-sprites batch) (batch-capacity batch)))
    (flush-batch backend batch)
    (setf (batch-texture batch) texture))
  (let* ((data (batch-data batch))
         (i (* (the (integer 0 65536) (batch-sprites batch))
               +floats-per-sprite+))
         ;; Clysm doesn't infer types from struct slots. Without the THEs, all
         ;; the arithmetic below is generic, and three times slower.
         (scale (the single-float (batch-scale batch)))
         (left (the single-float (batch-left batch)))
         (top (the single-float (batch-top batch)))
         (hw (* w 0.5f0 scale))
         (hh (* h 0.5f0 scale))
         (cx (+ left (* x scale) hw))
         (cy (+ top (* y scale) hh))
         (c 1f0)
         (s 0f0))
    (declare (type float-storage data) (type fixnum i)
             (type single-float scale left top hw hh cx cy c s))
    (unless (zerop rotation)
      (setf c (cos rotation)
            s (sin rotation)))
    (macrolet ((put (&rest values)
                 `(setf ,@(loop for value in values
                                for n from 0
                                append `((vref data (+ i ,n)) ,value)))))
      (put cx cy
           (* hw c) (* hw s)
           (- (* hh s)) (* hh c)
           u0 v0 u1 v1
           r g b a))
    (incf (batch-sprites batch))
    nil))
