;;;; Sprite batcher. Quads pile up in one float array and go to the GPU
;;;; together. Nothing in here should allocate per sprite.
(in-package #:lumen)

(defconstant +floats-per-vertex+ 8)     ; x y u v r g b a
(defconstant +floats-per-quad+ (* 4 +floats-per-vertex+))

;;; All vertex access goes through these three definitions. JavaScript can't
;;; look directly inside a WebAssembly GC array, so the web build may need a
;;; different kind of storage. If so, this is the only place to change.
(deftype vertex-storage () '(simple-array single-float (*)))

(defun make-vertex-storage (floats)
  (make-array floats :element-type 'single-float :initial-element 0f0))

;;; Declare STORAGE as VERTEX-STORAGE where you use this. A THE form in here
;;; would do it for you, but Clysm then checks the array's type on every access.
(defmacro vref (storage index)
  `(aref ,storage ,index))

(defstruct (batch (:constructor %make-batch))
  (data (make-vertex-storage 0) :type vertex-storage)
  (capacity 0 :type fixnum)             ; in quads
  (quads 0 :type fixnum)                ; waiting to be drawn
  (texture nil :type (or null texture))
  ;; per-frame counters
  (draw-calls 0 :type fixnum)
  (total-quads 0 :type fixnum))

(defun make-batch (&key (capacity 4096))
  "CAPACITY is in quads. The limit keeps vertex indices within 16 bits."
  (check-type capacity (integer 1 16384))
  (%make-batch :capacity capacity
               :data (make-vertex-storage (* capacity +floats-per-quad+))))

(defun reset-batch (batch)
  "Forget queued quads and zero the counters. Called at the start of a frame."
  (setf (batch-quads batch) 0
        (batch-texture batch) nil
        (batch-draw-calls batch) 0
        (batch-total-quads batch) 0)
  batch)

(defun flush-batch (backend batch)
  "Draw whatever is queued, if anything."
  (when (plusp (batch-quads batch))
    (draw-batch backend (batch-texture batch) batch)
    (incf (batch-draw-calls batch))
    (incf (batch-total-quads batch) (batch-quads batch))
    (setf (batch-quads batch) 0)))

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
               (< (batch-quads batch) (batch-capacity batch)))
    (flush-batch backend batch)
    (setf (batch-texture batch) texture))
  (let* ((data (batch-data batch))
         (i (* (the (integer 0 16384) (batch-quads batch))
               +floats-per-quad+))
         (hw (* w 0.5f0))
         (hh (* h 0.5f0))
         (cx (+ x hw))
         (cy (+ y hh))
         (c 1f0)
         (s 0f0))
    (declare (type vertex-storage data) (type fixnum i)
             (type single-float c s))
    (unless (zerop rotation)
      (setf c (cos rotation)
            s (sin rotation)))
    (macrolet ((vertex (n dx dy u v)
                 `(let ((dx ,dx) (dy ,dy)
                        (j (+ i ,(* n +floats-per-vertex+))))
                    (declare (type fixnum j))
                    (setf (vref data j)       (+ cx (- (* dx c) (* dy s)))
                          (vref data (+ j 1)) (+ cy (* dx s) (* dy c))
                          (vref data (+ j 2)) ,u
                          (vref data (+ j 3)) ,v
                          (vref data (+ j 4)) r
                          (vref data (+ j 5)) g
                          (vref data (+ j 6)) b
                          (vref data (+ j 7)) a))))
      (vertex 0 (- hw) (- hh) u0 v0)    ; top left
      (vertex 1 hw     (- hh) u1 v0)    ; top right
      (vertex 2 hw     hh     u1 v1)    ; bottom right
      (vertex 3 (- hw) hh     u0 v1))   ; bottom left
    (incf (batch-quads batch))
    nil))
