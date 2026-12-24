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
      (check "center, axes, UVs and tint"
             (every #'near (record batch 0)
                    '(12f0 23f0 2f0 0f0 0f0 3f0
                      0f0 0f0 0.5f0 1f0 0.25f0 1f0 1f0 1f0)))
      (reset-batch batch)
      (draw-sprite b batch one 0f0 0f0 4f0 2f0 :rotation (float (/ pi 2) 1f0))
      (check "a quarter turn points right down and down left"
             (every #'near (record batch 0) '(2f0 1f0 0f0 2f0 -1f0 0f0)))
      (reset-batch batch)
      (flet ((put (texture n)
               (loop repeat n do (draw-sprite b batch texture 0f0 0f0 1f0 1f0))))
        (put one 6) (put two 1) (put one 1)
        (flush-batch b batch)
        (check "flushes when full and when the texture changes"
               (equal (reverse (draws b)) '((1 . 4) (1 . 2) (2 . 1) (1 . 1))))
        (check "counters" (and (= 4 (batch-draw-calls batch))
                               (= 8 (batch-total-sprites batch))))
        (setf (draws b) '())
        (flush-batch b batch)
        (check "an empty flush draws nothing" (null (draws b)))))
    (let* ((b (make-instance 'fake-backend)) (batch (make-batch :capacity 64))
           (font (make-font b)))
      (fit-view batch 400f0 300f0 100f0 100f0) ; 3x, with 50 spare on each side
      (draw-rect b batch font 10f0 10f0 20f0 20f0)
      (check "a fitted view scales and centers"
             (every #'near (subseq (record batch 0) 0 6)
                    '(110f0 60f0 30f0 0f0 0f0 30f0)))
      (check "TO-VIEW undoes it"
             (equal (multiple-value-list (to-view batch 110f0 60f0)) '(20f0 20f0)))
      (reset-batch batch)
      (draw-text b batch font "Hi 5" 100f0 0f0 2f0 :align :right)
      (check "text skips spaces and aligns right"
             (and (= 3 (batch-sprites batch))
                  (near 100f0 (let ((r (record batch 2))) (+ (first r) (third r)))))))
    (let ((b (make-instance 'fake-backend)) (g (make-instance 'counting-game)))
      (loop repeat 288 do (frame g b (/ 1f0 144f0)))
      (check "about 120 updates in 2 s at 144 Hz" (<= 119 (updates g) 121))
      (setf (updates g) 0)
      (frame g b 10f0)
      (check "a long stall is capped" (<= (updates g) 16)))
    (let ((b (make-instance 'fake-backend)) (seen '()))
      (flet ((look () (push (list (key-pressed-p b :space) (key-down-p b :space)
                                  (pointer-pressed-p b) (pointer-down-p b))
                            seen)))
        (note-key b :space t) (note-key b :space nil) ; a tap within one frame
        (note-pointer b 3 4 :down)
        (look) (lumen::end-input b)
        (note-key b :space t) (note-key b :space t)   ; held, repeating
        (look) (lumen::end-input b)
        (note-key b :space t) (note-pointer b 5 6 :up)
        (look))
      (check "presses are seen once, and quick taps aren't lost"
             (equal (reverse seen)
                    '((t nil t t) (t t nil t) (nil t nil nil))))
      (check "pointer position" (and (= 5 (pointer-x b)) (= 6 (pointer-y b)))))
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
