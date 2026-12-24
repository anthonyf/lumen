;;;; Run with (asdf:test-system "lumen").
(in-package #:lumen/tests)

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
      (check "FROM-VIEW goes the other way"
             (equal (multiple-value-list (from-view batch 20f0 20f0))
                    '(110f0 60f0)))
      (note-pointer b 110 60)
      (check "the pointer is found in view coordinates"
             (and (pointer-inside-p b batch 10f0 10f0 20f0 20f0)
                  (not (pointer-inside-p b batch 30f0 10f0 20f0 20f0))))
      (reset-batch batch)
      (draw-button b batch font "OK" 0f0 0f0 40f0 20f0 :size 2f0)
      (check "a button is a rectangle with its label in the middle"
             (and (= 3 (batch-sprites batch))
                  ;; "OK" is 22 wide and 14 tall at this size.
                  (near 9f0 (let ((r (record batch 1))) (- (first r) (third r))))
                  (near 3f0 (let ((r (record batch 1))) (- (second r) (sixth r))))))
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
        (note-pointer b 3 4 :down) (note-pointer b 30 40) (note-pointer b 30 40 :up)
        (check "where the pointer went down is kept when it moves on at once"
               (and (pointer-pressed-p b)
                    (= 3 (pointer-pressed-x b)) (= 4 (pointer-pressed-y b))
                    (= 40 (pointer-y b))))
        (lumen::end-input b)
        (let ((batch (make-batch :capacity 4)))
          (fit-view batch 200f0 100f0 200f0 100f0)
          (note-pointer b 10 10 :down) (note-pointer b 150 50) (note-pointer b 150 50 :up)
          (check "a press counts for where it went down, not where it went"
                 (and (pressed-inside-p b batch 0 0 20 20)
                      (not (pressed-inside-p b batch 140 40 20 20))))
          (lumen::end-input b)
          (check "and only for one update" (not (pressed-inside-p b batch 0 0 20 20))))
        (note-scroll b 1.5) (note-scroll b 1)
        (check "the wheel adds up until an update has seen it"
               (= 2.5 (pointer-scroll b)))
        (lumen::end-input b)
        (check "and then starts again" (zerop (pointer-scroll b)))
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
    (let ((samples (tone 0.1f0 440f0 440f0 :decay 0f0 :shape :sine)))
      (check "a tone has the right length, pitch and quiet ends"
             (and (= 2205 (length samples))
                  (zerop (aref samples 0))
                  (zerop (aref samples 2204))
                  ;; 44 cycles cross zero 88 times
                  (<= 86 (loop for i from 1 below 2205
                               count (minusp (* (aref samples i)
                                                (aref samples (1- i)))))
                      89))))
    (check "wrong pixel count is rejected"
           (handler-case
               (progn (make-texture (make-instance 'fake-backend) 2 2
                                    (make-array 4 :element-type '(unsigned-byte 8)))
                      nil)
             (error () t)))
    (check "shader headers"
           (and (eql 0 (search "#version 330 core" (sprite-shader :vertex :gl33)))
                (eql 0 (search "#version 300 es" (sprite-shader :fragment :webgl2)))))
    (multiple-value-bind (game fault draws) (play-breakout)
      (check "Breakout: the ball stays in play" (null fault))
      (check "Breakout: a good player clears levels"
             (> (funcall (ex "BREAKOUT-LEVEL") game) 2))
      (check "Breakout: two draw calls per frame" (<= draws 2)))
    (check "Breakout: a player who never moves loses, and can start again"
           (let ((game (play-breakout :minutes 3 :skill 0f0)))
             (plusp (funcall (ex "BREAKOUT-BEST") game))))
    (when (plusp failures) (error "~D test~:P failed." failures))
    t))
