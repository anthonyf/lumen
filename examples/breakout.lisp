;;;; Breakout. Drag, move the mouse or use the arrow keys; let go, click or
;;;; press Space to launch. Everything is measured in a 360 by 600 field that
;;;; is scaled to fit the screen.
(in-package #:lumen/examples)

(defconstant +field-width+ 360f0)
(defconstant +field-height+ 600f0)

(defconstant +columns+ 9)
(defconstant +rows+ 8)
(defconstant +brick-width+ 38f0)
(defconstant +brick-height+ 18f0)
(defconstant +bricks-left+ 9f0)
(defconstant +bricks-top+ 72f0)

(defconstant +paddle-width+ 64f0)
(defconstant +paddle-height+ 10f0)
(defconstant +paddle-y+ 520f0)          ; leaves room below for a thumb
(defconstant +ball-radius+ 5f0)

(defconstant +max-sparks+ 200)

(defclass breakout (game)
  ((font :accessor breakout-font)
   (disc :accessor breakout-disc)
   ;; :READY (ball on the paddle), :PLAYING or :OVER
   (state :initform :ready :accessor breakout-state)
   (state-time :initform 0f0 :accessor breakout-state-time)
   (score :initform 0 :accessor breakout-score)
   (best :initform 0 :accessor breakout-best)
   (lives :initform 3 :accessor breakout-lives)
   (level :initform 1 :accessor breakout-level)
   ;; Hits left for each brick, row by row; 0 is an empty space.
   (bricks :initform (make-array (* +rows+ +columns+) :initial-element 0)
           :reader breakout-bricks)
   (paddle :initform (/ +field-width+ 2) :accessor paddle-x) ; its center
   (old-paddle :initform (/ +field-width+ 2) :accessor old-paddle-x)
   (aiming :initform nil :accessor breakout-aiming-p)
   (x :initform 0f0 :accessor ball-x)
   (y :initform 0f0 :accessor ball-y)
   (old-x :initform 0f0 :accessor old-ball-x)
   (old-y :initform 0f0 :accessor old-ball-y)
   (vx :initform 0f0 :accessor ball-vx)
   (vy :initform 0f0 :accessor ball-vy)
   (speed :initform 0f0 :accessor ball-speed)
   (sounds :initform '() :accessor breakout-sounds) ; a plist by name
   (noises :initform '() :accessor breakout-noises) ; to play after this update
   (sparks :initform (loop repeat +max-sparks+ collect (make-spark))
           :reader breakout-sparks)))

;;; --- Sounds -------------------------------------------------------------

(defun make-sounds (backend)
  (loop for (name samples)
          in (list (list :brick (tone 0.12f0 520f0 560f0 :decay 22f0))
                   (list :strong (tone 0.10f0 300f0 280f0 :decay 26f0))
                   (list :wall (tone 0.05f0 200f0 180f0 :shape :sine :decay 30f0))
                   (list :paddle (tone 0.09f0 330f0 350f0 :decay 24f0))
                   (list :launch (tone 0.16f0 260f0 620f0 :decay 9f0))
                   (list :lost (tone 0.55f0 420f0 90f0 :decay 4f0))
                   (list :level (join-samples (tone 0.09f0 523f0 523f0 :decay 8f0)
                                              (tone 0.09f0 659f0 659f0 :decay 8f0)
                                              (tone 0.09f0 784f0 784f0 :decay 8f0)
                                              (tone 0.35f0 1047f0 1047f0 :decay 7f0)))
                   (list :over (join-samples (tone 0.18f0 392f0 392f0 :decay 6f0)
                                             (tone 0.18f0 330f0 330f0 :decay 6f0)
                                             (tone 0.60f0 262f0 250f0 :decay 4f0))))
        append (list name (make-sound backend samples))))

(defun noise (game name &optional (pitch 1f0))
  "Play the sound NAME when this update is done. The rules of the game don't
need to know about the backend, and two of the same at once become one."
  (pushnew (cons name pitch) (breakout-noises game) :key #'car))

(defun play-noises (game backend)
  (loop for (name . pitch) in (breakout-noises game)
        do (play-sound backend (getf (breakout-sounds game) name)
                       :volume 0.35f0 :pitch pitch))
  (setf (breakout-noises game) '()))

;;; --- Levels -------------------------------------------------------------

(defun brick-at-start (level row column)
  "How many hits the brick at ROW and COLUMN takes on LEVEL, or 0 for a gap."
  (let ((strong (if (and (> level 1) (= row 0)) 2 1)))
    (ecase (mod (1- level) 4)
      (0 (if (< row 6) strong 0))
      (1 (if (evenp (+ row column)) strong 0))
      (2 (if (<= (+ (abs (- column 4)) (abs (- row 3))) 4) strong 0))
      (3 (if (and (< row 7) (/= column 2) (/= column 6)) strong 0)))))

(defun change-state (game state)
  (setf (breakout-state game) state
        (breakout-state-time game) 0f0
        (breakout-aiming-p game) nil))

(defun start-level (game level)
  (setf (breakout-level game) level
        (ball-speed game) (min 420f0 (+ 270f0 (* 25f0 (1- level)))))
  (dotimes (row +rows+)
    (dotimes (column +columns+)
      (setf (aref (breakout-bricks game) (+ column (* row +columns+)))
            (brick-at-start level row column))))
  (change-state game :ready))

(defun new-game (game)
  (setf (breakout-score game) 0
        (breakout-lives game) 3)
  (start-level game 1))

;;; --- Sparks -------------------------------------------------------------

(defstruct spark
  (x 0f0 :type single-float) (y 0f0 :type single-float)
  (vx 0f0 :type single-float) (vy 0f0 :type single-float)
  (life 0f0 :type single-float)         ; 1 when new, gone at 0
  (row 0 :type fixnum))

(defun burst (game x y row)
  (let ((wanted 10))
    (dolist (spark (breakout-sparks game))
      (when (zerop wanted) (return))
      (when (<= (spark-life spark) 0f0)
        (decf wanted)
        (setf (spark-x spark) (+ x (- (random +brick-width+) (/ +brick-width+ 2)))
              (spark-y spark) y
              (spark-vx spark) (- (random 200f0) 100f0)
              (spark-vy spark) (- (random 160f0) 120f0)
              (spark-life spark) 1f0
              (spark-row spark) row)))))

(defun update-sparks (game dt)
  (dolist (spark (breakout-sparks game))
    (when (plusp (spark-life spark))
      (incf (spark-x spark) (* dt (spark-vx spark)))
      (incf (spark-y spark) (* dt (spark-vy spark)))
      (incf (spark-vy spark) (* dt 500f0))
      (decf (spark-life spark) (* dt 1.8f0)))))

;;; --- The ball -----------------------------------------------------------

(defun brick-touching (game x y)
  "The index of a brick that a ball at X,Y overlaps, or NIL."
  (flet ((cell (position start size)
           (floor (- position start) size)))
    (loop for row from (cell (- y +ball-radius+) +bricks-top+ +brick-height+)
            to (cell (+ y +ball-radius+) +bricks-top+ +brick-height+)
          do (when (< -1 row +rows+)
               (loop for column
                     from (cell (- x +ball-radius+) +bricks-left+ +brick-width+)
                       to (cell (+ x +ball-radius+) +bricks-left+ +brick-width+)
                     for index = (+ column (* row +columns+))
                     do (when (and (< -1 column +columns+)
                                   (plusp (aref (breakout-bricks game) index)))
                          (return-from brick-touching index)))))))

(defun hit-brick (game index)
  (multiple-value-bind (row column) (floor index +columns+)
    (incf (breakout-score game) (* 10 (- +rows+ row)))
    (when (plusp (decf (aref (breakout-bricks game) index)))
      (noise game :strong)
      (return-from hit-brick))
    ;; Higher rows sound higher, up a scale.
    (noise game :brick (nth (- +rows+ row 1)
                            '(0.75f0 0.84f0 1f0 1.12f0 1.26f0 1.5f0 1.68f0 2f0)))
    (burst game
           (+ +bricks-left+ (* (+ column 0.5f0) +brick-width+))
           (+ +bricks-top+ (* (+ row 0.5f0) +brick-height+))
           row)))

(defun aim-ball (game angle)
  "Send the ball up, ANGLE radians to the right of straight up."
  (setf (ball-vx game) (* (ball-speed game) (sin angle))
        (ball-vy game) (- (* (ball-speed game) (cos angle)))))

(defun bounce-off-paddle (game)
  "Where the ball lands on the paddle decides where it goes, up to 60 degrees
from straight up. So it can never end up going sideways forever."
  (let* ((reach (+ (/ +paddle-width+ 2) +ball-radius+))
         (offset (/ (- (ball-x game) (paddle-x game)) reach)))
    (when (and (plusp (ball-vy game))
               (<= -1f0 offset 1f0)
               (<= +paddle-y+ (+ (ball-y game) +ball-radius+)
                   (+ +paddle-y+ +paddle-height+ (* 2 +ball-radius+))))
      (setf (ball-speed game) (min 520f0 (+ (ball-speed game) 4f0))
            (ball-y game) (- +paddle-y+ +ball-radius+))
      (aim-ball game (* offset (/ (float pi 1f0) 3)))
      (noise game :paddle))))

(defun move-ball (game dt)
  "Move in steps shorter than the ball, one axis at a time, so it can't pass
through anything and each hit has a clear side."
  (let* ((steps (ceiling (* (ball-speed game) dt) 4f0))
         (dt (/ dt steps)))
    (dotimes (step steps)
      (let* ((x (+ (ball-x game) (* dt (ball-vx game))))
             (brick (brick-touching game x (ball-y game))))
        (cond (brick
               (hit-brick game brick)
               (setf (ball-vx game) (- (ball-vx game))))
              ((< x +ball-radius+)
               (noise game :wall)
               (setf (ball-x game) +ball-radius+
                     (ball-vx game) (abs (ball-vx game))))
              ((> x (- +field-width+ +ball-radius+))
               (noise game :wall)
               (setf (ball-x game) (- +field-width+ +ball-radius+)
                     (ball-vx game) (- (abs (ball-vx game)))))
              (t (setf (ball-x game) x))))
      (let* ((y (+ (ball-y game) (* dt (ball-vy game))))
             (brick (brick-touching game (ball-x game) y)))
        (cond (brick
               (hit-brick game brick)
               (setf (ball-vy game) (- (ball-vy game))))
              ((< y (+ 40f0 +ball-radius+)) ; just under the score
               (noise game :wall)
               (setf (ball-y game) (+ 40f0 +ball-radius+)
                     (ball-vy game) (abs (ball-vy game))))
              (t (setf (ball-y game) y))))
      (bounce-off-paddle game))))

(defun put-ball-on-paddle (game)
  (setf (ball-x game) (paddle-x game)
        (ball-y game) (- +paddle-y+ +ball-radius+)))

;;; --- Game ---------------------------------------------------------------

(defun move-paddle (game backend dt)
  (setf (old-paddle-x game) (paddle-x game))
  (let ((x (paddle-x game)))
    (when (key-down-p backend :left) (decf x (* 460f0 dt)))
    (when (key-down-p backend :right) (incf x (* 460f0 dt)))
    (when (or (pointer-moved-p backend) (pointer-down-p backend))
      (let ((target (to-view (game-batch game)
                             (pointer-x backend) (pointer-y backend)))
            (reach (* 1800f0 dt)))      ; fast, but not a jump
        (setf x (max (- x reach) (min (+ x reach) target)))))
    (let ((half (/ +paddle-width+ 2)))
      (setf (paddle-x game) (max half (min (- +field-width+ half) x))))))

(defun released-p (game backend)
  "True when a press that began in this state has just ended. Launching on
release lets a player put a finger down and aim first."
  (when (pointer-pressed-p backend)
    (setf (breakout-aiming-p game) t))
  (when (and (breakout-aiming-p game) (not (pointer-down-p backend)))
    (setf (breakout-aiming-p game) nil)
    t))

(defmethod setup ((game breakout) backend)
  (setf (breakout-font game) (make-font backend)
        (breakout-disc game)
        (make-texture backend 32 32
                      (make-pixels 32 32
                                   (lambda (x y)
                                     (let ((d (sqrt (+ (expt (- x 15.5) 2)
                                                       (expt (- y 15.5) 2)))))
                                       (values 255 255 255
                                               (round (* 255 (max 0 (min 1 (- 16 d))))))))))
        *random-state* (make-random-state t))
  (setf (breakout-sounds game) (make-sounds backend))
  (new-game game)
  (put-ball-on-paddle game))

(defmethod update ((game breakout) backend dt)
  (when (key-down-p backend :escape) (quit backend))
  (incf (breakout-state-time game) dt)
  (move-paddle game backend dt)
  (update-sparks game dt)
  (setf (old-ball-x game) (ball-x game)
        (old-ball-y game) (ball-y game))
  (let ((go (or (released-p game backend) (key-pressed-p backend :space))))
    (ecase (breakout-state game)
      (:ready
       (put-ball-on-paddle game)
       (when go
         (noise game :launch)
         (aim-ball game (- (random 0.8f0) 0.4f0))
         (change-state game :playing)))
      (:playing
       (move-ball game dt)
       (cond ((every #'zerop (breakout-bricks game))
              (noise game :level)
              (start-level game (1+ (breakout-level game))))
             ((> (ball-y game) (+ +field-height+ +ball-radius+))
              (decf (breakout-lives game))
              (setf (breakout-best game)
                    (max (breakout-best game) (breakout-score game)))
              (cond ((plusp (breakout-lives game))
                     (noise game :lost)
                     (change-state game :ready))
                    (t (noise game :over)
                       (change-state game :over))))))
      (:over
       ;; A short wait, so a last desperate swipe doesn't skip the score.
       (when (and go (> (breakout-state-time game) 0.7f0))
         (new-game game)))))
  (play-noises game backend))

;;; --- Drawing ------------------------------------------------------------

(defun row-color (row)
  (values-list (nth (mod row 8) '((0.96f0 0.38f0 0.42f0) (0.98f0 0.58f0 0.32f0)
                                  (0.98f0 0.80f0 0.36f0) (0.52f0 0.84f0 0.45f0)
                                  (0.32f0 0.80f0 0.76f0) (0.38f0 0.62f0 0.96f0)
                                  (0.62f0 0.50f0 0.96f0) (0.90f0 0.48f0 0.84f0)))))

(defun draw-bricks (game backend batch font)
  (dotimes (index (length (breakout-bricks game)))
    (let ((hits (aref (breakout-bricks game) index)))
      (when (plusp hits)
        (multiple-value-bind (row column) (floor index +columns+)
          (multiple-value-bind (r g b) (row-color row)
            (let ((x (+ +bricks-left+ 1f0 (* column +brick-width+)))
                  (y (+ +bricks-top+ 1f0 (* row +brick-height+)))
                  (w (- +brick-width+ 2f0))
                  (h (- +brick-height+ 2f0)))
              (draw-rect backend batch font x y w h :r r :g g :b b)
              ;; Light above and shade below. A bright rim means two hits.
              (draw-rect backend batch font x y w 2f0 :a 0.35f0)
              (draw-rect backend batch font x (+ y h -2f0) w 2f0
                         :r 0f0 :g 0f0 :b 0f0 :a 0.25f0)
              (when (> hits 1)
                (draw-rect backend batch font (+ x 4f0) (+ y 4f0)
                           (- w 8f0) (- h 8f0) :a 0.65f0)))))))))

(defun draw-message (game backend batch font)
  (flet ((say (string y size &optional (a 1f0))
           (draw-text backend batch font string (/ +field-width+ 2) y size
                      :align :center :a a)))
    (let ((blink (if (< (mod (breakout-state-time game) 1f0) 0.65f0) 1f0 0.25f0)))
      (case (breakout-state game)
        (:ready
         (say (format nil "LEVEL ~D" (breakout-level game)) 330f0 4f0)
         (say "DRAG TO AIM, LET GO TO LAUNCH" 380f0 1.6f0 blink))
        (:over
         (say "GAME OVER" 310f0 5f0)
         (say (format nil "SCORE ~D   BEST ~D" (breakout-score game)
                      (breakout-best game))
              365f0 2f0)
         (say "TAP TO PLAY AGAIN" 400f0 1.6f0 blink))))))

(defmethod render ((game breakout) backend width height alpha)
  (let ((batch (game-batch game))
        (font (breakout-font game))
        (disc (breakout-disc game)))
    (flet ((between (old new) (+ old (* alpha (- new old)))))
      (clear-screen backend 0.03f0 0.03f0 0.06f0)
      (fit-view batch width height +field-width+ +field-height+)
      (draw-rect backend batch font 0f0 40f0 +field-width+ (- +field-height+ 40f0)
                 :r 0.07f0 :g 0.08f0 :b 0.14f0)
      (draw-text backend batch font (format nil "~D" (breakout-score game))
                 10f0 14f0 2f0)
      (draw-text backend batch font (format nil "LEVEL ~D" (breakout-level game))
                 (/ +field-width+ 2) 14f0 2f0 :align :center :a 0.6f0)
      (draw-bricks game backend batch font)
      (dolist (spark (breakout-sparks game))
        (when (plusp (spark-life spark))
          (multiple-value-bind (r g b) (row-color (spark-row spark))
            (draw-rect backend batch font (spark-x spark) (spark-y spark) 4f0 4f0
                       :r r :g g :b b :a (spark-life spark)))))
      (let ((x (- (between (old-paddle-x game) (paddle-x game))
                  (/ +paddle-width+ 2))))
        (draw-rect backend batch font x +paddle-y+ +paddle-width+ +paddle-height+
                   :r 0.85f0 :g 0.90f0 :b 1f0)
        (draw-rect backend batch font x (+ +paddle-y+ 7f0) +paddle-width+ 3f0
                   :r 0f0 :g 0f0 :b 0f0 :a 0.25f0))
      (draw-message game backend batch font)
      ;; Round things last, so there's only one change of texture.
      (flet ((ball (x y radius)
               (draw-sprite backend batch disc (- x radius) (- y radius)
                            (* 2 radius) (* 2 radius))))
        (dotimes (life (breakout-lives game))
          (ball (- +field-width+ 15f0 (* life 15f0)) 21f0 5f0))
        (unless (eq (breakout-state game) :over)
          (ball (between (old-ball-x game) (ball-x game))
                (between (old-ball-y game) (ball-y game))
                +ball-radius+))))))
