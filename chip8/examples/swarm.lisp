;;;; Swarm, in XO-Lisp. Bugs come in from the edges of the screen and make
;;;; for the ship, a few at first and more as the score goes up. W, A, S and D, or the arrows, move it, and it fires the
;;;; way it last moved. A bug that is shot is gone, and one that reaches
;;;; the ship ends the game. The bugs shot are counted at the top of the
;;;; screen. Any key starts a game, from the title or from the last score.
;;;;
;;;; Build it and run it from lumen's directory:
;;;;
;;;;     sbcl --load chip8/tools/xo-lisp.lisp chip8/examples/swarm.lisp
;;;;     sbcl --load chip8/run.lisp chip8/examples/swarm.ch8 xo-chip
;;;;
;;;; The bugs and the shots are structures in two lists, made as they come
;;;; and freed as they go: a bug where it is shot, a shot where it hits or
;;;; leaves the screen. Nothing says so but the lists they are kept in.
(in-package #:xo-lisp-user)

(defprogram swarm)

(defsprite ship
  ".#......"
  "###....."
  ".#......")

(defsprite bug-shape
  "#.#....."
  ".#......"
  "#.#.....")

;;; The letters of the title, five across and seven down.

(defsprite letter-s
  ".####..."
  "#......."
  "#......."
  ".###...."
  "....#..."
  "....#..."
  "####....")

(defsprite letter-w
  "#...#..."
  "#...#..."
  "#...#..."
  "#.#.#..."
  "#.#.#..."
  "##.##..."
  "#...#...")

(defsprite letter-a
  ".###...."
  "#...#..."
  "#...#..."
  "#####..."
  "#...#..."
  "#...#..."
  "#...#...")

(defsprite letter-r
  "####...."
  "#...#..."
  "#...#..."
  "####...."
  "#.#....."
  "#..#...."
  "#...#...")

(defsprite letter-m
  "#...#..."
  "##.##..."
  "#.#.#..."
  "#.#.#..."
  "#...#..."
  "#...#..."
  "#...#...")

(defstruct bug
  (x 0 :type (unsigned-byte 8))
  (y 0 :type (unsigned-byte 8)))

(defstruct shot
  (x 0 :type (unsigned-byte 8))
  (y 0 :type (unsigned-byte 8))
  (way 0 :type (unsigned-byte 8)))     ; 0 up, 1 right, 2 down, 3 left

(defvar *x* 30)            ; the ship, by its top left corner
(defvar *y* 14)
(defvar *way* 1)           ; the way it last moved, and fires
(defvar *bugs* nil)        ; a list of bugs
(defvar *shots* nil)       ; a list of shots
(defvar *score* 0)         ; the bugs shot, up to 99
(defvar *alive* t)
(defvar *time* 0)          ; turns since the game began, up to 255 and round

;;; Everything is drawn by turning its pixels over, so drawing it again
;;; where it is takes it off.

(defun draw-ship () (draw ship *x* *y*))
(defun draw-bug (bug) (draw bug-shape (bug-x bug) (bug-y bug)))
(defun draw-shot (shot) (draw-pixel (shot-x shot) (shot-y shot)))

;;; The top six rows are the score's, and nothing else goes there: what
;;; is drawn over it would turn its pixels off.

(defun draw-score ()
  (draw-digit (floor *score* 10) 54 0)
  (draw-digit (mod *score* 10) 59 0))

(defun count-bug ()
  "One more bug is shot."
  (when (< *score* 99)
    (draw-score)
    (incf *score*)
    (draw-score)))

(defun apart (a b)
  "How far A is from B."
  (if (> a b) (- a b) (- b a)))

(defun near-p (ax ay bx by)
  "Whether the squares of three by three at A and at B touch."
  (and (< (apart ax bx) 3) (< (apart ay by) 3)))

;;; --- The ship -----------------------------------------------------------

(defun move-ship ()
  (draw-ship)
  (cond ((key-down-p 5) (setq *way* 0) (when (> *y* 6) (decf *y*)))
        ((key-down-p 9) (setq *way* 1) (when (< *x* 61) (incf *x*)))
        ((key-down-p 8) (setq *way* 2) (when (< *y* 29) (incf *y*)))
        ((key-down-p 7) (setq *way* 3) (when (> *x* 0) (decf *x*))))
  (draw-ship))

(defun fire ()
  "A new shot, from the middle of the ship."
  (let ((shot (make-shot :x (+ *x* 1) :y (+ *y* 1) :way *way*)))
    (draw-shot shot)
    (push (move shot) *shots*)))

;;; --- The bugs -----------------------------------------------------------

(defun hatch ()
  "A new bug, somewhere on an edge of the screen."
  (let ((bug (if (= 0 (random 2))
                 (make-bug :x (random 62) :y (if (= 0 (random 2)) 6 29))
                 (make-bug :x (if (= 0 (random 2)) 0 61) :y (+ 6 (random 24))))))
    (draw-bug bug)
    (push (move bug) *bugs*)))

(defun step-bug (bug)
  "Move BUG one pixel nearer the ship."
  (declare (mutable bug))
  (draw-bug bug)
  (cond ((< (bug-x bug) *x*) (incf (bug-x bug)))
        ((> (bug-x bug) *x*) (decf (bug-x bug))))
  (cond ((< (bug-y bug) *y*) (incf (bug-y bug)))
        ((> (bug-y bug) *y*) (decf (bug-y bug))))
  (draw-bug bug)
  (when (near-p (bug-x bug) (bug-y bug) *x* *y*)
    (setq *alive* nil)))

(defun move-bugs ()
  (dolist (bug *bugs*)
    (step-bug bug)))

(defun swat (x y)
  "Take the first bug that is at X, Y out of the list and off the screen.
True if there was one."
  (let ((kept nil)
        (found nil))
    (loop (when (null *bugs*) (return))
          (let ((bug (pop *bugs*)))
            (cond ((and (not found) (near-p (bug-x bug) (bug-y bug) x y))
                   ;; The bug is let go of here, and so is freed.
                   (draw-bug bug)
                   (setq found t))
                  (t (push (move bug) kept)))))
    (setq *bugs* (move kept))
    found))

;;; --- The shots ----------------------------------------------------------

(defun fly (shot)
  "Move SHOT two pixels on. False if that takes it off the screen, or into
the rows of the score."
  (declare (mutable shot))
  (let ((x (shot-x shot))
        (y (shot-y shot)))
    (case (shot-way shot)
      (0 (if (< y 8) (return-from fly nil) (setf (shot-y shot) (- y 2))))
      (1 (if (> x 61) (return-from fly nil) (setf (shot-x shot) (+ x 2))))
      (2 (if (> y 29) (return-from fly nil) (setf (shot-y shot) (+ y 2))))
      (t (if (< x 2) (return-from fly nil) (setf (shot-x shot) (- x 2)))))
    t))

(defun move-shots ()
  "Move each shot on. One that leaves the screen or hits a bug is gone."
  (let ((kept nil))
    (loop (when (null *shots*) (return))
          (let ((shot (pop *shots*)))
            (draw-shot shot)
            (cond ((not (fly shot)))
                  ((swat (shot-x shot) (shot-y shot))
                   (count-bug)
                   (buzz 2))
                  (t (draw-shot shot)
                     (push (move shot) kept)))))
    (setq *shots* (move kept))))

;;; --- The game -----------------------------------------------------------

(defun start ()
  (clear-screen)
  (setq *x* 30
        *y* 14
        *way* 1
        *score* 0
        *alive* t
        *time* 0)
  ;; The bugs and the shots of the game before, if any, are freed here.
  (setq *bugs* nil
        *shots* nil)
  (draw-ship)
  (draw-score))

(defun hatching ()
  "How often a bug comes, as what the time is masked with: every thirty-two
turns to begin with, and oftener as the score goes up."
  (cond ((< *score* 10) 31)
        ((< *score* 30) 15)
        (t 7)))

(defun turn ()
  (setq *time* (logand (+ *time* 1) 255))
  (move-ship)
  (move-shots)
  (when (= 0 (logand *time* 1)) (move-bugs))
  (when (= 0 (logand *time* 7)) (fire))
  (when (= 0 (logand *time* (hatching))) (hatch)))

(defun show-score ()
  (clear-screen)
  (draw-digit (floor *score* 10) 26 13)
  (draw-digit (mod *score* 10) 32 13))

(defun show-title ()
  (clear-screen)
  (draw letter-s 15 5)
  (draw letter-w 22 5)
  (draw letter-a 29 5)
  (draw letter-r 36 5)
  (draw letter-m 43 5)
  ;; Three bugs, and the ship below them.
  (draw bug-shape 18 19)
  (draw bug-shape 30 16)
  (draw bug-shape 43 19)
  (draw ship 30 25))

(defun main ()
  (show-title)
  (wait-for-key)
  (loop
    (start)
    (loop (unless *alive* (return))
          (turn)
          (wait 2))
    (buzz 20)
    (show-score)
    (wait 30)
    (wait-for-key)))

(build-rom "swarm.ch8")
