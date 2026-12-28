;;;; Swarm, in XO-Lisp. Bugs come in from the edges of the field and make
;;;; for the ship, one at a time at first and more as the score goes up.
;;;; W, A, S and D, or the arrows, move the ship, and it fires the way it
;;;; last moved. A bug that is shot is gone, and one that reaches the ship
;;;; ends the game. The bugs shot are counted beside the field. Any key
;;;; starts a game, from the title or from where the last one ended.
;;;;
;;;; Build it and run it from lumen's directory:
;;;;
;;;;     sbcl --load chip8/tools/xo-lisp.lisp chip8/examples/swarm.lisp
;;;;     sbcl --load chip8/run.lisp chip8/examples/swarm.ch8 xo-chip
;;;;
;;;; The game is played on the screen of 128 by 64, in a field of 96 by 64
;;;; at its left, with the score to the right of it. The ship, its shots
;;;; and the score are drawn in the first plane, and the bugs in the
;;;; second, so they are of another colour and turn nothing of the ship's
;;;; off where they cross it.
;;;;
;;;; The bugs and the shots are structures in two lists, made as they come
;;;; and freed as they go: a bug where it is shot, a shot where it hits or
;;;; leaves the field. Nothing says so but the lists they are kept in.
(in-package #:xo-lisp-user)

(defprogram swarm)

(defsprite ship
  "..#....."
  ".###...."
  "#####..."
  ".###...."
  "..#.....")

(defsprite bug-shape
  "#...#..."
  ".###...."
  "#.#.#..."
  ".###...."
  "#...#...")

(defsprite shot-shape
  "##......"
  "##......")

;;; A piece of the line between the field and the score.
(defsprite edge
  "#......."
  "#......."
  "#......."
  "#......."
  "#......."
  "#......."
  "#......."
  "#.......")

;;; What is heard: a plain note. The machine plays the first sixteen bytes
;;; a bit at a time, over and over while it sounds: so the top eight rows
;;; are the sound, and the rest is not heard.

(defsprite tone
  "########........"
  "########........"
  "########........"
  "########........"
  "########........"
  "########........"
  "########........"
  "########........"
  "................"
  "................"
  "................"
  "................"
  "................"
  "................"
  "................"
  "................")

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

(defvar *x* 46)            ; the ship, by its top left corner
(defvar *y* 30)
(defvar *way* 1)           ; the way it last moved, and fires
(defvar *bugs* nil)        ; a list of bugs
(defvar *shots* nil)       ; a list of shots
(defvar *score* 0)         ; the bugs shot, up to 99
(defvar *alive* t)
(defvar *time* 0)
(defvar *falling* 0)       ; the turns the note of a bug has yet to fall for          ; turns since the game began, up to 255 and round

;;; Everything is drawn by turning its pixels over, so drawing it again
;;; where it is takes it off.

(defun draw-ship () (draw-on 1 ship *x* *y*))
(defun draw-bug (bug) (draw-on 2 bug-shape (bug-x bug) (bug-y bug)))
(defun draw-shot (shot) (draw-on 1 shot-shape (shot-x shot) (shot-y shot)))

;;; The score is to the right of the field, where nothing else is drawn.

(defun draw-score ()
  (draw-big-digit (floor *score* 10) 103 4)
  (draw-big-digit (mod *score* 10) 113 4))

(defun count-bug ()
  "One more bug is shot."
  (when (< *score* 99)
    (draw-score)
    (incf *score*)
    (draw-score)))

;;; --- What is heard ------------------------------------------------------
;;;
;;; All of it is the one note. A shot is a short low one. A bug that is
;;; shot is one that falls, a step each turn for three turns, and a shot
;;; is not heard over it. The end of the game is a long one, lower still.
;;; The higher the pitch, the faster the note is played.

(defun sound-shot ()
  (when (= 0 *falling*)
    (asm (ld i tone) (audio))
    (setf (pitch) 80)
    (buzz 2)))

(defun sound-bug ()
  (asm (ld i tone) (audio))
  (setf (pitch) 140)
  (buzz 8)
  (setq *falling* 3))

(defun fall ()
  "Bring the note of a bug down a step, if there is one."
  (when (> *falling* 0)
    (decf *falling*)
    (setf (pitch) (+ 80 (* 20 *falling*)))))

(defun sound-end ()
  (asm (ld i tone) (audio))
  (setf (pitch) 30)
  (buzz 40))

(defun apart (a b)
  "How far A is from B."
  (if (> a b) (- a b) (- b a)))

(defun near-p (ax ay bx by)
  "Whether what is at A is within four pixels of what is at B, each way."
  (and (< (apart ax bx) 4) (< (apart ay by) 4)))

;;; --- The ship -----------------------------------------------------------

(defun move-ship ()
  (draw-ship)
  ;; Two pixels a turn, in a field that the ship of five fits in up to 91
  ;; across and 59 down.
  (cond ((key-down-p 5) (setq *way* 0) (when (> *y* 1) (setq *y* (- *y* 2))))
        ((key-down-p 9) (setq *way* 1) (when (< *x* 90) (setq *x* (+ *x* 2))))
        ((key-down-p 8) (setq *way* 2) (when (< *y* 58) (setq *y* (+ *y* 2))))
        ((key-down-p 7) (setq *way* 3) (when (> *x* 1) (setq *x* (- *x* 2)))))
  (draw-ship))

(defun fire ()
  "A new shot, from the middle of the ship."
  (let ((shot (make-shot :x (+ *x* 2) :y (+ *y* 2) :way *way*)))
    (draw-shot shot)
    (sound-shot)
    (push (move shot) *shots*)))

;;; --- The bugs -----------------------------------------------------------

(defun hatch ()
  "A new bug, somewhere on an edge of the field."
  (let ((bug (if (= 0 (random 2))
                 (make-bug :x (random 92) :y (if (= 0 (random 2)) 0 59))
                 (make-bug :x (if (= 0 (random 2)) 0 91) :y (random 60)))))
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
  "Take the first bug that a shot at X, Y is in out of the list and off the
screen. True if there was one."
  (let ((kept nil)
        (found nil))
    (loop (when (null *bugs*) (return))
          (let ((bug (pop *bugs*)))
            ;; The shot is in the bug if it is near the middle of it.
            (cond ((and (not found)
                        (near-p (+ (bug-x bug) 2) (+ (bug-y bug) 2) x y))
                   ;; The bug is let go of here, and so is freed.
                   (draw-bug bug)
                   (setq found t))
                  (t (push (move bug) kept)))))
    (setq *bugs* (move kept))
    found))

;;; --- The shots ----------------------------------------------------------

(defun fly (shot)
  "Move SHOT four pixels on. False if that takes it out of the field."
  (declare (mutable shot))
  (let ((x (shot-x shot))
        (y (shot-y shot)))
    (case (shot-way shot)
      (0 (if (< y 4) (return-from fly nil) (setf (shot-y shot) (- y 4))))
      (1 (if (> x 90) (return-from fly nil) (setf (shot-x shot) (+ x 4))))
      (2 (if (> y 58) (return-from fly nil) (setf (shot-y shot) (+ y 4))))
      (t (if (< x 4) (return-from fly nil) (setf (shot-x shot) (- x 4)))))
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
                   (sound-bug))
                  (t (draw-shot shot)
                     (push (move shot) kept)))))
    (setq *shots* (move kept))))

;;; --- The game -----------------------------------------------------------

(defun start ()
  (high-resolution)
  (clear-screen)
  (setq *x* 46
        *y* 30
        *way* 1
        *score* 0
        *alive* t
        *time* 0
        *falling* 0)
  ;; The bugs and the shots of the game before, if any, are freed here.
  (setq *bugs* nil
        *shots* nil)
  (dotimes (i 8)
    (draw-on 1 edge 97 (* i 8)))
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
  (fall)
  (move-ship)
  (move-shots)
  (when (= 0 (logand *time* 1)) (move-bugs))
  (when (= 0 (logand *time* 7)) (fire))
  (when (= 0 (logand *time* (hatching))) (hatch)))

;;; The title is on the screen of 64 by 32, where the letters are twice
;;; the size.
(defun show-title ()
  (low-resolution)
  (clear-screen)
  (draw letter-s 15 5)
  (draw letter-w 22 5)
  (draw letter-a 29 5)
  (draw letter-r 36 5)
  (draw letter-m 43 5)
  ;; Three bugs, and the ship below them.
  (draw-on 2 bug-shape 17 17)
  (draw-on 2 bug-shape 29 15)
  (draw-on 2 bug-shape 42 17)
  (draw-on 1 ship 29 25))

(defun main ()
  (show-title)
  (wait-for-key)
  (loop
    (start)
    (loop (unless *alive* (return))
          (turn)
          (wait 2))
    ;; What it came to stays on the screen, with the score beside it.
    (sound-end)
    (wait 40)
    (wait-for-key)))

(build-rom "swarm.ch8")
