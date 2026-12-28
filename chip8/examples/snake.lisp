;;;; Snake, in XO-Lisp. W, A, S and D, or the arrows, turn it. It grows when
;;;; it eats, and the game is over when it runs into itself. What it has
;;;; eaten is counted beside the field. Any key starts a game, from the
;;;; title or from where the last one ended.
;;;;
;;;; Build it and run it from lumen's directory:
;;;;
;;;;     sbcl --load chip8/tools/xo-lisp.lisp chip8/examples/snake.lisp
;;;;     sbcl --load chip8/run.lisp chip8/examples/snake.ch8 xo-chip
;;;;
;;;; The game is played on the screen of 128 by 64, in a field of 96 by 64
;;;; at its left, with the score to the right of it. The snake moves on a
;;;; grid of 24 by 16, each square 4 pixels across, and goes off one edge
;;;; of the field and on at the other. The snake and the score are drawn
;;;; in the first plane and the food in the second, so the food is of
;;;; another colour.
;;;;
;;;; In an editor, with the system "chip8/lisp" loaded, compiling this file
;;;; or one definition of it checks the program, and marks what is refused.
;;;; Loading it writes snake.ch8 beside it.
(in-package #:xo-lisp-user)

(defprogram snake)

;;; A piece of the snake: it leaves a line dark at two of its sides, so
;;; the pieces are told apart.
(defsprite square
  "###....."
  "###....."
  "###.....")

(defsprite food
  ".#......"
  "###....."
  ".#......")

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

(defsprite letter-n
  "#...#..."
  "##..#..."
  "#.#.#..."
  "#.#.#..."
  "#..##..."
  "#...#..."
  "#...#...")

(defsprite letter-a
  ".###...."
  "#...#..."
  "#...#..."
  "#####..."
  "#...#..."
  "#...#..."
  "#...#...")

(defsprite letter-k
  "#...#..."
  "#..#...."
  "#.#....."
  "##......"
  "#.#....."
  "#..#...."
  "#...#...")

(defsprite letter-e
  "#####..."
  "#......."
  "#......."
  "####...."
  "#......."
  "#......."
  "#####...")

(defstruct segment
  (x 0 :type (unsigned-byte 8))
  (y 0 :type (unsigned-byte 8)))

(defvar *snake* nil)       ; a list of segments, the head first
(defvar *direction* 1)     ; the way it last moved: 0 up, 1 right, 2 down, 3 left
(defvar *wanted* 1)        ; the way it is to move next
(defvar *food-x* 0)
(defvar *food-y* 0)
(defvar *score* 0)         ; what it has eaten, up to 99
(defvar *alive* t)
(defvar *rising* 0)        ; the turns the note of a meal has yet to rise for

;;; Everything is drawn by turning its pixels over, so drawing it again
;;; where it is takes it off.

(defun draw-square (x y)
  "Turn over the piece of the snake at X, Y of the grid. True if it was
lit."
  (draw-on 1 square (* x 4) (* y 4)))

(defun draw-food ()
  (draw-on 2 food (* *food-x* 4) (* *food-y* 4)))

;;; The score is to the right of the field, where nothing else is drawn.

(defun draw-score ()
  (draw-big-digit (floor *score* 10) 103 4)
  (draw-big-digit (mod *score* 10) 113 4))

(defun count-meal ()
  "One more is eaten."
  (when (< *score* 99)
    (draw-score)
    (incf *score*)
    (draw-score)))

;;; --- What is heard ------------------------------------------------------
;;;
;;; All of it is the one note. A turn is a short low one. A meal is one
;;; that rises, a step each move for two moves, and a turn is not heard
;;; over it. The end of the game is a long one, lower still. The higher
;;; the pitch, the faster the note is played.

(defun sound-turn ()
  (when (= 0 *rising*)
    (asm (ld i tone) (audio))
    (setf (pitch) 70)
    (buzz 2)))

(defun sound-meal ()
  (asm (ld i tone) (audio))
  (setf (pitch) 100)
  (buzz 12)
  (setq *rising* 2))

(defun rise ()
  "Bring the note of a meal up a step, if there is one."
  (when (> *rising* 0)
    (decf *rising*)
    (setf (pitch) (- 160 (* 30 *rising*)))))

(defun sound-end ()
  (asm (ld i tone) (audio))
  (setf (pitch) 30)
  (buzz 40))

;;; --- The game -----------------------------------------------------------

(defun place-food ()
  (setq *food-x* (random 24)
        *food-y* (random 16))
  ;; A piece of the snake drawn there, and taken off again, tells whether
  ;; the snake is there: if it is, try elsewhere.
  (let ((taken (draw-square *food-x* *food-y*)))
    (draw-square *food-x* *food-y*)
    (if taken
        (place-food)
        (draw-food))))

(defun turn-to (direction)
  "Go the way of DIRECTION at the next move, unless that is the way it
last moved or straight back the way it came."
  (unless (or (= direction *wanted*)
              (= (logand direction 1) (logand *direction* 1)))
    (setq *wanted* direction)
    (sound-turn)))

(defun read-keys ()
  (cond ((key-down-p 5) (turn-to 0))
        ((key-down-p 9) (turn-to 1))
        ((key-down-p 8) (turn-to 2))
        ((key-down-p 7) (turn-to 3))))

(defun drop-tail (snake)
  "Take the last segment off SNAKE, and off the screen."
  (declare (mutable snake))
  (let ((cell snake))
    (loop (when (null (cddr cell)) (return))
          (setq cell (cdr cell)))
    (let ((last (second cell)))
      (draw-square (segment-x last) (segment-y last)))
    ;; The cell that is cut off is freed, and its segment with it.
    (setf (cdr cell) nil)))

(defun head-x () (segment-x (car *snake*)))
(defun head-y () (segment-y (car *snake*)))

(defun advance ()
  "Move the snake one square."
  (setq *direction* *wanted*)
  (let ((x (head-x))
        (y (head-y)))
    (case *direction*
      (0 (setq y (logand (- y 1) 15)))
      (1 (setq x (if (= x 23) 0 (+ x 1))))
      (2 (setq y (logand (+ y 1) 15)))
      (t (setq x (if (= x 0) 23 (- x 1)))))
    (cond ((and (= x *food-x*) (= y *food-y*))
           ;; The food is taken off, and the head is where it was. The
           ;; tail stays, so the snake is one longer.
           (draw-food)
           (draw-square x y)
           (push (make-segment :x x :y y) *snake*)
           (count-meal)
           (sound-meal)
           (place-food))
          (t
           (drop-tail *snake*)
           (when (draw-square x y)
             (setq *alive* nil))
           (push (make-segment :x x :y y) *snake*)))
    nil))

(defun start ()
  (high-resolution)
  (clear-screen)
  (setq *direction* 1
        *wanted* 1
        *score* 0
        *alive* t
        *rising* 0)
  ;; The snake that was there, if any, is freed here.
  (setq *snake* (list (make-segment :x 6 :y 8)
                      (make-segment :x 5 :y 8)
                      (make-segment :x 4 :y 8)))
  (dotimes (i 8)
    (draw-on 1 edge 97 (* i 8)))
  (dolist (segment *snake*)
    (draw-square (segment-x segment) (segment-y segment)))
  (draw-score)
  (place-food))

(defun turn ()
  (rise)
  (read-keys)
  (advance))

(defun wait-for-turn ()
  "Wait for the next move, looking at the keys all the while: a key that
is down for no more than a moment between two moves still turns it."
  (dotimes (i 5)
    (read-keys)
    (wait 1)))

(defun show-title ()
  (low-resolution)
  (clear-screen)
  (draw letter-s 15 5)
  (draw letter-n 22 5)
  (draw letter-a 29 5)
  (draw letter-k 36 5)
  (draw letter-e 43 5)
  ;; A snake of six pieces, and its food ahead of it.
  (dotimes (i 6)
    (draw-on 1 square (+ 14 (* i 4)) 20))
  (draw-on 2 food 44 20))

(defun main ()
  (show-title)
  (wait-for-key)
  (loop
    (start)
    (loop (unless *alive* (return))
          (turn)
          (wait-for-turn))
    ;; What it came to stays on the screen, with the score beside it.
    (sound-end)
    (wait 40)
    (wait-for-key)))

(build-rom "snake.ch8")
