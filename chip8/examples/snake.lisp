;;;; Snake, in XO-Lisp. W, A, S and D, or the arrows, turn it. It grows when
;;;; it eats, and the game is over when it runs into itself. Then the score
;;;; is shown, and any key starts again.
;;;;
;;;; Build it and run it from lumen's directory:
;;;;
;;;;     sbcl --load chip8/tools/xo-lisp.lisp chip8/examples/snake.lisp
;;;;     sbcl --load chip8/run.lisp chip8/examples/snake.ch8 xo-chip
;;;;
;;;; The screen is 64 by 32, and the snake moves on a grid of 16 by 8, each
;;;; square 4 pixels across.
;;;;
;;;; In an editor, with the system "chip8/lisp" loaded, compiling this file
;;;; or one definition of it checks the program, and marks what is refused.
;;;; Loading it writes snake.ch8 beside it.
(in-package #:xo-lisp-user)

(defprogram snake)

(defsprite square
  "####...."
  "####...."
  "####...."
  "####....")

(defstruct segment
  (x 0 :type (unsigned-byte 8))
  (y 0 :type (unsigned-byte 8)))

(defvar *snake* nil)       ; a list of segments, the head first
(defvar *direction* 1)     ; 0 up, 1 right, 2 down, 3 left
(defvar *food-x* 0)
(defvar *food-y* 0)
(defvar *score* 0)
(defvar *alive* t)

(defun draw-square (x y)
  "Turn over the square at X, Y of the grid. True if it was lit."
  (draw square (* x 4) (* y 4)))

(defun place-food ()
  (setq *food-x* (random 16)
        *food-y* (random 8))
  ;; If the snake is there, take the food off again and try elsewhere.
  (when (draw-square *food-x* *food-y*)
    (draw-square *food-x* *food-y*)
    (place-food)))

(defun read-keys ()
  (cond ((key-down-p 5) (setq *direction* 0))
        ((key-down-p 9) (setq *direction* 1))
        ((key-down-p 8) (setq *direction* 2))
        ((key-down-p 7) (setq *direction* 3))))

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
  (let ((x (head-x))
        (y (head-y)))
    (case *direction*
      (0 (setq y (logand (- y 1) 7)))
      (1 (setq x (logand (+ x 1) 15)))
      (2 (setq y (logand (+ y 1) 7)))
      (t (setq x (logand (- x 1) 15))))
    (cond ((and (= x *food-x*) (= y *food-y*))
           ;; The food's square is lit already, and becomes the head.
           (push (make-segment :x x :y y) *snake*)
           (incf *score*)
           (place-food))
          (t
           (drop-tail *snake*)
           (when (draw-square x y)
             (setq *alive* nil))
           (push (make-segment :x x :y y) *snake*)))))

(defun start ()
  (clear-screen)
  (setq *direction* 1
        *score* 0
        *alive* t)
  ;; The snake that was there, if any, is freed here.
  (setq *snake* (list (make-segment :x 4 :y 4)
                      (make-segment :x 3 :y 4)
                      (make-segment :x 2 :y 4)))
  (dolist (segment *snake*)
    (draw-square (segment-x segment) (segment-y segment)))
  (place-food))

(defun turn ()
  (read-keys)
  (advance))

(defun show-score ()
  (clear-screen)
  (draw-digit (floor *score* 10) 26 13)
  (draw-digit (mod *score* 10) 32 13))

(defun main ()
  (loop
    (start)
    (loop (unless *alive* (return))
          (turn)
          (wait 6))
    (buzz 20)
    (show-score)
    (wait 30)
    (wait-for-key)))

(build-rom "snake.ch8")
