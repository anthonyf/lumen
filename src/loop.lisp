;;;; Fixed-step game loop. UPDATE always sees the same dt, so behaviour does
;;;; not depend on the display's refresh rate.
(in-package #:lumen)

(defconstant +step+ (/ 1f0 60f0))

(defclass game ()
  ((batch :initform (make-batch) :initarg :batch :reader game-batch)
   (accumulator :initform 0f0 :type single-float :accessor game-accumulator))
  (:documentation "Subclass this and define SETUP, UPDATE and RENDER on it."))

(defgeneric setup (game backend)
  (:documentation "Create textures and so on. Runs once the window exists.")
  (:method ((game game) backend) nil))

(defgeneric update (game backend dt)
  (:documentation "Advance the simulation by DT seconds.")
  (:method ((game game) backend dt) nil))

(defgeneric render (game backend width height alpha)
  (:documentation
   "Draw the game. ALPHA (0 to 1) is how far we are between two updates, for
smoothing motion on fast displays."))

(defun frame (game backend dt)
  "Run one frame: zero or more fixed updates, then one render."
  (declare (type single-float dt))
  ;; The cap stops a long stall (a breakpoint, a dragged window) from causing
  ;; a flood of catch-up updates.
  (incf (game-accumulator game) (min dt 0.25f0))
  (loop while (>= (game-accumulator game) +step+)
        do (update game backend +step+)
           (end-input backend)
           (decf (game-accumulator game) +step+))
  (let ((batch (game-batch game)))
    ;; The view is left alone until here, so UPDATE can use TO-VIEW.
    (reset-batch batch)
    (multiple-value-bind (width height) (begin-frame backend)
      (render game backend width height
              (/ (game-accumulator game) +step+)))
    (flush-batch backend batch))
  (present backend))

(defun start (game backend)
  "Set GAME up and run it until BACKEND's loop ends."
  (setup game backend)
  (run-loop backend (lambda (dt) (frame game backend dt))))
