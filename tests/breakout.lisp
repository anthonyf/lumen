;;;; Let a simple computer player loose on Breakout for ten minutes.
(in-package #:lumen/tests)

(defun ex (name) (find-symbol name '#:lumen/examples))

(defmethod clear-screen ((b fake-backend) r g bb))

(defun play-breakout (&key (minutes 10) (skill 1f0))
  "Return the game, and whether the ball ever left the field or stuck."
  (let* ((b (make-instance 'fake-backend))
         (game (make-instance (ex "BREAKOUT")))
         (fault nil) (sideways 0))
    (flet ((get-value (name) (funcall (ex name) game)))
      (setup game b)
      (frame game b 0f0)
      (dotimes (i (round (* minutes 60 60)))
        (let ((x (get-value "BALL-X")) (y (get-value "BALL-Y"))
              (vy (get-value "BALL-VY")) (batch (game-batch game)))
          (unless (and (<= 0f0 x 360f0) (<= 40f0 y 620f0)) (setf fault :escaped))
          (when (eq (get-value "BREAKOUT-STATE") :playing)
            (if (< (abs vy) 100f0) (incf sideways) (setf sideways 0))
            (when (> sideways 60) (setf fault :sideways)))
          ;; Aim off-center by a changing amount, as people do.
          (let ((aim (+ (* skill x) (* 24 (sin (* i 0.013))))))
            (note-pointer b (+ (lumen::batch-left batch) (* aim (lumen::batch-scale batch)))
                          50f0
                          (case (mod i 90) (0 :down) (5 :up) (t :moved))))
          (setf (draws b) '())
          (frame game b +step+)))
      (values game fault (length (draws b))))))
