;;;; Buttons, and where the pointer is among things drawn in a fitted view.
;;;; A game says where its buttons are and what pressing them means; this
;;;; draws them and tells it what the pointer is on.
(in-package #:lumen)

(defun from-view (batch x y)
  "Turn view coordinates into a screen position. The opposite of TO-VIEW."
  (values (+ (batch-left batch) (* x (batch-scale batch)))
          (+ (batch-top batch) (* y (batch-scale batch)))))

(defun pointer-in-view (backend batch)
  "The pointer's position in view coordinates, as two values."
  (to-view batch (pointer-x backend) (pointer-y backend)))

(defun inside-p (x y left top width height)
  "True if the point X,Y is in the rectangle."
  (and (<= left x) (< x (+ left width))
       (<= top y) (< y (+ top height))))

(defun pointer-inside-p (backend batch left top width height)
  "True if the pointer is over the rectangle, which is in view coordinates."
  (multiple-value-bind (x y) (pointer-in-view backend batch)
    (inside-p x y left top width height)))

(defun pressed-inside-p (backend batch left top width height)
  "True in the one update after the pointer went down in the rectangle, which
is in view coordinates. That is where it went down: it may have moved away
since, or been lifted. This is how to tell that a button was pressed."
  (and (pointer-pressed-p backend)
       (multiple-value-bind (x y)
           (to-view batch (pointer-pressed-x backend) (pointer-pressed-y backend))
         (inside-p x y left top width height))))

(defun draw-button (backend batch font label x y width height
                    &key (size 1f0)
                      (face '(0.15f0 0.19f0 0.24f0))
                      (ink '(0.85f0 0.90f0 0.92f0)))
  "Draw a rectangle with LABEL in its middle. FACE and INK are the colors of
the rectangle and the label, each a list of red, green and blue from 0 to 1.
Swap them to show a button as pressed."
  (declare (type single-float x y width height size))
  (destructuring-bind (r g b) face
    (draw-rect backend batch font x y width height :r r :g g :b b))
  (destructuring-bind (r g b) ink
    (draw-text backend batch font label
               (+ x (* 0.5f0 width))
               (- (+ y (* 0.5f0 height)) (* 3.5f0 size))
               size :align :center :r r :g g :b b)))
