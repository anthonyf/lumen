;;;; A built-in 5x7 pixel font, and plain rectangles. Both live in one small
;;;; texture, so text and boxes can share a batch.
(in-package #:lumen)

(defparameter *glyphs*
  ;; Seven rows each, top first. The low five bits are the pixels, with the
  ;; leftmost pixel highest. Lower case is drawn as upper case.
  '((#\A #x0E #x11 #x11 #x1F #x11 #x11 #x11) (#\B #x1E #x11 #x11 #x1E #x11 #x11 #x1E)
    (#\C #x0E #x11 #x10 #x10 #x10 #x11 #x0E) (#\D #x1E #x11 #x11 #x11 #x11 #x11 #x1E)
    (#\E #x1F #x10 #x10 #x1E #x10 #x10 #x1F) (#\F #x1F #x10 #x10 #x1E #x10 #x10 #x10)
    (#\G #x0E #x11 #x10 #x17 #x11 #x11 #x0F) (#\H #x11 #x11 #x11 #x1F #x11 #x11 #x11)
    (#\I #x0E #x04 #x04 #x04 #x04 #x04 #x0E) (#\J #x07 #x02 #x02 #x02 #x02 #x12 #x0C)
    (#\K #x11 #x12 #x14 #x18 #x14 #x12 #x11) (#\L #x10 #x10 #x10 #x10 #x10 #x10 #x1F)
    (#\M #x11 #x1B #x15 #x15 #x11 #x11 #x11) (#\N #x11 #x19 #x15 #x13 #x11 #x11 #x11)
    (#\O #x0E #x11 #x11 #x11 #x11 #x11 #x0E) (#\P #x1E #x11 #x11 #x1E #x10 #x10 #x10)
    (#\Q #x0E #x11 #x11 #x11 #x15 #x12 #x0D) (#\R #x1E #x11 #x11 #x1E #x14 #x12 #x11)
    (#\S #x0F #x10 #x10 #x0E #x01 #x01 #x1E) (#\T #x1F #x04 #x04 #x04 #x04 #x04 #x04)
    (#\U #x11 #x11 #x11 #x11 #x11 #x11 #x0E) (#\V #x11 #x11 #x11 #x11 #x11 #x0A #x04)
    (#\W #x11 #x11 #x11 #x15 #x15 #x1B #x11) (#\X #x11 #x11 #x0A #x04 #x0A #x11 #x11)
    (#\Y #x11 #x11 #x0A #x04 #x04 #x04 #x04) (#\Z #x1F #x01 #x02 #x04 #x08 #x10 #x1F)
    (#\0 #x0E #x11 #x13 #x15 #x19 #x11 #x0E) (#\1 #x04 #x0C #x04 #x04 #x04 #x04 #x0E)
    (#\2 #x0E #x11 #x01 #x06 #x08 #x10 #x1F) (#\3 #x1F #x02 #x04 #x02 #x01 #x11 #x0E)
    (#\4 #x02 #x06 #x0A #x12 #x1F #x02 #x02) (#\5 #x1F #x10 #x1E #x01 #x01 #x11 #x0E)
    (#\6 #x06 #x08 #x10 #x1E #x11 #x11 #x0E) (#\7 #x1F #x01 #x02 #x04 #x04 #x04 #x04)
    (#\8 #x0E #x11 #x11 #x0E #x11 #x11 #x0E) (#\9 #x0E #x11 #x11 #x0F #x01 #x02 #x0C)
    (#\. #x00 #x00 #x00 #x00 #x00 #x0C #x0C) (#\, #x00 #x00 #x00 #x00 #x0C #x04 #x08)
    (#\! #x04 #x04 #x04 #x04 #x04 #x00 #x04) (#\? #x0E #x11 #x01 #x02 #x04 #x00 #x04)
    (#\: #x00 #x0C #x0C #x00 #x0C #x0C #x00) (#\- #x00 #x00 #x00 #x1F #x00 #x00 #x00)
    (#\+ #x00 #x04 #x04 #x1F #x04 #x04 #x00) (#\/ #x01 #x01 #x02 #x04 #x08 #x10 #x10)
    (#\( #x02 #x04 #x08 #x08 #x08 #x04 #x02) (#\) #x08 #x04 #x02 #x02 #x02 #x04 #x08)
    (#\' #x0C #x04 #x08 #x00 #x00 #x00 #x00) (#\% #x18 #x19 #x02 #x04 #x08 #x13 #x03)
    (#\= #x00 #x00 #x1F #x00 #x1F #x00 #x00) (#\* #x00 #x04 #x15 #x0E #x15 #x04 #x00)
    (#\# #x0A #x0A #x1F #x0A #x1F #x0A #x0A) (#\_ #x00 #x00 #x00 #x00 #x00 #x00 #x1F)
    (#\[ #x0E #x08 #x08 #x08 #x08 #x08 #x0E) (#\] #x0E #x02 #x02 #x02 #x02 #x02 #x0E)
    (#\< #x02 #x04 #x08 #x10 #x08 #x04 #x02) (#\> #x08 #x04 #x02 #x01 #x02 #x04 #x08)))

;;; Codes 32 to 95 fill four rows of sixteen 8x8 cells. A fifth row is solid
;;; white, for rectangles.
(defconstant +font-width+ 128)
(defconstant +font-height+ 40)

(defun font-pixels ()
  (let ((pixels (make-array (* 4 +font-width+ +font-height+)
                            :element-type '(unsigned-byte 8)
                            :initial-element 0)))
    (flet ((white (x y)
             (fill pixels 255 :start (* 4 (+ x (* y +font-width+)))
                              :end (* 4 (+ x 1 (* y +font-width+))))))
      (loop for (char . rows) in *glyphs*
            do (multiple-value-bind (cell-y cell-x)
                   (floor (- (char-code char) 32) 16)
                 (loop for row in rows
                       for y from (* 8 cell-y)
                       do (dotimes (x 5)
                            (when (logbitp (- 4 x) row)
                              (white (+ (* 8 cell-x) x) y))))))
      (loop for y from 32 below 40
            do (dotimes (x +font-width+) (white x y))))
    pixels))

(defun make-font (backend)
  "The texture that DRAW-TEXT and DRAW-RECT need. Make one in SETUP."
  (make-texture backend +font-width+ +font-height+ (font-pixels)))

(defun draw-rect (backend batch font x y w h
                  &key (r 1f0) (g 1f0) (b 1f0) (a 1f0) (rotation 0f0))
  (draw-sprite backend batch font x y w h
               :u0 0.25f0 :u1 0.5f0 :v0 0.85f0 :v1 0.95f0
               :r r :g g :b b :a a :rotation rotation))

(defun text-width (string size)
  "Width of STRING at SIZE, which is the size of one font pixel."
  (* size (float (max 0 (1- (* 6 (length string)))) 1f0)))

(defun draw-text (backend batch font string x y size
                  &key (align :left) (r 1f0) (g 1f0) (b 1f0) (a 1f0))
  "Draw one line with its top at Y. Letters are 5 by 7 font pixels, and SIZE
is how big a font pixel is. ALIGN says which part of the line X is: :LEFT,
:CENTER or :RIGHT."
  (declare (type string string) (type single-float x y size))
  (let ((x (ecase align
             (:left x)
             (:center (- x (* 0.5f0 (text-width string size))))
             (:right (- x (text-width string size)))))
        (step (* 6f0 size)))
    (declare (type single-float x step))
    (loop for char across string
          for code = (- (char-code (char-upcase char)) 32)
          do (when (< 0 code 64)
               (multiple-value-bind (row column) (floor code 16)
                 (let ((u (/ column 16f0))
                       (v (/ (* 8 row) 40f0)))
                   (draw-sprite backend batch font x y (* 5f0 size) (* 7f0 size)
                                :u0 u :u1 (+ u (/ 5f0 128f0))
                                :v0 v :v1 (+ v (/ 7f0 40f0))
                                :r r :g g :b b :a a))))
             (incf x step))))
