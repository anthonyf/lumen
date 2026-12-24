;;;; What a backend must provide. Each of these runs a handful of times per
;;;; frame, so generic dispatch costs nothing worth measuring. Individual
;;;; sprites never cross this boundary; only full batches do.
(in-package #:lumen)

(defstruct (texture (:constructor new-texture))
  id                                    ; whatever the backend uses
  (width 0 :type fixnum)
  (height 0 :type fixnum))

(defgeneric run-loop (backend frame-fn)
  (:documentation
   "Call FRAME-FN with the elapsed seconds (a single-float) once per frame
until the program should stop. The backend owns the loop because a browser
drives it with requestAnimationFrame. There, this returns at once and the
frames come later."))

(defgeneric begin-frame (backend)
  (:documentation
   "Prepare to draw. Return the logical width and height as two values.
Coordinates are in these units, with (0,0) at the top left."))

(defgeneric clear-screen (backend r g b))

(defgeneric make-texture (backend width height pixels)
  (:documentation
   "PIXELS is a (SIMPLE-ARRAY (UNSIGNED-BYTE 8) (*)) of RGBA bytes, top row
first. Return a TEXTURE.")
  (:method :before (backend width height pixels)
    (check-type pixels (simple-array (unsigned-byte 8) (*)))
    (assert (= (length pixels) (* 4 width height)) ()
            "A ~Dx~D RGBA texture needs ~D bytes, got ~D."
            width height (* 4 width height) (length pixels))))

(defgeneric delete-texture (backend texture))

(defgeneric draw-batch (backend texture batch)
  (:documentation "Draw every sprite now in BATCH using TEXTURE."))

(defgeneric key-down-p (backend key)
  (:documentation "True while KEY (a keyword such as :LEFT or :SPACE) is held."))

(defgeneric quit (backend)
  (:documentation "Stop the running game after this frame."))

(defgeneric present (backend)
  (:documentation "Show the finished frame and process window events."))
