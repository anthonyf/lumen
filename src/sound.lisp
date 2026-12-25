;;;; Sounds are made in Lisp as arrays of samples, so a game needs no audio
;;;; files. A backend without sound inherits methods that do nothing.
(in-package #:lumen)

(defconstant +sample-rate+ 22050)

(deftype samples () '(simple-array (signed-byte 16) (*)))

(defgeneric make-sound (backend samples)
  (:documentation "Prepare SAMPLES, one channel at +SAMPLE-RATE+, for playing.")
  (:method (backend samples) (declare (ignore backend samples)) nil))

(defgeneric play-sound (backend sound &key volume pitch loop)
  (:documentation "Start SOUND and return at once. VOLUME is 0 to 1. A PITCH of
2 is an octave up and twice as fast. With LOOP it goes round, its end joined
to its beginning, until STOP-SOUND. Says whether it started: it doesn't where
there is no sound, or none yet, as on a page that nobody has tapped.")
  (:method (backend sound &key volume pitch loop)
    (declare (ignore backend sound volume pitch loop))
    nil))

(defgeneric stop-sound (backend sound)
  (:documentation "Stop SOUND wherever it is playing, however often it was
started. Nothing happens if it isn't playing.")
  (:method (backend sound) (declare (ignore backend sound)) nil))

(defgeneric tune-sound (backend sound pitch)
  (:documentation "Change the pitch of SOUND where it is playing, without
starting it again: it carries on from where it was.")
  (:method (backend sound pitch) (declare (ignore backend sound pitch)) nil))

(defgeneric free-sound (backend sound)
  (:documentation "Stop SOUND and give back what it takes. It can't be played
again. For a game that makes sounds as it goes: one that makes a few at the
start needn't.")
  (:method (backend sound) (declare (ignore backend sound)) nil))

(defun synthesize (seconds function)
  "Samples from FUNCTION, which maps a time in seconds to a value from -1 to 1.
The ends are faded over a few milliseconds, because a sudden step clicks."
  (let* ((length (ceiling (* seconds +sample-rate+)))
         (fade (* 0.004f0 +sample-rate+))
         (samples (make-array length :element-type '(signed-byte 16))))
    (dotimes (i length samples)
      (let ((edge (min 1f0 (/ i fade) (/ (- length i 1) fade)))
            (value (funcall function (/ (float i 1f0) +sample-rate+))))
        (setf (aref samples i)
              (round (* 32767 edge (max -1f0 (min 1f0 value)))))))))

(defun tone (seconds from to &key (shape :square) (decay 6f0))
  "A note that slides from FROM to TO hertz and dies away. SHAPE is :SQUARE,
which is buzzy, or :SINE, which is soft."
  (synthesize
   seconds
   (lambda (time)
     ;; The phase is the integral of the frequency, not frequency times time.
     (let* ((cycles (+ (* from time)
                       (/ (* (- to from) time time) (* 2 seconds))))
            (wave (sin (* 2 (float pi 1f0) (mod cycles 1f0)))))
       (* (exp (- (* decay time)))
          (ecase shape
            (:sine wave)
            ;; Leaning on the sine rounds the corners of the square.
            (:square (* 0.6f0 (max -1f0 (min 1f0 (* 3 wave)))))))))))

(defun join-samples (&rest parts)
  (let ((joined (make-array (reduce #'+ parts :key #'length)
                            :element-type '(signed-byte 16)))
        (start 0))
    (dolist (part parts joined)
      (replace joined part :start1 start)
      (incf start (length part)))))
