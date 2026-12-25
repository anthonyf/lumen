;;;; A session drawn and played with lumen. This file only decides where
;;;; things go and what keys mean: the session (session.lisp) knows what to
;;;; run and what to show, and lumen does the drawing, input and sound.
;;;;
;;;; Keys: 1234 QWER ASDF ZXCV are the keypad. As in Octo, whose programs
;;;; say "press space" and "use the arrows", Space is its 6 too, and the
;;;; arrows are its 5, 7, 8 and 9, where W, A, S and D are. P pauses and
;;;; continues,
;;;; Enter runs one instruction, Backspace starts the program again. L shows
;;;; and hides the debugger, with its listing of the program, and K the
;;;; keypad: with neither, there is only the game.
;;;;
;;;; The listing is scrolled with the wheel, by dragging it, or with Page Up
;;;; and Page Down.
(defpackage #:chip8/game
  (:use #:cl #:lumen)
  (:export #:emulator #:emulator-session
           #:emulator-debugging-p #:emulator-keypad-p
           #:emulator-colors #:set-colors #:parse-color))
(in-package #:chip8/game)

(defclass emulator (game)
  ((session :initarg :session :initform (make-instance 'chip8:session)
            :reader emulator-session)
   ;; What is shown besides the game's screen. The debugger is the registers
   ;; and the listing, with the buttons that pause, step and start again.
   (debugging :initarg :debugger :initform t :accessor emulator-debugging-p)
   (keypad :initarg :keypad :initform t :accessor emulator-keypad-p)
   ;; Whether the screen is tall, so that the debugger goes under the game.
   (portrait :initform nil :accessor emulator-portrait-p)
   (font :accessor emulator-font)
   ;; The program's own four colors for its screen, as *PLANES* has them, or
   ;; NIL for those.
   (colors :initform nil :accessor emulator-colors)
   ;; The sounds made so far: the beep under :BEEP, and each of a program's
   ;; own under the 16 bytes of its pattern, as a list.
   (sounds :initform (make-hash-table :test #'equal) :reader emulator-sounds)
   ;; What is heard now, as (name . pitch), and the sound that is playing it.
   (heard :initform nil :accessor emulator-heard)
   (beeping :initform nil :accessor emulator-beeping)
   ;; A tap can begin and end between two updates, and a program may need a
   ;; few frames to notice a key. So a tapped key stays down for a moment.
   (tapped :initform nil :accessor emulator-tapped)
   (tap-left :initform 0 :accessor emulator-tap-left)
   ;; Where a drag on the listing was last, and what the wheel has turned
   ;; that didn't make a whole row yet.
   (drag-y :initform nil :accessor emulator-drag-y)
   (wheel :initform 0f0 :accessor emulator-wheel)))

(defun emulator-machine (game)
  (chip8:session-machine (emulator-session game)))

;;; --- Layout -------------------------------------------------------------
;;;
;;; Everything is measured in a view that is scaled to fit the screen. The
;;; game's screen is at its top left, with the buttons under it, then the
;;; keypad. The debugger is beside all that when the screen is wide, and
;;; under it when it is tall. What isn't shown takes no room, so with neither
;;; debugger nor keypad the game's screen fills the view.

(defconstant +margin+ 8f0)
(defconstant +screen-top+ 24f0)
(defconstant +buttons-top+ 158f0)
(defconstant +row+ 8f0 "The height of a row of the program listing.")

(defparameter *keypad* #(1 2 3 #xC  4 5 6 #xD  7 8 9 #xE  #xA 0 #xB #xF)
  "The keypad as it is laid out, row by row.")
(defparameter *keyboard* #(:1 :2 :3 :4  :q :w :e :r  :a :s :d :f  :z :x :c :v)
  "The keyboard key for each position of the keypad.")
(defparameter *more-keys* '((:space 6) (:up 5) (:left 7) (:down 8) (:right 9))
  "Other keyboard keys for keys of the keypad, as (key keypad-key) lists.
Octo has these, and the programs written with it ask for them.")
(defparameter *shortcuts* '((:p :pause) (:enter :step) (:backspace :reset)
                            (:l :debugger) (:k :keypad)))

(defun keypad-shown-p (game)
  (emulator-keypad-p game))

(defun keys-top (game)
  "Where the keypad starts: under the buttons, or in their place."
  (if (emulator-debugging-p game) 186f0 +buttons-top+))

(defun key-height (game)
  "The keys are big on a tall screen, unless the debugger needs the room."
  (if (and (emulator-portrait-p game) (not (emulator-debugging-p game)))
      56f0
      22f0))

(defun keypad-bottom (game)
  "Where what is under the game's screen ends."
  (if (keypad-shown-p game)
      (+ (keys-top game) (* 4f0 (+ (key-height game) 4f0)))
      (keys-top game)))

(defun key-rect (game position)
  "Left, top, width and height of the keypad key at POSITION, 0 to 15."
  (multiple-value-bind (row column) (floor position 4)
    (let ((height (key-height game)))
      (values (+ +margin+ (* column 65f0))
              (+ (keys-top game) (* row (+ height 4f0)))
              61f0 height))))

(defun buttons (game)
  "The buttons under the screen, as (label action) lists. They are part of
the debugger."
  (when (emulator-debugging-p game)
    (list (list (if (chip8:session-paused-p (emulator-session game))
                    "RUN"
                    "PAUSE")
                :pause)
          '("STEP" :step) '("RESET" :reset))))

(defun button-rect (count index)
  (let ((width (/ (- 256f0 (* 4f0 (1- count))) count)))
    (values (+ +margin+ (* index (+ width 4f0))) +buttons-top+ width 20f0)))

(defun switch-rect ()
  "The button over the screen that changes to the platform a program needs."
  (values (+ +margin+ 38f0) (+ +screen-top+ 78f0) 180f0 24f0))

(defun debugger-place (game)
  "Left, top, and how many lines of text there is room for, or NIL if the
debugger isn't shown."
  (cond ((not (emulator-debugging-p game)) nil)
        ;; Beside the game, as many lines as reach down to where the keypad
        ;; does.
        ((not (emulator-portrait-p game)) (values 276f0 +screen-top+ 32))
        ;; Under the game, fewer if the keypad is there too.
        ((keypad-shown-p game) (values +margin+ (+ (keypad-bottom game) 6f0) 23))
        (t (values +margin+ (keys-top game) 29))))

(defun view-size (game)
  "The width and height of the view, for what is shown."
  (multiple-value-bind (left top lines) (debugger-place game)
    (cond ((null left) (values 272f0 (+ (max (keypad-bottom game) 156f0) 4f0)))
          ((not (emulator-portrait-p game)) (values 484f0 292f0))
          (t (values 272f0 (+ top 72f0 (* +row+ (- lines 9)) 12f0))))))

(defun listing-rect (game)
  "Left, top, width, height and number of rows of the program listing, or
NIL."
  (multiple-value-bind (left top lines) (debugger-place game)
    (when left
      (let ((rows (- lines 9)))
        (values left (+ top 72f0) 200f0 (* +row+ rows) rows)))))

;;; --- Update -------------------------------------------------------------

(defun act (game action)
  (let ((session (emulator-session game)))
    (ecase action
      (:pause (chip8:toggle-pause session))
      (:step (chip8:step-once session))
      (:reset (chip8:start-over session))
      (:switch (chip8:switch-platform session))
      (:debugger (setf (emulator-debugging-p game)
                       (not (emulator-debugging-p game))))
      (:keypad (setf (emulator-keypad-p game)
                     (not (emulator-keypad-p game)))))))

(defun scroll-listing (game backend)
  "Move the program listing by the wheel, a drag or the page keys."
  (multiple-value-bind (left top width height rows) (listing-rect game)
    (if (null left)
        (setf (emulator-drag-y game) nil)
        (let ((session (emulator-session game))
              (y (nth-value 1 (pointer-in-view backend (game-batch game))))
              (move 0))
          ;; The wheel, in whole rows; the rest waits for the next update.
          (incf (emulator-wheel game) (pointer-scroll backend))
          (multiple-value-bind (whole rest) (truncate (emulator-wheel game))
            (incf move whole)
            (setf (emulator-wheel game) rest))
          ;; A drag moves the listing with the finger.
          ;; It starts where the finger went down, which may not be where
          ;; it is by now.
          (when (pressed-inside-p backend (game-batch game)
                                  left top width height)
            (setf (emulator-drag-y game)
                  (nth-value 1 (to-view (game-batch game)
                                        (pointer-pressed-x backend)
                                        (pointer-pressed-y backend)))))
          (when (emulator-drag-y game)
            (let ((dragged (truncate (- (emulator-drag-y game) y) +row+)))
              (incf move dragged)
              (decf (emulator-drag-y game) (* dragged +row+))))
          ;; The finger may have moved and lifted since the last update, so
          ;; the drag ends only after its last move was taken.
          (unless (pointer-down-p backend)
            (setf (emulator-drag-y game) nil))
          ;; Not the arrows: those are the game's.
          (loop for (key amount) in `((:page-up ,(- rows)) (:page-down ,rows))
                do (when (key-pressed-p backend key) (incf move amount)))
          (unless (zerop move)
            (chip8:scroll-program session move))))))

(defun read-input (game backend)
  (scroll-listing game backend)
  (let ((batch (game-batch game)))
    ;; A press is for what the pointer went down on, though it may have
    ;; moved on to something else before this update. Holding a key is for
    ;; what the pointer is on now.
    (flet ((pointer-on-p (left top width height)
             (pointer-inside-p backend batch left top width height))
           (pressed-on-p (left top width height)
             (pressed-inside-p backend batch left top width height)))
      (loop with buttons = (buttons game)
            for (nil action) in buttons
            for index from 0
            do (when (multiple-value-call #'pressed-on-p
                       (button-rect (length buttons) index))
                 (act game action)))
      (when (and (chip8:session-needs (emulator-session game))
                 (multiple-value-call #'pressed-on-p (switch-rect)))
        (act game :switch))
      (loop for (key action) in *shortcuts*
            do (when (key-pressed-p backend key) (act game action)))
      (when (plusp (emulator-tap-left game)) (decf (emulator-tap-left game)))
      (dotimes (position 16)
        (let ((pointed (and (keypad-shown-p game)
                            (multiple-value-call #'pointer-on-p
                              (key-rect game position)))))
          (when (and (keypad-shown-p game)
                     (multiple-value-call #'pressed-on-p
                       (key-rect game position)))
            (setf (emulator-tapped game) position
                  (emulator-tap-left game) 6))
          (chip8:set-key (emulator-machine game) (aref *keypad* position)
                         (or (loop for key in (cons (aref *keyboard* position)
                                                    (loop for (key keypad-key) in *more-keys*
                                                          when (= keypad-key (aref *keypad* position))
                                                            collect key))
                                   ;; down, or down and up again since the
                                   ;; last update
                                   thereis (or (key-down-p backend key)
                                               (key-pressed-p backend key)))
                             (and pointed (pointer-down-p backend))
                             (and (plusp (emulator-tap-left game))
                                  (eql position (emulator-tapped game))))))))))

;;; Sounds go round until they are stopped, so each is made to join end to
;;; beginning: a whole number of turns of its wave in a whole number of
;;; samples.

(defun beep-samples ()
  "Half a second of 440 hertz: 220 turns, as a square with its corners
rounded."
  (let ((samples (make-array (floor +sample-rate+ 2)
                             :element-type '(signed-byte 16))))
    (dotimes (n (length samples) samples)
      (let ((wave (sin (* 2 (float pi 1f0) (mod (/ (* 440f0 n) +sample-rate+) 1f0)))))
        (setf (aref samples n)
              (round (* 32767 0.6f0 (max -1f0 (min 1f0 (* 3 wave))))))))))

(defconstant +pattern-rate+ 4000
  "How many bits of its pattern XO-CHIP plays in a second, at a pitch of 64.")

(defun pattern-samples (pattern)
  "PATTERN's 128 bits, first bit first, as XO-CHIP plays them at a pitch of
64. Five turns, which are 0.16 seconds and a whole number of samples. NIL for
a pattern of nothing, which is silence."
  (when (find 0 pattern :test #'/=)
    (let ((samples (make-array (/ (* 5 128 +sample-rate+) +pattern-rate+)
                               :element-type '(signed-byte 16))))
      (dotimes (n (length samples) samples)
        (let ((bit (mod (floor (* n +pattern-rate+) +sample-rate+) 128)))
          (setf (aref samples n)
                (if (logbitp (- 7 (mod bit 8)) (elt pattern (floor bit 8)))
                    19660
                    -19660)))))))

(defparameter *sounds-kept* 64
  "How many sounds are kept ready. A program that plays music by changing its
pattern makes hundreds.")

(defun new-sounds (game backend)
  "The table of GAME's sounds, with room for one more. None is playing."
  (let ((sounds (emulator-sounds game)))
    (when (>= (hash-table-count sounds) *sounds-kept*)
      (loop for sound being the hash-values of sounds
            do (free-sound backend sound))
      (clrhash sounds))
    sounds))

(defun heard-now (machine running)
  "What MACHINE should sound like now, as (name . pitch), or NIL for nothing.
A program that has given a pattern is heard for as long as the sound timer
counts. One that hasn't beeps, as the first machines did: those were silent
for a timer of 1."
  (let ((frames (chip8:machine-sound machine)))
    (cond ((not running) nil)
          ((chip8:machine-own-sound machine)
           (and (plusp frames)
                (cons (coerce (chip8:machine-pattern machine) 'list)
                      (chip8:machine-pitch machine))))
          ((> frames 1) '(:beep . 64)))))

(defun pitch-rate (pitch)
  "How many times faster than at 64 a sound is played at PITCH: 48 steps are
an octave."
  (expt 2f0 (/ (- pitch 64) 48f0)))

(defun sound-named (game backend name)
  "The sound that GAME keeps under NAME, made if it wasn't. NIL for silence."
  (multiple-value-bind (sound made) (gethash name (emulator-sounds game))
    (if made
        sound
        (setf (gethash name (new-sounds game backend))
              (let ((samples (if (eq name :beep)
                                 (beep-samples)
                                 (pattern-samples name))))
                (and samples (make-sound backend samples)))))))

(defun beep (game backend running)
  "Make the machine's sound for as long as its sound timer says. Stop when
the program does: when it is paused, starts again, stops at a fault, or
clears the timer. Start again when the program changes the sound."
  (let ((heard (heard-now (emulator-machine game) running))
        (was (emulator-heard game)))
    (when (and heard was (emulator-beeping game)
               (equal (car heard) (car was))
               (/= (cdr heard) (cdr was)))
      ;; Only the pitch is new: the pattern carries on from where it was.
      (tune-sound backend (emulator-beeping game) (pitch-rate (cdr heard)))
      (setf (emulator-heard game) heard))
    (unless (equal heard (emulator-heard game))
      (when (emulator-beeping game)
        (stop-sound backend (emulator-beeping game)))
      (setf (emulator-heard game) nil
            (emulator-beeping game) nil)
      (when heard
        (let ((sound (sound-named game backend (car heard))))
          ;; A sound that didn't start is tried again at the next update:
          ;; a page plays nothing until it has been tapped, and the program
          ;; may still be sounding then. Silence needs no starting.
          (when (or (null sound)
                    (play-sound backend sound :volume 0.25f0 :loop t
                                :pitch (pitch-rate (cdr heard))))
            (setf (emulator-heard game) heard
                  (emulator-beeping game) sound)))))))

(defmethod setup ((game emulator) backend)
  (setf (emulator-font game) (make-font backend)))

(defmethod update ((game emulator) backend dt)
  (declare (ignore dt))
  (let ((quitting (key-down-p backend :escape)))
    (when quitting (quit backend))
    (read-input game backend)
    ;; ADVANCE says whether the program ran. While it doesn't, the sound
    ;; timer stands still, and there must be no beep; nor when it ran into a
    ;; fault or its end just now; nor when this is the last update, after
    ;; which nobody would stop it.
    (beep game backend
          (and (chip8:advance (emulator-session game))
               (not (chip8:machine-fault (emulator-machine game)))
               (not quitting)))))

;;; --- Render -------------------------------------------------------------

(defparameter *lit* '(0.62f0 0.95f0 0.72f0))
(defparameter *dark* '(0.06f0 0.10f0 0.11f0))
(defparameter *key* '(0.15f0 0.19f0 0.24f0))
(defparameter *dim* '(0.45f0 0.55f0 0.60f0))
(defparameter *text* '(0.85f0 0.90f0 0.92f0))
(defparameter *alarm* '(1f0 0.45f0 0.40f0))
(defparameter *planes*
  (vector *dark* *lit* '(1f0 0.62f0 0.25f0) '(0.95f0 0.95f0 0.85f0))
  "The color of a pixel that is dark, lit in the first plane, lit in the
second, and lit in both.")

;;; The game and backend being drawn, so that the functions below needn't
;;; pass them along.
(defvar *game*)
(defvar *backend*)

(defun rect (x y width height color)
  (destructuring-bind (r g b) color
    (draw-rect *backend* (game-batch *game*) (emulator-font *game*)
               (float x 1f0) (float y 1f0) (float width 1f0) (float height 1f0)
               :r r :g g :b b)))

(defun say (string x y color &key (size 1f0) (align :left))
  (destructuring-bind (r g b) color
    (draw-text *backend* (game-batch *game*) (emulator-font *game*) string
               (float x 1f0) (float y 1f0) size :align align :r r :g g :b b)))

(defun button (label x y width height &key (size 1f0) down)
  (draw-button *backend* (game-batch *game*) (emulator-font *game*) label
               x y width height :size size
               :face (if down *lit* *key*) :ink (if down *dark* *text*)))

(defun parse-color (text)
  "The color that TEXT names as #RRGGBB, or NIL if it doesn't."
  (and (stringp text)
       (= 7 (length text))
       (char= #\# (char text 0))
       (every (lambda (char) (digit-char-p char 16)) (subseq text 1))
       (loop for start from 1 below 7 by 2
             collect (/ (parse-integer text :start start :end (+ start 2)
                                            :radix 16)
                        255f0))))

(defun set-colors (game colors)
  "Draw GAME's screen in COLORS: four of them, each as #RRGGBB, for a pixel
that is dark, lit in the first plane, lit in the second, and lit in both. With
anything else, draw it in the emulator's own. Says whether COLORS were taken."
  (let ((parsed (and (listp colors) (mapcar #'parse-color colors))))
    (setf (emulator-colors game)
          (and (= 4 (length parsed))
               (every #'identity parsed)
               (coerce parsed 'vector)))
    (and (emulator-colors game) t)))

(defun draw-screen (game machine)
  "The machine's screen, in the 256 by 128 units set aside for it. A pixel
is 4 units, or 2 on the 128 by 64 screen."
  (let* ((width (chip8:machine-width machine))
         (height (chip8:machine-height machine))
         (size (/ 256f0 width))
         (colors (or (emulator-colors game) *planes*)))
    (rect +margin+ +screen-top+ 256 128 (aref colors 0))
    ;; One rectangle for each run of pixels of one color in a row.
    (dotimes (y height)
      (let ((x 0))
        (loop while (< x width)
              do (let ((color (chip8:pixel machine x y))
                       (start x))
                   (loop do (incf x)
                         while (and (< x width)
                                    (= color (chip8:pixel machine x y))))
                   (unless (zerop color)
                     (rect (+ +margin+ (* size start))
                           (+ +screen-top+ (* size y))
                           (* size (- x start)) size
                           (aref colors color)))))))))

(defun draw-needs (session)
  "Over the screen, say that the program is for another platform, with a
button that changes to it."
  (let ((title (chip8:platform-title (chip8:session-needs session))))
    (rect (+ +margin+ 16) (+ +screen-top+ 20) 224 92 *key*)
    (say (format nil "THIS PROGRAM NEEDS ~A." title)
         (+ +margin+ 128) (+ +screen-top+ 34) *text* :align :center)
    (say (format nil "THIS MACHINE IS A ~A."
                 (chip8:platform-title (chip8:session-platform session)))
         (+ +margin+ 128) (+ +screen-top+ 50) *dim* :align :center)
    (multiple-value-bind (x y width height) (switch-rect)
      (draw-button *backend* (game-batch *game*) (emulator-font *game*)
                   (format nil "SWITCH TO ~A" title) x y width height
                   :face *lit* :ink *dark*))))

(defun draw-controls (game)
  (let ((buttons (buttons game)))
    (loop for (label) in buttons
          for index from 0
          do (multiple-value-call #'button label
               (button-rect (length buttons) index))))
  (when (keypad-shown-p game)
    (dotimes (position 16)
      (let ((key (aref *keypad* position)))
        (multiple-value-call #'button (chip8:hex key 1)
          (key-rect game position)
          :size (if (> (key-height game) 40f0) 3f0 2f0)
          :down (chip8:key-down-p (emulator-machine game) key))))))

(defun draw-bits (byte x y)
  "BYTE as a row of eight pixels, as a sprite would show it."
  (dotimes (bit 8)
    (when (logbitp (- 7 bit) byte)
      (rect (+ x (* 4 bit)) y 4 4 *lit*))))

(defun draw-debugger (session left top lines)
  "Registers and stack, with the sprite at I beside them, then the program
with PC lit, or from where it was scrolled to. LINES is how many lines of
text there is room for."
  (loop for line in (chip8:register-lines session)
        for y from top by 9
        do (say line left y *text*))
  (loop for byte in (chip8:sprite-rows session)
        for y from top by 4
        do (draw-bits byte (+ left 160) y))
  (loop for (address high low assembly current)
          in (chip8:program-rows session (- lines 9))
        for y from (+ top 72) by +row+
        do (when current
             (rect (- left 2) (- y 1) 148 9 *key*))
           (say (concatenate 'string (chip8:hex address 3) " "
                             (chip8:hex high 2) (chip8:hex low 2) " " assembly)
                left y (if current *lit* *dim*))
           (draw-bits high (+ left 160) y)
           (draw-bits low (+ left 160) (+ y 4)))
  ;; A mark for where the listing is in memory, lit once it was scrolled.
  (let* ((rows (- lines 9))
         (height (* +row+ rows))
         (size (chip8:memory-size (chip8:session-machine session)))
         (start (chip8:session-view session)))
    (rect (+ left 152) (+ top 72) 2 height *dark*)
    (when start
      (rect (+ left 152)
            (+ top 72 (* (- height 6) (/ start (float size 1f0))))
            2 6 (if (chip8:session-scrolled-p session) *lit* *dim*)))))

(defmethod render ((game emulator) backend width height alpha)
  (declare (ignore alpha))
  (let* ((*game* game) (*backend* backend)
         (session (emulator-session game))
         (machine (chip8:session-machine session)))
    (clear-screen backend 0.03f0 0.04f0 0.05f0)
    ;; Tall or wide, whichever shows it bigger.
    (flet ((scale (portrait)
             (setf (emulator-portrait-p game) portrait)
             (multiple-value-bind (view-width view-height) (view-size game)
               (min (/ width view-width) (/ height view-height)))))
      ;; As big either way, it is tall: a narrow screen, with room under
      ;; the game for big keys.
      (setf (emulator-portrait-p game) (>= (scale t) (scale nil))))
    (multiple-value-bind (view-width view-height) (view-size game)
      (fit-view (game-batch game) width height view-width view-height))
    (say (chip8:session-title session) +margin+ 8 *text* :size 1.5f0)
    (say (or (chip8:status session)
             (chip8:platform-title (chip8:session-platform session)))
         264 12 (if (chip8:machine-fault machine) *alarm* *dim*)
         :align :right)
    (draw-screen game machine)
    (when (chip8:session-needs session) (draw-needs session))
    (draw-controls game)
    (multiple-value-bind (left top lines) (debugger-place game)
      (when left (draw-debugger session left top lines)))))
