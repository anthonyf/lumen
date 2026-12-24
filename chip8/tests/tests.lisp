;;;; Run with (asdf:test-system "chip8"). No window is needed: the test ROMs
;;;; run on a bare machine, and what they draw is compared with the pictures
;;;; in tests/expected/. Each picture was checked by eye once; the ROMs draw
;;;; a tick next to every instruction that works.
(defpackage #:chip8/tests
  (:use #:cl)
  (:export #:run-tests #:record))
(in-package #:chip8/tests)

(defun project-file (name)
  (asdf:system-relative-pathname "chip8" name))

(defun read-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((rom (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence rom in)
      rom)))

(defun rom (name)
  (read-octets (project-file (format nil "roms/~A.ch8" name))))

(defparameter *screens*
  ;; name of the picture, ROM, frames to run, then options:
  ;;   :choice  what to put at address 1FF, where these ROMs look for a menu
  ;;            choice so that they can run unattended
  ;;   :keys    (frame key down-p) events
  '(("1-chip8-logo" "1-chip8-logo" 60)
    ("2-ibm-logo" "2-ibm-logo" 60)
    ("3-corax+" "3-corax+" 300)
    ("4-flags" "4-flags" 400)
    ("5-quirks" "5-quirks" 600 :choice 1)          ; 1 is the original CHIP-8
    ("6-keypad-wait" "6-keypad" 300 :choice 3      ; 3 is the FX0A test
     :keys ((100 7 t) (130 7 nil)))))

(defun play (rom-name frames &key choice keys)
  "Run a ROM on a new machine for FRAMES frames, and return the machine."
  (let ((machine (chip8:make-machine)))
    (chip8:load-rom machine (rom rom-name))
    (when choice (setf (aref (chip8:machine-memory machine) #x1FF) choice))
    (dotimes (frame frames machine)
      (loop for (at key down-p) in keys
            do (when (= at frame) (chip8:set-key machine key down-p)))
      (chip8:run-frame machine 15))))

(defun expected-path (name)
  (project-file (format nil "tests/expected/~A.txt" name)))

(defun record ()
  "Write the pictures again from what the ROMs draw now. Look at them before
you keep them."
  (loop for (name rom-name frames . options) in *screens*
        do (with-open-file (out (expected-path name) :direction :output
                                                     :if-exists :supersede)
             (format out "~{~A~%~}"
                     (chip8:screen-rows (apply #'play rom-name frames options))))))

(defun machine-with (&rest octets)
  "A machine whose program is OCTETS."
  (chip8:load-rom (chip8:make-machine) (coerce octets 'vector)))

;;; A lumen backend that draws nothing, for running the whole game.
(defclass fake-backend (lumen:backend)
  ((width :initarg :width) (height :initarg :height)
   (sprites :initform 0 :accessor sprites)
   (beeps :initform 0 :accessor beeps)))
(defmethod lumen:make-sound ((b fake-backend) samples) samples)
(defmethod lumen:play-sound ((b fake-backend) sound &key volume pitch)
  (declare (ignore volume pitch))
  (incf (beeps b)))
(defmethod lumen:begin-frame ((b fake-backend))
  (values (slot-value b 'width) (slot-value b 'height)))
(defmethod lumen:present ((b fake-backend)))
(defmethod lumen:clear-screen ((b fake-backend) r g bb))
(defmethod lumen:draw-batch ((b fake-backend) texture batch)
  (incf (sprites b) (lumen:batch-sprites batch)))
(defmethod lumen:make-texture ((b fake-backend) width height pixels)
  (lumen:new-texture :id 1 :width width :height height))

(defmacro check (name form)
  `(let ((ok ,form))
     (format t "~:[FAIL~;ok  ~] ~A~%" ok ,name)
     (unless ok (incf failures))))

(defun run-tests ()
  (let ((failures 0))
    (loop for (name rom-name frames . options) in *screens*
          do (let* ((machine (apply #'play rom-name frames options))
                    (rows (chip8:screen-rows machine))
                    (expected (uiop:read-file-lines (expected-path name))))
               (check (format nil "~A draws the expected screen" name)
                      (and (null (chip8:machine-fault machine))
                           (equal rows expected)))
               (unless (equal rows expected)
                 (format t "~{     ~A~%~}" rows))))
    (check "7-beep sets the sound timer"
           (let ((machine (chip8:make-machine)))
             (chip8:load-rom machine (rom "7-beep"))
             (loop repeat 120
                   do (chip8:run-frame machine 15)
                   thereis (> (chip8:machine-sound machine) 1))))
    (check "every instruction is found by its pattern"
           (loop for (op pattern)
                   in '((#x00E0 "00E0") (#x00EE "00EE") (#x1A19 "1NNN")
                        (#x2321 "2NNN") (#x3E12 "3XNN") (#x4ABC "4XNN")
                        (#x5190 "5XY0") (#x6DEF "6XNN") (#x7999 "7XNN")
                        (#x8BA0 "8XY0") (#x8D91 "8XY1") (#x89A2 "8XY2")
                        (#x8FB3 "8XY3") (#x8EC4 "8XY4") (#x8DD5 "8XY5")
                        (#x8CE6 "8XY6") (#x8BF7 "8XY7") (#x8A1E "8XYE")
                        (#x9820 "9XY0") (#xA1AF "ANNN") (#xB765 "BNNN")
                        (#xC1AB "CXNN") (#xD23B "DXYN") (#xE39E "EX9E")
                        (#xE4A1 "EXA1") (#xF507 "FX07") (#xF60A "FX0A")
                        (#xF715 "FX15") (#xF818 "FX18") (#xF91E "FX1E")
                        (#xFA29 "FX29") (#xFB33 "FX33") (#xFC55 "FX55")
                        (#xFD65 "FX65"))
                 always (equal pattern (chip8:instruction-pattern op))))
    (check "that list covers the whole table"
           (= 34 (length chip8:*instructions*)))
    (check "disassembly fills in the operands"
           (and (equal "ADD V3, V4" (chip8:disassemble-instruction #x8344))
                (equal "LD VA, #2F" (chip8:disassemble-instruction #x6A2F))
                (equal "JP #ABC" (chip8:disassemble-instruction #x1ABC))
                (equal "DRW V1, V2, 15" (chip8:disassemble-instruction #xD12F))
                (null (chip8:disassemble-instruction #x5121))))
    (check "an unknown instruction stops the machine and says where"
           (let ((machine (machine-with #x60 #x01 #xFF #xFF)))
             (chip8:run-frame machine 15)
             (chip8:run-frame machine 15)
             (and (equal "Unknown instruction FFFF at 202"
                         (chip8:machine-fault machine))
                  (= 1 (aref (chip8:machine-v machine) 0)))))
    (check "a return without a call is a fault, and so is a 17th call"
           (and (chip8:machine-fault
                 (chip8:run-frame (machine-with #x00 #xEE) 15))
                (search "nested"
                        (chip8:machine-fault
                         (chip8:run-frame (machine-with #x22 #x00) 100)))))
    (check "a ROM that doesn't fit is refused"
           (handler-case (progn (chip8:load-rom (chip8:make-machine)
                                                (make-array 3585))
                                nil)
             (error () t)))
    (check "FX0A waits for a key to go down and come up"
           (let ((machine (machine-with #xF3 #x0A #x12 #x02)))
             (flet ((frame () (chip8:run-frame machine 15)
                      (chip8:machine-pc machine)))
               (and (= #x200 (frame))
                    (progn (chip8:set-key machine #xB t) (= #x200 (frame)))
                    (progn (chip8:set-key machine #xB nil) (= #x202 (frame)))
                    (= #xB (aref (chip8:machine-v machine) 3))))))
    (let ((session (make-instance 'chip8:session)))
      (check "a session with no program says so, and doesn't run"
             (and (equal "NO PROGRAM" (chip8:status session))
                  (null (chip8:advance session))))
      (check "a session refuses a ROM that doesn't fit, and says why"
             (and (not (chip8:load-program session (make-array 4000)))
                  (search "4000" (chip8:session-title session))))
      (chip8:load-program session (rom "2-ibm-logo") "IBM")
      (chip8:step-once session)
      (chip8:step-once session)
      (check "stepping pauses, and the debugger's rows follow PC"
             (and (equal "PAUSED" (chip8:status session))
                  ;; Two instructions before PC are shown above it.
                  (equal '(#x200 #x00 #xE0 "CLS" nil)
                         (first (chip8:program-rows session 8 2)))
                  (equal '(#x204 #x60 #x0C "LD V0, #0C" t)
                         (third (chip8:program-rows session 8 2)))
                  (equal "I:022A  PC:0204"
                         (fifth (chip8:register-lines session)))
                  ;; I points at the top of the logo's first letter.
                  (equal '(#xFF 0 #xFF)
                         (subseq (chip8:sprite-rows session) 0 3)))))
    (dolist (size '((968f0 584f0) (390f0 800f0)))
      (let* ((backend (make-instance 'fake-backend :width (first size)
                                                   :height (second size)))
             (session (make-instance 'chip8:session))
             (machine (chip8:session-machine session))
             (game (make-instance 'chip8/game:emulator :session session)))
        (lumen:setup game backend)
        (lumen:frame game backend lumen:+step+) ; with no program
        (chip8:load-program session (rom "2-ibm-logo") "IBM")
        (loop repeat 60 do (lumen:frame game backend lumen:+step+))
        (check (format nil "the game runs and draws at ~D by ~D"
                       (round (first size)) (round (second size)))
               (and (equal (chip8:screen-rows machine)
                           (uiop:read-file-lines (expected-path "2-ibm-logo")))
                    (> (sprites backend) 100)))
        (dolist (key '(:space :backspace :enter))
          (lumen:note-key backend key t)
          (lumen:frame game backend lumen:+step+))
        (check "Space pauses, Backspace starts again, Enter runs one instruction"
               (and (chip8:session-paused-p session)
                    (= #x202 (chip8:machine-pc machine))))
        ;; The 2 key is the second of the top row of the keypad.
        (multiple-value-bind (x y) (lumen:from-view (lumen:game-batch game) 100 195)
          (lumen:note-pointer backend x y :down))
        (lumen:frame game backend lumen:+step+)
        (check "a tap on the keypad holds that key"
               (chip8:key-down-p machine 2))
        (lumen:note-pointer backend 0 0 :up)
        (multiple-value-bind (x y) (lumen:from-view (lumen:game-batch game) 30 195)
          (lumen:note-pointer backend x y :down)
          (lumen:note-pointer backend x y :up))
        (lumen:frame game backend lumen:+step+)
        (lumen:frame game backend lumen:+step+)
        (check "a tap too quick to see still holds its key for a moment"
               (and (chip8:key-down-p machine 1)
                    (not (chip8:key-down-p machine 2))))
        (loop repeat 6 do (lumen:frame game backend lumen:+step+))
        (check "and then lets go" (not (chip8:key-down-p machine 1)))
        (lumen:note-key backend :v t)
        (lumen:note-key backend :v nil)
        (lumen:frame game backend lumen:+step+)
        (check "a key pressed and released between two updates is still seen"
               (chip8:key-down-p machine #xF))
        (lumen:frame game backend lumen:+step+)
        (check "for one update" (not (chip8:key-down-p machine #xF)))
        ;; LD V0, #3C; LD ST, V0; then loop: a one-second beep.
        (chip8:load-program session #(#x60 #x3C #xF0 #x18 #x12 #x04) "BEEP")
        (setf (chip8:session-paused-p session) nil)
        (loop repeat 5 do (lumen:frame game backend lumen:+step+))
        (chip8:toggle-pause session)
        (loop repeat 30 do (lumen:frame game backend lumen:+step+))
        (chip8:toggle-pause session)
        (loop repeat 5 do (lumen:frame game backend lumen:+step+))
        (check "one beep for one setting of the sound timer, paused or not"
               (= 1 (beeps backend)))))
    (when (plusp failures) (error "~D test~:P failed." failures))
    t))
