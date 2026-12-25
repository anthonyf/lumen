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
  ;;   :platform  :CHIP-8 unless given
  ;;   :choice    what to put at address 1FF, where these ROMs look for a
  ;;              menu choice so that they can run unattended
  ;;   :keys      (frame key down-p) events
  '(("1-chip8-logo" "1-chip8-logo" 60)
    ("2-ibm-logo" "2-ibm-logo" 60)
    ("3-corax+" "3-corax+" 300)
    ("4-flags" "4-flags" 400)
    ("5-quirks" "5-quirks" 600 :choice 1)
    ("6-keypad-wait" "6-keypad" 300 :choice 3      ; 3 is the FX0A test
     :keys ((100 7 t) (130 7 nil)))
    ;; The later platforms must still pass the tests of what they share.
    ("3-corax+" "3-corax+" 300 :platform :super-chip)
    ("3-corax+" "3-corax+" 300 :platform :xo-chip)
    ("4-flags" "4-flags" 400 :platform :super-chip)
    ("4-flags" "4-flags" 400 :platform :xo-chip)
    ;; The quirks test's choices are 1 CHIP-8, 2 SUPER-CHIP, 3 XO-CHIP.
    ("5-quirks-super-chip" "5-quirks" 600 :platform :super-chip :choice 2)
    ("5-quirks-xo-chip" "5-quirks" 600 :platform :xo-chip :choice 3)
    ;; The scrolling test's are 1 and 3 for SUPER-CHIP on the small and the
    ;; large screen, and 4 and 5 for XO-CHIP. (2 is for a SUPER-CHIP 1.1
    ;; that scrolled the small screen by half pixels, which this isn't.)
    ("8-scrolling-super-chip-low" "8-scrolling" 600 :platform :super-chip :choice 1)
    ("8-scrolling-super-chip-high" "8-scrolling" 600 :platform :super-chip :choice 3)
    ("8-scrolling-xo-chip-low" "8-scrolling" 600 :platform :xo-chip :choice 4)
    ("8-scrolling-xo-chip-high" "8-scrolling" 600 :platform :xo-chip :choice 5)))

(defun play (rom-name frames &key (platform :chip-8) choice keys)
  "Run a ROM on a new machine for FRAMES frames, and return the machine."
  (let ((machine (chip8:make-machine :platform platform)))
    (chip8:load-rom machine (rom rom-name))
    (when choice (setf (aref (chip8:machine-memory machine) #x1FF) choice))
    (dotimes (frame frames machine)
      (loop for (at key down-p) in keys
            do (when (= at frame) (chip8:set-key machine key down-p)))
      (chip8:run-frame machine (chip8:platform-speed platform)))))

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
  "A CHIP-8 whose program is OCTETS."
  (chip8:load-rom (chip8:make-machine) (coerce octets 'vector)))

(defun ran (platform &rest octets)
  "A machine of PLATFORM after it ran the program OCTETS for a frame."
  (chip8:run-frame (chip8:load-rom (chip8:make-machine :platform platform)
                                   (coerce octets 'vector))
                   100))

(defun register (machine number)
  (aref (chip8:machine-v machine) number))

;;; A lumen backend that draws nothing, for running the whole game.
(defclass fake-backend (lumen:backend)
  ((width :initarg :width) (height :initarg :height)
   (sprites :initform 0 :accessor sprites)
   (beeps :initform 0 :accessor beeps)
   (stops :initform 0 :accessor stops)
   (freed :initform 0 :accessor freed)
   (tuned :initform '() :accessor tuned) ; the pitches set while playing
   (deaf :initform nil :accessor deaf)  ; as a page is before it is tapped
   (played :initform nil :accessor played))) ; the last: (sound pitch loop)
(defmethod lumen:make-sound ((b fake-backend) samples) samples)
(defmethod lumen:play-sound ((b fake-backend) sound &key volume pitch loop)
  (declare (ignore volume))
  (unless (deaf b)
    (setf (played b) (list sound pitch loop))
    (incf (beeps b))))
(defmethod lumen:tune-sound ((b fake-backend) sound pitch)
  (push pitch (tuned b)))
(defmethod lumen:free-sound ((b fake-backend) sound)
  (incf (freed b)))
(defmethod lumen:stop-sound ((b fake-backend) sound)
  (incf (stops b)))
(defmethod lumen:begin-frame ((b fake-backend))
  (values (slot-value b 'width) (slot-value b 'height)))
(defmethod lumen:present ((b fake-backend)))
(defmethod lumen:quit ((b fake-backend)))
(defmethod lumen:clear-screen ((b fake-backend) r g bb))
(defmethod lumen:draw-batch ((b fake-backend) texture batch)
  (incf (sprites b) (lumen:batch-sprites batch)))
(defmethod lumen:make-texture ((b fake-backend) width height pixels)
  (lumen:new-texture :id 1 :width width :height height))

(defmacro check (name form)
  `(let ((ok ,form))
     (format t "~:[FAIL~;ok  ~] ~A~%" ok ,name)
     (unless ok (incf failures))))

(defun failure (program &rest options)
  "What ASSEMBLE says is wrong with PROGRAM, or NIL if it assembles."
  (handler-case (progn (apply #'chip8:assemble program options) nil)
    (chip8:assembly-error (condition) (princ-to-string condition))))

(defun run-tests ()
  (let ((failures 0))
    (loop for (name rom-name frames . options) in *screens*
          do (let* ((machine (apply #'play rom-name frames options))
                    (rows (chip8:screen-rows machine))
                    (expected (uiop:read-file-lines (expected-path name))))
               (check (format nil "~A draws the expected screen~@[ on ~A~]"
                              name (getf options :platform))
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
    (check "and so are the later platforms' instructions"
           (loop for (op pattern)
                   in '((#x00C5 "00CN") (#x00D5 "00DN") (#x00FB "00FB")
                        (#x00FC "00FC") (#x00FD "00FD") (#x00FE "00FE")
                        (#x00FF "00FF") (#x5122 "5XY2") (#x5123 "5XY3")
                        (#xF000 "F000") (#xF301 "FX01") (#xF002 "F002")
                        (#xF130 "FX30") (#xF13A "FX3A") (#xF175 "FX75")
                        (#xF185 "FX85"))
                 always (equal pattern (chip8:instruction-pattern op))))
    (check "those lists cover the whole table"
           (= 50 (length chip8:*instructions*)))
    (check "a platform stops at another's instruction, and says whose it is"
           (and (search "00FF needs SUPER-CHIP"
                        (chip8:machine-fault (ran :chip-8 #x00 #xFF)))
                (search "F000 needs XO-CHIP"
                        (chip8:machine-fault (ran :super-chip #xF0 #x00 #x12 #x34)))
                (null (chip8:machine-fault (ran :super-chip #x00 #xFF #x12 #x02)))))
    (check "XO-CHIP has 64 KB, and F000 loads a long address into I"
           (let ((machine (ran :xo-chip #xF0 #x00 #xAB #xCD #x12 #x04)))
             (and (= 65536 (chip8:memory-size machine))
                  (= #xABCD (chip8:machine-i machine))
                  (= #x204 (chip8:machine-pc machine)))))
    (check "a skip over F000 skips all four bytes"
           ;; SE V0, #00; LD I, long #1234; LD V1, #01; then loop
           (let ((machine (ran :xo-chip #x30 #x00 #xF0 #x00 #x12 #x34
                               #x61 #x01 #x12 #x08)))
             (and (= 1 (register machine 1))
                  (= 0 (chip8:machine-i machine)))))
    (check "but only on XO-CHIP, as F000 is no instruction anywhere else"
           (= 1 (register (chip8:run-frame
                           (chip8:load-rom (chip8:make-machine :platform :super-chip)
                                           (vector #x30 #x00 #xF0 #x00
                                                   #x61 #x01 #x12 #x06))
                           2)
                          1)))
    (check "5XY2 and 5XY3 store and load a range of registers, either way round"
           ;; V1 = 11, V2 = 22, V3 = 33; I = 300; SAVE V3 - V1; LOAD V4 - V6
           (let ((machine (ran :xo-chip #x61 #x11 #x62 #x22 #x63 #x33 #xA3 #x00
                               #x53 #x12 #x54 #x63 #x12 #x0C)))
             (and (equal '(#x33 #x22 #x11)
                         (coerce (subseq (chip8:machine-memory machine) #x300 #x303)
                                 'list))
                  (equal '(#x33 #x22 #x11)
                         (list (register machine 4) (register machine 5)
                               (register machine 6)))
                  (= #x300 (chip8:machine-i machine)))))
    (check "the planes are drawn on separately, and make four colors"
           ;; I = font 0; PLANE 1, draw at 0,0; PLANE 2, draw at 2,0; PLANE 3
           ;; and CLS would clear both, so stop before that.
           (let ((machine (ran :xo-chip #xA0 #x50 #xF1 #x01 #xD0 #x05
                               #x62 #x02 #xF2 #x01 #xD2 #x05 #x12 #x0C)))
             (equal "##@@oo.." (subseq (first (chip8:screen-rows machine)) 0 8))))
    (check "CLS and scrolling leave the other plane alone"
           ;; As above, then with plane 2 still chosen: SCD 1; PLANE 1; CLS.
           (let ((machine (ran :xo-chip #xA0 #x50 #xF1 #x01 #xD0 #x05
                               #x62 #x02 #xF2 #x01 #xD2 #x05
                               #x00 #xC1 #xF1 #x01 #x00 #xE0 #x12 #x12)))
             (and (equal "........" (subseq (first (chip8:screen-rows machine)) 0 8))
                  (equal "..oooo.." (subseq (second (chip8:screen-rows machine)) 0 8)))))
    (check "a sprite with both planes chosen takes two sprites from memory"
           ;; I = font 0; PLANE 3; draw 5 rows: font 0 in plane 1, 1 in plane 2
           (let ((machine (ran :xo-chip #xA0 #x50 #xF3 #x01 #xD0 #x05 #x12 #x06)))
             (equal '("##@#...." "#oo#....")
                    (mapcar (lambda (row) (subseq row 0 8))
                            (subseq (chip8:screen-rows machine) 0 2)))))
    (check "the large screen, 16 by 16 sprites and the big font"
           ;; HIGH; V0 = 7; LD HF, V0; draw 10 rows at 120,0; then at I = 300
           ;; (all zero but for what we put there) draw 16 by 16.
           (let ((machine (ran :super-chip #x00 #xFF #x60 #x07 #xF0 #x30
                               #x61 #x78 #xD1 #x2A #x12 #x0A)))
             (and (= 128 (chip8:machine-width machine))
                  (= 64 (chip8:machine-height machine))
                  (equal "########" (subseq (first (chip8:screen-rows machine)) 120))
                  (equal "......##" (subseq (third (chip8:screen-rows machine)) 120)))))
    (check "sprites clip on SUPER-CHIP and wrap on XO-CHIP"
           ;; I = font 0; V0 = 62; draw 5 rows at 62,0
           (flet ((first-row (platform)
                    (first (chip8:screen-rows
                            (ran platform #xA0 #x50 #x60 #x3E #xD0 #x15
                                 #x12 #x06)))))
             (and (equal "##" (subseq (first-row :super-chip) 62))
                  (equal ".." (subseq (first-row :super-chip) 0 2))
                  (equal "##" (subseq (first-row :xo-chip) 0 2)))))
    (check "a quirk can be changed for one program, until the platform is set"
           (let ((machine (chip8:make-machine :platform :xo-chip)))
             (flet ((wrapped-p ()
                      ;; I = font 0; V0 = 62; draw 5 rows at 62,0
                      (chip8:load-rom machine (vector #xA0 #x50 #x60 #x3E
                                                      #xD0 #x15 #x12 #x06))
                      (chip8:run-frame machine 10)
                      (= 1 (chip8:pixel machine 0 0))))
               (and (wrapped-p)
                    (chip8:set-quirk machine "sprites-clip" t)
                    (not (wrapped-p))
                    (not (chip8:set-quirk machine "no-such-quirk" t))
                    (progn (chip8:set-platform machine :xo-chip)
                           (wrapped-p))))))
    (check "the flags outlast a reset, and EXIT stops the machine"
           ;; V0 = 5A; LD R, V0; EXIT
           (let ((machine (ran :super-chip #x60 #x5A #xF0 #x75 #x00 #xFD)))
             (and (search "ended" (chip8:machine-fault machine))
                  (progn (chip8:reset machine)
                         (= #x5A (aref (chip8:machine-flags machine) 0))))))
    (check "XO-CHIP's sound and pitch are kept for whoever plays them"
           ;; I = 208; AUDIO; V0 = 70; PITCH V0; loop; then the pattern
           (let ((machine (ran :xo-chip #xA2 #x0A #xF0 #x02 #x60 #x70 #xF0 #x3A
                               #x12 #x08 #xAA #x55)))
             (and (= #x70 (chip8:machine-pitch machine))
                  (equal '(#xAA #x55)
                         (coerce (subseq (chip8:machine-pattern machine) 0 2)
                                 'list)))))
    (check "every instruction is assembled from the form that it is written as, and back"
           ;; with each of its operands as nothing, as all it can be, and
           ;; as two things between
           (loop for entry in chip8:*instructions*
                 always (loop for fill in '(#x000 #xFFF #xA5C #x123)
                              always (let* ((op (logior (second entry)
                                                        (logand fill (logxor #xFFFF (first entry)))))
                                            (bytes (chip8:assemble
                                                    (list (chip8:instruction-form op #xBEEF))
                                                    :platform :xo-chip)))
                                       (equal (coerce bytes 'list)
                                              (list* (ash op -8) (logand op 255)
                                                     (and (string= "F000" (third entry))
                                                          '(#xBE #xEF))))))))
    (check "a program is assembled with its labels and its bytes"
           (multiple-value-bind (bytes labels)
               (chip8:assemble '((ld i ball) loop (drw v0 v1 4) (add v0 1)
                                 (jp loop) ball (bytes #x60 #xF0)))
             (and (equalp #(#xA2 #x08 #xD0 #x14 #x70 #x01 #x12 #x02 #x60 #xF0) bytes)
                  (equal '(("LOOP" . #x202) ("BALL" . #x208))
                         (loop for (label . address) in labels
                               collect (cons (symbol-name label) address))))))
    (check "symbols are told by their names, in any package and either case"
           (equalp (chip8:assemble '((ld v0 1) (ld st v0)))
                   (chip8:assemble '((:ld :v0 1) (#:ld #:|st| #:|v0|)))))
    (check "a label is told by its name too, in either case"
           (and (equalp (chip8:assemble '(ball (jp ball)))
                        (chip8:assemble '(ball (jp |ball|))))
                (search "twice" (failure '(ball (cls) |ball|)))))
    (check "the README's program moves its ball without leaving any of it"
           (let ((machine (chip8:make-machine)))
             (chip8:load-rom
              machine
              (chip8:assemble
               '((ld v0 10) (ld v1 12) (ld i ball) (ld v2 6)
                 (drw v0 v1 4)
                 wait (sknp v2) (jp move) (jp wait)
                 move (drw v0 v1 4) (add v0 1) (drw v0 v1 4) (jp wait)
                 ball (bytes #b01100000 #b11110000 #b11110000 #b01100000))))
             (flet ((lit ()
                      (loop for y below 32
                            sum (loop for x below 64
                                      count (plusp (chip8:pixel machine x y))))))
               (chip8:run-frame machine 20)
               (let ((before (lit)))
                 (chip8:set-key machine 6 t)
                 (loop repeat 30 do (chip8:run-frame machine 20))
                 ;; The ball is 12 pixels, wherever it has got to.
                 (and (= 12 before (lit))
                      (/= 10 (aref (chip8:machine-v machine) 0)))))))
    (check "an assembled program runs"
           ;; V0 = 5; V1 = 0; add V0 to V1 and take 1 from V0 until it is 0
           (let ((machine (chip8:make-machine)))
             (chip8:load-rom machine
                             (chip8:assemble '((ld v0 5) (ld v1 0) (ld v2 1)
                                               again (add v1 v0) (sub v0 v2)
                                               (se v0 0) (jp again)
                                               end (jp end))))
             (loop repeat 40 do (chip8:step-machine machine))
             (= 15 (aref (chip8:machine-v machine) 1))))
    (check "another platform's instruction is refused, and the platform named"
           (and (equalp #(#x00 #xC3) (chip8:assemble '((scd 3)) :platform :super-chip))
                (search "SUPER-CHIP" (failure '((scd 3))))
                (search "XO-CHIP" (failure '((ld i (long 0))) :platform :super-chip))))
    (check "what can't be assembled is refused, with the reason"
           (and (search "no label NOWHERE" (failure '((jp nowhere))))
                (search "(ld vx byte)" (failure '((ld v0 300))))
                (search "no instruction FROB" (failure '((frob v1))))
                (search "twice" (failure '(a (cls) a)))
                (search "register" (failure '(v3 (cls))))
                (search "not a byte" (failure '((bytes 256))))
                (search "neither" (failure '(7)))
                (search "neither" (failure '((ld . 5))))
                (search "neither" (failure '((bytes 1 . 2))))
                (search "(ld i long)"
                        (failure '((ld i (long . 512))) :platform :xo-chip))
                (search "(ld i long)"
                        (failure '((ld i (long 1 2))) :platform :xo-chip))))
    (check "a long list of bytes is taken, and a list that goes round is refused"
           (and (= 3000 (length (chip8:assemble
                                 (list (cons 'bytes (make-list 3000 :initial-element 7))))))
                (let ((round (list 'bytes 1 2 3)))
                  (setf (cdr (last round)) (cdr round))
                  (search "neither" (failure (list round))))))
    (check "a label too far for an instruction is said to be so, not to be missing"
           (and (search "TARGET is at #x1000"
                        (failure '(target (jp target)) :start #x1000))
                (equalp #(#xF0 #x00 #x10 #x00)
                        (chip8:assemble '(target (ld i (long target)))
                                        :platform :xo-chip :start #x1000))))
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
      (check "a program that stopped with its sound timer set doesn't run on"
             ;; V0 = 60; sound timer = V0; EXIT
             (let ((session (make-instance 'chip8:session :platform :super-chip)))
               (chip8:load-program session (vector #x60 #x3C #xF0 #x18 #x00 #xFD) "END")
               (and (chip8:advance session)
                    (chip8:machine-fault (chip8:session-machine session))
                    (not (chip8:advance session)))))
      (check "a full stack shows as 16, not as none"
             ;; CALL the next instruction, sixteen times over.
             (let ((session (make-instance 'chip8:session)))
               (chip8:load-program
                session
                (coerce (loop for n from 1 to 17
                              append (list #x22 (* 2 n)))
                        'vector)
                "CALLS")
               (chip8:run-frame (chip8:session-machine session) 16)
               (find "DT:00 ST:00 SP:10" (chip8:register-lines session)
                     :test #'equal)))
      (check "the font's D isn't its B"
             ;; I = where D is; draw 5 rows at 0,0
             (let ((machine (chip8:run-frame
                             (machine-with #x60 #x0D #xF0 #x29 #xD1 #x15 #x12 #x06)
                             10)))
               (equal '("###." "#..#" "#..#" "#..#" "###.")
                      (mapcar (lambda (row) (subseq row 0 4))
                              (subseq (chip8:screen-rows machine) 0 5)))))
      (check "a session runs at the speed that suits its platform"
             (and (= 15 (chip8:session-speed session))
                  (= 200 (chip8:session-speed
                          (make-instance 'chip8:session :platform :xo-chip)))
                  (= 7 (chip8:session-speed
                        (make-instance 'chip8:session :platform :xo-chip
                                                      :speed 7)))))
      (check "the listing stays still while PC is on it, and moves when it isn't"
             ;; Four times LD V0, then JP 300.
             (let* ((session (make-instance 'chip8:session :paused t))
                    (machine (chip8:session-machine session)))
               (chip8:load-program
                session
                (vector #x60 1 #x60 2 #x60 3 #x60 4 #x13 #x00)
                "JUMPS")
               (flet ((top () (first (first (chip8:program-rows session 8))))
                      (lit () (position-if #'fifth (chip8:program-rows session 8)))
                      (steps (n) (loop repeat n do (chip8:step-once session))))
                 (and (= #x1F8 (top)) (= 4 (lit))
                      ;; down the listing, to its last row
                      (progn (steps 3)
                             (and (= #x206 (chip8:machine-pc machine))
                                  (= #x1F8 (top)) (= 7 (lit))))
                      ;; scrolled from there, it moves by as much as asked
                      (progn (chip8:scroll-program session -1)
                             (prog1 (= #x1F6 (top))
                               (chip8:scroll-program session 1)
                               (chip8:follow-program session)))
                      ;; and off the end of it
                      (progn (steps 1) (and (= #x200 (top)) (= 4 (lit))))
                      ;; and far from it
                      (progn (steps 1) (and (= #x2F8 (top)) (= 4 (lit))))
                      ;; started again, with the start still on it, it stays
                      (progn (chip8:scroll-program session -124)
                             (chip8:start-over session)
                             (and (= #x200 (top)) (= 0 (lit))
                                  (not (chip8:session-scrolled-p session))))
                      (progn (steps 5) (= #x2F8 (top)))
                      ;; scrolled, it pauses, and stays
                      (progn (chip8:toggle-pause session)
                             (chip8:scroll-program session -2)
                             (and (chip8:session-paused-p session)
                                  (= #x2F4 (top)) (= 6 (lit))))
                      ;; continued, PC is still on it, so it stays
                      (progn (chip8:toggle-pause session)
                             (and (not (chip8:session-paused-p session))
                                  (= #x2F4 (top))))))))
      (check "the listing stops at the end of memory"
             (progn (chip8:scroll-program session 100000)
                    (prog1 (equal '(#xFFE) (mapcar #'first (chip8:program-rows session 8)))
                      (chip8:follow-program session))))
      (check "a session says which platform a program turns out to need"
             ;; The quirks test, told to test SUPER-CHIP, on a CHIP-8.
             (let* ((session (make-instance 'chip8:session))
                    (machine (chip8:session-machine session)))
               (chip8:load-program session (rom "5-quirks") "QUIRKS")
               (setf (aref (chip8:machine-memory machine) #x1FF) 2)
               (loop repeat 600 do (chip8:advance session))
               (and (eq :chip-8 (chip8:session-platform session))
                    (eq :super-chip (chip8:session-needs session))
                    (search "needs SUPER-CHIP" (chip8:status session))
                    ;; It changes only when asked to, and starts again.
                    (chip8:switch-platform session)
                    (eq :super-chip (chip8:session-platform session))
                    (null (chip8:session-needs session))
                    (= 30 (chip8:session-speed session))
                    (progn
                      (setf (aref (chip8:machine-memory machine) #x1FF) 2)
                      (loop repeat 600 do (chip8:advance session))
                      (equal (chip8:screen-rows machine)
                             (uiop:read-file-lines
                              (expected-path "5-quirks-super-chip")))))))
      (check "a chosen speed stays when the platform changes for a program"
             ;; 15 is also what suits a CHIP-8, but here it was asked for.
             (let ((session (make-instance 'chip8:session :speed 15)))
               (chip8:load-program session (vector #x00 #xFF) "HIGH")
               (chip8:advance session)
               (chip8:switch-platform session)
               (and (eq :super-chip (chip8:session-platform session))
                    (= 15 (chip8:session-speed session))
                    (chip8:load-program session (make-array 5000 :initial-element 0) "BIG")
                    (eq :xo-chip (chip8:session-platform session))
                    (= 15 (chip8:session-speed session))
                    ;; Choosing a platform is a new start.
                    (progn (chip8:change-platform session :xo-chip)
                           (= 200 (chip8:session-speed session))))))
      (check "a program that couldn't be loaded needs no platform"
             (let ((session (make-instance 'chip8:session)))
               (chip8:load-program session (vector #x00 #xFF) "HIGH")
               (chip8:advance session)
               (and (eq :super-chip (chip8:session-needs session))
                    (not (chip8:load-program session (make-array 70000)))
                    (null (chip8:session-needs session)))))
      (check "a program too big for anything else is run as XO-CHIP"
             (let ((session (make-instance 'chip8:session)))
               (and (chip8:load-program session (make-array 5000 :initial-element 0) "BIG")
                    (eq :xo-chip (chip8:session-platform session))
                    (= 200 (chip8:session-speed session)))))
      (check "a session refuses a ROM that doesn't fit, and says why"
             (and (not (chip8:load-program session (make-array 70000)))
                  (search "70000" (chip8:session-title session))))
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
    (let ((session (make-instance 'chip8:session)))
      (chip8:load-program session (rom "8-scrolling") "SCROLL")
      (chip8:change-platform session :xo-chip)
      (check "changing platform starts the same program again on the new one"
             (and (eq :xo-chip (chip8:session-platform session))
                  (= 200 (chip8:session-speed session))
                  (equal "SCROLL" (chip8:session-title session))
                  (= #x200 (chip8:machine-pc (chip8:session-machine session)))
                  (chip8:advance session))))
    (let ((session (make-instance 'chip8:session :platform :xo-chip
                                                 :paused t)))
      ;; LD I, long #1234; JP #200
      (chip8:load-program session (vector #xF0 #x00 #x12 #x34 #x12 #x00) "LONG")
      (check "the debugger lists the address after F000 as an address"
             (equal '("LD I, long" "#1234" "JP #200")
                    (mapcar #'fourth (chip8:program-rows session 3 0))))
      (chip8:step-once session)
      (check "but not when that F000 is itself the address that was loaded"
             ;; LD I, long #F000; LD V1, #01; JP #206
             (let ((session (make-instance 'chip8:session :platform :xo-chip
                                                          :paused t)))
               (chip8:load-program session (vector #xF0 #x00 #xF0 #x00
                                                   #x61 #x01 #x12 #x06)
                                   "LONG")
               (chip8:step-once session)
               (chip8:step-once session)
               (equal '("LD V1, #01" "JP #206")
                      (mapcar #'fourth (chip8:program-rows session 2 1)))))
      (check "and also when F000 is just above the first row"
             ;; PC is 204 now, and one row above it is asked for.
             (equal '("#1234" "JP #200")
                    (mapcar #'fourth (chip8:program-rows session 2 1)))))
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
        (flet ((press (key)
                 (lumen:note-key backend key t)
                 (lumen:frame game backend lumen:+step+)
                 (lumen:note-key backend key nil)
                 (lumen:frame game backend lumen:+step+)))
          (lumen:note-key backend :space t)
          (lumen:frame game backend lumen:+step+)
          (check "Space is the keypad's 6, and doesn't pause the program"
                 (and (chip8:key-down-p machine 6)
                      (not (chip8:session-paused-p session))))
          (lumen:note-key backend :space nil)
          (lumen:frame game backend lumen:+step+)
          (check "until it is let go" (not (chip8:key-down-p machine 6)))
          (press :p)
          (check "P pauses" (chip8:session-paused-p session))
          (press :p)
          (check "and continues" (not (chip8:session-paused-p session)))
          (press :p)
          (press :backspace)
          (check "Backspace starts again, still paused"
                 (and (chip8:session-paused-p session)
                      (= #x200 (chip8:machine-pc machine))))
          ;; Enter stays down: a later test lets it go.
          (lumen:note-key backend :enter t)
          (lumen:frame game backend lumen:+step+)
          (check "Enter runs one instruction"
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
        ;; The program is paused at 202, and the debugger is shown when it
        ;; is beside the game.
        (when (> (first size) (second size))
          ;; Where the last frame left the listing. Asking for its rows
          ;; here could move it.
          (flet ((first-address () (chip8:session-view session))
                 (point (y state)
                   (multiple-value-bind (x y)
                       (lumen:from-view (lumen:game-batch game) 300 y)
                     (lumen:note-pointer backend x y state))
                   (lumen:frame game backend lumen:+step+)))
            (let ((start (first-address)))
              (lumen:note-scroll backend 2.5)
              (lumen:frame game backend lumen:+step+)
              (lumen:note-scroll backend 0.5)
              (lumen:frame game backend lumen:+step+)
              (check "the wheel scrolls the listing, and parts of a row add up"
                     (= (+ start 6) (first-address)))
              (check "each arrow is a key of the keypad, and leaves the listing"
                     (loop for (arrow key) in '((:up 5) (:left 7) (:down 8) (:right 9))
                           always (progn
                                    (lumen:note-key backend arrow t)
                                    (lumen:frame game backend lumen:+step+)
                                    (prog1 (and (chip8:key-down-p machine key)
                                                (= (+ start 6) (first-address)))
                                      (lumen:note-key backend arrow nil)
                                      (lumen:frame game backend lumen:+step+)))))
              (lumen:note-scroll backend -1)
              (lumen:frame game backend lumen:+step+)
              (check "the wheel moves it back a row"
                     (= (+ start 4) (first-address)))
              (point 200 :down)
              ;; The last move and the lift come between two updates.
              (multiple-value-bind (x y)
                  (lumen:from-view (lumen:game-batch game) 300 176)
                (lumen:note-pointer backend x y :moved))
              (point 176 :up)
              (check "dragging the listing up three rows shows three rows more"
                     (= (+ start 10) (first-address)))
              ;; Down, a move and up, all between two updates.
              (let ((before (first-address)))
                (flet ((note (y state)
                         (multiple-value-bind (x y)
                             (lumen:from-view (lumen:game-batch game) 300 y)
                           (lumen:note-pointer backend x y state))))
                  (note 200 :down) (note 176 :moved) (note 176 :up))
                (lumen:frame game backend lumen:+step+)
                (check "a drag quicker than an update still moves the listing"
                       (= (+ before 6) (first-address))))
              ;; A program that needs another machine, and its panel.
              (chip8:load-program session (vector #x00 #xFF) "HIGH")
              (setf (chip8:session-paused-p session) nil)
              (lumen:frame game backend lumen:+step+)
              (flet ((note (x y state)
                       (multiple-value-bind (x y)
                           (lumen:from-view (lumen:game-batch game) x y)
                         (lumen:note-pointer backend x y state))))
                ;; Down on the listing, then onto the button and up.
                (note 300 200 :down) (note 100 110 :moved) (note 100 110 :up)
                (lumen:frame game backend lumen:+step+)
                (check "a drag that ends on the switch button doesn't press it"
                       (eq :chip-8 (chip8:session-platform session)))
                (note 100 110 :down) (note 100 110 :up)
                (lumen:frame game backend lumen:+step+)
                (check "a press on it does"
                       (eq :super-chip (chip8:session-platform session))))
              (chip8:change-platform session :chip-8)
              (chip8:load-program session (rom "2-ibm-logo") "IBM")
              (setf (chip8:session-paused-p session) nil)
              (lumen:note-scroll backend 1)
              (lumen:frame game backend lumen:+step+)
              (check "scrolling the listing pauses the program"
                     (chip8:session-paused-p session))
              (chip8:load-program session (rom "2-ibm-logo") "IBM")
              (chip8:step-once session)
              (point 110 :down)
              (loop repeat 20 do (point 290 :moved) (point 290 :up)
                                 (point 110 :down))
              (point 110 :up)
              (check "it stops at the start of memory" (= 0 (first-address)))
              (check "and the listing is marked as scrolled"
                     (chip8:session-scrolled-p session))
              (lumen:note-key backend :enter nil) ; it was left held above
              (lumen:note-key backend :enter t)
              (lumen:frame game backend lumen:+step+)
              (check "a step brings the listing back to PC"
                     (and (not (chip8:session-scrolled-p session))
                          (= #x204 (chip8:machine-pc machine))
                          (= (- #x204 8) (first-address)))))))
        ;; Hide the debugger, then the keypad, and show them again.
        (flet ((press (key)
                 (lumen:note-key backend key t)
                 (lumen:note-key backend key nil)
                 (lumen:frame game backend lumen:+step+))
               (tap (x y)
                 (multiple-value-bind (x y)
                     (lumen:from-view (lumen:game-batch game) x y)
                   (lumen:note-pointer backend x y :down)
                   (lumen:note-pointer backend x y :up))
                 (lumen:frame game backend lumen:+step+)
                 (lumen:frame game backend lumen:+step+)))
          (let ((paused (chip8:session-paused-p session)))
            (press :l)
            ;; Where the PAUSE button was is now the top of the keypad.
            (tap 40 168)
            (check "L hides the debugger, and its buttons with it"
                   (and (not (chip8/game:emulator-debugging-p game))
                        (eq paused (chip8:session-paused-p session))
                        (chip8:key-down-p machine 1))))
          (loop repeat 8 do (lumen:frame game backend lumen:+step+))
          (press :k)
          (tap 40 168)
          (check "K hides the keypad, and then a tap there is no key"
                 (and (not (chip8/game:emulator-keypad-p game))
                      (not (chip8:key-down-p machine 1))))
          (check "a color is read from #RRGGBB, and from nothing else"
                 (and (equal '(1f0 0f0 0.2f0) (chip8/game:parse-color "#ff0033"))
                      (notany #'chip8/game:parse-color
                              '("ff0033" "#ff003" "#ff003g" "red" nil 7))))
          (check "a program's four colors are taken for its screen"
                 (and (chip8/game:set-colors game '("#000000" "#ffffff" "#ff0000" "#00ff00"))
                      (equal '(1f0 0f0 0f0)
                             (aref (chip8/game:emulator-colors game) 2))))
          (check "anything but four colors gives the emulator's own back"
                 (and (not (chip8/game:set-colors game '("#000000" "#ffffff" "red" "#00ff00")))
                      (null (chip8/game:emulator-colors game))
                      (progn (chip8/game:set-colors game '("#000000" "#ffffff" "#ff0000" "#00ff00"))
                             (not (chip8/game:set-colors game nil)))
                      (null (chip8/game:emulator-colors game))))
          (check "with neither, the game's screen is all there is"
                 (multiple-value-bind (width height) (chip8/game::view-size game)
                   (and (= 272 width) (= 162 height))))
          (press :l)
          (press :k)
          (check "and both come back"
                 (and (chip8/game:emulator-debugging-p game)
                      (chip8/game:emulator-keypad-p game))))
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
        (check "one beep for one setting of the sound timer"
               (and (= 1 (beeps backend)) (= 0 (stops backend))))
        (chip8:toggle-pause session)
        (loop repeat 30 do (lumen:frame game backend lumen:+step+))
        (check "pausing stops the beep, once"
               (and (= 1 (beeps backend)) (= 1 (stops backend))))
        (chip8:toggle-pause session)
        (loop repeat 5 do (lumen:frame game backend lumen:+step+))
        (check "and it sounds again, for what is left, when the program goes on"
               (and (= 2 (beeps backend)) (= 1 (stops backend))))
        (chip8:start-over session)
        (lumen:frame game backend lumen:+step+)
        (lumen:frame game backend lumen:+step+)
        (check "a program that starts again and sets its beep anew is heard without a break"
               (and (= 2 (beeps backend)) (= 1 (stops backend))))
        (check "the beep goes round until it is stopped, at its own pitch"
               (destructuring-bind (sound pitch loop) (played backend)
                 (and loop (= 1 pitch)
                      ;; 220 turns of 440 hertz: the end meets the beginning
                      (= (length sound) (/ lumen:+sample-rate+ 2)))))
        ;; I = 20E; AUDIO; V0 = 3C; ST = V0; V1 = 70; PITCH V1; loop; then
        ;; a pattern of one bit on, 127 off, and with it one of nothing.
        (chip8:load-program session
                            (concatenate 'vector
                                         #(#xA2 #x0E #xF0 #x02 #x60 #x3C #xF0 #x18
                                           #x61 #x70 #xF1 #x3A #x12 #x0C #x80 #x00)
                                         (make-array 30 :initial-element 0))
                            "OWN")
        (chip8:change-platform session :xo-chip)
        (setf (chip8:session-paused-p session) nil)
        (let ((beeps (beeps backend)))
          (loop repeat 3 do (lumen:frame game backend lumen:+step+))
          (check "a program's own sound is its pattern, played by its pitch"
                 (destructuring-bind (sound pitch loop) (played backend)
                   (and (= (1+ beeps) (beeps backend))
                        loop
                        (= pitch 2)     ; 48 above 64: an octave up
                        ;; five turns of 128 bits at 4000 a second
                        (= 3528 (length sound))
                        ;; the first bit lasts 22050/4000 samples, then off
                        (every #'plusp (subseq sound 0 5))
                        (every #'minusp (subseq sound 6 700))
                        (plusp (aref sound 706))))))
        ;; I = 20E; AUDIO; V0 = 3C; ST = V0; V1 = 40; PITCH V1; then a
        ;; pitch of 70 and back to the loop that waits.
        (chip8:load-program session
                            (concatenate 'vector
                                         #(#xA2 #x12 #xF0 #x02 #x60 #x3C #xF0 #x18
                                           #x61 #x40 #xF1 #x3A #x61 #x70 #xF1 #x3A
                                           #x12 #x10 #x80 #x00)
                                         (make-array 16 :initial-element 0))
                            "PITCH")
        (setf (chip8:session-paused-p session) nil
              (chip8:session-speed session) 6) ; as far as the first PITCH
        (lumen:frame game backend lumen:+step+)
        (let ((beeps (beeps backend))
              (stops (stops backend)))
          (setf (tuned backend) '())
          (lumen:frame game backend lumen:+step+)
          (check "a new pitch alone changes the sound where it plays, without starting it again"
                 (and (= beeps (beeps backend))
                      (= stops (stops backend))
                      (equal '(2f0) (tuned backend)))))
        ;; The same, with I at the pattern of nothing.
        (chip8:load-program session
                            (concatenate 'vector
                                         #(#xA2 #x10 #xF0 #x02 #x60 #x3C #xF0 #x18
                                           #x12 #x08)
                                         (make-array 30 :initial-element 0))
                            "QUIET")
        (setf (chip8:session-paused-p session) nil)
        (let ((beeps (beeps backend)))
          (loop repeat 3 do (lumen:frame game backend lumen:+step+))
          (check "a pattern of nothing is silence, not the beep"
                 (= beeps (beeps backend))))
        ;; A page plays nothing until it is tapped.
        (chip8:load-program session #(#x60 #xF0 #xF0 #x18 #x12 #x04) "EARLY")
        (setf (chip8:session-paused-p session) nil
              (deaf backend) t)
        (let ((beeps (beeps backend))
              (stops (stops backend)))
          (loop repeat 5 do (lumen:frame game backend lumen:+step+))
          (setf (deaf backend) nil)
          (loop repeat 5 do (lumen:frame game backend lumen:+step+))
          (check "a sound that couldn't start is started once it can, and once"
                 (and (= (1+ beeps) (beeps backend))
                      (= stops (stops backend)))))
        ;; A program that plays a tune by changing its pattern: here, the
        ;; emulator is asked for more sounds than it keeps.
        (let ((sounds (chip8/game::emulator-sounds game)))
          (dotimes (n (* 2 chip8/game::*sounds-kept*))
            (setf (gethash n (chip8/game::new-sounds game backend)) n))
          (check "sounds are given back once there are too many to keep"
                 (and (<= (hash-table-count sounds) chip8/game::*sounds-kept*)
                      (>= (freed backend) chip8/game::*sounds-kept*))))
        (chip8:change-platform session :chip-8)
        (chip8:load-program session #(#x60 #x3C #xF0 #x18 #x12 #x04) "BEEP")
        (setf (chip8:session-paused-p session) nil)
        (lumen:frame game backend lumen:+step+)
        ;; LD V0, #3C; LD ST, V0; then an instruction that there isn't.
        (chip8:load-program session #(#x60 #x3C #xF0 #x18 #xFF #xFF) "FAULT")
        (let ((beeps (beeps backend))
              (stops (stops backend)))
          (lumen:frame game backend lumen:+step+)
          (check "a program that stops at a fault doesn't beep, even once"
                 (and (chip8:machine-fault machine)
                      (= 60 (chip8:machine-sound machine))
                      (= beeps (beeps backend))))
          (check "and the beep that was sounding is stopped in that update"
                 (= (+ stops 1) (stops backend)))
          (loop repeat 3 do (lumen:frame game backend lumen:+step+))
          (check "nor later" (= beeps (beeps backend))))
        ;; V0 = 60; ST = V0; V1 = 30; DT = V1; wait until DT is 0;
        ;; V0 = 0; ST = V0; then loop. So it clears the timer after half a
        ;; second of a one-second beep.
        (chip8:load-program session
                            #(#x60 #x3C #xF0 #x18 #x61 #x1E #xF1 #x15
                              #xF2 #x07 #x32 #x00 #x12 #x08
                              #x60 #x00 #xF0 #x18 #x12 #x12)
                            "CLEAR")
        (loop repeat 5 do (lumen:frame game backend lumen:+step+))
        (let ((beeps (beeps backend))
              (stops (stops backend)))
          (loop until (zerop (chip8:machine-sound machine))
                repeat 100
                do (lumen:frame game backend lumen:+step+))
          (check "a program that clears the sound timer stops its beep at once"
                 (and (= beeps (beeps backend))
                      (= (+ stops 1) (stops backend))))
          (loop repeat 10 do (lumen:frame game backend lumen:+step+))
          (check "and it is neither started nor stopped again"
                 (and (= beeps (beeps backend))
                      (= (+ stops 1) (stops backend)))))
        (chip8:start-over session)
        (loop repeat 5 do (lumen:frame game backend lumen:+step+))
        (let ((beeps (beeps backend))
              (stops (stops backend)))
          (lumen:note-key backend :escape t)
          (lumen:frame game backend lumen:+step+)
          (check "Escape stops the beep in the last update"
                 (and (= beeps (beeps backend))
                      (= (+ stops 1) (stops backend)))))))
    (when (plusp failures) (error "~D test~:P failed." failures))
    t))
