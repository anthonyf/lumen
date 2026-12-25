;;;; The CHIP-8 machine itself: memory, registers, screen, keys and timers.
;;;; Plain Common Lisp with no dependencies, so it runs the same on a desktop,
;;;; in a browser and in tests without a window.
;;;;
;;;; It can be one of three machines (see *PLATFORMS*): the original CHIP-8
;;;; of the COSMAC VIP, SUPER-CHIP, or XO-CHIP. They differ in which
;;;; instructions they have and in how some shared ones behave ("quirks").
;;;;
;;;; The instructions are a table; see DEFINE-INSTRUCTIONS below.
(defpackage #:chip8
  (:use #:cl)
  (:export #:register-number
           #:machine #:make-machine #:reset #:load-rom #:set-platform #:set-quirk
           #:machine-needs
           #:run-frame #:step-machine #:tick-timers #:execute #:set-key #:key-down-p
           #:*instructions* #:instruction-pattern #:disassemble-instruction
           #:*platforms* #:platform-title #:platform-speed
           #:machine-platform #:machine-memory #:memory-size
           #:machine-v #:machine-i #:machine-pc #:machine-sp
           #:machine-delay #:machine-sound #:machine-fault #:machine-screen
           #:machine-stack #:machine-width #:machine-height #:machine-plane
           #:machine-pattern #:machine-own-sound #:machine-pitch #:machine-flags
           #:pixel #:screen-rows
           ;; session.lisp
           #:session #:session-machine #:session-rom #:session-title
           #:session-speed #:session-paused-p #:session-platform
           #:load-program #:start-over #:toggle-pause #:step-once #:advance
           #:change-platform
           #:status #:hex #:register-lines #:sprite-rows #:program-rows
           #:scroll-program #:follow-program #:session-view #:session-scrolled-p
           #:session-needs #:switch-platform
           #:+program-start+
           ;; assembler.lisp
           #:assemble #:assembly-error #:assembly-error-form
           #:assembly-error-reason #:instruction-form))
(in-package #:chip8)

(defconstant +program-start+ #x200)
(defconstant +font-start+ #x50)
(defconstant +big-font-start+ #xA0)
(defconstant +most-pixels+ (* 128 64))

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defun make-octets (size)
  (make-array size :element-type '(unsigned-byte 8) :initial-element 0))

(defparameter *font*
  '(#xF0 #x90 #x90 #x90 #xF0  #x20 #x60 #x20 #x20 #x70   ; 0 1
    #xF0 #x10 #xF0 #x80 #xF0  #xF0 #x10 #xF0 #x10 #xF0   ; 2 3
    #x90 #x90 #xF0 #x10 #x10  #xF0 #x80 #xF0 #x10 #xF0   ; 4 5
    #xF0 #x80 #xF0 #x90 #xF0  #xF0 #x10 #x20 #x40 #x40   ; 6 7
    #xF0 #x90 #xF0 #x90 #xF0  #xF0 #x90 #xF0 #x10 #xF0   ; 8 9
    #xF0 #x90 #xF0 #x90 #x90  #xE0 #x90 #xE0 #x90 #xE0   ; A B
    #xF0 #x80 #x80 #x80 #xF0  #xE0 #x90 #x90 #x90 #xE0   ; C D
    #xF0 #x80 #xF0 #x80 #xF0  #xF0 #x80 #xF0 #x80 #x80)) ; E F

(defparameter *big-font*
  ;; Ten rows for each digit, for FX30.
  '(#xFF #xFF #xC3 #xC3 #xC3 #xC3 #xC3 #xC3 #xFF #xFF    ; 0
    #x18 #x78 #x78 #x18 #x18 #x18 #x18 #x18 #xFF #xFF    ; 1
    #xFF #xFF #x03 #x03 #xFF #xFF #xC0 #xC0 #xFF #xFF    ; 2
    #xFF #xFF #x03 #x03 #xFF #xFF #x03 #x03 #xFF #xFF    ; 3
    #xC3 #xC3 #xC3 #xC3 #xFF #xFF #x03 #x03 #x03 #x03    ; 4
    #xFF #xFF #xC0 #xC0 #xFF #xFF #x03 #x03 #xFF #xFF    ; 5
    #xFF #xFF #xC0 #xC0 #xFF #xFF #xC3 #xC3 #xFF #xFF    ; 6
    #xFF #xFF #x03 #x03 #x06 #x0C #x18 #x18 #x18 #x18    ; 7
    #xFF #xFF #xC3 #xC3 #xFF #xFF #xC3 #xC3 #xFF #xFF    ; 8
    #xFF #xFF #xC3 #xC3 #xFF #xFF #x03 #x03 #xFF #xFF    ; 9
    #x7E #xFF #xC3 #xC3 #xC3 #xFF #xFF #xC3 #xC3 #xC3    ; A
    #xFC #xFC #xC3 #xC3 #xFC #xFC #xC3 #xC3 #xFC #xFC    ; B
    #x3C #xFF #xC3 #xC0 #xC0 #xC0 #xC0 #xC3 #xFF #x3C    ; C
    #xFC #xFE #xC3 #xC3 #xC3 #xC3 #xC3 #xC3 #xFE #xFC    ; D
    #xFF #xFF #xC0 #xC0 #xFF #xFF #xC0 #xC0 #xFF #xFF    ; E
    #xFF #xFF #xC0 #xC0 #xFF #xFF #xC0 #xC0 #xC0 #xC0))  ; F

;;; --- Platforms and quirks -----------------------------------------------
;;;
;;; A quirk is something a shared instruction does on some platforms only.
;;; The instruction table asks with (QUIRK name). Each machine carries its
;;; platform's quirks as bits, so asking costs one test.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *quirk-names*
    '(:logic-resets-vf      ; 8XY1/2/3 also set VF to 0
      :shift-reads-vy       ; 8XY6/E shift VY into VX, rather than VX itself
      :load-store-moves-i   ; FX55/65 leave I just past the last byte used
      :jump-adds-vx         ; BXNN adds VX, rather than BNNN adding V0
      :draw-waits           ; DXYN waits for the next frame
      :sprites-clip))       ; sprites stop at the edges, rather than wrapping
  (defparameter *platform-names* '(:chip-8 :super-chip :xo-chip))
  (defun name-bits (names all)
    "The bits for NAMES, where each name's bit is its place in ALL."
    (let ((bits 0))
      (dolist (name names bits)
        (setf bits (logior bits (ash 1 (or (position name all)
                                           (error "~S isn't one of ~S."
                                                  name all))))))))
  (defun quirk-bits (names) (name-bits names *quirk-names*))
  (defun platform-bits (names) (name-bits names *platform-names*)))

(defparameter *platforms*
  ;; name, title, bytes of memory, instructions per frame that suit it, quirks
  (list (list :chip-8 "CHIP-8" 4096 15
              (quirk-bits '(:logic-resets-vf :shift-reads-vy :load-store-moves-i
                            :draw-waits :sprites-clip)))
        (list :super-chip "SUPER-CHIP" 4096 30
              (quirk-bits '(:jump-adds-vx :sprites-clip)))
        (list :xo-chip "XO-CHIP" 65536 200
              (quirk-bits '(:shift-reads-vy :load-store-moves-i)))))

(defun platform (name)
  (or (assoc name *platforms*)
      (error "~S isn't a platform. There are~{ ~S~}."
             name (mapcar #'first *platforms*))))

(defun platform-title (name) (second (platform name)))
(defun platform-speed (name) (fourth (platform name)))

(defmacro quirk-p (machine name)
  `(logtest ,(quirk-bits (list name)) (machine-quirks ,machine)))

;;; --- The machine --------------------------------------------------------

(defstruct (machine (:constructor %make-machine))
  (platform :chip-8)
  (platform-bit 1 :type fixnum)
  (quirks 0 :type fixnum)
  ;; Always big enough for XO-CHIP. Addresses are cut down to MASK.
  (memory (make-octets 65536) :type octets)
  (mask #xFFF :type fixnum)
  (v (make-octets 16) :type octets)
  (stack (make-array 16 :initial-element 0) :type simple-vector)
  ;; One octet per pixel, row by row from the top left, WIDTH to a row. Its
  ;; low two bits are the pixel in each of the two planes, so 0 to 3: a
  ;; color. Without XO-CHIP only the first plane is used, so 0 or 1.
  (screen (make-octets +most-pixels+) :type octets)
  (scratch (make-octets +most-pixels+) :type octets) ; for scrolling
  (width 64 :type fixnum)
  (height 32 :type fixnum)
  (plane 1 :type fixnum)                ; which planes are drawn on, as bits
  (keys (make-octets 16) :type octets)  ; 1 while held
  (i 0 :type fixnum)
  (pc +program-start+ :type fixnum)
  (sp 0 :type fixnum)                   ; how many addresses are on the stack
  (delay 0 :type fixnum)
  (sound 0 :type fixnum)                ; there is sound while this counts down
  (pattern (make-octets 16) :type octets) ; XO-CHIP's sound, as 128 bits
  (own-sound nil)                       ; whether the program has given one
  (pitch 64 :type fixnum)
  (flags (make-octets 16) :type octets) ; FX75/85; these outlast a reset
  (awaited-key nil)                     ; FX0A saw this key go down
  (drew nil)                            ; a sprite was drawn, and it waits
  (fault nil)                           ; why it stopped, as a string
  (needs nil))            ; the platform that has the instruction it stopped at

(defun memory-size (machine)
  (+ 1 (machine-mask machine)))

(defun reset (machine)
  "Clear everything but the platform, the loaded program too, and put the
fonts back."
  (fill (machine-memory machine) 0)
  (replace (machine-memory machine) *font* :start1 +font-start+)
  (replace (machine-memory machine) *big-font* :start1 +big-font-start+)
  (fill (machine-v machine) 0)
  (fill (machine-stack machine) 0)
  (fill (machine-screen machine) 0)
  (fill (machine-keys machine) 0)
  (fill (machine-pattern machine) 0)
  (setf (machine-own-sound machine) nil)
  (setf (machine-width machine) 64
        (machine-height machine) 32
        (machine-plane machine) 1
        (machine-i machine) 0
        (machine-pc machine) +program-start+
        (machine-sp machine) 0
        (machine-delay machine) 0
        (machine-sound machine) 0
        (machine-pitch machine) 64
        (machine-awaited-key machine) nil
        (machine-drew machine) nil
        (machine-fault machine) nil
        (machine-needs machine) nil)
  machine)

(defun set-platform (machine name)
  "Make MACHINE a CHIP-8, SUPER-CHIP or XO-CHIP, and reset it."
  (destructuring-bind (name title size speed quirks) (platform name)
    (declare (ignore title speed))
    (setf (machine-platform machine) name
          (machine-platform-bit machine) (platform-bits (list name))
          (machine-mask machine) (- size 1)
          (machine-quirks machine) quirks))
  (reset machine))

(defun set-quirk (machine name on-p)
  "Give MACHINE a quirk, or take it away, whatever its platform has; some
programs were written for a platform with one thing changed. NAME is one of
*QUIRK-NAMES*, or a string of the same. It lasts until SET-PLATFORM. Says
whether there is such a quirk."
  (let ((at (position name *quirk-names* :test #'string-equal)))
    (when at
      (setf (machine-quirks machine)
            (if on-p
                (logior (machine-quirks machine) (ash 1 at))
                (logandc2 (machine-quirks machine) (ash 1 at))))
      t)))

(defun make-machine (&key (platform :chip-8))
  (set-platform (%make-machine) platform))

(defun load-rom (machine rom)
  "Reset MACHINE and load ROM, a vector of octets, ready to run."
  (let ((room (- (memory-size machine) +program-start+)))
    (when (> (length rom) room)
      (error "The ROM is ~D bytes, and only ~D fit." (length rom) room)))
  (reset machine)
  (let ((memory (machine-memory machine)))
    (dotimes (n (length rom))
      (setf (aref memory (+ +program-start+ n)) (aref rom n))))
  machine)

(defun set-key (machine key down-p)
  "KEY is 0 to 15."
  (setf (aref (machine-keys machine) key) (if down-p 1 0)))

(defun key-down-p (machine key)
  (= 1 (aref (machine-keys machine) key)))

;;; --- The screen ---------------------------------------------------------

(defun pixel (machine x y)
  "The color at X,Y: 0 for dark, 1 to 3 for what the two planes show there."
  (aref (machine-screen machine) (+ x (* y (machine-width machine)))))

(defun screen-rows (machine)
  "The screen as a list of strings: . for a dark pixel, # for one lit in the
first plane, o in the second and @ in both."
  (loop for y below (machine-height machine)
        collect (let ((row (make-string (machine-width machine))))
                  (dotimes (x (machine-width machine) row)
                    (setf (char row x) (char ".#o@" (pixel machine x y)))))))

(defun set-resolution (machine width height)
  (setf (machine-width machine) width
        (machine-height machine) height)
  (fill (machine-screen machine) 0))

(defun clear-planes (machine)
  "Darken the planes that are being drawn on."
  (let ((screen (machine-screen machine))
        (keep (logxor 3 (machine-plane machine))))
    (dotimes (at +most-pixels+)
      (setf (aref screen at) (logand keep (aref screen at))))))

(defun scroll (machine right down)
  "Move the planes that are being drawn on by RIGHT and DOWN pixels, either
of which can be negative. What moves off the screen is lost."
  (let* ((screen (machine-screen machine))
         (old (machine-scratch machine))
         (width (machine-width machine))
         (height (machine-height machine))
         (plane (machine-plane machine))
         (keep (logxor 3 plane)))
    (replace old screen)
    (dotimes (y height)
      (dotimes (x width)
        (let ((from-x (- x right))
              (from-y (- y down))
              (at (+ x (* y width))))
          (setf (aref screen at)
                (logior (logand keep (aref old at))
                        (if (and (< -1 from-x width) (< -1 from-y height))
                            (logand plane (aref old (+ from-x (* from-y width))))
                            0))))))))

(defun draw (machine x0 y0 rows)
  "XOR a sprite from memory at I onto each plane that is being drawn on; a
second plane's sprite follows the first's in memory. The sprite is 8 wide
and ROWS tall, or 16 by 16 if ROWS is 0 and this isn't the original CHIP-8.
VF says whether a lit pixel was turned off."
  (declare (type fixnum x0 y0 rows))
  (let* ((memory (machine-memory machine))
         (mask (machine-mask machine))
         (screen (machine-screen machine))
         (width (machine-width machine))
         (height (machine-height machine))
         (clip (quirk-p machine :sprites-clip))
         (big (and (zerop rows) (not (eq :chip-8 (machine-platform machine)))))
         (rows (if big 16 rows))
         (columns (if big 16 8))
         (address (machine-i machine))
         (x0 (mod x0 width))
         (y0 (mod y0 height))
         (hit 0))
    (declare (type octets memory screen)
             (type fixnum mask width height rows columns address x0 y0 hit))
    (flet ((next-byte ()
             (prog1 (aref memory (logand address mask))
               (incf address))))
      (dolist (plane '(1 2))
        (when (logtest plane (machine-plane machine))
          (dotimes (row rows)
            (let ((bits (if big
                            (logior (ash (next-byte) 8) (next-byte))
                            (next-byte)))
                  (y (+ y0 row)))
              (declare (type fixnum bits y))
              (unless (and clip (>= y height))
                (dotimes (column columns)
                  (let ((x (+ x0 column)))
                    (declare (type fixnum x))
                    (when (and (logbitp (- columns column 1) bits)
                               (not (and clip (>= x width))))
                      (let ((at (+ (mod x width) (* (mod y height) width))))
                        (when (logtest plane (aref screen at)) (setf hit 1))
                        (setf (aref screen at)
                              (logxor plane (aref screen at)))))))))))))
    (setf (aref (machine-v machine) 15) hit)))

;;; --- Helpers for the instructions ---------------------------------------

(defun await-key (machine x)
  "FX0A. Stay on this instruction until a key has gone down and come up
again, then put it in VX."
  (let ((awaited (machine-awaited-key machine)))
    (cond ((null awaited)
           (setf (machine-awaited-key machine)
                 (position 1 (machine-keys machine))))
          ((not (key-down-p machine awaited))
           (setf (aref (machine-v machine) x) awaited
                 (machine-awaited-key machine) nil)
           (return-from await-key)))
    (decf (machine-pc machine) 2)))

(defun fault (machine control &rest arguments)
  "Stop MACHINE, and say why and where."
  (setf (machine-fault machine)
        (format nil "~? at ~3,'0X" control arguments
                (logand (- (machine-pc machine) 2) (machine-mask machine)))))

(defun push-address (machine address)
  (if (= 16 (machine-sp machine))
      (fault machine "More than 16 nested calls")
      (setf (svref (machine-stack machine) (machine-sp machine)) address
            (machine-sp machine) (+ 1 (machine-sp machine)))))

(defun pop-address (machine)
  (cond ((zerop (machine-sp machine))
         (fault machine "Return without a call")
         (machine-pc machine))
        (t (svref (machine-stack machine) (decf (machine-sp machine))))))

(defun word-at (machine address)
  (let ((memory (machine-memory machine))
        (mask (machine-mask machine)))
    (logior (ash (aref memory (logand address mask)) 8)
            (aref memory (logand (+ address 1) mask)))))

(defun skip (machine)
  "Skip the next instruction. On XO-CHIP that can be F000, which is four
bytes long."
  (incf (machine-pc machine)
        (if (and (eq :xo-chip (machine-platform machine))
                 (= #xF000 (word-at machine (machine-pc machine))))
            4
            2)))

(defun copy-registers (machine from to address store-p)
  "5XY2 and 5XY3: store registers FROM to TO at ADDRESS, or load them. FROM
can be the higher, and then they go in descending order."
  (let ((memory (machine-memory machine))
        (v (machine-v machine))
        (mask (machine-mask machine))
        (step (if (<= from to) 1 -1)))
    (dotimes (n (+ 1 (abs (- to from))))
      (let ((register (+ from (* n step)))
            (at (logand (+ address n) mask)))
        (if store-p
            (setf (aref memory at) (aref v register))
            (setf (aref v register) (aref memory at)))))))

;;; --- Instructions -------------------------------------------------------
;;;
;;; Every instruction is one entry in the table below: a pattern, how it
;;; reads in assembly, what it does in words, and what it does in Lisp.
;;; DEFINE-INSTRUCTIONS turns the table into EXECUTE and into the data that
;;; the disassembler uses, so the three can't disagree.
;;;
;;; A pattern is four hex digits, with X and Y for register numbers and N for
;;; digits of an operand. :ON and a list of platforms, before the Lisp, keeps
;;; an instruction to those platforms. The Lisp can use:
;;;
;;;   X Y              the register numbers
;;;   N NN NNN         the last one, two or three digits
;;;   VX VY V0 VF      registers; storing keeps the low eight bits
;;;   I PC DELAY SOUND the other registers
;;;   (MEM address)    a byte of memory
;;;   (STORE value flag)  set VX, then VF
;;;   (SKIP-WHEN test)    skip the next instruction
;;;   (QUIRK name)     whether this platform has that quirk

(declaim (inline reg (setf reg)))
(defun reg (machine number)
  (aref (machine-v machine) number))
(defun (setf reg) (value machine number)
  (setf (aref (machine-v machine) number) (logand value #xFF)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun pattern-bits (pattern)
    "Two values: a mask of PATTERN's fixed digits, and what they must equal."
    (let ((mask 0) (value 0))
      (loop for char across pattern
            for digit = (and (not (find char "XYN")) (digit-char-p char 16))
            do (setf mask (logior (ash mask 4) (if digit 15 0))
                     value (logior (ash value 4) (or digit 0))))
      (values mask value)))
  (defun instruction-clause (instruction)
    "The COND clause that runs INSTRUCTION, an entry of the table."
    (destructuring-bind (pattern assembly description &rest body) instruction
      (declare (ignore assembly description))
      (multiple-value-bind (mask value) (pattern-bits pattern)
        (if (eq :on (first body))
            `((and (= (logand op ,mask) ,value)
                   (logtest ,(platform-bits (second body))
                            (machine-platform-bit machine)))
              ,@(cddr body))
            `((= (logand op ,mask) ,value) ,@body))))))

(defmacro with-operands ((machine op) &body body)
  `(let* ((x (logand (ash ,op -8) 15))
          (y (logand (ash ,op -4) 15))
          (n (logand ,op #xF))
          (nn (logand ,op #xFF))
          (nnn (logand ,op #xFFF)))
     (declare (type fixnum x y n nn nnn) (ignorable x y n nn nnn))
     (symbol-macrolet ((vx (reg ,machine x))
                       (vy (reg ,machine y))
                       (v0 (reg ,machine 0))
                       (vf (reg ,machine 15))
                       (i (machine-i ,machine))
                       (pc (machine-pc ,machine))
                       (delay (machine-delay ,machine))
                       (sound (machine-sound ,machine)))
       (macrolet ((mem (address)
                    `(aref (machine-memory ,',machine)
                           (logand ,address (machine-mask ,',machine))))
                  ;; Both are worked out first, and VF is set last so that
                  ;; it wins when X is F.
                  (store (value flag)
                    `(let ((value ,value) (flag ,flag))
                       (setf vx value vf flag)))
                  (skip-when (test)
                    `(when ,test (skip ,',machine)))
                  (quirk (name)
                    `(quirk-p ,',machine ,name)))
         ,@body))))

(defmacro define-instructions (&body instructions)
  `(progn
     (defparameter *instructions*
       ',(loop for (pattern assembly description . body) in instructions
               collect (multiple-value-bind (mask value) (pattern-bits pattern)
                         (list mask value pattern assembly description
                               (when (eq :on (first body)) (second body)))))
       "For each instruction: mask, value, pattern, assembly, description,
and the platforms that have it if not all do.")
     (defun execute (machine op)
       "Do what the instruction OP says."
       (declare (type fixnum op))
       (with-operands (machine op)
         (cond ,@(mapcar #'instruction-clause instructions)
               (t (unknown-instruction machine op))))
       nil)))

(define-instructions
  ("00E0" "CLS"                "clear the screen"
   (clear-planes machine))
  ("00EE" "RET"                "return from a subroutine"
   (setf pc (pop-address machine)))
  ("1NNN" "JP addr"            "jump to addr"
   (setf pc nnn))
  ("2NNN" "CALL addr"          "call the subroutine at addr"
   (push-address machine pc)
   (setf pc nnn))
  ("3XNN" "SE Vx, byte"        "skip if Vx = byte"
   (skip-when (= vx nn)))
  ("4XNN" "SNE Vx, byte"       "skip if Vx /= byte"
   (skip-when (/= vx nn)))
  ("5XY0" "SE Vx, Vy"          "skip if Vx = Vy"
   (skip-when (= vx vy)))
  ("6XNN" "LD Vx, byte"        "set Vx = byte"
   (setf vx nn))
  ("7XNN" "ADD Vx, byte"       "set Vx = Vx + byte"
   (setf vx (+ vx nn)))
  ("8XY0" "LD Vx, Vy"          "set Vx = Vy"
   (setf vx vy))
  ("8XY1" "OR Vx, Vy"          "set Vx = Vx OR Vy"
   (setf vx (logior vx vy))
   (when (quirk :logic-resets-vf) (setf vf 0)))
  ("8XY2" "AND Vx, Vy"         "set Vx = Vx AND Vy"
   (setf vx (logand vx vy))
   (when (quirk :logic-resets-vf) (setf vf 0)))
  ("8XY3" "XOR Vx, Vy"         "set Vx = Vx XOR Vy"
   (setf vx (logxor vx vy))
   (when (quirk :logic-resets-vf) (setf vf 0)))
  ("8XY4" "ADD Vx, Vy"         "set Vx = Vx + Vy, VF = carry"
   (store (+ vx vy) (if (> (+ vx vy) 255) 1 0)))
  ("8XY5" "SUB Vx, Vy"         "set Vx = Vx - Vy, VF = no borrow"
   (store (- vx vy) (if (>= vx vy) 1 0)))
  ("8XY6" "SHR Vx, Vy"         "shift right into Vx, VF = the bit shifted out"
   (let ((from (if (quirk :shift-reads-vy) vy vx)))
     (store (ash from -1) (logand from 1))))
  ("8XY7" "SUBN Vx, Vy"        "set Vx = Vy - Vx, VF = no borrow"
   (store (- vy vx) (if (>= vy vx) 1 0)))
  ("8XYE" "SHL Vx, Vy"         "shift left into Vx, VF = the bit shifted out"
   (let ((from (if (quirk :shift-reads-vy) vy vx)))
     (store (ash from 1) (ash from -7))))
  ("9XY0" "SNE Vx, Vy"         "skip if Vx /= Vy"
   (skip-when (/= vx vy)))
  ("ANNN" "LD I, addr"         "set I = addr"
   (setf i nnn))
  ("BNNN" "JP V0, addr"        "jump to addr + V0"
   (setf pc (+ nnn (if (quirk :jump-adds-vx) vx v0))))
  ("CXNN" "RND Vx, byte"       "set Vx = a random number AND byte"
   (setf vx (logand (random 256) nn)))
  ("DXYN" "DRW Vx, Vy, nibble" "draw the sprite at I, nibble rows tall, at Vx, Vy"
   (draw machine vx vy n)
   (when (quirk :draw-waits) (setf (machine-drew machine) t)))
  ("EX9E" "SKP Vx"             "skip if key Vx is down"
   (skip-when (key-down-p machine (logand vx 15))))
  ("EXA1" "SKNP Vx"            "skip if key Vx is up"
   (skip-when (not (key-down-p machine (logand vx 15)))))
  ("FX07" "LD Vx, DT"          "set Vx = the delay timer"
   (setf vx delay))
  ("FX0A" "LD Vx, K"           "wait for a key, and set Vx = that key"
   (await-key machine x))
  ("FX15" "LD DT, Vx"          "set the delay timer = Vx"
   (setf delay vx))
  ("FX18" "LD ST, Vx"          "set the sound timer = Vx"
   (setf sound vx))
  ("FX1E" "ADD I, Vx"          "set I = I + Vx"
   (setf i (logand (+ i vx) #xFFFF)))
  ("FX29" "LD F, Vx"           "set I = where the font has digit Vx"
   (setf i (+ +font-start+ (* 5 (logand vx 15)))))
  ("FX33" "LD B, Vx"           "store Vx in decimal at I, I+1 and I+2"
   (setf (mem i) (floor vx 100)
         (mem (+ i 1)) (mod (floor vx 10) 10)
         (mem (+ i 2)) (mod vx 10)))
  ("FX55" "LD [I], Vx"         "store V0 to Vx at I"
   (copy-registers machine 0 x i t)
   (when (quirk :load-store-moves-i) (incf i (+ x 1))))
  ("FX65" "LD Vx, [I]"         "load V0 to Vx from I"
   (copy-registers machine 0 x i nil)
   (when (quirk :load-store-moves-i) (incf i (+ x 1))))

  ;; SUPER-CHIP
  ("00CN" "SCD nibble"         "scroll down nibble pixels"
   :on (:super-chip :xo-chip)
   (scroll machine 0 n))
  ("00FB" "SCR"                "scroll right 4 pixels"
   :on (:super-chip :xo-chip)
   (scroll machine 4 0))
  ("00FC" "SCL"                "scroll left 4 pixels"
   :on (:super-chip :xo-chip)
   (scroll machine -4 0))
  ("00FD" "EXIT"               "stop"
   :on (:super-chip :xo-chip)
   (fault machine "The program ended"))
  ("00FE" "LOW"                "use the 64 by 32 screen"
   :on (:super-chip :xo-chip)
   (set-resolution machine 64 32))
  ("00FF" "HIGH"               "use the 128 by 64 screen"
   :on (:super-chip :xo-chip)
   (set-resolution machine 128 64))
  ("FX30" "LD HF, Vx"          "set I = where the big font has digit Vx"
   :on (:super-chip :xo-chip)
   (setf i (+ +big-font-start+ (* 10 (logand vx 15)))))
  ("FX75" "LD R, Vx"           "save V0 to Vx in the flags"
   :on (:super-chip :xo-chip)
   (replace (machine-flags machine) (machine-v machine) :end2 (+ x 1)))
  ("FX85" "LD Vx, R"           "load V0 to Vx from the flags"
   :on (:super-chip :xo-chip)
   (replace (machine-v machine) (machine-flags machine) :end2 (+ x 1)))

  ;; XO-CHIP
  ("00DN" "SCU nibble"         "scroll up nibble pixels"
   :on (:xo-chip)
   (scroll machine 0 (- n)))
  ("5XY2" "SAVE Vx - Vy"       "store Vx to Vy at I"
   :on (:xo-chip)
   (copy-registers machine x y i t))
  ("5XY3" "LOAD Vx - Vy"       "load Vx to Vy from I"
   :on (:xo-chip)
   (copy-registers machine x y i nil))
  ("F000" "LD I, long"         "set I = the next two bytes"
   :on (:xo-chip)
   (setf i (word-at machine pc))
   (incf pc 2))
  ("FX01" "PLANE planes"       "draw on these planes from now on: 1, 2 or 3 for both"
   :on (:xo-chip)
   (setf (machine-plane machine) (logand x 3)))
  ("F002" "AUDIO"              "take the 16 bytes at I as the sound"
   :on (:xo-chip)
   (dotimes (r 16) (setf (aref (machine-pattern machine) r) (mem (+ i r))))
   (setf (machine-own-sound machine) t))
  ("FX3A" "PITCH Vx"           "set the pitch of the sound = Vx"
   :on (:xo-chip)
   (setf (machine-pitch machine) vx)))

(defun unknown-instruction (machine op)
  "Stop, and if another platform has the instruction OP, say which: the
program was most likely written for that one."
  (let ((platforms (sixth (find-instruction op))))
    (setf (machine-needs machine) (first platforms))
    (if platforms
        (fault machine "~4,'0X needs ~A" op (platform-title (first platforms)))
        (fault machine "Unknown instruction ~4,'0X" op))))

(defun step-machine (machine)
  "Run one instruction."
  (let* ((pc (machine-pc machine))
         (op (word-at machine pc)))
    (setf (machine-pc machine) (+ pc 2))
    (execute machine op)))

;;; --- Disassembly --------------------------------------------------------

(defun find-instruction (op)
  "OP's entry in *INSTRUCTIONS*, or NIL. Every platform's are looked at."
  (find-if (lambda (entry) (= (logand op (first entry)) (second entry)))
           *instructions*))

(defun instruction-pattern (op)
  "The pattern that OP matches, such as \"8XY4\", or NIL."
  (third (find-instruction op)))

(defun replace-all (string old new)
  (let ((at (search old string)))
    (if at
        (concatenate 'string (subseq string 0 at) new
                     (replace-all (subseq string (+ at (length old))) old new))
        string)))

(defun disassemble-instruction (op)
  "Two values: OP in assembly, such as \"ADD V3, #2A\", and what it does in
words. NIL if there is no such instruction."
  (let ((entry (find-instruction op)))
    (when entry
      (let ((text (fourth entry)))
        (loop for (old control value)
                in `(("Vx" "V~X" ,(logand (ash op -8) 15))
                     ("Vy" "V~X" ,(logand (ash op -4) 15))
                     ("addr" "#~3,'0X" ,(logand op #xFFF))
                     ("byte" "#~2,'0X" ,(logand op #xFF))
                     ("nibble" "~D" ,(logand op #xF))
                     ("planes" "~D" ,(logand (ash op -8) 15)))
              do (setf text (replace-all text old (format nil control value))))
        (values text (fifth entry))))))

;;; --- Running ------------------------------------------------------------

(defun tick-timers (machine)
  "Count both timers down by one. This happens sixty times a second."
  (when (plusp (machine-delay machine)) (decf (machine-delay machine)))
  (when (plusp (machine-sound machine)) (decf (machine-sound machine))))

(defun run-frame (machine instructions)
  "Run MACHINE for a sixtieth of a second: count the timers down once, then
run up to INSTRUCTIONS instructions. Stops early while waiting for a key,
and after drawing a sprite where the platform waits for the screen."
  (unless (machine-fault machine)
    (tick-timers machine)
    (setf (machine-drew machine) nil)
    (loop repeat instructions
          do (step-machine machine)
          until (or (machine-drew machine)
                    (machine-awaited-key machine)
                    (machine-fault machine))))
  machine)
