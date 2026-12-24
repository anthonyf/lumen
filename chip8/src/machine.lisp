;;;; The CHIP-8 machine itself: memory, registers, screen, keys and timers.
;;;; Plain Common Lisp with no dependencies, so it runs the same on a desktop,
;;;; in a browser and in tests without a window.
;;;;
;;;; It behaves like the original interpreter on the COSMAC VIP where later
;;;; ones differ ("quirks"):
;;;;
;;;;   8XY1/2/3  also set VF to 0
;;;;   8XY6/E    shift VY and store the result in VX
;;;;   FX55/65   leave I just past the last byte used
;;;;   BNNN      jumps to NNN + V0
;;;;   DXYN      waits for the next frame, and clips sprites at the edges
;;;;   FX0A      takes a key when it is released
;;;;
;;;; The instructions are a table; see DEFINE-INSTRUCTIONS below.
(defpackage #:chip8
  (:use #:cl)
  (:export #:machine #:make-machine #:reset #:load-rom
           #:run-frame #:step-machine #:tick-timers #:execute #:set-key #:key-down-p
           #:*instructions* #:instruction-pattern #:disassemble-instruction
           #:machine-memory #:machine-v #:machine-i #:machine-pc #:machine-sp
           #:machine-delay #:machine-sound #:machine-fault #:machine-screen
           #:machine-stack
           #:pixel #:screen-rows
           ;; session.lisp
           #:session #:session-machine #:session-rom #:session-title
           #:session-speed #:session-paused-p
           #:load-program #:start-over #:toggle-pause #:step-once #:advance
           #:status #:hex #:register-lines #:sprite-rows #:program-rows
           #:+width+ #:+height+ #:+program-start+ #:+memory-size+))
(in-package #:chip8)

(defconstant +width+ 64)
(defconstant +height+ 32)
(defconstant +memory-size+ 4096)
(defconstant +program-start+ #x200)
(defconstant +font-start+ #x50)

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
    #xF0 #x80 #x80 #x80 #xF0  #xE0 #x90 #xE0 #x90 #xE0   ; C D
    #xF0 #x80 #xF0 #x80 #xF0  #xF0 #x80 #xF0 #x80 #x80)) ; E F

(defstruct (machine (:constructor %make-machine))
  (memory (make-octets +memory-size+) :type octets)
  (v (make-octets 16) :type octets)
  (stack (make-array 16 :initial-element 0) :type simple-vector)
  ;; One octet per pixel, 0 or 1, row by row from the top left.
  (screen (make-octets (* +width+ +height+)) :type octets)
  (keys (make-octets 16) :type octets)  ; 1 while held
  (i 0 :type fixnum)
  (pc +program-start+ :type fixnum)
  (sp 0 :type fixnum)                   ; how many addresses are on the stack
  (delay 0 :type fixnum)
  (sound 0 :type fixnum)                ; it beeps while this is above 1
  (awaited-key nil)                     ; FX0A saw this key go down
  (drew nil)                            ; a sprite was drawn this frame
  (fault nil))                          ; why it stopped, as a string

(defun reset (machine)
  "Clear everything, the loaded program too, and put the font back."
  (fill (machine-memory machine) 0)
  (replace (machine-memory machine) *font* :start1 +font-start+)
  (fill (machine-v machine) 0)
  (fill (machine-stack machine) 0)
  (fill (machine-screen machine) 0)
  (fill (machine-keys machine) 0)
  (setf (machine-i machine) 0
        (machine-pc machine) +program-start+
        (machine-sp machine) 0
        (machine-delay machine) 0
        (machine-sound machine) 0
        (machine-awaited-key machine) nil
        (machine-drew machine) nil
        (machine-fault machine) nil)
  machine)

(defun make-machine ()
  (reset (%make-machine)))

(defun load-rom (machine rom)
  "Reset MACHINE and load ROM, a vector of octets, ready to run."
  (let ((room (- +memory-size+ +program-start+)))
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

(defun pixel (machine x y)
  (aref (machine-screen machine) (+ x (* y +width+))))

(defun screen-rows (machine)
  "The screen as a list of strings, # for a lit pixel and . for a dark one."
  (loop for y below +height+
        collect (let ((row (make-string +width+)))
                  (dotimes (x +width+ row)
                    (setf (char row x)
                          (if (= 1 (pixel machine x y)) #\# #\.))))))

(defun draw (machine x0 y0 rows)
  "XOR a sprite ROWS tall from memory at I onto the screen. VF says whether a
lit pixel was turned off."
  (declare (type fixnum x0 y0 rows))
  (let ((memory (machine-memory machine))
        (screen (machine-screen machine))
        (i (machine-i machine))
        (hit 0))
    (declare (type octets memory screen) (type fixnum i hit))
    (dotimes (row rows)
      (let ((y (+ y0 row))
            (bits (aref memory (logand (+ i row) #xFFF))))
        (declare (type fixnum y bits))
        (when (< y +height+)
          (dotimes (column 8)
            (let ((x (+ x0 column)))
              (declare (type fixnum x))
              (when (and (< x +width+) (logbitp (- 7 column) bits))
                (let ((at (+ x (* y +width+))))
                  (when (= 1 (aref screen at)) (setf hit 1))
                  (setf (aref screen at) (logxor 1 (aref screen at))))))))))
    (setf (aref (machine-v machine) 15) hit
          (machine-drew machine) t)))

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
                (logand (- (machine-pc machine) 2) #xFFF))))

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

;;; --- Instructions -------------------------------------------------------
;;;
;;; Every instruction is one entry in the table below: a pattern, how it
;;; reads in assembly, what it does in words, and what it does in Lisp.
;;; DEFINE-INSTRUCTIONS turns the table into EXECUTE and into the data that
;;; the disassembler uses, so the three can't disagree.
;;;
;;; A pattern is four hex digits, with X and Y for register numbers and N for
;;; digits of an operand. The Lisp can use:
;;;
;;;   X Y              the register numbers
;;;   N NN NNN         the last one, two or three digits
;;;   VX VY V0 VF      registers; storing keeps the low eight bits
;;;   I PC DELAY SOUND the other registers
;;;   (MEM address)    a byte of memory
;;;   (STORE value flag)  set VX, then VF
;;;   (SKIP-WHEN test)    skip the next instruction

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
      (values mask value))))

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
                    `(aref (machine-memory ,',machine) (logand ,address #xFFF)))
                  ;; Both are worked out first, and VF is set last so that
                  ;; it wins when X is F.
                  (store (value flag)
                    `(let ((value ,value) (flag ,flag))
                       (setf vx value vf flag)))
                  (skip-when (test)
                    `(when ,test (incf pc 2))))
         ,@body))))

(defmacro define-instructions (&body instructions)
  `(progn
     (defparameter *instructions*
       ',(loop for (pattern assembly description) in instructions
               collect (multiple-value-bind (mask value) (pattern-bits pattern)
                         (list mask value pattern assembly description)))
       "For each instruction: mask, value, pattern, assembly and description.")
     (defun execute (machine op)
       "Do what the instruction OP says."
       (declare (type fixnum op))
       (with-operands (machine op)
         (cond ,@(loop for (pattern nil nil . body) in instructions
                       collect (multiple-value-bind (mask value)
                                   (pattern-bits pattern)
                                 `((= (logand op ,mask) ,value) ,@body)))
               (t (fault machine "Unknown instruction ~4,'0X" op))))
       nil)))

(define-instructions
  ("00E0" "CLS"                "clear the screen"
   (fill (machine-screen machine) 0))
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
  ("8XY1" "OR Vx, Vy"          "set Vx = Vx OR Vy, VF = 0"
   (store (logior vx vy) 0))
  ("8XY2" "AND Vx, Vy"         "set Vx = Vx AND Vy, VF = 0"
   (store (logand vx vy) 0))
  ("8XY3" "XOR Vx, Vy"         "set Vx = Vx XOR Vy, VF = 0"
   (store (logxor vx vy) 0))
  ("8XY4" "ADD Vx, Vy"         "set Vx = Vx + Vy, VF = carry"
   (store (+ vx vy) (if (> (+ vx vy) 255) 1 0)))
  ("8XY5" "SUB Vx, Vy"         "set Vx = Vx - Vy, VF = no borrow"
   (store (- vx vy) (if (>= vx vy) 1 0)))
  ("8XY6" "SHR Vx, Vy"         "set Vx = Vy >> 1, VF = the bit shifted out"
   (store (ash vy -1) (logand vy 1)))
  ("8XY7" "SUBN Vx, Vy"        "set Vx = Vy - Vx, VF = no borrow"
   (store (- vy vx) (if (>= vy vx) 1 0)))
  ("8XYE" "SHL Vx, Vy"         "set Vx = Vy << 1, VF = the bit shifted out"
   (store (ash vy 1) (ash vy -7)))
  ("9XY0" "SNE Vx, Vy"         "skip if Vx /= Vy"
   (skip-when (/= vx vy)))
  ("ANNN" "LD I, addr"         "set I = addr"
   (setf i nnn))
  ("BNNN" "JP V0, addr"        "jump to addr + V0"
   (setf pc (+ nnn v0)))
  ("CXNN" "RND Vx, byte"       "set Vx = a random number AND byte"
   (setf vx (logand (random 256) nn)))
  ("DXYN" "DRW Vx, Vy, nibble" "draw the sprite at I, nibble rows tall, at Vx, Vy"
   (draw machine (mod vx +width+) (mod vy +height+) n))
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
   (incf i vx))
  ("FX29" "LD F, Vx"           "set I = where the font has digit Vx"
   (setf i (+ +font-start+ (* 5 (logand vx 15)))))
  ("FX33" "LD B, Vx"           "store Vx in decimal at I, I+1 and I+2"
   (setf (mem i) (floor vx 100)
         (mem (+ i 1)) (mod (floor vx 10) 10)
         (mem (+ i 2)) (mod vx 10)))
  ("FX55" "LD [I], Vx"         "store V0 to Vx at I, and move I past them"
   (dotimes (r (+ x 1)) (setf (mem (+ i r)) (reg machine r)))
   (incf i (+ x 1)))
  ("FX65" "LD Vx, [I]"         "load V0 to Vx from I, and move I past them"
   (dotimes (r (+ x 1)) (setf (reg machine r) (mem (+ i r))))
   (incf i (+ x 1))))

(defun step-machine (machine)
  "Run one instruction."
  (let* ((memory (machine-memory machine))
         (pc (machine-pc machine))
         (op (logior (ash (aref memory (logand pc #xFFF)) 8)
                     (aref memory (logand (+ pc 1) #xFFF)))))
    (setf (machine-pc machine) (+ pc 2))
    (execute machine op)))

;;; --- Disassembly --------------------------------------------------------

(defun find-instruction (op)
  "OP's entry in *INSTRUCTIONS*, or NIL."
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
                     ("nibble" "~D" ,(logand op #xF)))
              do (setf text (replace-all text old (format nil control value))))
        (values text (fifth entry))))))

(defun tick-timers (machine)
  "Count both timers down by one. This happens sixty times a second."
  (when (plusp (machine-delay machine)) (decf (machine-delay machine)))
  (when (plusp (machine-sound machine)) (decf (machine-sound machine))))

(defun run-frame (machine instructions)
  "Run MACHINE for a sixtieth of a second: count the timers down once, then
run up to INSTRUCTIONS instructions. Stops early after drawing a sprite, as
the original waited for the screen, and while waiting for a key."
  (unless (machine-fault machine)
    (tick-timers machine)
    (setf (machine-drew machine) nil)
    (loop repeat instructions
          do (step-machine machine)
          until (or (machine-drew machine)
                    (machine-awaited-key machine)
                    (machine-fault machine))))
  machine)
