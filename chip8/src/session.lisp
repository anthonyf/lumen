;;;; A session is a machine with a program in it and someone at the controls:
;;;; run, pause, single-step, start again. It also says what a debugger
;;;; should show, as plain data. Nothing here draws or reads a keyboard, so
;;;; any front end (lumen, a terminal, a test) can sit on top of it.
(in-package #:chip8)

(defclass session ()
  ((machine :reader session-machine)
   (rom :initform nil :accessor session-rom)
   (title :initform "" :accessor session-title)
   (speed :initarg :speed :initform nil :accessor session-speed
          :documentation "Instructions per sixtieth of a second. If it isn't
given, it is what suits the platform.")
   (paused :initarg :paused :initform nil :accessor session-paused-p)
   (adaptive :initarg :adaptive :initform t :accessor session-adaptive-p
             :documentation "Whether to become a later platform when the
program uses an instruction that only it has.")
   (steps :initform 0 :accessor session-steps) ; single steps since a tick
   (view :initform nil :accessor session-view
         :documentation "The address that the program listing starts at
after it was scrolled, or NIL while it follows PC.")))

(defmethod initialize-instance :after ((session session)
                                       &key (platform :chip-8))
  (setf (slot-value session 'machine) (make-machine :platform platform))
  (unless (session-speed session)
    (setf (session-speed session) (platform-speed platform))))

(defun session-platform (session)
  (machine-platform (session-machine session)))

(defun change-platform (session platform &optional speed)
  "Make the machine a :CHIP-8, :SUPER-CHIP or :XO-CHIP and start the program
again, at SPEED or at the speed that suits the platform."
  (set-platform (session-machine session) platform)
  (setf (session-speed session) (or speed (platform-speed platform)))
  (start-over session))

(defun make-room (session rom)
  "Only XO-CHIP has room for a program of more than 3584 bytes, so such a
program was written for it."
  (let* ((machine (session-machine session))
         (old (machine-platform machine)))
    (when (and (session-adaptive-p session)
               (not (eq :xo-chip old))
               (< (- (memory-size machine) +program-start+)
                  (length rom)
                  (+ 1 (- 65536 +program-start+))))
      (set-platform machine :xo-chip)
      (when (= (session-speed session) (platform-speed old))
        (setf (session-speed session) (platform-speed :xo-chip))))))

(defun load-program (session rom &optional (title ""))
  "Load ROM, a vector of octets, and start it. If it can't be loaded, return
NIL and leave the reason as the title."
  (handler-case
      (progn (make-room session rom)
             (load-rom (session-machine session) rom)
             (setf (session-rom session) rom
                   (session-title session) title
                   (session-steps session) 0
                   (session-view session) nil)
             t)
    (error (condition)
      (setf (session-rom session) nil
            (session-title session) (princ-to-string condition))
      nil)))

(defun start-over (session)
  "Start the loaded program from the beginning."
  (when (session-rom session)
    (load-program session (session-rom session) (session-title session))))

(defun toggle-pause (session)
  (follow-program session)
  (setf (session-paused-p session) (not (session-paused-p session))))

(defun adapt (session)
  "A program doesn't say which platform it was written for. So if it just
stopped at an instruction that only a later platform has, become that
platform and start the program again: what it did so far, it did by the
wrong platform's rules. The speed follows, unless one was chosen."
  (let* ((machine (session-machine session))
         (old (machine-platform machine))
         (needs (machine-needs machine)))
    (when (and needs (session-adaptive-p session))
      (change-platform session needs
                       (unless (= (session-speed session) (platform-speed old))
                         (session-speed session))))))

(defun step-once (session)
  "Pause, and run one instruction. The timers tick as often as they would at
full speed."
  (let ((machine (session-machine session)))
    (setf (session-paused-p session) t)
    (follow-program session)
    (when (and (session-rom session) (not (machine-fault machine)))
      (step-machine machine)
      (adapt session)
      (when (>= (incf (session-steps session)) (session-speed session))
        (setf (session-steps session) 0)
        (tick-timers machine)))))

(defun advance (session)
  "Run for a sixtieth of a second, unless paused or without a program.
Return true if it ran."
  (when (and (session-rom session) (not (session-paused-p session)))
    (run-frame (session-machine session) (session-speed session))
    (adapt session)
    t))

(defun status (session)
  "A word or two on why nothing is running, or NIL if something is."
  (cond ((null (session-rom session)) "NO PROGRAM")
        ((machine-fault (session-machine session)))
        ((session-paused-p session) "PAUSED")))

;;; --- What a debugger shows ----------------------------------------------

(defun hex (value digits)
  "VALUE in hexadecimal, DIGITS long."
  (let ((string (make-string digits)))
    (dotimes (n digits string)
      (setf (char string (- digits n 1))
            (char "0123456789ABCDEF" (logand (ash value (* -4 n)) 15))))))

(defun register-lines (session)
  "The registers, timers and stack as seven lines of at most 23 characters."
  (let* ((machine (session-machine session))
         (sp (machine-sp machine)))
    (append
     (loop for row below 4
           collect (format nil "~{V~A:~A~^ ~}"
                           (loop for register from (* 4 row) repeat 4
                                 collect (hex register 1)
                                 collect (hex (reg machine register) 2))))
     (list (format nil "I:~A  PC:~A" (hex (machine-i machine) 4)
                   (hex (machine-pc machine) 4))
           (format nil "DT:~A ST:~A SP:~A" (hex (machine-delay machine) 2)
                   (hex (machine-sound machine) 2) (hex sp 1))
           (format nil "STACK~{ ~A~}"
                   (loop for n from (1- sp) downto (max 0 (- sp 4))
                         collect (hex (svref (machine-stack machine) n) 3)))))))

(defun sprite-rows (session &optional (count 15))
  "The COUNT bytes at I: what DRW would draw, one byte for each row."
  (let ((machine (session-machine session)))
    (loop for row below count
          collect (aref (machine-memory machine)
                        (logand (+ (machine-i machine) row) (machine-mask machine))))))

(defvar *assembly* (make-hash-table)
  "Instructions already disassembled. A debugger asks again on every frame.")

(defun assembly (op)
  "OP in assembly, or an empty string if it isn't an instruction."
  (or (gethash op *assembly*)
      (setf (gethash op *assembly*) (or (disassemble-instruction op) ""))))

(defun program-start (session before)
  "The address of the listing's first row: where it was scrolled to, or else
BEFORE rows above PC where there's room."
  (let ((pc (machine-pc (session-machine session))))
    (or (session-view session)
        (max (logand pc 1) (- pc (* 2 before))))))

(defun scroll-program (session rows &optional (before 4))
  "Move the listing by ROWS rows, down the program if above zero. It then
stays where it is put, whatever PC does, until FOLLOW-PROGRAM, or until the
program is paused, continued, stepped or started again."
  (let ((start (program-start session before)))
    (setf (session-view session)
          ;; Instructions are two bytes, so keep to odd or to even addresses.
          (max (logand start 1)
               (min (+ start (* 2 rows))
                    (- (memory-size (session-machine session)) 2
                       (logand start 1)))))))

(defun follow-program (session)
  "Let the listing follow PC again."
  (setf (session-view session) nil))

(defun program-rows (session count &optional (before 4))
  "COUNT rows of the program, with PC on row BEFORE where there's room, or
from where the listing was scrolled to. Each
is a list: address, the two bytes, the instruction in assembly, and whether
PC is here. Bytes that aren't an instruction have empty assembly; they are
often sprites, so show the bytes as pixels too."
  (let* ((machine (session-machine session))
         (memory (machine-memory machine))
         (pc (machine-pc machine)))
    (loop with long = nil               ; the row before was XO-CHIP's F000
          for address from (program-start session before) by 2
          repeat count
          while (< (1+ address) (memory-size machine))
          collect (let* ((high (aref memory address))
                         (low (aref memory (1+ address)))
                         (word (logior (ash high 8) low)))
                    (prog1 (list address high low
                                 ;; F000 is followed by an address, not an
                                 ;; instruction.
                                 (if (and long (/= address pc))
                                     (format nil "#~4,'0X" word)
                                     (assembly word))
                                 (= address pc))
                      (setf long (and (= word #xF000) (not long)
                                      (eq :xo-chip
                                          (machine-platform machine)))))))))
