;;;; A session is a machine with a program in it and someone at the controls:
;;;; run, pause, single-step, start again. It also says what a debugger
;;;; should show, as plain data. Nothing here draws or reads a keyboard, so
;;;; any front end (lumen, a terminal, a test) can sit on top of it.
(in-package #:chip8)

(defclass session ()
  ((machine :reader session-machine)
   (rom :initform nil :accessor session-rom)
   (title :initform "" :accessor session-title)
   (chosen-speed :initarg :speed :initform nil :accessor session-chosen-speed
                 :documentation "Instructions per sixtieth of a second, if a
speed was chosen. NIL for the speed that suits the platform, whichever
platform that comes to be.")
   (paused :initarg :paused :initform nil :accessor session-paused-p)
   (steps :initform 0 :accessor session-steps) ; single steps since a tick
   (view :initform nil :accessor session-view
         :documentation "The address that the program listing starts at, or
NIL before it was first listed.")
   (scrolled :initform nil :accessor session-scrolled-p
             :documentation "Whether the listing was scrolled, and so stays
where it is whatever PC does.")))

(defmethod initialize-instance :after ((session session)
                                       &key (platform :chip-8))
  (setf (slot-value session 'machine) (make-machine :platform platform)))

(defun session-speed (session)
  "Instructions per sixtieth of a second."
  (or (session-chosen-speed session)
      (platform-speed (machine-platform (session-machine session)))))

(defun (setf session-speed) (speed session)
  "Choose a speed. It stays through a change of platform that the program
brings about, and until CHANGE-PLATFORM."
  (setf (session-chosen-speed session) speed))

(defun session-platform (session)
  (machine-platform (session-machine session)))

(defun change-platform (session platform &optional speed)
  "Make the machine a :CHIP-8, :SUPER-CHIP or :XO-CHIP and start the program
again, at SPEED or at the speed that suits the platform."
  (set-platform (session-machine session) platform)
  (setf (session-chosen-speed session) speed)
  (start-over session))

(defun make-room (session rom)
  "Only XO-CHIP has room for a program of more than 3584 bytes, so such a
program was written for it."
  (let ((machine (session-machine session)))
    (when (and (not (eq :xo-chip (machine-platform machine)))
               (< (- (memory-size machine) +program-start+)
                  (length rom)
                  (+ 1 (- 65536 +program-start+))))
      (set-platform machine :xo-chip))))

(defun load-program (session rom &optional (title ""))
  "Load ROM, a vector of octets, and start it. If it can't be loaded, return
NIL and leave the reason as the title."
  (handler-case
      (progn (make-room session rom)
             (load-rom (session-machine session) rom)
             (setf (session-rom session) rom
                   (session-title session) title
                   (session-steps session) 0
                   (session-view session) nil
                   (session-scrolled-p session) nil)
             t)
    (error (condition)
      (setf (session-rom session) nil
            (session-title session) (princ-to-string condition))
      nil)))

(defun start-over (session)
  "Start the loaded program from the beginning. The listing stays where it
is, if the program's start is on it."
  (when (session-rom session)
    (let ((view (session-view session)))
      (prog1 (load-program session (session-rom session)
                           (session-title session))
        (setf (session-view session) view)))))

(defun toggle-pause (session)
  (follow-program session)
  (setf (session-paused-p session) (not (session-paused-p session))))

(defun session-needs (session)
  "The platform that the program turned out to need, if it stopped at an
instruction that this one doesn't have: a program doesn't say which platform
it was written for. Otherwise NIL."
  (and (session-rom session)
       (machine-needs (session-machine session))))

(defun switch-platform (session)
  "Become the platform that the program needs and start it again. The speed
follows, unless one was chosen."
  (let ((needs (session-needs session)))
    (when needs
      (change-platform session needs (session-chosen-speed session)))))

(defun step-once (session)
  "Pause, and run one instruction. The timers tick as often as they would at
full speed."
  (let ((machine (session-machine session)))
    (setf (session-paused-p session) t)
    (follow-program session)
    (when (and (session-rom session) (not (machine-fault machine)))
      (step-machine machine)
      (when (>= (incf (session-steps session)) (session-speed session))
        (setf (session-steps session) 0)
        (tick-timers machine)))))

(defun advance (session)
  "Run for a sixtieth of a second, unless paused, without a program, or
stopped by a fault. Return true if it ran: when it didn't, the timers stood
still, and whoever plays the sound mustn't take them to be counting."
  (when (and (session-rom session)
             (not (session-paused-p session))
             (not (machine-fault (session-machine session))))
    (run-frame (session-machine session) (session-speed session))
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
                   (hex (machine-sound machine) 2) (hex sp 2))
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

(defun program-start (session count before)
  "The address of the first of the listing's COUNT rows. The listing stays
where it is while PC is on one of its rows, so that it is PC that is seen to
move. When PC leaves it, it moves to put PC on row BEFORE, where there's
room. A listing that was scrolled stays where it was put."
  (let ((pc (machine-pc (session-machine session)))
        (view (session-view session)))
    (if (and view
             (or (session-scrolled-p session)
                 (and (<= view pc (+ view (* 2 (- count 1))))
                      (evenp (- pc view)))))
        view
        (setf (session-view session)
              (max (logand pc 1) (- pc (* 2 before)))))))

(defun scroll-program (session rows &optional (before 4))
  "Move the listing by ROWS rows, down the program if above zero, and pause
the program: whoever scrolls wants to read it. The listing then stays where
it is put until FOLLOW-PROGRAM, or until the program is continued, stepped
or started again."
  ;; From where the listing is, wherever on it PC is.
  (let ((start (or (session-view session)
                   (program-start session 1 before))))
    (setf (session-paused-p session) t
          (session-scrolled-p session) t
          (session-view session)
          ;; Instructions are two bytes, so keep to odd or to even addresses.
          (max (logand start 1)
               (min (+ start (* 2 rows))
                    (- (memory-size (session-machine session)) 2
                       (logand start 1)))))))

(defun follow-program (session)
  "Let the listing go where PC is again, once PC is off it."
  (setf (session-scrolled-p session) nil))

(defun long-load-p (machine address)
  "Whether XO-CHIP's F000 is at ADDRESS. The two bytes after it are an
address, not an instruction."
  (and (eq :xo-chip (machine-platform machine))
       (<= 0 address (- (memory-size machine) 2))
       (= #xF0 (aref (machine-memory machine) address))
       (= 0 (aref (machine-memory machine) (+ address 1)))))

(defun program-rows (session count &optional (before 4))
  "COUNT rows of the program, from where PROGRAM-START says. Each
is a list: address, the two bytes, the instruction in assembly, and whether
PC is here. Bytes that aren't an instruction have empty assembly; they are
often sprites, so show the bytes as pixels too."
  (let* ((machine (session-machine session))
         (memory (machine-memory machine))
         (pc (machine-pc machine)))
    (loop with start = (program-start session count before)
          ;; Whether the row before was XO-CHIP's F000, which the row above
          ;; the first may have been. That row can itself be an address that
          ;; happens to be F000, after an F000 above it, and so on: an odd
          ;; number of them in a row ends in the instruction.
          with long = (oddp (loop for above downfrom (- start 2) by 2
                                  while (long-load-p machine above)
                                  count t))
          for address from start by 2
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
                      (setf long (and (not long)
                                      (long-load-p machine address))))))))
