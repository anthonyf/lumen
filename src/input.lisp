;;;; Keyboard, mouse and touch. Backends report events with NOTE-KEY,
;;;; NOTE-POINTER and NOTE-SCROLL; games ask about the current state.
;;;;
;;;; "Pressed" means "went down since the last update". Presses are kept from
;;;; the moment they happen until one update has seen them, so a quick tap
;;;; can't fall between two frames, and one tap never counts twice.
(in-package #:lumen)

(defclass backend ()
  ((keys-down :initform '() :accessor keys-down)
   (keys-pressed :initform '() :accessor keys-pressed)
   (pointer-x :initform 0f0 :accessor pointer-x)
   (pointer-y :initform 0f0 :accessor pointer-y)
   (pointer-down :initform nil :accessor pointer-down-p)
   (pointer-pressed :initform nil :accessor pointer-pressed-p)
   ;; Where it last went down. It may have moved on before an update sees
   ;; the press, so a drag starts from here.
   (pointer-pressed-x :initform 0f0 :accessor pointer-pressed-x)
   (pointer-pressed-y :initform 0f0 :accessor pointer-pressed-y)
   (pointer-moved :initform nil :accessor pointer-moved-p)
   (pointer-scroll :initform 0f0 :accessor pointer-scroll
                   :documentation "How far the wheel, or two fingers on a
trackpad, moved since the last update, in lines of text. It is above zero
when moving on to what is further down, and can be a part of a line."))
  (:documentation "What every backend inherits. The pointer is the mouse or
the first finger, in the same units as drawing."))

(defun key-down-p (backend key)
  "True while KEY (a keyword such as :LEFT, :SPACE or :A) is held."
  (and (member key (keys-down backend)) t))

(defun key-pressed-p (backend key)
  "True in the one update after KEY went down."
  (and (member key (keys-pressed backend)) t))

(defun note-key (backend key down-p)
  (cond ((not down-p)
         (setf (keys-down backend) (remove key (keys-down backend))))
        ;; A held key can repeat; only the first event is a press.
        ((not (key-down-p backend key))
         (push key (keys-down backend))
         (pushnew key (keys-pressed backend)))))

(defun note-pointer (backend x y &optional (state :moved))
  "STATE is :DOWN, :UP or :MOVED."
  (setf (pointer-x backend) (float x 1f0)
        (pointer-y backend) (float y 1f0)
        (pointer-moved-p backend) t)
  (ecase state
    (:down (setf (pointer-down-p backend) t
                 (pointer-pressed-p backend) t
                 (pointer-pressed-x backend) (pointer-x backend)
                 (pointer-pressed-y backend) (pointer-y backend)))
    (:up (setf (pointer-down-p backend) nil))
    (:moved)))

(defun note-scroll (backend lines)
  "The wheel turned by LINES, which is above zero toward what is further
down."
  (incf (pointer-scroll backend) (float lines 1f0)))

(defun release-all (backend)
  "For when the window loses focus and will miss the releases."
  (setf (keys-down backend) '()
        (pointer-down-p backend) nil))

(defun end-input (backend)
  "An update has seen the presses, so forget them."
  (setf (keys-pressed backend) '()
        (pointer-pressed-p backend) nil
        (pointer-moved-p backend) nil
        (pointer-scroll backend) 0f0))
