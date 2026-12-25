;;;; The emulator in a desktop window.
(defpackage #:chip8/desktop
  (:use #:cl)
  (:export #:run #:read-rom))
(in-package #:chip8/desktop)

(defun read-rom (path)
  "The octets of the file at PATH."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((rom (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence rom in)
      rom)))

(defun run (path &rest options
            &key (platform :chip-8) speed paused (debugger t) (keypad t) colors
            &allow-other-keys)
  "Run the ROM at PATH, or PATH itself if it is a program's bytes, as
CHIP8:ASSEMBLE makes them. PLATFORM is :CHIP-8, :SUPER-CHIP or :XO-CHIP. SPEED
is in instructions per sixtieth of a second, and is what suits the platform
if it isn't given. PAUSED starts the program stopped at its first
instruction. DEBUGGER and KEYPAD say whether those are shown at first; the
L and K keys show and hide them. COLORS are four for the program's screen,
each as \"#rrggbb\": dark, the first plane, the second, and both. Other
options go to LUMEN/GL:RUN."
  (let ((session (make-instance 'chip8:session :platform platform :speed speed
                                               :paused paused))
        (options (copy-list options)))
    (remf options :platform)
    (remf options :speed)
    (remf options :paused)
    (remf options :debugger)
    (remf options :keypad)
    (remf options :colors)
    (if (typep path '(or string pathname))
        (chip8:load-program session (read-rom path) (pathname-name path))
        (chip8:load-program session path "PROGRAM"))
    (let ((game (make-instance 'chip8/game:emulator :session session
                                                    :debugger debugger
                                                    :keypad keypad)))
      (chip8/game:set-colors game colors)
      (apply #'lumen/gl:run game
             (append options '(:title "CHIP-8" :width 968 :height 584))))))
