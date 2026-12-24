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
            &key (platform :chip-8) speed paused &allow-other-keys)
  "Run the ROM at PATH. PLATFORM is :CHIP-8, :SUPER-CHIP or :XO-CHIP. SPEED
is in instructions per sixtieth of a second, and is what suits the platform
if it isn't given. PAUSED starts the program stopped at its first
instruction. Other options go to LUMEN/GL:RUN."
  (let ((session (make-instance 'chip8:session :platform platform :speed speed
                                               :paused paused))
        (options (copy-list options)))
    (remf options :platform)
    (remf options :speed)
    (remf options :paused)
    (chip8:load-program session (read-rom path) (pathname-name path))
    (apply #'lumen/gl:run (make-instance 'chip8/game:emulator :session session)
           (append options '(:title "CHIP-8" :width 968 :height 584)))))
