;;;; The emulator in a browser page. The page fetches ROMs and hands them
;;;; over, because Lisp can't wait for a download in every browser.
(defpackage #:chip8/web
  (:use #:cl)
  (:export #:main))
(in-package #:chip8/web)

(defun main ()
  "Start the emulator with no program, and give the page these functions:
chip8Load(bytes, title), which says whether it worked;
chip8Platform(name), with \"chip-8\", \"super-chip\" or \"xo-chip\", which
also sets the speed that suits it and that platform's quirks;
chip8Quirk(name, on), for a program that needs one changed, with a name
from CHIP8::*QUIRK-NAMES*; and chip8Speed(instructionsPerFrame)."
  (let ((session (make-instance 'chip8:session))
        (window (js:global)))
    (js:set window "chip8Load"
            (js:to-js (lambda (bytes &optional title &rest ignore)
                        (declare (ignore ignore))
                        (chip8:load-program session (js:to-octets bytes)
                                            (if (stringp title) title "")))))
    (js:set window "chip8Platform"
            (js:to-js (lambda (name &rest ignore)
                        (declare (ignore ignore))
                        (let ((platform (and (stringp name)
                                             (find name chip8:*platforms*
                                                   :key #'first
                                                   :test #'string-equal))))
                          (when platform
                            (chip8:change-platform session (first platform))
                            t)))))
    (js:set window "chip8Quirk"
            (js:to-js (lambda (name &optional on &rest ignore)
                        (declare (ignore ignore))
                        (and (stringp name)
                             (chip8:set-quirk (chip8:session-machine session)
                                              name on)))))
    (js:set window "chip8Speed"
            (js:to-js (lambda (speed &rest ignore)
                        (declare (ignore ignore))
                        (when (realp speed)
                          (setf (chip8:session-speed session)
                                (max 1 (min 10000 (round speed)))))
                        nil)))
    (lumen/web:run (make-instance 'chip8/game:emulator :session session))))
