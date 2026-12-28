;;;; The emulator in a browser page. The page fetches ROMs and hands them
;;;; over, because Lisp can't wait for a download in every browser.
(defpackage #:chip8/web
  (:use #:cl)
  (:export #:main #:make-emulator #:give-page-functions))
(in-package #:chip8/web)

(defun make-emulator ()
  "A session with no program, and the emulator that shows it."
  (let ((session (make-instance 'chip8:session)))
    (values session (make-instance 'chip8/game:emulator :session session))))

(defun give-page-functions (session game)
  "Give the page these functions, which act on SESSION and on GAME:
chip8Load(bytes, title), which says whether it worked;
chip8Platform(name), with \"chip-8\", \"super-chip\" or \"xo-chip\", which
also sets the speed that suits it and that platform's quirks;
chip8Quirk(name, on), for a program that needs one changed, with a name
from CHIP8::*QUIRK-NAMES*; chip8Speed(instructionsPerFrame);
chip8Show(name, on), with \"debugger\" or \"keypad\", which shows or hides
it; chip8Shown(name), which says whether it is shown; and
chip8Colors(dark, first, second, both), each as \"#rrggbb\", for the
program's screen, or with nothing for the emulator's own colors."
  (let ((window (js:global)))
    (js:set window "chip8Show"
            (js:to-js (lambda (name &optional on &rest ignore)
                        (declare (ignore ignore))
                        (cond ((equal name "debugger")
                               (setf (chip8/game:emulator-debugging-p game)
                                     (and on t)))
                              ((equal name "keypad")
                               (setf (chip8/game:emulator-keypad-p game)
                                     (and on t))))
                        nil)))
    (js:set window "chip8Shown"
            (js:to-js (lambda (name &rest ignore)
                        (declare (ignore ignore))
                        (cond ((equal name "debugger")
                               (chip8/game:emulator-debugging-p game))
                              ((equal name "keypad")
                               (chip8/game:emulator-keypad-p game))))))
    (js:set window "chip8Colors"
            (js:to-js (lambda (&rest colors)
                        (chip8/game:set-colors
                         game (and (= 4 (length colors)) colors)))))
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
                        nil)))))

(defun main ()
  "Start the emulator with no program, and give the page its functions."
  (multiple-value-bind (session game) (make-emulator)
    (give-page-functions session game)
    (lumen/web:run game)))
