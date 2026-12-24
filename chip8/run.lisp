;;;; sbcl --load chip8/run.lisp chip8/roms/2-ibm-logo.ch8
;;;; sbcl --load chip8/run.lisp chip8/roms/8-scrolling.ch8 xo-chip
;;;; The platform is chip-8 (if not given), super-chip or xo-chip.
(load (merge-pathnames "../setup.lisp" *load-truename*))
(asdf:load-system "chip8/desktop")
(let* ((arguments (last sb-ext:*posix-argv* 2))
       (platform (find (second arguments) '(:chip-8 :super-chip :xo-chip)
                       :test #'string-equal))
       (path (if platform (first arguments) (second arguments))))
  (if (and path (string-equal "ch8" (pathname-type path)) (probe-file path))
      (uiop:symbol-call '#:chip8/desktop '#:run path
                        :platform (or platform :chip-8))
      (format t "~&Usage: sbcl --load chip8/run.lisp ROM.ch8 [chip-8|super-chip|xo-chip]~%")))
(uiop:quit)
