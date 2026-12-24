;;;; sbcl --load chip8/run.lisp chip8/roms/2-ibm-logo.ch8
(load (merge-pathnames "../setup.lisp" *load-truename*))
(asdf:load-system "chip8/desktop")
(let ((path (car (last sb-ext:*posix-argv*))))
  (if (and path (string-equal "ch8" (pathname-type path)) (probe-file path))
      (uiop:symbol-call '#:chip8/desktop '#:run path)
      (format t "~&Usage: sbcl --load chip8/run.lisp ROM.ch8~%")))
(uiop:quit)
