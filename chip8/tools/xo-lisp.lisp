;;;; Compile a program written in XO-Lisp to a ROM. From lumen's directory:
;;;;
;;;;     sbcl --load chip8/tools/xo-lisp.lisp chip8/examples/snake.lisp
;;;;
;;;; writes chip8/examples/snake.ch8, which runs as xo-chip:
;;;;
;;;;     sbcl --load chip8/run.lisp chip8/examples/snake.ch8 xo-chip
(load (merge-pathnames "../../setup.lisp" *load-truename*))
(asdf:load-system "chip8/lisp")

(let ((source (second sb-ext:*posix-argv*)))
  (unless source
    (format t "Give the file to compile.~%")
    (sb-ext:exit :code 2))
  (handler-case
      (multiple-value-bind (rom compiled) (xo-lisp:compile-rom source)
        (format t "~A: ~D bytes.~%" rom (length (xo-lisp:compiled-bytes compiled))))
    (xo-lisp:xo-lisp-error (condition)
      (format t "~A~%" condition)
      (sb-ext:exit :code 1))))
(sb-ext:exit)
