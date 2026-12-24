;;;; sbcl --load run.lisp breakout
;;;; sbcl --load run.lisp quad
;;;; sbcl --load run.lisp sprites
(load (merge-pathnames "setup.lisp" *load-truename*))
(asdf:load-system "lumen/examples")
(let ((name (or (car (last sb-ext:*posix-argv*)) "")))
  (cond ((string-equal name "breakout") (uiop:symbol-call '#:lumen/examples '#:play))
        ((string-equal name "quad") (uiop:symbol-call '#:lumen/examples '#:quad))
        ((string-equal name "sprites") (uiop:symbol-call '#:lumen/examples '#:sprites))
        (t (format t "~&Usage: sbcl --load run.lisp breakout|quad|sprites~%"))))
(uiop:quit)
