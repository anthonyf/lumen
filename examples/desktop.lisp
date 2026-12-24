;;;; Start the examples in a desktop window. Options go to LUMEN/GL:RUN.
(in-package #:lumen/examples)

(defun quad (&rest options)
  (apply #'lumen/gl:run (make-instance 'quad-game) :title "quad" options))

(defun sprites (&rest options &key (count 10000) &allow-other-keys)
  (let ((options (copy-list options)))
    (remf options :count)
    (apply #'lumen/gl:run (make-instance 'sprites-game :count count)
           :title "sprites" options)))

(defun play (&rest options)
  "Play Breakout."
  (apply #'lumen/gl:run (make-instance 'breakout)
         (append options '(:title "Breakout" :width 450 :height 750))))
