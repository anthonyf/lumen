;;;; Start an example in a page: Breakout, ?demo=quad or
;;;; ?demo=sprites&count=20000.
;;;; Add &scale=1, 2 or 3 to limit the resolution (2 unless given).
(in-package #:lumen/examples)

(defun query-parameter (name)
  (let ((value (js:call (js:new (js:global "URLSearchParams")
                                (js:get (js:global "location") "search"))
                        "get" name)))
    (and (stringp value) value)))

(defun query-integer (name default)
  (or (parse-integer (or (query-parameter name) "") :junk-allowed t)
      default))

(defun main ()
  (let ((demo (or (query-parameter "demo") "breakout"))
        (count (query-integer "count" 10000)))
    (lumen/web:run (cond ((string= demo "quad") (make-instance 'quad-game))
                         ((string= demo "sprites")
                          (make-instance 'sprites-game
                                         :count (max 0 (min count +max-sprites+))))
                         (t (make-instance 'breakout)))
                   :max-pixel-ratio (max 1 (query-integer "scale" 2)))))
