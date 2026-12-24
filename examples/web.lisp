;;;; Start an example in a page: ?demo=quad or ?demo=sprites&count=20000
(in-package #:lumen/examples)

(defun query-parameter (name)
  (let ((value (js:call (js:new (js:global "URLSearchParams")
                                (js:get (js:global "location") "search"))
                        "get" name)))
    (and (stringp value) value)))

(defun main ()
  (let ((demo (or (query-parameter "demo") "sprites"))
        (count (or (parse-integer (or (query-parameter "count") "")
                                  :junk-allowed t)
                   10000)))
    (lumen/web:run (if (string= demo "quad")
                       (make-instance 'quad-game)
                       (make-instance 'sprites-game
                                      :count (max 0 (min count +max-sprites+)))))))
