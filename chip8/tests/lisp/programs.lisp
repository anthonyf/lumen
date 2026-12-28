;;;; Whole programs: Snake, every mistake in one go, and a program as a file
;;;; in the editor.
(in-package #:xo-lisp/tests)

(tests-of "programs")

;;; --- A whole program ----------------------------------------------------

(defun example-with (name &rest more)
  "The forms of the example called NAME, and those written in MORE after."
  (append (xo-lisp:read-program
           (asdf:system-relative-pathname "chip8" (format nil "examples/~A.lisp" name)))
          (let ((*package* (find-package '#:xo-lisp-user)))
            (mapcar #'read-from-string more))))

(define-test "Snake compiles"
  (plusp (length (xo-lisp:compiled-bytes (compile-test (example-with "snake"))))))

(define-test "Snake is played for sixty turns, and all of it is still on the screen"
  (multiple-value-bind (value machine compiled)
      (run-program
       (example-with
        "snake"
        "(defun count-segments ()
           (let ((n 0)) (dolist (each *snake*) (incf n)) n))"
        ;; With no key down it goes to the right for ever, round the screen,
        ;; and eats whatever food is in its row.
        "(defun test-main ()
           (start)
           (dotimes (i 60) (turn))
           (if *alive* (- (count-segments) *score*) 99))")
       :main "TEST-MAIN")
    ;; The snake is in the first plane, in the field, and the food in the
    ;; second.
    (let* ((rows (chip8:screen-rows machine))
           (lit (loop for row in rows sum (count #\# row :end 96)))
           (food (loop for row in rows sum (count #\o row)))
           (segments (+ value (aref (chip8:machine-memory machine)
                                    (variable-address compiled "*SCORE*")))))
      ;; Each segment is a square of 9 pixels, and the food is 5.
      (values (and (eql value 3) (= lit (* 9 segments)) (= food 5))
              (format nil "~S segments more than the score, ~D segments, ~D pixels of it lit and ~D of the food."
                      value segments lit food)))))

(define-test "Snake eats what is ahead of it, counts it beside the field, and is one longer"
  (multiple-value-bind (value machine)
      (run-program
       (example-with
        "snake"
        ;; The food is put two squares ahead of the head, by hand.
        "(defun test-main ()
           (start)
           (draw-food)
           (setq *food-x* 8 *food-y* 8)
           (draw-food)
           (turn) (turn)
           (let ((n 0)) (dolist (each *snake*) (incf n)) (+ (* 10 *score*) n)))")
       :main "TEST-MAIN")
    (let* ((rows (chip8:screen-rows machine))
           (lit (loop for row in rows sum (count #\# row :end 96)))
           (food (loop for row in rows sum (count #\o row)))
           (panel (loop for row in rows sum (count #\# row :start 98))))
      ;; One eaten and four segments, the food put elsewhere, and a score
      ;; drawn.
      (values (and (eql value 14) (= lit 36) (= food 5) (plusp panel))
              (format nil "It gives ~S, with ~D pixels of the snake, ~D of the food and ~D of the score."
                      value lit food panel)))))

(define-test "Snake doesn't turn straight back the way it came, and dies of running into itself"
  (flet ((played (main name)
           (let ((*test* name))
             (run-program (example-with "snake" main) :main "TEST-MAIN"))))
    (let ((back (played "(defun test-main () (start) (turn-to 3) (turn) (if *alive* *direction* 99))"
                        "Snake, turned straight back"))
          (up (played "(defun test-main () (start) (turn-to 0) (turn) (if *alive* *direction* 99))"
                      "Snake, turned up"))
          ;; Five long, it goes up, back, down and into its own side.
          (round (played "(defun test-main ()
                            (start)
                            (push (make-segment :x 7 :y 8) *snake*)
                            (draw-square 7 8)
                            (push (make-segment :x 8 :y 8) *snake*)
                            (draw-square 8 8)
                            (turn-to 0) (turn)
                            (turn-to 3) (turn)
                            (let ((before *alive*))
                              (turn-to 2) (turn)
                              (if (and before (not *alive*)) 1 0)))"
                         "Snake, run into itself")))
      (values (and (eql back 1) (eql up 0) (eql round 1))
              (format nil "Turned back it goes ~S, turned up ~S, and run into itself gives ~S."
                      back up round)))))

(define-test "Snake turns only once between two moves, and not back into itself by two turns"
  (multiple-value-bind (value)
      (run-program
       (example-with
        "snake"
        ;; Up, and then left before it has moved: left is straight back
        ;; the way it last moved, so it goes up.
        "(defun test-main ()
           (start)
           (turn-to 0) (turn-to 3)
           (turn)
           (if *alive* *direction* 99))")
       :main "TEST-MAIN")
    (values (eql value 0) (format nil "It goes ~S." value))))

(define-test "Snake shows its name before the first game"
  (multiple-value-bind (value machine)
      (run-program
       (example-with "snake" "(defun test-main () (show-title) 1)")
       :main "TEST-MAIN")
    (declare (ignore value))
    ;; The five letters and a snake of six pieces in the first plane, and
    ;; its food in the second.
    (let ((first (loop for row in (chip8:screen-rows machine) sum (count #\# row)))
          (second (loop for row in (chip8:screen-rows machine) sum (count #\o row))))
      (values (and (= first (+ 15 18 18 14 18 (* 6 9))) (= second 5))
              (format nil "~D pixels are lit in the first plane, and ~D in the second."
                      first second)))))

(define-test "Snake sounds a low note for a turn, and one that rises for a meal"
  (flet ((heard (main name)
           (let ((*test* name))
             (multiple-value-bind (value machine)
                 (run-program (example-with "snake" main) :main "TEST-MAIN")
               (declare (ignore value))
               (list (coerce (chip8:machine-pattern machine) 'list)
                     (chip8:machine-pitch machine))))))
    (let ((note '(255 0 255 0 255 0 255 0 255 0 255 0 255 0 255 0))
          (heard (list (heard "(defun test-main () (start) (turn-to 0) 1)"
                              "Snake, turning")
                       (heard "(defun test-main () (start) (sound-meal) 1)"
                              "Snake, eating")
                       (heard "(defun test-main () (start) (sound-meal) (rise) 1)"
                              "Snake, a move after eating")
                       ;; A turn is not heard over the note of a meal.
                       (heard "(defun test-main () (start) (sound-meal) (rise) (rise) (turn-to 0) 1)"
                              "Snake, turning as a meal's note ends")
                       (heard "(defun test-main () (start) (sound-end) 1)"
                              "Snake, at the end"))))
      (values (and (every (lambda (one) (equal (first one) note)) heard)
                   (equal (mapcar #'second heard) '(70 100 130 70 30)))
              (format nil "The pitches are ~S." (mapcar #'second heard))))))

(define-test "Swarm compiles"
  (plusp (length (xo-lisp:compiled-bytes (compile-test (example-with "swarm"))))))

(define-test "Swarm is played for six games, and takes no more of the heap than one game needs"
  (multiple-value-bind (value machine compiled)
      (run-program
       (example-with
        "swarm"
        ;; With no key down the ship stays where it is and fires to the
        ;; right, until a bug reaches it. Where the bugs come from is by
        ;; chance, so how long a game lasts is too.
        "(defun test-main ()
           (let ((turns 0))
             (declare (type (unsigned-byte 16) turns))
             (dotimes (game 6)
               (start)
               (dotimes (i 250) (when *alive* (turn) (incf turns))))
             turns))")
       :main "TEST-MAIN")
    (let ((used (heap-used compiled machine)))
      ;; The first bug comes on the thirty-second turn, so no game is
      ;; shorter than that. In 250 turns sixteen bugs come at the most, of six bytes each with the cell of the list, and a shot of
      ;; seven bytes is fired every eight turns and is gone within
      ;; thirty-two: what is freed is used again, or the heap would be
      ;; many times this.
      (values (and (>= value 192) (<= used 200))
              (format nil "~S turns were played, and ~D bytes of the heap were taken."
                      value used)))))

(defun swarm-score-panel (main)
  "What MAIN, written after Swarm, gives, and what is drawn to the right of
the field when it is done."
  (multiple-value-bind (value machine)
      (run-program (example-with "swarm" main) :main "TEST-MAIN")
    (values value
            (mapcar (lambda (row) (subseq row 98)) (chip8:screen-rows machine)))))

(define-test "Swarm counts the bugs shot beside the field, and no further than 99"
  (multiple-value-bind (counted panel)
      (swarm-score-panel
       "(defun test-main () (start) (dotimes (i 120) (count-bug)) *score*)")
    (multiple-value-bind (written wanted)
        ;; The noughts that START drew are taken off, and 99 drawn. It is
        ;; a second program, and is recorded under a name of its own.
        (let ((*test* "Swarm with 99 drawn as its score"))
          (swarm-score-panel
           "(defun test-main () (start) (draw-score) (setq *score* 99) (draw-score) *score*)"))
      (values (and (eql counted 99) (eql written 99) (equal panel wanted)
                   (some (lambda (row) (find #\# row)) panel))
              (format nil "The score is ~S, and it is drawn as ~S." counted panel)))))

(define-test "Swarm shows its name before the first game"
  (multiple-value-bind (value machine)
      (run-program
       (example-with "swarm" "(defun test-main () (show-title) 1)")
       :main "TEST-MAIN")
    (declare (ignore value))
    ;; The five letters and the ship in the first plane, and three bugs of
    ;; thirteen pixels in the second.
    (let ((first (loop for row in (chip8:screen-rows machine) sum (count #\# row)))
          (second (loop for row in (chip8:screen-rows machine) sum (count #\o row))))
      (values (and (= first (+ 15 18 18 18 18 13)) (= second (* 3 13)))
              (format nil "~D pixels are lit in the first plane, and ~D in the second."
                      first second)))))

(define-test "Swarm sounds a low note for a shot, and one that falls for a bug"
  (flet ((heard (main name)
           (let ((*test* name))
             (multiple-value-bind (value machine)
                 (run-program (example-with "swarm" main) :main "TEST-MAIN")
               (declare (ignore value))
               (list (coerce (chip8:machine-pattern machine) 'list)
                     (chip8:machine-pitch machine))))))
    (let ((note '(255 0 255 0 255 0 255 0 255 0 255 0 255 0 255 0))
          (heard (list (heard "(defun test-main () (start) (fire) 1)"
                              "Swarm, firing a shot")
                       (heard "(defun test-main () (start) (sound-bug) 1)"
                              "Swarm, shooting a bug")
                       (heard "(defun test-main () (start) (sound-bug) (fall) (fall) 1)"
                              "Swarm, two turns after a bug is shot")
                       ;; A shot is not heard over the note of a bug.
                       (heard "(defun test-main () (start) (sound-bug) (fall) (fire) 1)"
                              "Swarm, firing as a bug's note falls")
                       (heard "(defun test-main () (start) (sound-bug) (dotimes (i 5) (fall)) (fire) 1)"
                              "Swarm, firing when a bug's note is over"))))
      (values (and (every (lambda (one) (equal (first one) note)) heard)
                   (equal (mapcar #'second heard) '(80 140 100 120 80)))
              (format nil "The pitches are ~S." (mapcar #'second heard))))))

;;; --- Every mistake in one go, and the editor ----------------------------

(defun read-bytes (path)
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence bytes stream)
      bytes)))

(defun call-with-scratch-directory (function)
  "Call FUNCTION with a directory that is this run's alone, and is gone
afterwards: two runs at once don't write over each other's files."
  (let ((directory (uiop:ensure-directory-pathname
                    (merge-pathnames
                     (format nil "xo-lisp-test-~36R-~36R"
                             (get-universal-time)
                             (random (expt 36 8) (make-random-state t)))
                     (uiop:temporary-directory)))))
    (ensure-directories-exist directory)
    (unwind-protect (funcall function directory)
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defun text-file (directory name &rest lines)
  (let ((path (merge-pathnames name directory)))
    (with-open-file (stream path :direction :output :if-exists :supersede)
      (format stream "~{~A~%~}" lines))
    path))

(defun compile-quietly (path)
  "Compile the file at PATH. Gives back what the compiler said, and whether
it failed."
  (let* ((failed nil)
         (said (with-output-to-string (*error-output*)
                 (let ((*standard-output* *error-output*))
                   (setf failed (nth-value 2 (compile-file path)))))))
    (values said failed)))

(define-checks "every mistake in one go, and the editor"
   (check "the mistakes of two definitions are both found"
     (let ((refusals (xo-lisp:check-program
                      '((defun good () 1)
                        (defun one () (+ x 1))
                        (defun two () (let ((xs (list 1))) (cdr xs)))
                        (defun main () (good))))))
       (and (= 2 (length refusals))
            (typep (first refusals) 'xo-lisp:unknown-name)
            (eq 'one (xo-lisp:refusal-definition (first refusals)))
            (typep (second refusals) 'xo-lisp:borrow-outlives)
            (eq 'two (xo-lisp:refusal-definition (second refusals))))))
   (check "a program with no mistakes is compiled by the same"
     (multiple-value-bind (refusals compiled)
         (xo-lisp:check-program '((defun main () 1)))
       (when compiled
         (note-bytes "what check-program compiles" (xo-lisp:compiled-bytes compiled)))
       (and (null refusals) (plusp (length (xo-lisp:compiled-bytes compiled))))))
   (call-with-scratch-directory
    (lambda (directory)
       (let ((bad (text-file directory "xo-lisp-test-bad.lisp"
                             "(in-package #:xo-lisp-user)"
                             "(defprogram bad)"
                             "(defun good () 1)"
                             ";; KEEP is not defined yet, which is no mistake yet."
                             "(defun bad (xs) (declare (owned xs)) (keep (move xs)) (car xs))"
                             "(defun wrong () (+ nothing 1))"
                             "(defun keep (xs) (declare (owned xs)) (car xs))"
                             "(defun loops (n) (if (= n 0) 0 (+ 1 (loops (- n 1)))))"
                             "(defun main () (good))"
                             "(build-rom \"xo-lisp-test-bad.ch8\")")))
         (multiple-value-bind (said failed) (compile-quietly bad)
           (check "a file with mistakes fails to compile" failed)
           (check "a mistake is reported at its definition"
             (search "There is no variable NOTHING" said))
           (check "a definition that waited for another is looked at again"
             (search "XS was moved" said))
           (check "recursion is found among the definitions so far"
             (search "LOOPS would be entered again" said))
           (check "and the definitions after a mistake are still taken"
             (= 6 (length xo-lisp::*editing*)))
           (check "no ROM is made of a program with mistakes"
             (search "no ROM was made" said))))
       (let* ((good (text-file directory "xo-lisp-test-good.lisp"
                               "(in-package #:xo-lisp-user)"
                               "(defprogram good)"
                               "(defvar *total* 0)"
                               "(defun add (n) (setq *total* (+ *total* n)))"
                               "(defun main () (add 40) (add 2) *total*)"
                               "(build-rom \"xo-lisp-test-good.ch8\")"))
              (rom (merge-pathnames "xo-lisp-test-good.ch8" directory)))
         (multiple-value-bind (said failed) (compile-quietly good)
           (declare (ignore said))
           (check "a file with no mistakes compiles" (not failed)))
         (check "loading it writes the ROM"
           (progn (when (probe-file rom) (delete-file rom))
                  (let ((*standard-output* (make-broadcast-stream)))
                    (load (compile-file-pathname good)))
                  (probe-file rom)))
         (check "and the ROM runs"
           (let ((machine (chip8:make-machine :platform :xo-chip))
                 (bytes (read-bytes rom)))
             (note-bytes "the ROM a file writes when it is loaded" bytes)
             (chip8:load-rom machine bytes)
             (loop repeat 10000 until (chip8:machine-fault machine)
                   do (chip8:step-machine machine))
             (= 42 (aref (chip8:machine-v machine) 0))))
         (xo-lisp::start-program)))))
