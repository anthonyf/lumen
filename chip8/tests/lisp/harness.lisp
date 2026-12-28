;;;; Tests of XO-Lisp. Every one compiles a program; most then run it on
;;;; the machine, which needs no window, and check what it leaves.
;;;;
;;;; A test is a line of a table, and a macro makes the tests from it. The
;;;; tables are in the other files here, by what they are about.
;;;;
;;;; Every program a test compiles is also compared, byte for byte, with
;;;; what it compiled to when roms.sexp was written, so that a change meant
;;;; to leave the compiler's output alone can be seen to. After a change
;;;; that is meant to alter it, (xo-lisp/tests:record-roms) writes the file
;;;; again, and the difference in it shows which programs changed.
(defpackage #:xo-lisp/tests
  (:use #:cl)
  (:import-from #:xo-lisp #:move #:asm #:owned #:mutable)
  (:export #:run-tests #:record-roms #:catalog #:damage))
(in-package #:xo-lisp/tests)

;;; --- Tests, and what they report ----------------------------------------

(defvar *failures* 0)
(defvar *checks* 0)
(defvar *tests* '() "The tests, last first: (name topic function).")
(defvar *topic* nil "What the tests being defined are about: their file.")
(defvar *topic-file* nil "The file that is being loaded for *TOPIC*.")
(defvar *test* nil "The name of the test that is running.")

(defun report (name ok &optional detail)
  (incf *checks*)
  (unless ok (incf *failures*))
  (format t "~:[FAIL~;  ok~] ~A~@[~%       ~A~]~%" ok name (and (not ok) detail)))

(defun tests-of (topic)
  "Begin the tests of TOPIC, which a file of them does first: loading the
file again then leaves none that it no longer has."
  ;; What an older arrangement of the tests left in this Lisp goes too.
  ;; So does a test that was evaluated by itself and is of no file: if it
  ;; was saved, its file brings it back.
  (setf *tests* (remove-if (lambda (test)
                             (or (not (typep test '(cons string (cons t (cons function null)))))
                                 (null (second test))
                                 (equal topic (second test))))
                           *tests*)
        *topic* topic
        *topic-file* *load-truename*))

(defun add-test (name function)
  "Make FUNCTION the test called NAME. While a file of tests is loaded it
is of that file's topic. A test evaluated by itself, from the editor, takes
the place of the one of its name, whatever was loaded last; if there is none
of its name it is of no topic, until a file of tests is loaded."
  (let* ((loading-p (and *load-truename* (equal *load-truename* *topic-file*)))
         (named (remove name *tests* :key #'first :test-not #'string=))
         (topic (cond (loading-p *topic*)
                      ((= 1 (length named)) (second (first named)))
                      (t nil)))
         (found (find topic named :key #'second :test #'equal)))
    (if found
        (setf (third found) function)
        (push (list name topic function) *tests*))
    name))

(defun check-names ()
  "Two tests can't share a name: one would be taken for the other in the
record of ROMs. It can happen when a test is moved to another file and only
that file is loaded again."
  (loop for (test . more) on *tests*
        for other = (find (first test) more :key #'first :test #'string=)
        do (when other
             (error "There are two tests called ~S, among those of ~A and of ~
                     ~A. If one was moved, load the tests again: ~
                     (asdf:load-system \"chip8/lisp/tests\" :force t)."
                    (first test) (second other) (second test)))))

(defmacro define-test (name &body body)
  "A test called NAME. BODY gives back whether it passed and, if it didn't,
what to say. An error in it is a failure."
  `(add-test ,name (lambda () ,@body)))

(defmacro define-checks (name &body body)
  "Several checks under the heading NAME: BODY reports each with CHECK."
  `(add-test ,name (lambda () ,@body :reported)))

(defmacro check (name form)
  "One of the checks of a DEFINE-CHECKS: FORM is true if it passed."
  `(handler-case (report ,name ,form)
     (error (condition) (report ,name nil (princ-to-string condition)))))

(defun run-test (test)
  (destructuring-bind (name topic function) test
    (declare (ignore topic))
    (let ((*test* name))
      (handler-case
          (multiple-value-bind (ok detail) (funcall function)
            (unless (eq ok :reported) (report name ok detail)))
        (error (condition) (report name nil (princ-to-string condition)))))))

;;; --- The ROMs as they were recorded -------------------------------------

(defvar *roms* '() "What was compiled in this run: (name hex).")

(defun roms-path ()
  (asdf:system-relative-pathname "chip8" "tests/lisp/roms.sexp"))

(defun hex (bytes)
  "BYTES written as two hex digits each."
  (with-output-to-string (stream)
    (loop for byte across bytes do (format stream "~(~2,'0X~)" byte))))

(defun note-bytes (name bytes)
  "Remember that the program called NAME compiled to BYTES. A name is for
one program in a run."
  (when (assoc name *roms* :test #'string=)
    (error "Two programs were compiled under the name ~S. A test that ~
            compiles more than one has to name each, with NOTE-BYTES." name))
  (push (list name (hex bytes)) *roms*))

(defun note-rom (compiled)
  "Remember what the running test compiled."
  (when *test*
    (note-bytes *test* (xo-lisp:compiled-bytes compiled))))

(defun recorded-roms ()
  "What the file holds. It is an error if there is none, or it can't be
read: that is not the same as a program having changed."
  (handler-case
      (with-open-file (stream (roms-path))
        ;; It is read as what it is, a list of strings, and nothing in it runs.
        (let ((recorded (with-standard-io-syntax
                          (let ((*read-eval* nil))
                            (prog1 (read stream)
                              (unless (eq stream (read stream nil stream))
                                (error "there is more in it than one list")))))))
          (unless (and (listp recorded)
                       ;; a list that comes to an end
                       (ignore-errors (list-length recorded))
                       (every (lambda (entry)
                                (typep entry '(cons string (cons string null))))
                              recorded))
            (error "it is not a list of names and bytes"))
          (loop for (entry . more) on recorded
                do (when (assoc (first entry) more :test #'string=)
                     (error "~S is in it twice" (first entry))))
          recorded))
    (error (condition)
      (error "~A can't be read: ~A~%(xo-lisp/tests:record-roms) writes it again."
             (roms-path) condition))))

(defun check-roms ()
  "Compare what this run compiled with what was recorded."
  (handler-case (compare-roms (recorded-roms))
    (error (condition)
      (report "every program compiles to the bytes that were recorded"
              nil (princ-to-string condition)))))

(defun compare-roms (recorded)
  (let* (
         (changed (loop for (name hex) in *roms*
                        for was = (assoc name recorded :test #'string=)
                        unless (equal (second was) hex)
                          collect (if was
                                      (format nil "~A: ~D bytes, and it was ~D~@[, ~
                                                   the same until byte ~D~]"
                                              name (floor (length hex) 2)
                                              (floor (length (second was)) 2)
                                              (let ((at (mismatch hex (second was))))
                                                (and at (floor at 2))))
                                      (format nil "~A: not recorded" name))))
         (gone (loop for (name) in recorded
                     unless (assoc name *roms* :test #'string=)
                       collect (format nil "~A: recorded, and no test compiles it" name)))
         (changed (append changed gone)))
    (report "every program compiles to the bytes that were recorded"
            (null changed)
            (format nil "~D differ~:[~;s~]. If that was meant, ~
                         (xo-lisp/tests:record-roms).~{~%       ~A~}"
                    (length changed) (= 1 (length changed))
                    (subseq changed 0 (min 12 (length changed)))))))

(defun run-all ()
  (check-names)
  (setf *failures* 0 *checks* 0 *roms* '())
  ;; The tests of the editor begin a program, which is not to be the end of
  ;; one being written in this Lisp.
  (let ((xo-lisp::*editing* xo-lisp::*editing*)
        (xo-lisp::*reported* xo-lisp::*reported*))
    (mapc #'run-test (reverse *tests*))))

(defmacro with-run (&body body)
  "BODY is a run of the tests, with counts and compiled programs of its own:
another run going on in this Lisp doesn't change them."
  `(let ((*failures* 0) (*checks* 0) (*roms* '()))
     ,@body))

(defun run-tests ()
  (with-run
    (run-all)
    (check-roms)
    (format t "~D checks of XO-Lisp, ~D failed.~%" *checks* *failures*)
    (when (plusp *failures*)
      (error "~D test~:P of XO-Lisp failed." *failures*))))

(defun record-roms ()
  "Run the tests, and write down what every program compiled to."
  ;; Every file of tests has to be here, or what the missing ones compile
  ;; would be taken for gone; and nothing else, such as a test evaluated
  ;; and never saved, or one of a file that is no more. So the tests are
  ;; all loaded again, into none.
  (with-run
    ;; Into a list of this call's own, put in place once it is whole, so
    ;; that a run meanwhile, or a file that fails to load, sees the old.
    (setf *tests* (let ((*tests* '()))
                    (asdf:load-system "chip8/lisp/tests" :force t)
                    *tests*))
    (let ((*standard-output* (make-broadcast-stream)))
      (run-all))
    (when (plusp *failures*)
      (error "~D test~:P failed, so nothing was recorded. Run the tests to see ~
              which." *failures*))
    ;; It is written beside the record and put in its place whole, so that
    ;; a run that is stopped, or read meanwhile, never leaves half of one.
    ;; Its name is this call's own, so that two at once don't share it.
    (let ((beside (make-pathname
                   :name (format nil "roms-~36R"
                                 (random (expt 36 8) (make-random-state t)))
                   :type "new" :defaults (roms-path))))
      (with-open-file (stream beside :direction :output :if-exists :supersede)
        (with-standard-io-syntax
          (format stream ";;;; What each test's program compiles to: (test bytes), the bytes in hex. Written by~%~
                          ;;;; (xo-lisp/tests:record-roms), and read by the tests.~%(")
          (format stream "~{~S~^~% ~}" (sort (copy-list *roms*) #'string< :key #'first))
          (format stream ")~%")))
      (rename-file beside (roms-path)))
    (format t "~D programs recorded.~%" (length *roms*))))

;;; --- Running a program --------------------------------------------------

(defparameter *most-instructions* 2000000
  "A program that runs longer than this has gone wrong.")

(define-condition stopped (error) ()
  (:documentation "The program stopped itself, as the language says it does."))

(define-condition out-of-memory (stopped) ()
  (:report "The program ran out of memory."))

(define-condition index-outside-array (stopped)
  ((index :initarg :index :reader stopped-index))
  (:report (lambda (condition stream)
             (format stream "The program stopped at an index outside its array: ~D."
                     (stopped-index condition)))))

(define-condition divided-by-nought (stopped)
  ((dividend :initarg :dividend :reader stopped-dividend))
  (:report (lambda (condition stream)
             (format stream "The program stopped at a division of ~D by nought."
                     (stopped-dividend condition)))))

(define-condition nothing-there (stopped) ()
  (:report "The program stopped at the first of an empty list, where a number was wanted or one was to be written."))
(define-condition nil-as-number (stopped) ()
  (:report "The program stopped at NIL, where a number was used."))
(define-condition no-structure (stopped) ()
  (:report "The program stopped at NIL, where a field of a structure was read or written."))
(define-condition number-too-big (stopped) ()
  (:report "The program stopped at a number that its type does not hold."))

(defun signal-stopped (machine)
  "Signal why the program in MACHINE stopped itself: see %STOP."
  (let ((v (chip8:machine-v machine)))
    (case (aref v 11)
      (1 (error 'out-of-memory))
      (2 (error 'index-outside-array
                :index (+ (* 256 (aref v 13)) (aref v 14))))
      (3 (error 'divided-by-nought
                :dividend (+ (* 256 (aref v 13)) (aref v 14))))
      (5 (error 'nothing-there))
      (6 (error 'nil-as-number))
      (7 (error 'no-structure))
      (4 (error 'number-too-big))
      (t (error "The program stopped, and VB doesn't say why: ~D." (aref v 11))))))

(defun label-address (compiled name)
  (cdr (assoc name (xo-lisp:compiled-labels compiled) :test #'string-equal)))

(defun variable-address (compiled name)
  "Where the program keeps the global variable called NAME."
  (cdr (assoc name (xo-lisp:compiled-variables compiled)
              :key #'symbol-name :test #'string=)))

(defun heap-used (compiled machine)
  "How many bytes of the heap have been taken from the pointer that moves
up, or 0 if the program has no heap."
  (let ((top (label-address compiled "%HEAP-TOP"))
        (memory (chip8:machine-memory machine)))
    (if top
        (- (+ (* 256 (aref memory top)) (aref memory (+ top 1)))
           (label-address compiled "%HEAP-START"))
        0)))

(defun compile-test (forms &key (main "MAIN"))
  "Compile FORMS as the running test's program, which a test does once."
  (let ((compiled (xo-lisp:compile-program forms :main main)))
    (note-rom compiled)
    compiled))

(defun result-of (compiled machine)
  "What the program left in V0, or V0 and V1, as a number of its type."
  (let* ((v (chip8:machine-v machine))
         (byte (aref v 0))
         (word (+ (* 256 (aref v 0)) (aref v 1))))
    (case (xo-lisp:compiled-result compiled)
      ((:u8 :boolean) byte)
      (:s8 (if (> byte 127) (- byte 256) byte))
      (:s16 (if (> word 32767) (- word 65536) word))
      (:void nil)
      (t (if (and (consp (xo-lisp:compiled-result compiled))
                  (eq :maybe (first (xo-lisp:compiled-result compiled))))
             ;; A number or NIL: the byte that says which, then the number.
             (and (plusp byte)
                  (let ((number (aref v 1)))
                    (if (and (eq :s8 (second (xo-lisp:compiled-result compiled)))
                             (> number 127))
                        (- number 256)
                        number)))
             word)))))

(defun run-program (forms &key keys (main "MAIN"))
  "Compile FORMS and run them until the program ends. Gives back what MAIN
returned, the machine, and what the program compiled to."
  (let* ((compiled (compile-test forms :main main))
         (machine (chip8:make-machine :platform :xo-chip))
         (halted (label-address compiled "%HALTED")))
    (chip8:load-rom machine (xo-lisp:compiled-bytes compiled))
    (dolist (key keys) (chip8:set-key machine key t))
    (loop for count from 1 to *most-instructions*
          until (chip8:machine-fault machine)
          do (chip8:step-machine machine)
             ;; The timers count down as they would at 1800 instructions a
             ;; second.
             (when (zerop (mod count 30)) (chip8:tick-timers machine))
             (when (eql halted (chip8:machine-pc machine))
               (signal-stopped machine)))
    (let ((fault (chip8:machine-fault machine)))
      (cond ((null fault) (error "The program was still running after ~D instructions."
                                 *most-instructions*))
            ((not (search "The program ended" fault))
             (error "The machine stopped: ~A" fault))))
    (values (result-of compiled machine) machine compiled)))

(defun as-program (program)
  "PROGRAM is either a list of definitions, or one form to be MAIN's body."
  (if (and (consp program) (consp (first program))
           (xo-lisp::definer (first (first program))))
      program
      `((defun main () ,program))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun chain-of-calls (count)
    "A program of COUNT functions, each calling the one before, and a MAIN
that calls the last. MAIN's call is its last thing, and so a jump: the
start of the program calls MAIN, and each function but the first calls the
one before, which keeps COUNT return addresses at the deepest. It gives
COUNT."
    `((defun f1 () 1)
      ,@(loop for i from 2 to count
              collect `(defun ,(intern (format nil "F~D" i) '#:xo-lisp/tests) ()
                         (+ 1 (,(intern (format nil "F~D" (- i 1)) '#:xo-lisp/tests)))))
      (defun main () (,(intern (format nil "F~D" count) '#:xo-lisp/tests))))))

;;; --- The tables ---------------------------------------------------------

(defmacro define-run-tests (&body tests)
  "Each of TESTS is (name program expected . options): the program is
compiled and run, and what MAIN returns is compared with EXPECTED. PROGRAM
is one form, or a list of definitions with a MAIN among them. OPTIONS are
RUN-PROGRAM's, as :keys."
  `(progn
     ,@(loop for (name program expected . options) in tests
             collect `(define-test ,name
                        (let ((value (run-program (as-program ',program) ,@options))
                              (expected ,expected))
                          (values (eql value expected)
                                  (format nil "It gave ~S, and ~S was expected."
                                          value expected)))))))

(defmacro define-heap-tests (&body tests)
  "Each of TESTS is (name program expected bytes): as DEFINE-RUN-TESTS, and
then the heap must have grown to BYTES and no more, which shows that what
was freed was used again."
  `(progn
     ,@(loop for (name program expected bytes) in tests
             collect `(define-test ,name
                        (multiple-value-bind (value machine compiled)
                            (run-program (as-program ',program))
                          (let ((used (heap-used compiled machine)))
                            (values (and (eql value ,expected) (eql used ,bytes))
                                    (format nil "It gave ~S and took ~D bytes of heap; ~
                                                 ~S and ~D were expected."
                                            value used ,expected ,bytes))))))))

(defmacro define-leak-tests (&body tests)
  "Each of TESTS is (name program expected), and PROGRAM does something
ROUNDS times, by that name. It is run doing it twice and doing it a
thousand times: it has to give EXPECTED, in which ROUNDS is the thousand,
and the heap has to have grown no further for the thousand than for the
two. A leak of a byte a round shows, which a count of rounds that the
heap happens to hold would not. Only the longer program is recorded."
  `(progn
     ,@(loop for (name program expected) in tests
             collect `(define-test ,name
                        (flet ((run (rounds)
                                 (multiple-value-bind (value machine compiled)
                                     (run-program (subst rounds 'rounds
                                                         (as-program ',program)))
                                   (values (heap-used compiled machine) value))))
                          (let ((few (let ((*test* nil)) (run 2))))
                            (multiple-value-bind (many value) (run 1000)
                              (let ((expected (let ((rounds 1000))
                                                (declare (ignorable rounds))
                                                ,expected)))
                                (values (and (eql value expected) (eql few many))
                                        (format nil "It gave ~S, and ~S was expected. It took ~
                                                     ~D bytes of heap for 2 rounds and ~D ~
                                                     for 1000."
                                                value expected few many))))))))))

(defun lit (rows)
  "How many pixels of ROWS are lit."
  (loop for row in rows sum (count #\. row :test #'char/=)))

(defmacro define-screen-tests (&body tests)
  "Each of TESTS is (name program row ...): the program is run, and the top
left of the screen must show the rows, with nothing lit anywhere else. A row
is drawn as the machine's SCREEN-ROWS draws it: . # o and @."
  `(progn
     ,@(loop for (name program . rows) in tests
             collect `(define-test ,name
                        (let* ((machine (nth-value 1 (run-program (as-program ',program))))
                               (screen (chip8:screen-rows machine))
                               (rows ',rows))
                          (values (and (loop for row in rows
                                             for shown in screen
                                             always (string= row shown :end2 (length row)))
                                       (= (lit rows) (lit screen)))
                                  (format nil "The screen shows~%~{       ~A~%~}"
                                          (mapcar (lambda (row) (subseq row 0 24))
                                                  (subseq screen 0 (+ 2 (length rows)))))))))))

(defun refused (forms class &key about says (main "MAIN"))
  "Whether compiling FORMS is refused with a condition of CLASS, one that is
about ABOUT if that is given, and whose message has SAYS in it if that is.
Gives back also what to say if not."
  (handler-case
      (progn (xo-lisp:compile-program forms :main main)
             (values nil "It was compiled."))
    (xo-lisp:xo-lisp-error (condition)
      (values (and (typep condition class)
                   (or (null about)
                       (string= (princ-to-string about)
                                (princ-to-string (xo-lisp:refusal-about condition))))
                   (or (null says)
                       (search says (xo-lisp:refusal-message condition)))
                   t)
              (format nil "It was refused with ~S: ~A" (type-of condition) condition)))))

(defmacro define-refusal-tests (&body tests)
  "Each of TESTS is (name program class [about [says]]): the program must be
refused with a condition of CLASS; if ABOUT is given, one that is about
that; and if SAYS is, one whose message has that in it."
  `(progn
     ,@(loop for (name program class about says) in tests
             collect `(define-test ,name
                        (refused (as-program ',program) ',class
                                 :about ',about :says ,says)))))

;;; --- The catalogue of what the checkers accept and refuse ---------------
;;;
;;; Each entry is one situation, as a small program, with what becomes of
;;; it and why. What an entry says Common Lisp does is not taken on trust:
;;; the program is run here too, as Common Lisp, and must do it.

(defvar *catalog* '()
  "The entries, last first: (section name program keys).")

(defun as-common-lisp (forms)
  "What MAIN gives when FORMS are run as Common Lisp, in a package of
their own so that nothing here is defined again. If that signals an error
it is (:signals text); if it has not ended in two seconds, (:never-ends);
if it runs out of room, (:exhausted). MOVE gives its argument, and what is
declared of owning is passed over."
  (let ((package (make-package (gensym "CATALOG") :use '(#:cl)))
        (ours (list (find-package '#:xo-lisp/tests) (find-package '#:xo-lisp))))
    (unwind-protect
         (labels ((name (symbol)
                    (if (member (symbol-package symbol) ours)
                        (intern (symbol-name symbol) package)
                        symbol))
                  (data (thing)
                    ;; What is quoted is only given its names.
                    (cond ((consp thing) (cons (data (car thing)) (data (cdr thing))))
                          ((symbolp thing) (name thing))
                          (t thing)))
                  (copy (thing)
                    (cond ((symbolp thing) (name thing))
                          ((atom thing) thing)
                          ((eq (car thing) 'quote) (data thing))
                          ((and (eq (car thing) 'declare) (listp (cdr thing))
                                (null (cdr (last thing))))
                           (cons 'declare
                                 (mapcar #'data
                                         (remove-if (lambda (each)
                                                      (and (consp each)
                                                           (member (car each)
                                                                   '(owned mutable))))
                                                    (cdr thing)))))
                          (t (cons (copy (car thing))
                                   (loop for rest = (cdr thing) then (cdr rest)
                                         while (consp rest)
                                         collect (copy (car rest)) into copied
                                         finally (return (append copied
                                                                 (copy rest)))))))))
           (let ((form `(progn
                          (defmacro ,(intern "MOVE" package) (thing) thing)
                          ,@(mapcar #'copy forms)
                          (,(intern "MAIN" package))))
                 (*package* package)
                 (*error-output* (make-broadcast-stream))
                 (*standard-output* (make-broadcast-stream))
                 (*trace-output* (make-broadcast-stream)))
             (handler-case
                 (handler-bind ((warning #'muffle-warning))
                   (#+sbcl sb-ext:with-timeout #+sbcl 2 #-sbcl progn
                    (eval form)))
               (error (condition) (list :signals (princ-to-string condition)))
               #+sbcl (sb-ext:timeout () (list :never-ends))
               (storage-condition () (list :exhausted))
               ;; What is serious and no error is told as an error is.
               (serious-condition (condition)
                 (list :signals (princ-to-string condition))))))
      (delete-package package))))

(defparameter *catalog-keys*
  '(:gives :stops :lisp-gives :lisp-signals :refused :about :says
    :unsafe :wrong :differs :decided :right :lifts)
  "The keys an entry of the catalogue can have.")

(defun catalogued (forms &key (gives nil gives-p) stops refused about says
                              (right nil right-p)
                              (lisp-gives nil lisp-gives-p) lisp-signals
                              wrong
                         &allow-other-keys)
  "Whether FORMS come to what their entry says: see DEFINE-CATALOG."
  (let ((theirs (as-common-lisp forms)))
    (flet ((lisp-must (ok &rest saying)
             (unless ok
               (return-from catalogued
                 (values nil (format nil "~?, and it ~A."
                                     (first saying) (rest saying)
                                     (cond ((atom theirs) (format nil "gives ~S" theirs))
                                           ((eq :signals (first theirs))
                                            (format nil "signals: ~A" (second theirs)))
                                           ((eq :never-ends (first theirs))
                                            "has not ended in two seconds")
                                           (t "runs out of room"))))))))
      (when (and (consp theirs) (member (first theirs) '(:never-ends :exhausted)))
        (lisp-must nil "The entry is to be run as Common Lisp"))
      (let ((signals-p (and (consp theirs) (eq :signals (first theirs)))))
        (cond ((or lisp-signals wrong)
               (lisp-must signals-p "The entry says Common Lisp signals an error"))
              (lisp-gives-p
               (lisp-must (eql theirs lisp-gives)
                          "The entry says Common Lisp gives ~S" lisp-gives))
              (right-p
               (lisp-must (eql theirs right)
                          "The entry says Common Lisp gives ~S" right))
              (gives-p
               (lisp-must (eql theirs gives)
                          "The entry says Common Lisp gives ~S" gives)))))
    (cond (refused (refused forms refused :about about :says says))
          (stops
           (handler-case (let ((value (run-program forms)))
                           (values nil (format nil "It gave ~S, and was to stop." value)))
             ((or nothing-there nil-as-number no-structure) () t)
             (stopped (condition)
               (values nil (format nil "It was to stop at the first of an empty ~
                                        list, or at NIL used as a number or ~
                                        as a structure, and ~
                                        stopped otherwise: ~A" condition)))))
          (gives-p
           (let ((value (run-program forms)))
             (values (eql value gives)
                     (format nil "It gave ~S, and ~S was expected." value gives))))
          (t (values nil "The entry says neither :GIVES nor :REFUSED.")))))

(defmacro define-catalog (section &body entries)
  "Each of ENTRIES is (name program . keys), a situation of SECTION.
PROGRAM is as for DEFINE-RUN-TESTS. The keys say what becomes of it:

  :gives VALUE       it is accepted, and gives VALUE, as Common Lisp does.
  :stops WHY         it is accepted, and stops itself as it runs. With
                     :lisp-signals T that is right; with :lisp-gives V it
                     stops where Common Lisp goes on, and :lifts says
                     what would have it go on too.
    :lisp-gives V    but Common Lisp gives V, or
    :lisp-signals T  but Common Lisp signals an error: a mistake of the
                     compiler's, kept here until it is put right, when
                     the entry fails and is written again.
  :refused CLASS     it is refused with a condition of CLASS; :about and
                     :says as for DEFINE-REFUSAL-TESTS. Then one of
    :unsafe WHY      it has to be: run, it would read or free what is gone.
    :differs WHY     it has to be: run, it would give another answer than
                     Common Lisp, which gives :lisp-gives.
    :wrong WHY       it is wrong in Common Lisp too, which signals.
    :decided WHY     it is refused by a rule of the language, and not for
                     what would go wrong: Common Lisp gives :lisp-gives.
    :right VALUE     it need not be: nothing would go wrong, and Common
                     Lisp gives VALUE. :lifts says what would accept it.

Where Common Lisp is said to signal, it has to signal an error: a program
that never ends there, or runs out of room, fails its entry.

Whatever an entry says of Common Lisp, the program is run as Common Lisp
to see that it is so."
  `(progn
     ,@(loop for (name program . keys) in entries
             do (loop for key in keys by #'cddr
                      do (unless (member key *catalog-keys*)
                           (error "~S is no key of an entry: ~S." key name)))
                (let ((reasons (loop for key in '(:unsafe :wrong :differs :decided :right)
                                     when (member key keys) collect key)))
                  (unless (and (evenp (length keys))
                               (loop for (key . more) on keys by #'cddr
                                     never (loop for other in (rest more) by #'cddr
                                                 thereis (eq key other)))
                               ;; A reason is said, and is not NIL.
                               (every (lambda (key)
                                        (or (eq key :right) (getf keys key)))
                                      reasons)
                               ;; Only what is wrong is put right, and
                               ;; only what is refused need not be.
                               (or (not (member :lifts keys))
                                   (member :right keys)
                                   (member :lisp-gives keys)
                                   (getf keys :lisp-signals))
                               (if (member :refused keys)
                                   (and (not (member :gives keys))
                                        (= 1 (length reasons))
                                        (or (not (intersection reasons '(:differs :decided)))
                                            (member :lisp-gives keys)))
                                   (and (or (member :gives keys)
                                            (and (getf keys :stops)
                                                 ;; What Common Lisp does
                                                 ;; there has to be said.
                                                 (or (member :lisp-gives keys)
                                                     (getf keys :lisp-signals))))
                                        (not (and (member :gives keys) (member :stops keys)))
                                        (null reasons)))
                               (= 1 (count name entries :key #'first :test #'string=)))
                    (error "The entry ~S is not written as an entry is: it ~
                            says what it gives, or that it is refused and ~
                            the one reason why, each key once, and no ~
                            other entry here has its name." name)))
             collect `(progn
                        (setf *catalog*
                              (cons (list ,section ,name ',program ',keys)
                                    (remove-if (lambda (entry)
                                                 (and (string= ,section (first entry))
                                                      (string= ,name (second entry))))
                                               *catalog*)))
                        (define-test ,(format nil "~A: ~A" section name)
                          (catalogued (as-program ',program)
                                      ,@(loop for (key value) on keys by #'cddr
                                              append (list key `',value))))))))

(defun catalog (&optional (stream *standard-output*))
  "Print the catalogue: each section, and under it its entries by what
becomes of them."
  (let ((sections '()))
    (dolist (entry (reverse *catalog*))
      (pushnew (first entry) sections :test #'string=))
    (dolist (section (reverse sections))
      (format stream "~&~%## ~A~%" section)
      (loop for (title . test)
              in (list (cons "Accepted"
                             (lambda (keys)
                               (and (member :gives keys)
                                    (not (member :lisp-gives keys))
                                    (not (getf keys :lisp-signals)))))
                       (cons "Accepted, and stops as it runs, as Common Lisp signals"
                             (lambda (keys)
                               (and (getf keys :stops) (getf keys :lisp-signals))))
                       (cons "Accepted, and stops where Common Lisp goes on"
                             (lambda (keys)
                               (and (getf keys :stops) (member :lisp-gives keys))))
                       (cons "Accepted, and wrong: to be put right"
                             (lambda (keys)
                               (and (member :gives keys)
                                    (or (member :lisp-gives keys)
                                        (getf keys :lisp-signals)))))
                       (cons "Refused, and has to be"
                             (lambda (keys)
                               (or (getf keys :unsafe) (getf keys :wrong)
                                   (getf keys :differs))))
                       (cons "Refused by a rule of the language"
                             (lambda (keys) (getf keys :decided)))
                       (cons "Refused, and need not be"
                             (lambda (keys) (member :right keys))))
            for entries = (remove-if-not
                           (lambda (entry)
                             (and (string= section (first entry))
                                  (funcall test (fourth entry))))
                           (reverse *catalog*))
            do (when entries
                 (format stream "~%**~A**~%~%" title)
                 (loop for (nil name nil keys) in entries
                       do (format stream "- ~A~@[: ~A~]~@[ (what would ~A: ~A)~]~%"
                                  name
                                  (or (getf keys :unsafe) (getf keys :wrong)
                                      (getf keys :differs) (getf keys :decided)
                                      (getf keys :stops))
                                  (and (getf keys :lifts)
                                       (if (member :gives keys)
                                           "put it right"
                                           "lift it"))
                                  (getf keys :lifts))))))
    (values)))
