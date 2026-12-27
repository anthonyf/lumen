;;;; Programs that are damaged, to find what stops the compiler.
;;;;
;;;; A program that is not written as the language has it is refused, with
;;;; a condition that says what is wrong and where. It is never left to
;;;; stop the compiler with an error of Lisp's own, which says nothing a
;;;; person writing XO-Lisp can use. A test of each form that could be
;;;; written wrongly would be without end, so this makes them: it takes a
;;;; program that is right and changes it in one place, in each way of
;;;; DAMAGES, at each place in turn. What comes of compiling each has to be
;;;; a ROM or a refusal.
;;;;
;;;; The tests damage one program that uses most of the language, at every
;;;; place. Every program that the tests compile can be damaged the same
;;;; way, which is slow, and is run when wanted:
;;;;
;;;;   (xo-lisp/tests:damage)            ; one change in 40 of each program
;;;;   (xo-lisp/tests:damage :every 1)   ; every change
(in-package #:xo-lisp/tests)

(tests-of "damage")

(defparameter *damages*
  '((:rest 3) (:rest x)
    (:item 3) (:item nil) (:item :k) (:item x) (:item "s") (:item #\a) (:item 1.5)
    (:item (1 . 2)) (:item (x)) (:item ((x))) (:item -1) (:item 70000) (:item t)
    (:item &optional) (:item &key) (:item &rest) (:item quote) (:item function)
    (:item declare) (:item lambda) (:item setf) (:item otherwise)
    (:drop) (:twice) (:wrap) (:splice))
  "The ways a form is changed at one place: what is left of the list after
the place becomes an atom, the item there becomes something else, is
dropped, is written twice, is put in a list of its own, or has its own
items put in its place.")

(defun small-p (tree limit)
  "Whether TREE has at most LIMIT conses, and so goes round nowhere either."
  (let ((count 0))
    (labels ((walk (node)
               (loop while (consp node)
                     do (when (> (incf count) limit) (return-from small-p nil))
                        (walk (car node))
                        (setf node (cdr node)))))
      (walk tree))
    t))

(defun places (tree)
  "The way to every cons of TREE: a list of how far along each list to go,
outermost first."
  (let ((ways '()))
    (labels ((walk (node way)
               (loop for cell on node
                     for i from 0
                     while (consp cell)
                     do (push (reverse (cons i way)) ways)
                        (when (consp (car cell)) (walk (car cell) (cons i way))))))
      (walk tree '()))
    (nreverse ways)))

(defun damaged (tree way damage)
  "A copy of TREE changed at WAY as DAMAGE says, or :SAME if that changes
nothing or can't be done there."
  (let* ((copy (copy-tree tree)) (node copy))
    (loop for (i . more) on way
          for cell = (nthcdr i node)
          do (if more
                 (setf node (car cell))
                 (ecase (first damage)
                   (:item (when (equal (car cell) (second damage))
                            (return-from damaged :same))
                    (setf (car cell) (second damage)))
                   (:rest (setf (cdr cell) (second damage)))
                   (:drop (if (zerop i)
                              (return-from damaged :same)
                              (setf (cdr (nthcdr (1- i) node)) (cdr cell))))
                   (:twice (setf (cdr cell) (cons (copy-tree (car cell)) (cdr cell))))
                   (:wrap (setf (car cell) (list (car cell))))
                   (:splice (if (and (consp (car cell))
                                     (handler-case (list-length (car cell))
                                       (error () nil)))
                                (let ((inner (copy-tree (car cell))))
                                  (setf (car cell) (car inner)
                                        (cdr cell) (append (cdr inner) (cdr cell))))
                                (return-from damaged :same))))))
    copy))

(defun stops-compiler (forms)
  "NIL if compiling FORMS gives a ROM or a refusal, and otherwise what it
did: the error of Lisp's own, or that it went on too long."
  (flet ((compile-them ()
           (let ((*error-output* (make-broadcast-stream)))
             (handler-case (progn (xo-lisp:compile-program forms) nil)
               (xo-lisp:xo-lisp-error () nil)
               ;; Running out of stack is no error, and stops it as much.
               (serious-condition (condition)
                 (format nil "~A: ~A" (type-of condition)
                         (remove #\Newline (princ-to-string condition))))))))
    #+sbcl (handler-case (sb-ext:with-timeout 30 (compile-them))
             (sb-ext:timeout () "It was still compiling after 30 seconds."))
    #-sbcl (compile-them)))

(defvar *damaging* nil "True while programs that were damaged are compiled.")

(defun damage-program (forms &key (every 1) (offset 0))
  "Compile FORMS changed in one place, for one change in EVERY of all there
are. Gives back those that stopped the compiler, each (what-it-did way
damage), and how many were tried."
  (let ((stopped '()) (tried 0) (count offset) (*damaging* t))
    (dolist (way (places forms))
      (dolist (damage *damages*)
        (when (zerop (mod (incf count) every))
          ;; No file reads as a list of forms that doesn't end.
          (let ((changed (if (and (null (rest way)) (eq (first damage) :rest))
                             :same
                             (damaged forms way damage))))
            (unless (eq changed :same)
              (incf tried)
              (let ((did (stops-compiler changed)))
                (when did (push (list did way damage) stopped))))))))
    (values (nreverse stopped) tried)))

(defun programs-of-tests ()
  "Every program that the tests compile, each once."
  (let ((programs '())
        (seen (make-hash-table :test #'equal))
        (compile-program (symbol-function 'xo-lisp:compile-program)))
    (unwind-protect
         (progn
           (setf (symbol-function 'xo-lisp:compile-program)
                 (lambda (forms &rest more)
                   ;; Those that a test damaged are not right to begin with.
                   (when (and (not *damaging*) (small-p forms 400))
                     (let ((key (prin1-to-string forms)))
                       (unless (gethash key seen)
                         (setf (gethash key seen) t)
                         (push forms programs))))
                   (apply compile-program forms more)))
           (let ((*standard-output* (make-broadcast-stream)))
             (handler-case (run-tests) (error () nil))))
      (setf (symbol-function 'xo-lisp:compile-program) compile-program))
    (nreverse programs)))

(defun damage (&key (every 40))
  "Damage every program that the tests compile, one change in EVERY, and
say what stopped the compiler. True if nothing did."
  (let ((programs (programs-of-tests)) (all '()) (tried 0) (offset 0))
    (dolist (forms programs)
      (multiple-value-bind (stopped count)
          (damage-program forms :every every :offset (incf offset 7))
        (incf tried count)
        (dolist (each stopped) (push (cons forms each) all))))
    (format t "~D programs, ~D changes, ~D stopped the compiler.~%"
            (length programs) tried (length all))
    (let ((*print-pretty* nil) (*print-length* 12) (*print-level* 5))
      (loop for (forms did way damage) in (reverse all)
            repeat 20
            do (format t "  ~A~%    ~S at ~S of ~S~%" did damage way
                       (nth (first way) forms))))
    (null all)))

(defparameter *much-of-the-language*
  '((defconstant size 4)
    (deftype small () '(unsigned-byte 8))
    (defvar *total* 0)
    (defparameter *list* nil)
    (declaim (type (unsigned-byte 16) *total*))
    (defstruct point (x 0 :type (unsigned-byte 8)) (y 0 :type (unsigned-byte 8)))
    (defsprite dot "#......." ".#......")
    (defmacro twice (form) `(progn ,form ,form))
    (declaim (inline add))
    (defun add (a b) (declare (type small a b)) (+ a b))
    (defun (setf top) (value p) (declare (mutable p)) (setf (point-x p) value))
    (defun opt (a &optional (b 2) &key (c 3) d) (declare (ignore d)) (+ a b c))
    (defun walk (xs f)
      (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
      (let ((sum 0)) (dolist (x xs sum) (setq sum (+ sum (funcall f x))))))
    (defun pick (k) (case k (1 10) ((2 3) 20) (otherwise 30)))
    (defun maybe (k) (when (> k 2) k))
    (defun main ()
      (let* ((p (make-point :x 1 :y 2))
             (a (make-array 4 :initial-element 0))
             (xs (list 1 2 3))
             (ys '(4 5))
             (n (let ((m (maybe 3))) (if m m 0))))
        (declare (type (unsigned-byte 8) n))
        (twice (incf *total*))
        (setf (top p) 5)
        (setf (aref a 1) (add 1 2))
        (dotimes (i 4) (incf (aref a i) i))
        (do ((i 0 (+ i 1)) (j 3 (- j 1))) ((= i 3)) (setq *total* (+ *total* j)))
        (tagbody top (when (< n 5) (incf n) (go top)))
        (block out (loop (when (> n 3) (return-from out nil)) (incf n)))
        (push 4 xs)
        (draw dot 1 2)
        (cond ((= n 1) 1)
              ((and (> n 2) (or (< n 9) (not (= n 4))))
               (+ (walk xs (lambda (x) (+ x 1))) (opt 1) (opt 1 2 :c 4)
                  (pick n) (point-x p) (aref a 2) (floor n 2) (mod n 3)
                  (funcall #'add 1 2) (prog1 n (setq n 0)) (logand n 7) (ash n 1)
                  (if (null xs) 0 (car (cdr xs))) (length ys) (random 4)
                  (coerce (coerce n '(unsigned-byte 16)) '(unsigned-byte 8))))
              (t 0)))))
  "A program that is right, and uses much of the language, to damage.")

(define-test "the program that is damaged is right as it stands"
  (handler-case (progn (xo-lisp:compile-program *much-of-the-language*) t)
    (xo-lisp:xo-lisp-error (condition) (values nil (princ-to-string condition)))))

(define-test "a program damaged in any one place is compiled or refused"
  (multiple-value-bind (stopped tried) (damage-program *much-of-the-language*)
    (values (and (null stopped) (> tried 5000))
            (let ((*print-pretty* nil))
              (format nil "~D changes, of which ~D stopped the compiler~{; ~S~}"
                      tried (length stopped)
                      (loop for each in stopped repeat 3 collect each))))))
