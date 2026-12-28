;;;; A program as text, as an editor holds it: read with where each list of
;;;; it is, so that what is refused can be shown where it was written.
;;;;
;;;;     (check-text "(defun main () (frob 1))")
;;;;
;;;; gives back the problems, each with a message and the lines and columns
;;;; it is at, and the COMPILED if there were none.
(in-package #:xo-lisp)

(defstruct problem
  "Something wrong with a program's text. The lines are counted from 1 and
the columns from 0, in characters; the end is the place after the last
character. They are NIL if where it is can't be told."
  message definition
  start-line start-column end-line end-column)

(defvar *spans* nil
  "list -> (start . end), where it is in the text being read, counted in
characters from 0.")

(defvar *open* '()
  "Where the lists being read were opened, the innermost first.")

(defvar *standard-open*
  (get-macro-character #\( (copy-readtable nil))
  "What Common Lisp reads a list with.")

(defun read-list-noting (stream char)
  "Read a list as Common Lisp does, and note where it is."
  (let* ((start (1- (file-position stream)))
         (list (let ((*open* (cons start *open*)))
                 (funcall *standard-open* stream char))))
    (when (and (consp list) *spans*)
      (setf (gethash list *spans*) (cons start (file-position stream))))
    list))

(defvar *noting-readtable*
  (let ((readtable (copy-readtable nil)))
    (set-macro-character #\( #'read-list-noting nil readtable)
    readtable)
  "Common Lisp's, but that it notes where each list is.")

(defun reader-words (condition)
  "What the reader said was wrong, without the stream it was reading."
  (remove #\Newline
          (or (and (typep condition 'simple-condition)
                   (ignore-errors
                    (apply #'format nil
                           (simple-condition-format-control condition)
                           (simple-condition-format-arguments condition))))
              (princ-to-string condition))))

(defun skip-blank (text at)
  "The first place at or after AT in TEXT that is not blank or in a
comment that a semicolon begins."
  (loop
    (cond ((>= at (length text)) (return at))
          ((member (char text at) '(#\Space #\Tab #\Newline #\Return #\Page))
           (incf at))
          ((char= #\; (char text at))
           (setf at (or (position #\Newline text :start at) (length text))))
          (t (return at)))))

(defun read-text (text)
  "The forms of the program in TEXT, a string, and a table of where each
list of them is. If it can't be read the forms are those before what
can't, and the third value is why: (message start . end). The fourth is
where each form that is no list is, as (form start . end)."
  (let ((*spans* (make-hash-table :test #'eq))
        (*open* '())
        (*package* (find-package '#:xo-lisp-user))
        (*read-eval* nil)
        (*readtable* *noting-readtable*)
        (forms '())
        (atoms '())
        (trouble nil))
    (with-input-from-string (stream text)
      (block reading
        (handler-bind
            (((or error storage-condition)
               (lambda (condition)
                 ;; Looked at here, before the lists being read are left:
                 ;; what ends inside one is shown at the outermost, which
                 ;; is the definition that a bracket is missing from.
                 (let* ((end-p (typep condition 'end-of-file))
                        (at (min (length text)
                                 (or (ignore-errors (file-position stream)) 0)))
                        (start (if (and end-p *open*)
                                   (first (last *open*))
                                   (max 0 (1- at)))))
                   (setf trouble
                         (list* (format nil "This can't be read: ~A"
                                        (if end-p
                                            "it ends inside a form, with a bracket left open."
                                            (reader-words condition)))
                                start
                                (if (and end-p *open*) (1+ start) (max at (1+ start))))))
                 (return-from reading))))
          (loop for before = (file-position stream)
                for form = (read stream nil stream)
                until (eq form stream)
                do (push form forms)
                   (unless (consp form)
                     ;; The reader may have taken the blank after it.
                     (let ((start (skip-blank text before))
                           (end (file-position stream)))
                       (loop while (and (> end (1+ start))
                                        (member (char text (1- end))
                                                '(#\Space #\Tab #\Newline
                                                  #\Return #\Page)))
                             do (decf end))
                       (push (list* form start end) atoms)))))))
    (values (nreverse forms) *spans* trouble (nreverse atoms))))

(defun line-starts (text)
  "Where each line of TEXT begins, as a vector."
  (coerce (cons 0 (loop for at from 0 below (length text)
                        when (char= #\Newline (char text at))
                          collect (1+ at)))
          'vector))

(defun line-and-column (at starts)
  "The line, from 1, and the column, from 0, of the character AT."
  (let ((low 0) (high (length starts)))
    ;; The last line that begins at or before it.
    (loop while (< (1+ low) high)
          do (let ((middle (floor (+ low high) 2)))
               (if (<= (aref starts middle) at)
                   (setf low middle)
                   (setf high middle))))
    (values (1+ low) (- at (aref starts low)))))

(defun name-in-span (name text start end)
  "Where NAME, a symbol, is written whole between START and END of TEXT,
as (start . end), if it is written there once: of two, which is meant
can't be told. NIL otherwise."
  (let ((word (symbol-name name))
        (found '()))
    (flet ((part-p (at)
             (and (< -1 at (length text))
                  (not (member (char text at)
                               '(#\Space #\Tab #\Newline #\Return #\Page
                                 #\( #\) #\' #\` #\, #\" #\;))))))
      (loop for at = (search word text :start2 start :end2 end :test #'char-equal)
              then (search word text :start2 (1+ at) :end2 end :test #'char-equal)
            while at
            do (when (and (not (part-p (1- at)))
                          (not (part-p (+ at (length word)))))
                 (push (cons at (+ at (length word))) found))))
    (and found (null (rest found)) (first found))))

(defun refusal-span (refusal spans atoms text)
  "Where in TEXT what REFUSAL is about was written, as (start . end): the
form itself if it is a list that was read, its name in the list around it
if it is a name written once there, that list, or the definition it is
in. A form that is no list and no part of one is one of ATOMS."
  (let* ((form (refusal-form refusal))
         (within (refusal-within refusal))
         (around (or (and (consp within) (gethash within spans))
                     (cdr (refusal-place refusal)))))
    (or (and (consp form) (gethash form spans))
        (and form (symbolp form) around
             (name-in-span form text (car around) (cdr around)))
        around
        (and (not (consp form))
             (null (refusal-definition refusal))
             (cdr (assoc form atoms))))))

(defun make-problem-at (message definition span starts)
  (if span
      (multiple-value-bind (start-line start-column)
          (line-and-column (car span) starts)
        (multiple-value-bind (end-line end-column)
            (line-and-column (cdr span) starts)
          (make-problem :message message :definition definition
                        :start-line start-line :start-column start-column
                        :end-line end-line :end-column end-column)))
      (make-problem :message message :definition definition)))

(defun check-text (text &key (main "MAIN"))
  "Compile the program in TEXT, a string. Gives back its problems, in the
order they were found, and the COMPILED if there were none. Text that
can't be read all through has that as its one problem."
  (multiple-value-bind (forms spans trouble atoms) (read-text text)
    (let ((starts (line-starts text)))
      (if trouble
          (values (list (make-problem-at (first trouble) nil (rest trouble) starts))
                  nil)
          (let ((*places* (make-hash-table :test #'eq)))
            ;; A place is where a definition is: here, no file, and where
            ;; it begins and ends in the text.
            (dolist (form forms)
              (let ((span (and (consp form) (gethash form spans))))
                (when span
                  (setf (gethash form *places*) (cons nil span)))))
            (multiple-value-bind (refusals compiled)
                ;; What stops the whole check is one more problem.
                (handler-case (check-program forms :main main)
                  (xo-lisp-error (refusal) (list refusal)))
              (values (loop for refusal in refusals
                            collect (make-problem-at
                                     (refusal-message refusal)
                                     (refusal-definition refusal)
                                     (refusal-span refusal spans atoms text)
                                     starts))
                      compiled)))))))
