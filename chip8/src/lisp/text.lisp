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
comment, of a line or of the long kind. A long comment that is not closed
is no comment: it is where this stops."
  (loop
    (cond ((>= at (length text)) (return at))
          ((member (char text at) '(#\Space #\Tab #\Newline #\Return #\Page))
           (incf at))
          ((char= #\; (char text at))
           (setf at (or (position #\Newline text :start at) (length text))))
          ((and (char= #\# (char text at))
                (< (1+ at) (length text))
                (char= #\| (char text (1+ at))))
           ;; One of these can be inside another.
           (let ((depth 0) (began at))
             (loop
               (cond ((>= (1+ at) (length text))
                      (return-from skip-blank began))
                     ((and (char= #\# (char text at)) (char= #\| (char text (1+ at))))
                      (incf depth) (incf at 2))
                     ((and (char= #\| (char text at)) (char= #\# (char text (1+ at))))
                      (decf depth) (incf at 2)
                      (when (zerop depth) (return)))
                     (t (incf at))))))
          (t (return at)))))

(defun read-text (text)
  "The forms of the program in TEXT, a string, and a table of where each
list of them is. If it can't be read the forms are those before what
can't, and the third value is why: (message start . end). The fourth is
where each form that is no list is, as (form start . end), in the order
they are written. A form that is a list the reader made of something else,
as of a quote, is in the table with the rest."
  (let ((*spans* (make-hash-table :test #'eq))
        (*open* '())
        (*package* (find-package '#:xo-lisp-user))
        (*read-eval* nil)
        (*readtable* *noting-readtable*)
        (forms '())
        (atoms '())
        (before 0)
        (trouble nil))
    (with-input-from-string (stream text)
      (block reading
        (handler-bind
            (((or error storage-condition)
               (lambda (condition)
                 ;; Looked at here, before the lists being read are left:
                 ;; what ends inside one is shown at the outermost, which
                 ;; is the definition that a bracket is missing from.
                 ;; What ends with no list open ends inside a string or a
                 ;; comment: that is shown where the form it is began.
                 (let* ((end-p (typep condition 'end-of-file))
                        (at (min (length text)
                                 (or (ignore-errors (file-position stream)) 0)))
                        (start (cond ((and end-p *open*) (first (last *open*)))
                                     (end-p (min (skip-blank text before)
                                                 (max 0 (1- (length text)))))
                                     (t (max 0 (1- at))))))
                   (setf trouble
                         (list* (format nil "This can't be read: ~A"
                                        (if end-p
                                            "it ends before a form does: a bracket, a string or a comment is left open."
                                            (reader-words condition)))
                                start
                                (if end-p (1+ start) (max at (1+ start))))))
                 (return-from reading))))
          (loop for form = (progn (setf before (file-position stream))
                                  (read stream nil stream))
                until (eq form stream)
                do (push form forms)
                   (unless (and (consp form) (gethash form *spans*))
                     ;; The reader may have taken the blank after it.
                     (let ((start (skip-blank text before))
                           (end (file-position stream)))
                       ;; A blank after a backslash is part of the form.
                       (loop while (and (> end (1+ start))
                                        (member (char text (1- end))
                                                '(#\Space #\Tab #\Newline
                                                  #\Return #\Page))
                                        (char/= #\\ (char text (- end 2))))
                             do (decf end))
                       (if (consp form)
                           (setf (gethash form *spans*) (cons start end))
                           (push (list* form start end) atoms))))))))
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

(defun words-in-span (text start end)
  "The names and numbers written between START and END of TEXT, each as
(start . end): what is not a bracket, a quote, a string or a comment. A
name written between bars is left out, as its letters are not read as
the rest are."
  (let ((words '())
        (at start))
    (flet ((breaks-p (char)
             (member char '(#\Space #\Tab #\Newline #\Return #\Page
                            #\( #\) #\' #\` #\, #\" #\;))))
      (loop
        (setf at (skip-blank text at))
        (when (>= at end) (return))
        (let ((char (char text at)))
          (cond ((char= char #\")
                 ;; To the quote that ends it, past any that is escaped.
                 (incf at)
                 (loop while (and (< at end) (char/= #\" (char text at)))
                       do (incf at (if (char= #\\ (char text at)) 2 1)))
                 (incf at))
                ((and (char= char #\#) (< (1+ at) end)
                      (char= #\\ (char text (1+ at))))
                 ;; A character: the one after the backslash, and the rest
                 ;; of its name if it has one.
                 (incf at 3)
                 (loop while (and (< at end) (not (breaks-p (char text at))))
                       do (incf at)))
                ((breaks-p char) (incf at))
                (t
                 (let ((from at) (bars nil))
                   (loop while (and (< at end) (not (breaks-p (char text at))))
                         do (case (char text at)
                              (#\\ (setf bars t) (incf at 2))
                              (#\| (setf bars t)
                               ;; To the bar that ends it, past any that
                               ;; is escaped.
                               (incf at)
                               (loop while (and (< at end) (char/= #\| (char text at)))
                                     do (incf at (if (char= #\\ (char text at)) 2 1)))
                               (incf at))
                              (t (incf at))))
                   (unless bars
                     (push (cons from (min at end)) words))))))))
    (nreverse words)))

(defun name-in-span (name text start end)
  "Where NAME, a symbol, is written between START and END of TEXT, as
(start . end), if it is written there once: of two, which is meant can't
be told. NIL otherwise, and for a name that is not read from capitals."
  (let ((wanted (symbol-name name)))
    (when (string= wanted (string-upcase wanted))
      (let ((found
              (loop for (from . to) in (words-in-span text start end)
                    for colon = (position #\: text :start from :end to :from-end t)
                    ;; A keyword is written with its colon, and another
                    ;; name with none, or with its package before it.
                    when (and (if (keywordp name)
                                  (eql colon from)
                                  (not (eql colon from)))
                              (string-equal wanted text
                                            :start2 (if colon (1+ colon) from)
                                            :end2 to))
                      collect (cons from to))))
        (and found (null (rest found)) (first found))))))

(defun definition-span (definition forms spans)
  "Where the one form of FORMS that defines the global variable DEFINITION
is, if there is one such. Only what a global begins with is refused with
no place of its own, so only those are looked for."
  (let ((found (loop for form in forms
                     when (and (consp form) (consp (rest form))
                               (named-p (first form)
                                        "DEFVAR" "DEFPARAMETER" "DEFCONSTANT")
                               (equal (second form) definition))
                       collect form)))
    (and definition found (null (rest found))
         (gethash (first found) spans))))

(defun refusal-span (refusal forms spans atoms text)
  "Where in TEXT what REFUSAL is about was written, as (start . end): the
form itself if it is a list that was read, its name in the list around it
if it is a name written once there, that list, or the definition it is
in. A form that is no list and no part of one is the first of ATOMS that
is it; the second value is then what is left of ATOMS, so that the next
such form is the next one written."
  (let* ((form (refusal-form refusal))
         (within (refusal-within refusal))
         (around (or (and (consp within) (gethash within spans))
                     (cdr (refusal-place refusal))
                     (definition-span (refusal-definition refusal) forms spans)))
         (span (or (and (consp form) (gethash form spans))
                   (and form (symbolp form) around
                        (name-in-span form text (car around) (cdr around)))
                   around)))
    (cond ((or span (consp form) (refusal-definition refusal))
           (values span atoms))
          ;; A NIL written there can't be told from no form at all, but
          ;; that these are refused in the order they are written: so it
          ;; is the next of them, or none.
          ((null form)
           (if (and atoms (null (first (first atoms))))
               (values (rest (first atoms)) (rest atoms))
               (values nil atoms)))
          (t
           (let ((entry (assoc form atoms)))
             (values (cdr entry) (remove entry atoms :count 1)))))))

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
          (let ((*places* (make-hash-table :test #'eq))
                ;; What a message shows of the program is written as the
                ;; program has it, with no package before each name.
                (*package* (find-package '#:xo-lisp-user)))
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
                            collect (multiple-value-bind (span left)
                                        (refusal-span refusal forms spans atoms text)
                                      (setf atoms left)
                                      (make-problem-at
                                       (refusal-message refusal)
                                       (refusal-definition refusal)
                                       span starts)))
                      compiled)))))))
