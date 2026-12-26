;;;; The macros that come with the language. Each becomes core forms, or
;;;; other macros that do. They are written as DEFMACRO would write them.
(in-package #:xo-lisp)

(define-macro when (test &body body)
  `(if ,test (progn ,@body) nil))

(define-macro unless (test &body body)
  `(if ,test nil (progn ,@body)))

(define-macro cond (&rest clauses)
  (if (null clauses)
      nil
      (destructuring-bind ((test &rest body) &rest more) clauses
        (cond ((eq test t) `(progn ,@body))
              ((null body)
               (let ((value (gensym "VALUE")))
                 `(let ((,value ,test)) (if ,value ,value (cond ,@more)))))
              (t `(if ,test (progn ,@body) (cond ,@more)))))))

(define-macro and (&rest forms)
  (cond ((null forms) t)
        ((null (rest forms)) (first forms))
        (t `(if ,(first forms) (and ,@(rest forms)) nil))))

(define-macro or (&rest forms)
  (cond ((null forms) nil)
        ((null (rest forms)) (first forms))
        (t (let ((value (gensym "VALUE")))
             `(let ((,value ,(first forms)))
                (if ,value ,value (or ,@(rest forms))))))))

(define-macro let* (bindings &body body)
  (if (rest bindings)
      `(let (,(first bindings)) (let* ,(rest bindings) ,@body))
      `(let ,bindings ,@body)))

(define-macro prog1 (first &body body)
  (let ((value (gensym "VALUE")))
    `(let ((,value ,first)) ,@body ,value)))

(define-macro return (&optional value)
  `(return-from nil ,value))

(define-macro loop (&body body)
  (when (some #'atom body)
    (error "LOOP here is the plain one: forms that go round until a RETURN."))
  (let ((top (gensym "TOP")))
    `(block nil (tagbody ,top ,@body (go ,top)))))

;;; DOTIMES steps its variable with a SETQ of the compiler's own. Common
;;; Lisp leaves open whether each time round of a DOTIMES has a new
;;; variable, and here a closure made in the loop has the number of its
;;; own time round: so the step is no new value given after the closure
;;; was made. See CHECK-CHANGED-CAPTURES. The variables of a DO are bound
;;; once, so its steps are new values like any other.
(define-macro dotimes ((variable count &optional result) &body body)
  (let ((top (gensym "TOP")) (limit (gensym "LIMIT")))
    (multiple-value-bind (declarations body) (parse-body body)
      `(block nil
         (let ((,variable 0)
               ,@(unless (integerp count) `((,limit ,count))))
           ,@(and declarations `((declare ,@declarations)))
           (tagbody
              ,top
              (when (< ,variable ,(if (integerp count) count limit))
                ,@body
                (,*step* ,variable (+ ,variable 1))
                (go ,top)))
           ,result)))))

(define-macro dolist ((variable list &optional result) &body body)
  (let ((top (gensym "TOP")) (rest (gensym "REST")) (whole (gensym "LIST")))
    `(block nil
       ;; Two variables, so that a list made here is owned by the first
       ;; while the second goes along it.
       (let* ((,whole ,list)
              (,rest ,whole))
         (tagbody
            ,top
            (when ,rest
              (let ((,variable (car ,rest))) ,@body)
              (setq ,rest (cdr ,rest))
              (go ,top)))
         ,result))))

(define-macro do (variables (test &rest result) &body body)
  (let ((top (gensym "TOP")))
    `(block nil
       (let ,(mapcar (lambda (each) (if (consp each) (list (first each) (second each)) each))
                     variables)
         (tagbody
            ,top
            (unless ,test
              ,@body
              ;; The steps are all worked out before any is put in place.
              ,@(let ((steps (loop for each in variables
                                   when (and (consp each) (cddr each))
                                     collect (list (first each) (third each)))))
                  (cond ((null steps) nil)
                        ((null (rest steps)) `((setq ,@(first steps))))
                        (t (let ((new (mapcar (lambda (step) (declare (ignore step)) (gensym "NEW"))
                                              steps)))
                             `((let ,(mapcar (lambda (name step) (list name (second step)))
                                             new steps)
                                 (setq ,@(mapcan (lambda (name step) (list (first step) name))
                                                 new steps))))))))
              (go ,top)))
         ,@result))))

(define-macro case (key &rest clauses)
  (let ((value (gensym "KEY")))
    `(let ((,value ,key))
       (cond ,@(loop for (keys . body) in clauses
                     collect (cond ((or (eq keys t) (named-p keys "OTHERWISE"))
                                    `(t ,@body))
                                   ((listp keys)
                                    `((or ,@(mapcar (lambda (k) `(= ,value ,k)) keys))
                                      ,@body))
                                   (t `((= ,value ,keys) ,@body))))))))

(define-function-macro 1+ (n) `(+ ,n 1))
(define-function-macro 1- (n) `(- ,n 1))
(define-function-macro zerop (n) `(= ,n 0))
(define-function-macro plusp (n) `(> ,n 0))
(define-function-macro minusp (n) `(< ,n 0))
(define-function-macro evenp (n) `(= 0 (logand ,n 1)))
(define-function-macro oddp (n) `(= 1 (logand ,n 1)))
(define-function-macro null (thing) `(not ,thing))

;;; --- Places -------------------------------------------------------------

(defvar *setters* (make-hash-table :test #'equal)
  "The places that come with the language: name -> function of the place's
arguments and the value, which gives the form that sets it.")

(defmacro define-setter (name lambda-list (value) &body body)
  `(setf (gethash ,(string name) *setters*)
         (lambda (arguments ,value)
           (destructuring-bind ,lambda-list arguments ,@body))))

(defun expand-setf (place value form)
  "The form that puts VALUE in PLACE."
  (cond ((symbolp place) `(setq ,place ,value))
        ((not (and (consp place) (symbolp (first place))))
         (refuse 'malformed-form form "~S is not a place that can be set." place))
        ;; A function called (SETF name), as Common Lisp has them.
        ((gethash (list 'setf (first place)) (program-functions *program*))
         `(,(setter-name (first place)) ,value ,@(rest place)))
        ((known (program-setters *program*) (first place))
         (funcall (known (program-setters *program*) (first place)) place value))
        ((and (not (gethash (first place) (program-functions *program*)))
              (not (gethash (first place) (program-macros *program*)))
              (gethash (symbol-name (first place)) *setters*))
         (funcall (gethash (symbol-name (first place)) *setters*) (rest place) value))
        ((and (not (gethash (first place) (program-functions *program*)))
              (or (gethash (first place) (program-macros *program*))
                  (gethash (symbol-name (first place)) *macros*)))
         (expand-setf (expand (or (gethash (first place) (program-macros *program*))
                                  (gethash (symbol-name (first place)) *macros*))
                              place)
                      value form))
        (t
         (let ((word (find-symbol (symbol-name (first place)) '#:xo-lisp)))
           (if (and word (gethash (list 'setf word) (program-functions *program*)))
               `(,(setter-name word) ,value ,@(rest place))
               (refuse 'malformed-form form "~S is not a place that can be set."
                       place))))))

(defun setter-name (name)
  "The symbol that a call to the function (SETF NAME) is written with."
  (let ((symbol (intern (format nil "(SETF ~A)" (symbol-name name)) '#:xo-lisp)))
    (setf (gethash symbol (program-functions *program*))
          (gethash (list 'setf name) (program-functions *program*)))
    symbol))

(define-macro setf (&rest pairs)
  (let ((form (cons 'setf pairs)))
    (unless (evenp (length pairs))
      (refuse 'malformed-form form "SETF takes places and values in pairs."))
    (if (= 2 (length pairs))
        (expand-setf (first pairs) (second pairs) form)
        `(progn ,@(loop for (place value) on pairs by #'cddr
                        collect `(setf ,place ,value))))))

;;; INCF and DECF read a place and write it. As Common Lisp has it, the
;;; parts of the place are worked out first and once, each in its turn,
;;; then the amount, and only then is the place read. So where anything
;;; has to be worked out, what came before it is held in a variable: its
;;; value, which is what is wanted of a number, and is the same thing still
;;; of a list or a structure. A variable of this function that holds one of
;;; those, and that nothing after it names, can't be given another by
;;; what comes after, and is left as it is written.

(defun mentions-p (name form)
  "Whether the symbol NAME is anywhere in FORM."
  (if (consp form)
      (or (mentions-p name (car form)) (mentions-p name (cdr form)))
      (eq name form)))

(defun same-later-p (part later)
  "Whether PART, a part of a place, is sure to be the same after the forms
LATER have been worked out as before, so that it need not be held."
  (cond ((written-out-p part) t)
        ;; What is worked out is worked out once.
        ((consp part) nil)
        ((notany #'consp later) t)
        (t (let ((local (cdr (assoc part *vars*))))
             (and local
                  (pointer-type-p (var-type local))
                  (notany (lambda (form) (mentions-p part form)) later))))))

(defun place-as-written (place form)
  "PLACE with the macros it is written with expanded, so that its parts are
forms that are worked out."
  (loop while (and (consp place) (symbolp (first place))
                   (not (gethash (first place) (program-functions *program*)))
                   (not (gethash (list 'setf (first place))
                                 (program-functions *program*)))
                   (not (known (program-setters *program*) (first place)))
                   (not (gethash (symbol-name (first place)) *setters*))
                   (or (gethash (first place) (program-macros *program*))
                       (gethash (symbol-name (first place)) *macros*)))
        do (setf place
                 (expand (or (gethash (first place) (program-macros *program*))
                             (gethash (symbol-name (first place)) *macros*))
                         place)))
  (unless (or (symbolp place) (and (consp place) (proper-list-p place)))
    (refuse 'malformed-form form "~S is not a place that can be set." place))
  place)

(defun expand-modify (operator place by form)
  "The form that puts in PLACE what OPERATOR makes of what is there and BY."
  (let* ((place (place-as-written place form))
         (parts (if (consp place) (rest place) '()))
         (bindings '())
         (held (loop for (part . later) on (append parts (list by))
                     for last-p = (null later)
                     collect (cond ;; The amount is worked out last, and is
                                   ;; held only so that the place is read
                                   ;; after it.
                                   (last-p (if (consp part) nil part))
                                   ((same-later-p part later) part)
                                   (t nil))
                       into kept
                     collect part into written
                     finally
                        (return
                          (loop for part in written
                                for same in kept
                                collect (or same
                                            (and (written-out-p part) part)
                                            (let ((name (gensym "PART")))
                                              (push (list name part) bindings)
                                              name))))))
         (place (if (consp place)
                    (cons (first place) (butlast held))
                    place))
         (set `(setf ,place (,operator ,place ,(first (last held))))))
    (if bindings
        `(let* ,(reverse bindings) ,set)
        set)))

(define-macro incf (place &optional (by 1))
  (expand-modify '+ place by (list 'incf place by)))
(define-macro decf (place &optional (by 1))
  (expand-modify '- place by (list 'decf place by)))
