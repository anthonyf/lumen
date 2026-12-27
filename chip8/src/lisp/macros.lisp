;;;; The macros that come with the language. Each becomes core forms, or
;;;; other macros that do. They are written as DEFMACRO would write them.
(in-package #:xo-lisp)

(define-macro when (test &body body)
  `(if ,test (progn ,@body) nil))

(define-macro unless (test &body body)
  `(if ,test nil (progn ,@body)))

(define-macro cond (&rest clauses)
  ;; Every clause is looked at, those after a clause of T as well, which
  ;; are never come to.
  (dolist (clause clauses)
    (unless (and (consp clause) (proper-list-p clause))
      (refuse 'malformed-form clause
              "A clause of COND is a list, of a test and the forms to do ~
               when it holds, and ~:[NIL~;this~] is not one."
              clause)))
  (if (null clauses)
      nil
      (destructuring-bind ((test &rest body) &rest more) clauses
        (cond ((and (eq test t) body) `(progn ,@body))
              ;; A clause with no forms gives what its test gives, and T
              ;; gives T.
              ((eq test t) t)
              ((null body)
               (let ((value (gensym "VALUE")))
                 `(let ((,value ,test)) (if ,value ,value (cond ,@more)))))
              (t `(if ,test (progn ,@body) (cond ,@more)))))))

(define-macro and (&rest forms)
  (cond ((null forms) t)
        ((null (rest forms)) (first forms))
        (t `(if ,(first forms) (and ,@(rest forms)) nil))))

(define-macro or (&rest forms)
  ;; NIL written out is never the value while a form comes after it.
  (cond ((and (rest forms) (member nil (butlast forms)))
         `(or ,@(remove nil (butlast forms)) ,@(last forms)))
        ((null forms) nil)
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
              (let ((,variable (%first ,rest))) ,@body)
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

(defun case-keys (clause last-p)
  "The numbers that CLAUSE of a CASE is for, or T if it is for whatever is
left. LAST-P is whether it is the last clause. The keys of a CASE are not
worked out: they are what is written, and a number is all that can be
written here that the key could be."
  (unless (and (consp clause) (proper-list-p clause))
    (refuse 'malformed-form clause
            "A clause of CASE is a list, of what the key is to be and the ~
             forms to do when it is, and ~:[NIL~;this~] is not one."
            clause))
  (let ((keys (first clause)))
    (flet ((check (key)
             (cond ((integerp key) key)
                   ;; NIL and T are values, and the key could be one.
                   ((member key '(nil t))
                    (refuse 'not-built clause
                            "~S, in a list, is a clause of a CASE for when ~
                             the key is ~:*~S itself, and only a whole ~
                             number can be what the key is, yet. Test it ~
                             with IF or COND.~@[ For whatever is left, the ~
                             clause begins with T alone, not in a list.~]"
                            key key))
                   (t
                    (refuse 'not-built clause
                            "~S can't be what the key of a CASE is: only a ~
                             whole number can, yet. What is written there ~
                             is not worked out, so the name of a variable ~
                             or of a constant would not stand for its ~
                             value, in Common Lisp either: write the ~
                             number, or a COND that tests with =.~@[ For ~
                             whatever is left, the clause begins with T or ~
                             OTHERWISE itself.~]"
                            key (named-p key "OTHERWISE"))))))
      (cond ((and (symbolp keys) keys
                  (or (eq keys t)
                      (and (not (keywordp keys)) (named-p keys "OTHERWISE"))))
             (unless last-p
               (refuse 'malformed-form clause
                       "The clause of a CASE for whatever is left, ~S, has ~
                        to be the last one."
                       keys))
             t)
            ((not (listp keys)) (list (check keys)))
            ((proper-list-p keys) (mapcar #'check keys))
            (t (refuse 'malformed-form clause
                       "The keys of a clause of a CASE are a list that ends, ~
                        and ~S is not one."
                       keys))))))

(define-macro case (key &rest clauses)
  (let ((value (gensym "KEY")))
    `(let ((,value ,key))
       (cond ,@(loop for (clause . more) on clauses
                     for keys = (case-keys clause (null more))
                     ;; A clause with no forms gives NIL, where one of a
                     ;; COND gives what its test gives.
                     for body = (or (rest clause) '(nil))
                     collect (if (eq keys t)
                                 `(t ,@body)
                                 `((or ,@(mapcar (lambda (k) `(= ,value ,k)) keys))
                                   ,@body)))))))

(define-function-macro 1+ (n) `(+ ,n 1))
(define-function-macro 1- (n) `(- ,n 1))
(define-function-macro zerop (n) `(= ,n 0))

;;; The bits of a number, as Common Lisp writes for them. With LOGAND it
;;; is how a sum is asked to wrap: (ldb (byte 8 0) (+ a b)).
(define-function-macro ldb (bytespec n)
  (unless (and (proper-list-p bytespec) (= 3 (length bytespec))
               (symbolp (first bytespec)) (string= "BYTE" (first bytespec))
               (typep (second bytespec) '(integer 1 16))
               (typep (third bytespec) '(integer 0 15)))
    (refuse 'malformed-form bytespec
            "LDB takes its bits as (byte size position), with numbers: a ~
             size from 1 to 16 and a position from 0 to 15."))
  (destructuring-bind (size position) (rest bytespec)
    (let ((mask (1- (ash 1 size))))
      (if (zerop position)
          `(logand ,n ,mask)
          `(logand (ash ,n ,(- position)) ,mask)))))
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
;;; then the amount, and only then is the place read.
;;;
;;; So what has to be worked out is worked out into a variable, and so is
;;; a variable that something after it may give a new value. A variable
;;; that nothing after it changes is left as it is written, to be read
;;; where the place is: that is the same, and a list or a structure is
;;; then reached as the program reaches it, by the name that owns it or
;;; borrows it.

(defun modified-place (place)
  "PLACE with the macros it is written with expanded, if its parts are
forms that are worked out, which they are in a variable and in what a
setter of the language or of the program takes. NIL if it is neither."
  (loop repeat 200
        while (and (consp place) (symbolp (first place))
                   (not (gethash (first place) (program-functions *program*)))
                   (not (gethash (list 'setf (first place))
                                 (program-functions *program*)))
                   (not (known (program-setters *program*) (first place)))
                   (or (gethash (first place) (program-macros *program*))
                       (not (gethash (symbol-name (first place)) *setters*)))
                   (or (gethash (first place) (program-macros *program*))
                       (gethash (symbol-name (first place)) *macros*)))
        do (setf place
                 (expand (or (gethash (first place) (program-macros *program*))
                             (gethash (symbol-name (first place)) *macros*))
                         place)))
  (cond ((and place (symbolp place) (not (keywordp place)) (not (eq place t)))
         place)
        ((not (and (consp place) (proper-list-p place)
                   (symbolp (first place))))
         nil)
        ((or (gethash (list 'setf (first place)) (program-functions *program*))
             (known (program-setters *program*) (first place))
             (and (not (gethash (first place) (program-functions *program*)))
                  (not (gethash (first place) (program-macros *program*)))
                  (gethash (symbol-name (first place)) *setters*)))
         place)
        (t (let ((word (find-symbol (symbol-name (first place)) '#:xo-lisp)))
             (and word
                  (gethash (list 'setf word) (program-functions *program*))
                  place)))))

(defun changes-p (var node)
  "Whether VAR has to be read before NODE is run, to be read as it was:
NODE could give it a new value, or pop the list it holds, or it makes a
closure that changes its own copy of VAR, which is only let do so where
VAR is not read afterwards."
  (or (assigns-p var node)
      (surely-changes-p var node)))

(defun surely-changes-p (var node)
  "Whether NODE itself changes what VAR holds for something else, in a
way that is seen without looking in the functions it calls."
  (or (contains-p (lambda (each)
                    (and (assignment-p each) (eq var (assignment-var each))))
                  node)
      (contains-p
       (lambda (each)
         (and (primitive-p each)
              (cond ((equal "%POP" (primitive-name each))
                     (let ((place (first (primitive-arguments each))))
                       (and (reference-p place)
                            (eq var (reference-var place)))))
                    ((equal "%CLOSURE" (primitive-name each))
                     (some (lambda (captured)
                             (and (eq var (captured-var captured))
                                  (captured-changed captured)))
                           (closure-captures (primitive-data each)))))))
       node)))

(defun may-renew-p (var nodes refused-p)
  "Whether running NODES could give the global variable VAR a new value,
pop it or move what it holds, going by the functions they call, which
have all been converted by now. What can't be looked into, assembly or a
function with no body, is taken to: but if REFUSED-P, a function has no
body because it was refused, and nothing more is to be refused for that."
  (let ((seen '()))
    (labels ((in-p (node)
               (contains-p
                (lambda (each)
                  (typecase each
                    (assignment (eq var (assignment-var each)))
                    (moved (eq var (moved-var each)))
                    (assembly t)
                    (primitive
                     (and (equal "%POP" (primitive-name each))
                          (let ((place (first (primitive-arguments each))))
                            (and (reference-p place)
                                 (eq var (reference-var place))))))
                    (call
                     (let ((fn (call-fn each)))
                       (cond ((member fn seen) nil)
                             ((not (node-p (fn-body fn))) (not refused-p))
                             (t (push fn seen)
                                (in-p (fn-body fn))))))))
                node)))
      (some #'in-p nodes))))

(defun held-part (part node)
  "A variable to hold what NODE gives, which PART was converted to: a part
of a place, or the amount. A refusal that would show the variable shows
PART."
  (let* ((name (stands-for (make-symbol "PART") part))
         (var (make-var :name name :kind :local :fn *fn* :init node)))
    (unify (var-type var) (node-type node) part)
    var))

(defun convert-modify (operator form context)
  "The node for FORM, an INCF or DECF: OPERATOR is + or -."
  (with-parts (written &optional (by 1)) ((rest form) form)
    (let ((place (modified-place written)))
      (if (null place)
          ;; What is refused of it is refused as of a SETF.
          (convert (stands-for `(setf ,written (,operator ,written ,by))
                               form)
                   context)
          (let* ((parts (append (if (consp place) (rest place) '())
                                (list by)))
                 (nodes (loop for part in parts
                              collect (and (not (written-out-p part))
                                           ;; Nothing is done to get a
                                           ;; function written out, so it
                                           ;; stays where it is written: a
                                           ;; function put in place can
                                           ;; then put it in place too.
                                           (not (function-form-p part))
                                           (convert part))))
                 (vars '())
                 ;; A function of the program that reads the place may
                 ;; change a global variable, and so may a function
                 ;; written out that it is given, which may change a
                 ;; variable of this function too. Nothing that the
                 ;; language reads a place with changes any.
                 (program-p (and (consp place)
                                 (not (known (program-setters *program*)
                                             (first place)))
                                 (or (gethash (list 'setf (first place))
                                              (program-functions *program*))
                                     (not (gethash (symbol-name (first place))
                                                   *setters*)))))
                 ;; The variables held for that alone.
                 (cautious '())
                 ;; (node . the nodes after it) for each variable held
                 ;; for a call after it.
                 (unsure '())
                 (function-p (some #'function-form-p parts))
                 (names
                   (loop for (part . later-parts) on parts
                         for (node . later) on nodes
                         for last-p = (null later-parts)
                         collect
                         (if (cond ((null node) nil)
                                   ((consp part) t)
                                   ;; A variable, though a test has
                                   ;; found it not to be NIL.
                                   ((read-of node)
                                    (or (some (lambda (each)
                                                (and each
                                                     (surely-changes-p
                                                      (read-of node)
                                                      each)))
                                              later)
                                        ;; A call may change a global
                                        ;; variable: whether one of these
                                        ;; does is known later.
                                        (and (some (lambda (each)
                                                     (and each
                                                          (changes-p
                                                           (read-of node)
                                                           each)))
                                                   later)
                                             (push (cons node (remove nil later))
                                                   unsure))
                                        (and program-p
                                             (or function-p
                                                 (eq :global
                                                     (var-kind
                                                      (read-of node))))
                                             (push node cautious))))
                                   ;; The amount is the last thing worked
                                   ;; out: what is not a variable is read
                                   ;; then.
                                   (last-p nil)
                                   ((or (literal-p node) (address-p node)) nil)
                                   ;; Something that is read by name and is
                                   ;; no variable of this function: a
                                   ;; number, which is safe to hold.
                                   (t (some #'consp later-parts)))
                             (let ((var (held-part part node)))
                               (push var vars)
                               (var-name var))
                             part)))
                 (vars (reverse vars))
                 (place (if (consp place)
                            (cons (first place) (butlast names))
                            place))
                 (node (handler-bind
                           ;; A place that is written wrongly is refused
                           ;; as it was written, with none of the
                           ;; variables made here.
                           ((malformed-form
                              (lambda (refusal)
                                (declare (ignore refusal))
                                (when vars
                                  (convert (stands-for
                                            `(setf ,written
                                                   (,operator ,written ,by))
                                            form)
                                           context)))))
                         (let ((*vars* (append
                                      (mapcar (lambda (var)
                                                (cons (var-name var) var))
                                              (reverse vars))
                                      *vars*)))
                         (convert (stands-for
                                   `(setf ,place
                                          (,operator ,place
                                                     ,(first (last names))))
                                   form)
                                  context)))))
            (if vars
                (let ((binding (make-binding :vars vars :body node :form form
                                             :type (node-type node))))
                  (dolist (var vars)
                    (cond ((member (var-init var) cautious)
                           (push (list binding var
                                       (read-of (var-init var)) '())
                                 (program-read-first *program*)))
                          ((assoc (var-init var) unsure)
                           (push (list binding var
                                       (read-of (var-init var))
                                       (rest (assoc (var-init var) unsure)))
                                 (program-read-first *program*)))))
                  binding)
                node))))))

(defun read-as-written (refused-p)
  "Have each variable that was held lest the reading of a place change it,
or lest a call after it did, and that holds a list, a structure or an
array, be read where it is written after all, if no such call does. What
such a variable holds can't be changed for another while it is lent to
what reads the place, which the checker sees to, and a second variable
that borrows it would only be in the way of what sets the place.
REFUSED-P says that something of the program has been refused already."
  (loop for (binding var original later) in (program-read-first *program*)
        when (and (pointer-type-p (var-type var))
                  ;; One held for a call after it that does give the
                  ;; variable something else stays held.
                  (not (may-renew-p original later refused-p)))
          do (labels ((walk (node)
                        (cond ((and (reference-p node)
                                    (eq var (reference-var node)))
                               (make-reference :var original
                                               :type (node-type node)
                                               :form (node-form node)))
                              (t (map-children #'walk node) node))))
               (setf (binding-vars binding) (remove var (binding-vars binding))
                     (binding-body binding) (walk (binding-body binding)))))
  (setf (program-read-first *program*) '()))

(define-special "INCF" (form context) (convert-modify '+ form context))
(define-special "DECF" (form context) (convert-modify '- form context))
