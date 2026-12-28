;;;; From forms to the tree: macros are expanded, names looked up, inline
;;;; functions put in place, and types worked out as it goes.
(in-package #:xo-lisp)

;;; --- Types as they are written ------------------------------------------

(defvar *within-type* nil
  "Whether the type being read is part of another: of a list, an array or
a function.")

(defun parse-type (spec form)
  "The type that SPEC writes, as Common Lisp would: (unsigned-byte 8), LIST."
  (if (and (consp spec) (symbolp (first spec))
           (named-p (first spec) "LIST" "ARRAY" "SIMPLE-ARRAY" "VECTOR" "FUNCTION"))
      (let ((*within-type* t)) (parse-type-1 spec form))
      (parse-type-1 spec form)))

(defvar *expanded* nil
  "A list of how many macros and inline functions have been put in place
in this program, or NIL outside one.")

(defun count-expansion (form)
  "One more macro or inline function put in place, for FORM. One that
makes two of itself comes to more than can be counted long before it is
deep."
  (when *expanded*
    (incf (first *expanded*))
    (when (too-much-expanded-p)
      (refuse 'malformed-form nil
              "Macros, inline functions and types are put in place more ~
               than 200,000 times in this program, ~A the last of them: ~
               one makes more of itself each time, or the program is far ~
               too big. The rest of the program is not looked at."
              (if (consp form) (first form) form)))))

(defun too-much-expanded-p ()
  (and *expanded* (> (first *expanded*) 200000)))

(defvar *type-depth* 0 "How many types deep the type being read is.")

(defun parse-type-1 (spec form)
  "A type inside 200 others is one that comes back to itself, as a DEFTYPE
that is written with its own name does."
  (let ((*type-depth* (1+ *type-depth*)))
    (when (> *type-depth* 200)
      (refuse 'malformed-form form
              "This type has no end: it is written with itself, or is far ~
               too deep."))
    ;; A type that is written with several of itself comes to more than
    ;; can be counted long before it is deep.
    (count-expansion (if (consp spec) spec (list spec)))
    (parse-type-2 spec form)))

(defun parse-type-2 (spec form)
  (flet ((bad () (refuse 'malformed-form form "~S is not a type." spec)))
    (cond ((null spec) (bad))
          ((symbolp spec)
           (cond ((gethash spec (program-structs *program*))
                  ;; A structure of the program's own, by this very name,
                  ;; comes before a type of the language with that name
                  ;; in another package.
                  (list :struct spec))
                 ((named-p spec "BOOLEAN") :boolean)
                 ((named-p spec "LIST") (list :list (make-tvar)))
                 ((known (program-structs *program*) spec)
                  (list :struct (struct-info-name
                                 (known (program-structs *program*) spec))))
                 ((known (program-types *program*) spec)
                  (parse-type (expand-type (known (program-types *program*) spec)
                                           spec '() form)
                              form))
                 (t (bad))))
          ((not (proper-list-p spec)) (bad))
          ((named-p (first spec) "UNSIGNED-BYTE" "SIGNED-BYTE")
           (let ((signed (named-p (first spec) "SIGNED-BYTE")))
             (case (second spec)
               (8 (if signed :s8 :u8))
               (16 (if signed :s16 :u16))
               (t (bad)))))
          ((named-p (first spec) "LIST")
           (list :list (parse-type (second spec) form)))
          ;; A number or NIL: (or null (unsigned-byte 8)).
          ((and (named-p (first spec) "OR") (= 3 (length spec))
                (find-if (lambda (each) (and each (symbolp each) (named-p each "NULL")))
                         (rest spec)))
           (let ((of (parse-type (find-if-not (lambda (each)
                                                (and each (symbolp each)
                                                     (named-p each "NULL")))
                                              (rest spec))
                                 form)))
             (when *within-type*
               (refuse 'not-built form
                       "~S: a number or NIL can be held by a variable, a ~
                        parameter, a field of a structure and what a function ~
                        gives, and not yet by a list, an array, or a function ~
                        that is kept as a value."
                       spec))
             (unless (member of '(:u8 :s8))
               (refuse 'not-built form
                       "~S: only a number of 8 bits or NIL can be held yet."
                       spec))
             (list :maybe of)))
          ((named-p (first spec) "ARRAY" "SIMPLE-ARRAY" "VECTOR")
           (let ((size (if (consp (third spec)) (first (third spec)) (third spec))))
             (unless (typep size '(integer 1 65535)) (bad))
             (list :array (parse-type (second spec) form) size)))
          ((named-p (first spec) "SPRITE")
           (with-parts (rows &optional (planes 1)) ((rest spec) form)
             (unless (and (typep rows '(integer 1 16)) (member planes '(1 2)))
               (bad))
             (list :sprite rows planes)))
          ((named-p (first spec) "FUNCTION")
           (unless (and (proper-list-p spec) (<= 2 (length spec) 3)
                        (proper-list-p (second spec)))
             (bad))
           (list :function
                 (mapcar (lambda (argument) (parse-type argument form)) (second spec))
                 (if (cddr spec) (parse-type (third spec) form) :void)
                 (make-width)))
          ((and (symbolp (first spec)) (known (program-types *program*) (first spec)))
           (parse-type (expand-type (known (program-types *program*) (first spec))
                                    spec (rest spec) form)
                       form))
          (t (bad)))))

(defun expand-type (expander spec arguments form)
  "What a type the program defined comes to, for SPEC, written in FORM. The
program wrote EXPANDER, so whatever goes wrong in it is the program's."
  (handler-case (funcall expander arguments)
    (xo-lisp-error (condition) (error condition))
    (error (condition)
      (refuse 'malformed-form form "The type ~S can't be written this way: ~A"
              spec condition))))

(defun type-spec-p (spec)
  "Whether SPEC could be a type: for (declare (TYPE variable ...))."
  (or (consp spec)
      (named-p spec "BOOLEAN" "LIST")
      (known (program-structs *program*) spec)
      (known (program-types *program*) spec)))

;;; --- Bodies and declarations --------------------------------------------

(defun quoted-p (form)
  "Whether FORM is (QUOTE thing), written as it has to be."
  (and (consp form) (named-p (first form) "QUOTE")
       (proper-list-p form) (= 2 (length form))))

(defun check-number-fits (number form)
  "Refuse FORM, where NUMBER is written, if no type holds NUMBER: it would
be cut down to a number that some type does hold, which is another."
  (unless (<= -32768 number 65535)
    (refuse 'type-mismatch form
            "~D is ~:[less~;more~] than a number can be here: the numbers ~
             go from -32768 to 65535."
            number (plusp number))))

(defun parse-body (body)
  "The declarations at the start of BODY, and the forms after them. A
string before the forms is taken for documentation and dropped."
  (let ((declarations '()))
    (loop
      (cond ((and (stringp (first body)) (rest body)) (pop body))
            ((and (consp (first body)) (named-p (first (first body)) "DECLARE"))
             (unless (proper-list-p (first body))
               (refuse 'malformed-form (first body)
                       "A DECLARE is a list of declarations, and this one ~
                        doesn't end as a list does."))
             (setf declarations (append declarations (rest (pop body)))))
            (t (return))))
    (values declarations body)))

(defun declare-type (var type form)
  "VAR is declared, at FORM, to be of TYPE. One declared a number is never
NIL: that is looked at when the whole program has been converted."
  (when (number-type-p type)
    (setf (var-declared var) form)
    (when (nvar-p (var-null var)) (setf (nvar-declared-p (var-null var)) t))
    (push (list var form *definition* *place*) (program-declared *program*)))
  (unify (with-own-widths type) (var-type var) form))

(defun declare-variables (declarations vars form)
  "Tell VARS what DECLARATIONS say of them."
  (dolist (declaration declarations)
    (unless (and (consp declaration) (proper-list-p declaration))
      (refuse 'malformed-form form "~S is not a declaration." declaration))
    (flet ((each (names function)
             (dolist (name names)
               (let ((var (find name vars :key #'var-name)))
                 (unless var
                   (refuse 'unknown-name declaration
                           "~A is declared here, and is not a variable of this form."
                           name))
                 (funcall function var)))))
      (let ((word (first declaration)))
        (cond ((named-p word "TYPE")
               (let ((type (parse-type (second declaration) declaration)))
                 (each (cddr declaration)
                       (lambda (var)
                         (declare-type var type declaration)))))
              ((named-p word "OWNED")
               (each (rest declaration)
                     (lambda (var) (setf (var-ownership var) :owned))))
              ((named-p word "MUTABLE")
               (each (rest declaration)
                     (lambda (var) (setf (var-ownership var) :mutable))))
              ((named-p word "IGNORE" "IGNORABLE"))
              ((type-spec-p word)
               (let ((type (parse-type word declaration)))
                 (each (rest declaration)
                       (lambda (var)
                         (declare-type var type declaration)))))
              (t (refuse 'malformed-form declaration
                         "There is no declaration ~A." word)))))))

;;; --- Parameters ---------------------------------------------------------

;;; A global variable is one that DEFVAR defined, and in Common Lisp a LET
;;; of its name, or a parameter with it, gives the variable itself a new
;;; value for as long as the forms run: every function called from them
;;; reads that value. That is not built, so a program that binds one is
;;; refused: a variable of the function alone would give another answer.

(defvar *library-code* nil
  "Whether the form being converted came with the language. It goes with
the form and not with where it is converted: a LAMBDA of the program is
put in place in a function of the library, and a value for a parameter
left out is converted where the call is, and each is the program's all
the same. So it is set where a function's own forms begin, kept with a
function that is given on, as what is in scope there is, and asked of a
LAMBDA itself where one is come to. See CAPTURE and LAMBDA-LIBRARY-P.")

(defun library-code-p ()
  "Whether what is being converted came with the language: a variable of
it is its own, whatever the program names."
  *library-code*)

(defun check-not-global (name form what)
  "Refuse FORM, which binds NAME as WHAT says, if NAME is a global
variable."
  (when (and name (symbolp name)
             (gethash name (program-globals *program*)))
    (refuse 'not-built form
            "~A is a global variable, and ~A can't have its name yet: in ~
             Common Lisp the global variable itself would have the new ~
             value for as long as these forms run, in every function they ~
             call. Give the variable here another name, or give ~A the ~
             value with SETQ and put the old one back afterwards."
            name what name :about name)))

(defun check-parameters-not-global (fn)
  "Refuse FN, a function of the program, if a parameter of it has the name
of a global variable. That is asked once of each function, when the whole
program has been read, whether or not anything calls it."
  (unless (fn-library-p fn)
    (let ((*definition* (fn-name fn))
          (*place* (fn-place fn)))
      (dolist (parameter (fn-parameters fn))
        (check-not-global (var-name parameter) (fn-lambda-list fn)
                          "a parameter")))))

(defun parse-lambda-list (fn form)
  "Make FN's parameters from its lambda list."
  (unless (proper-list-p (fn-lambda-list fn))
    (refuse 'malformed-form form
            "The parameters of a function are a list of names, and ~S is not one."
            (fn-lambda-list fn)))
  (let ((state :required))
    (dolist (item (fn-lambda-list fn))
      (flet ((parameter (name)
               (unless (and name (symbolp name) (not (keywordp name)))
                 (refuse 'malformed-form form "~S can't be a parameter." name))
               (check-variable-name name form)
               (make-var :name name :kind :parameter :fn fn)))
        (cond ((named-p item "&OPTIONAL") (setf state :optional))
              ((named-p item "&KEY") (setf state :key))
              ((named-p item "&REST" "&BODY")
               (refuse 'malformed-form form
                       "A function can't take &REST: write a macro, which can."))
              ((eq state :required)
               (push (parameter item) (fn-required fn)))
              (t
               (with-parts (name &optional default &rest more)
                   ((if (consp item) item (list item)) form)
                 (when more
                   (refuse 'malformed-form form
                           "A parameter has a name and a value for when it is ~
                            left out, and no more: ~S" item))
                 (if (eq state :optional)
                     (push (list (parameter name) default) (fn-optional fn))
                     (push (list (parameter name) default) (fn-key fn))))))))
    (setf (fn-required fn) (nreverse (fn-required fn))
          (fn-optional fn) (nreverse (fn-optional fn))
          (fn-key fn) (nreverse (fn-key fn)))))

(defun as-given (form)
  "FORM without what it is held to, for what a function of the language
reads as it is written: a type, or a size. If it is held to a type, that
it is of that type is checked first."
  (cond ((and (consp form) (eq (first form) *held*))
         (convert form)
         (third form))
        (t form)))

(defun at-rest-p (form)
  "Whether FORM is the same whenever it is worked out: a name or a number,
or the MOVE of a name."
  (or (atom form)
      (and (eq (first form) *held*) (at-rest-p (third form)))
      (and (symbolp (first form))
           (named-p (first form) "MOVE") (consp (rest form)) (atom (second form))
           (null (cddr form)))))

(defun written-out-p (form)
  "Whether FORM is a value written out, that nothing has to be done to get:
a number, NIL, T, a keyword, a character or a string."
  (or (null form) (eq form t) (numberp form) (keywordp form)
      (characterp form) (stringp form)))

(defun kept-lambda-p (form)
  "Whether FORM is a LAMBDA written out, which is a closure where it is
not put in place: working it out copies what it captures."
  (cond ((not (and (consp form) (proper-list-p form))) nil)
        ((eq (first form) *held*) (kept-lambda-p (third form)))
        ((not (symbolp (first form))) nil)
        ((named-p (first form) "FUNCTION") (consp (second form)))
        (t (named-p (first form) "LAMBDA"))))

(defun in-written-order (given build &optional in-place-p)
  "GIVEN is names and values in pairs, as written. BUILD makes a form of
such a list, and may put the values in another order. If any value has to
be worked out, they are all worked out first, in the order written.
IN-PLACE-P says that what they are given to puts a function in place."
  (if (loop for (nil value) on given by #'cddr always (at-rest-p value))
      (funcall build given)
      ;; A function written out is nothing to work out, and stays where
      ;; it is: it is no value a variable could hold. Nor is a value
      ;; written out, which is the same wherever it is. A LAMBDA that is
      ;; kept is worked out in its turn, like any other value.
      (let ((names (loop for (nil value) on given by #'cddr
                         collect (and (or (not (function-form-p value))
                                          (and (not in-place-p)
                                               (kept-lambda-p value)))
                                      (not (written-out-p value))
                                      ;; Marked as read once, where it is
                                      ;; passed on: the ownership check
                                      ;; goes by that.
                                      (let ((name (gensym "KEY")))
                                        (setf (get name 'passed-on) t)
                                        name)))))
        `(let ,(loop for (nil value) on given by #'cddr
                     for name in names
                     when name collect (list name value))
           ;; MOVE gives on what was moved here, and is nothing to a number
           ;; or a borrow. What is said of it is said of the value written.
           ,(funcall build (loop for (key value) on given by #'cddr
                                 for name in names
                                 append (list key (if name
                                                      (stands-for `(move ,name) value)
                                                      value))))))))

;;; The value a parameter has when it is left out is written in the
;;; function, and is worked out where the call is. It is of the function
;;; all the same: a name in it is no variable of the caller's, whatever the
;;; caller has called its own.

(defun before (fn parameter)
  "The names of the parameters of FN before PARAMETER."
  (loop for each in (fn-parameters fn)
        until (eq each parameter)
        collect (var-name each)))

(defun left-out (fn default before)
  "The form for DEFAULT, the value that a parameter of FN has when it is
left out, to put in a call. BEFORE names the parameters before that one.
FN is a function, or the name of a structure, whose fields have such
values too."
  (flet ((hidden (lambda-form)
           ;; A LAMBDA stays one, so that an inline function can put it in
           ;; place. Its body sees its own parameters.
           (destructuring-bind (word parameters &rest body) lambda-form
             (multiple-value-bind (declarations forms) (parse-body body)
               ;; A refusal of the whole of it shows it as written.
               (stands-for
                `(,word ,parameters
                        ,@(and declarations `((declare ,@declarations)))
                        (,*left-out* ,fn ,before
                                     ,(remove-if-not #'symbolp parameters)
                                     ,(if (and forms (null (rest forms)))
                                          (first forms)
                                          ;; Nor is this written.
                                          (stands-for `(progn ,@forms)
                                                      lambda-form))))
                lambda-form)))))
    (cond ((written-out-p default) default)
          ((not (and (consp default) (proper-list-p default)
                     (symbolp (first default))))
           (list *left-out* fn before '() default))
          ((and (named-p (first default) "LAMBDA") (rest default)
                (proper-list-p (second default)))
           (hidden default))
          ((and (named-p (first default) "FUNCTION") (= 2 (length default)))
           (let ((name (second default)))
             (if (and (proper-list-p name) (rest name) (symbolp (first name))
                      (named-p (first name) "LAMBDA")
                      (proper-list-p (second name)))
                 (list (first default) (hidden name))
                 default)))
          (t (list *left-out* fn before '() default)))))

(defvar *expansions* 0 "How many macros deep the form being converted is.")

(defun match-arguments (fn arguments form)
  "The argument forms of a call to FN, one for each parameter in order,
with what was left out filled in."
  (let ((result '())
        (required (length (fn-required fn))))
    (when (< (length arguments) required)
      (refuse 'malformed-form form "~A takes ~D argument~:P, and is given ~D."
              (fn-name fn) required (length arguments)))
    (dotimes (i required) (push (pop arguments) result))
    (dolist (optional (fn-optional fn))
      (push (if arguments
                (pop arguments)
                (left-out fn (second optional) (before fn (first optional))))
            result))
    (cond ((fn-key fn)
           (unless (evenp (length arguments))
             (refuse 'malformed-form form "A name here has no value after it."))
           (loop for (name nil) on arguments by #'cddr
                 unless (and (keywordp name)
                             (find (symbol-name name) (fn-key fn)
                                   :key (lambda (key) (symbol-name (var-name (first key))))
                                   :test #'string=))
                   do (refuse 'malformed-form form "~A has no parameter ~S."
                              (fn-name fn) name))
           (dolist (key (fn-key fn))
             (let ((given (loop for (name value) on arguments by #'cddr
                                when (string= (symbol-name name)
                                              (symbol-name (var-name (first key))))
                                  return (list value))))
               (push (if given
                         (first given)
                         (left-out fn (second key) (before fn (first key))))
                     result))))
          (arguments
           (refuse 'malformed-form form "~A takes ~D argument~:P, and is given ~D."
                   (fn-name fn) (+ required (length (fn-optional fn)))
                   (+ (length result) (length arguments)))))
    (nreverse result)))

;;; --- The tables of what the compiler knows ------------------------------

(defvar *specials* (make-hash-table :test #'equal)
  "The forms that are converted by a function of their own: name -> function
of the form and the context.")

(defmacro define-special (name (form context) &body body)
  `(setf (gethash ,name *specials*)
         (lambda (,form ,context) (declare (ignorable ,context)) ,@body)))

(defvar *functions* (make-hash-table :test #'equal)
  "The names among *SPECIALS* and *MACROS* that are functions all the same:
each works out each of its arguments, once, and can be given as a function.
The rest are forms of the language and macros, which can't be.")

(defmacro define-special-function (name (form context) &body body)
  "A function of the language that the compiler has to convert itself: it
takes something that has to be known when the program is compiled, a type
or a size, or puts a function in place."
  `(progn (setf (gethash ,name *functions*) t)
          (define-special ,name (,form ,context) ,@body)))

(defvar *macros* (make-hash-table :test #'equal)
  "The macros that come with the language: name -> function of the form.")

;;; --- Names that are Common Lisp's ---------------------------------------

;;; A program can't give a meaning of its own to a name that Common Lisp
;;; has given one. What is defined for the whole program can't have a name
;;; of Common Lisp's at all, whatever it is there: SBCL does not let a
;;; program define one either. A parameter or a variable of a LET can't be
;;; called by a constant or a variable of Common Lisp's, and may be called
;;; LIST: variables and functions are named apart, as they are there. A package that
;;; shadows a name has a name of its own, spelled the same, and that one
;;; is the program's to define.

(defun lisp-own (name)
  "NAME, if it is a symbol of Common Lisp's."
  (and (symbolp name)
       (multiple-value-bind (symbol status)
           (find-symbol (symbol-name name) '#:common-lisp)
         (and (eq status :external) (eq symbol name) symbol))))

(defun lisp-type-p (own)
  "Whether the symbol OWN, of Common Lisp's, names a type there. Only SBCL
can be asked that of every name; another Lisp is asked to use it as one,
which it need not refuse to if it isn't."
  (or (find-class own nil)
      #+sbcl (ignore-errors (sb-ext:valid-type-specifier-p own))
      #-sbcl (ignore-errors (typep 0 own) t)))

(defun lisp-kind (own)
  "What the symbol OWN, of Common Lisp's, is there: for a refusal to say."
  (cond ((constantp own) "constant")
        ((special-operator-p own) "special form")
        ((macro-function own) "macro")
        ((fboundp own) "function")
        ((boundp own) "variable")
        ((lisp-type-p own) "type")
        (t "name")))

(defun check-variable-name (name form &key global)
  "Refuse NAME as a variable of the program's, if it is a variable or a
constant of Common Lisp's; or, where GLOBAL, any name of Common Lisp's,
which a program can't define there either."
  (when (and global (keywordp name))
    (refuse 'malformed-form form
            "~S is a keyword, which is itself and can't be a variable. ~
             Call it something else."
            name))
  (let ((own (lisp-own name)))
    (when (and own (or global (constantp own) (boundp own)))
      (refuse 'malformed-form form
              "~A is a ~A of Common Lisp's, and can't be a variable ~:[~;of ~
               the whole program ~]here. Call it something else."
              name
              (if (or (constantp own) (boundp own))
                  (if (constantp own) "constant" "variable")
                  (lisp-kind own))
              (and global (not (or (constantp own) (boundp own))))))))

(defun check-function-name (name form)
  "Refuse NAME, or the NAME of (SETF NAME), as a function or macro of the
program's, if it is a name of Common Lisp's: a program can't define one
there either."
  (let* ((name (if (consp name) (second name) name))
         (own (lisp-own name)))
    (when own
      (refuse 'malformed-form form
              "~A is a ~A of Common Lisp's, and can't be defined here. ~
               Call it something else."
              name
              (cond ((special-operator-p own) "special form")
                    ((macro-function own) "macro")
                    ((fboundp own) "function")
                    (t (lisp-kind own)))))))

(defun check-type-name (name form)
  "Refuse NAME as a type of the program's, if it is a name of Common
Lisp's."
  (let ((own (lisp-own name)))
    (when own
      (refuse 'malformed-form form
              "~A is a ~A of Common Lisp's, and can't be defined here. ~
               Call it something else."
              name
              (if (or (lisp-type-p own)
                      (member own '(mod eql and or not member satisfies values)))
                  "type"
                  (lisp-kind own))))))

(defmacro define-macro (name lambda-list &body body)
  "A macro of the language, written as DEFMACRO writes one."
  (let ((form (gensym "FORM")))
    `(setf (gethash ,(string name) *macros*)
           (lambda (,form)
             (with-parts ,lambda-list ((rest ,form) ,form) ,@body)))))

(defmacro define-function-macro (name lambda-list &body body)
  "A function of the language that is written as a macro: what it becomes
works out each of its arguments, once."
  `(progn (setf (gethash ,(string name) *functions*) t)
          (define-macro ,name ,lambda-list ,@body)))

(defstruct primitive-info
  name
  least most      ; how few arguments, and how many: MOST is NIL for any number
  typer           ; function of the node: unifies, and sets the node's type
  folder          ; function of the list of the arguments' values, or NIL if it can't be worked out
  generator       ; function of the node, in codegen.lisp
  tester          ; function of the node, a label and a sense, or NIL
  pure-p          ; whether it only works a value out
  stops-p         ; whether it may stop the program, so that it is worked
                  ; out even where what it gives is not wanted
  spreader        ; function of the operator and the arguments, for when
                  ; there aren't LEAST of them: the form that means the
                  ; same, and whether there is one
  teller          ; function of the node, which gives its value and whether
                  ; that is known, whatever is known of its arguments
  hold-all-p      ; whether every argument must be at rest before it starts
  takes           ; what it does with each argument that is a pointer:
                  ; :BORROW, :TAKE, which keeps it, or :MUTATE; the last
                  ; of the list serves for any arguments after it
  gives)          ; what its value is, if a pointer: :FRESH, or :BORROW,
                  ; which is part of its first argument

(defun in-turn (operator arguments)
  "(op a b c) as (op (op a b) c)."
  (reduce (lambda (a b) (list operator a b)) arguments))

(defun any-number (identity)
  "The spreader of an operator that takes any number of arguments, and is
IDENTITY of none."
  (lambda (operator arguments)
    (values (case (length arguments)
              (0 identity)
              (1 (first arguments))
              (t (in-turn operator arguments)))
            t)))

(defun one-or-more (from)
  "The spreader of an operator that takes one argument or more, and with
one is that taken from FROM: as (- x) is (- 0 x)."
  (lambda (operator arguments)
    (case (length arguments)
      (0 (values nil nil))
      (1 (values (list operator from (first arguments)) t))
      (t (values (in-turn operator arguments) t)))))

(defvar *primitives* (make-hash-table :test #'equal))

(defmacro define-primitive (name (least &optional (most least)) &rest options)
  `(setf (gethash ,name *primitives*)
         (make-primitive-info :name ,name :least ,least :most ,most ,@options)))

(defun primitive-info (name) (gethash name *primitives*))

(defstruct definer
  name            ; the word, as a string
  function        ; of the form, and whether it is the library's
  (least 0)       ; how many parts the form has at least, after the word
  named-p         ; whether the first of them is a symbol that names it
  kind)           ; what tells one definition from another of the same
                  ; name: the word, unless this says otherwise. A DEFVAR
                  ; and a DEFCONSTANT of one name are the same "VALUE".
                  ; :WHOLE is for a form that has no name: a DECLAIM.

(defvar *definers* (make-hash-table :test #'equal)
  "The forms that define, each of which puts itself here: name -> DEFINER.")

(defmacro define-definer (name-and-options (form library-p) &body body)
  "What the form that begins with the word NAME does, outside a function.
NAME-AND-OPTIONS is the name, or (name . options), the options being the
slots of DEFINER."
  (destructuring-bind (name &rest options)
      (if (listp name-and-options) name-and-options (list name-and-options))
    `(setf (gethash ,name *definers*)
           (make-definer :name ,name
                         :function (lambda (,form ,library-p)
                                     (declare (ignorable ,library-p))
                                     ,@body)
                         ,@options))))

(defun definer (word)
  "The DEFINER of the symbol WORD, if it is a word that defines."
  (and (symbolp word) (gethash (symbol-name word) *definers*)))

(defun define-with (definer form library-p)
  "Do what DEFINER does with FORM, if FORM has the parts it takes."
  (unless (and (>= (length (rest form)) (definer-least definer))
               (or (not (definer-named-p definer))
                   (and (second form) (symbolp (second form)))))
    (refuse 'malformed-form form "~A is not written with the parts it takes."
            (first form)))
  (funcall (definer-function definer) form library-p))

;;; --- Conversion ---------------------------------------------------------

(defvar *depth* 0 "How many forms deep the form being converted is.")

(defun convert (form &optional (context :value))
  "The node for FORM. CONTEXT is :VALUE, where its value is used as it is;
:ANY, where it is given to a place, and may be a number or NIL; :TEST,
where it is only tested, and may be one too; or :EFFECT, where it is not
wanted."
  (let* ((*depth* (1+ *depth*))
         (node (progn
                 (when (> *depth* *deepest*)
                   (refuse 'malformed-form nil
                           "Something here is nested more than ~D deep, with ~
                            what macros and inline functions put in place: ~
                            that is deeper than the compiler follows."
                           *deepest*))
                 (convert-form form context))))
    (cond ((not (eq context :value)) node)
          ;; What is known now to be a number or NIL, as a variable that
          ;; is declared one is: it is the number, or the program stops.
          ((maybe-type-p (node-type node))
           (make-primitive :name "%NUMBER" :arguments (list node) :form form
                           :type (second (prune (node-type node)))))
          (t (oblige node form)
             node))))

(defun convert-form (form context)
  (cond ((and (consp form) (eq (first form) *held*))
         (let ((node (convert (third form))))
           (unify (second form) (node-type node) (third form))
           node))
        ((integerp form)
         (check-number-fits form form)
         (constant form (make-integer-tvar form) form))
        ((null form) (nil-node form))
        ((eq form t) (constant 1 :boolean form))
        ((characterp form) (not-built form "Characters are"))
        ((keywordp form)
         (refuse 'malformed-form form "A keyword has no value here."))
        ;; What is only tested is read as it is.
        ((symbolp form) (if (eq context :test)
                            (convert-variable form)
                            (narrowed (convert-variable form) form)))
        ((stringp form) (not-built form "Strings are"))
        ((atom form) (refuse 'malformed-form form "This can't be compiled."))
        ((not (proper-list-p form))
         (refuse 'malformed-form form "A form has to be a list that ends."))
        ((consp (first form))
         (if (named-p (first (first form)) "LAMBDA")
             ;; A call to a LAMBDA written in place is a LET.
             (with-parts (parameters &rest body) ((rest (first form)) form)
               (check-lambda-parameters parameters form)
               (unless (= (length parameters) (length (rest form)))
                 (refuse 'malformed-form form
                         "The LAMBDA takes ~D argument~:P, and is given ~D."
                         (length parameters) (length (rest form))))
               (convert `(let ,(mapcar #'list parameters (rest form)) ,@body)
                        context))
             (refuse 'malformed-form form "~S is not a function." (first form))))
        (t (convert-compound form context))))

(defun check-lambda-parameters (parameters form &optional (library (library-code-p)))
  "Refuse FORM unless PARAMETERS are what a LAMBDA can take: names, each
once. It takes none that can be left out or are given by name. LIBRARY is
whether the LAMBDA came with the language."
  (unless (proper-list-p parameters)
    (refuse 'malformed-form form "The parameters of a LAMBDA are a list of names."))
  (loop for (parameter . more) on parameters
        do (cond ((not (and parameter (symbolp parameter) (not (eq parameter t))
                            (not (keywordp parameter))))
                  (refuse 'malformed-form form
                          "~S can't be a parameter of a LAMBDA." parameter))
                 ((and (not library)
                       (progn (check-variable-name parameter form)
                              (check-not-global parameter form "a parameter"))))
                 ((member (symbol-name parameter)
                          '("&OPTIONAL" "&KEY" "&REST" "&BODY" "&AUX"
                            "&ALLOW-OTHER-KEYS" "&WHOLE" "&ENVIRONMENT")
                          :test #'string=)
                  (refuse 'not-built form
                          "A LAMBDA takes only parameters that are always given: ~
                           ~A is not built for it yet."
                          parameter))
                 ((member parameter more)
                  (refuse 'malformed-form form
                          "~A is a parameter of this LAMBDA twice." parameter)))))

(defun convert-body (forms context &optional form)
  "FORMS in turn, as one node. The value is the last one's."
  (cond ((null forms) (nil-node form))
        ((null (rest forms)) (convert (first forms) context))
        (t (let ((nodes (let ((*narrowed* *narrowed*))
                          (loop for (each . more) on forms
                                collect (let ((node (convert each (if more :effect context))))
                                          (narrow-after node)
                                          node)))))
             (make-series :forms nodes :form form
                            :type (node-type (first (last nodes))))))))

(defun convert-variable (name)
  (let ((local (cdr (assoc name *vars*))))
    (unless local (check-not-left-out name))
    (cond (local (make-reference :var local :type (var-type local) :form name))
          ;; In a LAMBDA that is kept, a variable of the function round it
          ;; is read from the closure's block.
          ((captured-variable name))
          ;; A parameter of an inline function that was given a function,
          ;; passed on as a value.
          ((assoc name *function-values*)
           (let ((given (second (assoc name *function-values*)))
                 (declared (cdr (assoc name *function-types*))))
             (when (function-name-p given)
               (refuse 'not-built name
                       "~A was given a function that SETF calls, which ~
                        can't be kept or passed on as a value yet."
                       name))
             ;; As a value too, it is of the type the parameter was
             ;; declared to have. A LAMBDA is kept here, and is a closure
             ;; of what was in scope where it was written.
             (let ((node (if (and given (symbolp given))
                             (convert (list 'function given))
                             (destructuring-bind
                                 (vars tags blocks functions inlining types
                                  closure left-out library)
                                 (cddr (assoc name *function-values*))
                               (let ((*vars* vars)
                                     (*tags* tags)
                                     (*blocks* blocks)
                                     (*function-values* functions)
                                     (*function-types* types)
                                     (*inlining* inlining)
                                     (*library-code* library)
                                     (*closure* closure)
                                     (*left-out-of* left-out))
                                 (keep-lambda given))))))
               (when declared
                 (hold-value-to-type node declared name))
               node)))
          ((gethash name (program-globals *program*))
           (let ((var (gethash name (program-globals *program*))))
             (make-reference :var var :type (var-type var) :form name)))
          ((known (program-constants *program*) name)
           (funcall (known (program-constants *program*) name) name))
          ((known (program-globals *program*) name)
           (let ((var (known (program-globals *program*) name)))
             (make-reference :var var :type (var-type var) :form name)))
          (*left-out-of* (refuse-unknown-left-out name))
          (t (refuse 'unknown-name name "There is no variable ~A." name)))))

(defvar *own-package* (find-package '#:xo-lisp)
  "The package the compiler is written in, and so the one its own words,
whose names begin with %, are symbols of.")

(defun convert-own-word (form context)
  "Convert FORM, whose head is a word of the compiler's own. It is apart
from CONVERT-COMPOUND so that the handler is not on the stack of every
form that is gone down into."
  (let* ((head (first form))
         (name (symbol-name head)))
    (handler-case
        (if (gethash name *specials*)
            (funcall (gethash name *specials*) form context)
            (convert-primitive (gethash name *primitives*) form))
      (xo-lisp-error (condition) (error condition))
      (error ()
        (refuse 'unknown-function form
                "~A is a word of the compiler's own, and is not written ~
                 this way."
                head :about head)))))

(defun convert-compound (form context)
  (let* ((head (first form))
         (program *program*)
         (*within* form))
    (unless (symbolp head)
      (refuse 'malformed-form form "~S is not a function." head))
    (let ((name (symbol-name head)))
      (cond
        ;; What the program defined comes before what the language has.
        ((gethash head (program-functions program))
         (convert-call (gethash head (program-functions program)) form context))
        ((gethash head (program-macros program))
         (let ((*expansions* (1+ *expansions*)))
           (convert (expand (gethash head (program-macros program)) form) context)))
        ((and (plusp (length name)) (char= #\% (char name 0))
              (or (gethash name *specials*) (gethash name *primitives*)))
         ;; One of the compiler's own words, which the language's macros
         ;; write and a program has no call to: it would reach past what
         ;; the words of the language look at first. The compiler's own
         ;; are the symbols it wrote, and a program's are another's of
         ;; the same name.
         (unless (or (eq head (find-symbol name *own-package*))
                     ;; The two it made for itself, in no package.
                     (eq head *left-out*)
                     (eq head *closure-number*))
           (refuse 'unknown-function form
                   "~A is a word of the compiler's own, and can't be written ~
                    in a program."
                   head :about head))
         (convert-own-word form context))
        ((gethash name *specials*)
         (funcall (gethash name *specials*) form context))
        ((gethash name *macros*)
         (convert (expand (gethash name *macros*) form) context))
        ((gethash name *primitives*)
         (convert-primitive (gethash name *primitives*) form))
        ((known (program-macros program) head)
         (let ((*expansions* (1+ *expansions*)))
           (convert (expand (known (program-macros program) head) form) context)))
        ((known (program-functions program) head)
         (convert-call (known (program-functions program) head) form context))
        (t (refuse 'unknown-function form "There is no function ~A." head
                   :about head))))))

(defun expand (expander form)
  "What the macro EXPANDER makes of FORM."
  (when (> *expansions* 200)
    (refuse 'malformed-form form
            "The macro ~A goes on expanding for ever." (first form)))
  (count-expansion form)
  (let ((made (handler-case (funcall expander form)
                (xo-lisp-error (condition) (error condition))
                (error (condition)
                  (refuse 'malformed-form form "The macro ~A can't take this: ~A"
                          (first form) condition)))))
    (unless (small-enough-p made)
      (refuse 'malformed-form nil
              "What the macro ~A makes holds itself, is nested too deep, or ~
               is far too big for a program."
              (first form)))
    made))

;;; --- Calls --------------------------------------------------------------

(defun convert-call (fn form context)
  ;; Arguments given by name are worked out in the order they are written,
  ;; and after those before them, which are given by where they are.
  (let* ((positional (min (+ (length (fn-required fn)) (length (fn-optional fn)))
                          (length (rest form))))
         (given (and (fn-key fn) (nthcdr positional (rest form)))))
    (when (and given (evenp (length given))
               (notevery (lambda (value) (or (at-rest-p value) (function-form-p value)))
                         (loop for (nil value) on given by #'cddr collect value)))
      (return-from convert-call
        (convert (stands-for
                  (in-written-order
                   ;; Each of those given by where it is, as if by a name:
                   ;; the name is not looked at.
                   (append (loop for value in (rest form)
                                 repeat positional
                                 append (list nil value))
                           given)
                   (lambda (given)
                     (stands-for
                      (cons (first form)
                            (append (loop for (nil value) on given by #'cddr
                                          repeat positional
                                          collect value)
                                    (nthcdr (* 2 positional) given)))
                      form))
                   (fn-inline-p fn))
                  form)
                 context))))
  (let ((arguments (match-arguments fn (rest form) form)))
    (if (and (fn-inline-p fn) (not (member fn *inlining*)))
        (inline-call fn arguments form context)
        (let ((nodes (mapcar (lambda (argument) (convert argument :any))
                             arguments)))
          (make-call :fn fn :form form :type (fn-result fn)
                     :arguments
                     (loop for node in nodes
                           for parameter in (fn-parameters fn)
                           collect (flow-to node parameter (node-form node))))))))

(defun function-form-p (form)
  "Whether FORM is a function written out: #'name, a LAMBDA, or a parameter
that was given one."
  (or (and (consp form) (eq (first form) *held*) (function-form-p (third form)))
      ;; One that is not written as it has to be is no function, and is
      ;; refused as the form it is.
      (and (proper-list-p form) (symbolp (first form))
           (or (and (named-p (first form) "FUNCTION") (= 2 (length form)))
               (and (named-p (first form) "LAMBDA") (rest form))))
      (and (symbolp form) (not (assoc form *vars*))
           (assoc form *function-values*) t)))

(defun left-out-of (function)
  "The function that FUNCTION, a LAMBDA, is written in as the value of a
parameter left out, and whether it is such a value. See LEFT-OUT."
  (let ((body (and (proper-list-p function) (first (last function)))))
    (if (and (consp body) (eq (first body) *left-out*))
        (values (second body) t)
        (values nil nil))))

(defun lambda-library-p (function)
  "Whether FUNCTION, a LAMBDA come to here, came with the language. One
that is the value of a parameter left out is written into the call, where
the call is, and is of the function that has the parameter."
  (multiple-value-bind (fn left-out-p) (left-out-of function)
    (if left-out-p
        (and (fn-p fn) (fn-library-p fn))
        *library-code*)))

(defun capture (form)
  "The function FORM, with what is in scope where it is written."
  (cond
    ((symbolp form) (rest (assoc form *function-values*)))
    ((eq (first form) *held*) (capture (third form)))
    (t
     (let ((function (if (named-p (first form) "FUNCTION") (second form) form)))
       (list function
             *vars* *tags* *blocks* *function-values* *inlining*
             *function-types* *closure* *left-out-of*
             (lambda-library-p function))))))

(defun undeclare (declaration names)
  "DECLARATION as it applies where an inline function is put in place: with
nothing of who owns what, which is the caller's to say, and no types for
NAMES, the parameters that were given a function and so are no variables.
NIL if nothing of it is left."
  (cond ((not (and (consp declaration) (proper-list-p declaration)))
         declaration)
        ((named-p (first declaration) "OWNED" "MUTABLE") nil)
        (t (let* ((typed (named-p (first declaration) "TYPE"))
                  (head (if typed 2 1)))
             (if (or typed (type-spec-p (first declaration)))
                 (let ((left (remove-if (lambda (name) (member name names))
                                        (nthcdr head declaration))))
                   (and (or left (null (nthcdr head declaration)))
                        (append (subseq declaration 0 (min head (length declaration)))
                                left)))
                 declaration)))))

(defun check-given-functions (declarations functions form)
  "Hold each function with a name that an inline function was given to the
type DECLARATIONS say its parameter has. Gives back (name . type) for each
parameter that was given a function and has a type declared: a LAMBDA is
held to it where it is put in place."
  (let ((types '()))
    (dolist (declaration declarations)
      (when (and (consp declaration) (proper-list-p declaration)
                 (or (named-p (first declaration) "TYPE")
                     (type-spec-p (first declaration))))
        (let* ((typed (named-p (first declaration) "TYPE"))
               (spec (if typed (second declaration) (first declaration))))
          (dolist (name (if typed (cddr declaration) (rest declaration)))
            (when (assoc name functions)
              (let* ((type (parse-type spec declaration))
                     (given (second (assoc name functions)))
                     (fn (and given (symbolp given)
                              (or (gethash given (program-functions *program*))
                                  (known (program-functions *program*) given)))))
                (unless (and (consp type) (eq (first type) :function))
                  (refuse 'type-mismatch form
                          "~A is given a function here, and is declared to be ~A."
                          name (type-words type) :found (type-words type)))
                ;; Said twice, it has to be the same both times.
                (when (assoc name types)
                  (unify (cdr (assoc name types)) type declaration))
                (push (cons name type) types)
                ;; A function put in place has no types of its own to
                ;; hold: each call of it is held, where it is made.
                ;; Nor is one with parameters that can be left out held
                ;; here: how many it is given is for each call to say.
                (when (and fn (not (fn-inline-p fn)))
                  (hold-to-type fn type name form))))))))
    types))

(defun hold-to-type (fn type name form)
  "Hold FN, a function that is called where it is, to TYPE, which the
parameter NAME it is given to is declared to have."
  (let* ((count (length (second type)))
         (required (length (fn-required fn)))
         (positional (append (fn-required fn) (mapcar #'first (fn-optional fn)))))
    ;; Parameters that can be left out may be given or not.
    (unless (and (<= required count)
                 (or (fn-key fn) (<= count (length positional))))
      (refuse 'type-mismatch form
              "~A is declared to take ~D argument~:P, and ~A, which it is ~
               given, takes ~:[~D~;~:*~D to ~D~]~:[~; or more~]."
              name count (fn-name fn)
              (and (not (fn-key fn)) (/= required (length positional)) required)
              (if (fn-key fn) required (length positional))
              (fn-key fn)))
    (loop for parameter in positional
          for wanted in (second type)
          do (unify wanted (var-type parameter) form))
    ;; One declared to give nothing may be given one that gives something,
    ;; which is then not used.
    (unless (eq (third type) :void)
      (unify (third type) (fn-result fn) form))))

(defun inline-call (fn arguments form context)
  "The body of FN in place of a call to it: a LET of its parameters. A
parameter that is given a function is not a variable: FUNCALL of it puts
the function in place."
  (count-expansion form)
  (let* ((types '())
         (functions (loop for parameter in (fn-parameters fn)
                          for argument in arguments
                          when (function-form-p argument)
                            collect (cons (var-name parameter) (capture argument))))
         (vars (loop for parameter in (fn-parameters fn)
                     for argument in arguments
                     unless (function-form-p argument)
                       collect (make-var :name (var-name parameter) :kind :local
                                         :fn *fn* :init (convert argument :any)
                                         :ownership (var-ownership parameter)))))
    (loop for (nil given) in functions
          do (when (and given (symbolp given))
               (check-given-is-function given form)))
    (setf types (check-given-functions (fn-declarations fn) functions form))
    ;; A function passed on by a parameter that had a type keeps it, and
    ;; a type this function declares for it has to be the same one.
    ;; So has what the call it is an argument of declares that argument
    ;; to be.
    (loop for parameter in (fn-parameters fn)
          for argument in arguments
          do (when (assoc (var-name parameter) functions)
               (let* ((held (and (consp argument) (eq (first argument) *held*)))
                      (written (if held (third argument) argument))
                      (others (append
                               (and held
                                    (progn (given-as-function written (second argument) form)
                                           (list (second argument))))
                               (and (symbolp written)
                                    (assoc written *function-types*)
                                    (list (cdr (assoc written *function-types*))))))
                      (own (cdr (assoc (var-name parameter) types))))
                 (dolist (other others)
                   (if own
                       ;; One declared here to give nothing may be one
                       ;; that was declared to give something.
                       (let ((mine (resolve own)) (theirs (resolve other)))
                         (if (and (consp mine) (eq (first mine) :function)
                                  (eq (third mine) :void)
                                  (consp theirs) (eq (first theirs) :function))
                             (unify own (list :function (second theirs) :void) form)
                             (unify own other form))
                         ;; What it was declared to give before, it still
                         ;; has to give, though that is not used here.
                         (let ((before (result-held other))
                               (table (program-inherited *program*)))
                           (when (and before (consp mine) (eq (third mine) :void))
                             (if (gethash own table)
                                 (unify (gethash own table) before form)
                                 (setf (gethash own table) before)))))
                       (progn (setf own other)
                              (push (cons (var-name parameter) own) types)))))))
    (declare-variables (loop for declaration in (fn-declarations fn)
                             for kept = (undeclare declaration (mapcar #'first functions))
                             when kept collect kept)
                       vars form)
    (loop for var in vars
          do (setf (var-init var)
                   (flow-to (var-init var) var (node-form (var-init var)))))
    (let ((body (let ((*outside* (append *vars* *outside*))
                      (*vars* (mapcar (lambda (var) (cons (var-name var) var)) vars))
                      (*tags* '())
                      (*blocks* '())
                      (*function-values* functions)
                      (*function-types* types)
                      (*inlining* (cons fn *inlining*))
                      (*library-code* (fn-library-p fn))
                      ;; A value for a parameter left out, which this may
                      ;; be put in place for, is not what is written here.
                      (*left-out-of* nil)
                      ;; Nor are the variables a closure could capture
                      ;; where the call is written.
                      (*closure* nil))
                  (convert-block (block-name fn) (fn-source fn) context form
                                 :whole-p t))))
      (if vars
          (make-binding :vars vars :body body :form form :type (node-type body))
          body))))

(defun block-name (fn)
  (let ((name (fn-name fn)))
    (if (consp name) (second name) name)))

(defun convert-function (fn &optional (context :value))
  "Convert the body of FN, which is compiled as a function of its own. In
the context :EFFECT nothing comes of what its body gives."
  (unless (fn-converted-p fn)
    (setf (fn-converted-p fn) t)
    (let ((*fn* fn)
          (*definition* (fn-name fn))
          (*place* (fn-place fn))
          (*vars* (mapcar (lambda (var) (cons (var-name var) var))
                          (fn-parameters fn)))
          (*outside* '())
          (*tags* '()) (*blocks* '()) (*inlining* (list fn))
          (*library-code* (fn-library-p fn))
          (*narrowed* '()))
      (let ((body (convert-block (block-name fn) (fn-source fn)
                                 (if (eq context :effect) :effect :any)
                                 (fn-name fn) :whole-p t)))
        (unless (eq context :effect)
          (setf body (flow body (fn-result fn) (fn-result-null fn)
                           (node-form body))))
        (setf (fn-body fn) body)))))

(defun convert-primitive (info form)
  (let* ((name (primitive-info-name info))
         (arguments (rest form))
         (count (length arguments)))
    ;; (+ a b c) is (+ (+ a b) c), and so on.
    (when (and (primitive-info-spreader info)
               (/= count (primitive-info-least info)))
      (multiple-value-bind (spread found)
          (funcall (primitive-info-spreader info) (first form) arguments)
        (when found
          (return-from convert-primitive (convert spread)))))
    (unless (and (>= count (primitive-info-least info))
                 (or (null (primitive-info-most info))
                     (<= count (primitive-info-most info))))
      (refuse 'malformed-form form "~A takes ~D argument~:P~@[ to ~D~], and is given ~D."
              (first form) (primitive-info-least info)
              (and (primitive-info-most info)
                   (/= (primitive-info-most info) (primitive-info-least info))
                   (primitive-info-most info))
              count))
    ;; NIL is compared with by asking whether the other is NIL.
    (when (and (string= name "EQ") (= count 2) (member nil arguments))
      (return-from convert-primitive
        (convert (stands-for `(not ,(if (null (first arguments))
                                        (second arguments)
                                        (first arguments)))
                             form))))
    (let ((node (make-primitive
                 :name name :form form
                 :arguments (if (string= name "NOT")
                                ;; A test, of what may be a number or NIL.
                                (mapcar (lambda (argument) (convert argument :test))
                                        arguments)
                                (mapcar #'convert arguments)))))
      ;; POP takes the variable itself, which holds a list, whatever a
      ;; test has found of it.
      (when (string= name "%POP")
        (setf (primitive-arguments node)
              (mapcar (lambda (argument)
                        (if (and (primitive-p argument)
                                 (string= "%VALUE" (primitive-name argument)))
                            (first (primitive-arguments argument))
                            argument))
                      (primitive-arguments node))))
      (funcall (primitive-info-typer info) node)
      ;; What is made of numbers written out is worked out here, as a
      ;; number of whatever size it comes to: (+ 250 10) is 260.
      (if (and (primitive-info-folder info)
               (primitive-arguments node)
               (every #'written-number-p (primitive-arguments node))
               (unsettled-integer-p (node-type node)))
          (multiple-value-bind (value known)
              (funcall (primitive-info-folder info)
                       (mapcar #'literal-value (primitive-arguments node)))
            (if (and known (integerp value))
                (constant value (make-integer-tvar value) form)
                node))
          node))))

(defun unsettled-integer-p (type)
  "Whether TYPE is an integer of no settled size yet."
  (let ((type (prune type)))
    (and (tvar-p type) (eq :int (tvar-kind type)))))

(defun written-number-p (node)
  "Whether NODE is a number as it was written, of no settled size."
  (and (literal-p node) (unsettled-integer-p (node-type node))))

;;; --- The core forms -----------------------------------------------------

(define-special "QUOTE" (form context)
  (with-parts (thing) ((rest form) form)
    (cond ((or (integerp thing) (null thing) (eq thing t)) (convert thing))
          (t (convert-quoted thing form)))))

(define-special "PROGN" (form context)
  (convert-body (rest form) context form))

;;; --- A number or NIL ------------------------------------------------------
;;;
;;; Whether a value may be NIL is kept apart from its type. A place, which
;;; is a variable, a parameter, what a function gives back, or what an IF
;;; or a BLOCK gives, may hold NIL if anything given to it may be NIL: that
;;; is an NVAR, which is told by each thing given to the place. The types
;;; are worked out as if NIL were not there. When the whole program has
;;; been converted, a place whose type is a number and that may hold NIL
;;; is a number or NIL, (:MAYBE number): SETTLE-NUMBERS-OR-NIL, in
;;; compile.lisp. Until then only what is declared one is of that type.
;;;
;;; A value that may be NIL is refused where it is used as a number: it is
;;; converted for its value, and not given to a place or tested.

(defun be-direct (nvar)
  "NVAR's place is given NIL, or what is a number or NIL by what it is,
and so is every place it is given to: see SETTLE-NUMBER-PLACES."
  (unless (nvar-direct-p nvar)
    (setf (nvar-direct-p nvar) t)
    (mapc #'be-direct (nvar-to nvar))
    (mapc #'be-direct (nvar-direct-to nvar))))

(defun may-be-nil (nvar)
  "NVAR's place may hold NIL, and so may every place it is given to."
  (unless (nvar-state nvar)
    (setf (nvar-state nvar) t)
    (mapc #'may-be-nil (nvar-to nvar))))

(defun place-null (var)
  "Whether VAR may hold NIL: T, or the NVAR that says."
  (if (maybe-type-p (var-type var)) t (var-null var)))

(defun null-of (node)
  "Whether what NODE gives may be NIL: NIL if not, T if so, or the NVAR
that says."
  (cond ((maybe-type-p (node-type node)) t)
        ;; What gives only NIL, as a TAGBODY that comes to its end does.
        ((nil-type-p (node-type node)) t)
        (t (typecase node
             (reference (place-null (reference-var node)))
             (moved (place-null (moved-var node)))
             (call (fn-result-null (call-fn node)))
             (binding (null-of (binding-body node)))
             (series (and (series-forms node)
                          (null-of (first (last (series-forms node))))))
             ;; What a SETQ gives is what was given to the variable, and
             ;; not whatever else the variable may hold.
             (assignment
              (let ((value (assignment-value node)))
                (if (and (primitive-p value) (string= "%FLOW" (primitive-name value)))
                    (let ((given (first (primitive-arguments value))))
                      (cond ((nil-type-p (node-type given)) t)
                            ;; The first of a list is NIL if the variable
                            ;; turns out to hold a number or NIL.
                            ((first-of-list-p given)
                             (place-null (assignment-var node)))
                            (t (null-of given))))
                    (null-of value))))
             ;; What is given to a place may be NIL as the place may. A
             ;; variable read where a test found it a number may be, if
             ;; the test turns out not to hold: see CHECK-NARROWED.
             (primitive (if (member (primitive-name node) '("%FLOW" "%VALUE")
                                    :test #'string=)
                            (primitive-data node)
                            (node-null node)))
             (t (node-null node))))))

(defun null-p (null)
  "Whether NULL, as NULL-OF gives it, has turned out to say NIL may be."
  (if (nvar-p null)
      ;; What is declared a number is one, whatever it is given: what it
      ;; is given is looked at as the program runs.
      (and (nvar-state null) (not (nvar-declared-p null)))
      null))

(defun oblige (node form)
  "What NODE gives is used as it is at FORM, and not tested or given to a
place: if it turns out to be a number or NIL, the program is refused."
  (when (null-of node)
    (push (list node form *definition* *place*) (program-obliged *program*))))

(defun flow (value type null form)
  "The node VALUE as it is given, at FORM, to a place of TYPE. NULL says
whether the place may hold NIL: an NVAR that is to be told, T if it may,
NIL if it never may."
  (let* ((found (prune (node-type value)))
         (nil-p (nil-type-p found)))
    (cond ((null null)
           (unify type (node-type value) form)
           (oblige value form)
           value)
          (t
           ;; NIL says nothing of the type of the place: it is given to
           ;; one that holds a number as it is to one that holds a list.
           (unless nil-p
             (let ((wanted (prune type)))
               (unify (if (maybe-type-p wanted) (second wanted) type)
                      (if (maybe-type-p found) (second found) (node-type value))
                      form)))
           ;; The first of a list of numbers is NIL if the list is empty,
           ;; which matters to a place that is tested: see SETTLE-FIRSTS.
           (when (and (nvar-p null) (first-of-list-p value))
             (push (list null type form) (program-firsts *program*)))
           (when (and nil-p (nvar-p null)) (setf (nvar-nil-given-p null) t))
           (when (nvar-p null)
             (let ((from (if nil-p t (null-of value))))
               (cond ((eq from t)
                      (be-direct null)
                      (may-be-nil null))
                     ((nvar-p from)
                      ;; Kept though FROM is known to hold NIL by now:
                      ;; how it comes to may be told yet.
                      (push null (nvar-to from))
                      (when (nvar-direct-p from) (be-direct null))
                      (when (nvar-state from) (may-be-nil null))))))
           (cond ((narrowable-p type) (flow-in value type null))
                 ;; A place that holds what NIL is one of, as a list.
                 (t (when nil-p (unify type (node-type value) form))
                    value))))))

(defun flow-in (value type null)
  "VALUE as what is given to a place of TYPE, which may hold NIL as NULL
says. Where VALUE is a LET or a PROGN that ends in the first of a list,
it is what the LET ends in that is given: the LET may own the list, and
frees it once the first is read, when there is no telling a number from
none."
  (flet ((given (node)
           (make-primitive :name "%FLOW" :arguments (list node)
                           :type type :data null :form (node-form node))))
    (cond ((not (first-of-list-p value)) (given value))
          ((binding-p value)
           (setf (binding-body value) (flow-in (binding-body value) type null)
                 (node-type value) type)
           value)
          ((series-p value)
           (let ((last (last (series-forms value))))
             (setf (first last) (flow-in (first last) type null)
                   (node-type value) type))
           value)
          (t (given value)))))

(defun first-of-list-p (node)
  "Whether NODE gives the CAR of a list, or what is popped from one."
  (typecase node
    (primitive (and (member (primitive-name node) '("CAR" "%POP") :test #'string=) t))
    (binding (first-of-list-p (binding-body node)))
    (series (and (series-forms node)
                 (first-of-list-p (first (last (series-forms node))))))))

(defun flow-to (value var form)
  (flow value (var-type var) (place-null var) form))

;;; A variable of the function's own that a test has found not to be NIL
;;; is read as the number it is, where the test has come out that way.
;;; That holds for good only if the variable is never given NIL, or what
;;; may be NIL, but for what it starts as: so it is known only when the
;;; whole program has been seen, and a reading is refused then if it does
;;; not hold.

(defun narrowable-p (type)
  "Whether a variable of TYPE, so far, may turn out to hold a number or
NIL."
  (let ((type (prune type)))
    (or (tvar-p type) (maybe-type-p type) (number-type-p type))))

(defun narrowed (node form)
  "NODE, a variable read at FORM, as the number it is if it is one of
those found not to be NIL here."
  (let ((entry (and (reference-p node) (assoc (reference-var node) *narrowed*))))
    (cond ((and entry (narrowable-p (node-type node)))
           (let ((var (reference-var node))
                 (type (prune (node-type node))))
             (let ((read (make-primitive :name "%VALUE" :arguments (list node)
                                         :form form :data (make-nvar)
                                         :type (if (maybe-type-p type)
                                                   (second type)
                                                   (node-type node)))))
               (push (list var (cdr entry) form *definition* *place* read)
                     (program-narrowed *program*))
               read)))
          (t node))))

;;; Which variables are not NIL where a test has come out true, and which
;;; where it has come out false. Each is (var . through): THROUGH are the
;;; variables whose first values were looked at to know it, which holds
;;; only if they are never given another. :ALL is every variable, of a
;;; test that can't come out that way.

(defun all-of (one other)
  (cond ((or (eq one :all) (eq other :all)) :all)
        (t (append one other))))

(defun in-both (one other)
  (cond ((eq one :all) other)
        ((eq other :all) one)
        (t (loop for (var . through) in one
                 for same = (assoc var other)
                 when same collect (cons var (append through (cdr same)))))))

(defun read-of (node)
  "The variable that NODE is only the reading of, if it is."
  (cond ((reference-p node) (reference-var node))
        ((and (primitive-p node)
              (member (primitive-name node) '("%VALUE" "%FLOW") :test #'string=))
         (read-of (first (primitive-arguments node))))))

(defun tidy-not-nil (set)
  "SET, of (var . through), with each variable once and each of its
THROUGH once: any one way of knowing it will do."
  (if (eq set :all)
      :all
      ;; No more is kept than a function written by hand would need:
      ;; what is left out is only not known, and so tested again.
      (let ((seen '()) (count 0))
        (loop for (var . through) in set
              for few = (remove-duplicates through)
              unless (or (member var seen) (> (length few) 64) (>= count 128))
                collect (progn (push var seen) (incf count)
                               (cons var few))))))

(defun not-nil-by (test)
  "Two values: the variables that are not NIL where the node TEST is true,
and those that are not where it is false."
  (multiple-value-bind (then else) (not-nil-by-1 test)
    (values (tidy-not-nil then) (tidy-not-nil else))))

(defun not-nil-by-1 (test)
  (typecase test
    ;; What is always true is never false, and NIL never true.
    ;; Nothing is asked of its type that would settle it: a number that
    ;; is written may yet turn out one of 16 bits.
    (literal (cond ((eq t (node-null test)) (values :all '()))
                   ((number-type-p (node-type test)) (values '() :all))
                   ((eq :boolean (prune (node-type test)))
                    (if (eql 0 (literal-value test))
                        (values :all '())
                        (values '() :all)))
                   (t (values '() '()))))
    (reference
     (let ((var (reference-var test)))
       (when (nvar-p (var-null var)) (setf (nvar-tested-p (var-null var)) t))
       (if (member (var-kind var) '(:local :parameter))
           (if (var-init var)
               ;; It is true as what it was first given was, which is
               ;; worked out once.
               (multiple-value-bind (then else)
                   (values-list
                    (or (var-truth var)
                        (setf (var-truth var)
                              (multiple-value-list (not-nil-by (var-init var))))))
                 (flet ((through (set)
                          (if (eq set :all)
                              '()
                              (loop for (other . more) in set
                                    collect (list* other var more)))))
                   (values (cons (list var) (through then)) (through else))))
               (values (list (list var)) '()))
           (values '() '()))))
    (primitive
     (cond ((member (primitive-name test) '("%VALUE" "%FLOW") :test #'string=)
            (not-nil-by (first (primitive-arguments test))))
           ((string= "NOT" (primitive-name test))
            (multiple-value-bind (then else)
                (not-nil-by (first (primitive-arguments test)))
              (values else then)))
           (t (values '() '()))))
    (conditional
     (multiple-value-bind (test-then test-else) (not-nil-by (conditional-test test))
       (multiple-value-bind (then-then then-else) (not-nil-by (conditional-then test))
         (multiple-value-bind (else-then else-else) (not-nil-by (conditional-else test))
           ;; (if v v ...), as OR is: it is not false by that arm.
           (when (and (read-of (conditional-test test))
                      (eq (read-of (conditional-test test))
                          (read-of (conditional-then test))))
             (setf then-else :all))
           (values (in-both (all-of test-then then-then) (all-of test-else else-then))
                   (in-both (all-of test-then then-else) (all-of test-else else-else)))))))
    ;; A SETQ that is tested: what the variable is given is.
    (assignment
     (let ((null (var-null (assignment-var test))))
       (when (nvar-p null) (setf (nvar-tested-p null) t)))
     (values '() '()))
    (binding (if (binding-block-p test)
                 (values '() '())
                 (not-nil-by (binding-body test))))
    (series (if (series-forms test)
                (not-nil-by (first (last (series-forms test))))
                (values '() '())))
    (t (values '() '()))))

;;; After an IF one of whose arms surely goes elsewhere, what comes next
;;; is come to only by the other arm: (when (null x) (return 0)) and then
;;; x is a number.

(defun goes-elsewhere-p (node &optional within)
  "Whether NODE surely goes out of itself, by GO or RETURN-FROM, and never
comes to its end. WITHIN are the tags of its own that it may go to."
  (typecase node
    (jump (not (member (jump-label node) within)))
    (series (let ((forms (series-forms node)))
              (and forms (goes-elsewhere-p (first (last forms)) within))))
    (conditional (and (goes-elsewhere-p (conditional-then node) within)
                      (goes-elsewhere-p (conditional-else node) within)))
    ;; A BLOCK may be left by a RETURN-FROM to it, and so come to its end.
    (binding (and (not (binding-block-p node))
                  (goes-elsewhere-p (binding-body node) within)))
    (tags (let ((last (first (last (tags-items node)))))
            (and (node-p last)
                 (goes-elsewhere-p last (append (remove-if #'node-p (tags-items node))
                                                within)))))))

(defun narrow-after (node)
  "From here on in the forms that are converted in turn, the variables
that NODE has found not to be NIL for what comes after it."
  (loop (cond ((and (binding-p node) (not (binding-block-p node)))
               (setf node (binding-body node)))
              ((and (series-p node) (series-forms node))
               (setf node (first (last (series-forms node)))))
              (t (return))))
  (when (conditional-p node)
    (multiple-value-bind (then else) (not-nil-by (conditional-test node))
      (when (and (listp else) (goes-elsewhere-p (conditional-then node)))
        (setf *narrowed* (append else *narrowed*)))
      (when (and (listp then) (goes-elsewhere-p (conditional-else node)))
        (setf *narrowed* (append then *narrowed*))))))

(defun convert-narrowed (vars form context)
  "FORM converted where each of VARS, (var . through), has been found not
to be NIL."
  (let ((*narrowed* (if (eq vars :all) *narrowed* (append vars *narrowed*))))
    (convert form context)))

(defun byte-or-nil-p (type)
  "Whether TYPE, of a number, is of one that takes a byte: a number of
two bytes or NIL can't be held yet."
  (let ((type (prune type)))
    (if (tvar-p type)
        (or (<= 0 (tvar-low type) (tvar-high type) 255)
            (<= -128 (tvar-low type) (tvar-high type) 127))
        (and (member type '(:u8 :s8)) t))))

(define-special "IF" (form context)
  (unless (<= 2 (length (rest form)) 3)
    (refuse 'malformed-form form "IF takes a test, a form, and perhaps another."))
  (with-parts (test then &optional else) ((rest form) form)
    (let ((test (convert test :test))
          (inner (case context ((:effect :test) context) (t :any))))
      (multiple-value-bind (not-nil-then not-nil-else) (not-nil-by test)
        (let ((then (convert-narrowed not-nil-then then inner))
              (else (convert-narrowed not-nil-else else inner)))
          (if (eq context :effect)
              (make-conditional :test test :then then :else else :form form
                                :type :void)
              ;; What the IF gives is a place that each arm gives to.
              (let* ((type (make-tvar))
                     (null (make-nvar))
                     ;; The first arm first, so that the second is told
                     ;; of what it has to be.
                     (then (flow then type null form))
                     ;; Whether the other arm may give NIL, which is
                     ;; nothing to the IF if its test is never false: a
                     ;; number is not. That is known once the whole
                     ;; program has been read: see SETTLE-TESTED.
                     (other (make-nvar))
                     (else (flow else type other form)))
                ;; Given to the IF's own place, where it is given at all.
                (when (and (primitive-p else)
                           (string= "%FLOW" (primitive-name else)))
                  (setf (primitive-data else) null))
                (push null (nvar-direct-to other))
                (when (nvar-direct-p other) (be-direct null))
                (push (list test other null) (program-tested *program*))
                (make-conditional :test test
                                  :then then
                                  :else else
                                  :form form :type type :null null))))))))

(define-special "LET" (form context)
  (unless (and (rest form) (proper-list-p (second form)))
    (refuse 'malformed-form form "LET takes a list of variables, then forms."))
  (unless (library-code-p)
    (dolist (item (second form))
      (check-not-global (if (consp item) (first item) item) form
                        "a variable of a LET, or of a loop,")))
  (multiple-value-bind (declarations body) (parse-body (cddr form))
    (let ((vars (loop for item in (second form)
                      collect (with-parts (name &optional init &rest more)
                                  ((if (consp item) item (list item)) form)
                                (when (or more (not (symbolp name)) (null name)
                                          (keywordp name) (eq name t))
                                  (refuse 'malformed-form form
                                          "~S is not a variable and its value." item))
                                (check-variable-name name form)
                                (make-var :name name :kind :local :fn *fn*
                                          :init (convert init :any))))))
      (declare-variables declarations vars form)
      (dolist (var vars)
        (setf (var-init var)
              (flow-to (var-init var) var (node-form (var-init var)))))
      (let ((body (let ((*vars* (append (mapcar (lambda (var) (cons (var-name var) var))
                                                (reverse vars))
                                        *vars*)))
                    (convert-body body context form))))
        ;; Where what the LET gives is not wanted, it gives nothing: so
        ;; nothing is carried past the freeing of what its variables
        ;; own, and what is popped last of all is not made a number.
        (when (and vars (eq context :effect)
                   (not (eq :void (prune (node-type body)))))
          (setf body (make-series :forms (list body) :type :void :form form)))
        (if vars
            (make-binding :vars vars :body body :form form :type (node-type body))
            body)))))

(defun assign (var value form)
  "The node for FORM, which gives the variable VAR what the node VALUE
gives."
  (setf (var-assigned-p var) t)
  ;; Whether it may be NIL after this, for what a test has found of it.
  ;; The first of a list is NIL as the variable turns out to be one that
  ;; holds a number or NIL.
  (push (cond ((nil-type-p (node-type value)) t)
              ((first-of-list-p value) (place-null var))
              (t (null-of value)))
        (var-given var))
  ;; It gives the number, where the variable is declared a number or NIL:
  ;; whether it may be NIL is for what is given to say.
  (make-assignment :var var :value (flow-to value var form)
                   :form form
                   :type (if (maybe-type-p (var-type var))
                             (second (prune (var-type var)))
                             (var-type var))))

(define-special "SETQ" (form context)
  (unless (evenp (length (rest form)))
    (refuse 'malformed-form form "SETQ takes variables and values in pairs."))
  (let ((nodes (loop for (name value) on (rest form) by #'cddr
                     collect (let ((reference (convert-variable name)))
                               (unless (or (reference-p reference)
                                           (captured-read-p reference))
                                 (refuse 'malformed-form form
                                         "~A is a constant, and can't be changed."
                                         name))
                               (if (captured-read-p reference)
                                   (set-captured reference (convert value) form)
                                   (assign (reference-var reference)
                                           (convert value :any) form))))))
    (cond ((null nodes) (nil-node form))
          ((null (rest nodes)) (first nodes))
          (t (make-series :forms nodes :form form
                            :type (node-type (first (last nodes))))))))

(defun tag-p (thing) (or (integerp thing) (and thing (symbolp thing))))

(defun surely-leaves-p (node)
  "Whether NODE surely goes elsewhere, by GO or RETURN-FROM, and so has
no value of its own."
  (typecase node
    (jump t)
    (series (let ((forms (series-forms node)))
              (and forms (surely-leaves-p (first (last forms))))))
    (conditional (and (surely-leaves-p (conditional-then node))
                      (surely-leaves-p (conditional-else node))))
    (binding (surely-leaves-p (binding-body node)))
    (tags (let ((last (first (last (tags-items node)))))
            (and (node-p last) (surely-leaves-p last))))))

(define-special "TAGBODY" (form context)
  (let* ((new (loop for (item . more) on (rest form)
                    when (tag-p item)
                      do (when (member item more)
                           (refuse 'malformed-form form
                                   "~A is a tag of this TAGBODY twice, and ~
                                    a GO could mean either."
                                   item))
                      and collect (cons item (make-label "TAG"))))
         (*tags* (append new *tags*))
         ;; What a test that leaves has found holds until the next tag,
         ;; which can be come to from elsewhere.
         (items (let ((before *narrowed*))
                  (let ((*narrowed* before))
                    (loop for item in (rest form)
                          collect (cond ((tag-p item)
                                         (setf *narrowed* before)
                                         (cdr (assoc item new)))
                                        (t (let ((node (convert item :effect)))
                                             (narrow-after node)
                                             node)))))))
         (last (first (last items))))
    ;; One that ends by going elsewhere never comes to its end, and so
    ;; is never NIL: a loop that is only left by RETURN has the type of
    ;; what is returned.
    (make-tags :form form
               :type (if (and (node-p last) (surely-leaves-p last))
                         (make-tvar)
                         (make-nil-tvar))
               :items items)))

(define-special "GO" (form context)
  (with-parts (tag) ((rest form) form)
    (let ((found (assoc tag *tags*)))
      (unless found
        (check-not-leaving tag #'closure-tags form)
        (refuse 'unknown-name form "There is no tag ~A to go to here." tag))
      (make-jump :label (cdr found) :form form))))

(define-special "THE" (form context)
  (with-parts (type value) ((rest form) form)
    (let ((type (parse-type type form)))
      (if (maybe-type-p type)
          (flow (convert value :any) type t form)
          (let ((node (convert value)))
            (unify type (node-type node) form)
            ;; The first of a list that is said to be a number is one:
            ;; of an empty list there is none, and the program stops,
            ;; though what the THE gives is only tested or not wanted.
            (if (and (number-type-p type)
                     (or (first-of-list-p node) (may-end-in-empty-read-p node)))
                (make-primitive :name "%THE" :arguments (list node)
                                :type (node-type node) :form form)
                node))))))

(define-special "DECLARE" (form context)
  (refuse 'malformed-form form
          "DECLARE goes at the start of a LET or of a function, and nowhere else."))

(define-special "BLOCK" (form context)
  (convert-block (second form) (cddr form) context form))

;;; Where the value of a scope is a variable that ends with it, what the
;;; variable owns is given on, as if (move x) had been written. The checker
;;; of ownership does that for every LET and function before it looks at
;;; them, and RETURN-FROM for what it returns.

(defun block-result (node)
  "If NODE is what a BLOCK that is left by RETURN-FROM is made into, the
variable that holds the block's value."
  (let* ((body (binding-body node))
         (forms (and (series-p body) (series-forms body))))
    ;; Only what CONVERT-BLOCK made, and not a LET that looks like it.
    (and (binding-block-p node)
         (= 2 (length forms))
         (tags-p (first forms))
         (moved-p (second forms))
         (equal (binding-vars node) (list (moved-var (second forms))))
         (moved-var (second forms)))))

(defun give-last (node ending)
  "NODE is the value of a scope that some variables end with: those in the
list ENDING, or those the function ENDING is true of. Where that value is
one of them, it is moved."
  (typecase node
    (reference
     (if (if (functionp ending)
             (funcall ending (reference-var node))
             (member (reference-var node) ending))
         (make-moved :var (reference-var node) :form (node-form node)
                     :type (node-type node) :implicit-p t)
         node))
    (series
     (let ((last (last (series-forms node))))
       (setf (first last) (give-last (first last) ending)))
     node)
    ;; What is given to a place, or read where a test found it not to
    ;; be NIL, is the variable still.
    (primitive
     (when (member (primitive-name node) '("%FLOW" "%VALUE") :test #'string=)
       (setf (first (primitive-arguments node))
             (give-last (first (primitive-arguments node)) ending)))
     node)
    (conditional
     (setf (conditional-then node) (give-last (conditional-then node) ending)
           (conditional-else node) (give-last (conditional-else node) ending))
     node)
    (binding
     (let ((result (block-result node)))
       (if result
           ;; The value of a block is its last form, and whatever is
           ;; returned from it: each of them leaves the scope.
           (walk (lambda (each)
                   (when (and (assignment-p each)
                              (eq (assignment-var each) result))
                     (setf (assignment-value each)
                           (give-last (assignment-value each) ending))))
                 node)
           (setf (binding-body node) (give-last (binding-body node) ending))))
     node)
    (t node)))

(defun convert-block (name forms context form &key whole-p)
  "FORMS as a block called NAME, which RETURN-FROM can leave. WHOLE-P says
that it is the whole body of a function, so that the variables in scope,
which are its parameters, end where the block does. The variables of a
function it is put in place in do not."
  (multiple-value-bind (declarations forms) (parse-body forms)
    (when declarations
      (declare-variables declarations (mapcar #'cdr *vars*) form))
    (let* ((var (make-var :name (make-symbol "RESULT") :kind :local :fn *fn*))
           (label (make-label "END"))
           (record (list name var label nil
                         (if whole-p *outside* (append *vars* *outside*))))
           (body (let ((*blocks* (cons record *blocks*)))
                   (convert-body forms (if (eq context :effect) :effect :any)
                                 form))))
      (cond ((not (fourth record)) body)
            (t
             ;; Something for the variable to start with, of whatever
             ;; type the block's value turns out to be: it is always
             ;; given that value before it is read.
             (setf (var-init var) (constant 0 (var-type var) form)
                   (var-assigned-p var) t)
             (let* ((value-p (not (eq context :effect)))
                    (type (if value-p (var-type var) :void)))
               (when value-p (setf body (flow-to body var form)))
               (make-binding
                :vars (list var) :form form :type type :block-p t
                :body (make-series
                       :form form :type type
                       :forms (list (make-tags
                                     :form form :type (make-nil-tvar)
                                     :items (list (if value-p
                                                      (make-assignment
                                                       :var var :value body :form form
                                                       :type (var-type var))
                                                      body)
                                                  label))
                                    ;; A move, so that a block can give
                                    ;; back what it owns.
                                    (make-moved :var var :form form
                                                :type (var-type var)))))))))))

(define-special "RETURN-FROM" (form context)
  (with-parts (name &optional value) ((rest form) form)
    (let ((record (assoc name *blocks*)))
      (unless record
        (check-not-leaving name #'closure-blocks form)
        (refuse 'unknown-name form "There is no block ~A to return from here." name))
      (setf (fourth record) t)
      (let ((value (convert value :any))
            (var (second record)))
        ;; A variable bound inside the block ends with this, so what it owns
        ;; is given, and not lent.
        (setf value (give-last value
                               (lambda (var)
                                 (and (member (var-kind var) '(:local :parameter))
                                      (not (rassoc var (fifth record)))))))
        (make-series
         :form form
         :forms (list (make-assignment :var var
                                       :value (flow-to value var form)
                                       :form form :type (var-type var))
                      (make-jump :label (third record) :form form)))))))

;;; --- Functions kept as values -------------------------------------------
;;;
;;; A function that is kept, in a variable or a field, is a number: which
;;; of the functions the program keeps it is. A call through one goes to a
;;; function the compiler writes for each type of function, which looks at
;;; the number and calls the function it stands for, as its last thing
;;; unless the function gives something and the type nothing: see
;;; WRITE-DISPATCHER.
;;; Everything else is then as for any call: where arguments go, what is
;;; lent, how deep calls nest, and that nothing is entered twice.
;;;
;;; A closure is a pointer to a block that begins with that number, and a
;;; call through one goes to another such function, for closures of the
;;; type, which reads the number from the block: see closures.lisp. Which
;;; of the two a call goes to isn't known where it is written, since the
;;; place called through may turn out wide later: WIDEN-CALLS says, once
;;; everything has been converted.

(defun function-value (fn form)
  "The node for FN kept as a value."
  (when (or (fn-optional fn) (fn-key fn))
    (not-built form "Functions with &OPTIONAL or &KEY, kept as values, are"))
  (dolist (parameter (fn-parameters fn))
    (when (eq (var-ownership parameter) :owned)
      (not-built form "Functions that keep what they are given, kept as values, are")))
  (let ((entry (or (assoc fn (program-taken *program*))
                   (first (push (cons fn (1+ (length (program-taken *program*))))
                                (program-taken *program*))))))
    (when (> (cdr entry) 255)
      (refuse 'too-many form "A program can keep 255 functions as values."
              :limit 255 :count (cdr entry)))
    ;; Kept where a function that gives nothing is wanted, it gives
    ;; nothing: so what it gives is settled by where this is put.
    (let* ((gives (make-gives-tvar (fn-result fn)))
           (type (list :function (mapcar #'var-type (fn-parameters fn)) gives
                       (make-width))))
      (push (cons fn gives) (program-given *program*))
      (push (list fn form *definition* *place*) (program-kept *program*))
      (push (list type form *definition* *place*) (program-plain *program*))
      (constant (cdr entry) type form))))

(defun dispatcher (type form &optional wide-p)
  "The function that calls whichever function of TYPE it is given: by its
number, or if WIDE-P by a pointer to it, a closure."
  (or (second (find-if (lambda (entry)
                         (and (same-type-p type (first entry))
                              (eq wide-p (fourth entry))))
                       (program-dispatchers *program*)))
      ;; Its body waits until every function that is kept is known, so it
      ;; is not to be converted before.
      (let* ((fn (make-fn :name (make-symbol (if wide-p
                                                 "a closure kept as a value"
                                                 "a function kept as a value"))
                          :label (make-label "D")
                          :place *place* :result (third type) :converted-p t))
             (which (make-var :name (make-symbol "FUNCTION") :kind :parameter
                              :fn fn
                              :type (if wide-p
                                        (list :function (second type)
                                              (third type) :wide)
                                        :u8))))
        (setf (fn-required fn)
              (cons which
                    (loop for each in (second type)
                          for i from 1
                          collect (make-var :name (make-symbol (format nil "ARGUMENT-~D" i))
                                            :kind :parameter :fn fn :type each))))
        (push (list type fn form wide-p) (program-dispatchers *program*))
        ;; So that what the compiler writes for it can call it.
        (setf (gethash (fn-name fn) (program-functions *program*)) fn)
        fn)))

(defun nothing-kept-p (fn)
  "Whether FN, which calls through a value, has no function it could call."
  (let ((body (first (fn-source fn))))
    (and (consp body) (eq (first body) (fn-name fn)))))

(defun call-value (function arguments form context)
  "The call of what FUNCTION comes to, a function kept as a value."
  (let* ((called (convert function))
         (type (progn (settle-gives (node-type called) form)
                      (settled-type (node-type called)))))
    (unless (and (consp type) (eq (first type) :function))
      (refuse 'type-mismatch form
              "What is called here is ~A, and has to be known to be a function ~
               and what it takes: say its type, as in ~
               (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) name))."
              (type-words (node-type called))
              :found (type-words (node-type called))))
    (when (and (eq (third type) :void) (not (eq context :effect)))
      (refuse 'type-mismatch form
              "A function of this type gives no value, and its value is used ~
               here. If nothing is to come of it, write a value after it."
              :found "no value"))
    (unless (= (length arguments) (length (second type)))
      (refuse 'malformed-form form
              "A function of this type takes ~D argument~:P, and is given ~D."
              (length (second type)) (length arguments)))
    (let ((fn (dispatcher type form))
          (nodes (mapcar (lambda (argument) (convert argument :any)) arguments)))
      ;; A parameter is a number or NIL only where the type says so.
      (setf nodes
            (loop for node in nodes
                  for parameter in (rest (fn-parameters fn))
                  collect (flow node (var-type parameter)
                                (maybe-type-p (var-type parameter))
                                (node-form node))))
      (let ((node (make-call :fn fn :arguments (cons called nodes) :form form
                             :type (fn-result fn))))
        (push (list node (node-type called) type form fn)
              (program-value-calls *program*))
        node))))

(defun widen-calls ()
  "Send each call through a value that has turned out to be a closure to
the function that calls closures of its type. Says whether any was sent."
  (let ((sent nil))
    (loop for (node called type form)
            in (reverse (program-value-calls *program*))
          do (when (wide-type-p called)
               (let ((fn (dispatcher type form t)))
                 (unless (eq fn (call-fn node))
                   (loop for argument in (rest (call-arguments node))
                         for parameter in (rest (fn-parameters fn))
                         do (unify (var-type parameter) (node-type argument)
                                   (node-form argument)))
                   (unify (fn-result fn) (node-type node) form)
                   (setf (call-fn node) fn
                         sent t)))))
    sent))

(defun left-p (fn)
  "Whether every call through a value that went to FN, which calls a
function by its number, has been sent on to the one for closures."
  (let ((calls (remove fn (program-value-calls *program*)
                       :key #'fifth :test-not #'eq)))
    (and calls
         (notany (lambda (call) (eq fn (call-fn (first call)))) calls))))

(defvar *choose* (make-symbol "IF")
  "The IF of a function the compiler writes to call through a value, by
which a form of one is known.")

(defvar *for-nothing* (make-symbol "PROGN")
  "The PROGN of a call, in such a function, of what gives something and is
called for nothing.")

(defun chosen-among (form)
  "The names of the functions that FORM, of such a function, chooses among."
  (cond ((and (consp form) (eq (first form) *choose*))
         (append (chosen-among (third form)) (chosen-among (fourth form))))
        ((and (consp form) (eq (first form) *for-nothing*))
         (chosen-among (second form)))
        (t (list (first form)))))

(defun kept-for-nothing-p (fn)
  "Whether FN is kept somewhere as a function that gives nothing, though it
gives something."
  (loop for (each . gives) in (program-given *program*)
          thereis (and (eq each fn) (eq (prune gives) :void))))

(defun kept-for-something-p (fn)
  "Whether FN is kept somewhere as a function that gives what it gives, or
could be: not only where nothing is given back."
  (loop for (each . gives) in (program-given *program*)
          thereis (and (eq each fn) (not (eq (prune gives) :void)))))

(defun kept-of-type (type &optional wide-p)
  "The functions of TYPE the program keeps as values, each with its number:
those that capture nothing, or if WIDE-P the closures. Of a type that gives
nothing, those too that give something and are kept as if they gave none."
  (loop for (each . number) in (reverse (program-taken *program*))
        for takes = (mapcar #'var-type (fn-takes each))
        ;; What is still not settled of a function it takes, when the
        ;; program is done, never will be.
        when (and (eq wide-p (and (fn-closure each) t))
                  (or (and (kept-for-something-p each)
                           (same-type-p type
                                        (settled-type (list :function takes
                                                            (fn-result each))
                                                      t)))
                      (and (eq (third type) :void)
                           (kept-for-nothing-p each)
                           (same-type-p type
                                        (settled-type
                                         (list :function takes :void) t)))))
          collect (cons each number)))

(defun write-dispatcher (type fn usable &optional wide-p)
  "Give FN, the dispatcher of TYPE, its body: a call of each function of
that type the program keeps, chosen by its number. If WIDE-P they are the
closures of that type: the number is read from the block FN is given a
pointer to, and the pointer is given on. If USABLE is false, or none is
kept, it only goes round: a program that can come to it is refused when the
ROM is made, and one that can't is none the worse."
  (let* ((which (first (fn-parameters fn)))
         (arguments (rest (fn-parameters fn)))
         (kept (and usable (kept-of-type type wide-p)))
         (number (if (and wide-p (rest kept))
                     (make-symbol "NUMBER")
                     (var-name which))))
    (unless kept
      (setf (fn-source fn)
            (list `(,(fn-name fn) ,@(mapcar #'var-name (fn-parameters fn)))))
      (return-from write-dispatcher))
    ;; What any of them may change, a call through a value may change.
    (loop for argument in arguments
          for i from 0
          do (when (some (lambda (entry)
                           (eq :mutable
                               (var-ownership (nth i (fn-takes (car entry))))))
                         kept)
               (setf (var-ownership argument) :mutable)))
    ;; IF and = are written with names of their own, which the program
    ;; can't have given another meaning.
    (labels ((call (entry)
               (let ((call `(,(fn-name (car entry))
                             ,@(and wide-p (list (var-name which)))
                             ,@(mapcar #'var-name arguments))))
                 ;; What gives something, called for nothing, is not the
                 ;; last thing: what it gives is let go of, and freed if
                 ;; the function made it.
                 (if (and (eq (third type) :void)
                          (not (eq (prune (fn-result (car entry))) :void)))
                     `(,*for-nothing* ,call 0)
                     call)))
             (choose (kept)
               (if (rest kept)
                   `(,*choose* (,(make-symbol "=") ,number ,(cdr (first kept)))
                        ,(call (first kept))
                        ,(choose (rest kept)))
                   (call (first kept)))))
      (setf (fn-source fn)
            (list (if (eq number (var-name which))
                      (choose kept)
                      ;; The number is read from the block once.
                      `(,(make-symbol "LET")
                        ((,number (,*closure-number*
                                   ,(var-name which))))
                        ,(choose kept))))))))

(defun called-as-function-p (name)
  "Whether NAME is a function, to be given as one: not a macro, nor a form
of the language, which Common Lisp doesn't take as functions either."
  (let ((program *program*)
        (string (symbol-name name)))
    (cond ((gethash name (program-functions program)) t)
          ((gethash name (program-macros program))
           (and (gethash name (program-readers program)) t))
          ((gethash string *functions*) t)
          ((or (gethash string *specials*) (gethash string *macros*)) nil)
          ((gethash string *primitives*) t)
          ((known (program-macros program) name) nil)
          (t t))))

(defun check-given-is-function (name form)
  "Refuse FORM if NAME, given as a function, is a macro or a form of the
language."
  (unless (called-as-function-p name)
    (refuse 'unknown-function form
            "~A is a macro or a form of the language, and no function, so it ~
             can't be given as one. Give a LAMBDA that uses it, as in ~
             (lambda (x) (~(~A~) x))."
            name name :about name)))

(defun result-held (declared)
  "What a function of the type DECLARED has to give: what the type says,
or, if that is nothing, what it was declared to give where it came from.
NIL if nothing."
  (let ((type (resolve declared)))
    (and (consp type) (eq (first type) :function)
         (if (eq (third type) :void)
             ;; It is kept by the type as it was declared, which is the
             ;; one thing that is passed along.
             (values (gethash declared (program-inherited *program*)))
             (third type)))))

(defun hold-value-to-type (node declared name)
  "Hold NODE, a function kept as a value that the parameter NAME was given,
to the type the parameter is DECLARED to have: it takes what that says, and
gives what that says, or what was said where it came from. Whether it is
kept as one that gives nothing is still for where it is put to say."
  (let ((wanted (prune declared))
        (found (node-type node)))
    (if (and (consp wanted) (eq (first wanted) :function))
        (let ((held (result-held declared))
              (gives (third found)))
          (unify (list :function (second wanted) :void)
                 (list :function (second found) :void)
                 name)
          (when held
            (if (and (gives-tvar-p gives) (null (tvar-link gives)))
                (dolist (each (tvar-gives gives)) (unify held each name))
                (unify held gives name)))
          ;; One declared to give nothing is kept as one that gives
          ;; nothing. One declared to give something may yet be put where
          ;; nothing is given back.
          (when (eq (prune (third wanted)) :void)
            (unify (third wanted) gives name)))
        (unify declared found name))))

(defun check-value-wanted (name declared context form)
  "Refuse FORM if the value is wanted of NAME, which is DECLARED to give
none."
  (when (and declared (eq (third declared) :void) (not (eq context :effect)))
    (refuse 'type-mismatch form
            "~A is declared to give no value, and its value is used here. If ~
             nothing is to come of it, write a value after it."
            name :found "no value")))

(defun given-as-function (argument type form)
  "ARGUMENT, a function, where what is declared to be taken is of TYPE:
refused unless that is a function."
  (let ((type (resolve type)))
    (unless (and (consp type) (eq (first type) :function))
      (refuse 'type-mismatch form
              "~S is a function, given here where ~A is declared to be taken."
              argument (type-words type) :found "a function"))
    argument))

(define-special-function "FUNCALL" (form context)
  (unless (rest form)
    (refuse 'malformed-form form "FUNCALL takes a function, then its arguments."))
  (with-parts (function &rest arguments) ((rest form) form)
    ;; What could never be a function is a mistake, and not "not yet".
    (when (or (null function) (eq function t)
              (not (or (symbolp function) (consp function))))
      (refuse 'malformed-form form "~S is not a function." function))
    ;; A function that came here as an argument of a call that declares
    ;; what it takes is held to that.
    (when (and (consp function) (eq (first function) *held*)
               (function-form-p function))
      (given-as-function (third function) (second function) form))
    (if (not (function-form-p function))
        (call-value function arguments form context)
        (destructuring-bind (target vars tags blocks functions inlining types
                             closure left-out library)
            (capture function)
      (let ((declared (cond ((symbolp function)
                             (cdr (assoc function *function-types*)))
                            ((eq (first function) *held*)
                             (let ((written (third function)))
                               ;; Its own type, if it is a parameter that
                               ;; has one, has to be the same.
                               (when (and (symbolp written)
                                          (assoc written *function-types*))
                                 (unify (second function)
                                        (cdr (assoc written *function-types*))
                                        form))
                               (second function))))))
      (check-value-wanted function declared context form)
      (cond ((symbolp target) (check-given-is-function target form))
            ((function-name-p target)
             (refuse 'not-built form
                     "Calling a function that SETF calls with FUNCALL is not ~
                      built yet: write the SETF."))
            ((not (and (proper-list-p target) (rest target)
                       (symbolp (first target)) (named-p (first target) "LAMBDA")))
             (refuse 'malformed-form form "~S doesn't name a function." target))
            ;; The LAMBDA is of where it was written, which may be the
            ;; program though it is put in place in the library.
            (t (check-lambda-parameters (second target) form library)))
      (if (symbolp target)
          (if (not declared)
              (convert (cons target arguments) context)
              ;; What the inline function says of its parameter holds for
              ;; a function with a name too, whatever kind it is.
              (progn
                (unless (= (length arguments) (length (second declared)))
                  (refuse 'type-mismatch form
                          "~A is declared to take ~D argument~:P, and is ~
                           given ~D here."
                          function (length (second declared)) (length arguments)))
                (let* ((wanted (result-held declared))
                       (node (convert
                              (cons target
                                    (loop for argument in arguments
                                          for type in (second declared)
                                          collect (if (keywordp argument)
                                                      argument
                                                      (list *held* type argument))))
                              (if wanted :value :effect))))
                  (when wanted
                    (unify wanted (node-type node) form))
                  node)))
          (with-parts (parameters &rest body) ((rest target) form)
            (unless (= (length parameters) (length arguments))
              (refuse 'malformed-form form
                      "The LAMBDA takes ~D argument~:P, and is given ~D."
                      (length parameters) (length arguments)))
            ;; The arguments are worked out here; the body is as if written
            ;; where the LAMBDA was.
            (let ((new (loop for parameter in parameters
                             for argument in arguments
                             do (check-variable-name parameter form)
                             collect (make-var :name parameter :kind :local :fn *fn*
                                               :init (convert argument :any)))))
              (multiple-value-bind (declarations forms) (parse-body body)
                (declare-variables declarations new form)
                ;; What the inline function says it takes, the LAMBDA takes.
                (when declared
                  (unless (= (length new) (length (second declared)))
                    (refuse 'type-mismatch form
                            "~A is declared to take ~D argument~:P, and the ~
                             LAMBDA it was given takes ~D."
                            function (length (second declared)) (length new)))
                  ;; What the type says is a number is given no NIL,
                  ;; though the LAMBDA may give its variable one after.
                  (loop for var in new
                        for type in (second declared)
                        do (unify type (var-type var) form)
                           (when (number-type-p type)
                             (let ((init (var-init var)))
                               (if (nil-type-p (node-type init))
                                   (unify type (node-type init) (node-form init))
                                   (oblige init (node-form init)))))))
                (dolist (var new)
                  (setf (var-init var)
                        (flow-to (var-init var) var (node-form (var-init var)))))
                (let ((node (let ((*vars* (append (mapcar (lambda (var)
                                                            (cons (var-name var) var))
                                                          (reverse new))
                                                  vars))
                                  (*tags* tags)
                                  (*blocks* blocks)
                                  (*function-values* functions)
                                  (*function-types* types)
                                  (*inlining* inlining)
                                  (*library-code* library)
                                  (*closure* closure)
                                  (*left-out-of* left-out))
                              ;; What it is declared to give, it has to
                              ;; give, whether or not that is wanted here.
                              (convert-body forms
                                            (cond ((not declared) context)
                                                  ((result-held declared) :value)
                                                  (t :effect))
                                            form))))
                  (when (and declared (result-held declared))
                    (unify (result-held declared) (node-type node) form))
                  (if new
                      (make-binding :vars new :body node :form form
                                    :type (node-type node))
                      node)))))))))))

(defun function-name-p (name)
  "Whether NAME is (SETF symbol), the name of a function that SETF calls."
  (and (proper-list-p name) (= 2 (length name))
       (symbolp (first name)) (named-p (first name) "SETF")
       (second name) (symbolp (second name))))

(define-special "FUNCTION" (form context)
  (with-parts (name) ((rest form) form)
    (unless (or (and name (symbolp name))
                (function-name-p name)
                (and (proper-list-p name) (rest name)
                     (symbolp (first name)) (named-p (first name) "LAMBDA")
                     (proper-list-p (second name))))
      (refuse 'malformed-form form "~S doesn't name a function." name))
    (when (and (symbolp name)
               (not (gethash name (program-functions *program*)))
               (or (gethash (symbol-name name) *primitives*)
                   (gethash (symbol-name name) *specials*)
                   (gethash (symbol-name name) *macros*)))
      (refuse 'not-built form
              "~A is built into the compiler, and can't be kept as a value. ~
               Write a function that calls it, and keep that."
              name))
    (cond ((symbolp name)
           (let ((fn (or (gethash name (program-functions *program*))
                         (known (program-functions *program*) name))))
             (unless fn
               (refuse 'unknown-function form "There is no function ~A." name
                       :about name))
             (function-value fn form)))
          ((named-p (first name) "SETF")
           (refuse 'not-built form
                   "A function that SETF calls can't be kept as a value yet."))
          (t (keep-lambda name)))))

;;; A LAMBDA comes here only where it is kept: one that is called where it
;;; is written, or given to an inline function, is put in place before.
(define-special "LAMBDA" (form context)
  (keep-lambda form))

(define-special "%LEFT-OUT" (form context)
  (unless (eq (first form) *left-out*)
    (refuse 'malformed-form form
            "~A is the compiler's own, and can't be written in a program."
            (first form)))
  (destructuring-bind (fn before names default) (rest form)
    (let ((*vars* (loop for name in names
                        for entry = (assoc name *vars*)
                        when entry collect entry))
          (*tags* '())
          (*blocks* '())
          (*function-values* '())
          (*function-types* '())
          (*closure* nil)
          (*left-out-of* (cons fn before))
          ;; The value is of the function that has the parameter.
          (*library-code* (and (fn-p fn) (fn-library-p fn))))
      (convert default context))))

(defun check-not-left-out (name)
  "Refuse NAME, which is no variable of the form it is in, if this is the
value of a parameter left out and NAME is a parameter before that one:
Common Lisp has it in scope there, and a global variable of the name is
not what was meant."
  (let ((fn (car *left-out-of*)))
    (when (and (member name (cdr *left-out-of*))
               ;; A variable round a LAMBDA written in the value hides it.
               (not (loop for closure = *closure* then (closure-parent closure)
                          while closure
                            thereis (assoc name (closure-vars closure)))))
      (refuse 'not-built name
              "~A is another parameter of ~A, and the value that a ~
               parameter has when it is left out can't use one yet. Give ~
               the argument in the call, or have ~A take a value that ~
               says it was left out and work the other out itself."
              name (fn-name fn) (fn-name fn) :about name))))

(defun refuse-unknown-left-out (name)
  "Refuse NAME, which is no variable where the value it is in is written."
  (let ((of (car *left-out-of*)))
    (if (fn-p of)
        (refuse 'unknown-name name
                "There is no variable ~A where ~A is written, which is ~
                 where the value that its parameter has when it is left ~
                 out is from: a variable of the function that calls ~A is ~
                 none of its."
                name (fn-name of) (fn-name of) :about name)
        (refuse 'unknown-name name
                "There is no variable ~A where the structure ~A is ~
                 written, which is where the value that its field has ~
                 when it is left out is from: a variable of the function ~
                 that makes one is none of its."
                name of :about name))))

(define-special "MOVE" (form context)
  (with-parts (name) ((rest form) form)
    (let ((reference (and (symbolp name) (convert-variable name))))
      (unless (reference-p reference)
        (refuse 'malformed-form form "MOVE takes a variable."))
      (make-moved :var (reference-var reference) :form form
                  :type (node-type reference)))))

(define-special-function "COERCE" (form context)
  (with-parts (value type) ((rest form) form)
    ;; The type is read as written, and is no value to hold to anything.
    (when (and (consp type) (eq (first type) *held*))
      (setf type (third type)))
    (unless (quoted-p type)
      (refuse 'malformed-form form "COERCE takes a type that is quoted."))
    (let ((node (convert value))
          (type (parse-type (second type) form)))
      (unless (integer-type-p type)
        (refuse 'malformed-form form "COERCE makes one kind of integer of another."))
      (unify (make-integer-tvar) (node-type node) form)
      (make-primitive :name "COERCE" :arguments (list node) :form form :type type))))
