;;;; The whole compiler: a list of forms goes in, and the bytes of a ROM
;;;; come out.
(in-package #:xo-lisp)

(defvar *library* '() "The definitions that come with the language.")

(defstruct compiled
  bytes            ; the ROM, as chip8:load-rom takes it
  assembly         ; the assembler forms it was made from
  labels           ; (label . address), in order
  functions        ; (name . address), for the map
  variables        ; (name . address) of each global variable
  result)          ; the type of what MAIN gives back

(defvar *collecting* nil
  "True while refusals are gathered, one for each definition, and not
signalled.")
(defvar *refusals* '() "The refusals gathered, last first.")
(defvar *places* nil "form -> where it was written, for those that are known.")

(defun call-guarded (function)
  (if *collecting*
      (handler-case (funcall function)
        (xo-lisp-error (condition)
          (push condition *refusals*)
          ;; Too much put in place is counted over the whole program, and
          ;; the rest of the program is not looked at: it would be
          ;; refused for the same.
          (when (too-much-expanded-p) (throw 'stop-compiling nil))
          nil))
      (funcall function)))

(defmacro guarded (&body body)
  "Do BODY. A refusal in it is signalled, or, while refusals are gathered,
kept, and NIL is the value."
  `(call-guarded (lambda () ,@body)))

;;; --- Definitions --------------------------------------------------------

(defvar *pending-inline* '() "Names declaimed inline before they are defined.")
(defvar *global-inits* '() "(VAR . form) for each global, last first.")

(defun define-all (forms &key library)
  (dolist (form forms)
    (guarded
      (let ((*place* (or (and *places* (gethash form *places*)) *place*)))
        (define-toplevel form library)))))

(defun define-toplevel (form library-p)
  (unless (and (consp form) (proper-list-p form) (symbolp (first form)))
    (refuse 'malformed-form form "This is not a definition."))
  (let ((head (first form))
        (*definition* nil))
    (cond
      ((gethash head (program-macros *program*))
       (let ((*expansions* (1+ *expansions*)))
         (define-toplevel (expand (gethash head (program-macros *program*)) form)
                          library-p)))
      ((named-p head "PROGN") (define-all (rest form) :library library-p))
      ;; What a file has for the editor's sake.
      ((named-p head "IN-PACKAGE" "DEFPROGRAM" "BUILD-ROM"))
      ((definer head) (define-with (definer head) form library-p))
      (t (refuse 'malformed-form form
                 "Only definitions can be written outside a function, and ~A ~
                  is not one." head)))))

(defun compile-own (lambda-form form)
  "The function that LAMBDA-FORM is, which is Common Lisp that the program
wrote, in the DEFMACRO or DEFTYPE that is FORM. What can't be read as
Common Lisp is refused, and not left to stop the compiler."
  (handler-case (handler-bind ((warning #'muffle-warning))
                  (let ((*error-output* (make-broadcast-stream)))
                    (compile nil lambda-form)))
    (error (condition)
      (refuse 'malformed-form form
              "This ~A can't be read as the Common Lisp it is written in: ~A"
              (first form) condition))))

(define-definer "DEFUN" (form library-p)
  (define-function form library-p))

(define-definer ("DEFMACRO" :least 2 :named-p t) (form library-p)
  (with-parts (name lambda-list &rest body) ((rest form) form)
    (unless library-p (check-function-name name form))
    ;; It is no longer what a DEFSTRUCT made, if it was.
    (remhash name (program-readers *program*))
    (setf (gethash name (program-macros *program*))
          (let ((whole (gensym "FORM")))
            (compile-own `(lambda (,whole)
                            (destructuring-bind ,lambda-list (rest ,whole)
                              ,@body))
                         form)))))

(defun define-variable (form)
  (with-parts (name &optional init documentation) ((rest form) form)
    (declare (ignore documentation))
    (check-variable-name name form :global t)
    (let ((var (make-var :name name :kind :global :assigned-p t)))
      (setf (gethash name (program-globals *program*)) var)
      (push var (program-global-order *program*))
      (push (cons var init) *global-inits*))))

(define-definer ("DEFVAR" :least 1 :named-p t :kind "VALUE") (form library-p)
  (define-variable form))

(define-definer ("DEFPARAMETER" :least 1 :named-p t :kind "VALUE") (form library-p)
  (define-variable form))

(define-definer ("DEFCONSTANT" :least 2 :named-p t :kind "VALUE") (form library-p)
  (with-parts (name value &optional documentation) ((rest form) form)
    (declare (ignore documentation))
    (check-variable-name name form :global t)
    (let ((value (constant-form-value value form)))
      (check-number-fits value form)
      (setf (gethash name (program-constants *program*))
            (lambda (form)
              (constant value (make-integer-tvar value) form))))))

(define-definer ("DEFTYPE" :least 2 :named-p t) (form library-p)
  (with-parts (name lambda-list &rest body) ((rest form) form)
    (check-type-name name form)
    (setf (gethash name (program-types *program*))
          (let ((arguments (gensym "ARGUMENTS")))
            (compile-own `(lambda (,arguments)
                            (destructuring-bind ,lambda-list ,arguments
                              ,@body))
                         form)))))

(define-definer ("DECLAIM" :kind :whole) (form library-p)
  (dolist (declaration (rest form))
    (unless (and (consp declaration) (proper-list-p declaration))
      (refuse 'malformed-form form "~S is not a declaration." declaration))
    (cond ((named-p (first declaration) "INLINE")
           (dolist (name (rest declaration))
             (let ((fn (gethash name (program-functions *program*))))
               (if fn
                   (setf (fn-inline-p fn) t)
                   (push name *pending-inline*)))))
          ((named-p (first declaration) "TYPE")
           (let ((type (parse-type (second declaration) form)))
             (dolist (name (cddr declaration))
               (let ((var (gethash name (program-globals *program*))))
                 (unless var
                   (refuse 'unknown-name form "There is no variable ~A." name))
                 (declare-type var type form)))))
          ((named-p (first declaration) "RESIDENT" "TOGETHER" "OPTIMIZE"
                    "NOTINLINE"))
          (t (refuse 'malformed-form form "There is no declaration ~A."
                     (first declaration))))))

(defparameter *constant-functions*
  '(+ - * / floor ceiling truncate round mod rem ash logand logior logxor
    lognot logandc1 logandc2 min max 1+ 1- abs signum expt gcd lcm isqrt
    integer-length logcount)
  "What the form of a constant can be written with: the arithmetic of
Common Lisp, by name. Nothing else is run when a program is compiled.")

(defun constant-sized-p (number)
  "Whether NUMBER is one that a constant may be worked out through: of no
more than 128 bits, above and below the line if it is a fraction."
  (typecase number
    (integer (< (abs number) (expt 2 128)))
    (ratio (and (< (abs (numerator number)) (expt 2 128))
                (< (denominator number) (expt 2 128))))
    (float (and (= number number) (< (abs number) (expt 2 128))))))

(defun constant-form-value (form whole)
  "The number that FORM comes to, worked out here and now. It is made of
numbers, the constants before it, and the arithmetic of Common Lisp: a
form of the program is not run as Common Lisp, which could do anything."
  (labels ((no ()
             (refuse 'not-constant whole
                     "~S is not a number that is known when the program is compiled."
                     form))
           (too-big (form)
             ;; A number that is too big is not written out again.
             (refuse 'not-constant whole
                     "~:[~S~;A number written here~*~] is more than a ~
                      constant can be worked out through: nothing on the ~
                      way may be past 128 bits, nor a shift up be of more ~
                      than 64, nor a power of more than 64 either way."
                     (realp form) form))
           (one-step (function form arguments)
             (let ((result (handler-case (apply function arguments)
                             (error () (no)))))
               (unless (realp result) (no))
               (unless (constant-sized-p result) (too-big form))
               result))
           (value (form)
             (cond ((realp form)
                    (unless (constant-sized-p form) (too-big form))
                    form)
                   ((and (symbolp form) form
                         (known (program-constants *program*) form))
                    (let ((node (funcall (known (program-constants *program*) form)
                                         form)))
                      (if (literal-p node) (literal-value node) (no))))
                   ((and (consp form) (proper-list-p form) (symbolp (first form)))
                    (let ((function (find (symbol-name (first form))
                                          *constant-functions*
                                          :key #'symbol-name :test #'string=))
                          (arguments '()))
                      (unless function
                        (refuse 'not-constant whole
                                "~S can't be used to work out a constant: ~
                                 only the arithmetic of Common Lisp can, ~
                                 which is ~{~(~A~)~^ ~}."
                                (first form) *constant-functions*))
                      (setf arguments (mapcar #'value (rest form)))
                      ;; A shift up, or a power either way, by a number of
                      ;; any size would make a number of any size.
                      (when (member function '(ash expt))
                        (unless (and (= 2 (length arguments))
                                     (integerp (second arguments)))
                          (no))
                        (unless (if (eq function 'ash)
                                    (<= (second arguments) 64)
                                    (<= -64 (second arguments) 64))
                          (too-big form)))
                      ;; More than two are taken two at a time, so that
                      ;; what they come to on the way is looked at too.
                      (if (and (cddr arguments)
                               (member function '(+ - * / min max gcd lcm
                                                  logand logior logxor)))
                          (reduce (lambda (so-far next)
                                    (one-step function form (list so-far next)))
                                  arguments)
                          (one-step function form arguments))))
                   (t (no)))))
    (let ((result (value form)))
      (unless (integerp result)
        (refuse 'not-constant whole
                "~S comes to ~A, and a constant is a whole number."
                form result))
      result)))

(defun define-function (form library-p)
  (unless (>= (length form) 3)
    (refuse 'malformed-form form "DEFUN takes a name, parameters and a body."))
  (with-parts (name lambda-list &rest body) ((rest form) form)
    (unless (or (and name (symbolp name)) (function-name-p name))
      (refuse 'malformed-form form "~S can't be the name of a function." name))
    (unless library-p (check-function-name name form))
    (let* ((key (if (consp name) (list 'setf (second name)) name))
           (*definition* name))
      (when (gethash key (program-functions *program*))
        (refuse 'malformed-form form "~A is defined twice." name))
      (multiple-value-bind (declarations source) (parse-body body)
        (let ((fn (make-fn :name name :lambda-list lambda-list
                           :declarations declarations :source source
                           :library-p library-p :place *place*
                           :inline-p (and (member name *pending-inline* :test #'equal) t))))
          (setf (fn-label fn) (make-label "F"))
          (parse-lambda-list fn form)
          (declare-variables declarations (fn-parameters fn) form)
          (setf (gethash key (program-functions *program*)) fn)
          (push fn (program-function-order *program*)))))))

;;; --- The passes ---------------------------------------------------------

(defun raw-calls (node)
  "Every function that NODE might call, whatever is known of its tests."
  (let ((found '()))
    (labels ((visit (node)
               (etypecase node
                 ((or literal address reference jump moved release assembly))
                 (assignment (visit (assignment-value node)))
                 (conditional (visit (conditional-test node))
                  (visit (conditional-then node))
                  (visit (conditional-else node)))
                 (binding (dolist (var (binding-vars node)) (visit (var-init var)))
                  (visit (binding-body node)))
                 (series (mapc #'visit (series-forms node)))
                 (tags (dolist (item (tags-items node))
                         (when (node-p item) (visit item))))
                 (call (pushnew (call-fn node) found)
                  (mapc #'visit (call-arguments node)))
                 (primitive (mapc #'visit (primitive-arguments node))))))
      (visit node))
    found))

(defun convert-reachable (fn &optional (seen (list nil)))
  "Convert FN and every function it might call."
  (unless (member fn (rest seen))
    ;; It is left unseen if the chain of calls to it is too long, and is
    ;; refused again by whatever else comes to it so.
    (check-chain (fn-name fn))
    (push fn (rest seen))
    (unless (fn-converted-p fn)
      (convert-function fn))
    ;; One that was refused has no body.
    (when (fn-body fn)
      (let ((*chain* (1+ *chain*)))
        (dolist (callee (raw-calls (fn-body fn)))
          (convert-reachable callee seen))))))

(defun finish-function-values (seen)
  "Convert the functions that are kept as values, which nothing may call by
name, and write the functions that call them. Gives back those."
  ;; Converting one may keep another. The body of a LAMBDA that is kept
  ;; was converted where it was written, and what it calls is seen to here.
  (loop for waiting = (remove-if (lambda (fn) (member fn (rest seen)))
                                 (mapcar #'car (program-taken *program*)))
        while waiting
        do (dolist (fn waiting)
             (guarded (convert-reachable fn seen))))
  (let ((before *refusals*)
        (written '()))
    (flet ((write-it (type fn usable wide-p)
             (guarded
               (write-dispatcher type fn usable wide-p)
               (setf (fn-converted-p fn) nil)
               ;; One that gives nothing may call what gives something.
               (convert-function fn (if (eq (third type) :void) :effect :value))
               (dolist (callee (raw-calls (fn-body fn)))
                 (convert-reachable callee seen)))))
      ;; Which calls go through a closure is known only now, and writing
      ;; the function for one type may show it of another.
      (loop
        (widen-calls)
        (let ((new (remove-if (lambda (entry)
                                (or (member entry written)
                                    (left-p (second entry))))
                              (reverse (program-dispatchers *program*)))))
          (unless new (return))
          (loop for entry in new
                for (type fn nil wide-p) = entry
                do (push entry written)
                   (write-it type fn t wide-p)
                   ;; If something was refused before, what is refused of
                   ;; this would only be that again: it is left to go round.
                   (when (and before (not (eq before *refusals*)))
                     (setf *refusals* before)
                     (write-it type fn nil wide-p))))))
    (loop for (nil fn) in (reverse (program-dispatchers *program*))
          when (and (fn-body fn) (not (left-p fn))) collect fn)))

(defun check-function-values ()
  "Refuse what a function kept as a value can't do yet, which shows only
once the types of the whole program are worked out."
  (dolist (closure (reverse (program-closures *program*)))
    (guarded (check-closure closure)))
  (loop for (type form definition place) in (reverse (program-plain *program*))
        do (guarded
             (let ((*definition* definition) (*place* place))
               (check-plain type form)))))

(defun coming-to-nothing (fns)
  "Those of FNS that can come to a call through a value with nothing it
could call. What such a call gives back is not known."
  (let ((found (loop for (nil fn) in (program-dispatchers *program*)
                     when (and (fn-body fn) (nothing-kept-p fn)) collect fn)))
    (loop for more = (loop for fn in fns
                           when (and (not (member fn found))
                                     (fn-body fn)
                                     (intersection found (raw-calls (fn-body fn))))
                             collect fn)
          while more
          do (setf found (append more found)))
    found))

(defun reachable (start)
  "START and every function it can come to call, callers before callees
where that can be."
  (let ((seen '()))
    (labels ((visit (fn)
               (unless (member fn seen)
                 (push fn seen)
                 (loop for (callee) in (reverse (fn-calls fn)) do (visit callee)))))
      (visit start))
    (nreverse seen)))

(defun make-start (main)
  "The function that the program begins in: it sets the global variables,
and calls MAIN."
  (let* ((start (make-fn :name "the start of the program" :converted-p t :start-p t
                         :label (make-label "START")))
         (*fn* start) (*vars* '()) (*tags* '()) (*blocks* '())
         (*inlining* '())
         (inits (loop for (var . init) in (reverse *global-inits*)
                      collect (let* ((*definition* (var-name var))
                                     (node (convert init :any)))
                                (make-assignment :var var
                                                 :value (flow-to node var init)
                                                 :form init
                                                 :type (var-type var)))))
         (call (make-call :fn main :arguments '() :form (list (fn-name main))
                          :type (fn-result main))))
    (when (fn-parameters main)
      (refuse 'malformed-form (fn-name main) "MAIN takes no arguments."))
    (setf (fn-body start)
          (make-series :forms (append inits (list call)) :type (fn-result main)))
    start))

(defun resolve-labels (forms addresses)
  "FORMS with each (:HIGH label) and (:LOW label) made a number. ADDRESSES
is the table of them, or NIL to put nought for all."
  (labels ((fix (thing)
             (cond ((and (consp thing) (member (first thing) '(:high :low)))
                    (let ((address (if addresses
                                       (cdr (assoc (second thing) addresses))
                                       0)))
                      (byte-of address (first thing))))
                   ((consp thing) (mapcar #'fix thing))
                   (t thing))))
    (mapcar #'fix forms)))

(defun assemble-forms (forms)
  (handler-case
      (multiple-value-bind (bytes labels)
          (chip8:assemble (resolve-labels forms nil) :platform :xo-chip)
        (declare (ignore bytes))
        (chip8:assemble (resolve-labels forms labels) :platform :xo-chip))
    (chip8:assembly-error (condition)
      (refuse 'bad-assembly (chip8:assembly-error-form condition)
              "The assembler refused this: ~A"
              (chip8:assembly-error-reason condition)
              :cause condition))))

(defconstant +code-end+ #x1000 "Nothing at or after here can be jumped to.")

(defun make-rom (start main-fn)
  "The COMPILED of the program that begins in START, whose functions have
been converted and checked."
  (let ((fns (reachable start)))
    (maphash (lambda (name info) (declare (ignore name)) (lay-out info))
             (program-structs *program*))
    (loop for (type fn form) in (program-dispatchers *program*)
          do (when (and (member fn fns) (nothing-kept-p fn))
               (let ((*definition* nil))
                 (refuse 'unknown-function form
                         "Nothing of the type ~A is ever kept by the program, ~
                          so there is nothing this could call."
                         (type-words type)))))
    (dolist (fn fns)
      (setf (fn-body fn) (normalize (fn-body fn) fn))
      (assign-slots fn))
    (assign-bases fns)
    (assign-places fns (reverse (program-global-order *program*)))
    (setf (program-planes-p *program*)
          (or (program-planes-p *program*)
              (some (lambda (fn) (contains-p #'second-plane-p (fn-body fn)))
                    fns)))
    (dolist (fn fns)
      (let ((*fn* fn) (*definition* (fn-name fn)) (*place* (fn-place fn)))
        (emit-label (fn-label fn))
        (cond ((fn-start-p fn)
               (gen (fn-body fn))
               (emit 'exit))
              (t (gen-tail (fn-body fn))))))
    (check-depth start fns)
    (dolist (name (reverse *used*))
      (dolist (form (third (routine name)))
        (push form *code*)))
    (emit-label '%code-end)
    (loop for (label . bytes) in (reverse (program-data *program*))
          do (emit-label label)
             (push (cons 'bytes bytes) *code*))
    (emit-label '%heap-start)
    (let ((assembly (reverse *code*)))
      (multiple-value-bind (bytes labels) (assemble-forms assembly)
        (let ((end (cdr (assoc '%code-end labels))))
          (when (> (+ chip8:+program-start+ (length bytes)) 65536)
            (refuse 'too-big nil
                    "The program is ~D bytes, and the machine has room for ~D."
                    (length bytes) (- 65536 chip8:+program-start+)))
          (when (> end +code-end+)
            (refuse 'too-big nil
                    "The code is ~D bytes, and ~D is all that can be ~
                     jumped to. Code kept in high memory and copied ~
                     down is not built yet."
                    (- end chip8:+program-start+)
                    (- +code-end+ chip8:+program-start+))))
        (make-compiled
         :bytes bytes :assembly assembly :labels labels
         :functions (loop for fn in fns
                          collect (cons (fn-name fn)
                                        (cdr (assoc (fn-label fn) labels))))
         :variables (loop for var in (program-global-order *program*)
                          collect (cons (var-name var) (var-address var)))
         :result (resolve (fn-result main-fn)))))))

(defun compile-program (forms &key (main "MAIN") partial)
  "Compile FORMS, a list of definitions, to a ROM for XO-CHIP. The program
begins in the function called MAIN, which takes no arguments, and ends when
it returns. Gives back a COMPILED. Signals XO-LISP-ERROR.

With PARTIAL the program need not be whole: it is checked as far as it
goes, and NIL comes back if there is no MAIN yet."
  (let ((*program* (make-program))
        (*expanded* (list 0))
        (*stood-for* (make-hash-table :test #'eq))
        (*pending-inline* '())
        (*global-inits* '())
        (*code* '())
        (*used* '())
        (*definition* nil))
    (unless (guarded (check-written forms main) t)
      (return-from compile-program nil))
    ;; A definition that can't be gone through is refused. The rest are
    ;; not looked at then: they would be refused for what it defines,
    ;; which is there.
    (unless (every #'identity
                   (mapcar (lambda (form) (guarded (check-definition form) t)) forms))
      (return-from compile-program nil))
    (setf main (string main))
    ;; The catch is outside, since the refusal below can be the one that
    ;; stops the compiling.
    (catch 'stop-compiling
      (handler-case (compile-written forms main partial)
        ;; The compiler goes down into a form as deep as it is written.
        (storage-condition ()
          (guarded
            (refuse 'malformed-form nil
                    "Something in this program is nested too deep, or is too ~
                     long, for the compiler to follow.")))))))

(defun check-written (forms main)
  "Refuse what can't be gone through: FORMS that are no list, a form that
holds itself, and one too big to be a program for this machine."
  (unless (typep main '(or string symbol character))
    (refuse 'malformed-form nil "~S can't be the name of the function to begin in."
            main))
  (unless (handler-case (list-length forms) (error () nil))
    (refuse 'malformed-form nil "A program is a list of definitions."))
  t)

(defun check-definition (form)
  "Refuse FORM if it holds itself, is nested too deep to follow, or is too
big to be of a program for this machine."
  (unless (small-enough-p form)
    ;; Where it is, and what it defines if that can be told, are said.
    (let ((*place* (or (and *places* (gethash form *places*)) *place*))
          (*definition* (and (consp form) (consp (cdr form))
                             (symbolp (second form))
                             (second form))))
      (refuse 'malformed-form nil
              "The definition that begins ~A holds itself, is nested too ~
               deep, or is far too big for a program."
              (let ((*print-length* 4) (*print-level* 3) (*print-circle* t))
                (prin1-to-string form))))))

(defun compile-written (forms main partial)
  (progn
    (define-all *library* :library t)
    (define-all forms)
    (let* ((functions (reverse (program-function-order *program*)))
           (written (remove-if (lambda (fn) (or (fn-library-p fn) (fn-inline-p fn)))
                               functions))
           (main-fn (find-if (lambda (fn)
                               (and (symbolp (fn-name fn))
                                    (not (fn-library-p fn))
                                    (string= main (symbol-name (fn-name fn)))))
                             functions))
           ;; The global variables first, so that their types are known to
           ;; the functions that use them.
           (start (and main-fn (guarded (make-start main-fn)))))
      (unless (or main-fn partial)
        (guarded (refuse 'unknown-name nil
                         "There is no function ~A for the program to begin in."
                         main)))
      (dolist (fn functions)
        (guarded (check-parameters-not-global fn)))
      ;; Everything the program wrote is converted, so that a mistake in it
      ;; is found whether or not it is called.
      (dolist (fn written)
        (guarded (convert-function fn)))
      (let* ((seen (list nil))
             (dispatchers
               (progn
                 (dolist (fn (if start (cons start written) written))
                   (guarded (convert-reachable fn seen)))
                 (finish-function-values seen)))
             (converted (append (and start (list start))
                                (remove-if-not #'fn-body functions)
                                (mapcar #'closure-fn
                                        (reverse (program-closures *program*)))
                                dispatchers)))
        (settle-numbers-or-nil converted)
        (check-function-values)
        (let ((*fn-kinds* (make-hash-table :test #'eq))
              (*asked-early* '())
              (*changes* (make-hash-table :test #'eq))
              (*lendings* '())
              (*parameter-holds* (make-hash-table :test #'eq))
              (*parameter-passes* '())
              (*parameter-cuts* (make-hash-table :test #'eq))
              (*given-to-change* '())
              (*pending-given* '())
              (*borrowed-given* '())
              (*mutable-lendings* '())
              (*fresh-globals* (copy-list (program-global-order *program*)))
              (*entries* (make-hash-table :test #'eq))
              (*leaves* (make-hash-table :test #'eq))
              (*fills* (make-hash-table :test #'eq))
              (*needs* (make-hash-table :test #'eq))
              (*assigns* (make-hash-table :test #'eq))
              (*moves* (make-hash-table :test #'eq))
              (*waits* (make-hash-table :test #'eq))
              (*moved-by* (make-hash-table :test #'eq))
              (*calls-made* '()))
          ;; The start first: what it gives a global is that global's
          ;; first value.
          ;; A function that comes to a call through a value with nothing
          ;; yet to call is not checked, where no ROM can come of this, in
          ;; a file half written or with a mistake found, or where the
          ;; program never comes to it: it would be refused for what is
          ;; only not there yet. One the program comes to is checked, and
          ;; refused when the ROM is made.
          (read-as-written (and *refusals* t))
          (let ((left (let ((nothing (coming-to-nothing converted)))
                        (if (or *refusals* (null start))
                            nothing
                            (let ((seen (list nil)))
                              (labels ((visit (fn)
                                         (unless (member fn (rest seen))
                                           (push fn (rest seen))
                                           (when (fn-body fn)
                                             (mapc #'visit (raw-calls (fn-body fn)))))))
                                (visit start))
                              (set-difference nothing (rest seen)))))))
            (note-assigns converted)
            (let ((*unchecked* left))
              (dolist (fn converted)
                (unless (member fn left)
                  (guarded (check-ownership fn))))))
          (check-lendings converted)
          (check-calls))
        ;; Recursion is looked for among whatever was converted, and the
        ;; rest takes the whole program, with nothing in it refused.
        (guarded
          (dolist (fn converted) (mark-tails fn))
          (check-recursion converted)
          (and start (null *refusals*) (make-rom start main-fn)))))))

(defun check-program (forms &key (main "MAIN") partial)
  "Compile FORMS as COMPILE-PROGRAM does, but gather what is refused: one
mistake stops one definition, and the rest are still looked at. Gives back
the refusals, in the order they were found, and the COMPILED if there were
none. A definition that can't be gone through at all, which holds itself
or is nested too deep, or a program that puts too much in place, is
refused and the rest of the program is not looked at."
  (let* ((*collecting* t)
         (*refusals* '())
         (compiled (compile-program forms :main main :partial partial)))
    (values (reverse *refusals*) (and (null *refusals*) compiled))))

;;; --- Programs in files --------------------------------------------------

(defun read-program (path)
  "The forms of the program in the file at PATH."
  (with-open-file (stream path)
    (let ((*package* (find-package '#:xo-lisp-user))
          (*read-eval* nil))
      (handler-case (loop for form = (read stream nil stream)
                          until (eq form stream)
                          collect form)
        ;; A bracket left open, a package that is not there, a number no
        ;; float holds: what is wrong with the text, and not with the file.
        ;; Whatever stops the reader, running out of stack on brackets
        ;; without end among it.
        ((or error storage-condition) (condition)
          (refuse 'malformed-form nil "This can't be read: ~A"
                  (if (typep condition 'end-of-file)
                      "it ends inside a form, with a bracket left open."
                      (remove #\Newline (princ-to-string condition)))))))))

(defun compile-rom (path &key output (main "MAIN"))
  "Compile the program in the file at PATH, and write its ROM beside it, or
to OUTPUT. Gives back where the ROM is, and the COMPILED."
  (let* ((compiled (compile-program (read-program path) :main main))
         (output (or output (make-pathname :type "ch8" :defaults path))))
    (with-open-file (stream output :direction :output :if-exists :supersede
                                   :element-type '(unsigned-byte 8))
      (write-sequence (compiled-bytes compiled) stream))
    (values output compiled)))

;;; --- A number or NIL, when the whole program has been converted -----------

(defun check-narrowed ()
  "Each reading of a variable as a number, where a test found it not to
be NIL, may be NIL after all if the test does not hold for good: the
variable is given NIL, or what may be NIL, after what it starts as, or
one it was known through is given anything. It is then as any reading of
a number or NIL is: looked at as the program runs where it is used as a
number, and given on as it is elsewhere. Telling one may undo another,
so they are gone over till nothing changes. Whether anything was told."
  (let ((any nil))
   (loop
    (let ((changed nil))
      (loop for (var through nil nil nil read) in (program-narrowed *program*)
            for null = (primitive-data read)
            do (when (and (not (nvar-state null))
                          (number-or-nil-p (var-type var) (place-null var))
                          (or (some #'null-p (var-given var))
                              (some #'var-given through)))
                 (may-be-nil null)
                 (setf changed t any t)))
      (unless changed (return))))
   any))

(defun settle-number-places ()
  "A variable that an ASM names, one that a LAMBDA that is kept uses, and
what a function that is kept as a value gives and takes, hold numbers
only so far. Given NIL, or what is a number or NIL by what it is, they
are refused further on. Given only the first of a list, or a variable
that holds one, they are numbers: what they are given is looked at as
the program runs."
  (flet ((number (null)
           (when (and (nvar-p null) (not (nvar-direct-p null)))
             (setf (nvar-declared-p null) t))))
    (loop for (var) in (program-asm-vars *program*)
          do (number (place-null var)))
    (dolist (closure (program-closures *program*))
      (dolist (captured (closure-captures closure))
        (number (place-null (captured-var captured)))))
    (loop for (fn) in (program-kept *program*)
          do (number (fn-result-null fn))
             (dolist (var (fn-parameters fn)) (number (place-null var))))))

(defun refuse-declared ()
  "Refuse each variable that is declared a number and is given NIL."
  (loop for (var form definition place) in (reverse (program-declared *program*))
        do (guarded
            (let ((*definition* definition) (*place* place))
              (when (and (nvar-p (var-null var))
                         (nvar-nil-given-p (var-null var))
                         (number-type-p (var-type var)))
                (refuse 'type-mismatch form
                        "~A is declared ~A, and is given NIL. Declare it ~
                         (or null ~:*~A) if it is to hold NIL."
                        (var-name var) (type-words (var-type var)))))))
  (setf (program-declared *program*) '()))

(defun refuse-asm ()
  "Refuse each variable that an ASM names and that may be NIL, but for
one that is true or false: what goes into an instruction is a number."
  (loop for (var form definition place) in (reverse (program-asm-vars *program*))
        do (guarded
            (let ((*definition* definition) (*place* place)
                  (type (prune (var-type var))))
              (when (or (maybe-type-p type)
                        (and (null-p (place-null var))
                             (or (tvar-p type) (number-type-p type))))
                (refuse 'type-mismatch form
                        "~A is ~:[NIL~;a number or NIL~] here, and an ASM ~
                         takes a variable that holds a number. Where it has ~
                         been found not to be NIL, bind the number to a ~
                         variable of its own, as in (let ((n ~:*~:*~A)) ...), ~
                         and use that."
                        (var-name var)
                        (or (maybe-type-p type) (number-type-p type))
                        :about (var-name var))))))
  (setf (program-asm-vars *program*) '()))

(defun number-or-nil-p (type null)
  "Whether what is of TYPE, and may be NIL as NULL says, is a number or
NIL."
  (or (maybe-type-p type)
      (and (null-p null) (number-type-p type))))

(defun check-obliged ()
  "Each number or NIL that is used as a number is looked at as the
program runs, which stops if it is NIL: Common Lisp signals an error
there."
  (loop for (node) in (program-obliged *program*)
        do (when (number-or-nil-p (node-type node) (null-of node))
             (setf (gethash node (program-checked *program*)) t)))
  (setf (program-obliged *program*) '()))

(defun refuse-kept ()
  "Refuse a function that is kept as a value and gives a number or NIL,
or takes one in a parameter that it does not declare one: what calls it
knows only its type."
  (loop for (fn form definition place) in (reverse (program-kept *program*))
        do (guarded
            (let ((*definition* definition) (*place* place))
              (when (or (and (null-p (fn-result-null fn))
                             (number-type-p (fn-result fn))
                             ;; Kept only where a function that gives
                             ;; nothing is wanted, what it gives is
                             ;; never looked at.
                             (let ((given (remove fn (program-given *program*)
                                                  :key #'car :test-not #'eq)))
                               (or (null given)
                                   (notevery (lambda (each)
                                               (eq :void (prune (cdr each))))
                                             given))))
                        (some (lambda (var)
                                (and (null-p (var-null var))
                                     (number-type-p (var-type var))))
                              (fn-parameters fn)))
                (refuse 'not-built form
                        "A function that is kept as a value can't give or ~
                         take a number or NIL yet: the type of a function ~
                         can't say so.")))))
  (setf (program-kept *program*) '()))

(defun as-number-or-nil (type form)
  "The type of a number or NIL whose number is of TYPE."
  (unless (byte-or-nil-p type)
    (refuse 'not-built form
            "This is a number or NIL, and the number is one of 16 bits, by ~
             what it is or by how it is used elsewhere in the program. Only ~
             a number of 8 bits or NIL can be held yet: (unsigned-byte 8) ~
             or (signed-byte 8)."))
  (list :maybe type))

(defun settle-var (var form)
  (when (and (null-p (var-null var)) (number-type-p (var-type var)))
    (setf (var-type var) (as-number-or-nil (var-type var) form))))

(defun settle-node (node)
  "NODE as SETTLE-NODE-1 leaves it, looked at as the program runs if it
gives a number or NIL where a number is wanted."
  (let ((settled (settle-node-1 node)))
    (if (and (gethash node (program-checked *program*))
             (maybe-type-p (node-type settled)))
        (make-primitive :name "%NUMBER" :arguments (list settled)
                        :type (second (node-type settled))
                        :form (node-form node))
        settled)))

(defun settle-node-1 (node)
  "NODE with the type of a number or NIL wherever that is what it gives,
and each of its variables with what it holds, and without the %FLOW,
%VALUE and %NUMBER in it that do nothing."
  ;; A SETQ of a variable that holds a number or NIL, where what is given
  ;; is a number, gives that number.
  (when (and (assignment-p node)
             (not (null-p (null-of node)))
             (number-or-nil-p (var-type (assignment-var node))
                              (place-null (assignment-var node)))
             (number-type-p (node-type node)))
    (let ((type (node-type node)))
      (map-children #'settle-node node)
      (setf (node-type node) (as-number-or-nil type (node-form node)))
      (return-from settle-node-1
        (make-primitive :name "%VALUE" :arguments (list node) :type type
                        :form (node-form node)))))
  (map-children #'settle-node node)
  (when (binding-p node)
    (dolist (var (binding-vars node)) (settle-var var (node-form node))))
  (let ((flow-p (and (primitive-p node) (string= "%FLOW" (primitive-name node))))
        (value-p (and (primitive-p node)
                      (member (primitive-name node) '("%VALUE" "%NUMBER")
                              :test #'string=))))
    (when (and (not value-p)
               (null-p (null-of node))
               (number-type-p (node-type node)))
      (setf (node-type node) (as-number-or-nil (node-type node) (node-form node))))
    (cond (flow-p
           (let ((argument (first (primitive-arguments node))))
             (cond ((not (maybe-type-p (node-type node)))
                    ;; NIL given to a place that holds what NIL is one of.
                    (cond ((maybe-type-p (node-type argument))
                           ;; A number or NIL given to what is declared a
                           ;; number: the number, or the program stops.
                           (make-primitive :name "%NUMBER" :arguments (list argument)
                                           :type (second (node-type argument))
                                           :form (node-form node)))
                          ((not (nil-type-p (node-type argument))) argument)
                          ;; NIL as the arm of an IF that gives a number,
                          ;; whose test is never false: it is never come
                          ;; to, and stands as nought. See SETTLE-TESTED.
                          ((number-type-p (node-type node))
                           (constant 0 (node-type node) (node-form node)))
                          (t (unify (node-type node) (node-type argument)
                                    (node-form node))
                             argument)))
                   ((maybe-type-p (node-type argument)) argument)
                   (t (setf (primitive-data node)
                            (if (nil-type-p (node-type argument)) :none :some))
                      node))))
          (value-p
           (let ((argument (first (primitive-arguments node)))
                 (null (primitive-data node)))
             ;; The number of what holds a number or NIL, where a test
             ;; found it one and that holds: else what it holds, as it is.
             (if (and (maybe-type-p (node-type argument))
                      (not (and (nvar-p null) (null-p null))))
                 node
                 argument)))
          (t node))))

(defun settle-tested ()
  "Have each IF give NIL where its second arm may and its test may be
false. A test that is a number never is, so (and a b) of two numbers is a
number, and not a number or NIL. Whether a test is a number, and whether
it may be NIL, is only known of the whole program, and one IF's answer
may be another's test, so they are gone through until nothing changes."
  (let ((left (program-tested *program*)))
    (loop
      (let ((before (length left)))
        (setf left
              (loop for entry in left
                    for (test other null) = entry
                    if (and (nvar-state other)
                            (not (and (number-type-p (node-type test))
                                      (not (null-p (null-of test)))
                                      ;; The first of an empty list is NIL.
                                      (not (may-end-in-empty-read-p test)))))
                      do (may-be-nil null)
                    else collect entry))
        (when (= before (length left)) (return))))
    ;; What is left may be told yet, by a test that turns out not to hold.
    (setf (program-tested *program*) left)))

(defun settle-firsts ()
  "A place given the first of a list of numbers, or what is popped from
one, holds NIL if the list was empty: as Common Lisp has it. So it holds
a number or NIL, and is looked at where it is used as a number, as the
program runs. Not a number of 16 bits, nor a place that is declared a
number or takes only numbers (see SETTLE-NUMBER-PLACES): those are
numbers, and the program stops where one is given the first of an empty
list."
  (loop for (null type) in (program-firsts *program*)
        do (when (and (not (nvar-declared-p null))
                      (let ((type (prune type)))
                        (and (number-type-p type)
                             (= 1 (type-size (resolve type))))))
             (may-be-nil null)))
  (setf (program-firsts *program*) '()))

(defun settle-numbers-or-nil (fns)
  "When the whole program has been converted: refuse what does not hold,
and make each place that holds a number or NIL one of that type."
  (settle-number-places)
  (settle-firsts)
  ;; What an IF gives may be a test that is read, and a reading that may
  ;; be NIL after all may be what an IF gives.
  (loop (settle-tested)
        (unless (check-narrowed) (return)))
  (setf (program-tested *program*) '()
        (program-narrowed *program*) '())
  (refuse-declared)
  (refuse-asm)
  (check-obliged)
  (refuse-kept)
  (dolist (var (program-global-order *program*))
    (guarded (let ((*definition* (var-name var))) (settle-var var (var-name var)))))
  (dolist (fn fns)
    (when (fn-body fn)
      (guarded
       (let ((*definition* (fn-name fn)) (*place* (fn-place fn)))
         (dolist (var (fn-parameters fn)) (settle-var var (fn-name fn)))
         (setf (fn-body fn) (settle-node (fn-body fn)))
         (when (and (null-p (fn-result-null fn)) (number-type-p (fn-result fn)))
           (setf (fn-result fn) (as-number-or-nil (fn-result fn) (fn-name fn)))))))))
