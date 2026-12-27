;;;; Closures: a LAMBDA that is kept. It is one that is not put in place:
;;;; given back, bound to a variable, stored in a field or a global
;;;; variable, or given to a function that is not inline.
;;;;
;;;; Its body is made a function of the program. A variable of the function
;;;; round it that the body uses is captured: copied, when the LAMBDA is
;;;; come to, into a block on the heap. The block begins with a byte that
;;;; says which function this is, and the closure is the pointer to it. The
;;;; function takes that pointer as its first parameter, which no call
;;;; writes, and reads and changes what was captured through it.
;;;;
;;;; A LAMBDA that captures nothing has no block. It is a function with no
;;;; name, and is kept as one with a name is, in a byte.
;;;;
;;;; Only numbers are captured so far.
(in-package #:xo-lisp)

;;; --- From a LAMBDA to a function ----------------------------------------

(defun keep-lambda (form)
  "The node for FORM, a LAMBDA that is kept as a value."
  (with-parts (parameters &rest body) ((rest form) form)
    (unless (proper-list-p parameters)
      (refuse 'malformed-form form
              "A LAMBDA takes a list of parameters first."))
    (check-lambda-parameters parameters form (lambda-library-p form))
    (let* ((fn (make-fn :name (make-symbol (format nil "a LAMBDA~@[ in ~A~]"
                                                   *definition*))
                        :label (make-label "F") :place *place* :converted-p t))
           (vars (loop for name in parameters
                       collect (make-var :name name :kind :parameter :fn fn)))
           ;; Kept where a function that gives nothing is wanted, it gives
           ;; nothing, as a function with a name does.
           (type (progn
                   (push (list fn form *definition* *place*) (program-kept *program*))
                   (list :function (mapcar #'var-type vars)
                         (make-gives-tvar (fn-result fn)) (make-width))))
           (closure (make-closure
                     :fn fn :maker *fn* :form form :type type
                     :pointer (make-var :name (make-symbol "CLOSURE")
                                        :kind :parameter :fn fn :type type)
                     :vars *vars* :functions *function-values*
                     :tags *tags* :blocks *blocks* :parent *closure*
                     :definition *definition* :place *place*)))
      (multiple-value-bind (declarations forms) (parse-body body)
        (declare-variables declarations vars form)
        (dolist (var vars)
          (when (eq (var-ownership var) :owned)
            (not-built
             form
             "Functions that keep what they are given, kept as values, are")))
        ;; The body sees its parameters by name, and nothing else of where
        ;; it is written but what it captures.
        (let ((body (let ((*fn* fn)
                          (*closure* closure)
                          (*vars* (loop for var in vars
                                        collect (cons (var-name var) var)))
                          (*outside* '())
                          (*tags* '())
                          (*blocks* '())
                          (*function-values* '())
                          (*function-types* '())
                          (*inlining* (cons fn *inlining*)))
                      (convert-body forms :any form))))
          (setf (fn-body fn)
                (flow body (fn-result fn) (fn-result-null fn) form))))
      (keep-closure closure vars))))

(defun keep-closure (closure vars)
  "The node that makes CLOSURE, whose body has been converted, and takes
VARS. If it captured nothing it is a function kept as a number."
  (let* ((fn (closure-fn closure))
         (type (closure-type closure))
         (form (closure-form closure))
         (number (1+ (length (program-taken *program*)))))
    (when (> number 255)
      (refuse 'too-many form "A program can keep 255 functions as values."
              :limit 255 :count number))
    (push (cons fn number) (program-taken *program*))
    (push (cons fn (third type)) (program-given *program*))
    (push closure (program-closures *program*))
    ;; So that what the compiler writes to call it can.
    (setf (gethash (fn-name fn) (program-functions *program*)) fn)
    (setf (closure-code closure) number)
    (cond ((closure-captures closure)
           (make-wide type)
           (setf (fn-closure fn) closure
                 (fn-required fn) (cons (closure-pointer closure) vars))
           (setf (closure-node closure)
                 (make-primitive
                  :name "%CLOSURE" :data closure :form form :type type
                  :arguments (loop for captured in (closure-captures closure)
                                   for var = (captured-var captured)
                                   collect (reference-to var (var-name var))))))
          (t
           (setf (fn-required fn) vars)
           (push (list type form *definition* *place*)
                 (program-plain *program*))
           (constant number type form)))))

;;; --- What is captured ---------------------------------------------------

(defun enclosing-variable-p (name)
  "Whether NAME, which is no variable of the LAMBDA being converted, is one
of the function round it, or a parameter of that function that was given a
function."
  (and *closure*
       (or (assoc name (closure-vars *closure*))
           (assoc name (closure-functions *closure*)))
       t))

(defun capture-variable (var closure)
  "The CAPTURED of VAR in CLOSURE, which captures it if it has not yet."
  (or (find var (closure-captures closure) :key #'captured-var)
      (let ((captured (make-captured :var var :closure closure)))
        (setf (closure-captures closure)
              (append (closure-captures closure) (list captured)))
        captured)))

(defun captured-variable (name)
  "The node that reads NAME, where it is a variable of the function round
the LAMBDA being converted, which then captures it. NIL if it is none."
  (let ((closure *closure*))
    (cond ((null closure) nil)
          ((assoc name (closure-vars closure))
           (let* ((var (cdr (assoc name (closure-vars closure))))
                  (captured (capture-variable var closure))
                  (pointer (reference-to (closure-pointer closure) name)))
             (make-primitive :name "%CAPTURED" :data captured :form name
                             :type (var-type var) :arguments (list pointer))))
          ((assoc name (closure-functions closure))
           (refuse 'not-built name
                   "~A was given a function, and is used here in a LAMBDA that ~
                    is kept. A closure can't capture a function yet: call it ~
                    outside the LAMBDA, or have the LAMBDA do itself what the ~
                    function does."
                   name :about name))
          ((loop for outer = (closure-parent closure)
                   then (closure-parent outer)
                 while outer
                   thereis (or (assoc name (closure-vars outer))
                               (assoc name (closure-functions outer))))
           (refuse 'not-built name
                   "~A is a variable of the function round the LAMBDA that ~
                    this LAMBDA is written in. A closure captures only from ~
                    the function it is written in so far: bind ~A to a ~
                    variable in the LAMBDA round this one, and use that."
                   name name :about name))
          (t nil))))

(defun captured-read-p (node)
  "Whether NODE reads a variable that a closure captured."
  (and (primitive-p node) (string= "%CAPTURED" (primitive-name node))))

(defun set-captured (read value form)
  "The node for FORM, a SETQ of the captured variable that the node READ
reads, to what the node VALUE gives. It changes the closure's own copy."
  (let ((captured (primitive-data read))
        (pointer (reference-var (first (primitive-arguments read)))))
    (unify (node-type read) (node-type value) form)
    (unless (captured-changed captured)
      (setf (captured-changed captured) form))
    (make-series
     :form form :type (node-type read)
     :forms (list (make-primitive
                   :name "%SET-CAPTURED" :data captured :form form :type :void
                   :arguments (list (reference-to pointer (node-form read))
                                    value))
                  read))))

(defun check-not-leaving (name reader form)
  "Refuse FORM, which goes to the tag NAME or returns from the block NAME,
if that is outside the LAMBDA being converted, which is kept. READER gives
the tags or the blocks that were in scope where a closure was written."
  (when (and *closure* (assoc name (funcall reader *closure*)))
    (refuse 'malformed-form form
            "~A is outside the LAMBDA this is written in, and that LAMBDA is ~
             kept: it may be called when what is outside it is long over, ~
             so it can't leave for there. Have the LAMBDA give back a value ~
             that says to leave, and leave where it is called."
            name :about name)))

;;; --- The block ----------------------------------------------------------
;;;
;;; A byte that says which function, then what was captured, each in as
;;; many bytes as its type takes, in the order the body came to them.
;;;
;;; A block is given back where its owner ends, and nothing there says
;;; which LAMBDA made it. So the closures of one type all have blocks of
;;; one size, the most that any LAMBDA of the type needs, and the type says
;;; how big a block is to give back.

(defun captured-size (captured)
  (type-size (var-type (captured-var captured))))

(defun captured-offset (captured)
  "Where in its block the copy CAPTURED is."
  (+ 1 (loop for each in (closure-captures (captured-closure captured))
             until (eq each captured)
             sum (captured-size each))))

(defun environment-size (type)
  "How big the block of a closure of TYPE is."
  (let ((type (resolve type)))
    (block-size
     (loop for closure in (program-closures *program*)
           when (and (closure-captures closure)
                     (same-type-p type (resolve (closure-type closure))))
             maximize (+ 1 (reduce #'+ (closure-captures closure)
                                   :key #'captured-size))
               into most
           finally (return (or most 0))))))

(defmethod free-forms-of ((kind (eql :function)) type name)
  (let ((size (environment-size type)))
    (values 2
            (list "%HEAP-P" "%POINT-DE" (head-routine size))
            `(,(label "~A" name)
              ,@(only-on-heap)
              (ld vd v0)
              (ld ve v1)
              ,@(give-back size)
              (ret)))))

;;; --- What the compiler writes with --------------------------------------
;;;
;;; The nodes that make a closure and reach into its block are the
;;; compiler's own. A program has no way to write them: a LAMBDA is what
;;; it writes.

(defun compilers-own (node)
  (refuse 'malformed-form (node-form node)
          "~A is the compiler's own, and can't be written in a program."
          (first (node-form node))))

(define-primitive "%CLOSURE" (0 nil)
  :typer #'compilers-own
  :generator (lambda (node)
               (let ((closure (primitive-data node))
                     (size (environment-size (node-type node))))
                 (call-routine (alloc-routine size))
                 (point)
                 (store-bytes (constant (closure-code closure) :u8 nil) 0)
                 (loop for argument in (primitive-arguments node)
                       for captured in (closure-captures closure)
                       do (unless (zerop (captured-size captured))
                            (store-bytes argument (captured-offset captured))))
                 (emit 'ld 'i '%point-address)
                 (emit 'ld (v 1) '[i])))
  :hold-all-p t
  :gives :fresh
  :pure-p t)

(define-primitive "%CAPTURED" (1)
  :typer #'compilers-own
  :generator (lambda (node)
               (gen (first (primitive-arguments node)))
               (point)
               (offset-i (captured-offset (primitive-data node)))
               (load-bytes (node-size node)))
  :pure-p t)

;;; Putting a number where a number was frees nothing, so the closure is
;;; only borrowed for it, as it is for a call.
(define-primitive "%SET-CAPTURED" (2)
  :typer #'compilers-own
  :generator (lambda (node)
               (destructuring-bind (pointer value) (primitive-arguments node)
                 (unless (zerop (node-size value))
                   (gen pointer)
                   (point)
                   (store-bytes value
                                (captured-offset (primitive-data node))))))
  :hold-all-p t)

;;; The function that calls closures of a type reads which it was given
;;; from the block. What is asked this of is a closure, so where it is
;;; kept is wide.
(define-special "%CLOSURE-NUMBER" (form context)
  (unless (eq (first form) *closure-number*)
    (refuse 'malformed-form form
            "~A is the compiler's own, and can't be written in a program."
            (first form)))
  (with-parts (closure) ((rest form) form)
    (let* ((node (convert closure))
           (type (prune (node-type node))))
      (unless (and (consp type) (eq (first type) :function))
        (refuse 'type-mismatch form "This is ~A, and a function is wanted."
                (type-words type) :found type))
      (make-wide type)
      (make-primitive :name "%CLOSURE-NUMBER" :arguments (list node) :form form
                      :type :u8))))

(define-primitive "%CLOSURE-NUMBER" (1)
  :generator (lambda (node)
               (gen (first (primitive-arguments node)))
               (point)
               (emit 'ld (v 0) '[i]))
  :pure-p t)

;;; --- What is refused, once the types are worked out ---------------------

(defun check-plain (type form)
  "Refuse FORM, a function that captures nothing, if it is of TYPE and that
has turned out wide: it was put where a closure can be."
  (when (wide-type-p type)
    (refuse 'not-built form
            "This function captures nothing, and it is put where a closure ~
             can be. A plain function can't be put there yet: what holds a ~
             closure holds only closures so far. Wrap it in a LAMBDA that ~
             captures something, or wait for that step.")))

(defun check-capture-types (closure)
  "Refuse CLOSURE if it captures anything but numbers."
  (dolist (captured (closure-captures closure))
    (let* ((var (captured-var captured))
           (type (prune (var-type var))))
      (when (and (consp type) (not (eq (first type) :sprite)))
        (refuse 'not-built (closure-form closure)
                "~A is ~A, and this LAMBDA, which is kept, uses it. A closure ~
                 captures only numbers so far, which it copies: capturing a ~
                 pointer comes later, and so does capturing a function. Take ~
                 what the LAMBDA needs of ~A as a number first, and use that ~
                 in it."
                (var-name var) (type-words type) (var-name var)
                :about (var-name var))))))

;;; A number that a closure captured is the closure's own from then on. In
;;; Common Lisp it would be one variable, which the closure and the code
;;; round it share, and a program written for that would give another
;;; answer here without a word. So a closure may not change a number it
;;; captured if the variable it was captured from is used after the LAMBDA:
;;; read, given a new value, or captured again, which it is if a loop comes
;;; back to the LAMBDA while the variable is still the same one.

(defun path-to (target root)
  "The nodes from ROOT down to TARGET, outermost first, or NIL if TARGET is
not in ROOT."
  (labels ((seek (node above)
             (let ((path (cons node above)))
               (if (eq node target)
                   (return-from path-to (reverse path))
                   (dolist (child (all-children node))
                     (seek child path))))))
    (seek root '())
    nil))

(defun uses-p (node var)
  "Whether NODE itself reads VAR or gives it a new value."
  (typecase node
    (reference (eq var (reference-var node)))
    (moved (eq var (moved-var node)))
    (assignment (eq var (assignment-var node)))
    (assembly
     (labels ((mentions-p (thing)
                (and (consp thing)
                     (or (and (eq (first thing) :var) (eq (second thing) var))
                         (and (eq (first thing) :node) (node-p (second thing))
                              (used-in-p (second thing) var))
                         (some #'mentions-p thing)))))
       (mentions-p (assembly-forms node))))))

(defun assigns-outside-p (node var)
  "Whether NODE itself gives VAR a new value, or may: assembly that names
it is taken to. The step of a DOTIMES is none: see *STEP*."
  (and (or (assembly-p node)
           (and (assignment-p node)
                (not (and (consp (node-form node))
                          (eq (first (node-form node)) *step*)))))
       (uses-p node var)))

(defun assigned-round-p (path var)
  "Whether the node that PATH leads to is in what gives VAR a new value:
the value is worked out first, with the node, and then put in VAR."
  (some (lambda (node) (assigns-outside-p node var)) (butlast path)))

(defun used-in-p (node var)
  "Whether NODE or anything in it reads VAR or gives it a new value."
  (or (uses-p node var)
      (some (lambda (child) (used-in-p child var)) (all-children node))))

(defun used-after-p (made var root &optional (uses-p #'uses-p))
  "Whether VAR is used, in ROOT, by anything that can run after the node
MADE has. USES-P says whether a node uses a variable."
  (let ((done nil))
    (labels ((scan (node)
               (cond ((eq node made) (setf done t))
                     ((and done (funcall uses-p node var))
                      (return-from used-after-p t))
                     ((and (conditional-p node) (not done))
                      (scan (conditional-test node))
                      (cond (done (scan (conditional-then node))
                                  (scan (conditional-else node)))
                            (t (scan (conditional-then node))
                               ;; Made in the one branch, it has not been
                               ;; when the other runs.
                               (unless done (scan (conditional-else node))))))
                     (t (dolist (child (all-children node))
                          (scan child))))))
      (scan root)
      nil)))

(defun goes-back-p (tags item)
  "Whether a jump in TAGS, a TAGBODY, goes to a tag of it that comes before
ITEM, one of its forms: so that ITEM can run again."
  (let ((before (loop for each in (tags-items tags)
                      until (eq each item)
                      unless (node-p each) collect each)))
    (labels ((jumps-p (node)
               (or (and (jump-p node) (member (jump-label node) before))
                   (some #'jumps-p (all-children node)))))
      (and before (jumps-p tags) t))))

(defun made-again-p (path var)
  "Whether the node that PATH leads to can run again while VAR is still the
same variable: it is in a loop, and VAR is bound outside the loop."
  (let* ((bound (position-if (lambda (node)
                               (and (binding-p node)
                                    (member var (binding-vars node))))
                             path :from-end t))
         (inside (if bound (nthcdr (1+ bound) path) path)))
    (loop for (node next) on inside
            thereis (and next (tags-p node) (goes-back-p node next)))))

(defun check-changed-captures (closure)
  "Refuse CLOSURE if it changes its copy of a variable that is used after
it is made, or that another closure captures too."
  (let* ((root (fn-body (closure-maker closure)))
         (node (closure-node closure))
         ;; A function that was refused has no body to look in.
         (path (and root node (path-to node root))))
    (dolist (captured (and path (closure-captures closure)))
      (let* ((var (captured-var captured))
             (name (var-name var))
             (others (loop for other in (program-closures *program*)
                           when (and (not (eq other closure))
                                     (find var (closure-captures other)
                                           :key #'captured-var))
                             collect other)))
        (when (and others
                   (or (captured-changed captured)
                       (some (lambda (other)
                               (captured-changed
                                (find var (closure-captures other)
                                      :key #'captured-var)))
                             others)))
          (refuse 'not-built (closure-form closure)
                  "~A is captured by more than one LAMBDA that is kept, and ~
                   one of them changes it. Each closure has its own copy of ~
                   ~A, so the others would not see the change: a variable ~
                   that closures share is not built yet. Keep the number in ~
                   a global variable, which every closure reaches by name."
                  name name :about name))
        ;; The other way round is the same mistake: what is outside gives
        ;; the variable a new value, which the closure's copy never gets.
        (when (and (not (captured-changed captured))
                   (or (assigned-round-p path var)
                       (used-after-p node var root #'assigns-outside-p)))
          (refuse 'changed-capture (closure-form closure)
                  "This LAMBDA, which is kept, uses ~A, and ~A is given a ~
                   new value after it. The closure has its own copy of ~A ~
                   from where it was made, so it would not see the new ~
                   value. Make the closure once ~A has the value it is to ~
                   use, or keep the number in a global variable, which a ~
                   closure reaches by name."
                  name name name name :about name))
        (when (captured-changed captured)
          (let ((again (made-again-p path var)))
            (when (or again (assigned-round-p path var)
                      (used-after-p node var root))
              (refuse 'changed-capture (captured-changed captured)
                      "This changes ~A in a LAMBDA that is kept. The closure ~
                       has its own copy of ~A from where it was made, so ~
                       changing it there changes nothing outside the ~
                       closure, and ~:[~A is used out there afterwards~;the ~
                       loop comes back to make the closure again from ~A as ~
                       it was~]. Give the number back as the function's ~
                       result, or keep it in a global variable, which a ~
                       closure reaches by name."
                      name name again name :about name))))))))

(defun check-closure (closure)
  "Refuse what CLOSURE can't do, now that every type is worked out."
  (let ((*definition* (closure-definition closure))
        (*place* (closure-place closure)))
    (check-capture-types closure)
    (check-changed-captures closure)))
