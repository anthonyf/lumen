;;;; What is worked out about the whole tree before any code is made: what
;;;; is constant, which calls are tail calls, that nothing is recursive, and
;;;; where every variable lives.
(in-package #:xo-lisp)

;;; --- What is known when the program is compiled -------------------------

(defun wrap-integer (value type)
  "VALUE as a value of the integer TYPE holds it: arithmetic wraps."
  (let ((type (resolve type)))
    (case type
      (:u8 (logand value #xFF))
      (:u16 (logand value #xFFFF))
      (:s8 (- (logand (+ value #x80) #xFF) #x80))
      (:s16 (- (logand (+ value #x8000) #xFFFF) #x8000))
      (:boolean (if (eql value 0) 0 1))
      (t value))))

(defvar *aliases* nil
  "What VAR-ALIAS has found of each variable, while one question is being
answered: a variable that starts as a form that names another twice would
otherwise be asked of twice, and that one of the next twice again.")

(defun var-alias (var)
  "The node that VAR always is, if it never needs a place of its own: a
constant or an address."
  (cond ((null *aliases*)
         ;; Kept for this question only: a SETQ further down the program
         ;; changes the answer.
         (let ((*aliases* (make-hash-table :test 'eq)))
           (var-alias var)))
        (t
         (multiple-value-bind (alias found) (gethash var *aliases*)
           (if found
               alias
               (setf (gethash var *aliases*)
                     (let ((init (var-init var)))
                       (and init
                            (not (var-assigned-p var))
                            (eq (var-kind var) :local)
                            (if (address-p init)
                                init
                                (multiple-value-bind (value known)
                                    (constant-value init)
                                  (and known
                                       (constant value (node-type init)
                                                 (node-form init)))))))))))))

(defun constant-value (node)
  "The value of NODE, and whether it is known now."
  (typecase node
    (literal (values (literal-value node) t))
    (reference
     (let ((alias (var-alias (reference-var node))))
       (if (literal-p alias)
           (values (literal-value alias) t)
           (values nil nil))))
    (primitive
     (let ((info (primitive-info (primitive-name node))))
       (when (primitive-info-teller info)
         (return-from constant-value (funcall (primitive-info-teller info) node)))
       (if (primitive-info-folder info)
           (let ((values (loop for argument in (primitive-arguments node)
                               collect (multiple-value-bind (value known)
                                           (exact-value argument)
                                         (unless known
                                           (return-from constant-value
                                             (values nil nil)))
                                         value))))
             (multiple-value-bind (value known)
                 (funcall (primitive-info-folder info) values)
               ;; What its type does not hold is not known: the program
               ;; works it out, and stops there, or wraps under a LOGAND.
               (if (and known (eql value (wrap-integer value (node-type node))))
                   (values value t)
                   (values nil nil))))
           (values nil nil))))
    (conditional
     (multiple-value-bind (test known) (constant-truth (conditional-test node))
       (if known
           (constant-value (if test (conditional-then node) (conditional-else node)))
           (values nil nil))))
    (series
     (if (null (rest (series-forms node)))
         (constant-value (first (series-forms node)))
         (values nil nil)))
    (t (values nil nil))))

(defun empty-read (node)
  "The CAR or the POP that gives NODE its value, if that is a number: of
the empty list it is NIL, which no number is. NIL if NODE is not such."
  (typecase node
    (primitive (and (member (primitive-name node) '("CAR" "%POP") :test #'string=)
                    (number-type-p (node-type node))
                    node))
    (binding (empty-read (binding-body node)))
    (series (and (series-forms node)
                 (empty-read (first (last (series-forms node))))))))

(defun may-end-in-empty-read-p (node)
  "Whether what NODE gives may be the first of a list of numbers, by any
way through it: so that, though it is a number, it may not be there."
  (typecase node
    (primitive
     (cond ((member (primitive-name node) '("%FLOW" "%VALUE") :test #'string=)
            (may-end-in-empty-read-p (first (primitive-arguments node))))
           (t (and (empty-read node) t))))
    (assignment (may-end-in-empty-read-p (assignment-value node)))
    (conditional (or (may-end-in-empty-read-p (conditional-then node))
                     (may-end-in-empty-read-p (conditional-else node))))
    (binding (may-end-in-empty-read-p (binding-body node)))
    (series (and (series-forms node)
                 (may-end-in-empty-read-p (first (last (series-forms node))))))))
(defun exact-value (node)
  "The value of NODE as Common Lisp works it out, and whether it is known
now. It may be more than the type of NODE holds: what it is a part of may
come back within its own, as (+ 12 (- x)) does where X is 5."
  (if (and (primitive-p node)
           ;; Only what is arithmetic: a COERCE to fewer bits gives the
           ;; number of its own type, and nothing more is to pass it.
           (member (primitive-name node) '("+" "-" "*" "ASH" "LOGAND" "LOGIOR" "LOGXOR")
                   :test #'string=)
           (let ((info (primitive-info (primitive-name node))))
             (and (primitive-info-folder info)
                  (not (primitive-info-teller info))
                  (integer-type-p (resolve (node-type node))))))
      (let ((values (loop for argument in (primitive-arguments node)
                          collect (multiple-value-bind (value known)
                                      (exact-value argument)
                                    (unless known
                                      (return-from exact-value (values nil nil)))
                                    value))))
        (funcall (primitive-info-folder (primitive-info (primitive-name node)))
                 values))
      (constant-value node)))

(defun constant-truth (node)
  "Whether NODE is true, and whether that is known now. Only NIL is false,
so a number is always true."
  (multiple-value-bind (value known) (constant-value node)
    (cond ((not known) (values nil nil))
          ((integer-type-p (resolve (node-type node))) (values t t))
          (t (values (not (eql value 0)) t)))))

(defun constant-address (node)
  "The label NODE is the address of, if that is known now."
  (typecase node
    (address (address-label node))
    (reference (let ((alias (var-alias (reference-var node))))
                 (and (address-p alias) (address-label alias))))))

;;; --- Walking the tree ---------------------------------------------------

(defun live-branches (node)
  "The branches of the conditional NODE that can run."
  (multiple-value-bind (test known) (constant-truth (conditional-test node))
    (cond ((not known)
           (list (conditional-test node) (conditional-then node)
                 (conditional-else node)))
          (test (list (conditional-then node)))
          (t (list (conditional-else node))))))

(defun node-children (node)
  "The nodes inside NODE that can run."
  (typecase node
    (conditional (live-branches node))
    ;; A variable that only stands for another is never worked out.
    (binding (append (loop for var in (binding-vars node)
                           unless (var-alias var)
                             collect (var-init var))
                     (list (binding-body node))))
    (t (all-children node))))

(defun walk (function node)
  "Call FUNCTION on NODE and on every node inside it that can run."
  (funcall function node)
  (dolist (child (node-children node))
    (walk function child)))

(defun contains-p (test node)
  (walk (lambda (each) (when (funcall test each) (return-from contains-p t))) node)
  nil)

;;; --- Tail calls ---------------------------------------------------------

(defun mark-tails (fn)
  "Mark each call in FN's body that is the last thing FN does, and list
every call FN makes."
  (setf (fn-calls fn) '())
  (labels ((mark (node tail-p)
             (etypecase node
               ((or literal address reference jump moved release assembly))
               (assignment (mark (assignment-value node) nil))
               (conditional
                (multiple-value-bind (test known)
                    (constant-truth (conditional-test node))
                  (cond ((not known)
                         (mark (conditional-test node) nil)
                         (mark (conditional-then node) tail-p)
                         (mark (conditional-else node) tail-p))
                        (test (mark (conditional-then node) tail-p))
                        (t (mark (conditional-else node) tail-p)))))
               (binding
                (dolist (var (binding-vars node))
                  (unless (var-alias var) (mark (var-init var) nil)))
                (mark (binding-body node) tail-p))
               (series
                (loop for (each . more) on (series-forms node)
                      do (mark each (and tail-p (null more)))))
               (tags
                (dolist (item (tags-items node))
                  (when (node-p item) (mark item nil))))
               (call
                (dolist (argument (call-arguments node)) (mark argument nil))
                (setf (call-tail-p node) tail-p)
                (push (list (call-fn node) tail-p node) (fn-calls fn)))
               (primitive
                (dolist (argument (primitive-arguments node))
                  (mark argument nil))))))
    (mark (fn-body fn) (not (fn-start-p fn)))))

;;; --- No recursion -------------------------------------------------------

(defun path-between (from to)
  "The functions on a way from FROM to TO by calls, or NIL."
  (let ((seen '()))
    (labels ((search-from (fn path)
               (cond ((eq fn to) (reverse (cons fn path)))
                     ((member fn seen) nil)
                     (t (push fn seen)
                        (loop for (callee) in (fn-calls fn)
                              thereis (search-from callee (cons fn path)))))))
      (search-from from '()))))

(defun check-recursion (fns)
  "Refuse the program if any function could be entered while it waits."
  (dolist (fn fns)
    (loop for (callee tail-p node) in (fn-calls fn)
          unless tail-p
            do (let ((back (path-between callee fn)))
                 (when back
                   (let ((*definition* (fn-name fn))
                         (*place* (fn-place fn))
                         (names (mapcar #'fn-name (cons fn back))))
                     (refuse 'recursion (node-form node)
                             "~A would be entered again while it is still ~
                              waiting for this call to return: ~{~A~^ calls ~}. ~
                              Recursion is not allowed. Make the call the last ~
                              thing the function does, so that it is a tail ~
                              call, or keep a list of what is left to do and ~
                              loop."
                             (fn-name fn) names
                             :calls names :about (fn-name fn))))))))

;;; --- Temporaries --------------------------------------------------------

(defun simple-p (node)
  "Whether NODE can be fetched without disturbing anything: a constant, an
address or a variable."
  (or (literal-p node) (address-p node) (reference-p node)
      (nth-value 1 (constant-value node))))

(defun assigns-p (var node)
  "Whether running NODE could change VAR."
  (contains-p (lambda (each)
                (or (and (assignment-p each) (eq var (assignment-var each)))
                    ;; An ASM changes the variables it writes to.
                    (and (assembly-p each) (assembly-writes-p each var))
                    (and (eq :global (var-kind var))
                         (or (call-p each) (assembly-p each)))))
              node))

(defun steady-p (node later)
  "Whether NODE, which is simple, is the same after the nodes LATER have
run as before."
  (let ((var (typecase node
               (reference (reference-var node))
               (moved (moved-var node)))))
    (or (null var)
        (var-alias var)
        (notany (lambda (each) (assigns-p var each)) later))))

(defun make-temporary (node fn)
  (make-var :name (make-symbol "T") :kind :temporary :fn fn :init node
            :type (node-type node)))

(defun hold-arguments (arguments held-p fn)
  "ARGUMENTS with each that HELD-P says must be kept put in a temporary.
HELD-P takes an argument and those after it. The second value is the
temporaries, in order."
  (let ((temporaries '()))
    (values
     (loop for (argument . later) on arguments
           collect (if (funcall held-p argument later)
                       (let ((var (make-temporary argument fn)))
                         (push var temporaries)
                         (make-reference :var var :type (var-type var)
                                         :form (node-form argument)))
                       argument))
     (nreverse temporaries))))

(defun normalize (node fn)
  "NODE with a temporary wherever a value has to be kept while another is
worked out. Changes the tree in place where it can, and returns the node to
use."
  (flet ((again (child) (normalize child fn))
         (wrap (node temporaries)
           (if temporaries
               (make-binding :vars temporaries :body node :form (node-form node)
                             :type (node-type node))
               node)))
    (etypecase node
      ((or literal address reference jump moved release assembly
           assignment conditional binding series tags)
       (map-children #'again node))
      (call
       (let ((arguments (mapcar #'again (call-arguments node))))
         (multiple-value-bind (arguments temporaries)
             (hold-arguments
              arguments
              (lambda (argument later)
                (if (simple-p argument)
                    (not (steady-p argument later))
                    ;; For a tail call everything is worked out first, since
                    ;; the places it goes to may be the caller's own. For
                    ;; any other, what is followed by something else that is
                    ;; worked out: that may make a call, or a routine, which
                    ;; would write over a parameter already in its place.
                    (or (call-tail-p node)
                        (notevery #'simple-p later))))
              fn)
           (setf (call-arguments node) arguments)
           (wrap node temporaries))))
      (primitive
       (let* ((arguments (mapcar #'again (primitive-arguments node)))
              (last-complex
                (if (primitive-info-hold-all-p (primitive-info (primitive-name node)))
                    (length arguments)
                    (position-if-not #'simple-p arguments :from-end t))))
         (multiple-value-bind (arguments temporaries)
             (hold-arguments
              arguments
              (let ((at -1))
                (lambda (argument later)
                  (incf at)
                  (if (simple-p argument)
                      (not (steady-p argument later))
                      (and last-complex (< at last-complex)))))
              fn)
           (setf (primitive-arguments node) arguments)
           (let ((wrapped (wrap node temporaries)))
             (when temporaries (setf (binding-held-p wrapped) t))
             wrapped)))))))

;;; --- Where variables live -----------------------------------------------

(defconstant +registers+ 10
  "How many slots are registers: V2 to VB. VC, VD and VE are for working.")
(defconstant +first-register+ 2)
(defconstant +scratch-memory+ #x108 "Eight bytes for the routines.")
(defconstant +saved-registers+ +scratch-memory+
  "Four bytes where multiplying and dividing keep the registers they use.")
(defconstant +popped-cell+ (+ +scratch-memory+ 4)
  "Two bytes where POP keeps the cell it took off.")
(defconstant +bumped-block+ (+ +scratch-memory+ 6)
  "Two bytes where %BUMP keeps the block it is giving.")
(defconstant +static-memory+ #x110
  "Where variables that are not in registers begin: the room below the
program that the fonts leave.")
(defconstant +static-end+ #x200)

(defun var-slots (var) (type-size (var-type var)))

(defun assign-slots (fn)
  "Give each variable of FN a slot in FN's own memory, and FN its size."
  (let ((most 0))
    (labels ((take (var next)
               (let* ((size (var-slots var))
                      (at (if (= size 2) (* 2 (ceiling next 2)) next)))
                 (setf (var-slot var) at)
                 (setf most (max most (+ at size)))
                 (+ at size)))
             (visit (node next)
               (typecase node
                 (binding
                  (let ((inside next))
                    (dolist (var (binding-vars node))
                      (unless (var-alias var)
                        ;; Its value is worked out before it has a slot.
                        (visit (var-init var) inside)
                        (setf inside (take var inside))))
                    (visit (binding-body node) inside)))
                 (t (dolist (child (node-children node))
                      (visit child next))))))
      (let ((next 0))
        (dolist (parameter (fn-parameters fn))
          (setf next (take parameter next)))
        (visit (fn-body fn) next)))
    (setf (fn-size fn) (* 2 (ceiling most 2)))))

(defun assign-bases (fns)
  "Give each of FNS the first slot that is its own, so that no function
shares a slot with one that can be waiting while it runs."
  (dolist (fn fns) (setf (fn-base fn) 0))
  (loop
    (let ((changed nil))
      (dolist (fn fns)
        (loop for (callee tail-p) in (fn-calls fn)
              do (let ((least (if tail-p
                                  (fn-base fn)
                                  (+ (fn-base fn) (fn-size fn)))))
                   (when (< (fn-base callee) least)
                     (setf (fn-base callee) least
                           changed t)))))
      (unless changed (return)))))

(defun assign-places (fns globals)
  "Give every variable its register or its address."
  (let ((address +static-memory+))
    (dolist (var globals)
      (setf (var-place var) (list :memory address))
      (incf address (var-slots var)))
    (flet ((place (var fn)
             (let ((at (+ (fn-base fn) (var-slot var))))
               (setf (var-place var)
                     (if (< at +registers+)
                         (list :register (+ +first-register+ at))
                         (list :memory (+ address (- at +registers+))))))))
      (let ((most 0))
        (dolist (fn fns)
          (setf most (max most (+ (fn-base fn) (fn-size fn))))
          (dolist (parameter (fn-parameters fn)) (place parameter fn))
          (walk (lambda (node)
                  (when (binding-p node)
                    (dolist (var (binding-vars node))
                      (when (var-slot var) (place var fn)))))
                (fn-body fn)))
        (let ((end (+ address (max 0 (- most +registers+)))))
          (when (> end +static-end+)
            (refuse 'too-big nil
                    "The variables that are not in registers take ~D bytes, ~
                     and there is room for ~D."
                    (- end +static-memory+) (- +static-end+ +static-memory+))))))))

;;; --- How deep calls nest ------------------------------------------------

(defconstant +return-addresses+ 16 "How many the machine holds.")

(defun check-depth (start fns)
  "Refuse the program if more calls can be waiting than the machine holds."
  (dolist (fn fns) (setf (fn-depth fn) (fn-routine-depth fn)))
  (loop
    (let ((changed nil))
      (dolist (fn fns)
        (loop for (callee tail-p) in (fn-calls fn)
              do (let ((depth (+ (fn-depth callee) (if tail-p 0 1))))
                   (when (> depth (fn-depth fn))
                     (setf (fn-depth fn) depth
                           changed t)))))
      (unless changed (return))))
  (when (> (fn-depth start) +return-addresses+)
    (let ((chain (loop with fn = start
                       collect (fn-name fn)
                       while (fn-calls fn)
                       do (setf fn (first (first (sort (copy-list (fn-calls fn)) #'>
                                                       :key (lambda (call)
                                                              (+ (fn-depth (first call))
                                                                 (if (second call) 0 1))))))))))
      (refuse 'calls-too-deep nil
              "Calls can be ~D deep, and the machine holds ~D return ~
               addresses. The longest chain is ~{~A~^, ~}."
              (fn-depth start) +return-addresses+ (rest chain)
              :chain (rest chain)))))

(defun fn-routine-depth (fn)
  "How many calls deep the routines that FN uses go."
  (loop for name in (fn-uses fn)
        maximize (routine-depth name)))
