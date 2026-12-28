;;;; Ownership. Every block on the heap has one owner, and is freed when
;;;; its owner goes out of scope. This pass checks the rules, and puts in
;;;; the freeing: a RELEASE node wherever an owner's scope ends.
;;;;
;;;; A value that is a pointer is one of three kinds:
;;;;   :FRESH             made here and owned by nothing yet
;;;;   (:BORROW root ...) part of what the ROOTs own, each a variable
;;;;   :NONE              NIL, a constant in the ROM, or not a pointer at all
;;;;
;;;; A variable is an owner if anything fresh is ever put in it, and a
;;;; borrow if not. Parameters borrow, unless declared OWNED.
(in-package #:xo-lisp)

(defvar *fn-kinds* nil "FN -> the kind of what it gives back.")
(defvar *classes* nil "VAR -> :OWNER, or (:BORROW root ...).")
(defvar *working* nil
  "While classes are being worked out, VAR -> its class as far as is known.")
(defvar *visited* nil "The variables looked at in this round of it.")
(defvar *changed* nil "Whether this round changed any class.")
(defvar *sources* nil "VAR -> the nodes whose values are put in it.")
(defvar *transit* nil "VAR -> the kind of the value it carries past a freeing.")
(defvar *moved* '() "(VAR . form) for each variable that may have been moved, or :DEAD where the program can't come.")
(defvar *surely* '() "The variables that have certainly been moved.")
(defvar *given-on* '()
  "The variables the compiler made that only borrowed, and have given on
what they held: each was there to hold a value until it was passed on, and
borrows nothing once it has been.")
(defvar *scope* '() "What is in scope, innermost first: (:OWNER var), (:BORROW var) and (:TAGS node).")
(defvar *label-states* nil "label -> (:PENDING state ...) or (:SEEN moved).")
(defvar *fresh-globals* '() "Global variables that nothing has been put in yet.")

;;; A function called may move what a global variable owns and leave the
;;; variable empty, or put something new in one that the caller had moved.
;;; Neither is seen where the call is written, so it is noted of each
;;; function once it has been checked, and a call does to the caller's
;;; state what is noted of the function called. A function that reads a
;;; global variable before putting anything in it needs the variable to
;;; hold something where it is called: that is looked at once every
;;; function is known, as what is borrowed over a call is.

(defvar *entries* nil
  "global -> the mark that stands for it in *MOVED* while nothing has been
put in it since the function was entered. NIL if calls are not looked at.")
(defvar *leaves* nil "FN -> the global variables it may leave moved.")
(defvar *fills* nil
  "FN -> the global variables that hold something whenever it returns,
since it puts something in each on every way through it.")
(defvar *needs* nil
  "FN -> the global variables it uses, itself, before putting anything in
them.")
(defvar *assigns* nil
  "FN -> the global variables that it, or something it calls, may put
something in.")
(defvar *moves* nil
  "FN -> the global variables that it, or something it calls, moves out
of.")
(defvar *waits* nil
  "FN -> the functions still being checked that what is noted of FN waits
on: FN ends by calling them, or by calling what does.")
(defvar *moved-by* nil "An entry of *MOVED* -> the function whose call it is of.")

;;; A variable that is moved in a loop holds nothing the next time round.
;;; That is no harm if something new is put in it before it is read, so
;;; it is not refused where the loop goes round: each label that is come
;;; back to puts a mark in *MOVED* for each variable that could be moved,
;;; which stays until something is put in the variable, and a read while
;;; the mark is there is noted. What was moved where the loop goes round
;;; is noted too, and the two are put together when the function has been
;;; gone through.

(defvar *round-marks* nil "VAR -> the marks for it, one for each label come back to.")
(defvar *round-jumps* '()
  "(label entries marks) for each jump back: ENTRIES are those of *MOVED*
for what was moved there and not at the label, and MARKS the marks that
were there.")
(defvar *round-reads* '() "(mark . form) for each read with MARK there.")
(defvar *round-unfilled* '()
  "The global variables that nothing had been put in where a jump back was
made, though something had where its label is: the jump came there by a
way that does not pass the label.")
(defvar *round-calls* '() "Those of *CALLS-MADE* that this function made with marks there.")
(defvar *unchecked* '() "The functions that are not to be checked.")
(defvar *calls-made* '()
  "(caller called moved unfilled form definition place) for each call:
MOVED is the entries of *MOVED* for the global variables that were moved
where it is made, and UNFILLED the global variables that nothing had been
put in since CALLER was entered.")

;;; --- Kinds --------------------------------------------------------------

;;; What a function does to a global variable is not seen where the function
;;; is called, so it is noted, and looked at once every function is known:
;;; a call is refused if what is borrowed where it is made may be given a
;;; new value, changed or moved by the function called, or by one it calls.

(defvar *changes* nil "FN -> the global variables that it changes itself.")
(defvar *lendings* '()
  "(called held lent form definition place) for each call made while
something of a global variable is borrowed: HELD is those variables, and
LENT those of them that the call's own arguments borrow from.")
(defvar *pending-given* '()
  "(parameter var form definition place): VAR, which something worked out
just before still borrows from, is given to a function to change, as its
PARAMETER.")
(defvar *parameter-holds* nil
  "parameter -> the global variables that are borrowed from in its function
while what the parameter was lent is changed. What it was lent may be part
of one of them.")
(defvar *parameter-cuts* nil
  "parameter -> true if its function changes what it was lent in a way that
may free something, itself. Putting a number in it is no such change.")
(defvar *given-to-change* '()
  "(fn global parameter): FN gives part of GLOBAL to a function to change,
as its PARAMETER. FN changes GLOBAL if that function does.")
(defvar *parameter-passes* '()
  "(parameter . other): what PARAMETER was lent is given on to a function to
change, as its parameter OTHER.")
(defvar *mutable-lendings* '()
  "(parameter globals form definition place): part of GLOBALS is given to a
function to change, as its PARAMETER.")
(defvar *borrowed-given* '()
  "(parameter refusal definition place within): what something in scope
still borrows from is given to a function to change, as its PARAMETER.
REFUSAL, called, refuses it: which it is unless that function does no more
than put numbers in what it is given.")
(defvar *pending* '()
  "What the arguments already worked out borrow from, of the calls that the
node being looked at is a later argument of.")

(defun refuse-pending (var form what)
  (refuse 'borrow-conflict form
          "~A can't be ~A here: something worked out just before this, ~
           for the same call or the same LET, still borrows from it. Do ~
           this first, and bind what it gives to a variable."
          (var-name var) what :about (var-name var)))

(defun note-change (var form what)
  "VAR, an owner, is WHAT here: given a new value, changed, moved."
  (when (member var *pending*)
    (refuse-pending var form what))
  (when (and *changes* (eq (var-kind var) :global))
    (pushnew var (gethash *fn* *changes*))))

(defun held-globals (arguments)
  "The global variables that something borrows from where a call with
ARGUMENTS is made."
  (remove-duplicates
   (remove-if-not
    (lambda (root) (and (var-p root) (eq (var-kind root) :global)))
    (append *pending*
            (loop for argument in arguments append (roots-of argument))
            (loop for entry in *scope*
                  when (eq (first entry) :borrow)
                    append (let ((class (var-class (second entry))))
                             (and (consp class) (copy-list (rest class)))))))))

(defun globals-among (roots)
  (remove-if-not (lambda (root) (and (var-p root) (eq (var-kind root) :global)))
                 roots))

(defun note-parameter-change (root &optional given (arguments '()))
  "What ROOT, a parameter of this function, was lent is changed here, or if
GIVEN, given to a function to change, in a call with ARGUMENTS."
  (when (and *parameter-holds* (eq (var-kind root) :parameter))
    (unless given (setf (gethash root *parameter-cuts*) t))
    (dolist (global (held-globals arguments))
      (pushnew global (gethash root *parameter-holds*)))))

(defun note-lending (called arguments form)
  (when *changes*
    (let ((held (held-globals arguments)))
      (when held
        (push (list called held
                    (globals-among (loop for argument in arguments
                                         append (roots-of argument)))
                    form *definition* *place*)
              *lendings*)))
    ;; What is given to be changed: a parameter of this function passed on,
    ;; or part of a global variable.
    (loop for argument in arguments
          for parameter in (fn-parameters called)
          do (when (eq :mutate (parameter-mode parameter))
               (let ((roots (remove :dead (roots-of argument))))
                 (dolist (root roots)
                   (when (member root *pending*)
                     (push (list parameter root form *definition* *place*)
                           *pending-given*))
                   (when (eq (var-kind root) :parameter)
                     (push (cons root parameter) *parameter-passes*)
                     ;; What another argument of this call borrows from is
                     ;; held while the function called changes this one.
                     (note-parameter-change root t arguments)))
                 (dolist (global (globals-among roots))
                   (push (list *fn* global parameter) *given-to-change*))
                 (when (globals-among roots)
                   (push (list parameter (globals-among roots) form
                               *definition* *place*)
                         *mutable-lendings*)))))))

(defun check-lendings (fns)
  "Refuse each call that was made while a global variable was borrowed from,
to a function that may change that variable. FNS are all the functions."
  (let ((all (make-hash-table :test #'eq))
        (cuts (make-hash-table :test #'eq))
        (holds (make-hash-table :test #'eq)))
    ;; What a parameter is given on to be changed as, it may be changed as.
    (maphash (lambda (parameter cut) (setf (gethash parameter cuts) cut))
             *parameter-cuts*)
    (maphash (lambda (parameter globals)
               (setf (gethash parameter holds) (copy-list globals)))
             *parameter-holds*)
    (loop while (let ((grown nil))
                  (loop for (parameter . other) in *parameter-passes*
                        do (when (and (gethash other cuts)
                                      (not (gethash parameter cuts)))
                             (setf (gethash parameter cuts) t grown t))
                           (dolist (global (gethash other holds))
                             (unless (member global (gethash parameter holds))
                               (push global (gethash parameter holds))
                               (setf grown t))))
                  grown))
    (dolist (fn fns)
      (setf (gethash fn all) (copy-list (gethash fn *changes*))))
    ;; A function that gives a global to be changed changes it, if what it
    ;; gives it to does more than put numbers in it.
    (loop for (fn global parameter) in *given-to-change*
          do (when (gethash parameter cuts)
               (pushnew global (gethash fn all))))
    ;; What a function calls may change, it may change.
    (loop while (let ((grown nil))
                  (dolist (fn fns grown)
                    (when (fn-body fn)
                      (dolist (called (raw-calls (fn-body fn)))
                        (dolist (var (gethash called all))
                          (unless (member var (gethash fn all))
                            (push var (gethash fn all))
                            (setf grown t))))))))
    (loop for (called held lent form definition place) in (reverse *lendings*)
          do (let ((shared (intersection held (gethash called all))))
               (when shared
                 (call-guarded
                  (lambda ()
                    (let ((*definition* definition) (*place* place)
                          (name (var-name (first shared))))
                      (if (member (first shared) lent)
                          (refuse 'borrow-conflict form
                                  "~A, or part of it, is lent to ~A here, and ~
                                   ~A may give ~A a new value or change it, ~
                                   itself or in something it calls. What it ~
                                   was lent would then point at what has been ~
                                   freed. Give ~A what it needs of ~A as ~
                                   numbers, or have it use ~A by name and ~
                                   take no argument for it."
                                  name (fn-name called) (fn-name called) name
                                  (fn-name called) name name
                                  :about name)
                          (refuse 'borrow-conflict form
                                  "Something here still borrows from ~A, and ~
                                   ~A, which is called, may give ~A a new ~
                                   value or change it, itself or in something ~
                                   it calls. What was borrowed would then ~
                                   point at what has been freed. Take what is ~
                                   needed of ~A first, or call ~A after the ~
                                   borrow is over."
                                  name (fn-name called) name name (fn-name called)
                                  :about name))))))))
    (loop for (parameter refusal definition place within) in (reverse *borrowed-given*)
          do (when (gethash parameter cuts)
               (call-guarded
                (lambda ()
                  (let ((*definition* definition) (*place* place) (*within* within))
                    (funcall refusal))))))
    (loop for (parameter var form definition place) in (reverse *pending-given*)
          do (when (gethash parameter cuts)
               (call-guarded
                (lambda ()
                  (let ((*definition* definition) (*place* place))
                    (refuse-pending
                     var form
                     (format nil "given to ~A to be changed"
                             (fn-name (var-fn parameter)))))))))
    (progn
      (loop for (parameter globals form definition place)
              in (reverse *mutable-lendings*)
            do (let ((shared (and (gethash parameter cuts)
                                  (intersection globals (gethash parameter holds)))))
                 (when shared
                   (call-guarded
                    (lambda ()
                      (let ((*definition* definition) (*place* place)
                            (name (var-name (first shared)))
                            (called (fn-name (var-fn parameter))))
                        (refuse 'borrow-conflict form
                                "~A, or part of it, is given to ~A here to be ~
                                 changed, and ~A, or something it calls, ~
                                 changes what it was given while it borrows ~
                                 from ~A by name. What it borrowed would then ~
                                 point at what has been freed. Have it use ~
                                 only what it is given, or only the name."
                                name called called name
                                :about name))))))))))

(defun combine-kinds (a b form)
  (cond ((eq a :none) b)
        ((eq b :none) a)
        ((and (eq a :fresh) (eq b :fresh)) :fresh)
        ((and (consp a) (consp b)) (cons :borrow (union (rest a) (rest b))))
        ;; While the classes are still being worked out, a branch that seems
        ;; to borrow may yet turn out to own, and what is given this has to
        ;; own in any case. It is looked at again after.
        (*working* :fresh)
        ((and (consp form) (eq (first form) *choose*))
         (let ((*definition* nil))
           (refuse 'move-missing form
                   "These functions are kept as values of one type, and so ~
                    may be called through one: ~{~A~^, ~}. Some give back ~
                    something new, which whoever calls would have to free, ~
                    and others give back part of what they were lent, which ~
                    it must not. Make them all do the same."
                   (chosen-among form))))
        (t (refuse 'move-missing form
                   "One branch here owns its value and the other only borrows ~
                    one, so there is no saying whether it is to be freed. Make ~
                    both the same: MOVE a variable to give it up, or bind the ~
                    new value to a variable first."))))

(defun var-class (var)
  "How VAR holds a pointer: :OWNER, (:BORROW root ...), or NIL if it holds
none."
  (cond ((not (owned-type-p (var-type var))) nil)
        ((eq (var-kind var) :global) :owner)
        (t (multiple-value-bind (class found) (gethash var *classes*)
             (cond (found class)
                   (*working* (working-class var))
                   (t (settle-classes var)
                      (gethash var *classes*)))))))

;;; What a variable borrows from can depend on what another does, and that
;;; on the first: a cursor and the one behind it, each given the other. So
;;; the classes of all the variables one depends on are worked out together,
;;; again and again until none of them changes. They only ever grow.

(defun same-class-p (a b)
  (or (eq a b)
      (and (consp a) (consp b)
           (null (set-exclusive-or (rest a) (rest b))))))

(defun working-class (var)
  "VAR's class in this round: worked out, unless that is under way, when
it is what the round before made it."
  (multiple-value-bind (known found) (gethash var *working*)
    (cond ((member var *visited*) (if found known (list :borrow)))
          (t (push var *visited*)
             (let ((class (compute-class var)))
               (unless (and found (same-class-p class known))
                 (setf *changed* t
                       (gethash var *working*) class))
               class)))))

(defun settle-classes (var)
  "Work out the class of VAR and of every variable it depends on."
  (let ((*working* (make-hash-table :test #'eq)))
    (loop (let ((*visited* '()) (*changed* nil))
            (working-class var)
            (unless *changed* (return))))
    (maphash (lambda (each class) (setf (gethash each *classes*) class))
             *working*)))

(defun compute-class (var)
  (let ((parameter-p (eq (var-kind var) :parameter)))
    (if (and parameter-p (eq (var-ownership var) :owned))
        :owner
        (let ((roots (and parameter-p (list var)))
              (owner-p nil))
          ;; Every source is looked at, even once one is found to be fresh,
          ;; so that each variable it depends on is worked out in this round.
          (dolist (source (append (and (var-init var) (list (var-init var)))
                                  (gethash var *sources*))
                          (if owner-p :owner (cons :borrow roots)))
            (let ((kind (kind-of source)))
              (cond ((and (eq kind :fresh) parameter-p)
                     (refuse 'borrow-conflict (node-form source)
                             "~A is lent to this function, so it can't be ~
                              given something new to own: what it was lent ~
                              is the caller's. Bind a variable of the ~
                              function's own, or say (declare (owned ~A)) if ~
                              the function is meant to keep it."
                             (var-name var) (var-name var)
                             :about (var-name var)))
                    ((eq kind :fresh) (setf owner-p t))
                    ((consp kind) (setf roots (union roots (rest kind)))))))))))

(defvar *asked-early* '()
  "(FN . asker): ASKER wanted the kind of what FN gives back while FN was
still being checked, as happens when functions end by calling each other,
and was told it is no pointer.")

(defun fn-kind (fn)
  (multiple-value-bind (kind found) (gethash fn *fn-kinds*)
    (cond ((null (fn-body fn)) :none) ; it was refused
          ((not found) (check-ownership fn) (gethash fn *fn-kinds*))
          ((eq kind :working)
           (push (cons fn *fn*) *asked-early*)
           :none)
          (t kind))))

(defun check-early-answers (fn body kind)
  "FN gives back KIND, the kind of BODY. Something may have asked before
that was known, and been told it is no pointer: put that right, or refuse."
  (let ((askers (loop for (asked . asker) in *asked-early*
                      when (eq asked fn) collect asker)))
    (flet ((same-p (a b)
             (if (and (consp a) (consp b))
                 (null (set-exclusive-or (rest a) (rest b)))
                 (eq a b)))
           (give-up (control)
             (refuse 'borrow-outlives nil control
                     (fn-name fn)
                     (mapcar #'fn-name (remove-duplicates (remove fn askers)))
                     :about (fn-name fn))))
      (cond ((null askers))
            ;; Another function was told, and has been checked with that.
            ((remove fn askers)
             (unless (eq kind :none)
               (give-up "~A~{ and ~A~} call each other, and give back a ~
                         pointer: whose it is can't be worked out round ~
                         such a loop. Have one function do the going ~
                         round, with a loop or by calling itself.")))
            ;; FN asked about itself, as its last thing: what it gives back
            ;; is then worked out again until it stays the same.
            ;; It can only come to borrow from more of the parameters.
            (t (loop repeat (+ 2 (length (fn-parameters fn)))
                     for again = (kind-of body)
                     do (when (same-p again (gethash fn *fn-kinds*))
                          (return))
                        (setf (gethash fn *fn-kinds*) again)
                     finally (give-up "What ~A gives back, calling itself, ~
                                       can't be worked out.~*")))))))

(defun kind-of (node)
  "The kind of the value of NODE."
  (if (not (owned-type-p (node-type node)))
      :none
      (etypecase node
        ((or literal address tags jump release assembly) :none)
        (reference (var-kind-of (reference-var node)))
        (moved (if (eq :owner (var-class (moved-var node)))
                   :fresh
                   (var-kind-of (moved-var node))))
        (assignment (var-kind-of (assignment-var node)))
        (conditional
         (multiple-value-bind (truth known) (constant-truth (conditional-test node))
           (cond ((not known)
                  (combine-kinds (kind-of (conditional-then node))
                                 (kind-of (conditional-else node))
                                 (node-form node)))
                 (truth (kind-of (conditional-then node)))
                 (t (kind-of (conditional-else node))))))
        (binding (kind-of (binding-body node)))
        (series (kind-of (first (last (series-forms node)))))
        (call
         (let ((kind (fn-kind (call-fn node))))
           (if (consp kind)
               (let ((roots '())
                     (parameters (fn-parameters (call-fn node))))
                 (dolist (root (rest kind) (cons :borrow roots))
                   (let ((at (position root parameters)))
                     (if at
                         (setf roots (union roots (roots-of (nth at (call-arguments node)))))
                         (pushnew root roots)))))
               kind)))
        (primitive
         (ecase (primitive-info-gives (primitive-info (primitive-name node)))
           ((nil) :none)
           (:fresh :fresh)
           (:borrow (cons :borrow (roots-of (first (primitive-arguments node))))))))))

(defun var-kind-of (var)
  (multiple-value-bind (kind found) (gethash var *transit*)
    (if found
        kind
        (let ((class (var-class var)))
          (cond ((eq class :owner) (list :borrow var))
                ((null class) :none)
                ;; One that borrows from nothing holds no pointer that is
                ;; anything's to free: NIL, as what it was bound to gave.
                ((null (rest class)) :none)
                (t class))))))

(defun roots-of (node)
  "What the value of NODE borrows from. Something fresh that is borrowed
from at once has the root :DEAD: it would be gone before the borrow."
  (let ((kind (kind-of node)))
    (cond ((eq kind :fresh) (list :dead))
          ((consp kind) (rest kind))
          (t '()))))

;;; --- What has been moved ------------------------------------------------

(defun entry-mark (var)
  "The mark for VAR, a global variable that owns, or NIL."
  (and *entries* (eq (var-kind var) :global) (owned-type-p (var-type var))
       (or (gethash var *entries*)
           (setf (gethash var *entries*) (list :entry var)))))

(defun entry-state ()
  "The state where nothing has been moved, and nothing has been put in any
global variable."
  (and *entries*
       (loop for var in (program-global-order *program*)
             when (entry-mark var) collect (list (entry-mark var)))))

(defun mark-p (entry) (consp (car entry)))
(defun round-mark-p (entry) (and (mark-p entry) (eq :round (first (car entry)))))
(defun round-marks-here ()
  (loop for entry in *moved* when (round-mark-p entry) collect (car entry)))

(defun check-alive (var form)
  (let ((entry (and (listp *moved*) (assoc var *moved*))))
    (when entry
      (let ((by (and *moved-by* (gethash entry *moved-by*))))
        (if by
            (refuse 'used-after-move form
                    "~A holds nothing now: ~A, which is called at ~S, moves ~
                     it, itself or in something it calls. Use it before ~
                     that call, or put something new in it."
                    (var-name var) (fn-name by) (cdr entry)
                    :moved-at (cdr entry) :about (var-name var))
            (refuse 'used-after-move form
                    "~A was moved, and holds nothing now. It was given up at ~S. ~
                     Use it before that, or put something new in it."
                    (var-name var) (cdr entry)
                    :moved-at (cdr entry) :about (var-name var)))))
    ;; Nothing has been put in it since this function was entered, so it
    ;; is the caller's to have something in it.
    (let ((mark (entry-mark var)))
      (when (and mark (listp *moved*) (assoc mark *moved*))
        (pushnew var (gethash *fn* *needs*))))
    ;; Nor since the loop last came round.
    (when (listp *moved*)
      (dolist (mark (gethash var *round-marks*))
        (when (assoc mark *moved*)
          ;; A name alone says little of where it is read.
          (push (cons mark (if (or (consp form) (not (as-written-p *within*)))
                               form
                               *within*))
                *round-reads*))))))

(defun as-written-p (form)
  "Whether FORM is a list that could be as the program wrote it: nothing in
it is a name the compiler made."
  (labels ((ours-p (thing)
             (cond ((consp thing) (or (ours-p (car thing)) (ours-p (cdr thing))))
                   ((symbolp thing)
                    (or (and thing (null (symbol-package thing)))
                        (and (plusp (length (symbol-name thing)))
                             (char= #\% (char (symbol-name thing) 0))))))))
    (and (consp form) (not (ours-p form)))))

(defun unmark (var)
  (when (listp *moved*)
    (let ((mark (entry-mark var))
          (rounds (gethash var *round-marks*)))
      (setf *moved* (remove-if (lambda (entry)
                                 (or (eq (car entry) var)
                                     (and mark (eq (car entry) mark))
                                     (member (car entry) rounds)))
                               *moved*))))
  (setf *surely* (remove var *surely*)))

(defun join (moved surely)
  "Make the state that of the program coming here either from where it is
or from a place where the state was MOVED and SURELY."
  (cond ((eq moved :dead))
        ((eq *moved* :dead) (setf *moved* moved *surely* surely))
        (t (setf *moved* (union *moved* moved :key #'car)
                 *surely* (intersection *surely* surely)))))

(defun check-unborrowed (var form what &optional except given)
  "Refuse if anything in scope, but EXCEPT, borrows from VAR. If GIVEN, a
parameter, VAR is given to a function to change as that parameter, and it
is refused only if the function does more than put numbers in it: which
is known once every function has been looked at."
  (dolist (entry *scope*)
    (when (eq (first entry) :borrow)
      (let ((borrower (second entry)))
        ;; A lent parameter stands for what it was lent, and is no
        ;; borrower of itself.
        (when (and (not (eq borrower except))
                   (not (and (consp except) (member borrower except)))
                   (not (member borrower *given-on*))
                   ;; unless it has been pointed somewhere since, which may
                   ;; be further into the same thing
                   (not (and (eq borrower var) (null (gethash var *sources*))))
                   (member var (rest (var-class borrower))))
          (let ((refusal
                  ;; A variable the compiler made, as for a block's value,
                  ;; has no name to show.
                  (cond
                    ((eq borrower var)
                     (lambda ()
                       (refuse 'borrow-conflict form
                               "What ~A was lent can't be ~A here except through ~A ~
                                itself: ~A has been pointed further into it, and ~
                                has to stay good."
                               (var-name var) what (var-name var) (var-name var)
                               :borrower (var-name borrower) :about (var-name var))))
                    ((symbol-package (var-name borrower))
                     (lambda ()
                       (refuse 'borrow-conflict form
                               "~A can't be ~A here, while ~A still borrows from it. ~
                                Do it after the LET of ~A has ended."
                               (var-name var) what (var-name borrower) (var-name borrower)
                               :borrower (var-name borrower) :about (var-name var))))
                    ((get (var-name borrower) 'passed-on)
                     (lambda ()
                       (refuse 'borrow-conflict form
                               "~A can't be ~A by this argument: another argument of ~
                                the same call borrows from it."
                               (var-name var) what :about (var-name var))))
                    (t
                     (lambda ()
                       (refuse 'borrow-conflict form
                               "~A can't be ~A here, while the value of a block round ~
                                this still borrows from it. Do it after that block."
                               (var-name var) what :about (var-name var)))))))
            (cond ((and given *parameter-cuts*)
                   (push (list given refusal *definition* *place* *within*)
                         *borrowed-given*)
                   (return))
                  (t (funcall refusal)))))))))

(defun through-of (var)
  "The variables that what VAR points to is changed through: VAR, and if
the compiler made VAR to hold an argument that is a variable which nothing
after it in the call points elsewhere, that one too. It is still the
borrower the program wrote, and points where VAR does."
  (let ((init (var-init var)))
    (if (and (get (var-name var) 'same-as-written) init (reference-p init))
        (list var (reference-var init))
        (list var))))

(defun check-mutable (node &optional harmless later parameter)
  "Refuse if what NODE points to can't be changed here. If HARMLESS is true,
the change frees nothing: a number is put in the place of a number, and
whatever else borrows from the same thing points at what is still there.
If it is :GIVEN, NODE is given to a function to change as its PARAMETER,
and what that does to a global variable or a parameter is noted where the
call is. LATER is what
is worked out after NODE and before the change: a variable that any of it
points elsewhere is by then a borrower like any other, and not what the
change is made through, unless the change frees nothing."
  (let ((through (and (reference-p node)
                      (or (eq harmless t) (steady-p node later))
                      (through-of (reference-var node)))))
    (dolist (root (roots-of node))
      (unless (eq root :dead)
        (when (and (eq (var-kind root) :parameter)
                   (not (member (var-ownership root) '(:owned :mutable))))
          (refuse 'borrow-conflict (node-form node)
                  "~A is borrowed here only to be read, and this would change ~
                   it. Say (declare (mutable ~A)) in ~A, and its callers will ~
                   know that it changes what they give it."
                  (var-name root) (var-name root) (fn-name *fn*)
                  :about (var-name root)))
        (unless (eq harmless t)
          (check-unborrowed root (node-form node) "changed" through
                            (and (eq harmless :given) parameter)))
        (cond ((eq harmless :given))
              ((not harmless)
               (note-change root (node-form node) "changed")
               (note-parameter-change root)))))))

;;; --- Temporaries --------------------------------------------------------

(defun owner-temporary (node)
  "A variable that owns the fresh value of NODE until it is freed."
  (let ((var (make-temporary node *fn*)))
    (setf (gethash var *classes*) :owner)
    var))

(defun transit-temporary (node)
  "A variable that carries the value of NODE past a freeing."
  (let ((var (make-temporary node *fn*)))
    (setf (gethash var *transit*) (kind-of node))
    var))

(defun reference-to (var form)
  (make-reference :var var :type (var-type var) :form form))

(defun releases (owners)
  (loop for var in owners
        unless (member var *surely*)
          collect (make-release :var var :type :void)))

;;; Where the value of a scope is a variable that ends with it, what the
;;; variable owns is given on, as if (move x) had been written: nothing else
;;; could be meant. That is put in before anything is checked, since what a
;;; variable is given decides whether it owns.

(defvar *ending-with* nil
  "A LET -> the LET round it that ends where it does, since it is that
one's last form.")

(defun note-last (node outer)
  "NODE is the last thing in the LET that is OUTER. Note that of each LET
that NODE in its turn ends with."
  (typecase node
    (series (note-last (first (last (series-forms node))) outer))
    (conditional (note-last (conditional-then node) outer)
                 (note-last (conditional-else node) outer))
    ;; What is given on as a number or NIL, or looked at for NIL, is the
    ;; last thing still: only how the number is held comes after it.
    (primitive
     (when (member (primitive-name node) '("%FLOW" "%VALUE" "%NUMBER")
                   :test #'string=)
       (note-last (first (primitive-arguments node)) outer)))
    (binding
     (setf (gethash node *ending-with*) outer)
     ;; A block's value is whatever is put in its result, after which the
     ;; block is left: a LET that is put there ends where the block does.
     (let ((result (block-result node)))
       (when result
         ;; and a jump to the block's end leaves what ends with the block.
         (setf (gethash (first (series-forms (binding-body node))) *ending-with*)
               node)
         (walk (lambda (inner)
                 (when (and (assignment-p inner)
                            (eq (assignment-var inner) result))
                   (note-last (assignment-value inner) node)))
               (binding-body node)))))))

(defun ending-with (node)
  "The variables of the LETs round NODE that end where NODE does."
  (loop for outer = (gethash node *ending-with*) then (gethash outer *ending-with*)
        while outer
        append (binding-vars outer)))

(defun give-values (fn)
  "Move, in FN's body, each variable that is the value of the scope it ends
with: of its LET, or of FN if it is a parameter."
  (setf (fn-body fn) (give-last (fn-body fn) (fn-parameters fn)))
  ;; The parameters end where the body does, as a LET's variables do.
  (note-last (fn-body fn) (make-binding :vars (fn-parameters fn)))
  (walk (lambda (node)
          (when (binding-p node)
            (give-last node (binding-vars node))
            (note-last (binding-body node) node)))
        (fn-body fn)))

(defun check-outlived (owners scope form)
  "Refuse if a variable in SCOPE borrows from one of OWNERS, which are
about to be freed."
  (dolist (entry scope)
    (when (eq (first entry) :borrow)
      (let* ((borrower (second entry))
             (owner (find-if (lambda (root) (member root owners))
                             (rest (var-class borrower)))))
        (when owner
          (refuse 'borrow-outlives form
                  "~:[What this gives is~;~:*~A still holds~] part of what ~A ~
                   owns, which is freed here. ~A has to last as long as ~
                   that is used."
                  ;; A variable the compiler made has no name to show.
                  (and (symbol-package (var-name borrower)) (var-name borrower))
                  (var-name owner) (var-name owner)
                  :borrower (var-name borrower) :about (var-name owner)))))))

(defun finish-binding (node owners)
  "NODE is a binding whose body has been checked. Free what OWNERS own when
it ends, and refuse a value that borrows from them."
  ;; A borrower whose own scope ends here too is done with.
  (let ((done (ending-with node)))
    (check-outlived owners
                    (remove-if (lambda (entry) (member (second entry) done)) *scope*)
                    (node-form node)))
  (let* ((body (binding-body node))
         (kind (kind-of body))
         (roots (and (consp kind) (rest kind))))
    (dolist (root roots)
      (when (or (eq root :dead) (member root owners))
        (refuse 'borrow-outlives (node-form body)
                "This is part of what ~:[something made here~;~:*~A~] owns, ~
                 which is freed where this ends, so it can't be the value. ~
                 Bind what is made to a variable that lasts as long as ~
                 this is used."
                (and (var-p root) (symbol-package (var-name root)) (var-name root))
                :about (and (var-p root) (var-name root)))))
    (let ((releases (releases owners)))
      (when releases
        (setf (binding-body node)
              (if (eq :void (resolve (node-type body)))
                  (make-series :forms (cons body releases) :type :void
                               :form (node-form body))
                  (let ((transit (transit-temporary body)))
                    (make-binding
                     :vars (list transit) :type (node-type body) :form (node-form body)
                     :body (make-series
                            :forms (append releases
                                           (list (reference-to transit (node-form body))))
                            :type (node-type body) :form (node-form body))))))))
    (dolist (var (binding-vars node)) (unmark var))
    (dolist (var owners) (unmark var))
    node))

(defun wrap-temporaries (node temporaries)
  (if temporaries
      (finish-binding (make-binding :vars temporaries :body node
                                    :type (node-type node) :form (node-form node))
                      temporaries)
      node))

;;; --- The walk -----------------------------------------------------------

(defun visit (node mode)
  "Check NODE, and give back the node to use in its place. MODE says what
becomes of its value: :TAKE, it is kept by what it is given to; :BORROW, it
is only looked at; :EFFECT, it is not wanted; :ANY, it is given back by the
function."
  (let ((node (let ((*within* (if (consp (node-form node)) (node-form node) *within*)))
                (visit-node node mode))))
    (ecase mode
      ((:borrow :any) (when (conditional-p node) (kind-of node)) node)
      (:take
       (let ((kind (kind-of node)))
         (when (consp kind)
           (let ((var (and (reference-p node) (reference-var node))))
             (if (and var (eq :owner (var-class var)))
                 (refuse 'move-missing (node-form node)
                         "~A is kept by what it is given to here, so it has to ~
                          be given up: write (move ~A). After that ~A holds ~
                          nothing."
                         (var-name var) (var-name var) (var-name var)
                         :about (var-name var))
                 (let ((root (first (rest kind))))
                   (if (and (var-p root) (not (symbol-package (var-name root))))
                       ;; A variable the compiler made, to own what an
                       ;; argument made, has no name to show.
                       (refuse 'borrow-outlives (node-form node)
                               "This is part of what something made here ~
                                owns, which is freed where this ends, so it ~
                                can't be the value. Bind what is made to a ~
                                variable that lasts as long as this is used.")
                       (refuse 'borrow-outlives (node-form node)
                               "This is borrowed~@[ from ~A~], and here it ~
                                would be kept for longer than the borrow ~
                                lasts. Only something owned can be kept: a ~
                                new value, or a variable that is moved."
                               (and (var-p root) (var-name root))))))))
         node))
      (:effect
       (if (eq :fresh (kind-of node))
           ;; Nothing wants it, so it is freed.
           (let ((var (owner-temporary node)))
             (make-binding :vars (list var) :type :void :form (node-form node)
                           :body (make-release :var var :type :void)))
           node)))))

(defun lend (node collect)
  "NODE, which has been checked and is to be borrowed. Something fresh gets
a variable to own it, which COLLECT is given."
  (if (eq :fresh (kind-of node))
      (let ((var (owner-temporary node)))
        (funcall collect var)
        (reference-to var (node-form node)))
      node))

(defun visit-arguments (arguments modes &optional primitive-p parameters)
  "Check ARGUMENTS, each as MODES says: :TAKE, :BORROW or :MUTATE. Gives the
new arguments, and the variables made to own what was fresh. PRIMITIVE-P
says that they are those of something built in, which changes what it is
given only by putting the other arguments in it. If not, PARAMETERS are
those of the function called."
  (let* ((temporaries '())
         ;; Putting a number where a number was frees nothing.
         (harmless (if primitive-p
                       (loop for argument in arguments
                             for mode in modes
                             always (or (eq mode :mutate)
                                        (not (owned-type-p (node-type argument)))))
                       :given))
         (held '())
         (new (loop for (argument . later) on arguments
                    for mode in modes
                    for parameter = (pop parameters)
                    collect (let ((node
                                    ;; What comes before is worked out, and
                                    ;; may be borrowed, while this is.
                                    (let ((*pending* (append held *pending*)))
                                      (if (eq mode :take)
                                          (visit argument :take)
                                          (lend (visit argument :borrow)
                                                (lambda (var) (push var temporaries)))))))
                              (when (eq mode :mutate)
                                (check-mutable node harmless later parameter))
                              (setf held (union (remove :dead (roots-of node)) held))
                              node))))
    ;; Nothing is given up or changed while another argument borrows it.
    (loop for argument in new
          for mode in modes
          for claimed = (cond ((and (moved-p argument)
                                    (eq :owner (var-class (moved-var argument))))
                               (list (moved-var argument)))
                              ((eq mode :mutate) (roots-of argument)))
          do (loop for other in new
                   unless (eq other argument)
                     do (let ((shared (intersection claimed (roots-of other))))
                          (when shared
                            (refuse 'borrow-conflict (node-form argument)
                                    "~A is ~:[changed~;given up~] by this ~
                                     argument and borrowed by another of the ~
                                     same call."
                                    (var-name (first shared)) (moved-p argument)
                                    :about (var-name (first shared)))))))
    (values new (nreverse temporaries))))

(defun parameter-mode (parameter)
  (cond ((not (owned-type-p (var-type parameter))) :borrow)
        ((eq (var-ownership parameter) :owned) :take)
        ((eq (var-ownership parameter) :mutable) :mutate)
        (t :borrow)))

(defun visit-test (node)
  (let ((node (visit node :borrow)))
    (if (eq :fresh (kind-of node))
        ;; A new value that is only tested: own it, test it, free it.
        (let ((var (owner-temporary node)))
          (flet ((no (argument)
                   (make-primitive :name "NOT" :arguments (list argument)
                                   :type :boolean :form (node-form node))))
            (wrap-temporaries (no (no (reference-to var (node-form node))))
                              (list var))))
        node)))

(defun visit-node (node mode)
  (etypecase node
    ((or literal address release assembly) node)
    (reference
     (check-alive (reference-var node) (node-form node))
     node)
    (moved
     (let* ((var (moved-var node))
            (class (var-class var)))
       (check-alive var (node-form node))
       (cond ((null class) (reference-to var (node-form node)))
             ((gethash var *transit*) (reference-to var (node-form node)))
             ((not (eq class :owner))
              (if (and (symbol-package (var-name var)) (not (moved-implicit-p node)))
                  (refuse 'borrow-conflict (node-form node)
                          "~A is only borrowed here, so it is not this ~
                           function's to give up.~@[ Say (declare (owned ~A)) ~
                           if the function is meant to keep it.~]"
                          (var-name var)
                          (and (eq (var-kind var) :parameter) (var-name var))
                          :about (var-name var))
                  (progn
                    ;; One the compiler made to hold an argument until
                    ;; the call, which is read this once and never again,
                    ;; is done with what it was lent: what takes it is the
                    ;; borrower from now. No name a macro makes is marked
                    ;; so, and one of those may be read again.
                    (when (get (var-name var) 'passed-on)
                      (pushnew var *given-on*))
                    (reference-to var (node-form node)))))
             (t (check-unborrowed var (node-form node)
                                  (if (moved-implicit-p node) "given on" "moved"))
                (note-change var (node-form node)
                             (if (moved-implicit-p node) "given on" "moved"))
                (when (listp *moved*)
                  (push (cons var (node-form node)) *moved*)
                  (pushnew var *surely*))
                node))))
    (assignment (visit-assignment node))
    (conditional
     (setf (conditional-test node) (visit-test (conditional-test node)))
     (multiple-value-bind (truth known) (constant-truth (conditional-test node))
       (cond ((not known)
              (let ((moved *moved*) (surely *surely*))
                (setf (conditional-then node) (visit (conditional-then node) mode))
                (let ((moved-then *moved*) (surely-then *surely*))
                  (setf *moved* moved *surely* surely)
                  (setf (conditional-else node) (visit (conditional-else node) mode))
                  (join moved-then surely-then))))
             (truth (setf (conditional-then node) (visit (conditional-then node) mode)))
             (t (setf (conditional-else node) (visit (conditional-else node) mode)))))
     node)
    (binding
     (let ((scope *scope*) (owners '()) (held '()))
       (dolist (var (binding-vars node))
         (setf (var-init var)
               ;; What the variables before this one were given may be
               ;; borrowed, and none of them is in scope yet.
               (let ((*pending* (append held *pending*)))
                 (visit (var-init var)
                        ;; The parameter of an inline function that is declared
                        ;; OWNED has to be given something to keep.
                        (if (or (eq :owner (var-class var))
                                (and (eq :owned (var-ownership var))
                                     (owned-type-p (var-type var))))
                            :take
                            :borrow))))
         ;; What a variable owns is its own from here: if what a later
         ;; one is given jumps away, the jump frees it. What one borrows
         ;; is only held, until they are all in scope.
         (if (eq :owner (var-class var))
             (progn (push var owners)
                    (push (list :owner var) *scope*))
             (setf held (union (remove :dead (roots-of (var-init var))) held))))
       (dolist (var (binding-vars node))
         (let ((class (var-class var)))
           (when (and class (not (eq class :owner)))
             (push (list :borrow var) *scope*))))
       (setf (binding-body node) (visit (binding-body node) mode))
       (setf *scope* scope)
       (finish-binding node (nreverse owners))))
    (series
     (setf (series-forms node)
           (loop for (each . more) on (series-forms node)
                 collect (visit each (if more :effect mode))))
     node)
    (tags
     (let ((scope *scope*))
       (push (list :tags node) *scope*)
       (dolist (item (tags-items node))
         (unless (node-p item)
           (setf (gethash item *label-states*) (list :pending))))
       (setf (tags-items node)
             (loop for item in (tags-items node)
                   collect (cond ((node-p item) (visit item :effect))
                                 (t (dolist (state (rest (gethash item *label-states*)))
                                      (join (car state) (cdr state)))
                                    ;; A loop may come back here, so nothing
                                    ;; is certain.
                                    (setf *surely* '())
                                    (when (come-back-to-p item node)
                                      ;; Nothing falls into it and nothing
                                      ;; before it jumps to it, but what
                                      ;; follows is come to from below:
                                      ;; whatever is moved where that jump
                                      ;; is made may be empty here.
                                      (let ((dead (eq *moved* :dead)))
                                        (when dead (setf *moved* (entry-state)))
                                        (mark-round item node dead)))
                                    (setf (gethash item *label-states*)
                                          (list :seen *moved*))
                                    item))))
       (setf *scope* scope)
       node))
    (jump (visit-jump node))
    (call
     (multiple-value-bind (arguments temporaries)
         (visit-arguments (call-arguments node)
                          (mapcar #'parameter-mode (fn-parameters (call-fn node)))
                          nil
                          (copy-list (fn-parameters (call-fn node))))
       (setf (call-arguments node) arguments)
       (note-lending (call-fn node) arguments (node-form node))
       (note-call (call-fn node) (node-form node))
       (wrap-temporaries node temporaries)))
    (primitive
     (let* ((info (primitive-info (primitive-name node)))
            (takes (primitive-info-takes info)))
       (if (equal takes '(:pop))
           (let ((var (reference-var (first (primitive-arguments node)))))
             (check-alive var (node-form node))
             (unless (eq :owner (var-class var))
               (refuse 'borrow-conflict (node-form node)
                       "POP takes a cell from the list and frees it, so ~A ~
                        has to own the list, and here it only borrows it."
                       (var-name var) :about (var-name var)))
             (check-unborrowed var (node-form node) "popped")
             (note-change var (node-form node) "popped")
             node)
           (multiple-value-bind (arguments temporaries)
               (visit-arguments
                (primitive-arguments node)
                (loop for nil in (primitive-arguments node)
                      for at from 0
                      collect (or (nth at takes) (first (last takes)) :borrow))
                t)
             (setf (primitive-arguments node) arguments)
             (wrap-temporaries node temporaries)))))))

(defun visit-assignment (node)
  (let* ((var (assignment-var node))
         (form (node-form node)))
    (cond
      ((eq :owner (var-class var))
       (setf (assignment-value node) (visit (assignment-value node) :take))
       (check-unborrowed var form "given a new value")
       (note-change var form "given a new value")
       (let ((empty (or (member var *surely*)
                        (and (fn-start-p *fn*) (member var *fresh-globals*)))))
         (unmark var)
         (setf *fresh-globals* (remove var *fresh-globals*))
         (if empty
             node
             ;; What it owned is freed, once the new value is made: that
             ;; may be made from the old.
             (let ((new (transit-temporary (assignment-value node))))
               (setf (assignment-value node) (reference-to new form))
               (make-binding
                :vars (list new) :type (node-type node) :form form
                :body (make-series :type (node-type node) :form form
                                   :forms (list (make-release :var var :type :void)
                                                node)))))))
      (t
       (setf (assignment-value node) (visit (assignment-value node) :borrow))
       node))))

(defun visit-jump (node)
  (let* ((label (jump-label node))
         (state (gethash label *label-states*))
         (outside (member-if (lambda (entry)
                               (and (eq (first entry) :tags)
                                    (member label (tags-items (second entry)))))
                             *scope*))
         (inside (ldiff *scope* outside))
         (owners (loop for entry in inside
                       when (eq (first entry) :owner) collect (second entry)))
         (releases (releases owners)))
    ;; A borrower that ends where the block being left does is done with.
    ;; Not so the variable a block's value is kept in: that is read as
    ;; soon as the jump lands, and what it holds has to be good.
    (let ((done (and outside
                     (loop for outer = (gethash (second (first outside)) *ending-with*)
                             then (gethash outer *ending-with*)
                           while outer
                           unless (binding-block-p outer)
                             append (binding-vars outer)))))
      (check-outlived owners
                      (remove-if (lambda (entry) (member (second entry) done))
                                 outside)
                      (node-form node)))
    (when (listp *moved*)
      (let ((moved (remove-if (lambda (entry) (member (car entry) owners)) *moved*))
            (surely (set-difference *surely* owners)))
        (ecase (first state)
          (:pending (push (cons moved surely) (rest (gethash label *label-states*))))
          (:seen
           ;; Whether what is moved here is read the next time round,
           ;; before something new is put in it, is seen at the end.
           (push (list label
                       (remove-if (lambda (entry)
                                    (or (mark-p entry)
                                        (assoc (car entry) (second state))))
                                  moved)
                       ;; Not those of what ends before the label is come to.
                       (remove-if (lambda (mark) (member (third mark) owners))
                                  (round-marks-here))
                       (node-form node))
                 *round-jumps*)
           ;; A jump that comes here by a way that does not pass the label
           ;; may bring a global variable that nothing was put in, where
           ;; the label has it filled. What follows the label may read it.
           (dolist (entry moved)
             (when (and (mark-p entry) (eq :entry (first (car entry)))
                        (not (assoc (car entry) (second state))))
               (let ((var (second (car entry))))
                 (pushnew var *round-unfilled*)
                 (pushnew var (gethash *fn* *needs*)))))))))
    (setf *moved* :dead)
    (if releases
        (make-series :forms (append releases (list node)) :type (node-type node)
                     :form (node-form node))
        node)))

;;; --- What is moved where a loop goes round ------------------------------

(defun come-back-to-p (label tags)
  "Whether something at or after LABEL in TAGS jumps to it."
  (labels ((jumps-p (node)
             (or (and (jump-p node) (eq label (jump-label node)))
                 (let ((found nil))
                   (map-children (lambda (child)
                                   (when (jumps-p child) (setf found t))
                                   child)
                                 node)
                   found))))
    (some (lambda (item) (and (node-p item) (jumps-p item)))
          (member label (tags-items tags)))))

(defun moved-after (label tags)
  "The variables that something at or after LABEL in TAGS may move: those
it moves itself, and the global variables that a function it calls may."
  (let ((found '()))
    (labels ((look (node)
               (typecase node
                 (moved (pushnew (moved-var node) found))
                 (call (dolist (var (and *moves* (gethash (call-fn node) *moves*)))
                         (pushnew var found))))
               (map-children (lambda (child) (look child) child) node)))
      (dolist (item (member label (tags-items tags)))
        (when (node-p item) (look item))))
    found))

(defun mark-round (label tags &optional all)
  "Put in *MOVED* a mark for each variable that could be moved before the
program comes back to LABEL: every variable if ALL, since what was moved
before the program first came here is not known then."
  (when (listp *moved*)
    (let ((moved (and (not all) (moved-after label tags))))
      (dolist (var (append (loop for entry in *scope*
                                 when (eq (first entry) :owner) collect (second entry))
                           (remove-if-not #'entry-mark
                                          (program-global-order *program*))))
        ;; One that an earlier label has a mark for may be brought here
        ;; empty by a jump that does not pass this label.
        (when (or all (member var moved) (gethash var *round-marks*))
          (let ((mark (list :round label var)))
            (push mark (gethash var *round-marks*))
            (push (list mark) *moved*)))))))

(defun settle-rounds ()
  "The function has been gone through. Gives mark -> the entry of *MOVED*
for the move, for each variable that may hold nothing where its mark is,
since it was moved before the loop came round. Refuses a read of one, and
puts one with what was moved where a call was made."
  (let ((empty (make-hash-table :test #'eq)))
    (labels ((mark-of (label var)
               (find label (gethash var *round-marks*) :key #'second))
             (note (label entry jump)
               "ENTRY's variable may be empty where JUMP comes back to LABEL."
               (let ((mark (mark-of label (car entry))))
                 (cond ((null mark)
                        ;; Nothing watches it after the label.
                        (refuse 'used-after-move jump
                                "~A was moved at ~S, and may hold nothing ~
                                 where this comes back to: nothing there ~
                                 is known to put something new in it ~
                                 before it is used. Put something new in ~
                                 it before this."
                                (var-name (car entry)) (cdr entry)
                                :moved-at (cdr entry) :about (var-name (car entry))))
                       ((gethash mark empty) nil)
                       (t (setf (gethash mark empty) entry) t)))))
      (loop for (label entries nil jump) in *round-jumps*
            do (dolist (entry entries) (note label entry jump)))
      ;; What is empty where one loop goes round is empty where another
      ;; does, if nothing was put in it between.
      (loop while (let ((grown nil))
                    (loop for (label nil marks jump) in *round-jumps*
                          do (dolist (other marks)
                               (let ((entry (gethash other empty)))
                                 (when (and entry (note label entry jump))
                                   (setf grown t)))))
                    grown)))
    (loop for (mark . form) in (reverse *round-reads*)
          do (let ((entry (gethash mark empty)))
               (when entry
                 (let ((by (and *moved-by* (gethash entry *moved-by*)))
                       (name (var-name (third mark))))
                   (refuse 'used-after-move (cdr entry)
                           "~A is moved ~:[here~;~:*by ~A, which is called here~], ~
                            inside a loop, and once the loop has gone round ~
                            it would hold nothing where it is used at ~S. Put ~
                            something new in it before that, or ~:[move it~;~
                            make the call~] after the loop."
                           name (and by (fn-name by)) form by
                           :moved-at (cdr entry) :about name)))))
    (dolist (call *round-calls*)
      (dolist (mark (eighth call))
        (let ((entry (gethash mark empty)))
          (when (and entry (not (assoc (car entry) (third call))))
            (push entry (third call))))))
    empty))

;;; --- What a call does to the global variables ---------------------------

(defun note-assigns (fns)
  "Note, of each of FNS, the global variables that it or something it calls
may put something in, and those it may move out of."
  (dolist (fn fns)
    (when (fn-body fn)
      (labels ((look (node)
                 (when (and (assignment-p node) (entry-mark (assignment-var node)))
                   (pushnew (assignment-var node) (gethash fn *assigns*)))
                 (when (and (moved-p node) (entry-mark (moved-var node)))
                   (pushnew (moved-var node) (gethash fn *moves*)))
                 (map-children (lambda (child) (look child) child) node)))
        (look (fn-body fn)))))
  (dolist (table (list *assigns* *moves*))
    (loop while (let ((grown nil))
                  (dolist (fn fns grown)
                    (when (fn-body fn)
                      (dolist (called (raw-calls (fn-body fn)))
                        (dolist (var (gethash called table))
                          (unless (member var (gethash fn table))
                            (push var (gethash fn table))
                            (setf grown t))))))))))

(defun note-call (called form)
  "CALLED is called here, its arguments worked out. Do to the state what
is noted of it: what it may leave moved is moved, and what it fills holds
something."
  (when (and *entries* (listp *moved*))
    (let ((working nil))
      (multiple-value-bind (kind found) (gethash called *fn-kinds*)
        (cond ((or (null (fn-body called)) (member called *unchecked*)))
              ;; A mistake in it is its own, and not one of this function.
              ((not found) (call-guarded (lambda () (check-ownership called))))
              ;; It is still being checked: this function ends by calling
              ;; it, or it could be entered while it waits. What it leaves
              ;; is not known yet, and is put with this function's when it
              ;; is.
              ((eq kind :working)
               (setf working t)
               (pushnew called (gethash *fn* *waits*)))))
      (dolist (other (gethash called *waits*))
        (pushnew other (gethash *fn* *waits*)))
      (let ((call (list *fn* called
                        (remove-if #'mark-p *moved*)
                        (loop for entry in *moved*
                              when (and (mark-p entry) (eq :entry (first (car entry))))
                                collect (second (car entry)))
                        form *definition* *place*
                        (round-marks-here))))
        (push call *calls-made*)
        (when (eighth call) (push call *round-calls*)))
      ;; Whether one it may put something in is still empty is not known.
      (setf *surely* (set-difference *surely* (gethash called *assigns*)))
      (cond (working
             ;; This is the last thing the function does, and CALLED is gone
             ;; through again from its start: what it fills is what it
             ;; fills on the ways through it that end without this call.
             ;; So nothing is taken from them here.
             (setf *moved* (remove-if (lambda (entry)
                                        (and (mark-p entry)
                                             (eq :entry (first (car entry)))))
                                      *moved*)))
            ;; What it fills is not known while it waits.
            ((null (gethash called *waits*))
             (mapc #'unmark (gethash called *fills*))))
      (dolist (var (gethash called *leaves*))
        (unless (assoc var *moved*)
          (let ((entry (cons var form)))
            (setf (gethash entry *moved-by*) called)
            (push entry *moved*)))))))

(defun note-end (fn)
  "FN's body has been checked, and the state is that where it returns."
  (let ((empty (settle-rounds)))
    (when *entries*
      (when (listp *moved*)
        (let* ((owning (remove-if-not #'entry-mark
                                      (program-global-order *program*)))
               ;; What may hold nothing since a loop came round.
               (round (remove-if-not
                       (lambda (var)
                         (some (lambda (mark)
                                 (and (gethash mark empty) (assoc mark *moved*)))
                               (gethash var *round-marks*)))
                       owning)))
          (setf (gethash fn *leaves*)
                (remove-if-not (lambda (var)
                                 (or (assoc var *moved*) (member var round)))
                               owning))
          (setf (gethash fn *fills*)
                (remove-if (lambda (var)
                             (or (assoc var *moved*)
                                 (member var round)
                                 (member var *round-unfilled*)
                                 (assoc (entry-mark var) *moved*)))
                           owning))))
      ;; What ends by calling FN leaves what FN leaves, and fills no more
      ;; than FN does; and it waits on what FN still waits on.
      (let ((still (remove fn (gethash fn *waits*))))
        (maphash (lambda (other waits)
                   (when (member fn waits)
                     (setf (gethash other *waits*) (union (remove fn waits) still))
                     (unless (eq other fn)
                       (setf (gethash other *leaves*)
                             (union (gethash other *leaves*) (gethash fn *leaves*)))
                       (setf (gethash other *fills*)
                             (set-difference (intersection (gethash other *fills*)
                                                           (gethash fn *fills*))
                                             (gethash fn *leaves*))))))
                 *waits*)))))

(defun check-calls ()
  "Refuse each call to a function that uses a global variable which was
moved where the call is made, itself or in something it calls."
  (when *entries*
    (let ((needs (make-hash-table :test #'eq)))
      (maphash (lambda (fn vars) (setf (gethash fn needs) (copy-list vars)))
               *needs*)
      ;; What a function calls before putting anything in a variable may
      ;; use it, and then the function does.
      (loop while (let ((grown nil))
                    (loop for (caller called nil unfilled) in *calls-made*
                          do (dolist (var (gethash called needs))
                               (when (and (member var unfilled)
                                          (not (member var (gethash caller needs))))
                                 (push var (gethash caller needs))
                                 (setf grown t))))
                    grown))
      (loop for (nil called moved nil form definition place)
              in (reverse *calls-made*)
            do (let ((entry (find-if (lambda (entry)
                                       (member (car entry) (gethash called needs)))
                                     moved)))
                 (when entry
                   (call-guarded
                    (lambda ()
                      (let ((*definition* definition) (*place* place)
                            (name (var-name (car entry)))
                            (by (gethash entry *moved-by*)))
                        (refuse 'used-after-move form
                                "~A holds nothing where ~A is called here, ~
                                 and ~A uses it, itself or in something it ~
                                 calls: ~:[it was given up at ~S~;~:*~A, ~
                                 which is called at ~S, moves it~]. Call ~A ~
                                 before that, or put something new in ~A ~
                                 first."
                                name (fn-name called) (fn-name called)
                                (and by (fn-name by)) (cdr entry)
                                (fn-name called) name
                                :moved-at (cdr entry) :about name))))))))))

;;; --- A function ---------------------------------------------------------

(defun collect-sources (body)
  (let ((table (make-hash-table :test #'eq)))
    (walk (lambda (node)
            (when (assignment-p node)
              (push (assignment-value node) (gethash (assignment-var node) table))))
          body)
    table))

;;; --- A jump out of an argument -------------------------------------------
;;;
;;; The arguments of a call are worked out one after another. If one of
;;; them jumps away, by RETURN-FROM or GO, what those before it made has to
;;; be freed, and it can be only if a variable owns it. So before anything
;;; is checked, each such call is put in a LET that holds what comes before
;;; the jump, and the jumping argument too, in the order written. A LET's
;;; variables own what they are given from where each is given it, so the
;;; jump frees them. A call that nothing jumps out of is left as it is.

(defun jumps-out-p (node)
  "Whether a jump in NODE goes to somewhere outside NODE."
  (let ((labels '()) (jumps '()))
    (walk (lambda (each)
            (typecase each
              (tags (dolist (item (tags-items each))
                      (unless (node-p item) (push item labels))))
              (jump (push (jump-label each) jumps))))
          node)
    (and (some (lambda (label) (not (member label labels))) jumps) t)))

(defun stays-p (node mode later)
  "Whether NODE can stay in the call while the arguments LATER are worked
out before it: a value written out, or a variable given to be kept that
none of LATER gives a new value, which has to be moved or is refused. Any
other variable is held with the rest, so that what it points to counts as
lent while those after it are worked out, and so that it is read before
any of them changes it."
  (or (literal-p node) (address-p node)
      (and (reference-p node) (owned-type-p (node-type node)) (eq mode :take)
           (steady-p node later))))

(defun quiet-p (node)
  "Whether working NODE out changes nothing and goes nowhere, so that it
can't be told whether it was worked out before or after something else.
What may stop the program goes somewhere: which of two stopped it can be
told."
  (not (contains-p (lambda (each)
                     (typecase each
                       ((or assignment call assembly jump moved release) t)
                       (primitive
                        (let ((info (primitive-info (primitive-name each))))
                          (or (not (primitive-info-pure-p info))
                              (primitive-info-stops-p info))))))
                   node)))

(defun apart-p (node)
  "Whether NODE reads nothing that could have been changed: it is quiet and
names no variable."
  (and (quiet-p node)
       (not (contains-p #'reference-p node))))

(defun made-early-p (arguments modes)
  "Whether one of ARGUMENTS makes something that is only lent, and so gets
a variable of its own bound round the call, where it is worked out before
the arguments written ahead of it, and it can be told. It can if one ahead
of it is not quiet, unless what is made reads nothing: that one may change
what this reads, or jump out and leave what this made. And it can if this
is not quiet itself, and something ahead of it is more than written out:
giving a variable up is not quiet, since it empties what one ahead of it
may read."
  (loop for argument in arguments
        for mode in modes
        for before = '() then (cons previous before)
        for previous = argument
        thereis (and before
                     (not (eq mode :take))
                     (owned-type-p (node-type argument))
                     (not (literal-p argument))
                     (not (address-p argument))
                     (not (reference-p argument))
                     (or (and (notevery #'quiet-p before)
                              (or (some #'jumps-out-p before)
                                  (not (apart-p argument))))
                         (and (not (quiet-p argument))
                              (notevery (lambda (each)
                                          (or (literal-p each) (address-p each)))
                                        before))))))

(defun guard-arguments (arguments modes)
  "The arguments to use for ARGUMENTS, and the variables to bind round what
they are given to, if a jump out of one of them could leave what one before
it made, or if one would be worked out ahead of its turn. MODES says what
becomes of each."
  (let ((last (position-if #'jumps-out-p arguments :from-end t)))
    (if (or (and last
                 (loop for argument in arguments
                       repeat last
                       thereis (and (owned-type-p (node-type argument))
                                    (not (literal-p argument))
                                    (not (reference-p argument)))))
            (made-early-p arguments modes))
        (let ((vars '()))
          (values
           (loop for (argument . later) on arguments
                 for mode in modes
                 ;; Those after the jump are held too: they are worked
                 ;; out while what the ones before them borrow is only
                 ;; lent, as in a call that is left as it is.
                 collect (if (stays-p argument mode later)
                             argument
                             (let ((var (make-temporary argument *fn*)))
                               ;; Read once, where it is passed on.
                               (setf (get (var-name var) 'passed-on) t)
                               ;; A variable that no later argument gives
                               ;; a new value still points where this
                               ;; does when the call is made.
                               (when (and (reference-p argument)
                                          (steady-p argument later))
                                 (setf (get (var-name var) 'same-as-written) t))
                               (push var vars)
                               (if (and (eq mode :take)
                                        (owned-type-p (node-type argument)))
                                   (make-moved :var var :implicit-p t
                                               :type (node-type argument)
                                               :form (node-form argument))
                                   (reference-to var (node-form argument))))))
           (nreverse vars)))
        (values arguments '()))))

(defun bind-round (vars node)
  "NODE inside a LET of VARS, if there are any."
  (if vars
      (make-binding :vars vars :body node
                    :type (node-type node) :form (node-form node))
      node))

(defun guard-jumps (node)
  "NODE, with what comes before a jump out of an argument held by a
variable, which the jump frees."
  (map-children #'guard-jumps node)
  (typecase node
    (call
     (multiple-value-bind (arguments vars)
         (guard-arguments (call-arguments node)
                          (mapcar #'parameter-mode (fn-parameters (call-fn node))))
       (setf (call-arguments node) arguments)
       (bind-round vars node)))
    (primitive
     (let ((takes (primitive-info-takes (primitive-info (primitive-name node)))))
       (if (equal takes '(:pop))
           node
           (multiple-value-bind (arguments vars)
               (guard-arguments
                (primitive-arguments node)
                (loop for nil in (primitive-arguments node)
                      for at from 0
                      collect (or (nth at takes) (first (last takes)) :borrow)))
             (setf (primitive-arguments node) arguments)
             (bind-round vars node)))))
    (t node)))

(defparameter *longest-chain* 2000
  "How many functions, each calling the next, are checked one inside
another. The code of a program is no more than 3584 bytes, and a function
that calls another is two at the least: so no program that fits has a
chain as long as this.")

(defvar *chain* 0 "How many functions are being checked, one inside another.")

(defun check-ownership (fn)
  "Check FN's body, put the freeing in it, and note what kind of value FN
gives back."
  (unless (nth-value 1 (gethash fn *fn-kinds*))
    ;; A function is checked where it is first called, inside the check of
    ;; what calls it: so a chain of calls is followed by this calling
    ;; itself, and one too long is refused by the count, before the stack
    ;; it would take is wanted.
    (when (>= *chain* *longest-chain*)
      (refuse 'too-big nil
              "More than ~D functions each call the next, ~A the last of ~
               them looked at: no program with so many fits this machine."
              *longest-chain* (fn-name fn)))
    (setf (gethash fn *fn-kinds*) :working)
    (let* ((*chain* (1+ *chain*))
           (*fn* fn)
           (*ending-with* (make-hash-table :test #'eq))
           (*working* nil)
           (*definition* (fn-name fn))
           (*place* (fn-place fn))
           (*sources* (progn (setf (fn-body fn) (guard-jumps (fn-body fn)))
                             (give-values fn)
                             (collect-sources (fn-body fn))))
           (*classes* (make-hash-table :test #'eq))
           (*transit* (make-hash-table :test #'eq))
           (*label-states* (make-hash-table :test #'eq))
           (*round-marks* (make-hash-table :test #'eq))
           (*round-jumps* '()) (*round-reads* '()) (*round-calls* '())
           (*round-unfilled* '())
           ;; Nothing has been put in any global variable yet.
           (*moved* (entry-state))
           (*surely* '())
           (*given-on* '())
           ;; What a caller has pending is no business of this function.
           (*pending* '())
           (owners (remove-if-not (lambda (parameter) (eq :owner (var-class parameter)))
                                  (fn-parameters fn)))
           ;; A parameter that was lent may come to hold part of what a
           ;; variable of the function owns, and is watched like any other.
           (*scope* (mapcar (lambda (var)
                              (list (if (member var owners) :owner :borrow) var))
                            (fn-parameters fn)))
           (body (visit (fn-body fn) :any))
           (kind (kind-of body)))
      (note-end fn)
      (when (consp kind)
        (dolist (root (rest kind))
          (unless (and (var-p root)
                       (or (eq (var-kind root) :global)
                           (and (member root (fn-parameters fn))
                                (not (member root owners)))))
            (refuse 'borrow-outlives (node-form body)
                    "~A gives back part of what ~:[something made in it~;~:*~A~] ~
                     owns, which is freed when ~A returns."
                    (fn-name fn)
                    (and (var-p root) (var-name root))
                    (fn-name fn)
                    :about (and (var-p root) (var-name root))))))
      (setf (fn-body fn)
            (if (releases owners)
                ;; Every parameter ends here, so none outlasts another.
                (let ((*scope* '()))
                  (finish-binding (make-binding :vars '() :body body
                                                :type (node-type body)
                                                :form (node-form body))
                                  owners))
                body))
      (setf (gethash fn *fn-kinds*) kind)
      (check-early-answers fn body kind))))
