;;;; What a program is turned into before any code is made: a tree of nodes,
;;;; each with its type, in which every name has been looked up, every macro
;;;; expanded and every inline function put in place.
(in-package #:xo-lisp)

;;; --- The program --------------------------------------------------------

(defstruct program
  (checked (make-hash-table :test #'eq)) ; nodes that give a number or NIL
                  ; where a number is wanted: looked at as the program runs
  (firsts '())    ; (nvar type form): places given the first of a list of
                  ; numbers, which is NIL if the list is empty
  (functions (make-hash-table :test #'equal)) ; name, or (SETF name) -> FN
  (function-order '())                        ; the FNs, last defined first
  (macros (make-hash-table :test #'eq))       ; name -> function of the form
  (globals (make-hash-table :test #'eq))      ; name -> VAR
  (global-order '())                          ; the VARs, last defined first
  (constants (make-hash-table :test #'eq))    ; name -> function that makes a node
  (types (make-hash-table :test #'eq))        ; name -> function of the arguments
  (structs (make-hash-table :test #'eq))      ; name -> STRUCT-INFO
  (setters (make-hash-table :test #'eq))      ; name -> function of (place value)
  (readers (make-hash-table :test #'eq))      ; names a DEFSTRUCT made, which
                                              ; are functions, though macros here
  (inherited (make-hash-table :test #'eq))    ; a function type declared to give
                                              ; nothing -> what the function it
                                              ; is of was declared to give before
  (data '())                                  ; (label . bytes), last first
  (routines (make-hash-table :test #'equal))  ; routines made for this program
  (taken '())                                 ; (FN . number): functions kept as values
  (given '())                                 ; (FN . what it gives, each time it is kept)
  (dispatchers '())                           ; (type FN form wide-p): see
                                              ; FUNCALL
  (value-calls '())                           ; (node called type form FN):
                                              ; each call through a value,
                                              ; the type of what it calls,
                                              ; and where it went at first
  (plain '())                                 ; (type form definition place):
                                              ; each function kept that
                                              ; captures nothing
  (closures '())                              ; a CLOSURE for each LAMBDA kept
  (narrowed '())                              ; (VAR through form definition
                                              ; place): see REFUSE-NARROWED
  (declared '())                              ; (VAR form definition place):
                                              ; each declared a number
  (asm-vars '())                              ; (VAR form definition place):
                                              ; each variable an ASM names
  (obliged '())                               ; (node form definition place):
                                              ; see OBLIGE
  (tested '())                                ; (test NVAR NVAR): see
                                              ; SETTLE-TESTED
  (kept '())                                  ; (FN form definition place):
                                              ; each function kept as a value
  (read-first '())                            ; (binding VAR VAR nodes): see
                                              ; READ-AS-WRITTEN
  (planes-p nil)                              ; whether the second plane is drawn in
  (labels 0))                                 ; how many labels have been made

(defvar *program*)

(defun known (table name)
  "What TABLE has for NAME, or for the word of the language with that name."
  (and (symbolp name)
       (or (gethash name table)
           (let ((word (find-symbol (symbol-name name) '#:xo-lisp)))
             (and word (not (eq word name)) (gethash word table))))))

(defun make-label (&optional (stem "L"))
  "A label that no other has, for the assembler."
  (make-symbol (format nil "~A~D" stem (incf (program-labels *program*)))))

(defstruct struct-info
  name
  fields          ; (name type offset init-form), in order. The offsets, and
  size)           ; the size, are not known until the types are: see LAY-OUT

;;; --- Variables and functions --------------------------------------------

;;; Whether a place may hold NIL: see "A number or NIL" in convert.lisp.
(defstruct nvar
  state           ; T once it is known that it may
  tested-p        ; whether what is in the place is ever tested
  nil-given-p     ; whether NIL itself, written out, is given to the place
  direct-to       ; places that are DIRECT-P if this one is, and that
                  ; hold NIL only if more than that is so: what an IF
                  ; gives, of what its second arm does
  direct-p        ; whether NIL, or what is a number or NIL by what it
                  ; is, is given to the place: not only the first of a
                  ; list, or another place that such a thing is given to
  declared-p      ; whether the place is declared a number, and so is one
  (to '()))       ; the NVARs of the places that what is here is given to

(defstruct var
  name
  (type (make-tvar))
  kind            ; :LOCAL, :PARAMETER, :GLOBAL or :TEMPORARY
  fn              ; the function whose memory it lives in
  ownership       ; NIL, :OWNED or :MUTABLE, as declared
  assigned-p      ; whether a SETQ changes it
  (null (make-nvar)) ; whether it may hold NIL
  (given '())     ; of each SETQ of it, whether what it gives may be NIL
  declared        ; where it is declared a number, which is never NIL
  truth           ; what is not NIL where what it starts as is true, and
                  ; where it is false: see NOT-NIL-BY
  init            ; the node it starts as, for a local
  slot            ; where in its function's memory
  place)          ; where in the machine: (:REGISTER n) or (:MEMORY address)

(defstruct fn
  name
  label
  lambda-list     ; as written
  required        ; the VARs of the required parameters
  optional        ; (VAR default-form), in order
  key             ; (VAR default-form)
  declarations    ; the DECLAREs of the body
  source          ; the forms of the body
  body            ; the body as a node, once converted
  (result (make-tvar))
  (result-null (make-nvar)) ; whether what it gives back may be NIL
  inline-p
  library-p
  converted-p
  start-p         ; whether it is where the program begins, and not written
  closure         ; if it is the body of a LAMBDA that captures, its CLOSURE
  place           ; where it was written
  ;; filled in by the later passes
  calls           ; (FN tail-p node), every call in the body
  (size 0)        ; how many slots its variables take
  (base 0)        ; the first slot that is its own
  (depth 0)       ; how many calls can be waiting below it
  uses)           ; routines it calls: names

(defun fn-parameters (fn)
  (append (fn-required fn) (mapcar #'first (fn-optional fn))
          (mapcar #'first (fn-key fn))))

(defun fn-takes (fn)
  "The parameters of FN that a call through a value gives: all but the
pointer to its block, if it is the body of a closure."
  (if (fn-closure fn) (rest (fn-parameters fn)) (fn-parameters fn)))

;;; --- A LAMBDA that is kept ----------------------------------------------

(defstruct closure
  fn              ; the function that its body is
  maker           ; the function it is written in
  form            ; as written
  type            ; its type as a value
  code            ; the number that says which function it is
  pointer         ; the parameter of FN that points to its block
  captures        ; a CAPTURED for each variable, in their order in the block
  node            ; the node that makes it
  vars            ; what was in scope where it was written: the variables,
  functions       ; the parameters that were given a function, the tags
  tags            ; and the blocks
  blocks
  parent          ; the CLOSURE it was written in the body of, if any
  definition      ; the definition it was written in, and where that was
  place)

(defstruct captured
  var             ; the variable of the function round the LAMBDA
  closure         ; the CLOSURE that has a copy of it
  changed)        ; the first SETQ of the copy in the LAMBDA, if any

;;; --- Nodes --------------------------------------------------------------

(defstruct node
  form            ; what was written, for a refusal to show
  (type (make-tvar))
  null)           ; T if it is NIL, or the NVAR that says whether it may
                  ; be: of a literal and of an IF. See NULL-OF.

(defgeneric map-children (function node)
  (:documentation "Put, in place of each node that is a part of NODE, what
FUNCTION makes of it, and give back NODE. This is every part, whether or
not it can run: NODE-CHILDREN gives those that can."))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun child-mapper (accessor kind)
    "The form that puts, in place of the nodes in the slot read by ACCESSOR
  of NODE, what FUNCTION makes of them. KIND says how the slot holds them."
    (ecase kind
      (:node `(setf (,accessor node) (funcall function (,accessor node))))
      (:nodes `(setf (,accessor node) (mapcar function (,accessor node))))
      ;; Nodes, among labels that are not.
      (:items `(setf (,accessor node)
                     (mapcar (lambda (item)
                               (if (node-p item) (funcall function item) item))
                             (,accessor node))))
      ;; Variables, each of which starts as a node.
      (:vars `(dolist (var (,accessor node))
                (when (var-init var)
                  (setf (var-init var) (funcall function (var-init var)))))))))

(defmacro define-nodes (&body nodes)
  "Each of NODES is (name slot ...), a kind of node. A slot is a name, or
(name kind) if nodes are kept in it: KIND is :NODE for one, :NODES for a
list, :ITEMS for a list with labels among them, and :VARS for variables
that each start as a node. The parts of a node are said here and nowhere
else."
  `(progn
     ,@(loop for (name . slots) in nodes
             for conc = (format nil "~A-" name)
             collect `(defstruct (,name (:include node))
                        ,@(mapcar (lambda (slot) (if (consp slot) (first slot) slot))
                                  slots))
             collect `(defmethod map-children (function (node ,name))
                        (declare (ignorable function))
                        ,@(loop for slot in slots
                                when (consp slot)
                                  collect (child-mapper
                                           (intern (format nil "~A~A" conc (first slot)))
                                           (second slot)))
                        node))))

(define-nodes
  (literal value)               ; an integer; T is 1 and NIL is 0
  (address label)               ; where something in the ROM is
  (reference var)
  (assignment var (value :node))
  (conditional (test :node) (then :node) (else :node))
  (binding (vars :vars) (body :node) block-p held-p) ; LET: each VAR has its INIT.
                                ; BLOCK-P if it was made of a BLOCK,
                                ; HELD-P if it holds the arguments of
                                ; the primitive that is its body
  (series (forms :nodes))       ; PROGN
  (tags (items :items))         ; TAGBODY: labels and nodes
  (jump label releases)         ; GO, after freeing what RELEASES own
  (call fn (arguments :nodes) tail-p) ; a call to a function by name
  (primitive name (arguments :nodes) data) ; something the compiler knows how to do
  (moved var implicit-p)        ; (MOVE x); IMPLICIT-P if it was not written
  (assembly forms variables)    ; ASM
  (release var))                ; free what VAR owns; put in by the checker

(defun all-children (node)
  "Every node that is a part of NODE, in order."
  (let ((children '()))
    (map-children (lambda (child) (push child children) child) node)
    (nreverse children)))

(defun node-size (node) (type-size (node-type node)))

(defun constant (value type form)
  (make-literal :value value :type type :form form))

(defvar *narrowed* '()
  "The variables found not to be NIL where the form being converted is,
each (var . through): THROUGH are the variables whose first values were
looked at to know it. See NOT-NIL-BY.")

(defun nil-node (form)
  (make-literal :value 0 :type (make-nil-tvar) :form form :null t))

;;; --- What is in scope ---------------------------------------------------

(defvar *fn* nil "The function whose body is being converted.")
(defvar *vars* '() "The variables in scope, innermost first: (name . VAR).")
(defvar *outside* '()
  "The variables of the functions this one is being put in place in, which
are not in scope by name, but which a function it was given may use.")
(defvar *tags* '() "The tags in scope: (name . label).")
(defvar *blocks* '()
  "The blocks in scope: (name result-VAR label used-p VARS-outside).")
(defvar *inlining* '() "The inline functions being put in place.")
(defvar *function-types* '()
  "(name . type) for those of *FUNCTION-VALUES* whose type the inline
function declares. A LAMBDA is held to it where it is put in place.")

(defvar *function-values* '()
  "The parameters of the inline function being put in place that were given
a function: (name target vars tags blocks function-values inlining types
closure). TARGET is the name of a function or a LAMBDA form, and the rest
is what was in scope where it was written.")

(defvar *left-out-of* nil
  "If the form being converted is a value for something left out, (of .
before): OF is the function whose parameter has the value, or the name of
the structure whose field does, and BEFORE names the parameters of the
function before that one.")

(defvar *closure* nil
  "The CLOSURE of the LAMBDA whose body is being converted, if it is one
that is kept: what it uses of the function round it, it captures.")
