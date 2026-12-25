;;;; What a program is turned into before any code is made: a tree of nodes,
;;;; each with its type, in which every name has been looked up, every macro
;;;; expanded and every inline function put in place.
(in-package #:xo-lisp)

;;; --- The program --------------------------------------------------------

(defstruct program
  (functions (make-hash-table :test #'equal)) ; name, or (SETF name) -> FN
  (function-order '())                        ; the FNs, last defined first
  (macros (make-hash-table :test #'eq))       ; name -> function of the form
  (globals (make-hash-table :test #'eq))      ; name -> VAR
  (global-order '())                          ; the VARs, last defined first
  (constants (make-hash-table :test #'eq))    ; name -> function that makes a node
  (types (make-hash-table :test #'eq))        ; name -> function of the arguments
  (structs (make-hash-table :test #'eq))      ; name -> STRUCT-INFO
  (setters (make-hash-table :test #'eq))      ; name -> function of (place value)
  (data '())                                  ; (label . bytes), last first
  (routines (make-hash-table :test #'equal))  ; routines made for this program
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
  fields          ; (name type offset init-form), in order
  size)

;;; --- Variables and functions --------------------------------------------

(defstruct var
  name
  (type (make-tvar))
  kind            ; :LOCAL, :PARAMETER, :GLOBAL or :TEMPORARY
  fn              ; the function whose memory it lives in
  ownership       ; NIL, :OWNED or :MUTABLE, as declared
  assigned-p      ; whether a SETQ changes it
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
  inline-p
  library-p
  value-taken-p
  converted-p
  place           ; where it was written
  ;; filled in by the later passes
  calls           ; (FN . tail-p), every call in the body
  (size 0)        ; how many slots its variables take
  (base 0)        ; the first slot that is its own
  (depth 0)       ; how many calls can be waiting below it
  uses)           ; routines it calls: names

(defun fn-parameters (fn)
  (append (fn-required fn) (mapcar #'first (fn-optional fn))
          (mapcar #'first (fn-key fn))))

;;; --- Nodes --------------------------------------------------------------

(defstruct node
  form            ; what was written, for a refusal to show
  (type (make-tvar)))

(defmacro define-nodes (&body nodes)
  `(progn
     ,@(loop for (name . slots) in nodes
             collect `(defstruct (,name (:include node)) ,@slots))))

(define-nodes
  (literal value)               ; an integer; T is 1 and NIL is 0
  (address label)               ; where something in the ROM is
  (reference var)
  (assignment var value)
  (conditional test then else)
  (binding vars body block-p)   ; LET: each VAR has its INIT; BODY is a node.
                                ; BLOCK-P if it was made of a BLOCK
  (series forms)                ; PROGN
  (tags items)                  ; TAGBODY: labels and nodes
  (jump label releases)         ; GO, after freeing what RELEASES own
  (call fn arguments tail-p)    ; a call to a function by name
  (primitive name arguments data) ; something the compiler knows how to do
  (moved var implicit-p)        ; (MOVE x); IMPLICIT-P if it was not written
  (assembly forms variables)    ; ASM
  (release var))                ; free what VAR owns; put in by the checker

(defun node-size (node) (type-size (node-type node)))

(defun constant (value type form)
  (make-literal :value value :type type :form form))

(defun nil-node (form) (constant 0 (make-nil-tvar) form))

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
(defvar *function-values* '()
  "The parameters of the inline function being put in place that were given
a function: (name target vars tags blocks function-values inlining). TARGET
is the name of a function or a LAMBDA form, and the rest is what was in
scope where it was written.")
