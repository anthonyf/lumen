;;;; ASM: instructions written out, as the assembler takes them.
;;;;
;;;; V0, V1 and VF are free to use. A variable is written by its name where
;;;; a register goes. Where an instruction takes a number, a form can be
;;;; written, if it comes to a constant. (ld i thing) points I at a sprite
;;;; or anything else that is an address. The value is what is left in V0,
;;;; or in V0 and V1, and THE says what type that is.
(in-package #:xo-lisp)

(defparameter *asm-words* '("I" "DT" "ST" "K" "[I]" "F" "HF" "B" "R")
  "What an instruction names that is not a register with a number.")

(defparameter *asm-writers*
  '("LD" "ADD" "SUB" "SUBN" "OR" "AND" "XOR" "SHR" "SHL" "RND")
  "The instructions that change their first operand.")

(defun asm-writes-p (instruction at)
  "Whether INSTRUCTION changes its operand numbered AT. LOAD changes both
of those it names."
  (or (named-p (first instruction) "LOAD")
      (and (zerop at)
           (apply #'named-p (first instruction) *asm-writers*))))

(defun assembly-writes-p (node var)
  "Whether the ASM that is NODE changes VAR."
  (some (lambda (instruction)
          (and (consp instruction)
               (loop for thing in (rest instruction)
                     for at from 0
                     thereis (and (consp thing) (eq (first thing) :var)
                                  (eq (second thing) var)
                                  (asm-writes-p instruction at)))))
        (assembly-forms node)))

(defun check-run (instruction form)
  "INSTRUCTION, of the ASM that is FORM, if it fills no run of registers
that a variable ends. Which registers lie between two variables, or
between V0 and one, is not for a program to know: the compiler keeps
variables where it likes. One variable alone, as (load x x), is one
register."
  (labels ((named-var-p (thing) (and (consp thing) (eq (first thing) :var)))
         (no (which why)
           (refuse 'malformed-form form
                   "~S fills ~A, and which registers those are is not for a ~
                    program to know: the compiler keeps variables where it ~
                    likes. ~:[Fill V0 and V1, and take what is wanted from ~
                    them~;Give LOAD one variable twice, as (load x x), to ~
                    fill that one~]."
                   (cons (first instruction)
                         (mapcar (lambda (thing)
                                   (if (named-var-p thing) (var-name (second thing)) thing))
                                 (rest instruction)))
                   why
                   (named-p (first instruction) "LOAD")
                   :about (var-name which))))
    (destructuring-bind (&optional one two &rest more) (rest instruction)
      (declare (ignore more))
      (cond ((named-p (first instruction) "LOAD")
             (when (and (or (named-var-p one) (named-var-p two))
                        (not (and (named-var-p one) (named-var-p two)
                                  (eq (second one) (second two)))))
               (no (second (if (named-var-p one) one two))
                   "every register from the first of these to the last")))
            ((and (named-p (first instruction) "LD") (named-var-p one)
                  (symbolp two) (named-p two "[I]" "R"))
             (no (second one) "every register from V0 to this one"))))
    instruction))

(defun asm-register-p (symbol)
  (and (chip8:register-number symbol) t))

(define-special "ASM" (form context)
  (let ((labels (loop for item in (rest form)
                      when (and item (symbolp item))
                        collect (cons item (make-label "A")))))
    (flet ((operand (thing instruction at)
             (cond ((integerp thing) thing)
                   ((symbolp thing)
                    (cond ((assoc thing labels) (cdr (assoc thing labels)))
                          ((asm-register-p thing) thing)
                          ((and (not (assoc thing *vars*))
                                (enclosing-variable-p thing))
                           (refuse 'not-built form
                                   "~A is a variable of the function round ~
                                    this LAMBDA, which is kept, and an ASM ~
                                    can't reach what a closure captured yet. ~
                                    Bind it to a variable in the LAMBDA, and ~
                                    use that here."
                                   thing :about thing))
                          ((and (not (assoc thing *vars*))
                                (check-not-left-out thing))
                           nil)
                          ((or (assoc thing *vars*)
                               (gethash thing (program-globals *program*)))
                           (let ((var (or (cdr (assoc thing *vars*))
                                          (gethash thing (program-globals *program*)))))
                             (when (asm-writes-p instruction at)
                               (setf (var-assigned-p var) t))
                             ;; It has to hold a number, and never NIL:
                             ;; see REFUSE-ASM.
                             (push (list var form *definition* *place*)
                                   (program-asm-vars *program*))
                             (list :var var)))
                          ((apply #'named-p thing *asm-words*) thing)
                          ((known (program-constants *program*) thing)
                           (list :node (convert thing)))
                          (t thing)))
                   ((and (consp thing) (named-p (first thing) "LONG"))
                    (list (first thing)
                          (or (cdr (assoc (second thing) labels)) (second thing))))
                   (t (list :node (convert thing))))))
      (make-assembly
       :form form
       :forms (loop for item in (rest form)
                    collect (cond ((and item (symbolp item)) (cdr (assoc item labels)))
                                  ((and (consp item) (proper-list-p item)
                                        (symbolp (first item)))
                                   (check-run
                                    (cons (first item)
                                          (loop for thing in (rest item)
                                                for at from 0
                                                collect (operand thing item at)))
                                    form))
                                  (t (refuse 'malformed-form form
                                             "~S is not an instruction." item))))))))

(defun asm-needs-register-p (instruction at)
  "Whether the operand numbered AT of INSTRUCTION has to be a register."
  (let ((word (first instruction)))
    (or (zerop at)
        (named-p word "SKP" "SKNP" "PITCH" "SHR" "SHL" "OR" "AND" "XOR"
                 "SUB" "SUBN")
        (and (named-p word "DRW") (< at 2))
        (and (named-p word "LD") (symbolp (second instruction))
             (apply #'named-p (second instruction) *asm-words*)))))

(defun asm-needs-number-p (instruction at)
  "Whether the operand numbered AT of INSTRUCTION is a number that the
instruction holds in itself."
  (let ((word (first instruction)))
    (or (and (named-p word "RND") (= at 1))
        (and (named-p word "DRW") (= at 2))
        (named-p word "PLANE" "SCD" "SCU"))))

(defun gen-assembly (node)
  (let ((free (list +vc+ +vd+ +ve+))
        (loaded '())                    ; (var . register), for variables in memory
        (lent '())                      ; registers given to one instruction
        (written '())
        (after-skip-p nil))
    (labels ((scratch (instruction)
               (or (pop free)
                   (refuse 'too-many (node-form node)
                           "~S needs more registers to work in than there are: ~
                            too many of the variables in this ASM are kept in ~
                            memory."
                           instruction :limit 3)))
             (in-memory (var instruction at)
               (let ((found (assoc var loaded)))
                 (unless found
                   (setf found (cons var (scratch instruction)))
                   (push found loaded)
                   (load-var var (cdr found)))
                 (when (asm-writes-p instruction at)
                   (pushnew var written))
                 (v (cdr found))))
             (constant-operand (value instruction at)
               (cond ((asm-needs-number-p instruction at) (logand value 255))
                     ((asm-needs-register-p instruction at)
                      (let ((register (scratch instruction)))
                        (emit 'ld (v register) (logand value 255))
                        (push register lent)
                        (v register)))
                     (t (logand value 255))))
             (operand (thing instruction at)
               (cond ((and (consp thing) (eq (first thing) :var))
                      (let* ((var (second thing))
                             (alias (var-alias var)))
                        (cond ((literal-p alias)
                               (constant-operand (literal-value alias) instruction at))
                              (alias (operand (list :node alias) instruction at))
                              ((asm-needs-number-p instruction at)
                               (refuse 'not-constant (node-form node)
                                       "~A goes into the instruction itself ~
                                        here, so it has to be a number that is ~
                                        known when the program is compiled."
                                       (var-name var) :about (var-name var)))
                              ((/= 1 (var-slots var))
                               (refuse 'malformed-form (node-form node)
                                       "~A is not of 8 bits, so it can't stand ~
                                        for a register."
                                       (var-name var)))
                              ((var-registers var) (v (first (var-registers var))))
                              (t (in-memory var instruction at)))))
                     ((and (consp thing) (eq (first thing) :node))
                      (multiple-value-bind (value known) (constant-value (second thing))
                        (unless known
                          (refuse 'not-constant (node-form (second thing))
                                  "A form inside ASM has to come to a number ~
                                   that is known when the program is compiled."))
                        (constant-operand value instruction at)))
                     (t thing)))
             (point-at (thing)
               ;; (ld i thing): THING is an address.
               (let* ((target (if (eq (first thing) :var)
                                  (reference-to (second thing) (node-form node))
                                  (second thing)))
                      (label nil))
                 ;; An IF whose test is known is the arm that is taken.
                 (loop while (conditional-p target)
                       do (multiple-value-bind (truth known)
                              (constant-truth (conditional-test target))
                            (if known
                                (setf target (if truth
                                                 (conditional-then target)
                                                 (conditional-else target)))
                                (return))))
                 (setf label (constant-address target))
                 (multiple-value-bind (number known) (constant-value target)
                   (cond (label (emit 'ld 'i (list 'long label)))
                         ;; A number that is known is an address written out.
                         (known
                          (unless (and (typep number '(integer 0 65535))
                                       (not (eq :boolean (resolve (node-type target)))))
                            (refuse 'malformed-form (node-form node)
                                    "I is pointed at an address, from 0 to ~
                                     65535, and ~A is not one."
                                    (if (eq (first thing) :var)
                                        (var-name (second thing))
                                        (node-form target))))
                          (emit 'ld 'i (list 'long number)))
                         ((reference-p target)
                          (point-at-var (reference-var target)))
                         (t (refuse 'not-built (node-form target)
                                    "I can only be pointed where a variable ~
                                     says, or at something with a name: working ~
                                     this out here would change registers that ~
                                     the instructions round it are using. Give ~
                                     it to a variable outside the ASM."))))))
             (point-at-var (var)
               ;; The address goes straight from where the variable is to
               ;; where %REPOINT reads it, so that no register the
               ;; instructions are using is changed: not V0 and V1, which
               ;; %POINT takes it in.
               (use-routine "%POINT")
               (let ((registers (var-registers var)))
                 (cond (registers
                        (emit 'ld 'i '%point-address)
                        (emit 'save (v (first registers)) (v (second registers))))
                       (t
                        ;; One kept in memory is fetched into VD and VE. A
                        ;; variable that was fetched into one of them is
                        ;; put back in memory first, if the ASM has changed
                        ;; it, and fetched again after.
                        (let ((held (remove-if-not
                                     (lambda (entry) (member (cdr entry) (list +vd+ +ve+)))
                                     loaded)))
                          (dolist (entry held)
                            (when (member (car entry) written)
                              (emit 'ld 'i (var-address (car entry)))
                              (emit 'save (v (cdr entry)) (v (cdr entry)))))
                          (load-var var +vd+)
                          (emit 'ld 'i '%point-address)
                          (emit 'save (v +vd+) (v +ve+))
                          (dolist (entry held)
                            (load-var (car entry) (cdr entry))))))
                 (repoint))))
      ;; Variables kept in memory are fetched before anything, so that the
      ;; fetching doesn't disturb I between two instructions.
      (dolist (instruction (assembly-forms node))
        (when (consp instruction)
          (loop for thing in (rest instruction)
                for at from 0
                do (when (and (consp thing) (eq (first thing) :var)
                              (not (var-alias (second thing)))
                              (= 1 (var-slots (second thing)))
                              (not (var-registers (second thing)))
                              (not (asm-needs-number-p instruction at)))
                     (in-memory (second thing) instruction at)))))
      (dolist (instruction (assembly-forms node))
        ;; A skip goes over one instruction of the machine's. What is
        ;; written after it has to be one, and not several.
        (let ((before *code*)
              (skipped-p after-skip-p))
          (setf after-skip-p (if (consp instruction)
                                 (named-p (first instruction)
                                          "SE" "SNE" "SKP" "SKNP")
                                 ;; A label is no instruction.
                                 skipped-p))
          (cond ((symbolp instruction) (emit-label instruction))
                ((and (named-p (first instruction) "LD")
                      (named-p (second instruction) "I")
                      (consp (third instruction))
                      (member (first (third instruction)) '(:var :node))
                      (let ((target (if (eq :var (first (third instruction)))
                                        (reference-to (second (third instruction)) nil)
                                        (second (third instruction)))))
                        ;; An address, or a number that is known, of
                        ;; whatever size.
                        (or (/= 1 (node-size target))
                            (nth-value 1 (constant-value target)))))
                 (point-at (third instruction)))
                (t (let ((operands (loop for thing in (rest instruction)
                                         for at from 0
                                         collect (operand thing instruction at))))
                     (when (named-p (first instruction) "CALL")
                       (pushnew "%ASM-CALL" (fn-uses *fn*) :test #'string=))
                     (push (cons (first instruction) operands) *code*)
                     (setf free (append lent free)
                           lent '()))))
          (when (and skipped-p (consp instruction)
                     (/= 1 (loop for tail on *code*
                                 until (eq tail before)
                                 count (consp (first tail)))))
            (refuse 'malformed-form (node-form node)
                    "A skip goes over one instruction of the machine's, and ~
                     what is written after this one is made of several: a ~
                     register has to be loaded for it first. Write a jump ~
                     over it, or load the register before the skip."))))
      (when after-skip-p
        (refuse 'malformed-form (node-form node)
                "A skip can't be the last instruction of an ASM: what it ~
                 would go over is not written here."))
      (dolist (var written)
        (let ((register (cdr (assoc var loaded))))
          (emit 'ld 'i (var-address var))
          (emit 'save (v register) (v register)))))))

;; A CALL written in ASM is counted as one call deep.
(define-routine "%ASM-CALL" ())
