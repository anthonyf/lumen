;;;; An assembler for the machine: a program written as a list of Lisp forms
;;;; becomes the bytes of a ROM.
;;;;
;;;;     (assemble '((ld v0 10)          ; LD Vx, byte
;;;;                 (ld i ball)         ; LD I, addr, with a label
;;;;                 loop                ; a symbol by itself is a label
;;;;                 (drw v0 v0 4)
;;;;                 (jp loop)
;;;;                 ball
;;;;                 (bytes #b01100000 #b11110000 #b11110000 #b01100000)))
;;;;
;;;; There is nothing here for any one instruction. An instruction is written
;;;; as *INSTRUCTIONS* writes it, without the commas: "DRW Vx, Vy, nibble" is
;;;; (drw v0 v1 4), and "LD ST, Vx" is (ld st v2). Which instruction a form
;;;; is, is found by its shape, so an instruction added to the table can be
;;;; assembled at once. Symbols are told by their names, whatever package
;;;; they are in.
;;;;
;;;; A program is data, so Lisp is its macro language: build the list with
;;;; backquote and functions.
(in-package #:chip8)

(define-condition assembly-error (error)
  ((form :initarg :form :reader assembly-error-form)
   (reason :initarg :reason :reader assembly-error-reason))
  (:report (lambda (condition stream)
             ;; The form may be one that goes round.
             (let ((*print-circle* t))
               (format stream "~S can't be assembled: ~A"
                       (assembly-error-form condition)
                       (assembly-error-reason condition))))))

(defun assembly-error (form control &rest arguments)
  (error 'assembly-error :form form
                         :reason (apply #'format nil control arguments)))

;;; --- What the table's words mean ----------------------------------------

(defparameter *operands*
  ;; word in the table, kind, how far left its bits go, the most it can be
  '(("Vx"     :register 8 #xF)
    ("Vy"     :register 4 #xF)
    ("addr"   :address  0 #xFFF)
    ("byte"   :number   0 #xFF)
    ("nibble" :number   0 #xF)
    ("planes" :number   8 #xF)
    ;; The two bytes after the instruction, written (long address).
    ("long"   :long     0 #xFFFF))
  "The words that stand for an operand in the assembly of *INSTRUCTIONS*.
Any other word there is written as itself: I, DT, ST, K, [I] and so on.")

(defun assembly-words (assembly)
  "The words of ASSEMBLY, such as \"SAVE Vx - Vy\", without what is between."
  (let ((words '()) (start nil))
    (flet ((end-word (end)
             (when start
               (push (subseq assembly start end) words)
               (setf start nil))))
      (dotimes (at (length assembly))
        (if (find (char assembly at) " ,-")
            (end-word at)
            (unless start (setf start at))))
      (end-word (length assembly)))
    (nreverse words)))

(defun proper-list-p (thing)
  "Whether THING is a list that ends in NIL: (ld . 5) isn't, and nor is a
list that goes round."
  ;; SLOW goes one step for every two of FAST, which meets it in a circle.
  (loop with slow = thing
        for fast = thing then (cddr fast)
        for first = t then nil
        do (cond ((null fast) (return t))
                 ((atom fast) (return nil))
                 ((null (cdr fast)) (return t))
                 ((atom (cdr fast)) (return nil))
                 ((and (not first) (eq fast slow)) (return nil)))
           (unless first (setf slow (cdr slow)))))

(defun named-p (thing name)
  "Whether THING is a symbol called NAME, in any package and either case."
  (and (symbolp thing) (string-equal name (symbol-name thing))))

(defun register-number (thing)
  "The number of the register that THING names: V0 to VF. NIL if none."
  (and (symbolp thing)
       (let ((name (symbol-name thing)))
         (and (= 2 (length name))
              (char-equal #\V (char name 0))
              (digit-char-p (char name 1) 16)))))

;;; --- One instruction ----------------------------------------------------

(defun operand-value (word operand labels)
  "What OPERAND gives for WORD of an instruction's assembly: its bits, in
their place; or :LONG and a number, for the two bytes that follow; or NIL
if OPERAND can't be that word. LABELS is a table of addresses, or NIL while
the addresses aren't known yet, when any label will do."
  (destructuring-bind (&optional kind shift most)
      (rest (assoc word *operands* :test #'string=))
    (flet ((address (thing)
             (cond ((integerp thing) thing)
                   ((or (null thing) (not (symbolp thing))
                        (register-number thing))
                    nil)
                   ((null labels) 0)
                   (t (gethash (symbol-name thing) labels)))))
      (let ((value (ecase kind
                     ((nil) (and (named-p operand word) 0))
                     (:register (register-number operand))
                     (:number (and (integerp operand) operand))
                     (:address (address operand))
                     (:long (and (proper-list-p operand)
                                 (= 2 (length operand))
                                 (named-p (first operand) "long")
                                 (address (second operand)))))))
        (cond ((null value) nil)
              ((null kind) 0)
              ((not (<= 0 value most)) nil)
              ((eq kind :long) (values :long value))
              (t (ash value shift)))))))

(defun encode (form entry labels)
  "The bytes of FORM as the instruction ENTRY of *INSTRUCTIONS*, as a list,
or NIL if FORM isn't that instruction."
  (let ((words (assembly-words (fourth entry)))
        (op (second entry))
        (after '()))
    (and (= (length words) (length form))
         (named-p (first form) (first words))
         (loop for word in (rest words)
               for operand in (rest form)
               always (multiple-value-bind (bits long)
                          (operand-value word operand labels)
                        (cond ((null bits) nil)
                              ((eq bits :long)
                               (setf after (list (ash long -8) (logand long 255))))
                              (t (setf op (logior op bits))))))
         (list* (ash op -8) (logand op 255) after))))

(defun platform-has-p (platform entry)
  (or (null (sixth entry)) (member platform (sixth entry))))

(defun instruction-shapes (name)
  "How the instructions called NAME can be written, as strings."
  (loop for entry in *instructions*
        for words = (assembly-words (fourth entry))
        when (named-p name (first words))
          collect (format nil "(~(~{~A~^ ~}~))" words)))

(defun label-trouble (form entry labels)
  "What is wrong with a label that FORM, as the instruction ENTRY, names:
it isn't in LABELS, or it is too far for the instruction to reach."
  (loop for word in (rest (assembly-words (fourth entry)))
        for operand in (rest form)
        for name = (if (consp operand) (second operand) operand)
        for (kind nil most) = (rest (assoc word *operands* :test #'string=))
        when (and (member kind '(:address :long)) (symbolp name))
          do (let ((address (gethash (symbol-name name) labels)))
               (cond ((null address)
                      (return (format nil "there is no label ~A" name)))
                     ((> address most)
                      (return (format nil "~A is at #x~X, and this ~
                                           instruction reaches #x~X at most"
                                      name address most)))))))

(defun instruction-bytes (form platform labels)
  "The bytes of the instruction FORM, as a list."
  (unless (and (consp form) (proper-list-p form) (symbolp (first form)))
    (assembly-error form "it is neither an instruction nor a label"))
  (flet ((entry-for (labels)
           (find-if (lambda (entry) (encode form entry labels)) *instructions*)))
    (or (loop for entry in *instructions*
              thereis (and (platform-has-p platform entry)
                           (encode form entry labels)))
        ;; Why not: it is another platform's, or a label is missing, which
        ;; shows when any label is taken for an address; or it is no
        ;; instruction at all.
        (let ((other (entry-for labels))
              (unlabelled (and labels (entry-for nil)))
              (shapes (instruction-shapes (first form))))
          (cond (other
                 (assembly-error form "that instruction needs ~A"
                                 (platform-title (first (sixth other)))))
                (unlabelled
                 (assembly-error form "~A"
                                 (label-trouble form unlabelled labels)))
                (shapes
                 (assembly-error form "no ~A takes these. It can be ~{~A~^, ~}"
                                 (first form) shapes))
                (t
                 (assembly-error form "there is no instruction ~A"
                                 (first form))))))))

;;; --- A program ----------------------------------------------------------

(defun data-bytes (form)
  "The bytes of (bytes ...), as a list, or NIL if FORM isn't that."
  (when (and (consp form) (proper-list-p form) (named-p (first form) "bytes"))
    (dolist (byte (rest form) (or (rest form) (assembly-error form "no bytes")))
      (unless (typep byte '(integer 0 255))
        (assembly-error form "~S is not a byte" byte)))))

(defun assemble (program &key (platform :chip-8) (start +program-start+))
  "The bytes of PROGRAM for PLATFORM, which is :CHIP-8, :SUPER-CHIP or
:XO-CHIP, as LOAD-ROM and LOAD-PROGRAM take them. PROGRAM is a list of:

  an instruction, as *INSTRUCTIONS* writes it: (ld v0 #x3C), (drw v0 v1 5),
  (ld st v0), (jp v0 table), (save v0 v3). An address can be a label, and
  XO-CHIP's four-byte load is (ld i (long address));
  a label, which is a symbol: it names the address of what follows;
  (bytes n ...), which are put there as they are.

The second value is the labels and their addresses, in order. START is the
address of the first byte. Signals ASSEMBLY-ERROR."
  (unless (assoc platform *platforms*)
    (error "There is no platform ~S." platform))
  ;; EQUALP, so that a label is told by its name in either case, as an
  ;; instruction and a register are.
  (let ((labels (make-hash-table :test #'equalp))
        (order '()))
    ;; Twice: first to learn where the labels are, when any label will do for
    ;; an address, and then for the bytes.
    (flet ((pass (labels-known)
             (let ((bytes '()) (address start))
               (dolist (form program (nreverse bytes))
                 (cond ((and form (symbolp form))
                        (unless labels-known
                          (when (register-number form)
                            (assembly-error form "a register can't be a label"))
                          (when (nth-value 1 (gethash (symbol-name form) labels))
                            (assembly-error form "this label is there twice"))
                          (setf (gethash (symbol-name form) labels) address)
                          (push (cons form address) order)))
                       (t
                        (let ((new (or (data-bytes form)
                                       (instruction-bytes
                                        form platform (and labels-known labels)))))
                          (dolist (byte new) (push byte bytes))
                          (incf address (length new)))))))))
      (pass nil)
      (let ((bytes (pass t)))
        (values (replace (make-octets (length bytes)) bytes)
                (nreverse order))))))

;;; --- And back -----------------------------------------------------------

(defun instruction-form (op &optional (next 0))
  "The form that ASSEMBLE takes for the instruction OP, with its symbols in
the current package, or NIL if there is no such instruction. NEXT is the two
bytes after it, which XO-CHIP's four-byte load needs."
  (let ((entry (find-instruction op)))
    (when entry
      (destructuring-bind (name &rest words) (assembly-words (fourth entry))
        (cons (intern (string-upcase name))
              (loop for word in words
                    collect (destructuring-bind (&optional kind shift most)
                                (rest (assoc word *operands* :test #'string=))
                              (ecase kind
                                ((nil) (intern (string-upcase word)))
                                (:register
                                 (intern (format nil "V~X"
                                                 (logand (ash op (- shift)) most))))
                                ((:number :address)
                                 (logand (ash op (- shift)) most))
                                (:long (list (intern "LONG") next))))))))))
