;;;; Types. Every value's type is known when the program is compiled, and
;;;; most are worked out, not written: a type not yet known is a TVAR, and
;;;; UNIFY makes two types the same or refuses the program.
;;;;
;;;; A type is one of
;;;;   :U8 :S8 :U16 :S16        the four integers
;;;;   :BOOLEAN                 T or NIL, in a byte
;;;;   :VOID                    no value at all
;;;;   (:LIST element)          NIL or a cons whose car is ELEMENT
;;;;   (:STRUCT name)           a structure, by pointer; NIL when there is none
;;;;   (:ARRAY element size)    an array, by pointer
;;;;   (:SPRITE rows planes)    the address of a sprite's bytes
;;;;   (:SOUND pitch)           the address of a sound's bytes
;;;;   (:FUNCTION (argument ...) result width)
;;;;   a TVAR
;;;;
;;;; The WIDTH of a function's type is not written. A function kept as a
;;;; value is a byte, unless it is a closure, which is a pointer to a block.
;;;; So a place that holds a function is narrow or wide, and the width says
;;;; which: a TVAR of the kind :WIDTH, which turns out to be :WIDE if a
;;;; closure can come to the place, and is narrow if it never does. Two
;;;; places that one value can be in have the same width, as they have the
;;;; same type. A type the compiler makes only to compare with has none.
(in-package #:xo-lisp)

(defparameter *integers*
  ;; type, bytes, least, greatest, how Common Lisp writes it
  '((:u8 1 0 255 (unsigned-byte 8))
    (:s8 1 -128 127 (signed-byte 8))
    (:u16 2 0 65535 (unsigned-byte 16))
    (:s16 2 -32768 32767 (signed-byte 16))))

(defstruct (tvar (:constructor %make-tvar))
  link        ; what it has turned out to be, another type
  kind        ; NIL: anything. :INT: some integer. :NIL: the constant NIL.
              ; :GIVES: what a function that is kept as a value gives back.
              ; :WIDTH: how wide a place that holds a function is.
  (low 0)     ; for :INT, the least and the greatest it has to hold
  (high 0)
  gives       ; for :GIVES, what each function it may be gives back itself
  of          ; for :SOME, the type of what the place was given
  nil-p)      ; for :SOME, whether it was given NIL too

(defun make-tvar () (%make-tvar))
(defun make-integer-tvar (&optional (low 0) (high low))
  (%make-tvar :kind :int :low low :high high))
(defun make-nil-tvar () (%make-tvar :kind :nil))

;;; A place that has been given something, and may yet be given NIL, is
;;; of a type that is not settled: :SOME, of the type of what it was given.
;;; If that is a number and the place is given NIL too, it turns out to be
;;; (:MAYBE number), a number or NIL, which is a byte longer than the
;;; number: a byte that is 1 for a number and 0 for NIL comes first. If it
;;; is used as a number first, a number is all it is. If what it was given
;;; turns out to be a list, or anything else that NIL is one of, it is
;;; that.
(defun make-some-tvar (of) (%make-tvar :kind :some :of of))
(defun some-tvar-p (type) (and (tvar-p type) (eq (tvar-kind type) :some)))

(defvar *settling* '()
  "The types of the kind :SOME that are being looked into.")

(defun settled-some (some)
  "What SOME, a type of the kind :SOME, has turned out to be, or NIL if
that is not known yet."
  (let ((of (if (member some *settling*)
                ;; It was given what holds it: nothing is known by that.
                some
                (let ((*settling* (cons some *settling*)))
                  (prune (tvar-of some))))))
    (cond ((eq of some) nil)
          ((tvar-p of)
           (case (tvar-kind of)
             (:int (and (tvar-nil-p some) (list :maybe of)))
             ;; Given what another place holds, and NIL: the number that
             ;; place holds, or NIL. The other place is as it was.
             (:some (and (tvar-nil-p some)
                         (number-type-p (tvar-of of))
                         (list :maybe (tvar-of of))))))
          ((assoc of *integers*) (and (tvar-nil-p some) (list :maybe of)))
          (t of))))
(defun maybe-type-p (type)
  (let ((type (prune type))) (and (consp type) (eq (first type) :maybe))))
(defun nil-type-p (type)
  "Whether TYPE is that of NIL, and nothing more is known of it."
  (let ((type (prune type)))
    (and (tvar-p type) (eq :nil (tvar-kind type)))))
(defun make-width () (%make-tvar :kind :width))

;;; What a function gives back, where it is kept as a value, is one of two
;;; things: what the function gives back, or nothing, if it is kept where a
;;; function that gives nothing is wanted. Its value is then never looked
;;; at. Which of the two is settled by where the function is first put.
(defun make-gives-tvar (gives) (%make-tvar :kind :gives :gives (list gives)))
(defun gives-tvar-p (type) (and (tvar-p type) (eq (tvar-kind type) :gives)))

(defun settle-gives (type form)
  "Whatever function in TYPE could yet be kept as one that gives nothing is
one that gives what it gives, from here on: a function that is called, and
any that it takes or gives back. If one may be one of several functions,
they have to give the same."
  (let ((type (prune type)))
    (cond ((gives-tvar-p type)
           (dolist (other (rest (tvar-gives type)))
             (unify (first (tvar-gives type)) other form))
           (setf (tvar-link type) (first (tvar-gives type)))
           (settle-gives type form))
          ((consp type)
           (case (first type)
             ((:list :array) (settle-gives (second type) form))
             (:function
              (dolist (each (second type)) (settle-gives each form))
              (settle-gives (third type) form)))))))

(defun prune (type)
  "TYPE, or what it has turned out to be."
  (loop
    (cond ((not (tvar-p type)) (return type))
          ((tvar-link type) (setf type (tvar-link type)))
          ((eq :some (tvar-kind type))
           (let ((settled (settled-some type)))
             (if settled
                 (setf (tvar-link type) settled)
                 (return type))))
          (t (return type)))))

(defun number-type-p (type)
  "Whether TYPE is of a number, settled or not."
  (let ((type (prune type)))
    (if (tvar-p type)
        (eq :int (tvar-kind type))
        (and (assoc type *integers*) t))))
(defun wide-type-p (type)
  "Whether TYPE is of a function in a wide place: a pointer to a closure."
  (let ((type (prune type)))
    (and (consp type) (eq (first type) :function)
         (eq (prune (fourth type)) :wide))))

(defun make-wide (type)
  "Make TYPE, of a function, that of a function in a wide place."
  (let ((width (prune (fourth type))))
    (when (tvar-p width) (setf (tvar-link width) :wide))))

(defun unify-widths (a b)
  "Make A and B, types of functions, as wide as each other. One that has
no width was made to compare with, and is as wide as whatever it meets."
  (let ((mine (prune (fourth a))) (theirs (prune (fourth b))))
    (cond ((or (null mine) (null theirs) (eq mine theirs)))
          ((tvar-p mine) (setf (tvar-link mine) theirs))
          ((tvar-p theirs) (setf (tvar-link theirs) mine)))))

(defun with-own-widths (type)
  "TYPE, with a width of its own for each function in it. What is declared
of several variables at once says they are of one type, and not that they
are as wide as each other: only a value that goes from one to the other
says that."
  (let ((pruned (prune type)))
    (if (consp pruned)
        (case (first pruned)
          (:function (list :function (mapcar #'with-own-widths (second pruned))
                           (with-own-widths (third pruned)) (make-width)))
          (:list (list :list (with-own-widths (second pruned))))
          (:array (list :array (with-own-widths (second pruned))
                        (third pruned)))
          (t type))
        type)))

(defun same-type-p (a b)
  "Whether A and B, types with nothing unknown in them, are the same but
for how wide the functions in them are."
  (cond ((not (and (consp a) (consp b))) (equal a b))
        ((and (eq (first a) :function) (eq (first b) :function))
         (and (= (length (second a)) (length (second b)))
              (every #'same-type-p (second a) (second b))
              (same-type-p (third a) (third b))))
        (t (and (same-type-p (car a) (car b))
                (same-type-p (cdr a) (cdr b))))))

(defun integer-type-p (type) (and (assoc (prune type) *integers*) t))
(defun signed-type-p (type) (and (member (prune type) '(:s8 :s16)) t))

(defun resolve (type)
  "TYPE with nothing unknown left in it. What was never settled becomes the
least that will do: a byte for a number, a boolean for NIL. How wide a
function is, is not settled by asking: it is written :WIDE if it is known
to be, and left out if not, which is right once the whole program has been
looked at."
  (let ((type (prune type)))
    (cond ((tvar-p type)
           (setf (tvar-link type)
                 (ecase (tvar-kind type)
                   ((nil) :u8)
                   (:nil :boolean)
                   (:some (resolve (tvar-of type)))
                   (:gives (resolve (first (tvar-gives type))))
                   (:int (let ((low (tvar-low type)) (high (tvar-high type)))
                           (or (loop for (name nil least greatest) in *integers*
                                     when (<= least low high greatest)
                                       return name)
                               :s16))))))
          ((consp type)
           (case (first type)
             (:list (list :list (resolve (second type))))
             (:maybe (list :maybe (resolve (second type))))
             (:array (list :array (resolve (second type)) (third type)))
             (:function (list* :function (mapcar #'resolve (second type))
                               (resolve (third type))
                               (and (wide-type-p type) '(:wide))))
             (t type)))
          (t type))))

(defun type-size (type)
  "How many bytes a value of TYPE takes: 0, 1 or 2."
  (let ((type (resolve type)))
    (cond ((eq type :void) 0)
          ((member type '(:u8 :s8 :boolean)) 1)
          ;; A function kept as a value is a number that says which, or
          ;; a pointer to a closure.
          ((and (consp type) (eq (first type) :function))
           (if (fourth type) 2 1))
          (t 2))))

(defun settled-type (type &optional as-given-p)
  "TYPE with nothing unknown in it, or NIL if some of it is not known yet.
Nothing is settled by asking. If AS-GIVEN-P, a kept function that could
yet be kept as one that gives nothing counts as giving what it gives."
  (let ((type (prune type)))
    (cond ((and as-given-p (gives-tvar-p type))
           (settled-type (first (tvar-gives type)) t))
          ;; Given only numbers so far: a number.
          ((some-tvar-p type) (settled-type (tvar-of type) as-given-p))
          ((tvar-p type) nil)
          ((atom type) type)
          (t (ecase (first type)
               ((:struct :sprite) type)
               (:list (let ((of (settled-type (second type) as-given-p)))
                        (and of (list :list of))))
               (:maybe (let ((of (settled-type (second type) as-given-p)))
                         (and of (list :maybe of))))
               (:array (let ((of (settled-type (second type) as-given-p)))
                         (and of (list :array of (third type)))))
               (:function
                (let ((takes (mapcar (lambda (each) (settled-type each as-given-p))
                                     (second type)))
                      (gives (settled-type (third type) as-given-p)))
                  ;; How wide it is goes with it, known or not.
                  (and (every #'identity takes) gives
                       (list* :function takes gives (cdddr type))))))))))

(defun pointer-type-p (type)
  (let ((type (prune type)))
    (and (consp type) (member (first type) '(:list :struct :array)) t)))

(defun type-words (type)
  "TYPE as the language writes it, for a message."
  (let ((type (prune type)))
    (cond ((tvar-p type)
           (ecase (tvar-kind type)
             ((nil) "a type not yet known")
             (:nil "NIL")
             (:some (format nil "~A~:[~; or NIL~]" (type-words (tvar-of type))
                            (tvar-nil-p type)))
             (:gives (type-words (first (tvar-gives type))))
             (:int (if (= (tvar-low type) (tvar-high type) 0)
                       "an integer"
                       (format nil "an integer that holds ~D~@[ to ~D~]"
                               (tvar-low type)
                               (and (/= (tvar-low type) (tvar-high type))
                                    (tvar-high type)))))))
          ((assoc type *integers*)
           (format nil "~(~S~)" (fifth (assoc type *integers*))))
          ((eq type :boolean) "boolean")
          ((eq type :void) "no value")
          (t (ecase (first type)
               (:list (format nil "(list ~A)" (type-words (second type))))
               (:maybe (format nil "~A or NIL" (type-words (second type))))
               (:struct (format nil "~(~A~)" (second type)))
               (:array (format nil "(array ~A (~D))"
                               (type-words (second type)) (third type)))
               (:sprite (format nil "(sprite ~D~@[ ~D~])" (second type)
                                (and (/= 1 (third type)) (third type))))
               (:function (format nil "(function (~{~A~^ ~}) ~A)"
                                  (mapcar #'type-words (second type))
                                  (type-words (third type)))))))))

(defun type-clash (form wanted found)
  (if (and (or (maybe-type-p found)
               (and (some-tvar-p (prune found)) (tvar-nil-p (prune found))))
           (number-type-p wanted))
      (refuse 'type-mismatch form
              "This is ~A, and a number is wanted: it may be NIL here. Test ~
               it first, as in (when x ...) or (if x ... ...), and use it ~
               where it has been found not to be NIL."
              (type-words found)
              :wanted wanted :found found)
      (refuse 'type-mismatch form "This is ~A, and ~A is wanted."
              (type-words found) (type-words wanted)
              :wanted wanted :found found)))

(defun within-type-p (variable type)
  "Whether VARIABLE, a type not yet known, is part of TYPE."
  (let ((type (prune type)))
    (cond ((eq type variable) t)
          ;; What a kept function gives back may come to be what the
          ;; function itself gives.
          ((gives-tvar-p type)
           (some (lambda (each) (within-type-p variable each)) (tvar-gives type)))
          ((some-tvar-p type) (within-type-p variable (tvar-of type)))
          ((atom type) nil)
          (t (case (first type)
               ((:list :array) (within-type-p variable (second type)))
               (:function (or (some (lambda (each) (within-type-p variable each))
                                    (second type))
                              (within-type-p variable (third type)))))))))

(defun check-not-within (variable type form)
  "Refuse a type that would have itself as a part: a list of itself, or a
function that takes or gives a function of its own type. It has no end."
  (when (within-type-p variable type)
    (refuse 'type-mismatch form
            "The type of this would have itself as a part, with no end to ~
             it: something is a list of what it is itself, or a function ~
             takes or gives back a function of its own type.")))

(defun unify (wanted found form)
  "Make WANTED and FOUND one type, or refuse the program at FORM."
  (let ((a (prune wanted)) (b (prune found)))
    (cond ((eq a b))
          ((gives-tvar-p a) (bind-gives a b form nil))
          ((gives-tvar-p b) (bind-gives b a form t))
          ((some-tvar-p a) (bind-some a b form wanted found))
          ((some-tvar-p b) (bind-some b a form wanted found))
          ((tvar-p a) (check-not-within a b form) (bind-tvar a b form wanted found))
          ((tvar-p b) (check-not-within b a form) (bind-tvar b a form wanted found))
          ((and (consp a) (consp b) (eq (first a) (first b)))
           (ecase (first a)
             ((:list :maybe) (unify (second a) (second b) form))
             (:struct (unless (eq (second a) (second b)) (type-clash form a b)))
             (:array (unless (eql (third a) (third b)) (type-clash form a b))
              (unify (second a) (second b) form))
             (:sprite
              (unless (equal a b) (type-clash form a b)))
             (:function
              (unless (= (length (second a)) (length (second b)))
                (type-clash form a b))
              (mapc (lambda (x y) (unify x y form)) (second a) (second b))
              (unify (third a) (third b) form)
              (unify-widths a b))))
          (t (type-clash form a b)))))

(defun bind-gives (variable type form found-p)
  "VARIABLE, what a function kept as a value gives back, meets TYPE.
FOUND-P is whether VARIABLE is what was found, and TYPE what is wanted."
  (cond ((eq type :void) (setf (tvar-link variable) :void))
        ;; One or another of two functions: both give nothing, or both
        ;; what is wanted of them, when that is known.
        ((gives-tvar-p type)
         ;; Neither may be part of what the other comes to give.
         (dolist (gives (tvar-gives variable)) (check-not-within type gives form))
         (dolist (gives (tvar-gives type)) (check-not-within variable gives form))
         (setf (tvar-gives type) (append (tvar-gives type) (tvar-gives variable))
               (tvar-link variable) type))
        ((and (tvar-p type) (null (tvar-kind type)))
         (dolist (gives (tvar-gives variable))
           (check-not-within type gives form))
         (setf (tvar-link type) variable))
        (t (dolist (gives (tvar-gives variable))
             (if found-p (unify type gives form) (unify gives type form)))
           (setf (tvar-link variable) (first (tvar-gives variable))))))

(defun bind-tvar (variable type form wanted found)
  "VARIABLE, which is not yet settled, turns out to be TYPE."
  (flet ((fail () (type-clash form wanted found)))
    (ecase (tvar-kind variable)
      ((nil))
      (:int
       (cond ((tvar-p type)
              (ecase (tvar-kind type)
                ((nil) (setf (tvar-kind type) :int
                             (tvar-low type) (tvar-low variable)
                             (tvar-high type) (tvar-high variable)))
                (:nil (fail))
                (:int (setf (tvar-low type) (min (tvar-low type) (tvar-low variable))
                            (tvar-high type) (max (tvar-high type) (tvar-high variable))))))
             ((assoc type *integers*)
              (destructuring-bind (least greatest &rest more)
                  (cddr (assoc type *integers*))
                (declare (ignore more))
                (unless (<= least (tvar-low variable) (tvar-high variable) greatest)
                  (fail))))
             (t (fail))))
      (:nil
       (cond ((tvar-p type)
              ;; NIL is no number, whichever of the two is met first.
              (when (eq :int (tvar-kind type)) (fail))
              (when (null (tvar-kind type)) (setf (tvar-kind type) :nil)))
             ((member type '(:boolean :void)))
             ((and (consp type)
                   (member (first type) '(:list :struct :function :maybe))))
             (t (fail)))))
    (setf (tvar-link variable) type)))

(defun bind-some (some type form wanted found)
  "SOME, the type of a place that has been given something, meets TYPE."
  (let ((of (tvar-of some)))
    (flet ((a-number ()
             (when (tvar-nil-p some) (type-clash form wanted found))
             (unify of type form)
             (setf (tvar-link some) (prune of))))
      (cond ((tvar-p type)
             (ecase (tvar-kind type)
               ((nil) (cond ((within-type-p type of)
                             ;; It is what it was given, and no more.
                             (unify of type form)
                             (when (tvar-nil-p some)
                               (unify (make-nil-tvar) type form))
                             (setf (tvar-link some) (prune of)))
                            (t (setf (tvar-link type) some))))
               ;; Used as a number, it is a number and no more.
               (:int (a-number))
               ;; Given NIL too.
               (:nil (setf (tvar-nil-p some) t
                           (tvar-link type) some))
               (:some (unify of (tvar-of type) form)
                (when (tvar-nil-p some) (setf (tvar-nil-p type) t))
                (setf (tvar-link some) type))
               (:width (type-clash form wanted found))))
            ((assoc type *integers*) (a-number))
            ((maybe-type-p type)
             (unify of (second type) form)
             (setf (tvar-link some) type))
            (t
             (unify of type form)
             ;; NIL is one of these, or it is refused here.
             (when (tvar-nil-p some) (unify type (make-nil-tvar) form))
             (setf (tvar-link some) type))))))
