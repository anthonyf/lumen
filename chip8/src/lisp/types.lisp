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
;;;;   (:FUNCTION (argument ...) result)
;;;;   a TVAR
(in-package #:xo-lisp)

(defstruct (tvar (:constructor %make-tvar))
  link        ; what it has turned out to be, another type
  kind        ; NIL: anything. :INT: some integer. :NIL: the constant NIL.
  (low 0)     ; for :INT, the least and the greatest it has to hold
  (high 0))

(defun make-tvar () (%make-tvar))
(defun make-integer-tvar (&optional (low 0) (high low))
  (%make-tvar :kind :int :low low :high high))
(defun make-nil-tvar () (%make-tvar :kind :nil))

(defun prune (type)
  "TYPE, or what it has turned out to be."
  (loop while (and (tvar-p type) (tvar-link type))
        do (setf type (tvar-link type)))
  type)

(defparameter *integers*
  ;; type, bytes, least, greatest, how Common Lisp writes it
  '((:u8 1 0 255 (unsigned-byte 8))
    (:s8 1 -128 127 (signed-byte 8))
    (:u16 2 0 65535 (unsigned-byte 16))
    (:s16 2 -32768 32767 (signed-byte 16))))

(defun integer-type-p (type) (and (assoc (prune type) *integers*) t))
(defun signed-type-p (type) (and (member (prune type) '(:s8 :s16)) t))

(defun resolve (type)
  "TYPE with nothing unknown left in it. What was never settled becomes the
least that will do: a byte for a number, a boolean for NIL."
  (let ((type (prune type)))
    (cond ((tvar-p type)
           (setf (tvar-link type)
                 (ecase (tvar-kind type)
                   ((nil) :u8)
                   (:nil :boolean)
                   (:int (let ((low (tvar-low type)) (high (tvar-high type)))
                           (or (loop for (name nil least greatest) in *integers*
                                     when (<= least low high greatest)
                                       return name)
                               :s16))))))
          ((consp type)
           (case (first type)
             (:list (list :list (resolve (second type))))
             (:array (list :array (resolve (second type)) (third type)))
             (:function (list :function (mapcar #'resolve (second type))
                              (resolve (third type))))
             (t type)))
          (t type))))

(defun type-size (type)
  "How many bytes a value of TYPE takes: 0, 1 or 2."
  (let ((type (resolve type)))
    (cond ((eq type :void) 0)
          ((member type '(:u8 :s8 :boolean)) 1)
          ;; A function kept as a value is a number that says which.
          ((and (consp type) (eq (first type) :function)) 1)
          (t 2))))

(defun settled-type (type)
  "TYPE with nothing unknown in it, or NIL if some of it is not known yet.
Nothing is settled by asking."
  (let ((type (prune type)))
    (cond ((tvar-p type) nil)
          ((atom type) type)
          (t (ecase (first type)
               ((:struct :sprite) type)
               (:list (let ((of (settled-type (second type))))
                        (and of (list :list of))))
               (:array (let ((of (settled-type (second type))))
                         (and of (list :array of (third type)))))
               (:function
                (let ((takes (mapcar #'settled-type (second type)))
                      (gives (settled-type (third type))))
                  (and (every #'identity takes) gives
                       (list :function takes gives)))))))))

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
               (:struct (format nil "~(~A~)" (second type)))
               (:array (format nil "(array ~A (~D))"
                               (type-words (second type)) (third type)))
               (:sprite (format nil "(sprite ~D~@[ ~D~])" (second type)
                                (and (/= 1 (third type)) (third type))))
               (:function (format nil "(function (~{~A~^ ~}) ~A)"
                                  (mapcar #'type-words (second type))
                                  (type-words (third type)))))))))

(defun type-clash (form wanted found)
  (refuse 'type-mismatch form "This is ~A, and ~A is wanted."
          (type-words found) (type-words wanted)
          :wanted wanted :found found))

(defun within-type-p (variable type)
  "Whether VARIABLE, a type not yet known, is part of TYPE."
  (let ((type (prune type)))
    (cond ((eq type variable) t)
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
          ((tvar-p a) (check-not-within a b form) (bind-tvar a b form wanted found))
          ((tvar-p b) (check-not-within b a form) (bind-tvar b a form wanted found))
          ((and (consp a) (consp b) (eq (first a) (first b)))
           (ecase (first a)
             (:list (unify (second a) (second b) form))
             (:struct (unless (eq (second a) (second b)) (type-clash form a b)))
             (:array (unless (eql (third a) (third b)) (type-clash form a b))
              (unify (second a) (second b) form))
             (:sprite
              (unless (equal a b) (type-clash form a b)))
             (:function
              (unless (= (length (second a)) (length (second b)))
                (type-clash form a b))
              (mapc (lambda (x y) (unify x y form)) (second a) (second b))
              (unify (third a) (third b) form))))
          (t (type-clash form a b)))))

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
                ;; NIL is nought, so NIL and an integer make an integer.
                (:nil (setf (tvar-kind type) :int
                            (tvar-low type) (min 0 (tvar-low variable))
                            (tvar-high type) (max 0 (tvar-high variable))))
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
              (when (null (tvar-kind type)) (setf (tvar-kind type) :nil)))
             ((member type '(:boolean :void)))
             ((assoc type *integers*))
             ((member (first type) '(:list :struct :function)))
             (t (fail)))))
    (setf (tvar-link variable) type)))
