;;;; ASM, sprites, the screen, the keys, the timers and the rest of the machine.
(in-package #:xo-lisp/tests)

(tests-of "machine")

(define-run-tests
  ("asm leaves its value in V0"         (the (unsigned-byte 8) (asm (ld v0 42))) 42)
  ("asm reads a variable by its name"   (let ((x 5)) (the (unsigned-byte 8) (asm (ld v0 x) (add v0 x)))) 10)
  ("asm changes a variable"             (let ((x 5)) (asm (add x 3)) x) 8)
  ("asm takes a form that comes to a number" (the (unsigned-byte 8) (asm (ld v0 (+ 40 2)))) 42)
  ("asm has labels of its own"
   (let ((n 5))
     (the (unsigned-byte 8)
          (asm (ld v0 0) again (add v0 2) (add n 255) (se n 0) (jp again))))
   10)
  ("a key that is down"                 (if (key-down-p 5) 1 0) 1 :keys '(5))
  ("a key that is up"                   (if (key-down-p 6) 1 0) 0 :keys '(5))
  ("the key is worked out as the program runs"
   (let ((n 0)) (dotimes (key 16) (when (key-down-p key) (incf n key))) n)
   12 :keys '(5 7))
  ("the delay timer counts down"
   (progn (setf (delay-timer) 10)
          (loop (when (< (delay-timer) 5) (return (delay-timer)))))
   4)
  ("wait waits"
   (progn (wait 3) (delay-timer))
   0)
  ("random of a power of two is under it"
   (let ((most 0) (least 255))
     (dotimes (i 100)
       (let ((r (random 8)))
         (when (> r most) (setq most r))
         (when (< r least) (setq least r))))
     ;; And it is not the same number every time.
     (if (and (< most 8) (< least most)) 1 0))
   1)
  ("random of any other number is under it too"
   (let ((most 0) (least 255))
     (dotimes (i 100)
       (let ((r (random 6)))
         (when (> r most) (setq most r))
         (when (< r least) (setq least r))))
     (if (and (< most 6) (< least most)) 1 0))
   1)
  ("draw says whether it hit something"
   ((defsprite dot "#.......")
    (defun main () (+ (if (draw dot 0 0) 1 0) (if (draw dot 0 0) 2 0))))
   2)
  ("the rows of a sprite are known when the program is compiled"
   ((defsprite ball "..####.." ".######." "..####..")
    (defun main () (+ (sprite-rows ball) (sprite-planes ball))))
   4)
  ("a function takes its sprite's kind from what it is called with"
   ((defsprite ball "..####.." ".######." "..####..")
    (defun rows (sprite) (sprite-rows sprite))
    (defun main () (rows ball)))
   3)
  ("exit ends the program at once"
   (progn (exit) 5)
   0))

(define-screen-tests
  ("a sprite is drawn"
   ((defsprite ball
      "..####.."
      ".######."
      "########"
      ".######."
      "..####..")
    (defun main () (clear-screen) (draw ball 0 0) 0))
   "..####.."
   ".######."
   "########"
   ".######."
   "..####..")
  ("a sprite is drawn where it is told"
   ((defsprite dot "##......" "##......")
    (defun main () (let ((x 2)) (draw dot (+ x 1) 1) 0)))
   "........"
   "...##..."
   "...##...")
  ("a sprite of two planes"
   ((defsprite flag
      "113322.."
      "113322..")
    (defun main () (draw flag 0 0) 0))
   "##@@oo.."
   "##@@oo..")
  ("a sprite passed to a function"
   ((defsprite dot "#.......")
    (defun twice (sprite x) (draw sprite x 0) (draw sprite (+ x 2) 0))
    (defun main () (twice dot 1) 0))
   ".#.#....")
  ("a pixel"
   (progn (draw-pixel 3 2) 0)
   "........"
   "........"
   "...#....")
  ("a digit from the machine's font"
   (progn (draw-digit 1 0 0) 0)
   "..#....."
   ".##....."
   "..#....."
   "..#....."
   ".###....")
  ("clearing the screen"
   ((defsprite dot "#.......")
    (defun main () (draw dot 5 5) (clear-screen) (draw dot 0 0) 0))
   "#.......")
  ("draw-on draws a sprite of one colour in the second plane"
   ((defsprite dot "##......")
    (defun main () (draw-on 2 dot 0 0) (draw dot 0 1) 0))
   "oo......"
   "##......")
  ("a sprite moved by a loop"
   ((defsprite dot "#.......")
    (defun main () (dotimes (i 4) (draw dot (* i 2) i)) 0))
   "#......."
   "..#....."
   "....#..."
   "......#."))

(define-refusal-tests
  ("a sprite of the wrong shape"
   ((defsprite bad "####")
    (defun main () 0))
   xo-lisp:malformed-form)
  ("a sprite drawn with a character it can't have"
   ((defsprite bad "..xx....")
    (defun main () 0))
   xo-lisp:malformed-form)
  ("random of a number not known"
   (let ((n 5)) (setq n 6) (random n))
   xo-lisp:not-constant)
  ("a field that the structure doesn't have"
   ((defstruct point (x 0 :type (unsigned-byte 8)))
    (defun main () (let ((p (make-point :z 1))) (point-x p))))
   xo-lisp:malformed-form)
  ("a field with no type"
   ((defstruct point (x 0))
    (defun main () 0))
   xo-lisp:malformed-form)
  ("a field given a value of the wrong type"
   ((defstruct point (x 0 :type (unsigned-byte 8)))
    (defun main () (let ((p (make-point :x 1000))) (point-x p))))
   xo-lisp:type-mismatch)
  ("a structure changed through a borrow that only reads"
   ((defstruct point (x 0 :type (unsigned-byte 8)))
    (defun reset (p) (setf (point-x p) 0))
    (defun main () (let ((p (make-point))) (reset p) (point-x p))))
   xo-lisp:borrow-conflict p)
  ("an array whose size is worked out as the program runs"
   (let ((n 5)) (setq n 6) (let ((a (make-array n))) (aref a 0)))
   xo-lisp:not-constant)
  ("an array of more elements than there can be"
   (let ((a (make-array 40000))) (aref a 0))
   xo-lisp:too-many)
  ("an instruction the assembler doesn't have"
   (progn (asm (frob v0)) 0)
   xo-lisp:bad-assembly))

(define-screen-tests
  ("scrolling down"
   (progn (draw-pixel 0 0) (scroll-down 2) 0)
   "........"
   "........"
   "#......."))

(define-run-tests
  ("what tells of a sprite works its argument out, as a function does"
   ((defsprite ball "..####.." ".######." "..####..")
    (defvar *calls* 0)
    (defun the-ball ()
      (setq *calls* (+ *calls* 1))
      ball)
    (defun main ()
      (let ((rows (sprite-rows (the-ball))))
        (sprite-planes (the-ball))
        (if (sprite-large-p (the-ball)) 0 (+ rows (* 10 *calls*))))))
   33)
  ("what tells of a sprite, given as a function"
   ((defsprite ball "..####.." ".######." "..####..")
    (declaim (inline call-it))
    (defun call-it (f s) (funcall f s))
    (defun main () (call-it #'sprite-rows ball)))
   3))

;;; --- Pointing I where a variable says ---------------------------------------

(define-run-tests
  ("a sprite that a variable holds, drawn on both planes, touches nothing"
   ((defsprite dot "#.......")
    (defun dr (sp x y) (declare (type (sprite 1) sp)) (if (draw-on 3 sp x y) 1 2))
    (defun main () (dr dot 5 6)))
   2)
  ("a sprite that a variable holds, drawn twice on both planes, touches itself"
   ((defsprite dot "#.......")
    (defun dr (sp x y) (declare (type (sprite 1) sp))
      (draw-on 3 sp x y)
      (if (draw-on 3 sp x y) 1 2))
    (defun main () (dr dot 5 6)))
   1)
  ("a sprite in a global variable, drawn on both planes"
   ((defsprite dot "#.......")
    (defvar *s* dot)
    (defun main () (if (draw-on 3 *s* 5 6) 1 2)))
   2)
  ("pointing I where a variable says leaves V0 as it was"
   ((defsprite dot "#.......")
    (defun dr (sp x y) (declare (type (sprite 1) sp))
      (asm (ld v0 7) (ld i sp) (drw x y 1)))
    (defun main () (dr dot 5 6)))
   7)
  ("a sprite and where it goes, all in global variables"
   ((defsprite dot "#.......")
    (defvar *s* dot) (defvar *x* 5) (defvar *y* 6)
    (defun main () (draw *s* *x* *y*) (if (draw *s* *x* *y*) 1 2)))
   1))

(define-refusal-tests
  ("I pointed at what has to be worked out"
   ((defsprite dot "#.......")
    (defvar *p* 1)
    (defun main ()
      (asm (ld i (if (< *p* 2) dot dot)) (drw v0 v0 1) (ld v0 vf))))
   xo-lisp:not-built nil "Give it to a variable outside the ASM"))

(define-run-tests
  ("I pointed where a variable that stands for a number says"
   ((defsprite dot "#.......")
    (defun main ()
      (let ((p 1000))
        (the (unsigned-byte 8) (asm (ld i p) (ld i dot) (ld v0 [i]))))))
   128)
  ("I pointed at a constant, and at one worked out from it"
   ((defconstant +p+ 1000)
    (defsprite dot "#.......")
    (defun main ()
      (the (unsigned-byte 8) (asm (ld i +p+) (ld i (+ +p+ 4)) (ld i dot) (ld v0 [i])))))
   128)
  ("a sprite drawn three calls deep, where every variable is kept in memory"
   ((defsprite dot "#.......")
    (defun dr (s x y) (declare (type (sprite 1) s) (type (unsigned-byte 8) x y))
      (draw-on 3 s x y)
      (if (draw-on 3 s x y) 1 2))
    (defun mid (s a b c d e f) (declare (type (sprite 1) s)) (+ (dr s a b) c d e f))
    (defun top (s a b c d e f) (declare (type (sprite 1) s)) (+ (mid s a b c d e f) c d e f))
    (defun main () (top dot 5 6 0 0 0 0)))
   1)
  ("I pointed where a global says, between two more globals as registers"
   ((defsprite dot "#.......")
    (defvar *s* dot) (defvar *x* 5) (defvar *y* 6)
    (defun main ()
      (asm (ld i *s*) (drw *x* *y* 1))
      (if (the boolean (asm (ld i *s*) (drw *x* *y* 1) (ld v0 vf))) 1 2)))
   1)
  ("globals changed in an ASM before and after I is pointed where another says"
   ((defsprite dot "#.......")
    (defvar *s* dot) (defvar *x* 5) (defvar *y* 6) (defvar *z* 1)
    (defun main ()
      (asm (ld *y* 9) (ld *z* 4) (add *x* *y*) (ld i *s*) (add *y* *z*) (drw *x* *y* 1))
      (logand (+ *x* (* 10 *y*) (* 100 *z*)) 255)))
   32))

(define-run-tests
  ("a variable in memory that LOAD fills, and I pointed where another says after"
   ((defsprite dot "#.......") (defsprite two "##......")
    (defvar *s* two) (defvar *a* 1) (defvar *b* 2)
    (defun main ()
      (the (unsigned-byte 8)
           (asm (ld v1 *a*) (ld i dot) (load *b* *b*) (ld i *s*) (ld v0 *b*)))))
   128)
  ("a variable in memory that LOAD fills keeps what it was given"
   ((defsprite dot "#.......")
    (defvar *b* 2)
    (defun main () (asm (ld i dot) (load *b* *b*)) *b*))
   128)
  ("I pointed at one of two sprites by a test that is known"
   ((defconstant +k+ 1)
    (defsprite dot "#.......") (defsprite two "##......")
    (defun main ()
      (the (unsigned-byte 8) (asm (ld i (if (= +k+ 1) two dot)) (ld v0 [i])))))
   192)
  ("I pointed at a number of 8 bits that is known"
   ((defconstant +p+ 100)
    (defsprite two "##......")
    (defun main ()
      (the (unsigned-byte 8) (asm (ld i +p+) (ld i two) (ld v0 [i])))))
   192)
  ("a skip that is not taken, before one instruction"
   ((defun main () (the (unsigned-byte 8) (asm (ld v0 1) (se v0 2) (ld v0 7)))))
   7))

(define-refusal-tests
  ("a skip before I is pointed where a variable says"
   ((defsprite two "##......")
    (defun f (s) (declare (type (sprite 1) s))
      (the (unsigned-byte 8) (asm (ld v0 1) (se v0 1) (ld i s) (ld v0 [i]))))
    (defun main () (f two)))
   xo-lisp:malformed-form nil "A skip goes over one instruction")
  ("a skip before an instruction that a number has to be loaded for"
   ((defconstant +e+ 5)
    (defsprite two "##......")
    (defun main ()
      (the (unsigned-byte 8) (asm (ld i two) (ld v0 1) (se v0 1) (drw +e+ +e+ 1) (ld v0 vf)))))
   xo-lisp:malformed-form nil "A skip goes over one instruction"))

(define-run-tests
  ("a skip that is taken, over one instruction"
   ((defun main () (the (unsigned-byte 8) (asm (ld v0 1) (se v0 1) (ld v0 7)))))
   1)
  ("a skip that is taken, over a label and one instruction"
   ((defun main () (the (unsigned-byte 8) (asm (ld v0 1) (se v0 1) here (ld v0 7)))))
   1))

(define-refusal-tests
  ("a skip that ends an ASM"
   ((defun main () (asm (ld v0 1) (se v0 1)) 5))
   xo-lisp:malformed-form nil "A skip can't be the last instruction")
  ("I pointed at a number less than nought"
   ((defconstant +p+ -1)
    (defun main () (asm (ld i +p+)) 1))
   xo-lisp:malformed-form nil "is not one")
  ("I pointed at what is true"
   ((defun main () (let ((p t)) (asm (ld i p))) 1))
   xo-lisp:malformed-form))

(define-refusal-tests
  ("LOAD from one variable to another"
   ((defsprite data "#......." ".#......" "..#.....")
    (defvar *a* 1) (defvar *c* 3)
    (defun main () (asm (ld i data) (load *a* *c*)) (+ *a* *c*)))
   xo-lisp:malformed-form nil "Give LOAD one variable twice")
  ("LOAD from a register to a variable"
   ((defsprite data "#......." ".#......" "..#.....")
    (defvar *a* 1)
    (defun main () (asm (ld i data) (load v0 *a*)) *a*))
   xo-lisp:malformed-form)
  ("every register up to a variable filled from memory"
   ((defsprite data "#......." ".#......" "..#.....")
    (defvar *a* 1)
    (defun main () (asm (ld i data) (ld *a* [i])) *a*))
   xo-lisp:malformed-form nil "every register from V0 to this one")
  ("every register up to a variable filled from the flags"
   ((defvar *a* 1)
    (defun main () (asm (ld *a* r)) *a*))
   xo-lisp:malformed-form)
  ("I pointed where a variable that is less than nought says"
   ((defun main () (let ((p -1)) (asm (ld i p))) 1))
   xo-lisp:malformed-form nil "and P is not one"))

(define-run-tests
  ("a variable in memory read before an ASM that fills it with LOAD"
   ((defsprite data "#.......")
    (defun go1 (f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 b)
      (+ b (the (unsigned-byte 8) (asm (ld i data) (load b b) (ld v0 1)))
         f0 f1 f2 f3 f4 f5 f6 f7 f8 f9))
    (defun main () (go1 1 1 1 1 1 1 1 1 1 1 2)))
   13)
  ("a variable read before an ASM that changes it"
   ((defvar *q* 3)
    (defun main ()
      (let ((x *q*))
        (+ x (the (unsigned-byte 8) (asm (ld x 9) (ld v0 1)))))))
   4)
  ("V0 and V1 filled from memory, with a variable in memory read after"
   ((defsprite data "#......." ".#......")
    (defvar *a* 5)
    (defun main ()
      (the (unsigned-byte 8) (asm (ld i data) (ld v1 [i]) (add v0 v1) (add v0 *a*)))))
   197))
