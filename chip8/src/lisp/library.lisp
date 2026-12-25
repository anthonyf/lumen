;;;; The functions that reach the machine: the screen, the keys, the timers
;;;; and the rest. They are written in the language itself, with ASM, and
;;;; most are inline, so a call is the instructions shown and no more.
(in-package #:xo-lisp)

(setf *library*
      '((defsprite %pixel "#.......")

        ;; The screen.
        (declaim (inline clear-screen))
        (defun clear-screen ()
          (%all-planes)
          (asm (cls)))

        (declaim (inline draw))
        (defun draw (sprite x y)
          (%plane (if (= 2 (sprite-planes sprite)) 3 1))
          (the boolean
               (asm (ld i sprite)
                    (drw x y (if (sprite-large-p sprite) 0 (sprite-rows sprite)))
                    (ld v0 vf))))

        (declaim (inline draw-on))
        (defun draw-on (planes sprite x y)
          (%plane planes)
          (the boolean
               (if (= planes 3)
                   ;; With both planes the machine reads a drawing for each,
                   ;; and a sprite of one colour has one: draw it twice.
                   (asm (plane 1)
                        (ld i sprite)
                        (drw x y (if (sprite-large-p sprite) 0 (sprite-rows sprite)))
                        (ld v0 vf)
                        (plane 2)
                        (ld i sprite)
                        (drw x y (if (sprite-large-p sprite) 0 (sprite-rows sprite)))
                        (or v0 vf)
                        (plane 3))
                   (asm (ld i sprite)
                        (drw x y (if (sprite-large-p sprite) 0 (sprite-rows sprite)))
                        (ld v0 vf)))))

        (declaim (inline draw-pixel))
        (defun draw-pixel (x y) (draw %pixel x y))

        (declaim (inline draw-digit))
        (defun draw-digit (n x y)
          (%plane 1)
          (the boolean (asm (ld f n) (drw x y 5) (ld v0 vf))))

        (declaim (inline draw-big-digit))
        (defun draw-big-digit (n x y)
          (%plane 1)
          (the boolean (asm (ld hf n) (drw x y 10) (ld v0 vf))))

        (declaim (inline high-resolution low-resolution))
        (defun high-resolution () (asm (high)))
        (defun low-resolution () (asm (low)))

        (declaim (inline scroll-down scroll-up scroll-left scroll-right))
        (defun scroll-down (n) (%all-planes) (asm (scd n)))
        (defun scroll-up (n) (%all-planes) (asm (scu n)))
        (defun scroll-left () (%all-planes) (asm (scl)))
        (defun scroll-right () (%all-planes) (asm (scr)))

        ;; The keys.
        (declaim (inline key-down-p))
        (defun key-down-p (key)
          (the boolean
               (asm (ld v0 1)
                    (skp key)
                    (ld v0 0))))

        (declaim (inline wait-for-key))
        (defun wait-for-key ()
          (the (unsigned-byte 8) (asm (ld v0 k))))

        ;; The timers.
        (declaim (inline delay-timer))
        (defun delay-timer ()
          (the (unsigned-byte 8) (asm (ld v0 dt))))

        (declaim (inline (setf delay-timer)))
        (defun (setf delay-timer) (n)
          (asm (ld dt n)))

        (defun wait (n)
          (declare (type (unsigned-byte 8) n))
          (asm (ld dt n)
               again
               (ld v0 dt)
               (se v0 0)
               (jp again)))

        ;; Sound.
        (declaim (inline buzz stop-sound))
        (defun buzz (n) (asm (ld st n)))
        (defun stop-sound () (asm (ld v0 0) (ld st v0)))

        (declaim (inline (setf pitch)))
        (defun (setf pitch) (p) (asm (pitch p)))

        ;; The rest.
        (declaim (inline random-bits))
        (defun random-bits (mask)
          (the (unsigned-byte 8) (asm (rnd v0 mask))))

        (declaim (inline random))
        (defun random (n)
          (if (= 0 (logand n (- n 1)))
              (random-bits (- n 1))
              (let ((r (random-bits (%mask n))))
                (loop (when (< r n) (return r))
                      (setq r (random-bits (%mask n)))))))

        (declaim (inline exit))
        (defun exit () (asm (exit)))

        ;; Lists. These are inline, so each use is made for the type of the
        ;; list it is given, and a function given to one is put in place.
        (declaim (inline length nth last mapc reduce count-if some every member
                         reverse nreverse mapcar))

        (defun length (list)
          (let ((count 0))
            (dolist (each list) (incf count))
            count))

        (defun nth (n list)
          (let ((cell list))
            (dotimes (i n) (setq cell (cdr cell)))
            (car cell)))

        (defun last (list)
          (let ((cell list))
            (loop (when (null (cdr cell)) (return cell))
                  (setq cell (cdr cell)))))

        (defun mapc (function list)
          (dolist (each list) (funcall function each)))

        (defun reduce (function list initial)
          (let ((result initial))
            (dolist (each list) (setq result (funcall function result each)))
            result))

        (defun count-if (predicate list)
          (let ((count 0))
            (dolist (each list) (when (funcall predicate each) (incf count)))
            count))

        (defun some (predicate list)
          (dolist (each list nil)
            (when (funcall predicate each) (return t))))

        (defun every (predicate list)
          (dolist (each list t)
            (unless (funcall predicate each) (return nil))))

        (defun member (item list)
          (let ((cell list))
            (loop (when (null cell) (return cell))
                  (when (= item (car cell)) (return cell))
                  (setq cell (cdr cell)))))

        (defun nreverse (list)
          (declare (owned list))
          (let ((result nil))
            (loop (when (null list) (return))
                  (push (pop list) result))
            (move result)))

        (defun reverse (list)
          (let ((result nil))
            (dolist (each list) (push each result))
            (move result)))

        (defun mapcar (function list)
          (let ((result nil))
            (dolist (each list) (push (funcall function each) result))
            (nreverse (move result))))))
