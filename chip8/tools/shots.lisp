;;;; Makes the pictures for the gallery page: runs each program for a while
;;;; with no window and writes what is on its screen as a PNG.
;;;;
;;;;     sbcl --script chip8/tools/shots.lisp
;;;;
;;;; The pictures go to chip8/web/shots/. They are kept in the repository, so
;;;; this is run again only when a program is added or its moment changes.
(load (merge-pathnames "../../setup.lisp" *load-truename*))
(asdf:load-asd (merge-pathnames "../chip8.asd" *load-truename*))
(asdf:load-system "chip8/game")

(defpackage #:chip8/shots (:use #:cl))
(in-package #:chip8/shots)

(defparameter *chip8* (merge-pathnames "../" (directory-namestring *load-truename*)))

;;; --- Just enough JSON to read programs.json -----------------------------

(defun read-json (stream)
  "Objects as alists with string keys, arrays as lists, true and false as T
and NIL."
  (labels ((peek () (peek-char t stream))
           (expect (char) (assert (char= char (read-char stream))))
           (value ()
             (case (peek)
               (#\{ (read-char stream)
                (loop until (char= #\} (peek))
                      collect (let ((key (text)))
                                (peek) (expect #\:)
                                (cons key (value)))
                      do (when (char= #\, (peek)) (read-char stream))
                      finally (read-char stream)))
               (#\[ (read-char stream)
                (loop until (char= #\] (peek))
                      collect (value)
                      do (when (char= #\, (peek)) (read-char stream))
                      finally (read-char stream)))
               (#\" (text))
               (t (let ((word (with-output-to-string (out)
                                (loop for char = (peek-char nil stream nil #\,)
                                      until (find char ",]} ")
                                      until (char= char #\Newline)
                                      do (write-char (read-char stream) out)))))
                    (cond ((string= word "true") t)
                          ((member word '("false" "null") :test #'string=) nil)
                          (t (parse-integer word)))))))
           (text ()
             (peek) (expect #\")
             (with-output-to-string (out)
               (loop for char = (read-char stream)
                     until (char= char #\")
                     do (write-char (if (char= char #\\) (read-char stream) char)
                                    out)))))
    (value)))

;;; --- Just enough PNG: two bits a pixel, a palette, and no compression ----

(defparameter *crc-table*
  (let ((table (make-array 256)))
    (dotimes (n 256 table)
      (let ((c n))
        (dotimes (k 8)
          (setf c (if (logbitp 0 c) (logxor #xEDB88320 (ash c -1)) (ash c -1))))
        (setf (aref table n) c)))))

(defun crc (octets)
  (let ((c #xFFFFFFFF))
    (loop for octet across octets
          do (setf c (logxor (aref *crc-table* (logand (logxor c octet) #xFF))
                             (ash c -8))))
    (logxor c #xFFFFFFFF)))

(defun adler (octets)
  (let ((a 1) (b 0))
    (loop for octet across octets
          do (setf a (mod (+ a octet) 65521)
                   b (mod (+ b a) 65521)))
    (logior (ash b 16) a)))

(defun octets (&rest parts)
  "One vector of octets from octets, vectors of them, and (:u32 n)."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer t)))
    (dolist (part parts out)
      (etypecase part
        (integer (vector-push-extend part out))
        (string (loop for char across part
                      do (vector-push-extend (char-code char) out)))
        (vector (loop for octet across part do (vector-push-extend octet out)))
        (cons (loop for shift from 24 downto 0 by 8
                    do (vector-push-extend (ldb (byte 8 shift) (second part))
                                           out)))))))

(defun chunk (name data)
  (let ((body (octets name data)))
    (octets `(:u32 ,(length data)) body `(:u32 ,(crc body)))))

(defun write-png (path width height colors pixel)
  "PIXEL is a function of x and y that gives 0 to 3, an index into COLORS,
which are lists of red, green and blue from 0 to 1. WIDTH is a multiple of
four."
  (let ((rows (octets)))
    (dotimes (y height)
      (vector-push-extend 0 rows)       ; no filter
      (loop for x from 0 below width by 4
            do (vector-push-extend
                (loop for n below 4
                      sum (ash (funcall pixel (+ x n) y) (- 6 (* 2 n))))
                rows)))
    (assert (< (length rows) 65536))    ; one stored block
    (with-open-file (out path :direction :output :if-exists :supersede
                              :element-type '(unsigned-byte 8))
      (write-sequence
       (octets #(137 80 78 71 13 10 26 10)
               (chunk "IHDR" (octets `(:u32 ,width) `(:u32 ,height) 2 3 0 0 0))
               (chunk "PLTE" (apply #'octets
                                    (loop for color in colors
                                          append (loop for part in color
                                                       collect (round (* 255 part))))))
               (chunk "IDAT" (octets #x78 #x01 1
                                     (ldb (byte 8 0) (length rows))
                                     (ldb (byte 8 8) (length rows))
                                     (ldb (byte 8 0) (lognot (length rows)))
                                     (ldb (byte 8 8) (lognot (length rows)))
                                     rows `(:u32 ,(adler rows))))
               (chunk "IEND" (octets)))
       out))))

;;; --- The pictures -------------------------------------------------------

(defparameter *moments*
  '()
  "For the programs that don't show themselves well after ten seconds: the
program's name, then what to do, in order. A number runs that many sixtieths
of a second, and (key n) holds a key for ten of them.")

(defun read-rom (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((rom (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence rom in)
      rom)))

(defun shoot (name rom platform &key speed quirks colors)
  (let* ((session (make-instance 'chip8:session :platform platform :speed speed))
         (machine (chip8:session-machine session)))
    (chip8:load-program session rom name)
    (loop for (quirk . on) in quirks
          do (chip8:set-quirk machine quirk on))
    (dolist (step (or (rest (assoc name *moments* :test #'string=)) '(600)))
      (flet ((run (frames) (loop repeat frames do (chip8:advance session))))
        (if (numberp step)
            (run step)
            (progn (chip8:set-key machine (second step) t)
                   (run 10)
                   (chip8:set-key machine (second step) nil)))))
    (when (chip8:machine-fault machine)
      (warn "~A stopped: ~A" name (chip8:machine-fault machine)))
    (let ((path (merge-pathnames (format nil "web/shots/~A.png" name) *chip8*)))
      (ensure-directories-exist path)
      (write-png path (chip8:machine-width machine) (chip8:machine-height machine)
                 ;; In the program's own colors, if it has them.
                 (or (and (= 4 (length colors))
                          (every #'chip8/game:parse-color colors)
                          (mapcar #'chip8/game:parse-color colors))
                     (coerce chip8/game::*planes* 'list))
                 (lambda (x y) (chip8:pixel machine x y)))
      (format t "~A~%" (file-namestring path)))))

(dolist (program (with-open-file (in (merge-pathnames "roms/xo-chip/programs.json"
                                                      *chip8*))
                   (read-json in)))
  (flet ((field (name) (cdr (assoc name program :test #'string=))))
    (shoot (field "id")
           (read-rom (merge-pathnames (format nil "roms/xo-chip/~A.ch8" (field "id"))
                                      *chip8*))
           :xo-chip :speed (field "speed") :quirks (field "quirks")
           :colors (field "colors"))))
(dolist (path (directory (merge-pathnames "roms/*.ch8" *chip8*)))
  (shoot (pathname-name path) (read-rom path)
         ;; The scrolling test has nothing for the original CHIP-8.
         (if (string= "8-scrolling" (pathname-name path)) :xo-chip :chip-8)))
