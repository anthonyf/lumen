;;;; Browser backend: WebGL2, called through Clysm's JS package.
(defpackage #:lumen/web
  (:use #:cl #:lumen)
  (:export #:web-backend #:run))
(in-package #:lumen/web)

;;; WebGL's constants, by value.
(defconstant +triangles+ #x4)
(defconstant +src-alpha+ #x302)
(defconstant +one-minus-src-alpha+ #x303)
(defconstant +blend+ #xBE2)
(defconstant +texture-2d+ #xDE1)
(defconstant +unsigned-byte+ #x1401)
(defconstant +unsigned-short+ #x1403)
(defconstant +int+ #x1404)
(defconstant +rgba+ #x1908)
(defconstant +nearest+ #x2600)
(defconstant +mag-filter+ #x2800)
(defconstant +min-filter+ #x2801)
(defconstant +wrap-s+ #x2802)
(defconstant +wrap-t+ #x2803)
(defconstant +color-buffer-bit+ #x4000)
(defconstant +rgba8+ #x8058)
(defconstant +clamp-to-edge+ #x812F)
(defconstant +texture0+ #x84C0)
(defconstant +array-buffer+ #x8892)
(defconstant +element-array-buffer+ #x8893)
(defconstant +stream-draw+ #x88E0)
(defconstant +static-draw+ #x88E4)
(defconstant +fragment-shader+ #x8B30)
(defconstant +vertex-shader+ #x8B31)
(defconstant +compile-status+ #x8B81)
(defconstant +link-status+ #x8B82)

(defclass web-backend ()
  ((canvas :initarg :canvas :reader backend-canvas)
   (gl :initarg :gl :reader backend-gl)
   (max-pixel-ratio :initarg :max-pixel-ratio :reader backend-max-pixel-ratio)
   (size-location :accessor backend-size-location)
   (packed :initform (make-octets 0) :accessor backend-packed)
   (keys :initform (make-hash-table) :reader backend-keys)
   (running :initform t :accessor backend-running)))

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defun make-octets (size)
  (make-array size :element-type '(unsigned-byte 8) :initial-element 0))

;;; --- Packed vertices ----------------------------------------------------
;;;
;;; JavaScript can't look inside a Lisp float array, and Clysm has no bulk
;;; copy for floats. It has a fast one for octets. So each vertex is packed
;;; into 16 octets, half the size of the float version:
;;;
;;;   x y      2 x 32-bit signed integers, in 1/256 pixel
;;;   u v      2 x 16-bit, 0 to 1. Texture coordinates can't leave that range.
;;;   r g b a  4 x 8-bit, 0 to 1

(defconstant +packed-vertex-size+ 16)

(defun pack-vertices (data quads octets)
  "Pack the first QUADS quads of the float array DATA into OCTETS."
  (declare (type vertex-storage data) (type octets octets)
           (type (integer 0 16384) quads)
           (optimize (speed 3) (safety 0)))
  (let ((from 0) (to 0))
    (declare (type (integer 0 10000000) from to))
    (macrolet ((unit (index scale)      ; 0..1 -> 0..SCALE, clamped
                 `(let ((value (vref data (+ from ,index))))
                    (declare (type single-float value))
                    (cond ((<= value 0f0) 0)
                          ((>= value 1f0) ,scale)
                          (t (truncate (+ (* (the (single-float 0f0 1f0) value)
                                             ,(float scale 1f0))
                                          0.5f0))))))
               (put (offset value)
                 `(setf (aref octets (+ to ,offset)) (logand ,value 255)))
               (put-position (index offset)
                 `(let ((value (vref data (+ from ,index))))
                    (declare (type single-float value))
                    (let ((fixed (truncate
                                  (* (the (single-float -1f6 1f6)
                                          (max -1f6 (min 1f6 value)))
                                     256f0))))
                      (declare (type (signed-byte 32) fixed))
                      (put ,offset fixed)
                      (put ,(+ offset 1) (ash fixed -8))
                      (put ,(+ offset 2) (ash fixed -16))
                      (put ,(+ offset 3) (ash fixed -24)))))
               (put-uv (index offset)
                 `(let ((fixed (unit ,index 65535)))
                    (declare (type (unsigned-byte 16) fixed))
                    (put ,offset fixed)
                    (put ,(+ offset 1) (ash fixed -8)))))
      (dotimes (vertex (* 4 quads))
        (put-position 0 0)
        (put-position 1 4)
        (put-uv 2 8)
        (put-uv 3 10)
        (put 12 (unit 4 255))
        (put 13 (unit 5 255))
        (put 14 (unit 6 255))
        (put 15 (unit 7 255))
        (incf from +floats-per-vertex+)
        (incf to +packed-vertex-size+))))
  octets)

;;; --- WebGL setup --------------------------------------------------------

(defun compile-shader (gl type source)
  (let ((shader (js:call gl "createShader" type)))
    (js:call gl "shaderSource" shader source)
    (js:call gl "compileShader" shader)
    (unless (eq t (js:call gl "getShaderParameter" shader +compile-status+))
      (error "Shader failed to compile:~%~A"
             (js:call gl "getShaderInfoLog" shader)))
    shader))

(defun link-program (gl)
  (let ((program (js:call gl "createProgram")))
    (js:call gl "attachShader" program
             (compile-shader gl +vertex-shader+ (sprite-shader :vertex :webgl2)))
    (js:call gl "attachShader" program
             (compile-shader gl +fragment-shader+
                             (sprite-shader :fragment :webgl2)))
    (js:call gl "linkProgram" program)
    (unless (eq t (js:call gl "getProgramParameter" program +link-status+))
      (error "Shader link failed:~%~A" (js:call gl "getProgramInfoLog" program)))
    program))

(defun quad-indices (quads)
  "Little-endian 16-bit indices, 0 1 2 and 2 3 0 for each quad."
  (let ((octets (make-octets (* 12 quads))) (i 0))
    (dotimes (quad quads octets)
      (dolist (offset '(0 1 2 2 3 0))
        (let ((index (+ (* 4 quad) offset)))
          (setf (aref octets i) (logand index 255)
                (aref octets (+ i 1)) (ash index -8))
          (incf i 2))))))

(defun init-gl (backend)
  (let* ((gl (backend-gl backend))
         (program (link-program gl)))
    (js:call gl "bindVertexArray" (js:call gl "createVertexArray"))
    (js:call gl "bindBuffer" +array-buffer+ (js:call gl "createBuffer"))
    (js:call gl "bindBuffer" +element-array-buffer+ (js:call gl "createBuffer"))
    (js:call gl "bufferData" +element-array-buffer+
             (js:from-octets (quad-indices 16384)) +static-draw+)
    ;; Integers arrive in the shader as floats: positions in 1/256 pixel
    ;; (u_size is scaled to match), the rest normalized to 0..1.
    (loop for (location size type normalized offset)
            in `((0 2 ,+int+ :false 0)
                 (1 2 ,+unsigned-short+ t 8)
                 (2 4 ,+unsigned-byte+ t 12))
          do (js:call gl "enableVertexAttribArray" location)
             (js:call gl "vertexAttribPointer" location size type normalized
                      +packed-vertex-size+ offset))
    (js:call gl "useProgram" program)
    (setf (backend-size-location backend)
          (js:call gl "getUniformLocation" program "u_size"))
    (js:call gl "uniform1i" (js:call gl "getUniformLocation" program "u_texture") 0)
    (js:call gl "activeTexture" +texture0+)
    (js:call gl "enable" +blend+)
    (js:call gl "blendFuncSeparate" +src-alpha+ +one-minus-src-alpha+
             1 +one-minus-src-alpha+)))

;;; --- Keyboard -----------------------------------------------------------

(defun key-name (code)
  "The keyword for a browser key code, matching the desktop names:
\"ArrowUp\" is :UP, \"KeyA\" is :A, \"Digit1\" is :1, \"Space\" is :SPACE."
  (flet ((after (prefix)
           (let ((n (length prefix)))
             (when (and (> (length code) n) (string= prefix code :end2 n))
               (subseq code n)))))
    (intern (string-upcase (or (after "Arrow") (after "Key") (after "Digit") code))
            '#:keyword)))

(defun listen-to-keys (backend)
  (let ((window (js:global)) (keys (backend-keys backend)))
    (js:call window "addEventListener" "keydown"
             (lambda (event)
               (let ((key (key-name (js:get event "code"))))
                 (setf (gethash key keys) t)
                 ;; Stop the page from scrolling under the game.
                 (when (member key '(:up :down :left :right :space))
                   (js:call event "preventDefault")))))
    (js:call window "addEventListener" "keyup"
             (lambda (event)
               (remhash (key-name (js:get event "code")) keys)))
    ;; Key-up events are lost while another window has focus.
    (js:call window "addEventListener" "blur"
             (lambda (event) (declare (ignore event)) (clrhash keys)))))

;;; --- Protocol -----------------------------------------------------------

(defmethod begin-frame ((backend web-backend))
  (let* ((gl (backend-gl backend))
         (canvas (backend-canvas backend))
         (width (max 1 (js:get canvas "clientWidth")))
         (height (max 1 (js:get canvas "clientHeight")))
         (ratio (min (js:get (js:global) "devicePixelRatio")
                     (backend-max-pixel-ratio backend)))
         (pixel-width (round (* width ratio)))
         (pixel-height (round (* height ratio))))
    ;; Setting the size clears the canvas, so only do it on a change.
    (unless (and (eql pixel-width (js:get canvas "width"))
                 (eql pixel-height (js:get canvas "height")))
      (js:set canvas "width" pixel-width)
      (js:set canvas "height" pixel-height))
    (js:call gl "viewport" 0 0 pixel-width pixel-height)
    (js:call gl "uniform2f" (backend-size-location backend)
             (* 256 width) (* 256 height))
    (values (float width 1f0) (float height 1f0))))

(defmethod clear-screen ((backend web-backend) r g b)
  (let ((gl (backend-gl backend)))
    (js:call gl "clearColor" r g b 1)
    (js:call gl "clear" +color-buffer-bit+)))

(defmethod make-texture ((backend web-backend) width height pixels)
  (let* ((gl (backend-gl backend))
         (id (js:call gl "createTexture")))
    (js:call gl "bindTexture" +texture-2d+ id)
    (loop for (name value) in `((,+min-filter+ ,+nearest+)
                                (,+mag-filter+ ,+nearest+)
                                (,+wrap-s+ ,+clamp-to-edge+)
                                (,+wrap-t+ ,+clamp-to-edge+))
          do (js:call gl "texParameteri" +texture-2d+ name value))
    (js:call gl "texImage2D" +texture-2d+ 0 +rgba8+ width height 0
             +rgba+ +unsigned-byte+ (js:from-octets pixels))
    (new-texture :id id :width width :height height)))

(defmethod delete-texture ((backend web-backend) texture)
  (js:call (backend-gl backend) "deleteTexture" (texture-id texture)))

(defmethod draw-batch ((backend web-backend) texture batch)
  (let* ((gl (backend-gl backend))
         (quads (batch-quads batch))
         (full-size (* 4 +packed-vertex-size+ (batch-capacity batch))))
    (when (< (length (backend-packed backend)) full-size)
      (setf (backend-packed backend) (make-octets full-size)))
    (pack-vertices (batch-data batch) quads (backend-packed backend))
    (js:call gl "bindTexture" +texture-2d+ (texture-id texture))
    ;; A fresh buffer each time, so the GPU never has to be waited for.
    (js:call gl "bufferData" +array-buffer+
             (js:from-octets (backend-packed backend)
                             :end (* 4 +packed-vertex-size+ quads))
             +stream-draw+)
    (js:call gl "drawElements" +triangles+ (* 6 quads) +unsigned-short+ 0)))

(defmethod key-down-p ((backend web-backend) key)
  (values (gethash key (backend-keys backend))))

(defmethod quit ((backend web-backend))
  (setf (backend-running backend) nil))

(defmethod present ((backend web-backend))
  ;; The browser shows the canvas by itself when the frame function returns.
  nil)

(defun report (frames seconds busy-ms)
  "Leave the last second's figures where the page can show them."
  (js:set (js:global) "lumenStats"
          (js:object "fps" (/ frames seconds) "cpuMs" (/ busy-ms frames))))

(defmethod run-loop ((backend web-backend) frame-fn)
  (let ((clock (js:global "performance"))
        (previous nil) (total 0d0) (busy 0d0) (frames 0)
        (callback nil))
    (flet ((tick (now)
             (let* ((now (float now 1d0))
                    (elapsed (if previous (/ (- now previous) 1000d0) 0d0))
                    (start (js:call clock "now")))
               (setf previous now)
               (funcall frame-fn (float elapsed 1f0))
               (incf busy (- (js:call clock "now") start))
               (incf frames)
               (incf total elapsed)
               (when (>= total 1d0)
                 (report frames total busy)
                 (setf total 0d0 busy 0d0 frames 0)))
             (when (backend-running backend)
               (js:call (js:global) "requestAnimationFrame" callback))
             nil))
      ;; Converted once, so there's no new JavaScript function every frame.
      (setf callback (js:to-js #'tick))
      (js:call (js:global) "requestAnimationFrame" callback)
      nil)))

(defun run (game &key (canvas "lumen") (max-pixel-ratio 2))
  "Run GAME on the page's canvas whose id is CANVAS. Returns at once; the
browser calls back for each frame.

MAX-PIXEL-RATIO limits how many real pixels are drawn per CSS pixel, each
way. Many phones have 3, which means 9 pixels where 2 would mean 4: a lot of
GPU work for detail that's hard to see."
  (let* ((element (or (js:call (js:global "document") "getElementById" canvas)
                      (error "The page has no canvas with id ~S." canvas)))
         (gl (or (js:call element "getContext" "webgl2")
                 (error "This browser has no WebGL2.")))
         (backend (make-instance 'web-backend :canvas element :gl gl
                                               :max-pixel-ratio max-pixel-ratio)))
    (init-gl backend)
    (listen-to-keys backend)
    (start game backend)
    backend))
