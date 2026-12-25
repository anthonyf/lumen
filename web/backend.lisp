;;;; Browser backend: WebGL2, called through Clysm's JS package.
(defpackage #:lumen/web
  (:use #:cl #:lumen)
  (:export #:web-backend #:run))
(in-package #:lumen/web)

;;; WebGL's constants, by value.
(defconstant +triangle-strip+ #x5)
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
(defconstant +stream-draw+ #x88E0)
(defconstant +fragment-shader+ #x8B30)
(defconstant +vertex-shader+ #x8B31)
(defconstant +compile-status+ #x8B81)
(defconstant +link-status+ #x8B82)

(defclass web-backend (backend)
  ((canvas :initarg :canvas :reader backend-canvas)
   (gl :initarg :gl :reader backend-gl)
   (max-pixel-ratio :initarg :max-pixel-ratio :reader backend-max-pixel-ratio)
   (size-location :accessor backend-size-location)
   (audio :initform nil :accessor backend-audio) ; an AudioContext, after a tap
   (sounds :initform '() :accessor backend-sounds)
   (packed :initform (make-octets 0) :accessor backend-packed)
   (gl-ms :initform 0d0 :accessor backend-gl-ms) ; time spent sending batches
   (running :initform t :accessor backend-running)))

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defun make-octets (size)
  (make-array size :element-type '(unsigned-byte 8) :initial-element 0))

;;; --- Packed sprites -----------------------------------------------------
;;;
;;; JavaScript can't look inside a Lisp float array, and Clysm has no bulk
;;; copy for floats. It has a fast one for octets. So each sprite is packed
;;; into 36 octets:
;;;
;;;   center, right, down  6 x 32-bit signed integers, in 1/256 pixel
;;;   u0 v0 u1 v1          4 x 16-bit, 0 to 1. They can't leave that range.
;;;   r g b a              4 x 8-bit, 0 to 1
;;;
;;; The shader reads the 32-bit integers as integers. Asking WebGL to turn
;;; them into floats is legal, but Metal has no such vertex format, so Safari
;;; may have to convert the buffer itself on every draw.

(defconstant +packed-sprite-size+ 36)

(defun pack-sprites (data sprites octets)
  "Pack the first SPRITES records of the float array DATA into OCTETS."
  (declare (type float-storage data) (type octets octets)
           (type (integer 0 65536) sprites)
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
               (put-lengths (&rest indices)
                 `(progn
                    ,@(loop for index in indices
                            for offset from 0 by 4
                            collect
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
                                 (put ,(+ offset 3) (ash fixed -24)))))))
               (put-uvs (&rest indices)
                 `(progn
                    ,@(loop for index in indices
                            for offset from 24 by 2
                            collect
                            `(let ((fixed (unit ,index 65535)))
                               (declare (type (unsigned-byte 16) fixed))
                               (put ,offset fixed)
                               (put ,(+ offset 1) (ash fixed -8)))))))
      (dotimes (sprite sprites)
        (put-lengths 0 1 2 3 4 5)
        (put-uvs 6 7 8 9)
        (put 32 (unit 10 255))
        (put 33 (unit 11 255))
        (put 34 (unit 12 255))
        (put 35 (unit 13 255))
        (incf from +floats-per-sprite+)
        (incf to +packed-sprite-size+))))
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

(defun init-gl (backend)
  (let* ((gl (backend-gl backend))
         (program (link-program gl)))
    (js:call gl "bindVertexArray" (js:call gl "createVertexArray"))
    (js:call gl "bindBuffer" +array-buffer+ (js:call gl "createBuffer"))
    (js:call gl "vertexAttribIPointer" 0 2 +int+ +packed-sprite-size+ 0)
    (js:call gl "vertexAttribIPointer" 1 4 +int+ +packed-sprite-size+ 8)
    (js:call gl "vertexAttribPointer" 2 4 +unsigned-short+ t
             +packed-sprite-size+ 24)
    (js:call gl "vertexAttribPointer" 3 4 +unsigned-byte+ t
             +packed-sprite-size+ 32)
    (dotimes (location 4)
      (js:call gl "enableVertexAttribArray" location)
      ;; Move on once per sprite, not once per corner.
      (js:call gl "vertexAttribDivisor" location 1))
    (js:call gl "useProgram" program)
    (setf (backend-size-location backend)
          (js:call gl "getUniformLocation" program "u_size"))
    (js:call gl "uniform1i" (js:call gl "getUniformLocation" program "u_texture") 0)
    (js:call gl "activeTexture" +texture0+)
    (js:call gl "enable" +blend+)
    (js:call gl "blendFuncSeparate" +src-alpha+ +one-minus-src-alpha+
             1 +one-minus-src-alpha+)))

;;; --- Input --------------------------------------------------------------

(defun key-name (code)
  "The keyword for a browser key code, matching the desktop names:
\"ArrowUp\" is :UP, \"KeyA\" is :A, \"Digit1\" is :1, \"Space\" is :SPACE."
  (cond ((string= code "PageUp") (return-from key-name :page-up))
        ((string= code "PageDown") (return-from key-name :page-down)))
  (flet ((after (prefix)
           (let ((n (length prefix)))
             (when (and (> (length code) n) (string= prefix code :end2 n))
               (subseq code n)))))
    (intern (string-upcase (or (after "Arrow") (after "Key") (after "Digit") code))
            '#:keyword)))

(defun listen-to-input (backend)
  (let ((window (js:global)) (canvas (backend-canvas backend)))
    ;; Browsers keep sound off until the person taps, clicks or types, and
    ;; iPhones stop it again after a call. A drag may not count, and nor does
    ;; the start of a touch, so keep trying whenever sound isn't running.
    (dolist (event '("click" "touchend" "mousedown" "keydown"))
      (js:call window "addEventListener" event
               (lambda (event)
                 (declare (ignore event))
                 (wake-audio backend)
                 nil)))
    (flet ((on (target event function)
             (js:call target "addEventListener" event
                      (lambda (event) (funcall function event) nil)))
           (pointer (event state)
             ;; Only the first finger counts.
             (when (eq t (js:get event "isPrimary"))
               (note-pointer backend (js:get event "offsetX")
                             (js:get event "offsetY") state))))
      (on window "keydown"
          (lambda (event)
            ;; A key with Control or Command is the browser's: to print, to
            ;; reload, to close the tab. The game gets neither it nor a say
            ;; in what it does.
            (unless (or (eq t (js:get event "ctrlKey"))
                        (eq t (js:get event "metaKey")))
              (let ((key (key-name (js:get event "code"))))
                ;; A held key comes again and again. Only the first is a
                ;; press; and a later one may be of a key that went down
                ;; with Control, which has been let go since.
                (unless (eq t (js:get event "repeat"))
                  (note-key backend key t))
                ;; Stop the page from scrolling under the game.
                (when (member key '(:up :down :left :right :space
                                    :page-up :page-down))
                  (js:call event "preventDefault"))))))
      (on window "keyup"
          (lambda (event) (note-key backend (key-name (js:get event "code")) nil)))
      (on window "blur"
          (lambda (event) (declare (ignore event)) (release-all backend)))
      ;; A hidden page gets no frames, so nothing would stop a sound that
      ;; goes round. Sound waits until the page is seen again.
      (on (js:global "document") "visibilitychange"
          (lambda (event)
            (declare (ignore event))
            (let ((audio (backend-audio backend)))
              (when audio
                (if (eq t (js:get (js:global "document") "hidden"))
                    (js:call audio "suspend")
                    (js:call audio "resume"))))))
      (on canvas "pointerdown"
          (lambda (event)
            ;; Keep getting moves if the pointer slides off the canvas.
            (js:call canvas "setPointerCapture" (js:get event "pointerId"))
            (pointer event :down)))
      (on canvas "wheel"
          (lambda (event)
            ;; deltaMode 0 counts pixels, of which a line is some 40 here;
            ;; 1 counts lines; 2 counts pages, the height of the canvas.
            (let ((delta (js:get event "deltaY"))
                  (mode (js:get event "deltaMode")))
              (when (realp delta)
                (note-scroll backend
                             (cond ((eql 0 mode) (/ delta 40f0))
                                   ((eql 2 mode)
                                    (* delta (/ (js:get canvas "clientHeight")
                                                40f0)))
                                   (t delta)))))
            (js:call event "preventDefault")))
      (on canvas "pointermove" (lambda (event) (pointer event :moved)))
      (on canvas "pointerup" (lambda (event) (pointer event :up)))
      (on canvas "pointercancel" (lambda (event) (pointer event :up))))))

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
             width height)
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
         (clock (js:global "performance"))
         (sprites (batch-sprites batch))
         (full-size (* +packed-sprite-size+ (batch-capacity batch))))
    (when (< (length (backend-packed backend)) full-size)
      (setf (backend-packed backend) (make-octets full-size)))
    (pack-sprites (batch-data batch) sprites (backend-packed backend))
    (let ((octets (js:from-octets (backend-packed backend)
                                  :end (* +packed-sprite-size+ sprites)))
          (start (js:call clock "now")))
      (js:call gl "bindTexture" +texture-2d+ (texture-id texture))
      ;; A fresh buffer each time, so the GPU never has to be waited for.
      (js:call gl "bufferData" +array-buffer+ octets +stream-draw+)
      (js:call gl "drawArraysInstanced" +triangle-strip+ 0 4 sprites)
      (incf (backend-gl-ms backend) (- (js:call clock "now") start)))))

;;; Sound

(defun samples-octets (samples)
  "Little-endian, as Int16Array has them on every machine with a browser."
  (declare (type samples samples))
  (let ((octets (make-octets (* 2 (length samples)))))
    (dotimes (i (length samples) octets)
      (let ((sample (aref samples i)))
        (setf (aref octets (* 2 i)) (logand sample 255)
              (aref octets (1+ (* 2 i))) (logand (ash sample -8) 255))))))

(defstruct web-sound
  samples
  buffer
  ;; For each time it is playing: (the browser's source . when it ends).
  (playing '()))

(defun load-sound (backend sound)
  "Give SOUND a buffer that the browser can play."
  (let* ((samples (web-sound-samples sound))
         (buffer (js:call (backend-audio backend) "createBuffer"
                          1 (length samples) +sample-rate+))
         (integers (js:new (js:global "Int16Array")
                           (js:get (js:from-octets (samples-octets samples))
                                   "buffer"))))
    (js:call (js:call buffer "getChannelData" 0) "set"
             (js:call (js:global "Float32Array") "from" integers
                      (lambda (sample &rest ignore)
                        (declare (ignore ignore))
                        (/ sample 32768d0))))
    (setf (web-sound-buffer sound) buffer)))

(defun wake-audio (backend)
  "Start sound, or start it again. Call this from a tap, click or key event."
  (unless (backend-audio backend)
    ;; Made here rather than when the page loads, because Safari is surest to
    ;; allow sound from a context that a tap created.
    (let ((audio (js:new (js:global "AudioContext"))))
      (setf (backend-audio backend) audio)
      (js:set (js:global) "lumenAudio" audio) ; for the page's sound test
      (dolist (sound (backend-sounds backend))
        (load-sound backend sound))
      (js:set (js:global) "lumenTestSound"
              (js:to-js (lambda ()
                          (play-sound backend (first (last (backend-sounds backend))))
                          nil)))))
  (let ((audio (backend-audio backend)))
    (unless (equal "running" (js:get audio "state"))
      (js:call audio "resume"))))

(defmethod make-sound ((backend web-backend) samples)
  (let ((sound (make-web-sound :samples samples)))
    (push sound (backend-sounds backend))
    (when (backend-audio backend)
      (load-sound backend sound))
    sound))

(defmethod play-sound ((backend web-backend) sound
                       &key (volume 1f0) (pitch 1f0) loop)
  (let ((audio (backend-audio backend)))
    ;; While sound is off, starting one would only save it up for later.
    (when (and sound audio (equal "running" (js:get audio "state")))
      (let ((source (js:call audio "createBufferSource"))
            (gain (js:call audio "createGain")))
        (js:set source "buffer" (web-sound-buffer sound))
        (when loop (js:set source "loop" t))
        (js:set (js:get source "playbackRate") "value" pitch)
        (js:set (js:get gain "gain") "value" volume)
        (js:call source "connect" gain)
        (js:call gain "connect" (js:get audio "destination"))
        (js:call source "start")
        ;; Remember it for STOP-SOUND, and forget those that have ended.
        (let ((now (js:get audio "currentTime")))
          (setf (web-sound-playing sound)
                (cons (cons source
                            (if loop
                                most-positive-fixnum ; it doesn't end
                                (+ now (/ (length (web-sound-samples sound))
                                          (* pitch +sample-rate+)))))
                      (remove-if (lambda (playing) (< (cdr playing) now))
                                 (web-sound-playing sound)))))
        t))))

(defmethod stop-sound ((backend web-backend) sound)
  (when sound
    (dolist (playing (web-sound-playing sound))
      (js:call (car playing) "stop"))
    (setf (web-sound-playing sound) '()))
  nil)

(defmethod tune-sound ((backend web-backend) sound pitch)
  (when sound
    (dolist (playing (web-sound-playing sound))
      (js:set (js:get (car playing) "playbackRate") "value" pitch)))
  nil)

(defmethod free-sound ((backend web-backend) sound)
  (when sound
    (stop-sound backend sound)
    (setf (backend-sounds backend) (remove sound (backend-sounds backend))
          (web-sound-buffer sound) nil))
  nil)

(defmethod quit ((backend web-backend))
  (setf (backend-running backend) nil))

(defmethod present ((backend web-backend))
  ;; The browser shows the canvas by itself when the frame function returns.
  nil)

(defun report (frames seconds busy-ms gl-ms)
  "Leave the last second's figures where the page can show them."
  (js:set (js:global) "lumenStats"
          (js:object "fps" (/ frames seconds) "lispMs" (/ (- busy-ms gl-ms) frames)
                     "glMs" (/ gl-ms frames))))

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
                 (report frames total busy (backend-gl-ms backend))
                 (setf (backend-gl-ms backend) 0d0)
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
    (listen-to-input backend)
    (start game backend)
    backend))
