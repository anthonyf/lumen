;;;; Desktop backend: GLFW for the window and keyboard, OpenGL 3.3 core for
;;;; drawing.
(defpackage #:lumen/gl
  (:use #:cl #:lumen)
  (:export #:gl-backend #:run #:save-screenshot
           #:backend-average-ms #:backend-worst-ms))
(in-package #:lumen/gl)

(defclass gl-backend (backend)
  ((title :initarg :title :reader backend-title)
   (max-frames :initarg :max-frames :initform nil :reader backend-max-frames)
   (program :accessor backend-program)
   (size-location :accessor backend-size-location)
   (vao :accessor backend-vao)
   (vbo :accessor backend-vbo)
   (audio :initform nil :accessor backend-audio) ; see sound.lisp
   ;; frame times over the last second, in milliseconds
   (average-ms :initform 0f0 :accessor backend-average-ms)
   (worst-ms :initform 0f0 :accessor backend-worst-ms)))

;;; --- Shaders ------------------------------------------------------------

(defun compile-shader (type source)
  (let ((shader (gl:create-shader type)))
    (gl:shader-source shader source)
    (gl:compile-shader shader)
    (unless (gl:get-shader shader :compile-status)
      (error "~A failed to compile:~%~A" type (gl:get-shader-info-log shader)))
    shader))

(defun link-program (vertex-source fragment-source)
  (let ((vs (compile-shader :vertex-shader vertex-source))
        (fs (compile-shader :fragment-shader fragment-source))
        (program (gl:create-program)))
    (gl:attach-shader program vs)
    (gl:attach-shader program fs)
    (gl:link-program program)
    (unless (gl:get-program program :link-status)
      (error "Shader link failed:~%~A" (gl:get-program-info-log program)))
    (gl:delete-shader vs)
    (gl:delete-shader fs)
    program))

;;; --- Buffers ------------------------------------------------------------

(defconstant +float-bytes+ 4)

(defun init-gl (backend)
  (let ((program (link-program (sprite-shader :vertex :gl33)
                               (sprite-shader :fragment :gl33)))
        (stride (* +floats-per-sprite+ +float-bytes+)))
    (setf (backend-program backend) program
          (backend-size-location backend)
          (gl:get-uniform-location program "u_size")
          (backend-vao backend) (gl:gen-vertex-array)
          (backend-vbo backend) (gl:gen-buffer))
    (gl:bind-vertex-array (backend-vao backend))
    (gl:bind-buffer :array-buffer (backend-vbo backend))
    (loop for (location size offset) in '((0 2 0) (1 4 2) (2 4 6) (3 4 10))
          do (gl:enable-vertex-attrib-array location)
             (gl:vertex-attrib-pointer location size :float nil stride
                                       (* offset +float-bytes+))
             ;; Move on once per sprite, not once per corner.
             (%gl:vertex-attrib-divisor location 1))
    (gl:use-program program)
    (gl:uniformi (gl:get-uniform-location program "u_texture") 0)
    (gl:active-texture :texture0)
    (gl:enable :blend)
    (gl:blend-func-separate :src-alpha :one-minus-src-alpha
                            :one :one-minus-src-alpha)))

(defun shutdown-gl (backend)
  (gl:delete-buffers (list (backend-vbo backend)))
  (gl:delete-vertex-arrays (list (backend-vao backend)))
  (gl:delete-program (backend-program backend)))

;;; --- Input --------------------------------------------------------------

(defvar *backend* nil
  "The running backend. GLFW's callbacks are C functions, so they can't be
given it any other way.")

(glfw:def-key-callback on-key (window key scancode action mods)
  (declare (ignore window scancode mods))
  (note-key *backend* key (not (eq action :release))))

(glfw:def-mouse-button-callback on-mouse-button (window button action mods)
  (declare (ignore window mods))
  (when (member button '(:1 :left))
    (note-pointer *backend* (pointer-x *backend*) (pointer-y *backend*)
                  (if (eq action :release) :up :down))))

(glfw:def-cursor-pos-callback on-cursor-move (window x y)
  (declare (ignore window))
  (note-pointer *backend* x y))

(glfw:def-scroll-callback on-scroll (window x y)
  (declare (ignore window x))
  ;; GLFW counts up for a wheel turned away from you, which moves back.
  (note-scroll *backend* (- y)))

(glfw:def-window-focus-callback on-focus (window focused)
  (declare (ignore window))
  (unless focused (release-all *backend*)))

(defun listen-to-input ()
  (glfw:set-key-callback 'on-key)
  (glfw:set-mouse-button-callback 'on-mouse-button)
  (glfw:set-cursor-position-callback 'on-cursor-move)
  (glfw:set-scroll-callback 'on-scroll)
  (glfw:set-window-focus-callback 'on-focus))

;;; --- Protocol -----------------------------------------------------------

(defmethod begin-frame ((backend gl-backend))
  ;; The viewport is in real pixels but the game draws in window units, so
  ;; high-DPI screens work without the game knowing.
  (destructuring-bind (fb-width fb-height) (glfw:get-framebuffer-size)
    (gl:viewport 0 0 fb-width fb-height))
  (destructuring-bind (width height) (glfw:get-window-size)
    ;; A minimized window can report 0x0.
    (let ((width (float (max 1 width) 1f0))
          (height (float (max 1 height) 1f0)))
      (gl:uniformf (backend-size-location backend) width height)
      (values width height))))

(defmethod clear-screen ((backend gl-backend) r g b)
  (gl:clear-color r g b 1f0)
  (gl:clear :color-buffer-bit))

(defmethod make-texture ((backend gl-backend) width height pixels)
  (let ((id (gl:gen-texture)))
    (gl:bind-texture :texture-2d id)
    (gl:tex-parameter :texture-2d :texture-min-filter :nearest)
    (gl:tex-parameter :texture-2d :texture-mag-filter :nearest)
    (gl:tex-parameter :texture-2d :texture-wrap-s :clamp-to-edge)
    (gl:tex-parameter :texture-2d :texture-wrap-t :clamp-to-edge)
    (cffi:with-pointer-to-vector-data (pointer pixels)
      (gl:tex-image-2d :texture-2d 0 :rgba8 width height 0
                       :rgba :unsigned-byte pointer))
    (new-texture :id id :width width :height height)))

(defmethod delete-texture ((backend gl-backend) texture)
  (gl:delete-texture (texture-id texture)))

(defmethod draw-batch ((backend gl-backend) texture batch)
  (let ((data (batch-data batch))
        (sprites (batch-sprites batch)))
    (declare (type float-storage data) (type fixnum sprites))
    (gl:bind-texture :texture-2d (texture-id texture))
    ;; A fresh buffer each time, so the driver needn't wait for the GPU to
    ;; finish with the last one. The Lisp array stays pinned during the copy.
    (cffi:with-pointer-to-vector-data (pointer data)
      (%gl:buffer-data :array-buffer
                       (* sprites +floats-per-sprite+ +float-bytes+)
                       pointer :stream-draw))
    (%gl:draw-arrays-instanced :triangle-strip 0 4 sprites)))

(defmethod quit ((backend gl-backend))
  (glfw:set-window-should-close))

(defmethod present ((backend gl-backend))
  (glfw:swap-buffers)
  (glfw:poll-events))

(defmethod run-loop ((backend gl-backend) frame-fn)
  (let ((previous (%glfw:get-time))
        (total 0d0) (worst 0d0) (frames 0) (all-frames 0))
    (declare (type double-float previous total worst)
             (type fixnum frames all-frames))
    (loop until (or (glfw:window-should-close-p)
                    (and (backend-max-frames backend)
                         (>= all-frames (backend-max-frames backend))))
          do (let* ((now (%glfw:get-time))
                    (elapsed (- now previous)))
               (declare (type double-float now elapsed))
               (setf previous now)
               (funcall frame-fn (float elapsed 1f0))
               (incf all-frames)
               (incf frames)
               (incf total elapsed)
               (setf worst (max worst elapsed))
               (when (>= total 1d0)
                 (setf (backend-average-ms backend)
                       (float (/ (* 1000 total) frames) 1f0)
                       (backend-worst-ms backend) (float (* 1000 worst) 1f0)
                       total 0d0 worst 0d0 frames 0)
                 (glfw:set-window-title
                  (format nil "~A | avg ~,1F ms, worst ~,1F ms"
                          (backend-title backend)
                          (backend-average-ms backend)
                          (backend-worst-ms backend))))))))

;;; --- Entry points -------------------------------------------------------

(defun run (game &key (width 960) (height 540) (title "lumen") (vsync t)
                   max-frames)
  "Open a window and run GAME until it's closed. Returns the backend, whose
frame times can still be read. MAX-FRAMES stops early, for automated tests."
  (let* ((backend (make-instance 'gl-backend :title title
                                             :max-frames max-frames))
         (*backend* backend))
    ;; GPU drivers do float math that SBCL would otherwise trap on.
    (float-features:with-float-traps-masked t
      (glfw:with-init-window (:width width :height height :title title
                              :context-version-major 3
                              :context-version-minor 3
                              :opengl-profile :opengl-core-profile
                              :opengl-forward-compat t)
        (setf %gl:*gl-get-proc-address* #'%glfw:get-proc-address)
        (%glfw:swap-interval (if vsync 1 0))
        (init-gl backend)
        (listen-to-input)
        (setf (backend-audio backend) (open-audio))
        (unwind-protect (start game backend)
          (when (backend-audio backend)
            (close-audio (backend-audio backend)))
          (shutdown-gl backend))))
    backend))

(defun save-screenshot (path)
  "Write what has been drawn so far this frame to PATH as a binary PPM image.
Flush the batch first. Slow; meant for debugging."
  (destructuring-bind (width height) (glfw:get-framebuffer-size)
    (let ((pixels (make-array (* 4 width height)
                              :element-type '(unsigned-byte 8))))
      (cffi:with-pointer-to-vector-data (pointer pixels)
        (%gl:read-pixels 0 0 width height :rgba :unsigned-byte pointer))
      (with-open-file (out path :direction :output :if-exists :supersede
                                :element-type '(unsigned-byte 8))
        (loop for char across (format nil "P6~%~D ~D~%255~%" width height)
              do (write-byte (char-code char) out))
        ;; OpenGL's first row is the bottom one.
        (loop for y from (1- height) downto 0
              do (dotimes (x width)
                   (let ((i (* 4 (+ x (* y width)))))
                     (write-sequence pixels out :start i :end (+ i 3)))))))
    path))
