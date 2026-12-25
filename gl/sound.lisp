;;;; Desktop sound through OpenAL. It mixes on a thread of its own in C, so a
;;;; garbage collection can't make it stutter. macOS comes with it. Without
;;;; it, games run in silence.
(in-package #:lumen/gl)

(cffi:define-foreign-library openal
  (:darwin (:or (:framework "OpenAL") "libopenal.dylib"))
  (:unix (:or "libopenal.so.1" "libopenal.so"))
  (:windows (:or "OpenAL32.dll" "soft_oal.dll")))

(defvar *openal-loaded*
  (handler-case (progn (cffi:use-foreign-library openal) t)
    (error () nil)))

(defmacro al (name result &rest types-and-arguments)
  `(cffi:foreign-funcall ,name ,@types-and-arguments ,result))

(defconstant +al-pitch+ #x1003)
(defconstant +al-looping+ #x1007)
(defconstant +al-buffer+ #x1009)
(defconstant +al-gain+ #x100A)
(defconstant +al-source-state+ #x1010)
(defconstant +al-playing+ #x1012)
(defconstant +al-format-mono16+ #x1101)

(defclass audio ()
  ((device :initarg :device :reader audio-device)
   (context :initarg :context :reader audio-context)
   (sources :initarg :sources :reader audio-sources) ; how many can overlap
   (buffers :initform '() :accessor audio-buffers)))

(defun new-al-name (function)
  (cffi:with-foreign-object (name :unsigned-int)
    (cffi:foreign-funcall-pointer function () :int 1 :pointer name :void)
    (cffi:mem-ref name :unsigned-int)))

(defun delete-al-name (function name)
  (cffi:with-foreign-object (pointer :unsigned-int)
    (setf (cffi:mem-ref pointer :unsigned-int) name)
    (cffi:foreign-funcall-pointer function () :int 1 :pointer pointer :void)))

(defun open-audio ()
  "An AUDIO, or NIL if this computer can't play sound."
  (when *openal-loaded*
    (let ((device (al "alcOpenDevice" :pointer :pointer (cffi:null-pointer))))
      (unless (cffi:null-pointer-p device)
        (let ((context (al "alcCreateContext" :pointer :pointer device
                           :pointer (cffi:null-pointer))))
          (al "alcMakeContextCurrent" :char :pointer context)
          (make-instance
           'audio :device device :context context
                  :sources (loop repeat 16
                                 collect (new-al-name
                                          (cffi:foreign-symbol-pointer
                                           "alGenSources")))))))))

(defun close-audio (audio)
  (dolist (source (audio-sources audio))
    (al "alSourceStop" :void :unsigned-int source)
    (delete-al-name (cffi:foreign-symbol-pointer "alDeleteSources") source))
  (dolist (buffer (audio-buffers audio))
    (delete-al-name (cffi:foreign-symbol-pointer "alDeleteBuffers") buffer))
  (al "alcMakeContextCurrent" :char :pointer (cffi:null-pointer))
  (al "alcDestroyContext" :void :pointer (audio-context audio))
  (al "alcCloseDevice" :char :pointer (audio-device audio)))

(defmethod make-sound ((backend gl-backend) samples)
  (let ((audio (backend-audio backend)))
    (when audio
      (let ((buffer (new-al-name (cffi:foreign-symbol-pointer "alGenBuffers"))))
        (cffi:with-pointer-to-vector-data (pointer samples)
          (al "alBufferData" :void :unsigned-int buffer :int +al-format-mono16+
              :pointer pointer :int (* 2 (length samples)) :int +sample-rate+))
        (push buffer (audio-buffers audio))
        buffer))))

(defun source-free-p (source)
  (cffi:with-foreign-object (state :int)
    (al "alGetSourcei" :void :unsigned-int source :int +al-source-state+
        :pointer state)
    (/= (cffi:mem-ref state :int) +al-playing+)))

(defmethod play-sound ((backend gl-backend) sound
                       &key (volume 1f0) (pitch 1f0) loop)
  (let ((source (and sound
                     (find-if #'source-free-p
                              (audio-sources (backend-audio backend))))))
    (when source                        ; with 16 playing, nobody misses one
      (al "alSourcei" :void :unsigned-int source :int +al-buffer+ :int sound)
      (al "alSourcef" :void :unsigned-int source :int +al-gain+
          :float (float volume 1f0))
      (al "alSourcef" :void :unsigned-int source :int +al-pitch+
          :float (float pitch 1f0))
      ;; Said each time: the source may have gone round for another sound.
      (al "alSourcei" :void :unsigned-int source :int +al-looping+
          :int (if loop 1 0))
      (al "alSourcePlay" :void :unsigned-int source)
      t)))

(defmethod stop-sound ((backend gl-backend) sound)
  (when (and sound (backend-audio backend))
    (dolist (source (audio-sources (backend-audio backend)))
      (cffi:with-foreign-object (buffer :int)
        (al "alGetSourcei" :void :unsigned-int source :int +al-buffer+
            :pointer buffer)
        (when (and (= sound (cffi:mem-ref buffer :int))
                   (not (source-free-p source)))
          (al "alSourceStop" :void :unsigned-int source))))))

(defmethod tune-sound ((backend gl-backend) sound pitch)
  (when (and sound (backend-audio backend))
    (dolist (source (audio-sources (backend-audio backend)))
      (cffi:with-foreign-object (buffer :int)
        (al "alGetSourcei" :void :unsigned-int source :int +al-buffer+
            :pointer buffer)
        (when (and (= sound (cffi:mem-ref buffer :int))
                   (not (source-free-p source)))
          (al "alSourcef" :void :unsigned-int source :int +al-pitch+
              :float (float pitch 1f0)))))))

(defmethod free-sound ((backend gl-backend) sound)
  (let ((audio (backend-audio backend)))
    (when (and sound audio (member sound (audio-buffers audio)))
      (stop-sound backend sound)
      ;; A buffer can't be deleted while a source has it, even a stopped one.
      (dolist (source (audio-sources audio))
        (cffi:with-foreign-object (buffer :int)
          (al "alGetSourcei" :void :unsigned-int source :int +al-buffer+
              :pointer buffer)
          (when (= sound (cffi:mem-ref buffer :int))
            (al "alSourcei" :void :unsigned-int source :int +al-buffer+ :int 0))))
      (delete-al-name (cffi:foreign-symbol-pointer "alDeleteBuffers") sound)
      (setf (audio-buffers audio) (remove sound (audio-buffers audio))))))
