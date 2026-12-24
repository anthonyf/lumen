;;;; Portable core: no CFFI, no OpenGL. Keep it that way so it can also
;;;; be compiled for the browser later.
(asdf:defsystem "lumen"
  :license "MIT"
  :description "Small 2D game framework: portable core."
  :version "0.1.0"
  :serial t
  :pathname "src/"
  :components ((:file "package")
               (:file "protocol")
               (:file "input")
               (:file "batch")
               (:file "font")
               (:file "ui")
               (:file "sound")
               (:file "shaders")
               (:file "loop"))
  :in-order-to ((asdf:test-op (asdf:test-op "lumen/tests"))))

(asdf:defsystem "lumen/gl"
  :license "MIT"
  :description "Desktop backend: GLFW, OpenGL 3.3 core and OpenAL."
  :depends-on ("lumen" "cffi" "cl-opengl" "cl-glfw3" "float-features")
  :serial t
  :pathname "gl/"
  :components ((:file "backend")
               (:file "sound")))

(asdf:defsystem "lumen/web"
  :license "MIT"
  :description "Browser backend: WebGL2. Only compiles with Clysm."
  :depends-on ("lumen")
  :pathname "web/"
  :components ((:file "backend")))

(asdf:defsystem "lumen/demos"
  :license "MIT"
  :description "The example games. Portable, like the core."
  :depends-on ("lumen")
  :serial t
  :pathname "examples/"
  :components ((:file "quad")
               (:file "sprites")
               (:file "breakout")))

(asdf:defsystem "lumen/examples"
  :license "MIT"
  :description "The example games in a desktop window."
  :depends-on ("lumen/demos" "lumen/gl")
  :pathname "examples/"
  :components ((:file "desktop")))

(asdf:defsystem "lumen/web-examples"
  :license "MIT"
  :description "The example games in a browser page. Build with tools/build-web.sh."
  :depends-on ("lumen/demos" "lumen/web")
  :pathname "examples/"
  :components ((:file "web")))

(asdf:defsystem "lumen/tests"
  :license "MIT"
  :description "Core tests. They use a fake backend, so no window is needed."
  :depends-on ("lumen" "lumen/demos")
  :serial t
  :pathname "tests/"
  :components ((:file "core")
               (:file "breakout")
               (:file "run"))
  :perform (asdf:test-op (o c) (uiop:symbol-call :lumen/tests :run-tests)))
