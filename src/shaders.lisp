;;;; One GLSL body for both targets. Only the header differs: desktop GL 3.3
;;;; wants #version 330, WebGL2 wants #version 300 es plus precisions.
(in-package #:lumen)

(defun lines (&rest strings)
  (format nil "~{~A~%~}" strings))

(defun shader-header (dialect)
  (ecase dialect
    (:gl33 (lines "#version 330 core"))
    (:webgl2 (lines "#version 300 es"
                    "precision highp float;"
                    "precision mediump sampler2D;"))))

(defun sprite-shader (stage dialect)
  "Source text for STAGE (:VERTEX or :FRAGMENT) in DIALECT (:GL33 or :WEBGL2)."
  (concatenate
   'string
   (shader-header dialect)
   (ecase stage
     (:vertex
      (lines "layout(location = 0) in vec2 a_position;"
             "layout(location = 1) in vec2 a_uv;"
             "layout(location = 2) in vec4 a_color;"
             "uniform vec2 u_size;"
             "out vec2 v_uv;"
             "out vec4 v_color;"
             "void main() {"
             "  v_uv = a_uv;"
             "  v_color = a_color;"
             "  vec2 p = a_position / u_size * 2.0 - 1.0;"
             "  gl_Position = vec4(p.x, -p.y, 0.0, 1.0);"
             "}"))
     (:fragment
      (lines "in vec2 v_uv;"
             "in vec4 v_color;"
             "uniform sampler2D u_texture;"
             "out vec4 frag_color;"
             "void main() {"
             "  frag_color = texture(u_texture, v_uv) * v_color;"
             "}")))))
