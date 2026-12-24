;;;; One GLSL body for both targets. The header differs, and so do the
;;;; types of the position inputs.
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
      (lines (ecase dialect
               (:gl33 (lines "layout(location = 0) in vec2 a_center;"
                             "layout(location = 1) in vec4 a_axes;"
                             "const float UNIT = 1.0;"))
               ;; The web backend sends whole numbers of 1/256 pixel.
               (:webgl2 (lines "layout(location = 0) in ivec2 a_center;"
                               "layout(location = 1) in ivec4 a_axes;"
                               "const float UNIT = 1.0 / 256.0;")))
             "layout(location = 2) in vec4 a_uv;"
             "layout(location = 3) in vec4 a_color;"
             "uniform vec2 u_size;"
             "out vec2 v_uv;"
             "out vec4 v_color;"
             "void main() {"
             ;; Vertices 0 to 3 are the corners of a triangle strip.
             "  vec2 corner = vec2(gl_VertexID & 1, gl_VertexID >> 1);"
             "  vec2 side = corner * 2.0 - 1.0;"
             "  vec4 axes = vec4(a_axes) * UNIT;"
             "  vec2 p = vec2(a_center) * UNIT + axes.xy * side.x + axes.zw * side.y;"
             "  p = p / u_size * 2.0 - 1.0;"
             "  gl_Position = vec4(p.x, -p.y, 0.0, 1.0);"
             "  v_uv = mix(a_uv.xy, a_uv.zw, corner);"
             "  v_color = a_color;"
             "}"))
     (:fragment
      (lines "in vec2 v_uv;"
             "in vec4 v_color;"
             "uniform sampler2D u_texture;"
             "out vec4 frag_color;"
             "void main() {"
             "  frag_color = texture(u_texture, v_uv) * v_color;"
             "}")))))
