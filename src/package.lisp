(defpackage #:lumen
  (:use #:cl)
  (:export
   ;; backend protocol
   #:run-loop #:begin-frame #:clear-screen #:make-texture #:delete-texture
   #:draw-batch #:key-down-p #:present #:quit
   ;; textures
   #:texture #:new-texture #:texture-id #:texture-width #:texture-height
   ;; batching
   #:batch #:make-batch #:batch-data #:batch-quads #:batch-capacity
   #:batch-draw-calls #:batch-total-quads
   #:draw-sprite #:flush-batch #:reset-batch
   #:vertex-storage #:make-vertex-storage #:vref
   #:+floats-per-vertex+ #:+floats-per-quad+
   ;; shaders
   #:sprite-shader
   ;; game
   #:game #:game-batch #:setup #:update #:render #:frame #:start
   #:+step+))
