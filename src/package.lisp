(defpackage #:lumen
  (:use #:cl)
  (:export
   ;; backend protocol
   #:run-loop #:begin-frame #:clear-screen #:make-texture #:delete-texture
   #:draw-batch #:present #:quit
   ;; input
   #:backend #:key-down-p #:key-pressed-p
   #:pointer-x #:pointer-y
   #:pointer-down-p #:pointer-pressed-p #:pointer-moved-p #:pointer-scroll
   #:pointer-pressed-x #:pointer-pressed-y
   #:note-key #:note-pointer #:note-scroll #:release-all
   ;; textures
   #:texture #:new-texture #:texture-id #:texture-width #:texture-height
   ;; batching
   #:batch #:make-batch #:batch-data #:batch-sprites #:batch-capacity
   #:batch-draw-calls #:batch-total-sprites
   #:draw-sprite #:flush-batch #:reset-batch
   #:float-storage #:make-float-storage #:vref
   #:+floats-per-sprite+
   #:fit-view #:to-view
   ;; text and rectangles
   #:make-font #:draw-text #:draw-rect #:text-width
   ;; buttons and the pointer
   #:draw-button #:inside-p #:pointer-inside-p #:pressed-inside-p #:pointer-in-view #:from-view
   ;; sound
   #:make-sound #:play-sound #:stop-sound #:tune-sound #:free-sound
   #:synthesize #:tone #:join-samples
   #:samples #:+sample-rate+
   ;; shaders
   #:sprite-shader
   ;; game
   #:game #:game-batch #:setup #:update #:render #:frame #:start
   #:+step+))
