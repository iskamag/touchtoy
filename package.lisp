(defpackage #:touchtoy
  (:nicknames #:tt)
  (:use #:cl)
  (:export
   ;; Data types
   #:point #:make-point #:point-x #:point-y #:point-t
   #:stroke #:make-stroke #:stroke-points #:stroke-finger
   #:stroke-start #:stroke-end
   ;; Gesture classes
   #:gesture #:gesture-stroke
   #:dot #:line #:line-direction
   #:corner #:corner-direction
   #:circle #:circle-orientation
   #:scratch #:scratch-inner
   #:half-scratch #:half-scratch-inner
   #:expand #:expand-count #:expand-centroid
   #:shrink #:shrink-count #:shrink-centroid
   ;; Gesture protocol
   #:gesture-kind #:gesture-direction
   #:gesture-from #:gesture-to #:gesture-bbox
   #:gesture-inner #:gesture-type
   ;; Geometry
   #:distance #:path-length #:bbox-diagonal
   #:resample #:signed-total-turning #:displacement-direction
   ;; Classifier
   #:classify #:classify-multitouch
   ;; Language engine
   #:defrule #:clear-rules #:register-rule
   #:*buffer* #:*rules* #:reset-buffer #:set-context
   #:feed-gesture #:feed-gestures
   ;; Input
   #:input-session #:make-input-session
   #:active-strokes #:history
   #:handle-down #:handle-move #:handle-up #:maybe-emit #:emit-now
   ;; Apps
   #:start-monitor #:start-canvas
   #:start-touchpad-monitor #:start-touchpad-canvas
   #:find-touchpad #:open-device #:close-device
   ;; UI
   #:gesture->string #:gestures->string
   #:draw-stroke #:fill-circle #:draw-circle-outline
   ;; Water
   #:make-water-surface #:destroy-water-surface
   #:water-surface #:water-splash #:water-splash-window
   #:water-update #:water-render
   ;; Canvas objects
   #:tt-object #:make-tt-object #:tt-object-name #:tt-object-x #:tt-object-y
   #:tt-object-r #:tt-object-color #:tt-object-selected
   ;; Canvas app
   #:canvas-app #:canvas-width #:canvas-height #:objects #:selected))
