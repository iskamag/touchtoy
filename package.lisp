(defpackage #:touchtoy
  (:nicknames #:tt)
  (:use #:cl)
  (:export
   ;; Data types
   #:point #:make-point #:point-x #:point-y #:point-t
   #:stroke #:make-stroke #:stroke-points #:stroke-finger
   #:stroke-start #:stroke-end #:stroke-duration #:stroke-consumed
   ;; Gesture classes
    #:gesture #:gesture-stroke
    #:dot #:line #:line-direction
    #:corner #:corner-direction #:corner-orientation
    #:circle #:circle-orientation
    #:diagonal-line
    #:arc #:arc-direction #:arc-orientation
    #:scratch #:scratch-inner
    #:half-scratch #:half-scratch-inner #:half-scratch-direction
   #:expand #:expand-count #:expand-centroid
   #:shrink #:shrink-count #:shrink-centroid
   #:modifier #:modifier-position
   #:tap-object #:tap-object-target
   ;; Gesture protocol
   #:gesture-kind #:gesture-direction
   #:gesture-from #:gesture-to #:gesture-bbox
   #:gesture-inner

   ;; Geometry
   #:distance #:path-length #:bbox-diagonal #:stroke-scale
   #:resample #:resample-list #:smooth-points
   #:signed-total-turning #:gross-turning #:straightness #:snap8
   ;; Classifier
   #:classify #:classify-primitive #:classify-multitouch
   #:decompose-multitouch #:find-vertices
   #:stroke-is-modifier-p #:stroke-is-stationary-p #:stroke-displacement
    ;; Language engine
    #:defrule #:clear-rules #:register-rule
    #:*buffer* #:*rules* #:reset-buffer #:set-context
    #:feed-gesture #:feed-gestures #:flush-buffer
    ;; Standard gesture language
    #:gesture-attribute #:gesture-count #:gesture-zone
    #:base-sigil-p #:modulator-p #:operator-p #:operator-kind-p
    #:gesture-operator-role #:gesture-parameter-domain
    #:compute-zone #:zone-row #:zone-col
    #:+cardinals+ #:+diagonals+ #:+compass+ #:+orientations+ #:+zones+
    #:+base-sigils+ #:+operator-roles+
    ;; Input
    #:input-session #:make-input-session #:on-resolve
    #:active-strokes #:active-captures #:history #:last-gesture
    #:last-modulator-state #:session-width #:session-height
    #:handle-down #:handle-move #:handle-up #:maybe-emit #:emit-now
   ;; Apps
    #:start-monitor #:capture #:capture-touchpad #:replay
    #:start-canvas
    #:start-touchpad-monitor #:start-touchpad-canvas
    #:find-touchpad #:open-device #:close-device
    #:touchpad-source #:make-touchpad-source #:pump-touchpad #:close-touchpad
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
