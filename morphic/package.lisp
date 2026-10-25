(defpackage #:touchtoy-morphic
  (:nicknames #:morph)
  (:use #:cl+trial)
  (:shadowing-import-from #:cl #:load)
  (:local-nicknames (#:tt #:touchtoy)
                    (#:v #:org.shirakumo.verbose))
  ;; closer-mop for runtime slot introspection (the inspector)
  (:import-from #:c2mop #:class-slots #:slot-definition-name
                #:standard-effective-slot-definition)
  ;; the touchtoy gesture protocol (used by the world gesture→event bridge)
  (:import-from #:touchtoy #:gesture-kind #:gesture-from #:gesture-to
                #:gesture-points #:point-x #:point-y)
   ;; Shadow CL standard symbols we redefine as slot accessors (these are
   ;; package-locked in CL, so shadowing is REQUIRED). These are NOT Trial
   ;; symbols, so shadowing them does not break Trial's context init.
   ;; Also shadow launch (trial:launch is a generic we wrap for morphic-main).
   ;; NOTE: we do NOT shadow transform/bounds/handle — those are Trial
   ;; symbols, and shadowing them broke Trial context init (infinite
   ;; recursion during launch). Our own transform struct is named AFFINE
   ;; and the morph slot accessor is MORPH-TRANSFORM to dodge Trial's
   ;; transform gizmo. bounds/handle extend Trial's generics instead.
   ;; COLOR is *not* shadowed: we want (colored-entity's COLOR slot) to be
   ;; the same symbol as Trial's COLOR, so :fill initargs actually tint
   ;; shapes instead of falling back to colored-entity's blue default.
   (:shadow #:fill #:text #:background #:launch #:transform-matrix
            ;; CLAMP collides with TRIAL:CLAMP, which takes (low mid high) — the
            ;; value as the MIDDLE argument. Our code (and intuition) uses the
            ;; conventional (value low high). Shadow it and define our own.
            #:clamp)
  ;; --- math helpers (this package; vec/mat come from Trial's math) ---
  (:export #:make-rect #:rect-x #:rect-y #:rect-w #:rect-h #:rect-right #:rect-bottom
           #:copy-rect #:rect-contains-p #:rect-intersect #:rect-union
           #:identity-transform #:make-transform #:transform-translate
           #:transform-scale #:transform-matrix
           #:apply-transform-to-point #:apply-transform-to-rect
           #:transform-point-into #:rect-in-ancestor
           #:canvas #:make-record-canvas #:canvas-commands
           #:canvas-begin #:canvas-end
           #:padding #:spacing #:thickness)
  ;; --- the morph core ---
  (:export #:morph #:morph-mixin #:gl-morph
           #:owner #:submorphs #:bounds #:morph-transform #:dirty-p #:mark-dirty #:clear-dirty
           #:add-submorph #:remove-submorph #:remove-from-owner
           #:frontmost-at #:map-morphs #:map-morphs-including-self
           #:paint-on #:handle #:layout #:step-morph
           #:halo-for #:dismiss-halo
           #:inspect-morph)
  ;; --- events ---
  (:export #:morph-event #:pointer-event #:pointer-event-position
           #:button #:modifiers
           #:meta-event-p)
  ;; --- concrete morphs ---
  (:export #:rectangle-morph #:fill #:corner-radius #:stroke-color #:stroke-width
           #:ellipse-morph
           #:polygon-morph #:points
           #:text-morph #:text #:font-size #:foreground #:background
           #:column-layout #:row-layout #:border-morph #:background-morph
           #:halo-morph #:halo-bar
           #:inspector-morph #:slot-editor-morph
           #:build-inspector #:slot-editor-slot-name #:slot-editor-target
           #:transcript-morph #:listener-morph
           #:world-morph)
  ;; --- 3D SDF (stub) ---
  (:export #:sd #:sdf #:sdf-sphere #:sdf-box #:sdf-torus #:sdf-plane
           #:sdf-union #:sdf-intersect #:sdf-subtract
           #:sdf-smooth-union #:sdf-smooth-intersect #:sdf-smooth-subtract
           #:sdf-translate #:sdf-rotate #:sdf-scale
           #:sdf-morph #:field #:paint
           #:trace-ray #:smin #:smax)
  (:export #:gesture-context #:world-session #:world-selected #:focus-morph
           #:window-morph-p #:morph-window #:*focus-preview* #:panel-morph
           #:rehome-focus #:nearest-focus-window
           #:world-device #:world-modes #:camera-x #:camera-y #:camera-zoom
           #:world-pan-momentum
           #:screen->world #:world->screen #:morph-to-world #:world-to-morph
           #:open-listener #:listener-editor #:listener-receiver #:code-receiver
           #:code-package #:code-bindings #:select-code #:evaluate-code #:code-evaluations
           #:evaluation #:evaluation-values #:evaluation-condition #:evaluation-output
           #:evaluation-receiver #:evaluation-source #:*receiver* #:*value*
           #:inspector-target #:slot-editor-value #:object-fields #:object-field-count
           #:browse-methods #:method-browser-morph #:browser-editor #:accept-method
           #:keyboard-event #:event-key #:text-input-event #:activation-event)
  ;; --- host ---
  (:export #:launch #:launch-mouse)
  ;; --- listener / workspace ---
  (:export #:eval-in-world #:transcript-add #:*transcript*
           #:code-morph #:eval-code-morph #:*modulator*)
  ;; --- runtime globals for the listener/REPL ---
  (:export #:*world* #:*selected*))
