(in-package #:touchtoy-morphic)

;;; ============================================================
;;; Main — the Trial entry point. Launches a window with a WORLD,
;;; a 2D pixel-space camera, and a demo of vector morphs.
;;;
;;;   (touchtoy-morphic:launch)         ; mouse fallback
;;;
;;; ESC quits (Trial's controller). Alt-click a morph for its halo.
;;; ============================================================

(defclass morphic-main (trial:main)
  ((world :accessor main-world :initform nil))
  (:default-initargs
   :context '(:version (3 3) :profile :core :vsync :adaptive
                       :title "touchtoy-morphic" :width 960 :height 600)))

(defmethod setup-scene ((main morphic-main) scene)
  ;; Repair Trial's event pools (stale FASL issue — class redefinition
  ;; fires required-slot initforms for pooled instances).
  (repair-event-pools)
  ;; 2D pixel-space camera (origin bottom-left, 1 unit = 1 px).
  (enter (make-instance 'trial:2d-camera) scene)
  (enter (make-instance 'trial:render-pass) scene)
  ;; the world + a few demo morphs
  (let* ((world (make-instance 'world-morph :bounds (make-rect 0 0 960 600)))
         (r1 (make-instance 'rectangle-morph
                            :bounds (make-rect 120 120 160 120)
                            :fill (vec 0.85 0.35 0.35 1.0)
                            :corner-radius 0.18))
         (r2 (make-instance 'rectangle-morph
                            :bounds (make-rect 360 180 140 140)
                            :fill (vec 0.35 0.7 0.45 1.0)
                            :corner-radius 0.5))
         (e1 (make-instance 'ellipse-morph
                            :bounds (make-rect 620 140 180 180)
                            :fill (vec 0.4 0.5 0.9 1.0)))
         (label (make-instance 'text-morph
                               :text "alt-click a shape for its halo"
                               :bounds (make-rect 60 30 400 24)
                               :foreground (vec 0.8 0.8 0.85 1.0))))
    (enter world scene)
    (add-submorph world r1)
    (add-submorph world r2)
    (add-submorph world e1)
    (add-submorph world label)
    (setf (main-world main) world)
    (setf *world* world)
    ;; seed the transcript so the user sees how to drive the world.
    (transcript-add "touchtoy-morphic ready.")
    (transcript-add "gesture: dot=tap  line=drag  scratch=dismiss-halo  circle=reset")
    (transcript-add "meta (held finger + tap) opens a halo; inspect handle -> inspector.")
    (transcript-add "from the REPL: (morph:eval-in-world '(inspect-morph (first (submorphs *world*))))"))
  scene)

(defun launch (&rest args)
  "Launch the morphic world window (mouse-fallback). Apply ARGS to TRIAL:LAUNCH."
  (apply #'trial:launch 'morphic-main args))

(defmethod trial:setup-scene :after ((main morphic-main) (scene trial:scene))
  "Install the world event handler AFTER the controller has been added
  (Trial's setup-scene :after for main adds the controller)."
  (when (main-world main)
    (install-world-handler (main-world main) scene)))

(defun launch-mouse (&rest args)
  "Alias for LAUNCH (mouse fallback). Touchpad support is cut 2."
  (apply #'launch args))
