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
  ((world :accessor main-world :initform nil)
   (try-touchpad :initarg :try-touchpad :initform t :reader main-try-touchpad)
   (touchpad-grab :initarg :touchpad-grab :initform t :reader main-touchpad-grab))
  (:default-initargs
   :target-framerate 60
   :context '(:version (3 3) :profile :core :vsync :on
                       :title "touchtoy-morphic" :width 960 :height 600)))

(defmethod setup-scene ((main morphic-main) scene)
  ;; Repair Trial's event pools (stale FASL issue — class redefinition
  ;; fires required-slot initforms for pooled instances).
  (repair-event-pools)
  ;; 2D pixel-space camera (origin bottom-left, 1 unit = 1 px).
  (enter (make-instance 'trial:2d-camera) scene)
  (enter (make-instance 'trial:render-pass) scene)
  ;; the river background — entered first so it draws before morphs and
  ;; they composite over it via alpha.
  (enter (make-instance 'river) scene)
  ;; the world (an empty shell for cut-2) + a couple of glass placeholder
  ;; panels so it reads as a shell, not a blank.
  (let* ((world (make-instance 'world-morph :try-touchpad (main-try-touchpad main)
                                      :touchpad-grab (main-touchpad-grab main) :bounds (make-rect 0 0 960 600)))
         (panel1 (make-instance 'rectangle-morph
                                :bounds (make-rect 120 140 260 180)
                                :fill (vec 0.6 0.8 0.9 0.10)
                                :corner-radius 0.12))
         (panel2 (make-instance 'rectangle-morph
                                :bounds (make-rect 440 200 200 200)
                                :fill (vec 0.5 0.75 0.85 0.10)
                                :corner-radius 0.5))
         (label (make-instance 'text-morph
                               :text "touchtoy-morphic — cut 2 shell"
                               :bounds (make-rect 60 30 420 24)
                               :foreground (vec 0.92 0.96 0.97 1.0)))
         ;; code-morphs: dot one to evaluate its form against the live world.
         (code1 (make-instance 'code-morph
                               :text "(setf (trial:color (first (submorphs *world*))) (vec 0.9 0.4 0.4 0.3))"
                               :bounds (make-rect 60 420 560 22)))
         (code2 (make-instance 'code-morph
                               :text "(length (submorphs *world*))"
                               :bounds (make-rect 60 450 560 22)))
         (code3 (make-instance 'code-morph
                               :text "(list :modulator *modulator*)"
                               :bounds (make-rect 60 480 560 22))))
    (enter world scene)
    (add-submorph world panel1)
    (add-submorph world panel2)
    (add-submorph world label)
    (add-submorph world code1)
    (add-submorph world code2)
    (add-submorph world code3)
    (setf (main-world main) world)
    (setf *world* world)
    ;; Don't create the transcript panel at startup — its bounds cover the
    ;; code-morphs and intercept all clicks on them.  Print to REPL only.
    (format t "~&touchtoy-morphic cut-2 shell ready.~%")
    (format t "~&dot a green code-morph (bottom) to eval it; line-drag to move; held-finger + dot for a halo.~%"))
  scene)

(defun launch (&rest args)
  "Launch the morphic world window (mouse-fallback). Apply ARGS to TRIAL:LAUNCH."
  (apply #'trial:launch 'morphic-main args))

(defun launch-mouse (&rest args)
  "Launch with mouse input, without opening or grabbing the touchpad."
  (apply #'launch :try-touchpad nil args))
