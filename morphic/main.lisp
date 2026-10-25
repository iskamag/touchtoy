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

;;; The demo panels are windows: directional focus can navigate between them
;;; and any opened tool. Decorative labels are not windows.
(define-shader-entity panel-morph (rectangle-morph) ()
  (:default-initargs :window t))

(defmethod setup-scene ((main morphic-main) scene)
  ;; Repair Trial's event pools (stale FASL issue — class redefinition
  ;; fires required-slot initforms for pooled instances).
  (repair-event-pools)
  ;; 2D pixel-space camera (origin bottom-left, 1 unit = 1 px).
  (enter (make-instance 'trial:2d-camera) scene)
  (enter (make-instance 'morphic-render-pass) scene)
  ;; the river background — entered first so it draws before morphs and
  ;; they composite over it via alpha.
  (enter (make-instance 'river) scene)
  ;; Two ordinary shapes provide initial objects to explore.
  (let* ((world (make-instance 'world-morph :try-touchpad (main-try-touchpad main)
                                      :touchpad-grab (main-touchpad-grab main)
                                      :bounds (make-rect 0 0 (trial:width (trial:context main))
                                                             (trial:height (trial:context main)))))
         (panel1 (make-instance 'panel-morph
                                :bounds (make-rect 120 140 260 180)
                                :fill (vec 0.6 0.8 0.9 0.10)
                                :corner-radius 0.12))
         (panel2 (make-instance 'panel-morph
                                :bounds (make-rect 440 200 200 200)
                                :fill (vec 0.5 0.75 0.85 0.10)
                                :corner-radius 0.5))
         (label (make-instance 'text-morph
                   :text "touchtoy - a live morphic world"
                   :bounds (make-rect 150 30 550 24))))
    (enter world scene)
    (add-submorph world panel1)
    (add-submorph world panel2)
    (add-submorph world label)
    (setf (main-world main) world)
    (setf *world* world)
    (format t "~&touchtoy-morphic cut-2 shell ready.~%")
    (format t "~&Hold Alt, flick, release to focus a window. F1: source on focus; F2: inspect; F3: methods.~%"))
  scene)

(defun launch (&rest args)
  "Launch the morphic world window (mouse-fallback). Apply ARGS to TRIAL:LAUNCH."
  (apply #'trial:launch 'morphic-main args))

(defun launch-mouse (&rest args)
  "Launch with mouse input, without opening or grabbing the touchpad."
  (apply #'launch :try-touchpad nil args))
