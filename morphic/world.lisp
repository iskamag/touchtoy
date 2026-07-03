(in-package #:touchtoy-morphic)

;;; ============================================================
;;; The world — the root morph + the Trial scene that hosts it.
;;;
;;; The world is a GL-BACKGROUND-MORPH (so it paints a backdrop) plus
;;; a container for the user's morphs. It bridges the touchtoy gesture
;;; capture engine into morphic pointer events: a touchpad/mouse
;;; gesture becomes a (pointer-down/move/up) event on the frontmost
;;; morph under the pointer; alt-click / a meta-gesture opens a halo.
;;;
;;; Runtime globals for the listener/REPL:
;;;   *WORLD*     — the active world-morph
;;;   *SELECTED*  — the morph currently under a halo (or nil)
;;; ============================================================

(defvar *world* nil
  "The active world-morph, bound while the world runs. Listener/REPL use it.")
(defvar *selected* nil
  "The morph the halo currently wraps (or nil).")

(define-shader-entity world-morph (gl-background-morph)
  ((last-pointer :accessor world-last-pointer :initform (vec 0 0)))
  (:default-initargs :bounds (make-rect 0 0 960 600)
                     :fill (vec 0.12 0.12 0.16 1.0))
  (:documentation "The root morph of a morphic world. Hosts user morphs and
  bridges pointer/gesture events from the touchtoy capture engine."))

(defvar *world* nil
  "The active world-morph, bound while the world runs. Listener/REPL use it.")
(defvar *selected* nil
  "The morph the halo currently wraps (or nil).")

;;; --- pointer dispatch --------------------------------------

(defun dispatch-pointer-down (world x y &key (button :left) (modifiers nil))
  "Find the frontmost submorph at world (X,Y) and send it a pointer-down.
  Alt-click (a meta event) opens a halo on the target instead."
  (setf (world-last-pointer world) (vec x y))
  (let ((target (frontmost-at world x y)))
    (cond
      ((find :alt modifiers)
       ;; meta-click: open a halo on the morph under the pointer
       (setf *selected* target)
       (show-halo-for target))
      (t
       (let ((event (make-instance 'pointer-event
                                   :position (vec x y)
                                   :button button :modifiers modifiers)))
         (handle target event))))
    world))

(defun dispatch-pointer-move (world x y)
  (setf (world-last-pointer world) (vec x y))
  ;; if a halo drag is active, let it move/resize/rotate its target
  (when (hash-table-p *halo-active*)
    (%halo-drag (make-instance 'pointer-event :position (vec x y))))
  world)

(defun dispatch-pointer-up (world x y &key (button :left) (modifiers nil))
  (setf (world-last-pointer world) (vec x y))
  ;; clear any active halo drag
  (when (hash-table-p *halo-active*)
    (remhash :drag-handle *halo-active*))
  (let ((event (make-instance 'pointer-event
                              :position (vec x y)
                              :button button :modifiers modifiers)))
    (handle (frontmost-at world x y) event))
  world)

;;; --- gesture → pointer bridge ------------------------------
;;;
;;; The touchtoy capture engine resolves raw finger strokes into gesture
;;; tokens via ON-RESOLVE. For cut 1 we map the simplest cases: a moving
;;; finger = pointer-move; finger-down at a zoned dot = pointer-down on
;;; the morph under it. (A richer mapping — gestures as high-level morph
;;; events — is cut 2.) For the mouse fallback, mouse events map directly.

(defun make-world-gesture-callback (world)
  "Build an ON-RESOLVE callback for a touchtoy input-session that turns
  resolved gesture tokens into morphic pointer events on WORLD."
  (lambda (tokens mod-state)
    (declare (ignore mod-state))
    (let ((lp (world-last-pointer world)))
      (dolist (tok tokens)
        (case (gesture-kind tok)
          (:dot
           (let* ((p (first (gesture-points tok)))
                  (x (if p (point-x p) (vx lp)))
                  (y (if p (point-y p) (vy lp))))
             (dispatch-pointer-down world x y)))
          (:line
           ;; a line = a drag; begin at its from, end at its to
           (dispatch-pointer-down world
                                  (point-x (gesture-from tok))
                                  (point-y (gesture-from tok)))
           (dispatch-pointer-up world
                                (point-x (gesture-to tok))
                                (point-y (gesture-to tok)))))))))
