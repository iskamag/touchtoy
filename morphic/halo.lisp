(in-package #:touchtoy-morphic)

;;; ============================================================
;;; Halo — the Squeak-style direct-manipulation ring, built ENTIRELY
;;; from morphs. The halo is itself a morph; its handles are morphs.
;;; There is no special edit mode in the renderer: handles are just
;;; morphs that catch pointer events and mutate the target's bounds/
;;; transform/owner. This is what makes the system lively.
;;;
;;; A halo wraps a TARGET morph: it sits over the target in the tree
;;; (added to the target's owner) and positions its handles around the
;;; target's bounds each frame. Each handle is a small ellipse-morph
;;; whose HANDLE method does the grab/resize/rotate/inspect action.
;;; ============================================================

(defvar *halo-active* nil "The current halo-morph, if any, on the world.")
(defvar *halo-drag-handle* nil
  "The handle-morph currently being dragged (mouse path), or nil.")

(defclass halo-morph (background-morph)
  ((target :initarg :target :accessor halo-target)
   (handles :accessor halo-handles :initform nil))
  (:default-initargs :bounds (make-rect 0 0 0 0))
  (:documentation "A Squeak-style halo around a target morph. Made of handles
  that are themselves morphs. Invoke via SHOW-HALO-FOR; remove via DISMISS-HALO."))

;; The halo background itself is transparent and must not steal clicks;
;; its handles remain fully hittable.
(defmethod hittable-p ((h halo-morph)) nil)

(define-shader-entity handle-morph (ellipse-morph)
  ((role :initarg :role :accessor handle-role)
   (halo :initarg :halo :accessor handle-halo))
  (:default-initargs :bounds (make-rect 0 0 16 16)
                     :fill (vec 0.9 0.9 0.2 1.0))
  (:documentation "A single halo handle. ROLE is one of :move :resize :rotate
  :inspect :dismiss."))

(defmethod pointer-down ((h handle-morph) (event pointer-event))
  "Mouse path: a handle press starts a drag of that handle (the world's
  pointer-move then drives %HALO-DRAG until pointer-up). Inspect/dismiss
  act immediately."
  (let* ((halo (handle-halo h))
         (target (halo-target halo))
         (role (handle-role h)))
    (case role
      (:dismiss (dismiss-halo))
      (:inspect (inspect-morph target))
      ((:move :resize :rotate)
       (setf *halo-drag-handle* h)))))

(defun show-halo-for (target-morph)
  "Wrap TARGET-MORPH in a halo. The halo is added to TARGET-MORPH's owner so
  it shares the target's coord space. Returns the halo."
  (dismiss-halo)
  (let* ((owner (or (owner target-morph) target-morph))
         (halo (make-instance 'halo-morph :target target-morph)))
    (setf (fill halo) (vec 0 0 0 0))   ; halo itself is transparent
    (dolist (role '(:move :resize :rotate :inspect :dismiss))
      (let ((h (make-instance 'handle-morph :role role :halo halo)))
        (push h (halo-handles halo))
        (add-submorph halo h)))
    (add-submorph owner halo)
    (setf *halo-active* halo)
    (position-halo halo)
    halo))

(defun dismiss-halo (&optional (halo *halo-active*))
  "Remove the active halo (if any) from the tree."
  (when halo
    (remove-from-owner halo)
    (when (eq *halo-active* halo)
      (setf *halo-active* nil
            *halo-drag-handle* nil))))

(defun position-halo (halo)
  "Place the halo's handles around the target's current bounds. Call after
  the target moves/resizes/rotates so the halo tracks it."
  (let* ((target (halo-target halo))
         (tb (bounds target)))
    (setf (bounds halo) (copy-rect tb))
    (loop for handle in (halo-handles halo)
          for role = (handle-role handle)
          do (let ((px (ecase role
                         (:move (rect-x tb))
                         (:resize (rect-right tb))
                         (:rotate (rect-right tb))
                         (:inspect (rect-x tb))
                         (:dismiss (+ (rect-x tb) (* 0.5 (rect-w tb))))))
                   (py (ecase role
                         (:move (rect-y tb))
                         (:rotate (rect-y tb))
                         (:resize (rect-bottom tb))
                         (:inspect (rect-bottom tb))
                         (:dismiss (+ (rect-y tb) (* 0.5 (rect-h tb)))))))
               (setf (rect-x (bounds handle)) (- px (rect-x tb) 8)
                     (rect-y (bounds handle)) (- py (rect-y tb) 8))))))

(defun halo-for (morph)
  "API entry: show the halo around MORPH."
  (show-halo-for morph))

(defun %halo-drag (event)
  "Drive the active halo's drag: move/resize/rotate its target to follow
  EVENT's position, depending on the dragging handle's role. Called by the
  world on pointer-move (mouse handle drag) and by dispatch-drag (gesture)."
  (let ((h *halo-drag-handle*))
    (when (and h (halo-active-p))
      (let* ((halo (handle-halo h))
             (target (halo-target halo))
             (pos (pointer-event-position event))
             (b (bounds target)))
        (case (handle-role h)
          (:move
           ;; move the target so its top-left follows the pointer (the world
           ;; passes absolute positions; we translate to keep the grab offset
           ;; small — simple follow for cut 1).
           (setf (rect-x b) (vx pos)
                 (rect-y b) (vy pos)))
          (:resize
           (setf (rect-w b) (max 8.0 (- (vx pos) (rect-x b)))
                 (rect-h b) (max 8.0 (- (vy pos) (rect-y b)))))
          (:rotate
           (let ((cx (+ (rect-x b) (* 0.5 (rect-w b))))
                 (cy (+ (rect-y b) (* 0.5 (rect-h b)))))
             (setf (transform-rotate (morph-transform target))
                   (atan (- (vy pos) cy) (- (vx pos) cx))))))
        (position-halo halo)
        (mark-dirty target)))))

(defun halo-active-p ()
  "Is a halo currently shown?"
  (and (boundp '*halo-active*) *halo-active*))
