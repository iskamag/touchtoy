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

(defclass halo-morph (background-morph)
  ((target :initarg :target :accessor halo-target)
   (handles :accessor halo-handles :initform nil))
  (:default-initargs :bounds (make-rect 0 0 0 0))
  (:documentation "A Squeak-style halo around a target morph. Made of handles
  that are themselves morphs. Invoke via SHOW-HALO-FOR; remove via DISMISS-HALO."))

(define-shader-entity handle-morph (ellipse-morph)
  ((role :initarg :role :accessor handle-role)
   (halo :initarg :halo :accessor handle-halo))
  (:default-initargs :bounds (make-rect 0 0 16 16)
                     :fill (vec 0.9 0.9 0.2 1.0))
  (:documentation "A single halo handle. ROLE is one of :move :resize :rotate
  :inspect :dismiss."))

(defmethod pointer-down ((h handle-morph) (event pointer-event))
  ;; Grab the handle: act on the target according to role, then the halo
  ;; handles subsequent drag-move events until pointer-up.
  (let* ((halo (handle-halo h))
         (target (halo-target halo))
         (role (handle-role h)))
    (case role
      (:dismiss (dismiss-halo halo))
      (:inspect (inspect-morph target))
      (:move  ; mark this handle as the drag source; world tracks pointer-move
       (setf (gethash :drag-handle *halo-active*) h))
      (:resize
       (setf (gethash :drag-handle *halo-active*) h))
      (:rotate
       (setf (gethash :drag-handle *halo-active*) h))))
  ;; don't bubble — we consumed the event
  (when nil (call-next-method)))

(defun show-halo-for (target-morph)
  "Wrap TARGET-MORPH in a halo (or refresh the existing one). The halo is
  added to TARGET-MORPH's owner so it shares the target's coord space."
  (dismiss-halo)
  (let* ((owner (or (owner target-morph) target-morph))
         (halo (make-instance 'halo-morph :target target-morph)))
    (setf (fill halo) (vec 0 0 0 0))   ; halo itself is transparent
    ;; create handles around the target's bounds
    (dolist (spec '((:move . :top-left) (:resize . :bottom-right)
                    (:rotate . :top-right) (:inspect . :bottom-left)
                    (:dismiss . :center)))
      (let ((h (make-instance 'handle-morph :role (car spec) :halo halo)))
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
      (setf *halo-active* nil))))

(defun position-halo (halo)
  "Place the halo and its handles around the target's current bounds.
  Called each frame (or on target change) so the halo tracks the target."
  (let* ((target (halo-target halo))
         (tb (bounds target)))
    ;; halo bounds = same as target (it's an invisible overlay)
    (setf (bounds halo) (copy-rect tb))
    ;; distribute handles to corners/edges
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
               (setf (rect-x (bounds handle)) (- px 8)
                     (rect-y (bounds handle)) (- py 8))))))

(defun halo-for (morph)
  "API entry: show the halo around MORPH."
  (show-halo-for morph))

(defun %halo-drag (event)
  "Called by the world on pointer-move while a halo drag handle is active.
  Mutates the halo's target according to the dragging handle's role."
  (when (hash-table-p *halo-active*)
    (let ((h (gethash :drag-handle *halo-active*)))
      (when h
        (let* ((halo (handle-halo h))
               (target (halo-target halo))
               (pos (pointer-event-position event))
               (b (bounds target)))
          (case (handle-role h)
            (:move
             (incf (rect-x b) 0)   ; world updates last-pointer; real delta done there
             )
            (:resize
             (setf (rect-w b) (max 8.0 (- (vx pos) (rect-x b)))
                   (rect-h b) (max 8.0 (- (vy pos) (rect-y b)))))
            (:rotate
             (let ((cx (+ (rect-x b) (* 0.5 (rect-w b))))
                   (cy (+ (rect-y b) (* 0.5 (rect-h b)))))
               (setf (transform-rotate (transform target))
                     (atan (- (vy pos) cy) (- (vx pos) cx))))))
          (position-halo halo)
          (mark-dirty target))))))
