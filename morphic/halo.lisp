(in-package #:touchtoy-morphic)

;;; ============================================================
;;; Halo — the Squeak-style focus ring, built ENTIRELY from morphs.
;;;
;;; The halo is a hollow RIM: four thin bars along the target's edges,
;;; so it frames the object without ever covering its centre. It is
;;; pure chrome — non-interactive, non-hittable. In the directional
;;; model you select by flicking, never by tapping a control, so the
;;; rim only marks the focused window (bright) and the focus
;;; candidates during a gesture (dim ghosts).
;;; ============================================================

(defvar *halo-active* nil "The current halo-morph, if any, on the world.")
(defvar *ghost-halos* nil "Dim halos on the non-focused focus candidates.")

(defclass halo-morph (background-morph)
  ((target :initarg :target :accessor halo-target)
   (ghost :initarg :ghost :initform nil :accessor halo-ghost)
   (bars :initform nil :accessor halo-bars))
  (:default-initargs :bounds (make-rect 0 0 0 0))
  (:documentation "A rim around a target morph: four edge bars, hollow so it
  frames the object instead of covering it. Invoke via SHOW-HALO-FOR; remove
  via DISMISS-HALO. GHOST halos mark directional-focus candidates."))

;; The rim is chrome and must not steal input; nothing in the directional
;; model taps it, so it is entirely non-hittable.
(defmethod hittable-p ((h halo-morph)) nil)

(define-shader-entity halo-bar (gl-background-morph)
  ()
  (:documentation "A thin rim segment of a halo; renders as a filled rect."))

(defmethod hittable-p ((b halo-bar)) nil)

(defun halo-ink (dim)
  "Rim color for a full or a dimmed (ghost) halo."
  (if dim (vec 0.30 0.45 0.47 0.55) (vec 0.45 0.92 0.82 0.95)))

(defun set-halo-dim (halo dim)
  "Recolor HALO's rim between the dim ghost and the bright focus style."
  (setf (halo-ghost halo) dim)
  (let ((ink (halo-ink dim)))
    (dolist (bar (halo-bars halo)) (setf (fill (cdr bar)) ink))))

(defun make-halo (target &key dim)
  "Build a rim halo around TARGET. DIM is the ghost style used for the
   non-focused candidates during directional focus."
  (let ((halo (make-instance 'halo-morph :target target :ghost dim))
        (ink (halo-ink dim)))
    (setf (fill halo) (vec 0 0 0 0))   ; halo itself is transparent
    (dolist (name '(:bar-top :bar-bottom :bar-left :bar-right))
      (let ((bar (make-instance 'halo-bar :fill ink)))
        (push (cons name bar) (halo-bars halo))
        (add-submorph halo bar)))
    halo))

(defun show-halo-for (target-morph)
  "Wrap TARGET-MORPH in a halo. The halo is added to TARGET-MORPH's owner so
  it shares the target's coord space. Returns the halo."
  (dismiss-halo)
  (let* ((owner (or (owner target-morph) target-morph))
         (halo (make-halo target-morph)))
    (add-submorph owner halo)
    (setf *halo-active* halo)
    (position-halo halo)
    halo))

(defun show-ghost-halo-for (target-morph)
  "A dim halo marking TARGET as a directional-focus candidate. Not the
   committed focus; only marks the candidate set."
  (let* ((owner (or (owner target-morph) target-morph))
         (halo (make-halo target-morph :dim t)))
    (add-submorph owner halo)
    (position-halo halo)
    (push (cons target-morph halo) *ghost-halos*)
    halo))

(defun ghost-halo-for (target-morph)
  (cdr (assoc target-morph *ghost-halos*)))

(defun drop-ghost-halo (target-morph)
  (let ((entry (assoc target-morph *ghost-halos*)))
    (when entry
      (remove-from-owner (cdr entry))
      (setf *ghost-halos* (delete entry *ghost-halos*)))))

(defun dismiss-ghost-halos ()
  (dolist (entry *ghost-halos*) (remove-from-owner (cdr entry)))
  (setf *ghost-halos* nil))

(defun dismiss-halo (&optional (halo *halo-active*))
  "Remove the active halo (if any) from the tree."
  (when halo
    (remove-from-owner halo)
    (when (eq *halo-active* halo)
      (setf *halo-active* nil))))

(defun position-halo (halo)
  "Lay the rim bars along the target's edges."
  (let* ((target (halo-target halo))
         (tb (bounds target))
         (w (rect-w tb)) (h (rect-h tb))
         (thickness 3.0))
    (setf (bounds halo) (copy-rect tb))
    (flet ((place (bar bx by bw bh) (setf (bounds bar) (make-rect bx by bw bh))))
      (dolist (entry (halo-bars halo))
        (destructuring-bind (name . bar) entry
          (ecase name
            (:bar-top    (place bar 0 0 w thickness))
            (:bar-bottom (place bar 0 (- h thickness) w thickness))
            (:bar-left   (place bar 0 0 thickness h))
            (:bar-right  (place bar (- w thickness) 0 thickness h))))))))

(defun halo-for (morph)
  "API entry: show the halo around MORPH."
  (show-halo-for morph))

(defun halo-active-p ()
  "Is a halo currently shown?"
  (and (boundp '*halo-active*) *halo-active*))
