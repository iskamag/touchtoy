(in-package #:touchtoy)

;;; ============================================================
;;; Shared math helpers.
;;;
;;; These were duplicated across the base layer (input.lisp `df*`)
;;; and the morphic app layer (world.lisp `df`, `centroid-of`). They
;;; live here so every consumer shares one definition.
;;; ============================================================

(declaim (inline df))
(defun df (x) (coerce x 'double-float))

(defun centroid-xy (pairs)
  "Centroid (cx cy) of a list of (X Y) 2-lists. Returns (values 0d0 0d0)
   for an empty list."
  (let ((n (length pairs)))
    (if (zerop n)
        (values 0d0 0d0)
        (values (/ (loop for p in pairs sum (coerce (first p) 'double-float)) n)
                (/ (loop for p in pairs sum (coerce (second p) 'double-float)) n)))))

;; Backward-compatible alias for the old input.lisp name.
(declaim (inline df*))
(defun df* (x) (df x))
