(in-package #:touchtoy)

;;; ============================================================
;;; Shared math helpers.
;;;
;;; A single definition lives here; the base layer (input.lisp) and the
;;; morphic layer both use these rather than defining their own copies.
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

;; Alias kept for callers that predate the rename to DF.
(declaim (inline df*))
(defun df* (x) (df x))
