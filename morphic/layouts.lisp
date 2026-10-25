(in-package #:touchtoy-morphic)

;;; ============================================================
;;; Layout morphs — morphs whose job is to arrange their submorphs.
;;;
;;; Layout is just another protocol morphs implement (LAYOUT in
;;; morph.lisp). These containers stack/flow their children within
;;; their own bounds. They are themselves ordinary morphs, so the
;;; inspector and halo can manipulate them like any other.
;;; ============================================================

(defclass background-morph (morph)
  ((fill :initarg :fill :initform (vec 0.15 0.15 0.18 1.0) :accessor fill))
  (:default-initargs :bounds (make-rect 0 0 800 600))
  (:documentation "A solid-colored morph that paints itself (and, as a base
  class, can host children). The world root is one of these."))

(defmethod paint-on ((m background-morph) (c canvas))
  (let ((b (bounds m)))
    (fill-rect c (rect-x b) (rect-y b) (rect-w b) (rect-h b) :fill (fill m))))

;;; A background that ALSO renders in GL — a solid filled rect behind
;;; its children. Positioning is done by GL-MORPH's apply-transforms
;;; (inherited via the GL-MORPH superclass); color comes from the
;;; colored-entity COLOR slot, aliased as FILL.
(define-shader-entity gl-background-morph
    (vertex-entity colored-entity gl-morph)
  ((vertex-array :initform (// 'trial 'unit-square))
   (color :initarg :fill :initform (vec 0.15 0.15 0.18 1.0)))
  (:default-initargs :bounds (make-rect 0 0 800 600))
  (:documentation "A solid-filled background morph that renders via a Trial
  shader-pass. FILL aliases its COLOR slot."))

(defmethod fill ((m gl-background-morph)) (trial:color m))
(defmethod (setf fill) (new-fill (m gl-background-morph)) (setf (trial:color m) new-fill))

(defmethod paint-on ((m gl-background-morph) (c canvas))
  (let ((b (bounds m)))
    (fill-rect c (rect-x b) (rect-y b) (rect-w b) (rect-h b) :fill (fill m))))

(defclass border-morph (morph)
  ((border-color :initarg :border-color :initform (vec 0.4 0.4 0.45 1.0) :accessor border-color)
   (thickness :initarg :thickness :initform 2.0 :accessor thickness))
  (:documentation "A morph that draws a border around its bounds. Useful as a
   visual wrapper; children draw on top."))

(defmethod paint-on ((m border-morph) (c canvas))
  (let ((b (bounds m)))
    (fill-rect c (rect-x b) (rect-y b) (rect-w b) (rect-h b)
               :stroke (border-color m) :stroke-width (thickness m))))

(defclass column-layout (background-morph)
  ((spacing :initarg :spacing :initform 4.0 :accessor spacing)
   (padding :initarg :padding :initform 4.0 :accessor padding))
  (:default-initargs :bounds (make-rect 0 0 200 200))
  (:documentation "Arranges submorphs vertically (top to bottom), each at its
  natural height. LAYOUT places children; PAINT-ON draws the background."))

(defmethod layout ((m column-layout) (available rect))
  (declare (ignore available))
  (let* ((pad (padding m)) (gap (spacing m)) (y pad))
    (dolist (child (submorphs m))
      (setf (rect-x (bounds child)) pad
            (rect-y (bounds child)) y
            (rect-w (bounds child)) (- (rect-w (bounds m)) (* 2 pad)))
      (incf y (+ (rect-h (bounds child)) gap)))
    (when (submorphs m)
      ;; grow/shrink to fit
      (setf (rect-h (bounds m)) (+ y pad (- gap))))))

(defclass row-layout (background-morph)
  ((spacing :initarg :spacing :initform 4.0 :accessor spacing)
   (padding :initarg :padding :initform 4.0 :accessor padding))
  (:default-initargs :bounds (make-rect 0 0 400 24))
  (:documentation "Arranges submorphs horizontally (left to right)."))

(defmethod layout ((m row-layout) (available rect))
  (declare (ignore available))
  (let* ((pad (padding m)) (gap (spacing m)) (x pad))
    (dolist (child (submorphs m))
      (setf (rect-x (bounds child)) x
            (rect-y (bounds child)) pad
            (rect-h (bounds child)) (- (rect-h (bounds m)) (* 2 pad)))
      (incf x (+ (rect-w (bounds child)) gap)))
    (when (submorphs m)
      (setf (rect-w (bounds m)) (+ x pad (- gap))))))
