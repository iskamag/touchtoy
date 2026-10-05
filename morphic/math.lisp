(in-package #:touchtoy-morphic)

;;; ============================================================
;;; Math helpers for morphs: rectangles and 2D affine transforms.
;;;
;;; Vectors use Trial's math library (org.shirakumo.fraf.math) — VEC2 /
;;; VEC3 / V+ / V- / V* / VLENGTH etc. are available unqualified via
;;; CL+TRIAL. We only define the two things Trial doesn't give us:
;;;   - RECT     an axis-aligned box (bounds)
;;;   - TRANSFORM a 2D affine (translate + rotate + scale)
;;;
;;; Keeping the math pure-CL (Trial's math has no GL dependency itself)
;;; means morph trees, transforms and hit-testing are unit-testable
;;; headlessly. Trial only matters at the *rendering* seam (world.lisp,
;;; shapes.lisp) where matrices go to shaders.
;;; ============================================================

(defun df (x) (coerce x 'double-float))

(defun clamp (value low high)
  "Constrain VALUE to [LOW,HIGH]. Note this is (value low high), NOT Trial's
   (low mid high); morphic shadowed CLAMP for exactly this reason."
  (max low (min value high)))

;;; --- rectangles --------------------------------------------

(defstruct (rect (:constructor %make-rect (x y w h)) (:copier copy-rect))
  "An axis-aligned rectangle in morph-local or world coordinates.
  X,Y is the top-left corner; W,H the size. Origin convention: +Y down
  (screen-like), to match how morphs think about layout (row 0 at top).
  Slots are untyped (NUMBER) so single-floats/integers flow through
  without constant-conflict warnings; make-rect coerces on construct."
  (x 0.0d0)
  (y 0.0d0)
  (w 0.0d0)
  (h 0.0d0))

(defun make-rect (x y w h)
  "Construct a rect, coercing coordinates to double-float (so integer
  literals like (make-rect 0 0 100 50) work)."
  (%make-rect (df x) (df y) (df w) (df h)))

(defun rect-right (r) (+ (rect-x r) (rect-w r)))
(defun rect-bottom (r) (+ (rect-y r) (rect-h r)))

(defun rect-contains-p (r px py)
  "Is point (PX,PY) inside R? Half-open: [x, x+w) × [y, y+h)."
  (and (<= (rect-x r) px) (< px (rect-right r))
       (<= (rect-y r) py) (< py (rect-bottom r))))

(defun rect-intersect (a b)
  "Intersection of A and B, or NIL if disjoint."
  (let ((x1 (max (rect-x a) (rect-x b)))
        (y1 (max (rect-y a) (rect-y b)))
        (x2 (min (rect-right a) (rect-right b)))
        (y2 (min (rect-bottom a) (rect-bottom b))))
    (when (and (< x1 x2) (< y1 y2))
      (make-rect x1 y1 (- x2 x1) (- y2 y1)))))

(defun rect-union (a b)
  "Smallest rect containing both A and B."
  (let ((x1 (min (rect-x a) (rect-x b)))
        (y1 (min (rect-y a) (rect-y b)))
        (x2 (max (rect-right a) (rect-right b)))
        (y2 (max (rect-bottom a) (rect-bottom b))))
    (make-rect x1 y1 (- x2 x1) (- y2 y1))))

;;; --- 2D affine transforms ----------------------------------
;;;
;;; A morph transform is translate + rotation (radians, about the
;;; morph's local origin) + scale. Rotation is the one piece that
;;; breaks axis-alignment, so most layout/hit-testing happens in the
;;; morph's OWN local coords (before its transform); the world only
;;; needs the transform when projecting points up/down the tree.

(defstruct (affine (:constructor %make-affine)
                      (:copier copy-affine))
  (tx      0.0d0)
  (ty      0.0d0)
  (rotate  0.0d0)   ; radians
  (sx      1.0d0)
  (sy      1.0d0))

(defun identity-transform () (%make-affine))

(defun make-transform (&key (translate (vec 0 0)) (rotate 0.0) (scale (vec 1 1)))
  "Construct a transform. TRANSLATE and SCALE are vec2; ROTATE is radians."
  (%make-affine :tx (vx translate) :ty (vy translate)
                   :rotate (df rotate)
                   :sx (vx scale) :sy (vy scale)))

(defun transform-translate (tr) (vec (affine-tx tr) (affine-ty tr)))
(defun (setf transform-translate) (v tr)
  (setf (affine-tx tr) (vx v) (affine-ty tr) (vy v)) v)

(defun transform-scale (tr) (vec (affine-sx tr) (affine-sy tr)))
(defun (setf transform-scale) (v tr)
  (setf (affine-sx tr) (vx v) (affine-sy tr) (vy v)) v)

(defun transform-rotate (tr) (affine-rotate tr))
(defun (setf transform-rotate) (v tr) (setf (affine-rotate tr) v))
(defun transform-sx (tr) (affine-sx tr))
(defun (setf transform-sx) (v tr) (setf (affine-sx tr) v))
(defun transform-sy (tr) (affine-sy tr))
(defun (setf transform-sy) (v tr) (setf (affine-sy tr) v))

(defun transform-matrix (tr)
  "A 3×3 affine as 6 values (m11 m12 m21 m22 m31 m32, row-major), mapping
  local (lx,ly) -> world (wx,wy) where wx = m11*lx + m21*ly + m31.
  Order applied: scale, then rotate, then translate (a morph rotates
  about its own origin and is then placed)."
  (let* ((sx (affine-sx tr)) (sy (affine-sy tr))
         (c (cos (affine-rotate tr))) (s (sin (affine-rotate tr))))
    (values (* c sx) (* (- s) sx)
            (* s sy) (* c sy)
            (affine-tx tr) (affine-ty tr))))

(defun apply-transform-to-point (tr px py)
  "Map a local point through TR. Returns (values wx wy).
  Order: scale, then rotate, then translate."
  (multiple-value-bind (m11 m12 m21 m22 m31 m32) (transform-matrix tr)
    (values (+ (* m11 px) (* m21 py) m31)
            (+ (* m12 px) (* m22 py) m32))))

(defun apply-transform-to-rect (tr r)
  "Axis-aligned bounding box of TR applied to rect R (the AABB of the four
  transformed corners). Used for world-space bounds when a morph rotates."
  (flet ((tp (px py) (multiple-value-list (apply-transform-to-point tr px py))))
    (let* ((p1 (tp (rect-x r) (rect-y r)))
           (p2 (tp (rect-right r) (rect-y r)))
           (p3 (tp (rect-x r) (rect-bottom r)))
           (p4 (tp (rect-right r) (rect-bottom r)))
           (xs (list (first p1) (first p2) (first p3) (first p4)))
           (ys (list (second p1) (second p2) (second p3) (second p4)))
           (xmin (apply #'min xs)) (xmax (apply #'max xs))
           (ymin (apply #'min ys)) (ymax (apply #'max ys)))
      (make-rect xmin ymin (- xmax xmin) (- ymax ymin)))))

(defun transform-point-into (tr wx wy)
  "Inverse of APPLY-TRANSFORM-TO-POINT: map a world point into TR's local
  space. Solves the 2x2 linear system [[m11,m21],[m12,m22]]·(px,py) =
  (wx−tx, wy−ty) via Cramer's rule, so it is correct for any TRS combo.
  For singular transforms (det=0) returns the input unchanged."
  (multiple-value-bind (m11 m12 m21 m22 m31 m32) (transform-matrix tr)
    (let* ((rhs-x (- wx m31)) (rhs-y (- wy m32))
           (det (- (* m11 m22) (* m21 m12))))
      (if (zerop det)
          (values wx wy)
          (values (/ (- (* m22 rhs-x) (* m21 rhs-y)) det)   ; px
                  (/ (- (* m11 rhs-y) (* m12 rhs-x)) det)))))) ; py

(defun rect-in-ancestor (child-bounds child-transform)
  "AABB of CHILD-BOUNDS (in child-local coords) once CHILD-TRANSFORM applies."
  (apply-transform-to-rect child-transform child-bounds))
