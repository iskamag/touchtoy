(in-package #:touchtoy-morphic)

;;; ============================================================
;;; Signed Distance Fields — the Dreams model, as a pure expression
;;; tree. (References: iquilezles.org/articles/distfunctions and
;;; /articles/smin; Evans, "Learning from Failure", SIGGRAPH 2015.)
;;;
;;; Every 3D shape is an SDF: a function of a 3D point returning the
;;; signed distance to its surface (negative inside). CSG is min/max;
;;; smooth CSG uses the polynomial smin/smax. The whole thing is CPU-
;;; evaluable now (so we can test it and compute AABBs), and the same
;;; tree can later be transpiled to GLSL for a sphere-tracing shader.
;;;
;;; NOTHING here touches GL. This is the 3D stub.
;;; ============================================================

(defgeneric sd (sdf px py pz)
  (:documentation "Signed distance from point (PX,PY,PZ) to SDF's surface.
  Negative inside, positive outside, ~zero on the surface."))

;;; --- leaf SDFs (analytic, from iquilezles) -----------------

(defclass sdf () ())

(defclass sdf-sphere (sdf)
  ((radius :initarg :radius :initform 1.0d0 :reader sdf-radius)))

(defmethod sd ((s sdf-sphere) px py pz)
  (- (sqrt (+ (* px px) (* py py) (* pz pz))) (sdf-radius s)))

(defclass sdf-box (sdf)
  ((half :initarg :half :initform (vec3 1 1 1) :reader sdf-half)))

(defmethod sd ((s sdf-box) px py pz)
  ;; iquilezles sdBox: q = abs(p) - half; length(max(q,0)) + min(max(qx,qy,qz),0)
  (let* ((h (sdf-half s))
         (qx (- (abs px) (vx h)))
         (qy (- (abs py) (vy h)))
         (qz (- (abs pz) (vz h)))
         (outside (sqrt (+ (expt (max qx 0.0d0) 2)
                           (expt (max qy 0.0d0) 2)
                           (expt (max qz 0.0d0) 2))))
         (inside (min (max qx (max qy qz)) 0.0d0)))
    (+ outside inside)))

(defclass sdf-torus (sdf)
  ((major :initarg :major :initform 1.0d0 :reader sdf-major)
   (minor :initarg :minor :initform 0.3d0 :reader sdf-minor)))

(defmethod sd ((s sdf-torus) px py pz)
  ;; sdTorus in the XZ plane: q = (length(p.xz) - major, p.y); length(q) - minor
  (let ((qx (- (sqrt (+ (* px px) (* pz pz))) (sdf-major s))))
    (- (sqrt (+ (* qx qx) (* py py))) (sdf-minor s))))

(defclass sdf-plane (sdf)
  ((height :initarg :height :initform 0.0d0 :reader sdf-height)))

(defmethod sd ((s sdf-plane) px py pz)
  (declare (ignore px pz))
  (- py (sdf-height s)))

;;; --- hard CSG: min / max of distances ----------------------

(defclass sdf-binop (sdf)
  ((a :initarg :a :reader sdf-a) (b :initarg :b :reader sdf-b)))

(defclass sdf-union     (sdf-binop) ())
(defclass sdf-intersect (sdf-binop) ())
(defclass sdf-subtract  (sdf-binop) ())   ; a minus b

(defmethod sd ((s sdf-union)     px py pz) (min (sd (sdf-a s) px py pz)
                                                (sd (sdf-b s) px py pz)))
(defmethod sd ((s sdf-intersect) px py pz) (max (sd (sdf-a s) px py pz)
                                                (sd (sdf-b s) px py pz)))
(defmethod sd ((s sdf-subtract)  px py pz) (max (sd (sdf-a s) px py pz)
                                                (- (sd (sdf-b s) px py pz))))

;;; --- smooth CSG: the polynomial smin/smax ------------------
;;; iquilezles' quadratic smin: never overestimates distance, cheap.
;;; k is the blend radius; larger = softer.

(defun smin (a b k)
  "Quadratic polynomial smooth-min of A and B with blend radius K.
  iquilezles: h = clamp(0.5+0.5*(b-a)/k,0,1); result = mix(b,a,h) - k*h*(1-h).
  Equal values are unchanged: smin(x,x,*) = x."
  (let ((h (max 0.0d0 (min 1.0d0 (+ 0.5d0 (* 0.5d0 (/ (- b a) k)))))))
    (- (+ (* (- 1.0d0 h) b) (* h a))      ; mix(b, a, h)
       (* k h (- 1.0d0 h)))))

(defun smax (a b k)
  "Smooth-max = -smin(-a,-b,k)."
  (- (smin (- a) (- b) k)))

(defclass sdf-smooth-binop (sdf-binop)
  ((k :initarg :k :initform 0.3d0 :reader sdf-k)))

(defclass sdf-smooth-union     (sdf-smooth-binop) ())
(defclass sdf-smooth-intersect (sdf-smooth-binop) ())
(defclass sdf-smooth-subtract  (sdf-smooth-binop) ())

(defmethod sd ((s sdf-smooth-union)     px py pz)
  (smin (sd (sdf-a s) px py pz) (sd (sdf-b s) px py pz) (sdf-k s)))
(defmethod sd ((s sdf-smooth-intersect) px py pz)
  (smax (sd (sdf-a s) px py pz) (sd (sdf-b s) px py pz) (sdf-k s)))
(defmethod sd ((s sdf-smooth-subtract)  px py pz)
  (smax (sd (sdf-a s) px py pz) (- (sd (sdf-b s) px py pz)) (sdf-k s)))

;;; --- rigid transforms on the field -------------------------
;;; These WRAP another SDF (the FIELD slot). Sampling a transformed
;;; field means: inverse-transform the sample point, then ask the
;;; wrapped field. (Translate: subtract the offset; Scale: divide by
;;; the factor and re-multiply the distance.)

(defclass sdf-transform (sdf)
  ((field :initarg :field :initform nil :accessor sdf-field)))

(defclass sdf-translate (sdf-transform)
  ((offset :initarg :offset :initform (vec3 0 0 0) :reader sdf-offset)))

(defmethod sd ((s sdf-translate) px py pz)
  (let ((o (sdf-offset s)))
    (sd (sdf-field s)
        (- px (vx o)) (- py (vy o)) (- pz (vz o)))))

(defclass sdf-rotate (sdf-transform)
  ;; STUB: a 3x3 matrix (9 doubles, row-major). Sampling applies M^T
  ;; (the inverse for a rotation). Full matrix plumbing deferred — the
  ;; default is identity, so this currently passes the point through.
  ((matrix :initarg :matrix :reader sdf-matrix)))

(defmethod sd ((s sdf-rotate) px py pz)
  (sd (sdf-field s) px py pz))

(defclass sdf-scale (sdf-transform)
  ((factor :initarg :factor :initform 1.0d0 :reader sdf-factor)))

(defmethod sd ((s sdf-scale) px py pz)
  ;; scaling the field by f: sample at p/f, then multiply distance by f.
  (let* ((f (sdf-factor s)) (inv (/ 1.0d0 f)))
    (* f (sd (sdf-field s) (* px inv) (* py inv) (* pz inv)))))

;;; --- the sdf-morph (3D morph; rendering deferred) ----------

(defclass sdf-morph (morph)
  ((field :initarg :field :initform nil :reader field)
   (paint :initarg :paint :initform (vec3 0.8d0 0.8d0 0.8d0) :accessor paint))
  (:default-initargs :bounds (make-rect -100 -100 200 200)))

;;; --- CPU sphere tracer (offline verification only) ---------

(defun trace-ray (field ox oy oz dx dy dz
                  &key (max-steps 128) (max-dist 100.0d0) (epsilon 0.001d0))
  "March a ray from O in direction D through FIELD. Returns (values hit-p distance steps).
  For offline/test rendering only — the real path is a GLSL shader later."
  (let ((tval 0.0d0) (steps 0) (hit nil))
    (block march
      (dotimes (i max-steps)
        (setq steps (1+ i))
        (let* ((x (+ ox (* dx tval))) (y (+ oy (* dy tval))) (z (+ oz (* dz tval)))
               (d (sd field x y z)))
          (cond ((< d epsilon)
                 (setq hit t) (return-from march))
                ((> tval max-dist)
                 (return-from march)))
        (incf tval d))))
    (values hit tval steps)))
