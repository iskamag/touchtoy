(in-package #:touchtoy-morphic)

;;; ============================================================
;;; Shape morphs — the 2D vector primitives, SDF-shaded.
;;;
;;; Each shape is a morph AND a Trial shader-entity. It renders itself
;;; by drawing a unit quad and evaluating an analytic SDF in the fragment
;;; shader (resolution-independent, anti-aliased via fwidth) — the
;;; "modern, GL-minded" vector path: no CPU tessellation, smooth at any
;;; zoom, symmetric with the 3D SDF story.
;;;
;;; Positioning is done the Trial-manual way: shapes inherit GL-MORPH
;;; (a transformed-entity), and GL-MORPH's APPLY-TRANSFORMS writes the
;;; morph's bounds+affine into the model-matrix via translate/scale/
;;; rotate. Uniforms are set in UPDATE-UNIFORMS :AFTER (the manual's
;;; prescribed method), not in RENDER :BEFORE.
;;;
;;; These also implement PAINT-ON for the recording canvas (export /
;;; headless), keeping the tree backend-neutral.
;;; ============================================================

(define-pool morphic)

;;; --- the colored-quad base shared by shapes ----------------
;;;
;;; FILL is the public name for the shape's color; it reads/writes the
;;; COLOR slot inherited from colored-entity (which already feeds the
;;; objectcolor uniform via colored-entity's own update-uniforms path).

(define-shader-entity sdf-shape (vertex-entity colored-entity gl-morph)
  ((vertex-array :initform (// 'trial 'unit-square))
   (color :initarg :fill :initform (vec 0.8 0.8 0.8 1.0))
   (corner-radius :initarg :corner-radius :initform 0.0 :accessor corner-radius)
   (stroke-width :initarg :stroke-width :initform 0.0 :accessor stroke-width)
   (stroke-color :initarg :stroke-color :initform (vec 0 0 0 0) :accessor stroke-color)
   (glow-strength :initarg :glow-strength :initform 0.3
                  :accessor glow-strength))
  (:default-initargs :bounds (make-rect 0 0 50 50)))

;; FILL is the user-facing accessor; it aliases the inherited COLOR slot
;; (trial:colored-entity's COLOR), so colored-entity's objectcolor wiring
;; works for free and there's no second source of truth. QUALIFY color as
;; trial:color — our package shadows COLOR, so the bare symbol would
;; resolve to the (undefined) shadowed one.
(defmethod fill ((s sdf-shape)) (trial:color s))
(defmethod (setf fill) (new-fill (s sdf-shape)) (setf (trial:color s) new-fill))

;; SDF uniforms (objectcolor is already set by colored-entity). Set in
;; UPDATE-UNIFORMS :AFTER — the manual's prescribed method
;; (docs/shaders.mess) — not in RENDER :BEFORE.
(defmethod update-uniforms :after ((s sdf-shape) program)
  (setf (uniform program "morph_corner_radius") (corner-radius s))
  (setf (uniform program "morph_stroke_width") (stroke-width s))
  (setf (uniform program "morph_stroke_color") (stroke-color s))
  (setf (uniform program "morph_glow_strength") (glow-strength s))
  (setf (uniform program "morph_shape_kind")
        (if (typep s 'ellipse-morph) 1 0)))

;; The SDF shaders. The unit quad spans [-0.5,0.5] in local xy; we
;; evaluate shape SDFs in that space for anti-aliasing via fwidth. Stroke
;; band is optional. `objectcolor' is declared and set by colored-entity.
;; No `standalone-shader-entity': we use @after/@around qualifiers to plug
;; into Trial's class-shader composition without replacing the whole
;; vertex/fragment pipeline.

(define-class-shader (sdf-shape :vertex-shader)
  "out vec2 v_local_position;

   void main@after(){
     v_local_position = position.xy;
   }")

(define-class-shader (sdf-shape :fragment-shader)
  "uniform vec4 objectcolor;
   uniform float morph_corner_radius;
   uniform float morph_stroke_width;
   uniform vec4  morph_stroke_color;
   uniform float morph_glow_strength;
   uniform int   morph_shape_kind;
   in vec2 v_local_position;

   float sdfRoundedBox(vec2 p, vec2 half_ext, float r){
     vec2 q = abs(p) - half_ext + r;
     return length(max(q, 0.0)) + min(max(q.x, q.y), 0.0) - r;
   }

   void main@around(){
     float d;
     if (morph_shape_kind == 1){
       d = length(v_local_position) - 0.5;
     } else {
       d = sdfRoundedBox(v_local_position, vec2(0.5),
                         clamp(morph_corner_radius, 0.0, 0.5));
     }
     float aa = fwidth(d);
     float alpha = 1.0 - smoothstep(-aa, aa, d);

     // base fill (translucent for the glass look) + optional stroke
     vec4 base;
     if (morph_stroke_width > 0.0){
       float sd = abs(d) - morph_stroke_width * 0.5;
       float sa = 1.0 - smoothstep(-aa, aa, sd);
       base = mix(objectcolor, morph_stroke_color, sa);
       base.a = max(alpha * objectcolor.a, sa);
     } else {
       base = vec4(objectcolor.rgb, objectcolor.a * alpha);
     }

     // glass edge: a Fresnel-ish highlight just inside the surface, sold as
     // a bright rim where the shape 'faces' the viewer.
     float rim = 1.0 - smoothstep(-0.06, 0.0, d);   // bright just inside d=0
     vec3 edge = vec3(0.722, 0.871, 0.922) * rim;   // #b8deeb-ish

     // soft outer glow: the SDF distance *outward* fades a halo. Cheap.
     float glow = smoothstep(0.0, 0.18, d) * (1.0 - smoothstep(0.0, 0.18, d));
     glow = exp(-d * 18.0);                          // exponential falloff outside
     glow = clamp(glow, 0.0, 1.0) * morph_glow_strength;
     vec3 glowCol = vec3(0.310, 0.839, 0.769);      // #4fd6c4 bioluminescent

     vec3 col = base.rgb + edge * alpha * 0.45 + glowCol * glow;
     color = vec4(col, max(base.a, glow * 0.6));
   }")

;;; --- concrete shapes ---------------------------------------

(define-shader-entity rectangle-morph (sdf-shape) ()
  (:documentation "A filled, optionally rounded, optionally stroked rectangle."))

(define-shader-entity ellipse-morph (sdf-shape) ()
  (:documentation "A filled ellipse (uses an ellipse SDF instead of the box)."))



(define-shader-entity polygon-morph (sdf-shape)
  ((points :initarg :points :initform nil :accessor points))
  (:documentation "A polygon. POINTS is a list of (x y) in unit-quad space.
  (Rendering uses a convex-hull SDF for cut 1; arbitrary polygons are cut 2.)"))

;;; --- paint-on (recording, backend-neutral) -----------------

(defmethod paint-on ((m rectangle-morph) (c canvas))
  (let ((b (bounds m)))
    (fill-rect c (rect-x b) (rect-y b) (rect-w b) (rect-h b)
               :fill (fill m)
               :corner-radius (corner-radius m)
               :rotation (transform-rotate (morph-transform m))
               :stroke (stroke-color m) :stroke-width (stroke-width m))))

(defmethod paint-on ((m ellipse-morph) (c canvas))
  (let ((b (bounds m)))
    (fill-ellipse c (+ (rect-x b) (* 0.5 (rect-w b)))
                    (+ (rect-y b) (* 0.5 (rect-h b)))
                    (* 0.5 (rect-w b)) (* 0.5 (rect-h b))
                    :fill (fill m))))

(defmethod paint-on ((m polygon-morph) (c canvas))
  (declare (ignore c))
  (values))
