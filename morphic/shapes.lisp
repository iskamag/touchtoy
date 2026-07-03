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

(define-shader-entity sdf-shape (vertex-entity colored-entity standalone-shader-entity gl-morph)
  ((vertex-array :initform (// 'trial 'unit-square))
   (color :initarg :fill :initform (vec 0.8 0.8 0.8 1.0))
   (corner-radius :initarg :corner-radius :initform 0.0 :accessor corner-radius)
   (stroke-width :initarg :stroke-width :initform 0.0 :accessor stroke-width)
   (stroke-color :initarg :stroke-color :initform (vec 0 0 0 0) :accessor stroke-color))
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
  (setf (uniform program "morph_stroke_color") (stroke-color s)))

;; The SDF fragment shader. The unit quad spans [-0.5,0.5] in local xy;
;; we compute the rounded-box SDF in that space and color inside. AA via
;; fwidth; stroke band optional. (objectcolor comes from colored-entity.)
(define-class-shader (sdf-shape :fragment-shader)
  "uniform vec4 objectcolor;
   uniform float morph_corner_radius;
   uniform float morph_stroke_width;
   uniform vec4  morph_stroke_color;
   in vec3 v_world_position;
   out vec4 color;

   float sdfRoundedBox(vec2 p, vec2 half_ext, float r){
     vec2 q = abs(p) - half_ext + r;
     return length(max(q,0.0)) + min(max(q.x,q.y),0.0) - r;
   }

   void main(){
     maybe_call_next_method();
     float d = sdfRoundedBox(v_world_position.xy, vec2(0.5),
                             clamp(morph_corner_radius,0.0,0.5));
     float aa = fwidth(d);
     float alpha = 1.0 - smoothstep(-aa, aa, d);
     if (morph_stroke_width > 0.0){
       float sd = abs(d) - morph_stroke_width*0.5;
       float sa = (1.0 - smoothstep(-aa, aa, sd));
       color = mix(objectcolor, morph_stroke_color, sa);
       color.a = max(alpha, sa);
     } else {
       color = vec4(objectcolor.rgb, objectcolor.a * alpha);
     }
   }")

;;; --- concrete shapes ---------------------------------------

(define-shader-entity rectangle-morph (sdf-shape) ()
  (:documentation "A filled, optionally rounded, optionally stroked rectangle."))

(define-shader-entity ellipse-morph (sdf-shape) ()
  (:documentation "A filled ellipse (uses an ellipse SDF instead of the box)."))

(define-class-shader (ellipse-morph :fragment-shader)
  "uniform vec4 objectcolor;
   in vec3 v_world_position;
   out vec4 color;

   void main(){
     maybe_call_next_method();
     float d = length(v_world_position.xy) - 0.5;
     float aa = fwidth(d);
     float alpha = 1.0 - smoothstep(-aa, aa, d);
     color = vec4(objectcolor.rgb, objectcolor.a * alpha);
   }")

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
