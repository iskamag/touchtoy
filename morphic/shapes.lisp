(in-package #:touchtoy-morphic)

;;; ============================================================
;;; Shape morphs — the 2D vector primitives, SDF-shaded.
;;;
;;; Each shape is a morph AND a Trial shader-entity. It renders itself
;;; by drawing a quad and evaluating an analytic SDF in the fragment
;;; shader (resolution-independent, anti-aliased via fwidth). This is
;;; the "modern, GL-minded" vector path: no CPU tessellation, smooth
;;; at any zoom, symmetric with the 3D SDF story.
;;;
;;; A morph's own affine TRANSFORM (rotate/scale) and its BOUNDS
;;; (position+size) are written into Trial's model matrix at render
;;; time, so the SDF fragment shader sees clean local coords on the
;;; unit quad. Owner transforms compose via Trial's apply-transforms.
;;;
;;; These also implement PAINT-ON for the recording canvas (export /
;;; headless), keeping the tree backend-neutral.
;;; ============================================================

;;; --- transform sync: morph -> Trial model matrix -----------
;;;
;;; Our morphs use BOUNDS (top-left + size, +Y down) + a TRANSFORM
;;; (rotate/scale). Trial's model matrix is +Y up, center-origin. We
;;; build: translate to bounds-center (in y-up pixel space), rotate
;;; about Z, scale by (w*sy, h*sx) to size the unit quad.

(defun %sync-model-matrix (morph)
  (let* ((b (bounds morph))
         (cx (+ (rect-x b) (* 0.5 (rect-w b))))
         (cy-yup (- (- (rect-h b) (rect-y b))    ; trial y = H - top
                    (* 0.5 (rect-h b))))
         (tr (morph-transform morph))
         (m (model-matrix)))
    (midentity m)
    (nm* m (mtranslation (vec cx cy-yup 0.0)))
    (unless (zerop (transform-rotate tr))
      (nm* m (mrotation +vz+ (transform-rotate tr))))
    (nm* m (mscaling (vec (* (rect-w b) (transform-sx tr))
                          (* (rect-h b) (transform-sy tr))
                          1.0)))
    m))

(defun midentity (m)
  "Set a 4x4 matrix M to identity in place. (Trial's math hasmeye only at
  construct time; this reuses an existing matrix.)"
  (let ((a (marr m)))
    (loop for i below 16 do (setf (aref a i) 0.0f0))
    (setf (aref a 0) 1.0f0 (aref a 5) 1.0f0
          (aref a 10) 1.0f0 (aref a 15) 1.0f0))
  m)

;;; --- the colored-quad base shared by shapes ----------------

(define-shader-entity sdf-shape (vertex-entity colored-entity standalone-shader-entity morph)
  ((vertex-array :initform (// 'trial 'unit-square))
   (fill :initarg :fill :initform (vec 0.8 0.8 0.8 1.0) :accessor fill)
   (stroke-color :initarg :stroke-color :initform nil :accessor stroke-color)
   (stroke-width :initarg :stroke-width :initform 0.0 :accessor stroke-width)
   (corner-radius :initarg :corner-radius :initform 0.0 :accessor corner-radius))
  (:default-initargs :bounds (make-rect 0 0 50 50)))

;; keep colored-entity's 'color slot in sync with our FILL (for the
;; objectcolor uniform), so users can set either.
(defmethod (setf fill) :after (new-fill (s sdf-shape))
  (setf (slot-value s 'color) new-fill))

(defmethod render :before ((s sdf-shape) (program shader-program))
  ;; Write this morph's bounds+transform into Trial's model matrix. (We do
  ;; NOT call apply-transforms here: standalone-shader-entities are drawn
  ;; directly, and our transform already encodes the morph's own placement.
  ;; Owner-transform composition is cut 2.)
  (%sync-model-matrix s)
  (setf (uniform program "objectcolor") (fill s))
  (setf (uniform program "morph_corner_radius") (corner-radius s))
  (setf (uniform program "morph_stroke_width") (stroke-width s))
  (setf (uniform program "morph_stroke_color")
        (or (stroke-color s) (vec 0 0 0 0))))

;; The SDF fragment shader. The unit quad spans [-0.5,0.5] in local xy;
;; we compute the rounded-box SDF in that space and color inside.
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
