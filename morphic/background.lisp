(in-package #:touchtoy-morphic)

;;; ============================================================
;;; The river — a fullscreen background shader, "stream at dusk".
;;; (DESIGN Appendix B: the PixelSense coffee-table mood — dark,
;;; always-alive, water-like. Cheap: a single curl-noise advection
;;; field over a vertical gradient, ~1-2ms, no ping-pong buffers.)
;;;
;;; Implemented as a fullscreen shader-entity (drawn first, depth-write
;;; off) rather than a separate pass: the render-pass composites morphs
;;; over it via alpha. This keeps the pipeline a single pass for cut-2;
;;; the dual-Kawase glass floor is a later pass-based polish.
;;; ============================================================

;;; The river is a FULLSCREEN-ENTITY (Trial's [-1,1] clip-space quad,
;;; vertex shader passes position straight through) + a fragment shader
;;; that synthesises the curl-noise "stream at dusk". Drawn first in the
;;; scene so morphs composite over it.

(define-shader-entity river (fullscreen-entity standalone-shader-entity trial:listener)
  ((time :initform 0.0 :accessor river-time))
  (:default-initargs :name 'river))

;; advance time on each tick so the current drifts
(define-handler (river tick) (dt)
  (incf (river-time river) dt))

;; The river is a backdrop: draw it with depth-test disabled so it never
;; occludes morphs (which also sit at z=0). Without this, the fullscreen
;; quad writes depth at z=0 and morphs drawn at z=0 fail the depth test.
;; We wrap fullscreen-entity's RENDER in WITH-PUSHED-FEATURES.
(defmethod render :around ((r river) (program shader-program))
  (trial:with-pushed-features
    (trial:disable-feature :depth-test)
    (call-next-method)))

(define-class-shader (river :fragment-shader)
  "
   uniform float tt = 0.0;
   uniform vec2  cam = vec2(0.0, 0.0);
   uniform float zm = 1.0;
   uniform vec2  zoom_center = vec2(0.5, 0.5);
   out vec4 color;

   // --- hash / value noise (cheap, no deps) ---
   float hash(vec2 p){
     p = fract(p * vec2(123.34, 456.21));
     p += dot(p, p + 45.32);
     return fract(p.x * p.y);
   }
   float noise(vec2 p){
     vec2 i = floor(p); vec2 f = fract(p);
     f = f*f*(3.0-2.0*f);
     float a = hash(i);
     float b = hash(i + vec2(1.0,0.0));
     float c = hash(i + vec2(0.0,1.0));
     float d = hash(i + vec2(1.0,1.0));
     return mix(mix(a,b,f.x), mix(c,d,f.x), f.y);
   }
   // fBm
   float fbm(vec2 p){
     float v = 0.0; float a = 0.5;
     for (int i = 0; i < 5; i++){ v += a * noise(p); p *= 2.0; a *= 0.5; }
     return v;
   }
   // approximate curl of the fBm field -> divergence-free velocity
   vec2 curl(vec2 p){
     float e = 0.1;
     float n_x = fbm(p + vec2(0.0, e)) - fbm(p - vec2(0.0, e));
     float n_y = fbm(p + vec2(e, 0.0)) - fbm(p - vec2(e, 0.0));
     return vec2(n_y, -n_x) / (2.0 * e);
   }

   void main(){
     // gl_FragCoord is window pixels; normalize to UV with aspect.
     vec2 res = vec2(960.0, 600.0); // updated per-frame ideally; cut-2 fixed
     vec2 uv  = gl_FragCoord.xy / res;

     // vertical gradient: deep water -> stream bed (screen-fixed)
     vec3 top    = vec3(0.031, 0.067, 0.110); // #08111c
     vec3 mid    = vec3(0.059, 0.125, 0.188); // #0f2030
     vec3 bottom = vec3(0.102, 0.184, 0.267); // #1a2f44
     vec3 grad = mix(top, mid, smoothstep(0.0, 0.5, uv.y));
     grad = mix(grad, bottom, smoothstep(0.5, 1.0, uv.y));

     // water texture scrolls with camera, scales with zoom
     vec2 world_uv = (uv - zoom_center) / zm + zoom_center
                     + vec2(cam.x, -cam.y) / res;
     vec2 p = world_uv * 3.0;
     vec2 vel = curl(p) * 1.5;
     // advect a few steps to streak the field
     float field = fbm(p + vel * (tt * 0.08));
     for (int i = 0; i < 3; i++){
       vel = curl(p) * 1.5;
       p += vel * 0.15;
       field = fbm(p + vel * (tt * 0.08));
     }

     // caustic streaks: bright only at the top of the field
     float streak = smoothstep(0.55, 0.95, field);
     vec3 low  = vec3(0.102, 0.184, 0.267); // #1a2f44
     vec3 mid2 = vec3(0.239, 0.478, 0.549); // #3d7a8c
     vec3 hi   = vec3(0.310, 0.839, 0.769); // #4fd6c4
     vec3 caustic = mix(low, mid2, streak);
     caustic = mix(caustic, hi, smoothstep(0.92, 1.0, field)); // jewel highlights

     // weight: the stream barely shows over the gradient; only streaks
     float w = streak * 0.55;
     vec3 col = mix(grad, caustic, w);

     // subtle vignette to pool attention center-ward
     vec2 d = uv - 0.5;
     float vig = 1.0 - dot(d,d) * 0.6;
     col *= vig;

     color = vec4(col, 1.0);
   }")

(defmethod update-uniforms :after ((r river) program)
  (setf (uniform program "tt") (river-time r))
  (when (and (boundp '*world*) (symbol-value '*world*))
    (let ((w (symbol-value '*world*)))
      (let ((zc (world-zoom-center-uv w)))
        (setf (uniform program "cam")
              (vec (float (camera-x w) 0f0)
                   (float (camera-y w) 0f0))
              (uniform program "zm")
              (float (camera-zoom w) 0f0)
              (uniform program "zoom_center")
              (vec (if zc (first zc) 0.5)
                   (if zc (second zc) 0.5)))))))
