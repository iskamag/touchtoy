(in-package #:touchtoy-morphic)

;;; ============================================================
;;; The canvas — a backend-neutral vector-drawing protocol that
;;; morphs paint into, plus the first (Trial/GL) backend.
;;;
;;; Two roles:
;;;
;;;   1. PROTOCOL (record/replay). A morph's PAINT-ON records commands
;;;      into a canvas. This is what makes the tree backend-neutral:
;;;      the same PAINT-ON can feed a GL canvas, an SVG canvas, a
;;;      headless test canvas. Shape morphs in shapes.lisp implement
;;;      PAINT-ON by calling these generics.
;;;
;;;   2. GL BACKEND (the "modern, GL-minded" 2D path). Each recorded
;;;      fill becomes a fullscreen quad evaluated against an analytic
;;;      SDF in the fragment shader — resolution-independent and anti-
;;;      aliased via FWIDTH. (Same trick Alloy's rect-shader uses, but
;;;      our own shaders; symmetric with the 3D SDF story in sdf.lisp.)
;;;
;;; For cut 1 the shape morphs ALSO subclass a Trial shader-entity so
;;; they render directly in the live GL path (no recording needed for
;;; the common case). The recording canvas exists for export/headless.
;;; ============================================================

;;; --- the canvas protocol (backend-neutral) -----------------

(defclass canvas () ())

(defgeneric canvas-begin (canvas) (:method ((c canvas)) (values)))
(defgeneric canvas-end   (canvas) (:method ((c canvas)) (values)))

(defgeneric fill-rect (canvas x y w h
                       &key fill corner-radius rotation stroke stroke-width)
  (:documentation "Record (or draw) a filled, optionally rounded, optionally
  rotated rectangle. FILL/STROKE are vec4 RGBA colors."))

(defgeneric fill-ellipse (canvas cx cy rx ry &key fill stroke stroke-width)
  (:documentation "Record/draw a filled ellipse with semi-axes RX, RY."))

(defgeneric fill-text (canvas x y string &key fill font-size)
  (:documentation "Record/draw a string at (X,Y)."))

;;; --- a recording canvas (for export / headless tests) -------

(defclass record-canvas (canvas)
  ((commands :accessor canvas-commands :initform nil)))

(defun make-record-canvas () (make-instance 'record-canvas))

(defmethod canvas-begin ((c record-canvas)) (setf (canvas-commands c) nil))

(defmacro %rec (c op &rest args)
  `(push (list ',op ,@args) (canvas-commands ,c)))

(defmethod fill-rect ((c record-canvas) x y w h &key fill corner-radius rotation stroke stroke-width)
  (%rec c :rect x y w h :fill fill :corner-radius corner-radius
            :rotation rotation :stroke stroke :stroke-width stroke-width))
(defmethod fill-ellipse ((c record-canvas) cx cy rx ry &key fill stroke stroke-width)
  (%rec c :ellipse cx cy rx ry :fill fill :stroke stroke :stroke-width stroke-width))
(defmethod fill-text ((c record-canvas) x y string &key fill font-size)
  (%rec c :text x y string :fill fill :font-size font-size))

(defmethod canvas-end ((c record-canvas))
  (setf (canvas-commands c) (nreverse (canvas-commands c))))

;;; --- SDF helpers shared by the GL path ---------------------
;;;
;;; These are the SAME math as sdf.lisp's leaves but in 2D — kept here
;;; (not exported from sdf.lisp) because 2D SDFs are a rendering detail
;;; of vector shapes, not part of the 3D field model.

(defun sd2-rounded-box (px py half-w half-h r)
  "2D signed distance to a rounded box centered at origin. (iquilezles.)"
  (let ((qx (abs px) ) (qy (abs py)))
    (let ((dx (- qx half-w)) (dy (- qy half-h)))
      (flet ((vmax (a b) (max a b)))
        ;; inner point check uses r to keep corners round
        (let* ((rrx (+ dx r)) (rry (+ dy r)))
          (declare (ignore rrx rry))
          (+ (- (sqrt (+ (expt (max (+ dx r) 0.0d0) 2)
                         (expt (max (+ dy r) 0.0d0) 2)))
                (min (max dx r 0.0d0)
                     (min (max (+ dx r) (+ dy r)) 0.0d0)))))))))

(defun sd2-ellipse (px py rx ry)
  "2D signed distance to an ellipse centered at origin with semi-axes RX,RY.
  Approximate (iquilezles' exact 2D ellipse SDF is iterative; this is the
  common closed-form approximation, fine for AA)."
  (let* ((k1 (sqrt (- (* rx rx) (* ry ry))))
         (k0 0.0d0)
         (px2 (if (< px 0.0d0) (+ rx px (- k1)) (+ rx px k1)))
         (py2 ry)
         (s 1.0d0)
         ;; flip if point is "above" the ellipse diagonal
         )
    (declare (ignore k0 px2 py2 s))
    ;; Use the simpler, always-stable approximation: normalize, then
    ;; length(p/semiAxes) gives a good proxy.
    (let* ((nx (/ px rx)) (ny (/ py ry))
           (mag (sqrt (+ (* nx nx) (* ny ny))))
           ;; scale back roughly by min axis for a sane distance
           (scale (min rx ry)))
      (* (- mag 1.0d0) scale))))
