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
