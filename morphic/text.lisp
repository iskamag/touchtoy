(in-package #:touchtoy-morphic)

;;; ============================================================
;;; text-morph — a string rendered as a morph.
;;;
;;; CUT 1 SCOPE: ASCII, monospace, via Trial's built-in ASCII bitmap
;;; font (debug-text approach). This keeps the dep surface small and
;;; the text path entirely within our own morph framework (no Alloy).
;;; The slot shape is forward-compatible with an MSDF/Unicode upgrade
;;; later: FONT-SIZE, FOREGROUND, the string itself.
;;; ============================================================

(define-shader-entity text-morph (vertex-entity colored-entity
                                  standalone-shader-entity gl-morph)
  ((text :initarg :text :initform "" :accessor text)
   (font-size :initarg :font-size :initform 17.0 :accessor font-size)
   ;; FOREGROUND aliases the inherited COLOR slot (which feeds objectcolor).
   (color :initarg :foreground :initform (vec 1 1 1 1))
   (background :initarg :background :initform (vec 0 0 0 0) :accessor background)
   (vertex-array :initform nil :accessor vertex-array)
   ;; cache key to know when to rebuild the glyph VAO
   (%cached-text :initform nil :accessor %cached-text)
   (%cached-size :initform nil :accessor %cached-size))
  (:default-initargs :bounds (make-rect 0 0 100 20))
  (:documentation "A string of text. CUT 1: ASCII bitmap glyphs (stub — for now
  renders as a solid foreground-colored rect; glyph baking is cut 2)."))

;; FOREGROUND aliases the inherited COLOR slot, like FILL on sdf-shape.
(defmethod foreground ((m text-morph)) (trial:color m))
(defmethod (setf foreground) (new-fg (m text-morph)) (setf (trial:color m) new-fg))

(defmethod (setf text) :after (new-text (m text-morph))
  (declare (ignore new-text))
  (mark-dirty m))

(defmethod (setf font-size) :after (new-size (m text-morph))
  (declare (ignore new-size))
  (mark-dirty m))

(defmethod paint-on ((m text-morph) (c canvas))
  (let ((b (bounds m)))
    (fill-text c (rect-x b) (rect-y b) (text m)
               :fill (foreground m) :font-size (font-size m))))

;;; NOTE: full glyph-baking + VAO building for the live GL path is
;;; deferred (cut 2). For cut 1 the text morph renders as a plain filled
;;; rect in its foreground color — positioned correctly via GL-MORPH's
;;; apply-transforms, colored via colored-entity's objectcolor wiring.
;;; The recording-canvas path (paint-on) is the source of truth for
;;; export/headless.
