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

(define-shader-entity text-morph (vertex-entity textured-entity colored-entity
                                  standalone-shader-entity morph)
  ((text :initarg :text :initform "" :accessor text)
   (font-size :initarg :font-size :initform 17.0 :accessor font-size)
   (foreground :initarg :foreground :initform (vec 1 1 1 1) :accessor foreground)
   (background :initarg :background :initform (vec 0 0 0 0) :accessor background)
   (vertex-array :initform nil :accessor vertex-array)
   ;; cache key to know when to rebuild the glyph VAO
   (%cached-text :initform nil :accessor %cached-text)
   (%cached-size :initform nil :accessor %cached-size))
  (:default-initargs :bounds (make-rect 0 0 100 20))
  (:documentation "A string of text. CUT 1: ASCII bitmap glyphs."))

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
;;; deferred. For cut 1 we render the text morph as a plain filled
;;; rect in its foreground color (so it's VISIBLE and positioned
;;; correctly) and stamp the actual glyphs once the font asset is
;;; wired. This keeps the live window working while text is a stub.
;;; The recording-canvas path (paint-on) is the source of truth for
;;; export/headless.

(defmethod render :before ((m text-morph) (program shader-program))
  (apply-transforms m)
  (let* ((b (bounds m))
         (cx (+ (rect-x b) (* 0.5 (rect-w b))))
         (cy-yup (- (* -1.0 (rect-y b)) (* -0.5 (rect-h b))))
         (mat (model-matrix)))
    (midentity mat)
    (nm* mat (mtranslation (vec cx cy-yup 0.0)))
    (nm* mat (mscaling (vec (rect-w b) (rect-h b) 1.0)))
    (setf (uniform program "objectcolor")
          (if (and (> (vz (foreground m)) 0) nil) ; keep foreground as the color
              (foreground m)
              (foreground m)))))
