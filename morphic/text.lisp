(in-package #:touchtoy-morphic)

;;; ============================================================
;;; text-morph — a string rendered as a morph, via Trial's built-in
;;; ASCII bitmap font (the trial:ascii asset + print-ascii-text VAO
;;; baking that debug-text uses). We subclass debug-text for the font
;;; machinery and GL-MORPH so the morph's BOUNDS positions it through
;;; the standard apply-transforms pipeline.
;;;
;;; CUT 1 SCOPE: ASCII, monospace 9x17 glyphs (the trial:ascii atlas).
;;; The slot shape is forward-compatible with an MSDF/Unicode upgrade
;;; later (FONT-SIZE, FOREGROUND, the string). ASCII is fine for labels
;;; / inspector / transcript while the system is being built.
;;; ============================================================

(define-shader-entity text-morph (trial:debug-text gl-morph)
  ()
  (:default-initargs :bounds (make-rect 0 0 100 20)
                     :foreground (vec 1 1 1 1))
  (:documentation "A string of text. CUT 1: ASCII bitmap glyphs (9x17) via
  the trial:ascii asset. Inherits TEXT/FONT-SIZE/FOREGROUND/BACKGROUND from
  debug-text; the morph's BOUNDS position it through apply-transforms."))

;; debug-text is a located-entity, so Trial's own transformed-entity path
;; would also try to position it from its LOCATION slot. Our GL-MORPH
;; apply-transforms already drives the model-matrix from BOUNDS, so neutral
;; the location (keep it at origin; GL-MORPH's translate is what matters).
(defmethod shared-initialize :after ((m text-morph) slots &key)
  (declare (ignore slots))
  ;; build the glyph VAO + bake the current text (debug-text lazily does
  ;; this in its own shared-initialize when vertex-array is unbound).
  (unless (slot-boundp m 'trial::vertex-array)
    (setf (trial:text m) (trial:text m))))

(defmethod paint-on ((m text-morph) (c canvas))
  ;; font-size isn't exported by trial; read the slot directly for the
  ;; (backend-neutral) recording canvas. The live GL path uses debug-text's
  ;; own font-size handling.
  (let ((b (bounds m)))
    (fill-text c (rect-x b) (rect-y b) (trial:text m)
               :fill (trial:foreground m)
               :font-size (slot-value m 'trial::font-size))))

;; GL-MORPH's apply-transforms scales by bounds width/height, which is correct
;; for the unit-quad SDF shapes but completely wrong for debug-text's glyph
;; vertices (they are already in pixel-like coordinates).  Override here so
;; text is positioned at the bottom-left of its bounds and scaled to fit.
;;
;; debug-text draws upward from the origin, so the origin must land at the
;; bounds bottom-left in Trial's y-up space.
(defmethod apply-transforms :around ((m text-morph))
  (let* ((b (bounds m))
         (H (let ((ctx (ignore-errors (trial:context trial:+main+))))
              (if ctx (trial:height ctx) 0.0)))
         (world (find-world m))
         (zoom (if world (camera-zoom world) 1.0d0))
         (cam-x (if world (camera-x world) 0.0d0))
         (cam-y (if world (camera-y world) 0.0d0))
         ;; bottom-left of bounds in Trial space
         (tx (* (- (rect-x b) cam-x) zoom))
         (ty (- H (* (- (+ (rect-y b) (rect-h b)) cam-y) zoom)))
         (size (trial:size m))
         (text-w (vx size))
         (text-h (vy size))
         (scale-x (if (> text-w 0) (/ (rect-w b) text-w) 1.0))
         (scale-y (if (> text-h 0) (/ (rect-h b) text-h) 1.0)))
    ;; Replace the matrix that gl-morph would have corrupted.
    (trial:reset-matrix (trial:model-matrix))
    (trial:translate-by tx ty 0.0 (trial:model-matrix))
    (trial:scale-by scale-x scale-y 1.0 (trial:model-matrix))))

;; The VAO is created in shared-initialize but may not be GPU-allocated yet
;; when the render loop first sees a dynamically-added text-morph (the shader
;; program is cached, so standalone-shader-entity thinks we're ready, but the
;; per-instance vertex-array still needs staging).  Skip rendering until it's
;; allocated.
(defmethod render ((m text-morph) (program shader-program))
  (when (and (slot-boundp m 'trial::vertex-array)
             (trial:allocated-p (trial:vertex-array m)))
    (call-next-method)))
