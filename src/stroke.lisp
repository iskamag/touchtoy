(in-package #:touchtoy)

;;; ============================================================
;;; Data types
;;; ============================================================

(defstruct point (x 0d0 :type double-float) (y 0d0 :type double-float) (t 0))

(defstruct stroke
  (points nil :type list)
  (finger 0)
  (start 0 :type real)
  (end   0 :type real)
   (consumed nil))   ; t if eaten by the live channel (drag/scroll); skip discrete

(defun stroke-duration (stroke)
  "Duration in the same units as point/stroke timestamps."
  (- (stroke-end stroke) (stroke-start stroke)))

;;; ============================================================
;;; Gesture classes
;;; ============================================================

(defclass gesture ()
  ((points :initarg :points :reader gesture-points :initform nil)))

(defclass dot (gesture) ())
(defclass line (gesture)
  ((direction :initarg :direction :reader line-direction)))
(defclass corner (gesture)
  ((direction   :initarg :direction   :reader corner-direction)
   (orientation :initarg :orientation :reader corner-orientation :initform :cw)))
(defclass circle (gesture)
  ((orientation :initarg :orientation :reader circle-orientation)))
(defclass scratch (gesture)
  ((inner :initarg :inner :reader scratch-inner)))
(defclass half-scratch (gesture)
  ((inner :initarg :inner :reader half-scratch-inner)
   (direction :initarg :direction :reader half-scratch-direction :initform nil)))
;; Multitouch tokens
(defclass expand (gesture)
  ((count :initarg :count :reader expand-count)
   (centroid :initarg :centroid :reader expand-centroid)))
(defclass shrink (gesture)
  ((count :initarg :count :reader shrink-count)
   (centroid :initarg :centroid :reader shrink-centroid)))
(defclass pan (gesture)
  ((count :initarg :count :reader pan-count)
   (direction :initarg :direction :reader pan-direction)
   (centroid :initarg :centroid :reader pan-centroid)))
;; NOTE: there is deliberately no `twist` token.  A rotation on a flat surface
;; is not a gesture a human hand performs naturally with two contacts; it is
;; really a held modifier plus one or more corners.  The decomposition below
;; still measures rotation, but only to *reject* an orbiting pinch, never to
;; emit a token.  See docs/gesture-math.md 4.
(defclass modifier (gesture)
  ((position :initarg :position :reader modifier-position)))
;; An annotated tap, a dot that hit a canvas object. Produced by the apps,
;; not the classifier; the target slot holds the hit tt-object.
(defclass tap-object (gesture)
  ((target :initarg :target :reader tap-object-target)))

;;; ============================================================
;;; Gesture protocol
;;; ============================================================

(defgeneric gesture-kind (g))
(defmethod gesture-kind ((g dot)) :dot)
(defmethod gesture-kind ((g line)) :line)
(defmethod gesture-kind ((g corner)) :corner)
(defmethod gesture-kind ((g circle)) :circle)
(defmethod gesture-kind ((g scratch)) :scratch)
(defmethod gesture-kind ((g half-scratch)) :half-scratch)
(defmethod gesture-kind ((g expand)) :expand)
(defmethod gesture-kind ((g shrink)) :shrink)
(defmethod gesture-kind ((g pan)) :pan)
(defmethod gesture-kind ((g modifier)) :modifier)
(defmethod gesture-kind ((g tap-object)) :tap-object)

(defgeneric gesture-direction (g))
(defmethod gesture-direction ((g line)) (line-direction g))
(defmethod gesture-direction ((g corner)) (corner-direction g))
(defmethod gesture-direction ((g circle)) (circle-orientation g))
(defmethod gesture-direction ((g half-scratch)) (half-scratch-direction g))
(defmethod gesture-direction ((g pan)) (pan-direction g))
(defmethod gesture-direction ((g gesture)) nil)

(defgeneric gesture-from (g))
(defmethod gesture-from ((g gesture))
  (let ((pts (gesture-points g)))
    (when pts (let ((p (first pts))) (list (point-x p) (point-y p))))))

(defgeneric gesture-to (g))
(defmethod gesture-to ((g gesture))
  (let ((pts (gesture-points g)))
    (when pts (let ((p (car (last pts)))) (list (point-x p) (point-y p))))))

(defgeneric gesture-bbox (g))
(defmethod gesture-bbox ((g gesture))
  (let ((pts (gesture-points g)))
    (when pts (multiple-value-bind (xmin ymin xmax ymax) (bbox pts)
                (list xmin ymin xmax ymax)))))

(defun gesture-inner (g)
  (cond ((typep g 'scratch) (scratch-inner g))
        ((typep g 'half-scratch) (half-scratch-inner g))
        (t nil)))

;;; ============================================================
;;; Tuning  (see docs/gesture-math.md 7)
;;; ============================================================

(defparameter *resample-n*         64)
(defparameter *dot-max-diag*       38.0d0)
(defparameter *dot-max-length*     90.0d0)
(defparameter *line-straightness*  0.88d0)   ; |chord|/len above this => line
(defparameter *corner-lo-turning*  (* 0.30d0 pi))
(defparameter *corner-hi-turning*  (* 0.85d0 pi))
(defparameter *corner-monotone*    0.62d0)   ; |Theta|/G -- arc, not an S
(defparameter *circle-min-turning* (* 1.25d0 pi))
(defparameter *circle-monotone*    0.58d0)
(defparameter *vertex-turning*     (* 0.30d0 pi))  ; theta_vertex : min cusp turn
(defparameter *vertex-peak-ratio*  1.9d0)     ; cusp must beat 1.9x mean windowed turn
(defparameter *vertex-window-frac* 1/12)      ; w = N/12
(defparameter *fold-angle*         (* 0.30d0 pi))  ; phi_fold scratch<->half-scratch
(defparameter *overlap-residual*   0.22d0)    ; epsilon_overlap (/ S)
(defparameter *mirror-residual*    0.30d0)    ; epsilon_mirror  (/ S)
(defparameter *smooth-alpha*       0.5d0)
(defparameter *smooth-passes*      3)        ; jitter rejection before turning math
(defparameter *seg-min-pts*        4)

;;; ============================================================
;;; Geometry primitives
;;; ============================================================

(declaim (inline wrap-angle))
(defun wrap-angle (a) (atan (sin a) (cos a)))

(defun distance (a b)
  (sqrt (+ (expt (- (point-x a) (point-x b)) 2)
           (expt (- (point-y a) (point-y b)) 2))))

(defun path-length (points)
  (loop for (a b) on points while b sum (distance a b)))

(defun bbox (points)
  (values (reduce #'min points :key #'point-x)
          (reduce #'min points :key #'point-y)
          (reduce #'max points :key #'point-x)
          (reduce #'max points :key #'point-y)))

(defun bbox-diagonal (points)
  (multiple-value-bind (xmin ymin xmax ymax) (bbox points)
    (sqrt (+ (expt (- xmax xmin) 2) (expt (- ymax ymin) 2)))))

(defun stroke-scale (points)
  "Reference length S for relative thresholds: max of bbox-diagonal and a
   floor, so tiny strokes don't divide by ~0."
  (max 1.0d0 (bbox-diagonal points)))

(defun vector-angle (a b)
  (atan (- (point-y b) (point-y a)) (- (point-x b) (point-x a))))

(defun angle-between (ax ay bx by)
    "Unsigned angle in [0,pi] between vectors (ax,ay) and (bx,by)."
  (let ((na (sqrt (+ (* ax ax) (* ay ay))))
        (nb (sqrt (+ (* bx bx) (* by by)))))
    (if (or (< na 1d-9) (< nb 1d-9))
        0.0d0
        (let ((c (/ (+ (* ax bx) (* ay by)) (* na nb))))
          (acos (max -1.0d0 (min 1.0d0 c)))))))

(defparameter *tangent-stride* 3
  "Centered-difference half-width for tangent estimation.  Denoises jitter.")

(defun smooth-n (points passes &optional (alpha *smooth-alpha*))
  (dotimes (i passes points) (setf points (smooth-points points alpha))))

(defun tangent-angles (points &optional (d *tangent-stride*))
  "Tangent angle at each point via centered difference over stride D."
  (let* ((v (coerce points 'vector)) (n (length v))
         (out (make-array n :initial-element 0.0d0)))
    (dotimes (i n)
      (setf (aref out i)
            (vector-angle (aref v (max 0 (- i d))) (aref v (min (1- n) (+ i d))))))
    out))

(defun turn-deltas (points)
  "Vector of wrapped tangent-angle changes; index i holds the turn entering i."
  (let* ((tang (tangent-angles points)) (n (length tang))
         (out (make-array n :initial-element 0.0d0)))
    (loop for i from 1 below n
          do (setf (aref out i) (wrap-angle (- (aref tang i) (aref tang (1- i))))))
    out))

(defun signed-total-turning (points)
  (let ((d (turn-deltas points))) (loop for x across d sum x)))

(defun gross-turning (points)
  (let ((d (turn-deltas points))) (loop for x across d sum (abs x))))

(defun straightness (points)
  (let ((len (path-length points)))
    (if (< len 1d-6) 1.0d0
        (/ (distance (first points) (car (last points))) len))))

(defun snap8 (radians)
  "Snap an angle to one of 8 compass directions (screen coords, +y down)."
  (let ((a (mod (+ radians (/ pi 8.0d0)) (* 2.0d0 pi))))
    (case (floor a (/ pi 4.0d0))
      (0 :e) (1 :se) (2 :s) (3 :sw)
      (4 :w) (5 :nw) (6 :n) (7 :ne) (otherwise :e))))

(defun chord-direction (points)
  (snap8 (vector-angle (first points) (car (last points)))))

;;; ============================================================
;;; Resampling & smoothing
;;; ============================================================

(defun resample-list (points n)
  "Return N points equally spaced by arc length along POINTS."
  (let ((len (path-length points)))
    (if (or (< (length points) 2) (< len 1d-6))
        (copy-list points)
        (let* ((interval (/ len (1- n)))
               (out (list (first points)))
               (acc 0.0d0)
               (a (first points))
               (rest (rest points)))
          (flet ((interp (p q tv)
                   (make-point :x (+ (point-x p) (* tv (- (point-x q) (point-x p))))
                               :y (+ (point-y p) (* tv (- (point-y q) (point-y p))))
                               :t (+ (point-t p) (* tv (- (point-t q) (point-t p)))))))
            (loop while rest do
              (let* ((b (first rest)) (d (distance a b)))
                (if (>= (+ acc d) interval)
                    (let ((tv (/ (- interval acc) (max d 1d-9))))
                      (setf a (interp a b tv)) (push a out) (setf acc 0.0d0))
                    (progn (incf acc d) (setf a b) (pop rest)))))
            (let ((res (nreverse out)))
              (if (>= (length res) n) (subseq res 0 n)
                  (append res (list (car (last points)))))))))))

(defun resample (stroke n)
  (make-stroke :points (resample-list (stroke-points stroke) n)
               :finger (stroke-finger stroke)
               :start (stroke-start stroke) :end (stroke-end stroke)))

(defun smooth-points (points &optional (alpha *smooth-alpha*))
  (if (< (length points) 3) points
      (let ((side (/ (- 1.0d0 alpha) 2.0d0)))
        (cons (first points)
              (nconc (loop for rest on points while (cddr rest)
                           collect (let ((a (first rest)) (b (second rest)) (c (third rest)))
                                     (make-point
                                      :x (+ (* alpha (point-x b)) (* side (+ (point-x a) (point-x c))))
                                      :y (+ (* alpha (point-y b)) (* side (+ (point-y a) (point-y c))))
                                      :t (point-t b))))
                     (last points))))))

(defun point-at-arclen (points target)
  "Interpolate the point at arc length TARGET along POINTS."
  (when (null (rest points)) (return-from point-at-arclen (first points)))
  (let ((acc 0.0d0))
    (loop for (a b) on points while b do
      (let ((d (distance a b)))
        (when (>= (+ acc d) target)
          (let ((tv (/ (- target acc) (max d 1d-9))))
            (return-from point-at-arclen
              (make-point :x (+ (point-x a) (* tv (- (point-x b) (point-x a))))
                          :y (+ (point-y a) (* tv (- (point-y b) (point-y a))))))))
        (incf acc d)))
    (car (last points))))

;;; ============================================================
;;; 1  Primitive (single-segment) classification
;;; ============================================================

(defun dot-p (points)
  (and (< (bbox-diagonal points) *dot-max-diag*)
       (< (path-length points)   *dot-max-length*)))

(defun classify-inner (arm)
  "Classify the inner shape of a scratch/half-scratch.  An arm is only half a
   stroke (short and proportionally noisier), so it gets its own resample and
   an extra smoothing pass before the turning math, then the same primitive
   rules.  (Re-normalising here is what keeps a corner-scratch's inner a corner
   instead of decaying into a line under jitter.)"
  (if (< (length arm) *seg-min-pts*)
      (make-instance 'line :points arm :direction (chord-direction arm))
      ;; the arm is already denoised (a slice of the heavily-smoothed stroke);
      ;; just resample to restore resolution for the turning math, one light pass.
      (classify-primitive (smooth-points (resample-list arm 40)))))

(defun classify-primitive (points)
  "Classify ONE segment with no internal vertex into a primitive gesture."
  (when (< (length points) *seg-min-pts*)
    (return-from classify-primitive
      (make-instance 'line :points points :direction (chord-direction points))))
  (let* ((theta (signed-total-turning points))
         (gross (gross-turning points))
         (mono  (if (> gross 1d-6) (/ (abs theta) gross) 1.0d0)))
    (cond
      ((dot-p points)
       (make-instance 'dot :points points))
      ;; Turning-based shapes first: a quarter circle's chord is ~0.90 of its
      ;; arc length, which would otherwise trip the straightness/line test.
      ((and (<= *corner-lo-turning* (abs theta) *corner-hi-turning*)
            (> mono *corner-monotone*))
       (make-instance 'corner :points points
                      :direction (chord-direction points)
                      :orientation (if (plusp theta) :ccw :cw)))
      ((and (>= (abs theta) *circle-min-turning*) (> mono *circle-monotone*))
       (make-instance 'circle :points points
                      :orientation (if (plusp theta) :ccw :cw)))
      ((> (straightness points) *line-straightness*)
       (make-instance 'line :points points :direction (chord-direction points)))
      (t
       (make-instance 'line :points points :direction (chord-direction points))))))

;;; ============================================================
;;; 2  Vertex detection: split a stroke into segments
;;; ============================================================

(defun windowed-turning (points)
  "Vector of windowed turning τ_k: the signed turn accumulated over a small
   arc-length window centered on each index."
  (let* ((deltas (turn-deltas points))
         (n (length deltas))
         (vec (make-array n :initial-element 0.0d0))
         (h (max 1 (floor (* n *vertex-window-frac*) 2))))
    (dotimes (k n)
      (setf (aref vec k)
            (loop for j from (max 1 (- k h)) to (min (1- n) (+ k h))
                  sum (aref deltas j))))
    vec))

(defun find-vertices (points)
  "Return a sorted list of interior indices that are localised cusps.

   A cusp is a window whose turning is both large in absolute terms and a
   prominent PEAK relative to the mean windowed turning of the whole stroke.
   The peak test (not |τ|/G) is what distinguishes a sharp corner from a
   smooth circle (a circle's windowed turning is uniform with peak≈mean),
   while a cusp spikes far above the mean; unlike |τ|/G it still fires when
   the arms themselves are curved (a scratch of an arc)."
  (let* ((n (length points))
         (tau (windowed-turning points))
         (w (max 2 (floor (* n *vertex-window-frac*))))
         (mean (max 1d-6 (/ (loop for x across tau sum (abs x)) (max 1 n))))
         (cands nil))
    (loop for k from w below (- n w)
          for mag = (abs (aref tau k))
          when (and (>= mag *vertex-turning*)
                    (>= mag (* *vertex-peak-ratio* mean))
                    (loop for j from (max 0 (- k w)) to (min (1- n) (+ k w))
                          always (>= mag (abs (aref tau j)))))
            do (push k cands))
    ;; non-maximal suppression
    (let ((kept nil))
      (dolist (k (sort cands #'<))
        (unless (and kept (< (- k (car kept)) w))
          (push k kept)))
      (nreverse kept))))

(defun split-at-vertices (points indices)
  (let ((segs nil) (prev 0))
    (dolist (i indices)
      (let ((seg (subseq points prev (1+ i))))
        (when (>= (length seg) *seg-min-pts*) (push seg segs)))
      (setf prev i))
    (let ((seg (subseq points prev)))
      (when (>= (length seg) *seg-min-pts*) (push seg segs)))
    (nreverse segs)))

;;; ============================================================
;;; 3  Scratch (retrace) vs half-scratch (mirror)
;;; ============================================================

(defun overlap-residual (arm-a arm-b scale)
  "Mean distance between two arms sampled from the pivot outward, compared
   over the overlapping (shorter) arc length.  Normalised by SCALE."
  (let* ((la (path-length arm-a)) (lb (path-length arm-b))
         (lim (min la lb)) (m 12))
    (if (< lim 1d-6) 1d9
        (/ (/ (loop for i from 0 to m
                    for s = (* lim (/ i m))
                    sum (distance (point-at-arclen arm-a s)
                                  (point-at-arclen arm-b s)))
              (1+ m))
           scale))))

(defun reflect-arm (arm pivot ux uy)
  "Reflect each point of ARM (offset from PIVOT) across the unit axis (ux,uy)."
  (mapcar (lambda (p)
            (let* ((px (- (point-x p) (point-x pivot)))
                   (py (- (point-y p) (point-y pivot)))
                   (dot (+ (* px ux) (* py uy))))
              (make-point :x (+ (point-x pivot) (- (* 2 dot ux) px))
                          :y (+ (point-y pivot) (- (* 2 dot uy) py)))))
          arm))

(defun mirror-residual (arm-a arm-b pivot scale)
  "Reflect ARM-B across the bisector of the two arms and compare to ARM-A."
  (flet ((unit (p) (let* ((dx (- (point-x p) (point-x pivot)))
                          (dy (- (point-y p) (point-y pivot)))
                          (n (sqrt (+ (* dx dx) (* dy dy)))))
                     (if (< n 1d-9) (values 0d0 0d0) (values (/ dx n) (/ dy n))))))
    (multiple-value-bind (ax ay) (unit (car (last arm-a)))
      (multiple-value-bind (bx by) (unit (car (last arm-b)))
        (let* ((ux (+ ax bx)) (uy (+ ay by))
               (n (sqrt (+ (* ux ux) (* uy uy)))))
          (when (< n 1d-9) (return-from mirror-residual 1d9))
          (setf ux (/ ux n) uy (/ uy n))
          (overlap-residual arm-a (reflect-arm arm-b pivot ux uy) scale))))))

(defun reversal-pair (seg-a seg-b scale)
  "If SEG-A and SEG-B form a retrace or mirror pair, return :scratch or
   :half-scratch, else NIL.  SEG-A ends at the pivot; SEG-B starts at it."
  (let* ((pivot (car (last seg-a)))
         (start (first seg-a))
         (end   (car (last seg-b)))
         (la (path-length seg-a)) (lb (path-length seg-b))
         (ratio (if (> la 1d-6) (/ lb la) 0d0))
         ;; arms measured FROM the pivot outward
         (arm-a (reverse seg-a))
         (arm-b seg-b)
         (phi (angle-between (- (point-x start) (point-x pivot))
                             (- (point-y start) (point-y pivot))
                             (- (point-x end)   (point-x pivot))
                             (- (point-y end)   (point-y pivot)))))
    (cond
      ;; scratch: arms collinear (small φ) and overlapping.  Return length is
      ;; allowed to be short (0.25..4); the overlap is measured on the shorter arm.
      ((and (< phi *fold-angle*)
            (< 0.25d0 ratio 4.0d0)
            (< (overlap-residual arm-a arm-b scale) *overlap-residual*))
       :scratch)
      ;; half-scratch: arms diverge (large φ), comparable lengths, mirror-symmetric
      ((and (>= phi *fold-angle*)
            (< 0.45d0 ratio 2.2d0)
            (< (mirror-residual arm-a arm-b pivot scale) *mirror-residual*))
       :half-scratch)
      (t nil))))

;;; ============================================================
;;; Main single-stroke classifier
;;; ============================================================

(defun classify (stroke)
  "Classify a single stroke into a list of gesture objects."
  (let* ((resampled (resample-list (stroke-points stroke) *resample-n*))
         ;; Two smoothings of the SAME resampling (so indices align):
          ;;   * pts-sharp (light, preserves cusps) -> vertex detection
          ;;   * pts       (heavy, denoised)        -> turning / primitive math
         (pts-sharp (smooth-points resampled))
         (pts (smooth-n resampled *smooth-passes*))
         (scale (stroke-scale pts)))
    (when (< (length pts) *seg-min-pts*)
      (return-from classify (list (classify-primitive pts))))
    (when (dot-p pts)
      (return-from classify (list (make-instance 'dot :points pts))))
    (let ((vertices (find-vertices pts-sharp)))
      (when (null vertices)
        (return-from classify (list (classify-primitive pts))))
      ;; compound: pair adjacent segments into scratch / half-scratch, else
      ;; emit each segment as its own primitive (multiple glyphs per stroke).
      (let* ((segs (coerce (split-at-vertices pts vertices) 'vector))
             (n (length segs))
             (i 0) (out nil))
        (loop while (< i n) do
          (let* ((a (aref segs i))
                 (b (and (< (1+ i) n) (aref segs (1+ i))))
                 (kind (and b (reversal-pair a b scale))))
            (cond
              (kind
               ;; Read the inner shape from arm A with the cusp neighbourhood
               ;; trimmed off: heavy smoothing bleeds the return arc across the
               ;; sharp reversal into A's tail, which would otherwise inflate
               ;; its curvature and turn a corner-scratch's inner into a line.
               (let ((inner (classify-inner
                             (butlast a (max 1 (floor (length a) 8))))))
                 (push (if (eq kind :scratch)
                           (make-instance 'scratch :points (append a (rest b)) :inner inner)
                           (make-instance 'half-scratch :points (append a (rest b)) :inner inner
                                          :direction (chord-direction (append a (rest b)))))
                       out)
                 (incf i 2)))
              (t
               (push (classify-primitive a) out)
               (incf i)))))
        (nreverse out)))))

;;; ============================================================
;;; Stroke utilities (used by the input layer)
;;; ============================================================

(defun stroke-displacement (stroke)
  "Max distance any sample reached from the first point."
  (let* ((pts (stroke-points stroke)) (p0 (first pts)))
    (if (null pts) 0.0d0 (loop for p in pts maximize (distance p0 p)))))

;;; ============================================================
;;; 4  Multitouch: translate / scale / rotate decomposition
;;; ============================================================

(defparameter *pinch-min*  26.0d0 "min scale displacement R·|ρ-1| (px)")
(defparameter *pan-min*    40.0d0 "min centroid translation (px)")

(defun centroid (points)
  (let ((n (length points)))
    (if (zerop n) (values 0d0 0d0)
        (values (/ (reduce #'+ points :key #'point-x) n)
                (/ (reduce #'+ points :key #'point-y) n)))))

(defun mean-radius (points cx cy)
  (let ((n (length points)))
    (if (zerop n) 0d0
        (/ (loop for p in points
                 sum (sqrt (+ (expt (- (point-x p) cx) 2)
                              (expt (- (point-y p) cy) 2))))
           n))))

(defun decompose-multitouch (starts ends)
  "Return (values translate scale-disp rotate-arc rho phi cx0 cy0 dx dy).
   STARTS / ENDS are lists of points, one per finger."
  (multiple-value-bind (cx0 cy0) (centroid starts)
    (multiple-value-bind (cx1 cy1) (centroid ends)
      (let* ((r0 (mean-radius starts cx0 cy0))
             (r1 (mean-radius ends cx1 cy1))
             (rho (if (> r0 1d-6) (/ r1 r0) 1.0d0))
             (dx (- cx1 cx0)) (dy (- cy1 cy0))
             (translate (sqrt (+ (* dx dx) (* dy dy))))
             (scale-disp (* r0 (abs (- rho 1.0d0))))
             ;; mean signed angular change of each finger about the centroid
             (phi (/ (loop for s in starts for e in ends
                           sum (wrap-angle (- (atan (- (point-y e) cy1) (- (point-x e) cx1))
                                              (atan (- (point-y s) cy0) (- (point-x s) cx0)))))
                     (max 1 (length starts))))
             (rotate-arc (* r0 (abs phi))))
        (values translate scale-disp rotate-arc rho phi cx0 cy0 dx dy)))))

(defun classify-multitouch (strokes)
  "Classify N concurrent moving strokes as one multitouch token, or NIL."
  (let ((moving (remove-if #'stroke-is-modifier-p strokes)))
    (when (< (length moving) 2) (return-from classify-multitouch nil))
    (let ((starts (mapcar (lambda (s) (first (stroke-points s))) moving))
          (ends   (mapcar (lambda (s) (car (last (stroke-points s)))) moving)))
      (multiple-value-bind (translate scale-disp rotate-arc rho phi cx cy dx dy)
          (decompose-multitouch starts ends)
        (declare (ignore phi))
        (let ((n (length moving)) (c (list cx cy)))
          (cond
            ;; scale dominant, and must beat both translation AND rotation, so an
            ;; orbiting or swiping pair cannot masquerade as a pinch.
            ((and (>= scale-disp *pinch-min*)
                  (> scale-disp translate) (> scale-disp rotate-arc))
             (list (if (> rho 1.0d0)
                       (make-instance 'expand :count n :points starts :centroid c)
                       (make-instance 'shrink :count n :points starts :centroid c))))
            ;; translation dominant: a multitouch swipe / scroll
            ((and (>= translate *pan-min*)
                  (>= translate scale-disp) (>= translate rotate-arc))
             (list (make-instance 'pan :count n :points starts :centroid c
                                  :direction (snap8 (atan dy dx)))))
            ;; rotation dominant: NOT a token (see note above). Let the caller
            ;; handle the strokes individually (modifier + corners).
            (t nil)))))))

;;; ============================================================
;;; 5  Tap vs modifier
;;; ============================================================

(defparameter *tap-max-ms* 250000
  "Max stroke duration (microseconds) for a stationary contact to be a dot
   rather than a held modifier.  Touchpad timestamps are microseconds.")

(defun stroke-is-stationary-p (stroke)
  (< (stroke-displacement stroke) *dot-max-diag*))

(defun stroke-is-modifier-p (stroke)
  "A held finger acting as context: stationary AND long-held.  Concurrency
   (held while another finger moves) is handled in the input layer, which may
   reclassify a stationary stroke as a modifier even if briefer."
  (and (stroke-is-stationary-p stroke)
       (>= (stroke-duration stroke) *tap-max-ms*)))
