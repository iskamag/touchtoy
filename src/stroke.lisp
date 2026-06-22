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
   (orientation :initarg :orientation :reader corner-orientation :initform nil)))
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
;; There are only two multitouch tokens (expand / shrink); a concurrent
;; translate (a "swipe") is not a token at all -- it is just each finger drawing
;; its own single-finger gesture at the same time, optionally against a held
;; modifier.  See docs/gesture-math.md 4.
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
(defmethod gesture-kind ((g modifier)) :modifier)
(defmethod gesture-kind ((g tap-object)) :tap-object)

(defgeneric gesture-direction (g))
(defmethod gesture-direction ((g line)) (line-direction g))
(defmethod gesture-direction ((g corner)) (corner-direction g))
(defmethod gesture-direction ((g circle)) (circle-orientation g))
(defmethod gesture-direction ((g half-scratch)) (half-scratch-direction g))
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
(defparameter *dot-max-length*     30.0d0)   ; a tap barely moves: 90px was far too generous
;; A loop of ANY shape (circle, oval, blob) is a `circle` token.  It is detected
;; by orbit, not by tangent turning: see CENTROID-ORBIT below.
(defparameter *circle-min-sweep*      (* 1.4d0 pi)  ; min gross angular travel round centroid
   "Minimum total angular sweep (about the centroid) for a loop.  ~1.4pi keeps a
    3/4 circle / 250-degree doodle in and keeps a half-circle (pi) out.")
(defparameter *circle-min-radius-ratio* 0.25d0
   "min radius / mean radius about the centroid.  A loop hugs its centre
    (ratio bounded away from 0); a line/corner crosses its centroid (->0).")
(defparameter *circle-max-cusp-ratio* 7.0d0
   "max INTERIOR peak ratio (max/mean windowed turning) allowed in a loop.  A
    loop spreads its turning evenly (a circle is ~1, a flat oval's pointy tips
    push it to ~5); an arrow's vertex is a sharp SPIKE (~10+).  This is the
    shape-invariant way to tell a genuine (if eccentric) oval from a narrow V.")
(defparameter *loop-max-straightness* 0.45d0
   "max |start-end|/arc-length for a loop.  A closed curve (circle, oval, even a
    3/4 circle) starts and ends near the same point; an open V / arrow does not,
    so this is what keeps a wide arrow -- whose arms orbit enough and whose vertex
    turn is mild -- out of the circle bucket.")
(defparameter *vertex-turning*     (* 0.30d0 pi))  ; theta_vertex : min cusp turn
(defparameter *vertex-peak-ratio*  1.9d0)     ; cusp must beat 1.9x mean windowed turn
(defparameter *vertex-window-frac* 1/12)      ; w = N/12
(defparameter *fold-angle*         (* 0.15d0 pi))  ; phi_fold scratch<->half-scratch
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

(defun rotate-dir (dir steps)
  "Rotate a snap8 direction by STEPS steps (positive = 45 deg CW in screen coords)."
  (let ((dirs '(:e :se :s :sw :w :nw :n :ne)))
    (nth (mod (+ (position dir dirs) steps) 8) dirs)))

(defun chord-direction (points)
  (snap8 (vector-angle (first points) (car (last points)))))

(defun cardinal-direction-p (dir)
  "The four cardinal compass directions (a `line`); the four diagonals are a
   `corner`.  This is the line/corner split (spec: Line=4 cardinals,
   Quarter-circle=4 diagonals)."
  (member dir '(:n :e :s :w)))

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
      (let ((g (classify-primitive (smooth-points (resample-list arm 40)))))
        ;; a `dot` is not a valid inner shape -- a tap has no extent or direction
        ;; to retrace or mirror, so a "scratch of a dot" is meaningless.  Promote
        ;; it to a line (its chord direction); the smallest inner is a line.
        (if (typep g 'dot)
            (make-instance 'line :points arm :direction (chord-direction arm))
            g))))

;;; --- Loop detection by orbit (replaces tangent-turning circle test) ---------
;;;
;;; The old test summed wrapped TANGENT deltas (|Theta| >= 1.25pi, monotone) and
;;; so implicitly demanded a round, smoothly-closed loop: an oval split at its
;;; closure point, or a jittery loop whose gross turning the monotone ratio
;;; collapsed, read as a corner or a scratch.  Real touchpad circles are ovals,
;;; they don't close, and they are messy.
;;;
;;; Instead we ask the shape-invariant question: does the path ORBIT its
;;; centroid?  For each sample take phi_i = angle about the centroid and accumulate
;;; the gross sweep sum|wrap(phi_{i+1}-phi_i)|, plus the min/mean radius ratio.
;;; A loop of ANY shape (circle, ellipse, blob, even one drawn backwards then
;;; forwards) keeps a bounded ratio and sweeps ~2pi (or 4pi for a retrace); a
;;; line/corner/arc crosses its centroid (ratio -> 0) or sweeps < pi.  Both
;;; quantities are coarse and position-based, so a few px of jitter barely move
;;; them.

(defun centroid-orbit (points)
  "Three values: RATIO = min-radius/mean-radius about the centroid, GROSS = total
   absolute angular travel round the centroid, SIGNED = net angular travel (sign
   = orientation)."
  (let ((v (coerce points 'vector)) (n (length points)))
    (if (< n 3)
        (values 0.0d0 0.0d0 0.0d0)
        (multiple-value-bind (cx cy) (centroid points)
          (let ((rmin most-positive-double-float) (rsum 0.0d0)
                (prev nil) (gross 0.0d0) (signed 0.0d0))
            (dotimes (i n)
              (let* ((p (aref v i))
                     (dx (- (point-x p) cx)) (dy (- (point-y p) cy))
                     (r (sqrt (+ (* dx dx) (* dy dy))))
                     (phi (atan dy dx)))
                (setf rmin (min rmin r) rsum (+ rsum r))
                (when prev
                  (let ((d (wrap-angle (- phi prev))))
                    (incf signed d) (incf gross (abs d))))
                (setf prev phi)))
            (let ((rmean (/ rsum n)))
              (values (if (> rmean 1d-9) (/ rmin rmean) 0.0d0) gross signed)))))))

(defun loop-orbit-p (points)
  "Does POINTS orbit its centroid once around, as a CLOSED curve?  Three things:
     * RATIO bounded away from 0 (the path hugs, not crosses, its centre);
     * the SIGNED sweep clears ~1.4pi (drawn once one way -- a bowed scratch's
       out-and-back arms cancel to ~0 even when their gross travel is ~2pi);
     * CLOSURE: |start-end|/arc-length is small (a loop begins and ends near the
       same point; an open V / arrow does not, however wide its opening)."
  (multiple-value-bind (ratio gross signed) (centroid-orbit points)
    (declare (ignore gross))
    (and (>= ratio *circle-min-radius-ratio*)
         (>= (abs signed) *circle-min-sweep*)
         (< (straightness points) *loop-max-straightness*))))

(defun circle-orbit-p (points &optional (sharp-points points))
  "Does POINTS describe a closed loop (circle / oval / blob) of any shape,
   drawn once around?  LOOP-ORBIT-P (it orbits once) AND no sharp cusp: the
   interior peak ratio (max/mean windowed turning) is low.  A smooth loop
   spreads its turning evenly; a cusp -- an arrow's vertex, a scratch's
   turnaround -- spikes.  SHARP-POINTS (lightly smoothed) is used for cusp
   detection so that vertices in multi-segment strokes are not flattened by
   the heavy smoothing applied to POINTS.  (The Pluto detector uses LOOP-ORBIT-P
   directly on its remainder -- its chord transversal has already ruled out a
   scratch.)"
  (and (loop-orbit-p points)
       (< (cusp-peak-ratio sharp-points) *circle-max-cusp-ratio*)))

(defun cusp-peak-ratio (points)
  "Interior peak ratio of the windowed turning: max |τ_k| / mean |τ_k| over the
   interior (the range FIND-VERTICES scans).  A smooth loop spreads its turning
   evenly (ratio ~1; a flat oval's pointy tips push it to ~5); a cusp is a sharp
   spike (an arrow vertex ~10+, a scratch reversal higher).  Shape-invariant,
   unlike the absolute turn."
  (let* ((tau (windowed-turning points))
         (n (length tau))
         (w (max 2 (floor (* n *vertex-window-frac*)))))
    (if (<= n (* 2 w))
        0.0d0
        (let ((mx 0.0d0) (sum 0.0d0) (cnt 0))
          (loop for k from w below (- n w)
                do (incf sum (abs (aref tau k))) (incf cnt)
                   (setf mx (max mx (abs (aref tau k)))))
          (if (and (plusp cnt) (> sum 1d-6))
              (/ mx (/ sum cnt))
              0.0d0)))))

(defun make-circle (points)
  (multiple-value-bind (ratio gross signed) (centroid-orbit points)
    (declare (ignore ratio gross))
    (make-instance 'circle :points points
                   :orientation (if (plusp signed) :cw :ccw))))

(defun classify-primitive (points &key (allow-dot t))
  "Classify ONE segment with no internal vertex into a primitive gesture.

   Only three outcomes: dot, circle (any closed loop, by orbit), or a
   direction-snapped line/corner.  Per the spec the 8 compass directions are
   SPLIT across two tokens -- the 4 cardinals are a `line`, the 4 diagonals are
   a `corner` (a straight diagonal drag is a corner, as is a quarter-circle arc;
   a quarter-arc's chord is always diagonal).

   A stationary tap has path-length ~0, so RESAMPLE-LIST returns the original
   few samples unchanged; it must still read as a dot, so DOT-P is checked BEFORE
   the minimum-point fallback (which would otherwise default a no-movement tap to
   a line).  When ALLOW-DOT is NIL (compound segment), a small segment is
   classified as a line instead — a dot only exists on its own."
  (cond
    ((and allow-dot (dot-p points))
     (make-instance 'dot :points points))
     ((< (length points) *seg-min-pts*)
      (make-instance 'line :points points :direction (chord-direction points)))
     ((circle-orbit-p points (smooth-points points))
      (make-circle points))
     (t
      (let ((dir (chord-direction points)))
        (if (cardinal-direction-p dir)
            (make-instance 'line :points points :direction dir)
            (let ((theta (signed-total-turning points)))
              ;; orientation is meaningful only when the corner actually curves
              ;; (a quarter-arc); a straight diagonal has none.
              (let ((orientation (if (> (abs theta) (* 0.25d0 pi))
                                     (if (plusp theta) :cw :ccw)
                                     nil)))
                ;; The corner direction is the POINTING direction (the
                ;; convex side of the arc), not the chord.  For a screen-CW
                ;; arc the centre is 90 deg CW from the chord, so the
                ;; pointing direction is 90 deg CCW (snap8 -2); for a
                ;; screen-CCW arc it is 90 deg CW (snap8 +2).
                (make-instance 'corner :points points
                               :direction (if orientation
                                              (rotate-dir dir (if (eq orientation :cw) -2 2))
                                              dir)
                               :orientation orientation))))))))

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

(defun reversal-pair (seg-a seg-b scale &key (pause-p :unknown))
  "If SEG-A and SEG-B form a retrace or mirror pair, return :scratch or
   :half-scratch, else NIL.  SEG-A ends at the pivot; SEG-B starts at it.
   PAUSE-P is T (timing pause = braking), NIL (no pause = continuous), or
   :UNKNOWN (no timing data).  A braking pause means the motion reversed
   (scratch); continuous motion means a mirror (half-scratch); a pause with
   no retrace/mirror means two separate gestures (change of intent)."
  (let* ((pivot (car (last seg-a)))
         (start (first seg-a))
         (end   (car (last seg-b)))
         (la (path-length seg-a)) (lb (path-length seg-b))
         (ratio (if (> la 1d-6) (/ lb la) 0d0))
         (arm-a (reverse seg-a))
         (arm-b seg-b)
         (phi (angle-between (- (point-x start) (point-x pivot))
                             (- (point-y start) (point-y pivot))
                             (- (point-x end)   (point-x pivot))
                             (- (point-y end)   (point-y pivot))))
          (collinear (< phi *fold-angle*))
          (overlap (< (overlap-residual arm-a arm-b scale) *overlap-residual*))
          (mirror (< (mirror-residual arm-a arm-b pivot scale) *mirror-residual*)))
     (cond
       ;; scratch: braking pause (or unknown) + collinear retrace
       ((and (not (eq pause-p nil)) collinear overlap (< 0.25d0 ratio 4.0d0))
        :scratch)
       ;; half-scratch: continuous (no pause) + mirror OR collinear-overlap;
       ;; also unknown timing + diverging mirror.  When timing is known,
       ;; mirror requires overlap: a pause + diverging + no overlap = two
       ;; separate gestures.  When unknown (synthetic), allow any mirror.
       ((and (< 0.25d0 ratio 4.0d0)
             (or (and (>= phi *fold-angle*) mirror
                      (or (eq pause-p :unknown) overlap))
                 (and (eq pause-p nil) collinear overlap)))
       :half-scratch)
      (t nil))))

(defun find-chord-transversal (v cx cy rmean)
  "The longest STRAIGHT run through the disk: both endpoints on the loop
   boundary (radius >= 0.6 rmean) and the run dips into the interior
   (min radius < 0.5 rmean).  Returns (list start end run) or NIL."
  (let* ((n (length v))
         (c (make-point :x cx :y cy))
         (best nil))
    (flet ((rad (k) (distance (aref v k) c)))
      (dotimes (i n)
        (loop for j from (+ i 4) below n
              when (and (>= (rad i) (* 0.6d0 rmean))
                        (>= (rad j) (* 0.6d0 rmean)))
              do (let* ((run (loop for k from i to j collect (aref v k)))
                        (rmin (loop for k from i to j minimize (rad k))))
                   (when (and (> (straightness run) 0.88d0)
                              (< rmin (* 0.5d0 rmean)))
                    (when (or (null best)
                              (> (- j i) (- (second best) (first best))))
                      (setf best (list i j run)))))))
      best)))

(defun circle-half-scratch-p (points)
  "Pluto ⯖ -- the half-scratch of a circle: a loop with a single chord crossing
   its interior (the German Pluto glyph).  Detected on the WHOLE stroke, before
   vertex splitting: an oval drawn as one stroke has a near-cusp where the pen
   meets/lifts, and that bogus vertex would fragment the loop if we tried to
   pair segments.

   Recognition:
     1. the path has enough total angular travel to contain a loop
        (gross sweep >= circle-min) -- a cheap filter to skip lines/corners;
     2. it contains a genuine CHORD TRANSVERSAL -- a straight run entering and
        leaving the disk on the boundary, through the interior (which a scratch's
        cusp arm can never be: its cusp end sits near the centre, not on the
        boundary); then
     3. removing the chord leaves a real loop behind (loop-orbit-p).
   No ratio gate: an off-centre chord on a Pluto does not pull the min/mean
   radius below the loop threshold, so the Pluto check must run before the plain
   circle check (see CLASSIFY) and stand on the transversal alone.
   Returns (values chord-direction loop-points) or NIL."
  (multiple-value-bind (ratio gross signed) (centroid-orbit points)
    (declare (ignore ratio signed))
    (when (>= gross *circle-min-sweep*)
      (multiple-value-bind (cx cy) (centroid points)
        (let* ((v (coerce points 'vector)) (n (length v))
               (c (make-point :x cx :y cy))
               (rmean (/ (loop for p across v sum (distance p c)) n))
               (chord (find-chord-transversal v cx cy rmean)))
          (when chord
            (let* ((i (first chord)) (j (second chord))
                   (rem (append (loop for k below i collect (aref v k))
                                (loop for k from (1+ j) below n collect (aref v k)))))
              (multiple-value-bind (rem-ratio rem-gross rem-signed) (centroid-orbit rem)
                (declare (ignore rem-ratio rem-gross))
                (when (and (>= (abs rem-signed) *circle-min-sweep*)
                           (< (straightness rem) *loop-max-straightness*)
                           (< (cusp-peak-ratio rem) *circle-max-cusp-ratio*))
                  (values (chord-direction (third chord)) rem))))))))))

;;; ============================================================
;;; Main single-stroke classifier
;;; ============================================================

(defun compute-timing (pts)
  "Return (values dts dt-median has-pauses) for resampled PTS."
  (let* ((dts (loop for (a b) on pts while b
                   collect (- (point-t b) (point-t a))))
         (sorted (sort (copy-list dts) #'<))
         (mid (nth (floor (length dts) 2) sorted))
         (dt-median (if (and mid (> mid 0)) mid 0))
         ;; 30x: single gestures peak at ~22x, compounds start at ~39x
         (has-pauses (and (> dt-median 0)
                          (loop for d in dts thereis (> d (* 30 dt-median))))))
    (values dts dt-median has-pauses)))

(defun find-timing-vertices (dts dt-median)
  "Vertex indices where dt > 10x median (compound junctions + scratch reversals).
   Ignores the last 2 points (finger-lift spikes)."
  (let ((n (length dts)))
    (loop for i from 0 below n
          when (and (> (nth i dts) (* 10 dt-median))
                    (< i (- n 2)))
          collect i)))

(defun refine-vertex (v dts)
  "Shift vertex V to the position of maximum dt within +/-3."
  (let ((best-v v) (best-dt 0))
    (loop for off from -3 to 3
          for j = (+ v off)
          when (and (>= j 0) (< j (length dts)))
          do (when (> (nth j dts) best-dt)
               (setf best-dt (nth j dts) best-v j)))
    best-v))

(defun try-whole-stroke (pts pts-sharp has-pauses)
  "Attempt single-gesture classification. Returns a gesture list or NIL."
  ;; Circle scratch (double traversal): forwards+backwards circle.
  (multiple-value-bind (cs-ratio cs-gross cs-signed) (centroid-orbit pts)
    (when (and (>= cs-gross (* 3.5d0 pi))
               (>= cs-ratio *circle-min-radius-ratio*)
               (< (straightness pts) *loop-max-straightness*))
      (return-from try-whole-stroke
        (if (< (abs cs-signed) (* 1.0d0 pi))
            (let ((vertices (find-vertices pts-sharp)))
              (if (and vertices (= (length vertices) 1))
                  (let* ((v (first vertices))
                         (seg-a (subseq pts 0 (1+ v)))
                         (inner (classify-inner seg-a)))
                    (list (make-instance 'scratch :points pts :inner inner)))
                  (list (make-circle pts))))
            (list (make-circle pts))))))
  ;; Pluto (circle half-scratch): skip if compound or sharp reversal.
  (unless (or has-pauses
              (let ((tau (windowed-turning pts-sharp)))
                (loop for i below (length tau)
                      thereis (> (abs (aref tau i)) (* 0.9d0 pi)))))
    (multiple-value-bind (chord-dir loop-pts) (circle-half-scratch-p pts)
      (when chord-dir
        (return-from try-whole-stroke
          (list (make-instance 'half-scratch :points pts
                               :inner (make-circle loop-pts) :direction chord-dir))))))
  ;; Whole-stroke circle/oval.
  (unless has-pauses
    (when (circle-orbit-p pts pts-sharp)
      (return-from try-whole-stroke (list (make-circle pts)))))
  nil)

(defun rewrite-segments (segs vertices dts dt-median scale)
  "Classify segments as primitives, then apply scratch/half-scratch
   rewrite rules to coalesce adjacent pairs.  Returns a gesture list."
  (labels ((trim (seg)
             "Remove a few points from each end for cleaner primitive
              classification.  Transition points near a vertex carry
              curvature/direction from the adjacent gesture."
             (let ((n (length seg)) (k 3))
               (if (<= n (* 2 k)) seg
                   (subseq seg k (- n k))))))
    (let* ((n (length segs))
           (tokens (loop for i from 0 below n
                         collect (classify-primitive (trim (aref segs i)) :allow-dot nil)))
           (merged (make-array n :initial-element nil)))
    (loop for i from 0 below n
          for j = (1+ i)
          when (and (< j n) (not (aref merged i)) (not (aref merged j)))
          do (let* ((a (aref segs i))
                    (b (aref segs j))
                    (v-idx (and (< i (length vertices)) (nth i vertices)))
                    (pause-p (if (> dt-median 0)
                                 (and v-idx (< v-idx (length dts))
                                      (> (nth v-idx dts) (* 5 dt-median)))
                                 :unknown))
                    (kind (reversal-pair a b scale :pause-p pause-p)))
               (when kind
                 (let ((start i) (arm-a a))
                   (when (and (> i 0) (not (aref merged (1- i))))
                     (let* ((prev (aref segs (1- i)))
                            (combined (append prev (rest arm-a)))
                            (ext-kind (reversal-pair combined b scale :pause-p pause-p)))
                       (when (eq ext-kind kind)
                         (setf arm-a combined
                               start (1- i)
                               (aref merged start) :compound))))
                   (let ((inner (classify-inner
                                 (butlast arm-a (max 1 (floor (length arm-a) 8))))))
                     (setf (nth start tokens)
                           (if (eq kind :scratch)
                               (make-instance 'scratch :points (append arm-a (rest b)) :inner inner)
                               (make-instance 'half-scratch :points (append arm-a (rest b)) :inner inner
                                              :direction (chord-direction (append arm-a (rest b))))))
                     (setf (aref merged i) :compound
                           (aref merged j) t))))))
    (loop for i from 0 below n
          unless (eq (aref merged i) t)
          collect (nth i tokens)))))

(defun classify-segments (pts pts-sharp scale dts dt-median has-pauses)
  "Split stroke at vertices and classify each segment.
   For compound strokes (has-pauses), use the UNION of timing and
   geometric vertices — timing pauses aren't always at the junction.
   For single-gesture strokes, use geometric vertices only.
   Backward elimination removes spurious vertices (fewest tokens wins).
   A dot can only exist on its own — never as part of a compound."
  (let* ((geo (find-vertices pts-sharp))
         (geo (if (> dt-median 0)
                 (loop for v in geo collect (refine-vertex v dts))
                 geo))
         (timing (when has-pauses (find-timing-vertices dts dt-median)))
         (all-vertices (if has-pauses
                           (sort (remove-duplicates (append geo timing)) #'<)
                           geo)))
    ;; Filter out vertices that would create a segment shorter than
    ;; *seg-min-pts* — these are either finger-lift spikes or jitter
    ;; artifacts, not real junctions.  Also prevents dots from
    ;; appearing as part of a compound stroke.
    (when (null all-vertices)
      (return-from classify-segments (list (classify-primitive pts))))
    (let ((vertices
            (loop for v in all-vertices
                  when (and (>= v *seg-min-pts*)
                            (<= v (- (length pts) *seg-min-pts* 1)))
                    collect v)))
      (when (null vertices)
        (return-from classify-segments (list (classify-primitive pts))))
      (let ((result (rewrite-segments (coerce (split-at-vertices pts vertices) 'vector)
                                       vertices dts dt-median scale)))
        ;; Backward elimination: try removing each vertex one at a time.
        ;; If removal reduces the token count, the vertex was spurious.
        ;; Break ties by preferring splits where the first segment is
        ;; more LINE-like (higher straightness = cleaner primitive).
        (let ((best result) (best-len (length result)))
          (when (and (> (length vertices) 1) (> best-len 1))
            (let ((best-score (straightness (subseq pts 0 (1+ (first vertices))))))
              (loop for i from 0 below (length vertices)
                    for sub-v = (append (subseq vertices 0 i) (subseq vertices (1+ i)))
                    for sub-segs = (coerce (split-at-vertices pts sub-v) 'vector)
                    for sub-result = (rewrite-segments sub-segs sub-v dts dt-median scale)
                    for sub-len = (length sub-result)
                    for sub-score = (if sub-v
                                        (straightness (subseq pts 0 (1+ (first sub-v))))
                                        0.0d0)
                    when (or (< sub-len best-len)
                            (and (= sub-len best-len) (> sub-score best-score)))
                    do (setf best sub-result best-len sub-len best-score sub-score))))
          ;; Sanity checks for false vertices:
          ;; 1. Non-compound with high straightness: a single line/corner.
          ;;    A scratch/half-scratch from a false jitter vertex is
          ;;    overridden.  Real scratches have low straightness.
          ;; 2. Compound with > 3 tokens: timing vertices from touchpad
          ;;    reporting gaps created false junctions.  Fall back to
          ;;    a single primitive if that produces fewer tokens.
          (cond
            ((and (not has-pauses) (> (straightness pts) 0.8d0))
             (list (classify-primitive pts)))
            ((and has-pauses (> best-len 3))
             (let ((single (list (classify-primitive pts))))
               (if (< (length single) best-len) single best)))
            (t best)))))))

(defun classify (stroke)
  "Classify a single stroke into a list of gesture objects."
  (let* ((raw (stroke-points stroke))
         (rn (max *seg-min-pts* (min *resample-n* (floor (path-length raw) 2))))
         (resampled (resample-list raw rn))
         (pts-sharp (smooth-points resampled))
         (pts (smooth-n resampled *smooth-passes*)))
    (when (dot-p pts)
      (return-from classify (list (make-instance 'dot :points pts))))
    (when (< (length pts) *seg-min-pts*)
      (return-from classify (list (classify-primitive pts))))
    (multiple-value-bind (dts dt-median has-pauses) (compute-timing pts)
      (let ((scale (stroke-scale pts)))
        (or (try-whole-stroke pts pts-sharp has-pauses)
            (classify-segments pts pts-sharp scale dts dt-median has-pauses))))))

;;; ============================================================
;;; Stroke utilities (used by the input layer)
;;; ============================================================

(defun stroke-displacement (stroke)
  "Max distance any sample reached from the first point."
  (let* ((pts (stroke-points stroke)) (p0 (first pts)))
    (if (null pts) 0.0d0 (loop for p in pts maximize (distance p0 p)))))

;;; ============================================================
;;; 4  Multitouch: pinch isolation (expand / shrink only)
;;; ============================================================

(defparameter *pinch-min*  26.0d0 "min scale displacement R·|ρ-1| (px)")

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
  "Return (values translate scale-disp rho cx cy dx dy).
   STARTS / ENDS are lists of points, one per finger.  Only the two quantities
   that matter for a pinch live here: how far the hand translated, and how much
   the mean finger radius changed.  There is no rotation component -- a twist is
   not a token, and (radius being constant under rotation) it can never look like
   a pinch anyway, so measuring it would be dead weight."
  (multiple-value-bind (cx0 cy0) (centroid starts)
    (multiple-value-bind (cx1 cy1) (centroid ends)
      (let* ((r0 (mean-radius starts cx0 cy0))
             (r1 (mean-radius ends cx1 cy1))
             (rho (if (> r0 1d-6) (/ r1 r0) 1.0d0))
             (dx (- cx1 cx0)) (dy (- cy1 cy0))
             (translate (sqrt (+ (* dx dx) (* dy dy))))
             (scale-disp (* r0 (abs (- rho 1.0d0)))))
        (values translate scale-disp rho cx0 cy0 dx dy)))))

(defun classify-multitouch (strokes)
  "Classify N concurrent moving strokes as a single expand/shrink, or NIL.

   There is no `pan`/`twist` token: a multitouch swipe is just each finger
   drawing its own line (concurrent single-finger gestures), and a held-finger
   orbit is a modifier plus corners.  When this returns NIL the caller
   (input.lisp:EMIT-NOW) classifies every moving finger on its own, which is the
   spec's model of multitouch.  A pinch must therefore be the one thing this
   function claims it is: radial spread/convergence that BEATS translation."
  (let ((moving (remove-if #'stroke-is-modifier-p strokes)))
    (when (< (length moving) 2) (return-from classify-multitouch nil))
    (let ((starts (mapcar (lambda (s) (first (stroke-points s))) moving))
          (ends   (mapcar (lambda (s) (car (last (stroke-points s)))) moving)))
      (multiple-value-bind (translate scale-disp rho cx cy dx dy)
          (decompose-multitouch starts ends)
        (declare (ignore dx dy))
        (let ((n (length moving)) (c (list cx cy)))
          (when (and (>= scale-disp *pinch-min*) (> scale-disp translate))
            (list (if (> rho 1.0d0)
                      (make-instance 'expand :count n :points starts :centroid c)
                      (make-instance 'shrink :count n :points starts :centroid c)))))))))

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
