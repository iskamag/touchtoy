(in-package #:touchtoy)

;;; ============================================================
;;; Data types
;;; ============================================================

(defstruct point
  "A 2D point with timestamp (microseconds)."
  x y (t 0))

(defstruct stroke
  "Raw finger stroke — a sequence of points captured between touch-down and lift."
  (points nil :type list)
  (finger 0)
  (start 0 :type real)
  (end   0 :type real))

;;; ============================================================
;;; Tuning knobs
;;; ============================================================

(defparameter *resample-n*         64
  "Number of equispaced points to resample each stroke to.")

(defparameter *dot-max-diag*       40.0d0
  "Max bounding-box diagonal (px) for a dot.")

(defparameter *dot-max-length*     90.0d0
  "Max path length (px) for a dot.")

(defparameter *line-max-turning*   (* 0.20d0 pi)
  "Max total turning (rad) for a stroke to be considered straight.")

(defparameter *circle-min-turning* (* 1.2d0 pi)
  "Min total turning for a circle (3/4 of a full loop, 270°).")

(defparameter *corner-lo-turning*  (* 0.3d0 pi)
  "Min total turning for a quarter-circle arc.")

(defparameter *corner-hi-turning*  (* 1.0d0 pi)
  "Max total turning for a quarter-circle arc.")

(defparameter *scratch-return-ratio* 0.35d0
  "Max (end-to-start distance / max-distance-from-start) for a scratch.")

(defparameter *scratch-similarity* 0.30d0
  "Max mean deviation / max-distance for the return path to be considered a retrace.")

(defparameter *scratch-min-travel* 70.0d0
  "Min max-distance-from-start for a scratch to be meaningful.")

(defparameter *scratch-split-min*  10
  "Min index of the furthest-point to consider it a valid split.")

(defparameter *scratch-split-max-margin* 8
  "Min distance (in points) from furthest-index to end.")

(defparameter *smooth-alpha* 0.5d0
  "Smoothing strength (0=none, 1=full).")

;;; ============================================================
;;; Geometry
;;; ============================================================

(defun distance (a b)
  "Euclidean distance between two points."
  (sqrt (+ (expt (- (point-x a) (point-x b)) 2)
           (expt (- (point-y a) (point-y b)) 2))))

(defun path-length (points)
  "Sum of distances between consecutive points."
  (loop for (a b) on points while b sum (distance a b)))

(defun bbox (points)
  "Return (values xmin ymin xmax ymax) for a list of points."
  (values (reduce #'min points :key #'point-x)
          (reduce #'min points :key #'point-y)
          (reduce #'max points :key #'point-x)
          (reduce #'max points :key #'point-y)))

(defun bbox-diagonal (points)
  "Length of the bounding-box diagonal."
  (multiple-value-bind (xmin ymin xmax ymax) (bbox points)
    (sqrt (+ (expt (- xmax xmin) 2)
             (expt (- ymax ymin) 2)))))

(defun vector-angle (a b)
  "Angle (rad) of the vector from A to B."
  (atan (- (point-y b) (point-y a))
        (- (point-x b) (point-x a))))

(defun signed-total-turning (points)
  "Sum of signed angular deltas between consecutive segments.
   Each delta is wrapped to (-pi, pi] via atan(sin, cos).
   A straight line => 0.  A full CCW circle => +2pi."
  (loop for rest on points while (cddr rest)
        sum (let ((delta (- (vector-angle (second rest) (third rest))
                            (vector-angle (first rest)  (second rest)))))
              (atan (sin delta) (cos delta)))))

;;; ============================================================
;;; Cardinal / diagonal direction
;;; ============================================================

(defun displacement-direction (p1 pn)
  "One of :e :se :s :sw :w :nw :n :ne.
   Cardinals (N/S/E/W) tag lines; diagonals tag corners."
  (let ((a (mod (+ (vector-angle p1 pn) (/ pi 8.0d0)) (* 2.0d0 pi))))
    (case (floor a (/ pi 4.0d0))
      (0 :e)  (1 :se) (2 :s)  (3 :sw)
      (4 :w)  (5 :nw) (6 :n)  (7 :ne)
      (otherwise :e))))

;;; ============================================================
;;; Resampling & smoothing
;;; ============================================================

(defun resample (stroke n)
  "Return a new stroke whose points are equispaced along the original path."
  (flet ((interp (a b tv)
           (make-point
            :x (+ (point-x a) (* tv (- (point-x b) (point-x a))))
            :y (+ (point-y a) (* tv (- (point-y b) (point-y a))))
            :t (+ (point-t a) (* tv (- (point-t b) (point-t a)))))))
    (let ((pts (stroke-points stroke))
          (len (path-length (stroke-points stroke))))
      (if (or (< (length pts) 2) (< len 1.0d-3))
          stroke
          (let ((interval (/ len (1- n)))
                (out (list (first pts)))
                (acc 0.0d0))
            (loop with a = (first pts)
                  with rest = (rest pts)
                  while rest
                  do (let* ((b (first rest))
                            (d (distance a b)))
                       (if (>= (+ acc d) interval)
                           (let ((tv (/ (- interval acc) d)))
                             (setf a (interp a b tv))
                             (push a out)
                             (setf acc 0.0d0))
                           (progn (incf acc d) (setf a b) (pop rest)))))
            (let ((final (nreverse out)))
              (make-stroke
               :points (if (>= (length final) n)
                           (subseq final 0 n)
                           final)
               :finger (stroke-finger stroke)
               :start  (stroke-start stroke)
               :end    (stroke-end stroke))))))))

(defun resample-path (points n)
  "Resample a raw list of points to N equispaced points. Returns a list."
  (stroke-points (resample (make-stroke :points points) n)))

(defun smooth-points (points &optional (alpha *smooth-alpha*))
  "3-point moving-average smooth."
  (if (< (length points) 3)
      points
      (let ((side (/ (- 1.0d0 alpha) 2.0d0)))
        (cons (first points)
              (nconc
               (loop for rest on points while (cddr rest)
                     collect (let ((a (first rest))
                                   (b (second rest))
                                   (c (third rest)))
                               (make-point
                                :x (+ (* alpha (point-x b))
                                      (* side  (+ (point-x a) (point-x c))))
                                :y (+ (* alpha (point-y b))
                                      (* side  (+ (point-y a) (point-y c))))
                                :t (point-t b))))
               (last points))))))

;;; ============================================================
;;; Scratch helpers
;;; ============================================================

(defun find-furthest-index (points)
  "Return the index of the point farthest from the first point."
  (let ((p0 (first points))
        (best-idx 0)
        (best-dist 0.0d0))
    (loop for i from 0 below (length points)
          for p in points
          for d = (distance p0 p)
          when (> d best-dist)
            do (setf best-dist d best-idx i))
    (values best-idx best-dist)))

(defun find-arc-mid-index (points)
  "Return the index at which cumulative path length is closest to half the total."
  (let* ((total (path-length points))
         (half (/ total 2.0d0))
         (acc 0.0d0)
         (best-idx 0)
         (best-diff total))
    (loop for i from 0 below (1- (length points))
          for a = (nth i points)
          for b = (nth (1+ i) points)
          for seg = (distance a b)
          do (let ((here (abs (- (+ acc seg) half)))
                   (there (abs (- acc half))))
               (when (< here best-diff)
                 (setf best-diff here best-idx (1+ i)))
               (when (and (> here best-diff) (> there best-diff))
                 ;; we've passed the minimum, stop searching
                 (return)))
             (incf acc seg))
    (min best-idx (1- (length points)))))

(defun paths-similar-p (path1 path2 threshold)
  "Are the two paths approximately the same?  Resamples each to 20 points
   and checks that the mean pairwise distance is below THRESHOLD."
  (let* ((k 20)
         (pts1 (resample-path path1 k))
         (pts2 (resample-path path2 k))
         (sum  0.0d0))
    (loop for p1 in pts1 for p2 in pts2
          do (incf sum (distance p1 p2)))
    (< (/ sum k) threshold)))

(defun detect-scratch (points)
  "Detect an out-and-back scratch pattern.

   Splits the stroke at its arc-length midpoint — for any out-and-back
   gesture the halfway point by distance is exactly where the direction
   reverses.  Then checks that the return half (reversed) matches the
   outbound half.

   Returns (values t outbound-points) on success, or NIL."
  (let* ((n (length points))
         (p0 (first points))
         (pn (car (last points)))
         (len (path-length points)))
    ;; Too short to be meaningful
    (when (< len (* 2 *scratch-min-travel*))
      (return-from detect-scratch nil))
    ;; End must be roughly back where we started
    (unless (< (distance p0 pn) (* len *scratch-return-ratio*))
      (return-from detect-scratch nil))
    ;; Total signed turning must be approximately pi (one reversal),
    ;; not 2pi (circle) or ~0 (line).  Excludes multi-circle continuations.
    (let ((turn (abs (signed-total-turning points))))
      (when (or (< turn (* 0.5d0 pi)) (> turn (* 1.7d0 pi)))
        (return-from detect-scratch nil)))
    ;; Split at arc-length midpoint (the natural reversal point)
    (let ((mid (find-arc-mid-index points)))
      (when (or (< mid *scratch-split-min*)
                (< (- n mid) *scratch-split-max-margin*))
        (return-from detect-scratch nil))
      ;; Outbound and return halves
      (let* ((out  (subseq points 0 (1+ mid)))
             (back (reverse (subseq points mid n)))
             ;; Max distance from start within the outbound path
             ;; — not just the endpoint (which for a circle is back at start)
             (max-d (loop for p in out maximize (distance p0 p))))
        (when (< max-d *scratch-min-travel*)
            (return-from detect-scratch nil))
          (when (paths-similar-p out back (* max-d *scratch-similarity*))
            (values t out))))))

;;; ============================================================
;;; Half-scratch helpers
;;; ============================================================

(defun detect-half-scratch (points)
  "Detect a partial reversal (half-scratch).
   Similar to scratch but the return doesn't go all the way back.
   Returns (values t outbound-points) or NIL."
  (let* ((n (length points))
         (p0 (first points))
         (pn (car (last points))))
    (multiple-value-bind (furthest-idx max-dist) (find-furthest-index points)
      (when (< max-dist *scratch-min-travel*)
        (return-from detect-half-scratch nil))
      (when (< furthest-idx *scratch-split-min*)
        (return-from detect-half-scratch nil))
      (when (< (- n furthest-idx) *scratch-split-max-margin*)
        (return-from detect-half-scratch nil))
      ;; For half-scratch: end is NOT near start (no full return),
      ;; but the path does reverse direction substantially.
      (when (< (/ (distance p0 pn) max-dist) *scratch-return-ratio*)
        (return-from detect-half-scratch nil))  ;; this is a full scratch
      ;; Check that there is a substantial direction reversal by
      ;; comparing the direction from start to the furthest point
      ;; against the direction from furthest point to the end.
      (let* ((mid (nth furthest-idx points))
             (out-angle (vector-angle p0 mid))
             (back-angle (vector-angle mid pn))
             (delta (abs (atan (sin (- back-angle out-angle))
                               (cos (- back-angle out-angle))))))
        (when (> delta (* 0.30d0 pi))  ;; at least ~54 degrees of reversal
          (let* ((out (subseq points 0 (1+ furthest-idx)))
                 (back (reverse (subseq points furthest-idx n))))
            (when (paths-similar-p out back (* max-dist *scratch-similarity*))
              (values t out))))))))

;;; ============================================================
;;; Classification predicates (operate on cleaned point list)
;;; ============================================================

(defun dot-p (points)
  "Tiny stroke — a tap with negligible movement."
  (and (< (bbox-diagonal points)  *dot-max-diag*)
       (< (path-length points)    *dot-max-length*)))

(defun circle-p (points)
  "A circle-like arc: at least 3/4 of a full loop, with consistent curvature."
  (and (> (abs (signed-total-turning points)) *circle-min-turning*)
       (consistent-turning-sign-p points)))

(defun consistent-turning-sign-p (points)
  "Are the segment-to-segment angle deltas consistently positive or negative?
   Returns T for consistent sign, NIL if the path meanders."
  (let ((pos 0) (neg 0))
    (loop for rest on points while (cddr rest)
          for delta = (let ((d (- (vector-angle (second rest) (third rest))
                                  (vector-angle (first rest)  (second rest)))))
                        (atan (sin d) (cos d)))
          do (if (plusp delta) (incf pos) (unless (zerop delta) (incf neg))))
    (let ((total (+ pos neg)))
      (if (zerop total)
          t
          (> (/ (max pos neg) total) 0.70d0)))))  ;; at least 70% consistent

(defun corner-p (points)
  "Quarter-circle arc (curved, turning ~0.3pi to ~1.0pi, diagonal direction)
   OR a straight diagonal stroke."
  (let* ((turn  (abs (signed-total-turning points)))
         (dir   (displacement-direction (first points) (car (last points)))))
    (and (member dir '(:ne :se :sw :nw))
         (or (and (>= turn *corner-lo-turning*)
                  (<= turn *corner-hi-turning*))
             (< turn *line-max-turning*)))))

(defun line-p (points)
  "Straight stroke in a cardinal direction."
  (let ((turn (abs (signed-total-turning points)))
        (dir  (displacement-direction (first points) (car (last points)))))
    (and (member dir '(:n :s :e :w))
         (< turn *line-max-turning*))))

;;; ============================================================
;;; Token construction (spatially-aware)
;;; ============================================================

(defun make-token-spatial (points)
  "Return a plist (:from (x y) :to (x y) :bbox (xmin ymin xmax ymax))
   for the given point list."
  (let ((p0 (first points))
        (pn (car (last points))))
    (multiple-value-bind (xmin ymin xmax ymax) (bbox points)
      (list :from (list (point-x p0) (point-y p0))
            :to   (list (point-x pn) (point-y pn))
            :bbox (list xmin ymin xmax ymax)))))

;;; ============================================================
;;; Segment classifier (one sub-stroke => one token)
;;; ============================================================

(defun classify-segment (points)
  "Classify a cusp-free sub-stroke into ONE spatially-aware gesture token.
   Token format:
     :dot            — keyword-only (metadata through session/history)
     (:line    :n :from ... :to ... :bbox ...)
     (:corner  :se :from ... :to ... :bbox ...)
     (:circle  :ccw :from ... :to ... :bbox ...)

   The pattern matcher ignores metadata (it only checks the car and optional
   cadr), so rules can bind the full token and extract position/direction."
  (let ((spatial (make-token-spatial points)))
    (cond
      ((dot-p points)
       (list* :dot spatial))
      ((circle-p points)
       (list* :circle
              (if (plusp (signed-total-turning points)) :ccw :cw)
              spatial))
      ((corner-p points)
       (list* :corner
              (displacement-direction (first points) (car (last points)))
              spatial))
      (t
       (list* :line
              (displacement-direction (first points) (car (last points)))
              spatial)))))

;;; ============================================================
;;; Main classifier
;;; ============================================================

(defun classify (stroke)
  "Classify a single stroke into a LIST of gesture tokens.

   The token list is designed to be fed directly into the gesture-language
   buffer (feed-gesture).  Examples:

     dot               =>  ((:dot :from (100 200) :to (100 200) ...))
     line north        =>  ((:line :n :from ... :to ... :bbox ...))
     corner south-east =>  ((:corner :se :from ... :to ... :bbox ...))
     circle ccw        =>  ((:circle :ccw :from ... :to ... :bbox ...))
     scratch of line e =>  ((:scratch (:line :e :from ...)))
     half-scratch      =>  ((:half-scratch (:line :e :from ...)))

   Scratch/half-scratch wrap their inner gesture as a single token
   (:scratch inner-gesture) so the language engine sees one token per
   physical stroke — not two."
  (let* ((resampled (resample stroke *resample-n*))
         (pts (smooth-points (stroke-points resampled))))
    ;; 1. Dot
    (when (dot-p pts)
      (return-from classify (list (classify-segment pts))))
    ;; 2. Scratch (out-and-back)
    (multiple-value-bind (is-scratch out-pts) (detect-scratch pts)
      (when is-scratch
        (return-from classify
          (list (list* :scratch (classify-segment out-pts))))))
    ;; 3. Half-scratch (partial reversal)
    (multiple-value-bind (is-half out-pts) (detect-half-scratch pts)
      (when is-half
        (return-from classify
          (list (list* :half-scratch (classify-segment out-pts))))))
    ;; 4. Circle / Corner / Line
    (list (classify-segment pts))))

;;; ============================================================
;;; Multitouch
;;; ============================================================

(defun mean-pairwise-distance (points)
  "Mean Euclidean distance among all pairs in POINTS."
  (let ((sum 0.0d0) (count 0))
    (loop for rest on points while (rest rest)
          do (dolist (b (rest rest))
               (incf sum (distance (first rest) b))
               (incf count)))
    (if (zerop count) 0.0d0 (/ sum count))))

(defun classify-multitouch (strokes)
  "Given a list of overlapping STROKES, detect a multitouch gesture.
   Returns a gesture-token list like ((:expand 2 :centroid ...)) or NIL.
   NIL means 'treat as independent single-finger gestures'."
  (when (< (length strokes) 2)
    (return-from classify-multitouch nil))
  (let* ((starts (mapcar (lambda (s) (first (stroke-points s))) strokes))
         (ends   (mapcar (lambda (s) (car (last (stroke-points s)))) strokes))
         (s0 (mean-pairwise-distance starts))
         (s1 (mean-pairwise-distance ends))
         ;; Centroid metadata: average of start positions
         (cx (/ (reduce #'+ starts :key #'point-x) (length starts)))
         (cy (/ (reduce #'+ starts :key #'point-y) (length starts))))
    (cond
      ;; Fingers spreading apart (pinch-out / expand)
      ((and (> s0 1.0d-3) (> s1 (* 1.25d0 s0)))
       (list (list* :expand (length strokes)
                    :centroid (list cx cy))))
      ;; Fingers coming together (pinch-in / shrink)
      ((and (> s1 1.0d-3) (< s1 (* 0.75d0 s0)))
       (list (list* :shrink (length strokes)
                    :centroid (list cx cy))))
      (t nil))))  ;; fallback: let caller handle as individual strokes

;;; ============================================================
;;; Gesture protocol
;;; ============================================================

(defun gesture-type (gesture)
  "Return the keyword tag of a gesture token.
   :dot => :dot, (:line :n :from ...) => :line"
  (if (consp gesture) (car gesture) gesture))

(defun gesture-direction (gesture)
  "Return the direction/orientation of a gesture token, or NIL.
   (:line :n ...) => :n, (:circle :ccw ...) => :ccw"
  (when (and (consp gesture) (cdr gesture))
    (unless (eq (car gesture) :dot)
      (let ((second (cadr gesture)))
        (when (keywordp second)
          second)))))

(defun gesture-metadata (gesture &optional (skip-positional 1))
  "Extract the metadata plist from a gesture token, skipping
   SKIP-POSITIONAL positional arguments after the type tag.
   E.g. for (:line :n :from (100 200) :to (100 50) :bbox ...):
     (gesture-metadata token) => (:from (100 200) :to (100 50) :bbox ...)"
  (when (consp gesture)
    (nthcdr (1+ skip-positional) gesture)))

(defun gesture-from (gesture)
  "Return (x y) of the gesture's start position."
  (getf (gesture-metadata gesture) :from))

(defun gesture-to (gesture)
  "Return (x y) of the gesture's end position."
  (getf (gesture-metadata gesture) :to))

(defun gesture-bbox (gesture)
  "Return (xmin ymin xmax ymax) of the gesture's bounding box."
  (getf (gesture-metadata gesture) :bbox))

(defun gesture-inner (gesture)
  "Return the inner gesture of a :scratch or :half-scratch token."
  (when (and (consp gesture)
             (member (car gesture) '(:scratch :half-scratch)))
    (cadr gesture)))
