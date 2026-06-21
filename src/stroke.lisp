(in-package #:touchtoy)

;;; ============================================================
;;; Data types
;;; ============================================================

(defstruct point (x 0d0 :type double-float) (y 0d0 :type double-float) (t 0))

(defstruct stroke
  (points nil :type list)
  (finger 0)
  (start 0 :type real)
  (end   0 :type real))

;;; ============================================================
;;; Gesture classes
;;; ============================================================

(defclass gesture ()
  ((points :initarg :points :reader gesture-points :initform nil)))

(defclass dot (gesture) ())
(defclass line (gesture)
  ((direction :initarg :direction :reader line-direction)))
(defclass corner (gesture)
  ((direction :initarg :direction :reader corner-direction)))
(defclass circle (gesture)
  ((orientation :initarg :orientation :reader circle-orientation)))
(defclass scratch (gesture)
  ((inner :initarg :inner :reader scratch-inner)))
(defclass half-scratch (gesture)
  ((inner :initarg :inner :reader half-scratch-inner)))
(defclass expand (gesture)
  ((count :initarg :count :reader expand-count)
   (centroid :initarg :centroid :reader expand-centroid)))
(defclass shrink (gesture)
  ((count :initarg :count :reader shrink-count)
   (centroid :initarg :centroid :reader shrink-centroid)))
(defclass modifier (gesture)
  ((position :initarg :position :reader modifier-position)))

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

(defgeneric gesture-direction (g))
(defmethod gesture-direction ((g line)) (line-direction g))
(defmethod gesture-direction ((g corner)) (corner-direction g))
(defmethod gesture-direction ((g circle)) (circle-orientation g))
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
;;; Tuning
;;; ============================================================

(defparameter *resample-n*         64)
(defparameter *dot-max-diag*       40.0d0)
(defparameter *dot-max-length*     90.0d0)
(defparameter *line-max-turning*   (* 0.20d0 pi))
(defparameter *circle-min-turning* (* 1.2d0 pi))
(defparameter *corner-lo-turning*  (* 0.3d0 pi))
(defparameter *corner-hi-turning*  (* 1.0d0 pi))
(defparameter *scratch-similarity* 0.30d0)
(defparameter *scratch-min-travel* 50.0d0)
(defparameter *scratch-end-ratio*  0.15d0)   ;; < this = scratch (returned almost home)
(defparameter *half-scratch-min-end-ratio* 0.15d0) ;; >= this AND reversal = half-scratch
(defparameter *reversal-angle*     (* 0.55d0 pi))
(defparameter *reversal-window*    6)
(defparameter *coalesce-angle*     (* 0.50d0 pi)) ;; merge adjacent if direction diff < this
(defparameter *segment-min-pts*    5)
(defparameter *smooth-alpha*       0.5d0)

;;; ============================================================
;;; Geometry
;;; ============================================================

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
    (sqrt (+ (expt (- xmax xmin) 2)
             (expt (- ymax ymin) 2)))))

(defun vector-angle (a b)
  (atan (- (point-y b) (point-y a))
        (- (point-x b) (point-x a))))

(defun signed-total-turning (points)
  (loop for rest on points while (cddr rest)
        sum (let ((delta (- (vector-angle (second rest) (third rest))
                            (vector-angle (first rest) (second rest)))))
              (atan (sin delta) (cos delta)))))

(defun displacement-direction (p1 pn)
  (let ((a (mod (+ (vector-angle p1 pn) (/ pi 8.0d0)) (* 2.0d0 pi))))
    (case (floor a (/ pi 4.0d0))
      (0 :e) (1 :se) (2 :s) (3 :sw)
      (4 :w) (5 :nw) (6 :n) (7 :ne)
      (otherwise :e))))

;;; ============================================================
;;; Resampling & smoothing
;;; ============================================================

(defun resample (stroke n)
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
            (loop with a = (first pts) with rest = (rest pts)
                  while rest
                  do (let* ((b (first rest)) (d (distance a b)))
                       (if (>= (+ acc d) interval)
                           (let ((tv (/ (- interval acc) d)))
                             (setf a (interp a b tv)) (push a out) (setf acc 0.0d0))
                           (progn (incf acc d) (setf a b) (pop rest)))))
            (let ((final (nreverse out)))
              (make-stroke :points (if (>= (length final) n) (subseq final 0 n) final)
                           :finger (stroke-finger stroke)
                           :start (stroke-start stroke) :end (stroke-end stroke))))))))

(defun resample-path (points n)
  (stroke-points (resample (make-stroke :points points) n)))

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

;;; ============================================================
;;; Classification predicates
;;; ============================================================

(defun dot-p (points)
  (and (< (bbox-diagonal points) *dot-max-diag*)
       (< (path-length points)   *dot-max-length*)))

(defun consistent-turning-sign-p (points)
  (let ((pos 0) (neg 0))
    (loop for rest on points while (cddr rest)
          for delta = (let ((d (- (vector-angle (second rest) (third rest))
                                  (vector-angle (first rest) (second rest)))))
                        (atan (sin d) (cos d)))
          do (if (plusp delta) (incf pos) (unless (zerop delta) (incf neg))))
    (let ((total (+ pos neg)))
      (if (zerop total) t
          (> (/ (max pos neg) total) 0.70d0)))))

(defun circle-p (points)
  (and (> (abs (signed-total-turning points)) *circle-min-turning*)
       (consistent-turning-sign-p points)))

(defun corner-p (points)
  (let* ((turn (abs (signed-total-turning points)))
         (dir  (displacement-direction (first points) (car (last points)))))
    (and (member dir '(:ne :se :sw :nw))
         (or (and (>= turn *corner-lo-turning*) (<= turn *corner-hi-turning*))
             (< turn *line-max-turning*)))))

(defun classify-segment (points)
  (cond
    ((dot-p points)    (make-instance 'dot :points points))
    ((circle-p points) (make-instance 'circle :points points
                                      :orientation (if (plusp (signed-total-turning points)) :ccw :cw)))
    ((corner-p points) (make-instance 'corner :points points
                                      :direction (displacement-direction (first points) (car (last points)))))
    (t                 (make-instance 'line :points points
                                      :direction (displacement-direction (first points) (car (last points)))))))

;;; ============================================================
;;; Path similarity
;;; ============================================================

(defun paths-similar-p (path1 path2 threshold)
  (let* ((k 20)
         (pts1 (resample-path path1 k))
         (pts2 (resample-path path2 k))
         (sum 0.0d0))
    (loop for p1 in pts1 for p2 in pts2 do (incf sum (distance p1 p2)))
    (< (/ sum k) threshold)))

;;; ============================================================
;;; Reversal detection via cumulative-turning extrema
;;; ============================================================

(defun find-furthest-index (points)
  (let ((p0 (first points)) (best-idx 0) (best 0.0d0))
    (loop for i from 0 below (length points)
          for p in points
          for d = (distance p0 p)
          when (> d best) do (setf best d best-idx i))
    (values best-idx best)))

(defun find-reversal-indices (points)
  "Return indices where the path reverses direction significantly.
   Uses cumulative turning: a reversal is a local extremum that
   exceeds *reversal-angle* in magnitude from its neighboring extrema."
  (let* ((n (length points))
         (cumulative nil)
         (acc 0.0d0)
         (w *reversal-window*))
    ;; Build cumulative turning
    (loop for i from 0 below n
          do (push acc cumulative)
             (when (< i (- n 2))
               (let ((delta (- (vector-angle (nth (1+ i) points) (nth (+ i 2) points))
                               (vector-angle (nth i points) (nth (1+ i) points)))))
                 (incf acc (atan (sin delta) (cos delta))))))
    (setf cumulative (nreverse cumulative))
    ;; Find local extrema in cumulative turning
    ;; A reversal is where the cumulative turning changes significantly
    ;; (either up or down) compared to a window behind or ahead.
    (let ((extrema nil)
          (threshold (* 0.15d0 pi)))
      (loop for i from w below (- n w)
            for val = (nth i cumulative)
            for behind = (nth (- i w) cumulative)
            for ahead  = (nth (+ i w) cumulative)
            for diff-behind = (abs (- val behind))
            for diff-ahead  = (abs (- ahead val))
            when (or (> diff-behind threshold) (> diff-ahead threshold))
              do (push i extrema))
      ;; Filter: keep only extrema that are far from each other
      (setf extrema (nreverse extrema))
      (let ((filtered nil) (last -100))
        (dolist (i extrema)
          (when (> (- i last) (* 2 w))
            (push i filtered)
            (setf last i)))
        (nreverse filtered)))))

;;; ============================================================
;;; Segment splitting & coalescing
;;; ============================================================

(defun split-at-indices (points indices)
  (let ((segs nil) (prev 0))
    (dolist (i indices)
      (let ((seg (subseq points prev (1+ i))))
        (when (>= (length seg) *segment-min-pts*)
          (push seg segs)))
      (setf prev i))
    (let ((seg (subseq points prev)))
      (when (>= (length seg) *segment-min-pts*)
        (push seg segs)))
    (nreverse segs)))

(defun same-quadrant-p (dir1 dir2)
  "Are two directions in the same or adjacent cardinal quadrant?
   Prevents coalescing opposite directions."
  (let* ((order '(:e :ne :n :nw :w :sw :s :se))
         (i1 (position dir1 order))
         (i2 (position dir2 order)))
    (when (and i1 i2)
      (let ((d (mod (- i2 i1) 8)))
        (<= d 2)))))

(defun coalesce-segments (segments)
  "Merge adjacent segments whose displacement directions are not reversed
   (same or adjacent quadrant).  This fixes false backtrack splits on circles."
  (let ((result (list (first segments))))
    (dolist (seg (rest segments))
      (let* ((last-seg (car result))
             (last-dir (displacement-direction (first last-seg) (car (last last-seg))))
             (this-dir (displacement-direction (first seg) (car (last seg)))))
        (if (same-quadrant-p last-dir this-dir)
            ;; Merge: append this segment to the last
            (setf (car result) (append last-seg (rest seg)))
            ;; Keep separate
            (push seg result))))
    (nreverse result)))

;;; ============================================================
;;; Reversal pairing
;;; ============================================================

(defun trim-to-length (points target-len)
  (let ((acc 0.0d0) (out (list (first points))))
    (loop for (a b) on points while b
          for seg = (distance a b)
          do (incf acc seg) (push b out)
          while (< acc target-len))
    (nreverse out)))

(defun trim-from-end (points target-len)
  "Return the trailing suffix of POINTS closest to TARGET-LEN."
  (reverse (trim-to-length (reverse points) target-len)))

(defun reversal-kind (seg-a seg-b)
  "Return :scratch, :half-scratch, or NIL."
  (let* ((rev-b (reverse (copy-list seg-b)))
         (p0-a (first seg-a))
         (max-d (loop for p in seg-a maximize (distance p0-a p))))
    (when (< max-d *scratch-min-travel*)
      (return-from reversal-kind nil))
    ;; Path similarity check: compare reversed B with the start of A
    ;; (trim A to match B's length for half-scratches)
    (let* ((len-b (path-length seg-b))
           (a-compare (trim-from-end seg-a len-b))
           (threshold (* max-d *scratch-similarity*)))
      (unless (paths-similar-p a-compare rev-b threshold)
        (return-from reversal-kind nil))
      ;; Determine scratch vs half-scratch
      (let ((end-ratio (/ (distance p0-a (car (last seg-b))) max-d)))
        (cond
          ;; If end is very close to start → full scratch
          ;; (only if return is long enough — avoids false scratch on circles)
          ((and (< end-ratio *scratch-end-ratio*)
                (> (path-length seg-b) (* 0.6d0 (path-length seg-a))))
           :scratch)
          ;; If end is NOT near start but paths match → half-scratch
          (t
            :half-scratch))))))

;;; ============================================================
;;; Main classifier
;;; ============================================================

(defun classify (stroke)
  "Classify a single stroke into a list of gesture objects.

   Strategy:
     1. Dot test — trivial tap detection.
     2. Circle test — full-loop check BEFORE splitting, to avoid false
        backtrack fragments on circles.
     3. Single-gesture test — if no reversals, one gesture.
     4. Split at reversals → coalesce same-direction → pair reverses."
  (let* ((resampled (resample stroke *resample-n*))
         (pts (smooth-points (stroke-points resampled))))
    ;; 1. Dot
    (when (dot-p pts)
      (return-from classify (list (classify-segment pts))))
    ;; 2. Circle (classify whole stroke before splitting)
    (when (circle-p pts)
      (return-from classify (list (classify-segment pts))))
    ;; 3. Find reversals & split
    (let ((indices (find-reversal-indices pts)))
      (if (null indices)
          (list (classify-segment pts))
          ;; Split, coalesce, then pair reversals
          (let* ((segments (split-at-indices pts indices))
                 (coalesced (coalesce-segments segments))
                 (result nil)
                 (i 0))
            (loop while (< i (length coalesced))
                  for seg = (nth i coalesced)
                  for next-seg = (nth (1+ i) coalesced)
                  for rkind = (and next-seg (reversal-kind seg next-seg))
                  if rkind
                    do (let ((inner (classify-segment seg)))
                         (push (if (eq rkind :scratch)
                                   (make-instance 'scratch :points seg :inner inner)
                                   (make-instance 'half-scratch :points seg :inner inner))
                               result)
                         (incf i 2))
                  else
                    do (push (classify-segment seg) result)
                       (incf i))
             (nreverse result))))))

;;; ============================================================
;;; Stroke utility (for modifier detection)
;;; ============================================================

(defun stroke-displacement (stroke)
  "Max distance from the first point."
  (let* ((pts (stroke-points stroke))
         (p0 (first pts)))
    (loop for p in pts maximize (distance p0 p))))

;;; ============================================================
;;; Multitouch
;;; ============================================================

(defparameter *expand-shrink-min-delta* 30.0d0
  "Minimum absolute change in mean pairwise distance to fire expand/shrink.")

(defun mean-pairwise-distance (points)
  (let ((sum 0.0d0) (count 0))
    (loop for rest on points while (rest rest)
          do (dolist (b (rest rest))
               (incf sum (distance (first rest) b))
               (incf count)))
    (if (zerop count) 0.0d0 (/ sum count))))

(defun stroke-is-modifier-p (stroke)
  "A modifier finger: barely moves, acts as spatial context."
  (< (stroke-displacement stroke) *dot-max-diag*))

(defun classify-multitouch (strokes)
  "Returns a gesture-token list, or NIL (meaning handle individually)."
  (let* ((moving (remove-if #'stroke-is-modifier-p strokes)))
    (when (< (length moving) 2)
      (return-from classify-multitouch nil))
    (let* ((starts (mapcar (lambda (s) (first (stroke-points s))) moving))
           (ends   (mapcar (lambda (s) (car (last (stroke-points s)))) moving))
           (s0 (mean-pairwise-distance starts))
           (s1 (mean-pairwise-distance ends))
           (cx (/ (reduce #'+ starts :key #'point-x) (length starts)))
           (cy (/ (reduce #'+ starts :key #'point-y) (length starts)))
           (delta (abs (- s1 s0))))
      (cond
        ((and (> delta *expand-shrink-min-delta*) (> s1 (* 1.5d0 s0)))
         (list (make-instance 'expand :count (length moving) :points starts
                              :centroid (list cx cy))))
        ((and (> delta *expand-shrink-min-delta*) (< s1 (* 0.5d0 s0)))
         (list (make-instance 'shrink :count (length moving) :points starts
                              :centroid (list cx cy))))
        (t nil)))))
