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
;;; Gesture type hierarchy
;;; ============================================================

(defclass gesture ()
  ((stroke :initarg :stroke :reader gesture-stroke :initform nil)))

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

;;; ============================================================
;;; Gesture protocol — generic functions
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

(defgeneric gesture-direction (g))
(defmethod gesture-direction ((g line)) (line-direction g))
(defmethod gesture-direction ((g corner)) (corner-direction g))
(defmethod gesture-direction ((g circle)) (circle-orientation g))
(defmethod gesture-direction ((g gesture)) nil)

(defgeneric gesture-from (g))
(defmethod gesture-from ((g gesture))
  (let ((s (gesture-stroke g)))
    (when s
      (let ((p (first (stroke-points s))))
        (list (point-x p) (point-y p))))))

(defgeneric gesture-to (g))
(defmethod gesture-to ((g gesture))
  (let ((s (gesture-stroke g)))
    (when s
      (let ((p (car (last (stroke-points s)))))
        (list (point-x p) (point-y p))))))

(defgeneric gesture-bbox (g))
(defmethod gesture-bbox ((g gesture))
  (let ((s (gesture-stroke g)))
    (when s
      (multiple-value-bind (xmin ymin xmax ymax) (bbox (stroke-points s))
        (list xmin ymin xmax ymax)))))

(defun gesture-inner (g)
  (cond ((typep g 'scratch) (scratch-inner g))
        ((typep g 'half-scratch) (half-scratch-inner g))
        (t nil)))

;;; ============================================================
;;; Tuning knobs
;;; ============================================================

(defparameter *resample-n*         64)
(defparameter *dot-max-diag*       40.0d0)
(defparameter *dot-max-length*     90.0d0)
(defparameter *line-max-turning*   (* 0.20d0 pi))
(defparameter *circle-min-turning* (* 1.2d0 pi))
(defparameter *corner-lo-turning*  (* 0.3d0 pi))
(defparameter *corner-hi-turning*  (* 1.0d0 pi))
(defparameter *backtrack-angle*    (* 0.55d0 pi))
(defparameter *backtrack-window*   6)
(defparameter *scratch-end-ratio*  0.30d0)
(defparameter *half-scratch-end-ratio* 0.70d0)
(defparameter *scratch-similarity* 0.30d0)
(defparameter *scratch-min-travel* 50.0d0)
(defparameter *segment-min-length* 5)
(defparameter *smooth-alpha* 0.5d0)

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
                            (vector-angle (first rest)  (second rest)))))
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
               :points (if (>= (length final) n) (subseq final 0 n) final)
               :finger (stroke-finger stroke)
               :start  (stroke-start stroke)
               :end    (stroke-end stroke))))))))

(defun resample-path (points n)
  (stroke-points (resample (make-stroke :points points) n)))

(defun smooth-points (points &optional (alpha *smooth-alpha*))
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
;;; Segment classification predicates
;;; ============================================================

(defun dot-p (points)
  (and (< (bbox-diagonal points) *dot-max-diag*)
       (< (path-length points)   *dot-max-length*)))

(defun consistent-turning-sign-p (points)
  (let ((pos 0) (neg 0))
    (loop for rest on points while (cddr rest)
          for delta = (let ((d (- (vector-angle (second rest) (third rest))
                                  (vector-angle (first rest)  (second rest)))))
                        (atan (sin d) (cos d)))
          do (if (plusp delta) (incf pos) (unless (zerop delta) (incf neg))))
    (let ((total (+ pos neg)))
      (if (zerop total) t (> (/ (max pos neg) total) 0.70d0)))))

(defun circle-p (points)
  (and (> (abs (signed-total-turning points)) *circle-min-turning*)
       (consistent-turning-sign-p points)))

(defun corner-p (points)
  (let* ((turn (abs (signed-total-turning points)))
         (dir  (displacement-direction (first points) (car (last points)))))
    (and (member dir '(:ne :se :sw :nw))
         (or (and (>= turn *corner-lo-turning*) (<= turn *corner-hi-turning*))
             (< turn *line-max-turning*)))))

(defun classify-segment (stroke points)
  "Classify a segment into ONE gesture object.  STROKE is the original raw stroke
   (for metadata); POINTS are the resampled/smoothed segment points."
  (cond
    ((dot-p points)
     (make-instance 'dot :stroke stroke))
    ((circle-p points)
     (make-instance 'circle :stroke stroke
                    :orientation (if (plusp (signed-total-turning points)) :ccw :cw)))
    ((corner-p points)
     (make-instance 'corner :stroke stroke
                    :direction (displacement-direction (first points) (car (last points)))))
    (t
     (make-instance 'line :stroke stroke
                    :direction (displacement-direction (first points) (car (last points)))))))

;;; ============================================================
;;; Backtrack detection
;;; ============================================================

(defun window-direction (points i &optional (w *backtrack-window*))
  (let* ((n (length points))
         (lo (max 0 (- i w)))
         (hi (min (1- n) (+ i w))))
    (if (<= hi lo) 0.0d0
        (vector-angle (nth lo points) (nth hi points)))))

(defun find-backtrack-indices (points)
  (let* ((n (length points))
         (deltas nil)
         (splits nil))
    (loop for i from (+ *backtrack-window* 2)
               below (- n *backtrack-window* 2)
          for before = (window-direction points (- i *backtrack-window*))
          for after  = (window-direction points (+ i *backtrack-window*))
          for delta  = (abs (atan (sin (- after before))
                                  (cos (- after before))))
          when (> delta *backtrack-angle*)
            do (push i deltas))
    (setf deltas (nreverse deltas))
    (when deltas
      (let ((cluster (list (first deltas))))
        (loop for i in (rest deltas)
              do (if (< (- i (first cluster)) (* 2 *backtrack-window*))
                     (push i cluster)
                     (progn (push (nth (floor (length cluster) 2) (nreverse cluster)) splits)
                            (setf cluster (list i)))))
        (push (nth (floor (length cluster) 2) (nreverse cluster)) splits))
      (setf splits (nreverse splits)))
    (remove-if (lambda (i) (or (< i *backtrack-window*)
                               (> i (- n *backtrack-window*))))
               splits)))

(defun split-at-indices (points indices)
  (let ((segs nil) (prev 0))
    (dolist (i indices)
      (let ((seg (subseq points prev (1+ i))))
        (when (>= (length seg) *segment-min-length*)
          (push seg segs)))
      (setf prev i))
    (let ((seg (subseq points prev)))
      (when (>= (length seg) *segment-min-length*)
        (push seg segs)))
    (nreverse segs)))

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
;;; Reversal pairing
;;; ============================================================

(defun trim-to-length (points target-len)
  (let ((acc 0.0d0) (out (list (first points))))
    (loop for (a b) on points while b
          for seg = (distance a b)
          do (incf acc seg) (push b out)
          while (< acc target-len))
    (nreverse out)))

(defun reversal-kind (seg-a seg-b)
  (let* ((rev-b (reverse (copy-list seg-b)))
         (p0-a (first seg-a))
         (max-d (loop for p in seg-a maximize (distance p0-a p))))
    (when (< max-d *scratch-min-travel*)
      (return-from reversal-kind nil))
    ;; For half-scratch, the return is shorter — trim outbound
    ;; to match return's arc length before comparing.
    (let* ((len-b (path-length seg-b))
           (a-compare (trim-to-length seg-a len-b))
           (threshold (* max-d *scratch-similarity*)))
      (unless (paths-similar-p a-compare rev-b threshold)
        (return-from reversal-kind nil))
      (let ((end-dist (distance p0-a (car (last seg-b)))))
        (cond ((< (/ end-dist max-d) *scratch-end-ratio*) :scratch)
              ((> (/ end-dist max-d) *half-scratch-end-ratio*) :half-scratch)
              (t nil))))))

;;; ============================================================
;;; Main classifier
;;; ============================================================

(defun classify (stroke)
  "Classify a single stroke into a LIST of gesture objects."
  (let* ((resampled (resample stroke *resample-n*))
         (pts (smooth-points (stroke-points resampled))))
    ;; Dot check on the full stroke
    (when (dot-p pts)
      (return-from classify
        (list (classify-segment stroke pts))))
    ;; Find backtrack points and split
    (let ((indices (find-backtrack-indices pts)))
      (if (null indices)
          (list (classify-segment stroke pts))
          (let* ((segments (split-at-indices pts indices))
                 (result nil)
                 (i 0))
            (loop while (< i (length segments))
                  for seg = (nth i segments)
                  for next-seg = (nth (1+ i) segments)
                  for rkind = (and next-seg (reversal-kind seg next-seg))
                  if rkind
                    do (push (if (eq rkind :scratch)
                                 (make-instance 'scratch
                                   :stroke stroke
                                   :inner (classify-segment stroke seg))
                                 (make-instance 'half-scratch
                                   :stroke stroke
                                   :inner (classify-segment stroke seg)))
                             result)
                       (incf i 2)
                  else
                    do (push (classify-segment stroke seg) result)
                       (incf i))
            (nreverse result))))))

;;; ============================================================
;;; Multitouch
;;; ============================================================

(defun mean-pairwise-distance (points)
  (let ((sum 0.0d0) (count 0))
    (loop for rest on points while (rest rest)
          do (dolist (b (rest rest))
               (incf sum (distance (first rest) b))
               (incf count)))
    (if (zerop count) 0.0d0 (/ sum count))))

(defun classify-multitouch (strokes)
  (when (< (length strokes) 2)
    (return-from classify-multitouch nil))
  (let* ((starts (mapcar (lambda (s) (first (stroke-points s))) strokes))
         (ends   (mapcar (lambda (s) (car (last (stroke-points s)))) strokes))
         (s0 (mean-pairwise-distance starts))
         (s1 (mean-pairwise-distance ends))
         (cx (/ (reduce #'+ starts :key #'point-x) (length starts)))
         (cy (/ (reduce #'+ starts :key #'point-y) (length starts))))
    (cond
      ((and (> s0 1.0d-3) (> s1 (* 1.25d0 s0)))
       (list (make-instance 'expand :count (length strokes)
                            :centroid (list cx cy))))
      ((and (> s1 1.0d-3) (< s1 (* 0.75d0 s0)))
       (list (make-instance 'shrink :count (length strokes)
                            :centroid (list cx cy))))
      (t nil))))
