(in-package #:touchtoy)

;;; Data types

(defstruct point (x 0d0 :type double-float) (y 0d0 :type double-float) (t 0))

(defstruct stroke
  (points nil :type list) (finger 0) (start 0 :type real) (end 0 :type real)
  (consumed nil))

(defun stroke-duration (stroke)
  (- (stroke-end stroke) (stroke-start stroke)))

;;; Mixin classes

(defclass directed-mixin ()
  ((direction :initarg :direction :initform nil)))
(defclass oriented-mixin ()
  ((orientation :initarg :orientation :initform nil)))

;;; Gesture classes

(defclass gesture () ((points :initarg :points :reader gesture-points :initform nil)
                      (zone :initarg :zone :initform nil :accessor gesture-zone)))
(defclass dot (gesture) ())
(defclass line (directed-mixin gesture) ())
(defclass corner (directed-mixin oriented-mixin gesture) ())
(defclass circle (oriented-mixin gesture) ())
(defclass diagonal-line (directed-mixin gesture) ())
(defclass arc (directed-mixin oriented-mixin gesture) ())
(defclass scratch (gesture) ((inner :initarg :inner :reader scratch-inner)))
(defclass half-scratch (directed-mixin gesture)
  ((inner :initarg :inner :reader half-scratch-inner)))
(defclass expand (gesture)
  ((count :initarg :count :reader expand-count)
   (centroid :initarg :centroid :reader expand-centroid)))
(defclass shrink (gesture)
  ((count :initarg :count :reader shrink-count)
   (centroid :initarg :centroid :reader shrink-centroid)))
(defclass modifier (gesture) ((position :initarg :position :reader modifier-position)))
(defclass tap-object (gesture) ((target :initarg :target :reader tap-object-target)))

;; Backward-compatible accessors
(defun line-direction (g) (gesture-direction g))
(defun corner-direction (g) (gesture-direction g))
(defun corner-orientation (g) (gesture-orientation g))
(defun circle-orientation (g) (gesture-orientation g))
(defun arc-direction (g) (gesture-direction g))
(defun arc-orientation (g) (gesture-orientation g))
(defun half-scratch-direction (g) (gesture-direction g))

;;; Gesture protocol

(defgeneric gesture-kind (g))
(defmethod gesture-kind ((g dot)) :dot)
(defmethod gesture-kind ((g line)) :line)
(defmethod gesture-kind ((g corner)) :corner)
(defmethod gesture-kind ((g circle)) :circle)
(defmethod gesture-kind ((g diagonal-line)) :diagonal-line)
(defmethod gesture-kind ((g arc)) :arc)
(defmethod gesture-kind ((g scratch)) :scratch)
(defmethod gesture-kind ((g half-scratch)) :half-scratch)
(defmethod gesture-kind ((g expand)) :expand)
(defmethod gesture-kind ((g shrink)) :shrink)
(defmethod gesture-kind ((g modifier)) :modifier)
(defmethod gesture-kind ((g tap-object)) :tap-object)

(defgeneric gesture-direction (g))
(defmethod gesture-direction ((g directed-mixin)) (slot-value g 'direction))
(defmethod gesture-direction ((g gesture)) nil)

(defgeneric gesture-orientation (g))
(defmethod gesture-orientation ((g oriented-mixin)) (slot-value g 'orientation))
(defmethod gesture-orientation ((g gesture)) nil)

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
        ((typep g 'half-scratch) (half-scratch-inner g))))

(defgeneric gesture-count (g))
(defmethod gesture-count ((g expand)) (expand-count g))
(defmethod gesture-count ((g shrink)) (shrink-count g))
(defmethod gesture-count ((g gesture)) nil)

;;; Tuning (see docs/gesture-math.md)

(defparameter *resample-n*         64)
(defparameter *dot-max-diag*       38.0d0)
(defparameter *dot-max-length*     30.0d0)
(defparameter *circle-min-sweep*      (* 1.4d0 pi))
(defparameter *circle-min-radius-ratio* 0.25d0)
(defparameter *circle-max-cusp-ratio* 7.0d0)
(defparameter *loop-max-straightness* 0.45d0)
(defparameter *vertex-turning*     (* 0.30d0 pi))
(defparameter *vertex-peak-ratio*  1.9d0)
(defparameter *vertex-window-frac* 1/12)
(defparameter *fold-angle*         (* 0.15d0 pi))  ; phi_fold scratch<->half-scratch
(defparameter *overlap-residual*   0.22d0)
(defparameter *mirror-residual*    0.30d0)
(defparameter *smooth-alpha*       0.5d0)
(defparameter *smooth-passes*      3)
(defparameter *seg-min-pts*        4)
(defparameter *arc-min-turning*    (* 0.72d0 pi))
(defparameter *arc-glide-min-turning* (* 0.50d0 pi))
(defparameter *diagonal-arc-min-turning* (* 0.60d0 pi))
(defparameter *arc-min-length*     60.0d0)
(defparameter *diagonal-line-min-length* 300.0d0)

;;; Geometry primitives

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
  (max 1.0d0 (bbox-diagonal points)))

(defun vector-angle (a b)
  (atan (- (point-y b) (point-y a)) (- (point-x b) (point-x a))))

(defun angle-between (ax ay bx by)
  (let ((na (sqrt (+ (* ax ax) (* ay ay))))
        (nb (sqrt (+ (* bx bx) (* by by)))))
    (if (or (< na 1d-9) (< nb 1d-9)) 0.0d0
        (let ((c (/ (+ (* ax bx) (* ay by)) (* na nb))))
          (acos (max -1.0d0 (min 1.0d0 c)))))))

(defparameter *tangent-stride* 3)

(defun smooth-n (points passes &optional (alpha *smooth-alpha*))
  (dotimes (i passes points) (setf points (smooth-points points alpha))))

(defun tangent-angles (points &optional (d *tangent-stride*))
  (let* ((v (coerce points 'vector)) (n (length v))
         (out (make-array n :initial-element 0.0d0)))
    (dotimes (i n)
      (setf (aref out i)
            (vector-angle (aref v (max 0 (- i d))) (aref v (min (1- n) (+ i d))))))
    out))

(defun turn-deltas (points)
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
  (let ((a (mod (+ radians (/ pi 8.0d0)) (* 2.0d0 pi))))
    (case (floor a (/ pi 4.0d0))
      (0 :e) (1 :se) (2 :s) (3 :sw)
      (4 :w) (5 :nw) (6 :n) (7 :ne) (otherwise :e))))

(defun rotate-dir (dir steps)
  (let ((dirs '(:e :se :s :sw :w :nw :n :ne)))
    (nth (mod (+ (position dir dirs) steps) 8) dirs)))

(defun chord-direction (points)
  (snap8 (vector-angle (first points) (car (last points)))))

(defun cardinal-direction-p (dir)
  (member dir '(:n :e :s :w)))

;;; Resampling & smoothing

(defun resample-list (points n)
  (let ((len (path-length points)))
    (if (or (< (length points) 2) (< len 1d-6))
        (copy-list points)
        (let* ((interval (/ len (1- n)))
               (out (list (first points))) (acc 0.0d0)
               (a (first points)) (rest (rest points)))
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

;;; 1  Primitive classification

(defun dot-p (points)
  "Tiny bounding-box and short path-length → tap."
  (and (< (bbox-diagonal points) *dot-max-diag*)
       (< (path-length points)   *dot-max-length*)))

(defun classify-inner (arm)
  "Re-classify a short arm (half a scratch) as its inner shape."
  (if (< (length arm) *seg-min-pts*)
      (make-instance 'line :points arm :direction (chord-direction arm))
      (let ((g (classify-primitive (smooth-points (resample-list arm 40)))))
        (if (typep g 'dot)
            (make-instance 'line :points arm :direction (chord-direction arm))
            g))))

;;; Loop detection by centroid orbit (shape-invariant)

(defun centroid-orbit (points)
  (let ((v (coerce points 'vector)) (n (length points)))
    (if (< n 3) (values 0.0d0 0.0d0 0.0d0)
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
  (multiple-value-bind (ratio gross signed) (centroid-orbit points)
    (declare (ignore gross))
    (and (>= ratio *circle-min-radius-ratio*)
         (>= (abs signed) *circle-min-sweep*)
         (< (straightness points) *loop-max-straightness*))))

(defun circle-orbit-p (points &optional (sharp-points points))
  (and (loop-orbit-p points)
       (< (cusp-peak-ratio sharp-points) *circle-max-cusp-ratio*)))

(defun cusp-peak-ratio (points)
  (let* ((tau (windowed-turning points))
         (n (length tau))
         (w (max 2 (floor (* n *vertex-window-frac*)))))
    (if (<= n (* 2 w)) 0.0d0
        (let ((mx 0.0d0) (sum 0.0d0) (cnt 0))
          (loop for k from w below (- n w)
                do (incf sum (abs (aref tau k))) (incf cnt)
                   (setf mx (max mx (abs (aref tau k)))))
          (if (and (plusp cnt) (> sum 1d-6))
              (/ mx (/ sum cnt)) 0.0d0)))))

(defun make-circle (points)
  (multiple-value-bind (ratio gross signed) (centroid-orbit points)
    (declare (ignore ratio gross))
    (make-instance 'circle :points points
                   :orientation (if (plusp signed) :cw :ccw))))

(defun classify-primitive (points &key (allow-dot t))
  (cond
    ((and allow-dot (dot-p points))
     (make-instance 'dot :points points))
    ((< (length points) *seg-min-pts*)
     (make-instance 'line :points points :direction (chord-direction points)))
    ((circle-orbit-p points (smooth-points points))
     (make-circle points))
    (t
     (let* ((dir (chord-direction points))
            (theta (signed-total-turning points))
            (abst (abs theta))
            (pl (path-length points))
            (scale (stroke-scale points)))
       (cond
         ;; Arc (half-circle): enough turning and long enough to be unambiguous.
          ;; Direction is the bulge (opening) direction -- perpendicular to the
          ;; chord, toward the side the arc curves -- so it matches the corner
          ;; convention rather than reporting the chord.
         ((and (>= abst *arc-min-turning*)
               (>= pl *arc-min-length*))
          (make-instance 'arc :points points
                         :direction (rotate-dir dir (if (plusp theta) -2 2))
                         :orientation (if (plusp theta) :cw :ccw)))
         ;; Diagonal chord
         ((not (cardinal-direction-p dir))
          (if (< abst (* 0.25d0 pi))
              ;; Straight diagonal
               (if (>= pl *diagonal-line-min-length*)
                  (make-instance 'diagonal-line :points points :direction dir)
                  (make-instance 'corner :points points :direction dir :orientation nil))
              ;; Curved diagonal (quarter-arc)
              (make-instance 'corner :points points
                             :direction (rotate-dir dir (if (plusp theta) -2 2))
                             :orientation (if (plusp theta) :cw :ccw))))
         ;; Cardinal chord → line
         (t
           (make-instance 'line :points points :direction dir)))))))

;;; 2  Vertex detection

(defun windowed-turning (points)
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

;;; 3  Scratch (retrace) vs half-scratch (mirror)

(defun overlap-residual (arm-a arm-b scale)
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
  (mapcar (lambda (p)
            (let* ((px (- (point-x p) (point-x pivot)))
                   (py (- (point-y p) (point-y pivot)))
                   (dot (+ (* px ux) (* py uy))))
              (make-point :x (+ (point-x pivot) (- (* 2 dot ux) px))
                          :y (+ (point-y pivot) (- (* 2 dot uy) py)))))
          arm))

(defun mirror-residual (arm-a arm-b pivot scale)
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

(defun reversal-pair (seg-a seg-b scale &key (momentum :unknown))
  "Decide if SEG-A (ending at pivot) and SEG-B (starting at pivot) form a
   retrace → :SCRATCH, mirror → :HALF-SCRATCH, or NIL.  MOMENTUM from
   ANALYZE-MOMENTUM (:BRAKE, :GLIDE, :UNKNOWN) guides the scratch vs
   half-scratch split when real timestamps are available."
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
          (overlap-val (overlap-residual arm-a arm-b scale))
          (overlap (< overlap-val *overlap-residual*))
          (mirror-val (mirror-residual arm-a arm-b pivot scale))
          (mirror  (< mirror-val *mirror-residual*)))
     (cond
       ;; Near-collinear arms that mirror much better than retrace
       ;; are half-scratches — a narrow V looks collinear but is
       ;; a mirror, not a retrace.  Check before scratch so the
       ;; scratch condition doesn't claim it via overlap.
        ((and (< 0.25d0 ratio 4.0d0)
              (< phi *fold-angle*) (> phi (* 0.1d0 pi))
              mirror (< mirror-val (* 0.15d0 overlap-val)))  ; mirror >> retrace
        :half-scratch)
       ((and (not (eq momentum :glide)) collinear overlap
             (< 0.25d0 ratio 4.0d0))
        :scratch)
        ((and (< 0.25d0 ratio 4.0d0)
              (or (and (>= phi *fold-angle*) mirror
                       (or (eq momentum :unknown) overlap))
                  (and (eq momentum :glide) collinear overlap)))
        :half-scratch))))

(defun find-chord-transversal (v cx cy rmean &key (straight-thresh 0.88d0))
  "Longest straight run through the disk with endpoints on the boundary
   (radius >= 0.6 rmean) dipping into the interior (min radius < 0.5 rmean).
   Returns (i j run) or NIL."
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
                   (when (and (> (straightness run) straight-thresh)
                              (< rmin (* 0.5d0 rmean)))
                     (when (or (null best)
                               (> (- j i) (- (second best) (first best))))
                       (setf best (list i j run))))))))
    best))

(defun %try-pluto-chord (points thresh signed-orig)
  "Try to find a Pluto chord at a given straightness threshold.
   Returns (values chord-direction loop-points) or NIL.
   SIGNED-ORIG is the original loop's signed orbit (for orientation check)."
  (multiple-value-bind (cx cy) (centroid points)
    (let* ((v (coerce points 'vector)) (c (make-point :x cx :y cy))
           (rmean (/ (loop for p across v sum (distance p c)) (length v)))
           (chord (find-chord-transversal v cx cy rmean :straight-thresh thresh)))
      (when chord
        (let* ((i (first chord)) (j (second chord))
               (rem (append (loop for k below i collect (aref v k))
                            (loop for k from (1+ j) below (length v) collect (aref v k)))))
          (multiple-value-bind (rr rg rs) (centroid-orbit rem)
            (declare (ignore rr rg))
            (when (and (>= (abs rs) *circle-min-sweep*)
                       (< (straightness rem) *loop-max-straightness*)
                       (< (cusp-peak-ratio rem) *circle-max-cusp-ratio*)
                       ;; Remainder must orbit in the same direction
                       ;; as the original loop — rejecting a marginal
                       ;; chord that flips the orientation.
                       (eq (if (plusp signed-orig) :cw :ccw)
                           (if (plusp rs) :cw :ccw)))
              (values (chord-direction (third chord)) rem))))))))

(defun circle-half-scratch-p (points)
  "Pluto ⯖ — loop with a chord crossing its interior.
   Uses a higher sweep threshold (2π) than LOOP-ORBIT-P to avoid
   mistaking bowed-arm scratches for Pluto glyphs."
  (multiple-value-bind (ratio gross signed) (centroid-orbit points)
    (declare (ignore ratio))
    (when (>= gross (* 2.0d0 pi))
      (let ((chord-normal
             (multiple-value-list (%try-pluto-chord points 0.88d0 signed)))
            (chord-relaxed
             (multiple-value-list (%try-pluto-chord points 0.84d0 signed))))
        (cond
          ((car chord-normal) (values-list chord-normal))
          ((car chord-relaxed) (values-list chord-relaxed)))))))

;;; 4  Momentum analysis — replaces old timing thresholds

(defun analyze-momentum (pts)
  "Return a list of (index . type) events from raw dt ratios:
   :STOP (dt > 30x median — finger lifted),
   :BRAKE (dt > 5x median — intentional reversal),
   :GLIDE (dt consistently near median — continuous sweep).
   Returns NIL when pts have no real timestamps (synthetic data)."
  (let* ((n (length pts))
         (has-ts (loop for p in pts thereis (> (point-t p) 0))))
    (unless has-ts (return-from analyze-momentum nil))
    (let* ((dts (loop for (a b) on pts while b
                      collect (- (point-t b) (point-t a))))
           (sorted (sort (copy-list dts) #'<))
           (dt-median (if sorted (nth (floor (length dts) 2) sorted) 0))
           (events nil))
      (when (> dt-median 0)
        (loop for i from 0 below (length dts) for d in dts
              when (< i (- n 2))
              do (when (> d (* 30 dt-median))
                   (push (cons i :stop) events))
                 (when (> d (* 5 dt-median))
                   (push (cons i :brake) events)))
        (loop for i from 1 below (1- (length dts)) for d = (nth i dts)
              when (and (< d (* 1.5 dt-median))
                        (< (abs (- d (nth (1- i) dts))) (* 0.4 dt-median))
                        (< (abs (- d (nth (1+ i) dts))) (* 0.4 dt-median)))
              do (push (cons i :glide) events)))
      (let ((stop-idx (loop for e in events when (eq (cdr e) :stop) collect (car e))))
        (setf events (loop for e in events
                           unless (and (not (eq (cdr e) :stop))
                                       (member (car e) stop-idx))
                           collect e)))
      (nreverse events))))

;;; 5  Whole-stroke detection

(defun try-whole-stroke (pts pts-sharp momentum-events)
  "Attempt single-gesture (un-split) classification: double-traversal
   scratch, Pluto (loop + chord), or plain circle/oval.  Returns NIL
   to let CLASSIFY-SEGMENTS handle it."
  (let ((has-stop (loop for e in momentum-events thereis (eq (cdr e) :stop))))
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
    (unless (or has-stop
                (let ((tau (windowed-turning pts-sharp)))
                  (loop for i below (length tau)
                        thereis (> (abs (aref tau i)) (* 0.9d0 pi)))))
      (multiple-value-bind (chord-dir loop-pts) (circle-half-scratch-p pts)
        (when chord-dir
          (return-from try-whole-stroke
            (list (make-instance 'half-scratch :points pts
                                 :inner (make-circle loop-pts) :direction chord-dir))))))
    (unless has-stop
      (when (circle-orbit-p pts pts-sharp)
        (return-from try-whole-stroke (list (make-circle pts)))))
    nil))

;;; 6  Rewrite: adjacent segments → scratch / half-scratch

(defun momentum-at (vertex-idx momentum-events)
  (let ((closest nil) (best-d 10))
    (dolist (e momentum-events)
      (let ((d (abs (- (car e) vertex-idx))))
        (when (< d (min best-d 4))
          (setf closest (cdr e) best-d d))))
    (or closest :unknown)))

(defun rewrite-segments (segs vertices momentum-events scale)
  (labels ((trim (seg)
             (let ((n (length seg)) (k 3))
               (if (<= n (* 2 k)) seg (subseq seg k (- n k))))))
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
                      (momentum (if v-idx (momentum-at v-idx momentum-events) :unknown))
                      (kind (reversal-pair a b scale :momentum momentum)))
                 (when kind
                   (let ((arm-a a))
                     (let ((inner (classify-inner
                                   (butlast arm-a (max 1 (floor (length arm-a) 8))))))
                       (setf (nth i tokens)
                             (if (eq kind :scratch)
                                 (make-instance 'scratch :points (append arm-a (rest b)) :inner inner)
                                 (make-instance 'half-scratch
                                   :points (append arm-a (rest b)) :inner inner
                                   :direction (chord-direction (append arm-a (rest b))))))
                       (setf (aref merged i) :compound (aref merged j) t))))))
    (loop for i from 0 below n
          unless (eq (aref merged i) t)
          collect (nth i tokens)))))

;;; 7  Segment classification

(defun refine-vertex-dt (v dts)
  (let ((best-v v) (best-dt 0))
    (loop for off from -3 to 3
          for j = (+ v off)
          when (and (>= j 0) (< j (length dts)))
          do (when (> (nth j dts) best-dt)
               (setf best-dt (nth j dts) best-v j)))
    best-v))

(defun classify-segments (pts pts-sharp scale momentum-events)
  "Split PTs at geometric vertices (refined by max-dt and augmented
   with :STOP events), classify each segment as primitive, then apply
   scratch/half-scratch rewrite rules.  Backward elimination removes
   spurious vertices by trying each for removal."
  (let* ((has-stop (loop for e in momentum-events thereis (eq (cdr e) :stop)))
         (dts (loop for (a b) on pts while b collect (- (point-t b) (point-t a))))
         (has-ts (some #'plusp dts))
         (dt-median (if has-ts
                        (nth (floor (length dts) 2) (sort (copy-list dts) #'<)) 0))
         (vertices (find-vertices pts-sharp))
         (vertices (if has-ts
                       (loop for v in vertices collect (refine-vertex-dt v dts))
                       vertices))
         (vertices (sort (remove-duplicates vertices) #'<))
         (vertices (if has-stop
                       (let ((stop-v (loop for e in momentum-events
                                           when (eq (cdr e) :stop)
                                           collect (car e))))
                         (sort (remove-duplicates (append vertices stop-v)) #'<))
                       vertices))
         (vertices (loop for v in vertices
                         when (and (>= v *seg-min-pts*)
                                   (<= v (- (length pts) *seg-min-pts* 1)))
                         collect v)))
    (when (null vertices)
      (return-from classify-segments (list (classify-primitive pts))))
    (let* ((segs (coerce (split-at-vertices pts vertices) 'vector))
           (result (rewrite-segments segs vertices momentum-events scale))
           (result-len (length result)))
      (let ((best result) (best-len result-len))
        (when (and (> (length vertices) 1) (> best-len 1))
          (let ((best-score (straightness (subseq pts 0 (1+ (first vertices))))))
            (loop for i from 0 below (length vertices)
                  for sub-v = (append (subseq vertices 0 i) (subseq vertices (1+ i)))
                  for sub-segs = (coerce (split-at-vertices pts sub-v) 'vector)
                  for sub-result = (rewrite-segments sub-segs sub-v momentum-events scale)
                  for sub-len = (length sub-result)
                  for sub-score = (if sub-v (straightness (subseq pts 0 (1+ (first sub-v)))) 0.0d0)
                  when (or (< sub-len best-len)
                          (and (= sub-len best-len) (> sub-score best-score)))
                  do (setf best sub-result best-len sub-len best-score sub-score))))
        (cond
          ((> (straightness pts) 0.8d0)
           (list (classify-primitive pts)))
          ((and has-stop (> best-len 3))
           (let ((single (list (classify-primitive pts))))
             (if (< (length single) best-len) single best)))
          (t best))))))

(defun classify (stroke)
  "Classify a single stroke into a list of gesture objects.
   Pipeline: preprocess → analyse momentum → try whole-stroke
   (double-traversal, Pluto, circle) → split at vertices →
   classify primitives → rewrite adjacent pairs as scratches /
   half-scratches."
  (let* ((raw (stroke-points stroke))
         (rn (max *seg-min-pts* (min *resample-n* (floor (path-length raw) 2))))
         (resampled (resample-list raw rn))
         (pts-sharp (smooth-points resampled))
         (pts (smooth-n resampled *smooth-passes*)))
    (when (dot-p pts)
      (return-from classify (list (make-instance 'dot :points pts))))
    (when (< (length pts) *seg-min-pts*)
      (return-from classify (list (classify-primitive pts))))
    (let ((momentum-events (analyze-momentum pts))
          (scale (stroke-scale pts)))
      ;; Momentum-aware arc: strokes with real timestamps and moderate
      ;; turning are likely intentional arcs, not noisy lines.
      ;; Diagonal-chord strokes need higher turning to stay distinct
      ;; from quarter-arc corners.
       (let* ((dir (chord-direction pts))
              (relaxed (cardinal-direction-p dir))
              (has-ts-motion (loop for e in momentum-events
                                   thereis (find (cdr e) '(:glide :brake))))
              (stheta (signed-total-turning pts))
              (turning (abs stheta))
              (pl (path-length pts))
              (mom-thresh (if relaxed *arc-glide-min-turning* *diagonal-arc-min-turning*)))
         (when (and has-ts-motion
                    (>= turning mom-thresh)
                    (< turning *arc-min-turning*)
                    (>= pl *arc-min-length*))
           (return-from classify
             (list (make-instance 'arc :points pts
                                  :direction (rotate-dir dir (if (plusp stheta) -2 2))
                                  :orientation (if (plusp stheta) :cw :ccw))))))
      (or (try-whole-stroke pts pts-sharp momentum-events)
          (classify-segments pts pts-sharp scale momentum-events)))))

;;; Stroke utilities

(defun stroke-displacement (stroke)
  (let* ((pts (stroke-points stroke)) (p0 (first pts)))
    (if (null pts) 0.0d0 (loop for p in pts maximize (distance p0 p)))))

;;; 4  Multitouch

(defparameter *pinch-min*  26.0d0)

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

;;; 5  Tap vs modifier

(defparameter *tap-max-ms* 250000)

(defun stroke-is-stationary-p (stroke)
  (< (stroke-displacement stroke) *dot-max-diag*))

(defun stroke-is-modifier-p (stroke)
  (and (stroke-is-stationary-p stroke)
       (>= (stroke-duration stroke) *tap-max-ms*)))
