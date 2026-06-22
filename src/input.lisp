(in-package #:touchtoy)

;;; ============================================================
;;; Input session
;;;
;;; Two channels (see docs/gesture-math.md 6):
;;;   * the DISCRETE channel: strokes accumulate, and on lift are classified
;;;     into gesture tokens passed to ON-EMIT.
;;;   * the LIVE channel: while fingers are down, ON-LIVE receives provisional
;;;     events (:drag / :scroll / :pinch) so the app can move things and scroll
;;;     in real time.  A stroke the app "consumes" live is suppressed from the
;;;     discrete channel so it does not also fire as a line.
;;; ============================================================

(defclass input-session ()
  ((active       :reader   active-strokes :initform (make-hash-table))
   (history      :accessor history        :initform nil)
   (last-gesture :accessor last-gesture   :initform nil)
   (on-emit      :reader   on-emit        :initarg :on-emit
                 :initform (lambda (tokens) tokens))
   (on-live      :reader   on-live        :initarg :on-live
                 :initform (lambda (event) (declare (ignore event)) nil))
   (group-grace  :initarg :group-grace :initform 0 :reader group-grace)
   (group-timer  :accessor group-timer :initform nil)
   ;; liveness bookkeeping
   (live-last    :reader   live-last      :initform (make-hash-table)) ; finger -> (x . y)
   (consumed     :reader   consumed       :initform (make-hash-table)) ; finger -> t
   (mt-prev      :accessor mt-prev        :initform nil)               ; (cx cy radius)
   ;; concurrency: did any finger move while others were down?
   (saw-overlap  :accessor saw-overlap    :initform nil)))

(defun make-input-session (&key (on-emit (lambda (tokens) tokens))
                                (on-live (lambda (event) (declare (ignore event)) nil))
                                (group-grace 0))
  (make-instance 'input-session :on-emit on-emit :on-live on-live
                                :group-grace group-grace))

(defun latest-point (stroke) (first (stroke-points stroke)))
(defun oldest-point (stroke) (car (last (stroke-points stroke))))

;;; ============================================================
;;; Stroke accumulation
;;; ============================================================

(defmethod handle-down ((s input-session) finger x y ts)
  (when (group-timer s) (setf (group-timer s) nil))
  (setf (gethash finger (active-strokes s))
        (make-stroke :points (list (make-point :x x :y y :t ts))
                     :finger finger :start ts :end ts))
  (setf (gethash finger (live-last s)) (cons x y))
  (remhash finger (consumed s))
  ;; second contact starts the multitouch live baseline
  (when (>= (hash-table-count (active-strokes s)) 2)
    (setf (mt-prev s) (session-mt-state s))))

(defmethod handle-move ((s input-session) finger x y ts)
  (let ((st (gethash finger (active-strokes s))))
    (when st
      (push (make-point :x x :y y :t ts) (stroke-points st))
      (setf (stroke-end st) ts)
      (update-live s finger x y))))

(defmethod handle-up ((s input-session) finger x y ts)
  (declare (ignore x y))
  (let ((st (gethash finger (active-strokes s))))
    (when st
      (remhash finger (active-strokes s))
      (setf (stroke-end st) ts
            (stroke-points st) (nreverse (stroke-points st))
            (stroke-consumed st) (and (gethash finger (consumed s)) t))
      (push st (history s))
      (remhash finger (live-last s))
      (remhash finger (consumed s))
      (when (< (hash-table-count (active-strokes s)) 2) (setf (mt-prev s) nil))
      (when (zerop (hash-table-count (active-strokes s)))
        (schedule-emit s ts)))))

;;; ============================================================
;;; Live channel (6)
;;; ============================================================

(defun session-mt-state (s)
  "Centroid and mean radius of all active fingers' latest points."
  (let ((pts (loop for st being the hash-value of (active-strokes s)
                   collect (latest-point st))))
    (multiple-value-bind (cx cy) (centroid pts)
      (list cx cy (mean-radius pts cx cy)))))

(defun update-live (s finger x y)
  "Emit provisional live events as a finger moves."
  (let ((n (hash-table-count (active-strokes s))))
    (cond
      ;; single finger: a drag, once it has left the dot radius
      ((= n 1)
       (let* ((st (gethash finger (active-strokes s)))
              (o (oldest-point st)))
         (when (> (distance o (make-point :x x :y y)) *dot-max-diag*)
           (let* ((last (gethash finger (live-last s)))
                  (dx (- x (car last))) (dy (- y (cdr last))))
             (when (funcall (on-live s) (list :drag finger x y dx dy))
               (setf (gethash finger (consumed s)) t))
             (setf (gethash finger (live-last s)) (cons x y))))))
      ;; two or more fingers: live pinch + scroll relative to the previous frame
      ((>= n 2)
       (setf (saw-overlap s) t)
       (let ((now (session-mt-state s))
             (prev (mt-prev s)))
         (when prev
           (destructuring-bind (cx cy r) now
             (destructuring-bind (pcx pcy pr) prev
               (let ((dscale (if (> pr 1d-6) (/ r pr) 1.0d0))
                     (dx (- cx pcx)) (dy (- cy pcy)))
                 (funcall (on-live s) (list :scroll dx dy cx cy))
                 (when (> (abs (- dscale 1.0d0)) 1d-4)
                   (funcall (on-live s) (list :pinch dscale cx cy)))))))
         (setf (mt-prev s) now))))))

;;; ============================================================
;;; Overlap grouping (for multi-finger discrete gestures)
;;; ============================================================

(defun strokes-overlap-p (a b)
  (<= (max (stroke-start a) (stroke-start b))
      (min (stroke-end   a) (stroke-end   b))))

(defun take-overlapping-group (history)
  (when (null history) (return-from take-overlapping-group nil))
  (let ((group (list (first history))))
    (loop for st in (rest history)
          while (some (lambda (g) (strokes-overlap-p st g)) group)
          do (push st group))
    (nreverse group)))

;;; ============================================================
;;; Emit (discrete channel)
;;; ============================================================

(defmethod unschedule-emit ((s input-session))
  (setf (group-timer s) nil))

(defmethod schedule-emit ((s input-session) ts)
  (if (plusp (group-grace s))
      (setf (group-timer s) ts)
      (emit-now s)))

(defmethod maybe-emit ((s input-session) now-ts)
  (when (and (group-timer s)
             (>= (- now-ts (group-timer s)) (group-grace s)))
    (setf (group-timer s) nil)
    (emit-now s)))

(defun group-modifier-p (st group)
  "STROKE acts as a modifier if it is stationary AND either held long, or it
   was still down while another finger drew a moving stroke (concurrency)."
  (and (stroke-is-stationary-p st)
       (or (>= (stroke-duration st) *tap-max-ms*)
           (some (lambda (other)
                   (and (not (eq other st))
                        (not (stroke-is-stationary-p other))
                        (strokes-overlap-p st other)))
                 group))))

(defmethod emit-now ((s input-session))
  (let ((group (take-overlapping-group (history s))))
    (when group
      ;; drop strokes already consumed by the live channel (drag/scroll)
      (let* ((clean  (remove-if #'stroke-consumed group))
             (mods   (remove-if-not (lambda (st) (group-modifier-p st clean)) clean))
             (moving (set-difference clean mods))
             (tokens '()))
        ;; modifier (held) fingers -> spatial-context tokens
        (dolist (m mods)
          (let ((p (first (stroke-points m))))
            (push (make-instance 'modifier
                                 :position (list (point-x p) (point-y p))) tokens)))
        ;; moving fingers -> gestures
        (cond
          ((= (length moving) 0))
          ((= (length moving) 1)
           (setf tokens (append tokens (classify (first moving)))))
          (t
           (let ((mt (classify-multitouch moving)))
             (setf tokens (append tokens
                                  (if mt mt (mapcan #'classify moving)))))))
        (setf tokens (nreverse tokens)
              (saw-overlap s) nil
              (last-gesture s) tokens)
        (funcall (on-emit s) tokens)))))
