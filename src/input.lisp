(in-package #:touchtoy)

;;; ============================================================
;;; Input session — tracks multiple concurrent fingers and
;;; emits gesture tokens when strokes complete.
;;; ============================================================

(defclass input-session ()
  ((active      :reader   active-strokes :initform (make-hash-table))
   (history     :accessor history        :initform nil)
   (last-gesture :accessor last-gesture  :initform nil)
   (on-emit     :reader   on-emit        :initarg :on-emit
                :initform (lambda (tokens) tokens))
   ;; For distinguishing sequential from simultaneous strokes:
   ;; when the last finger lifts we wait this many µs before emitting,
   ;; so that a new finger that touches down "at the same time" from
   ;; the user's perspective gets grouped together.
   (group-grace :initarg :group-grace :initform 80000  ; 80 ms
                :reader group-grace)
   (group-timer :accessor group-timer :initform nil)))

(defun make-input-session (&key (on-emit (lambda (tokens) tokens)) (group-grace 0))
  (make-instance 'input-session :on-emit on-emit :group-grace group-grace))

;;; ============================================================
;;; Stroke accumulation
;;; ============================================================

(defmethod handle-down ((s input-session) finger x y ts)
  ;; If there was a pending delayed emit but a new finger touched down
  ;; before the grace period expired, cancel the timer — these
  ;; fingers belong to the same multitouch group.
  (when (group-timer s)
    (setf (group-timer s) nil))
  (setf (gethash finger (active-strokes s))
        (make-stroke :points (list (make-point :x x :y y :t ts))
                     :finger finger :start ts :end ts)))

(defmethod handle-move ((s input-session) finger x y ts)
  (let ((st (gethash finger (active-strokes s))))
    (when st
      (push (make-point :x x :y y :t ts) (stroke-points st))
      (setf (stroke-end st) ts))))

(defmethod handle-up ((s input-session) finger x y ts)
  (declare (ignore x y))
  (let ((st (gethash finger (active-strokes s))))
    (when st
      (remhash finger (active-strokes s))
      (setf (stroke-end st) ts
            (stroke-points st) (nreverse (stroke-points st)))
      (push st (history s))
      ;; If no active fingers remain, schedule or fire emit.
      (when (zerop (hash-table-count (active-strokes s)))
        (schedule-emit s ts)))))

;;; ============================================================
;;; Overlap-based grouping
;;; ============================================================

(defun strokes-overlap-p (a b)
  "Do the time intervals of strokes A and B overlap?"
  (<= (max (stroke-start a) (stroke-start b))
      (min (stroke-end   a) (stroke-end   b))))

(defun take-overlapping-group (history)
  "Take the latest stroke from HISTORY and all preceding strokes
   whose time intervals overlap with it (or with each other,
   transitively)."
  (when (null history)
    (return-from take-overlapping-group nil))
  (let ((group (list (first history))))
    (loop for st in (rest history)
          while (some (lambda (g) (strokes-overlap-p st g)) group)
          do (push st group))
    (nreverse group)))

;;; ============================================================
;;; Emit
;;; ============================================================

(defmethod unschedule-emit ((s input-session))
  (setf (group-timer s) nil))

(defmethod schedule-emit ((s input-session) ts)
  "If group-grace is > 0, note the timestamp and let the app poll
   whether enough time has passed.  Otherwise emit immediately."
  (if (plusp (group-grace s))
      (setf (group-timer s) ts)
      (emit-now s)))

(defmethod maybe-emit ((s input-session) now-ts)
  "Called periodically (e.g. each idle frame). If the grace period
   has elapsed since the last finger lifted, emit the group."
  (when (and (group-timer s)
             (>= (- now-ts (group-timer s)) (group-grace s)))
    (setf (group-timer s) nil)
    (emit-now s)))

(defmethod emit-now ((s input-session))
  "Classify the overlapping group at the tail of history and feed
   tokens to on-emit."
  (let ((group (take-overlapping-group (history s))))
    (when group
      (let ((tokens
              (cond
                ((= (length group) 1)
                 ;; Single stroke → classify normally
                 (classify (first group)))
                (t
                 ;; Multiple overlapping strokes — try multitouch first
                 (let ((mt (classify-multitouch group)))
                   (if mt
                       ;; Recognised multitouch (expand / shrink)
                       mt
                       ;; Fallback: classify each stroke individually,
                       ;; flatten into one token sequence.
                       (mapcan #'classify group)))))))
        (setf (last-gesture s) tokens)
        (funcall (on-emit s) tokens)))))
