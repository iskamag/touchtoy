(in-package #:touchtoy)

;;; ============================================================
;;; Input session
;;; ============================================================

(defclass input-session ()
  ((active      :reader   active-strokes :initform (make-hash-table))
   (history     :accessor history        :initform nil)
   (last-gesture :accessor last-gesture  :initform nil)
   (on-emit     :reader   on-emit        :initarg :on-emit
                :initform (lambda (tokens) tokens))
   (group-grace :initarg :group-grace :initform 0
                :reader group-grace)
   (group-timer :accessor group-timer :initform nil)))

(defun make-input-session (&key (on-emit (lambda (tokens) tokens)) (group-grace 0))
  (make-instance 'input-session :on-emit on-emit :group-grace group-grace))

;;; ============================================================
;;; Stroke accumulation
;;; ============================================================

(defmethod handle-down ((s input-session) finger x y ts)
  (when (group-timer s) (setf (group-timer s) nil))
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
      (when (zerop (hash-table-count (active-strokes s)))
        (schedule-emit s ts)))))

;;; ============================================================
;;; Overlap grouping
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
;;; Emit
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

(defmethod emit-now ((s input-session))
  (let ((group (take-overlapping-group (history s))))
    (when group
      (let* ((modifiers (remove-if-not #'stroke-is-modifier-p group))
             (moving   (remove-if #'stroke-is-modifier-p group))
             (tokens '()))
        ;; Emit modifier positions as spatial-context tokens
        (dolist (mod-stroke modifiers)
          (let* ((p (first (stroke-points mod-stroke)))
                 (pos (list (point-x p) (point-y p))))
            (push (make-instance 'modifier :position pos) tokens)))
        ;; Classify moving strokes
        (cond
          ((= (length moving) 0))
          ((= (length moving) 1)
           (setf tokens (append tokens (classify (first moving)))))
          (t
           (let ((mt (classify-multitouch moving)))
             (setf tokens (append tokens
                                  (if mt mt
                                      (mapcan #'classify moving)))))))
        (setf tokens (nreverse tokens))
        (setf (last-gesture s) tokens)
        (funcall (on-emit s) tokens)))))
