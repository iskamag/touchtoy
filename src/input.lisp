(in-package #:touchtoy)

;;; ============================================================
;;; Capture session - the unified live-capture engine.
;;;
;;; There are no longer two channels. The session is a pure CAPTURE
;;; STORE: handle-down/move/up accumulate per-finger point trails, and
;;; the consumer pulls live state via ACTIVE-STROKES whenever it wants
;;; (the "held" moment). On release, the session resolves the stroke
;;; group: it identifies held modulator fingers (the DJ left hand),
;;; classifies the moving fingers, attaches a ZONE to every position-
;;; bearing token, and calls ON-RESOLVE with (TOKENS MODULATOR-STATE)
;;; - the "release" moment. The consumer (a dialect) decides what the
;;; tokens MEAN; the engine no longer pre-decides drag/scroll/pinch.
;;;
;;; Modulator state (the DJ left hand) is:
;;;   (:finger-count N :modifiers (list of :modifier gestures, each zoned))
;;; N is 0/1/2... held fingers; the dialect maps it + the zones to
;;; element/mode/aim, live-switchable between right-hand strokes.
;;; ============================================================

(defclass input-session ()
  ((active    :reader   active-strokes :initform (make-hash-table))
   (history   :accessor history        :initform nil)
   (pending :accessor pending-strokes :initform nil)
   (history-limit :reader history-limit :initarg :history-limit :initform nil)
   (last-gesture :accessor last-gesture :initform nil)
   (on-resolve :reader  on-resolve
               :initarg :on-resolve
               :initform (lambda (tokens mods) (declare (ignore tokens mods))))
   (group-grace :initarg :group-grace :initform 0 :reader group-grace)
   (group-timer :accessor group-timer :initform nil)
   (width  :initarg :width  :initform nil :accessor session-width)
   (height :initarg :height :initform nil :accessor session-height)
   (last-modulator-state :accessor last-modulator-state :initform nil)))

(defun make-input-session (&key (on-resolve (lambda (tokens mods)
                                              (declare (ignore tokens mods))))
                                (group-grace 0)
                                (width nil) (height nil) (history-limit nil))
  (make-instance 'input-session :on-resolve on-resolve :group-grace group-grace
                                :width width :height height :history-limit history-limit))

(defun active-captures (session)
  "Live query: the hash of finger -> stroke currently on the pad. The consumer
   reads this in its own tick to do held/realtime interpretation (aim, scroll,
   charge, ...). There is no pushed live channel anymore."
  (active-strokes session))

(defun latest-point (stroke) (first (stroke-points stroke)))
(defun oldest-point (stroke) (car (last (stroke-points stroke))))

;;; ============================================================
;;; Capture accumulation
;;; ============================================================

(defmethod handle-down ((s input-session) finger x y ts)
  (when (group-timer s) (setf (group-timer s) nil))
  (setf (gethash finger (active-strokes s))
        (make-stroke :points (list (make-point :x (df x) :y (df y) :t ts))
                     :finger finger :start ts :end ts)))

(defmethod handle-move ((s input-session) finger x y ts)
  (let ((st (gethash finger (active-strokes s))))
    (when st
      (push (make-point :x (df x) :y (df y) :t ts) (stroke-points st))
      (setf (stroke-end st) ts))))

(defmethod handle-up ((s input-session) finger x y ts)
  (let ((st (gethash finger (active-strokes s))))
    (when st
      (handle-move s finger x y ts)
      (remhash finger (active-strokes s))
      (setf (stroke-end st) ts
            (stroke-points st) (nreverse (stroke-points st)))
      (push st (history s))
      (push st (pending-strokes s))
      (when (and (history-limit s) (> (length (history s)) (history-limit s)))
        (setf (history s) (subseq (history s) 0 (history-limit s))))
      (when (zerop (hash-table-count (active-strokes s)))
        (schedule-emit s ts)))))

(defun df* (x) (coerce x 'double-float))   ; touchtoy points are double-float

;;; ============================================================
;;; Overlap grouping (for multi-finger resolution)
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
;;; Resolution (release-time)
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
  "A stroke acts as a DJ modulator (held left hand) if it is stationary AND
   either held long, or still down while another finger drew a moving stroke."
  (and (stroke-is-stationary-p st)
       (or (>= (stroke-duration st) *tap-max-ms*)
           (some (lambda (other)
                   (and (not (eq other st))
                        (not (stroke-is-stationary-p other))
                        (strokes-overlap-p st other)))
                 group))))

(defun zoned-p (s) (and (session-width s) (session-height s)))

(defun zone-of (s x y)
  (compute-zone x y (session-width s) (session-height s)))

(defun resolve-stroke-group (s group)
  (let ()
    (when group
      (let* ((mods   (remove-if-not (lambda (st) (group-modifier-p st group)) group))
             (moving (sort (remove-if (lambda (st) (or (member st mods)
                                                        (stroke-consumed st)))
                                      (copy-list group)) #'< :key #'stroke-start))
             (tokens '()))
        ;; modulator fingers -> :modifier tokens, each carrying its zone
        (dolist (m mods)
          (let* ((p (first (stroke-points m)))
                 (mod (make-instance 'modifier :position (list (point-x p) (point-y p)))))
            (when (zoned-p s)
              (setf (gesture-zone mod) (zone-of s (point-x p) (point-y p))))
            (push mod tokens)))
        ;; moving fingers -> classified gesture tokens
        (cond
          ((= (length moving) 0))
          ((= (length moving) 1)
           (setf tokens (append tokens (classify (first moving)))))
          (t
           (let ((mt (classify-multitouch moving)))
             (setf tokens (append tokens (if mt mt (mapcan #'classify moving)))))))
        ;; zones on all position-bearing tokens
        (when (zoned-p s)
          (dolist (tok tokens)
            (let ((pts (gesture-points tok)))
              (when pts
                (let ((p (first pts)))
                  (setf (gesture-zone tok) (zone-of s (point-x p) (point-y p))))))))
        (setf (last-gesture s) tokens)
        (let ((mod-state (list :finger-count (length mods)
                               :modifiers (remove-if-not
                                            (lambda (tok) (eq (gesture-kind tok) :modifier))
                                            tokens))))
          (setf (last-modulator-state s) mod-state)
          (funcall (on-resolve s) tokens mod-state))))))


(defmethod emit-now ((s input-session))
  ;; Grace periods may accumulate disjoint strokes. Drain every group once,
  ;; oldest first, and clear storage before invoking application callbacks.
  (let ((groups nil))
    (loop while (pending-strokes s)
          for group = (take-overlapping-group (pending-strokes s))
          do (push group groups)
             (setf (pending-strokes s) (set-difference (pending-strokes s) group)))
    (dolist (group groups) (resolve-stroke-group s group))))
