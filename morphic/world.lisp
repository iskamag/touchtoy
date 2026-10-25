(in-package #:touchtoy-morphic)

(defvar *shell-modes* nil)
(defvar *pending-modulator* nil)
(defvar *camera-input-time* nil "Timestamp of the current input update, in microseconds.")

;;; Directional focus state. The anchor is fixed for the duration of one
;;; focus gesture; the preview (see *focus-preview* in morph.lisp) is the
;;; candidate the flick currently points at, or the committed window inside
;;; the deadzone.
(defvar *focus-press* nil "Screen position where the flicking finger went down.")
(defvar *focus-gesture-point* nil "Latest screen position of the flicking finger.")
(defvar *focus-walk-dir* nil "Unit direction of the continuous walk, or nil.")
(defvar *focus-walk-elapsed* 0.0d0 "Seconds since the last walk step.")

(declaim (inline us))
(defun us () (floor (* 1000000 (/ (get-internal-real-time)
                                  internal-time-units-per-second))))


;;; --- Event pool repair (Trial stale-FASL workaround) ---------

(defun warm-event-pool (class initargs)
  (let ((pool (gethash class trial::+event-pools+)))
    (when pool
      (let* ((instances (trial::event-pool-instances pool))
             (n (length instances)))
        (dotimes (i n)
          (let ((instance (aref instances i)))
            (setf (aref instances i)
                  (apply #'make-instance class initargs))))
        (setf (trial::event-pool-index pool) 0)))))

(defun repair-event-pools ()
  (warm-event-pool 'trial:key-press   '(:key nil :modifiers nil :repeat nil))
  (warm-event-pool 'trial:key-release '(:key nil :modifiers nil :repeat nil))
  (warm-event-pool 'trial:text-entered '(:text "" :replace nil)))


(defun camera-pan (world dx dy)
  (let ((z (max (camera-zoom world) 0.001d0)))
    (decf (camera-x world) (/ (tt:df dx) z))
    (decf (camera-y world) (/ (tt:df dy) z))
    (mark-dirty world)))

(defun camera-zoom-to (world factor &optional center-x center-y)
  "Zoom the camera by FACTOR.  If CENTER-X/Y are given (screen coords),
   zoom around that point so it stays fixed on screen."
  (let* ((old-z (camera-zoom world))
         (new-z (clamp (* old-z factor) 0.1d0 10.0d0)))
    (when center-x
      (let ((wx (/ (tt:df center-x) old-z))
            (wy (/ (tt:df center-y) old-z)))
        (setf (camera-x world) (+ (camera-x world) wx (- (/ (tt:df center-x) new-z)))
              (camera-y world) (+ (camera-y world) wy (- (/ (tt:df center-y) new-z))))))
    (setf (camera-zoom world) new-z)
    (mark-dirty world)))

(defun camera-target-for (world morph)
  "World point the camera should ease toward to centre MORPH on screen."
  (let ((b (bounds morph)))
    (values (+ (rect-x b) (* 0.5 (rect-w b)))
            (+ (rect-y b) (* 0.5 (rect-h b))))))

(defun center-camera-on (world morph &optional (rate 0.18d0))
  "Ease the camera toward centring MORPH, in one step of the walk. Small
   per-step factor keeps the motion a glide rather than a jump."
  (multiple-value-bind (tx ty) (camera-target-for world morph)
    (let* ((zoom (camera-zoom world))
           (view-w (/ (rect-w (bounds world)) zoom))
           (view-h (/ (rect-h (bounds world)) zoom))
           (target-x (- tx (* 0.5 view-w)))
           (target-y (- ty (* 0.5 view-h))))
      (setf (camera-x world) (+ (camera-x world) (* rate (- target-x (camera-x world))))
            (camera-y world) (+ (camera-y world) (* rate (- target-y (camera-y world)))))
      (mark-dirty world))))


(defun screen->world (world sx sy)
  "Convert screen coordinates (y-down, top-left) to world-plane
   coordinates accounting for camera pan and zoom."
  (let* ((zoom (max (camera-zoom world) 0.001d0))
         (wx (+ (/ (tt:df sx) zoom) (camera-x world)))
         (wy (+ (/ (tt:df sy) zoom) (camera-y world))))
    (values wx wy)))

(defun world->screen (world wx wy)
  (let* ((zoom (camera-zoom world))
         (sx (* (- (tt:df wx) (camera-x world)) zoom))
         (sy (* (- (tt:df wy) (camera-y world)) zoom)))
    (values sx sy)))


(defun gesture-position (g)
  "Extract position from a resolved gesture, if available."
  (when g
    (let ((pts (gesture-points g)))
      (when pts
        (list (point-x (first pts)) (point-y (first pts)))))))


(defclass morphic-input-session (tt:input-session)
  ((world :initarg :world :reader session-world)))

(define-shader-entity world-morph (gl-background-morph trial:listener)
  ((session :accessor world-session)
   (device :initarg :device :initform (make-instance 'tt:laptop-device) :accessor world-device)
   (modes :initarg :modes :initform *shell-modes* :accessor world-modes)
   (mode :initform nil :accessor world-mode)
   (gesture-mode :initform :normal :accessor world-gesture-mode)
   (input-mode :initform :normal :accessor world-input-mode)
   (buffer :initform nil :accessor world-buffer)
   (buffer-context :initform nil :accessor world-buffer-context)
   (modulator :initform nil :accessor world-modulator)
   (selected :initform nil :accessor world-selected)
   (touchpad :initform nil :accessor world-touchpad)
   (modifier-held :initform nil :accessor world-modifier-held)
   (mirror-edges :initarg :mirror-edges :initform nil :accessor world-mirror-edges)
   (focus-anchor :initform nil :accessor world-focus-anchor)
   (focus-committed :initform nil :accessor world-focus-committed)
   (focus-history :initform nil :accessor world-focus-history)
   (previous-summary :initform nil :accessor world-previous-summary)
   (move-centroid :initform nil :accessor world-move-centroid)
   (pinch-last-dist :initform nil :accessor world-pinch-last-dist)
   (pan-momentum :initarg :pan-momentum :initform 0.5d0 :accessor world-pan-momentum
                 :documentation "Drift amount from 0 (off) to 1 (longest glide); NIL also disables momentum.")
   (pan-velocity-x :initform 0.0d0 :accessor world-pan-velocity-x)
   (pan-velocity-y :initform 0.0d0 :accessor world-pan-velocity-y)
   (pan-samples :initform nil :accessor world-pan-samples)
   (pan-coasting :initform nil :accessor world-pan-coasting)
   (chord-silence :initform 0 :accessor world-chord-silence)
   (chord-timeout :initform 0.5 :accessor world-chord-timeout)
   (camera-x :initform 0.0d0 :accessor camera-x)
   (camera-y :initform 0.0d0 :accessor camera-y)
   (camera-zoom :initform 1.0d0 :accessor camera-zoom))
  (:default-initargs :bounds (make-rect 0 0 960 600) :fill (vec 0 0 0 0)))

(defun stop-camera-momentum (world)
  (setf (world-pan-velocity-x world) 0.0d0
        (world-pan-velocity-y world) 0.0d0
        (world-pan-samples world) nil
        (world-pan-coasting world) nil))

;;; Motion model follows DriftWM src/canvas.rs (7ce05ed): an 80 ms
;;; displacement window and speed-dependent, geometrically spaced coast time.
;;; https://github.com/malbiruk/driftwm/blob/7ce05ed/src/canvas.rs
(defun record-pan-sample (world timestamp dx dy)
  (when timestamp
    (push (list timestamp dx dy) (world-pan-samples world))
    (setf (world-pan-samples world)
          (remove-if (lambda (sample) (> (- timestamp (first sample)) 80000))
                     (world-pan-samples world))
          (world-pan-coasting world) nil)))

(defun launch-camera-momentum (world timestamp)
  ;; A stationary release ages the same window without inventing movement.
  (when timestamp (record-pan-sample world timestamp 0.0d0 0.0d0))
  (let* ((samples (world-pan-samples world))
         (elapsed (and (rest samples)
                       (/ (- (first (first samples)) (first (car (last samples)))) 1000000.0d0))))
    (when (and elapsed (> elapsed 0))
      (setf (world-pan-velocity-x world) (/ (loop for sample in samples sum (second sample)) elapsed)
            (world-pan-velocity-y world) (/ (loop for sample in samples sum (third sample)) elapsed)
            (world-pan-coasting world) t))
    (setf (world-pan-samples world) nil)))

(defun pan-drift-retention (drift speed)
  (let* ((fling (* 0.05d0 (expt (/ 2.3d0 0.05d0) (clamp drift 0.0d0 1.0d0))))
         (half-life (* fling (expt 0.28d0 (- 1.0d0 (min 1.0d0 (/ speed 2500.0d0)))))))
    (min 0.995d0 (expt 0.5d0 (/ 1.0d0 (* 60.0d0 half-life))))))

(defmethod step-morph ((world world-morph) dt)
  (let ((drift (world-pan-momentum world)))
    (cond
      ((or (null drift) (<= drift 0)) (stop-camera-momentum world))
      ((and (> dt 0) (world-pan-coasting world))
       (let* ((vx (world-pan-velocity-x world)) (vy (world-pan-velocity-y world))
              (speed (sqrt (+ (* vx vx) (* vy vy)))))
         (if (< speed 15.0d0)
             (stop-camera-momentum world)
             (let ((decay (expt (pan-drift-retention drift speed) (* dt 60.0d0))))
               (incf (camera-x world) (* vx dt))
               (incf (camera-y world) (* vy dt))
               (setf (world-pan-velocity-x world) (* vx decay)
                     (world-pan-velocity-y world) (* vy decay))
               (mark-dirty world))))))))
(defmethod render ((world world-morph) (program shader-program)) (values))
(defmethod initialize-instance :after ((world world-morph) &key (try-touchpad t) (touchpad-grab t))
  (setf (world-session world)
        (make-instance 'morphic-input-session :world world :history-limit 32
          :width (rect-w (bounds world)) :height (rect-h (bounds world))
          :on-resolve (lambda (tokens modifiers) (dispatch-from-gestures world tokens modifiers))))
  (let ((tt:*modes* (world-modes world)))
    (tt:build-modes (world-device world))
    (setf (world-modes world) tt:*modes*))
  (when try-touchpad
    (let ((path (tt:find-touchpad)))
      (when path
        (handler-case
            (setf (world-touchpad world) (tt:make-touchpad-source path (world-session world)
               (truncate (rect-w (bounds world))) (truncate (rect-h (bounds world))) :grab touchpad-grab))
          (error (c) (v:info :morphic "Touchpad unavailable: ~a" c)))))))
(defmethod trial:finalize :before ((world world-morph))
  (when (world-touchpad world) (tt:close-touchpad (world-touchpad world))))

(defun focus-morph (world morph)
  "Commit focus to MORPH (or nil). Keeps a most-recently-focused history so
   closing a window can fall back to what was focused before it."
  (let ((previous (world-selected world)))
    (when (and previous (not (eq previous morph)))
      (pushnew previous (world-focus-history world) :test #'eq))
    (setf (world-focus-history world)
          (delete morph (world-focus-history world) :test #'eq)))
  (setf (world-selected world) morph *selected* morph)
  (if morph (show-halo-for morph) (dismiss-halo))
  morph)

(defun nearest-focus-window (world point-x point-y)
  "The window closest to (POINT-X,POINT-Y) in screen coords, or nil."
  (let ((best nil) (best-dist nil))
    (dolist (window (focus-windows world) best)
      (multiple-value-bind (cx cy) (window-centre-screen world window)
        (let ((d (sqrt (+ (expt (- cx point-x) 2) (expt (- cy point-y) 2)))))
          (when (or (null best-dist) (< d best-dist))
            (setf best window best-dist d)))))))

(defun rehome-focus (world closed)
  "Pick the next focus after CLOSED is removed: the most recent still-open
   window from the focus history, else the window nearest CLOSED's centre."
  (setf (world-focus-history world) (delete closed (world-focus-history world) :test #'eq))
  (let ((windows (focus-windows world)))
    (or (find-if (lambda (w) (member w windows)) (world-focus-history world))
        (let* ((b (bounds closed)) (sx (rect-x b)) (sy (rect-y b)))
          (multiple-value-bind (x y) (morph-to-world closed (+ sx (* 0.5 (rect-w b)))
                                                               (+ sy (* 0.5 (rect-h b))))
            (multiple-value-bind (px py) (world->screen world x y)
              (nearest-focus-window world px py)))))))

;;; --- Directional focus -----------------------------------------
;;;
;;; The laptop touchpad has no cursor, so focus cannot be "the morph under
;;; the finger". The modifier hand holds Focus open; the canvas finger
;;; flicks a direction from an anchor and the window that way previews.
;;; Release commits. A flick below the deadzone is a dot: keep the focus.

(defparameter *focus-deadzone* 24.0d0
  "Screen pixels of finger travel below which a focus flick is a dot (keep).")
;; Deliberately wider than DriftWM's find_nearest (±45°): that reference
;; scores candidates by dist²/dot inside its cone, while this picks the
;; smallest angle inside a wider cone — a flick, not a pointer push.
;; https://github.com/malbiruk/driftwm/blob/7ce05ed/src/canvas.rs
(defparameter *focus-cone* 1.05d0
  "Half-angle (radians, ~60°) of the cone a candidate must fall within.")
(defparameter *focus-walk-interval* 0.4d0
  "Seconds between steps of the continuous walk.")

(defun focus-windows (world)
  "Candidate windows, front-to-back order so later siblings win ties. Collects
   a fresh list: REMOVE-IF-NOT may share structure with the live SUBMORPHS, and
   adding a ghost halo mutates that list mid-iteration."
  (loop for m in (submorphs world) when (window-morph-p m) collect m))

(defun window-centre-screen (world window)
  "Centre of WINDOW's bounds in screen (y-down, top-left) coordinates.
   MORPH-TO-WORLD already applies WINDOW's own bounds, so the point passed
   in is the centre in WINDOW-local coords (half its size), not the
   bounds-relative top-left offset."
  (let ((b (bounds window)))
    (multiple-value-bind (x y) (morph-to-world window (* 0.5 (rect-w b)) (* 0.5 (rect-h b)))
      (world->screen world x y))))

(defun focus-anchor-screen (world)
  "The anchor for a new flick: the last committed window's centre, or the
   screen centre when the last focus was not a window (or there was none).
   Note this reads the COMMIT, not `world-selected`, which may still be the
   previously committed window at the moment focus-begin runs."
  (let ((last (or (world-focus-committed world) (world-selected world))))
    (if (and last (member last (focus-windows world)))
        (window-centre-screen world last)
        (values (* 0.5 (rect-w (bounds world))) (* 0.5 (rect-h (bounds world)))))))

(defun focus-flick-direction ()
  "Unit direction from where the canvas finger went down to where it is now,
   or NIL inside the deadzone. Independent of the anchor, so it stays stable
   as the anchor moves during a walk."
  (when (and *focus-gesture-point* *focus-press*)
    (let* ((dx (- (tt:df (first *focus-gesture-point*)) (tt:df (first *focus-press*))))
           (dy (- (tt:df (second *focus-gesture-point*)) (tt:df (second *focus-press*))))
           (d (sqrt (+ (* dx dx) (* dy dy)))))
      (when (> d *focus-deadzone*) (list (/ dx d) (/ dy d))))))

(defun pick-directional-window (anchor-x anchor-y dir-x dir-y candidates)
  "Spatial-nav score. CANDIDATES is a list of (window . (cx . cy)) in screen
   coordinates. Returns the window whose direction from the anchor is closest
   to (DIR-X,DIR-Y) within *FOCUS-CONE*, or NIL."
  (let ((best nil) (best-angle nil) (best-dist nil))
    (dolist (entry candidates best)
      (destructuring-bind (window . centre) entry
        (let* ((dx (- (car centre) anchor-x)) (dy (- (cadr centre) anchor-y))
               (dist (sqrt (+ (* dx dx) (* dy dy)))))
          (when (> dist 1.0d0)
            (let* ((dot (/ (+ (* dx dir-x) (* dy dir-y)) dist))
                   (angle (acos (clamp dot -1.0d0 1.0d0))))
              (when (<= angle *focus-cone*)
                (when (or (null best-angle) (< angle best-angle)
                          (and (<= (abs (- angle best-angle)) 1.0d-6)
                               (< dist best-dist)))
                  (setf best window best-angle angle best-dist dist))))))))
    best))

(defun focus-candidates (world)
  (mapcar (lambda (w) (cons w (multiple-value-list (window-centre-screen world w))))
          (focus-windows world)))

(defun focus-begin (world)
  "Open a focus gesture: fix the anchor, halo every candidate."
  (setf (world-focus-anchor world)
        (multiple-value-list (focus-anchor-screen world))
        (world-focus-committed world) (world-selected world)
        *focus-press* nil *focus-gesture-point* nil
        *focus-preview* (world-selected world) *focus-walk-dir* nil
        ;; Restart the walk cadence: the clock accumulates across the whole
        ;; session, so without this a stale value can make the first walk step
        ;; fire on the first tick instead of a full interval after entry.
        *focus-walk-elapsed* 0.0d0)
  (dolist (window (focus-windows world))
    (unless (eq window (world-selected world))
      (show-ghost-halo-for window)))
  (update-focus-preview world))

(defun update-focus-preview (world)
  "Recompute the previewed window from the flick direction, and move the
   bright glow onto it. The direction is measured from the finger's own press
   point (independent of the anchor), and is intersected with a cone from the
   anchor — so the pick is both directional AND spatially sensible."
  (let ((dir (focus-flick-direction)))
    (setf *focus-walk-dir* dir)
    (if (null dir)
        (setf *focus-preview* (world-focus-committed world))
        (progn
          (setf *focus-preview*
                (or (pick-directional-window (first (world-focus-anchor world))
                                             (second (world-focus-anchor world))
                                             (first dir) (second dir) (focus-candidates world))
                    (world-focus-committed world))))))
  (highlight-focus-preview world))

(defun highlight-focus-preview (world)
  "Make the previewed window's halo bright and the others dim."
  (let ((committed (world-focus-committed world)))
    (dolist (window (focus-windows world))
      (let ((ghost (ghost-halo-for window)))
        (cond ((eq window committed) nil)   ; committed keeps the real halo
              ((and ghost (eq window *focus-preview*)) (set-halo-dim ghost nil))
              (ghost (set-halo-dim ghost t)))))))

(defun focus-end (world &key commit)
  "Close a focus gesture. COMMIT keeps the previewed window; otherwise the
   flick was a dot and the previous focus stays exactly as it was — a dot
   means 'keep the current focus', never 'clear it'."
  (let ((preview *focus-preview*) (committed (world-focus-committed world)))
    (when (and commit preview (not (eq preview committed)))
      (focus-morph world preview))
    (dismiss-ghost-halos)
    (setf (world-focus-anchor world) nil (world-focus-committed world) nil
          *focus-press* nil *focus-gesture-point* nil *focus-preview* nil
          *focus-walk-dir* nil)))

(defun walk-focus (world dir-x dir-y)
  "Advance focus one step in DIR, ease the camera to the new window. The
   window being left regains its ghost halo; the new one glows."
  (let* ((selected (world-selected world))
         (anchor (multiple-value-list
                  (if (and selected (member selected (focus-windows world)))
                      (window-centre-screen world selected)
                      (focus-anchor-screen world))))
         (next (pick-directional-window (first anchor) (second anchor)
                                        dir-x dir-y (focus-candidates world))))
    (when (and next (not (eq next selected)))
      (when (and selected (not (eq selected (world-focus-committed world))))
        (show-ghost-halo-for selected))
      (drop-ghost-halo next)
      (focus-morph world next)
      (setf (world-focus-anchor world) (multiple-value-list (window-centre-screen world next))
            (world-focus-committed world) next
            *focus-preview* next)
      (highlight-focus-preview world)
      (center-camera-on world next)
      t)))

(defun summarize-world (world)
  (setf (tt:layout-mirror (tt:device-zone-layout (world-device world))) (world-mirror-edges world))
  (let ((summary (tt:summarize (world-device world) (world-session world))))
    (setf (tt:summary-owner summary) world)
    (when (world-modifier-held world)
      (incf (tt:n-modifier summary) 2)
      (push '(:button . :alt) (tt:modifiers summary)))
    summary))

(defun enter-shell-mode (summary name)
  (let ((world (tt:summary-owner summary)))
    (when (and (member name '(:movement :macro))
               (not (member (world-gesture-mode world) '(:movement :macro))))
      (stop-camera-momentum world))
    (setf (world-gesture-mode world) name
          (world-move-centroid world) nil (world-pinch-last-dist world) nil)))
(defun update-focus (world)
  "Focus-mode per-tick: track the flicking finger and refresh the preview.
   Returns the current flick direction (or nil inside the deadzone)."
  (let ((finger (first (tt:canvas-fingers (summarize-world world)))))
    (when finger
      (let ((point (list (second finger) (third finger))))
        (setf *focus-gesture-point* point)
        (unless *focus-press* (setf *focus-press* point)))))
  (update-focus-preview world)
  *focus-walk-dir*)

(defun live-focus (summary)
  "Focus-mode per-tick hook: preview, or walk when the modifier hand is in
   the system corner. A walk moves each window to a new screen position, so
   the next tick's preview re-reads fresh centres."
  (let ((world (tt:summary-owner summary)))
    (unless (world-focus-anchor world) (focus-begin world))
    (let ((dir (update-focus world)))
      (when (and dir (member :corner-system (tt:modifier-zones summary))
                 (>= *focus-walk-elapsed* *focus-walk-interval*))
        (setf *focus-walk-elapsed* 0.0d0)
        (walk-focus world (first dir) (second dir))))))
(defun live-camera (summary &key pan zoom (gain 1))
  "Live camera control. PAN follows the finger centroid; ZOOM follows the
   finger spread. Movement mode pans only; Macro mode adds zoom."
  (let* ((world (tt:summary-owner summary)) (fingers (tt:canvas-fingers summary))
         (points (mapcar #'cdr fingers)))
    (multiple-value-bind (x y) (tt:centroid-xy points)
      (let ((previous (world-move-centroid world))
            (spread (sqrt (/ (loop for (px py) in points sum (+ (expt (- px x) 2) (expt (- py y) 2)))
                             (max 1 (length points))))))
        (when pan
          (if previous
              (let ((dx (* gain (- x (first previous))))
                    (dy (* gain (- y (second previous)))))
                (unless (and (zerop dx) (zerop dy))
                  (record-pan-sample world *camera-input-time*
                                     (/ (- dx) (camera-zoom world))
                                     (/ (- dy) (camera-zoom world))))
                (camera-pan world dx dy))
              (record-pan-sample world *camera-input-time* 0.0d0 0.0d0)))
        (when (and zoom (world-pinch-last-dist world) (> (world-pinch-last-dist world) 0) (> spread 0))
          (camera-zoom-to world (expt (/ spread (world-pinch-last-dist world)) gain) x y))
        (setf (world-move-centroid world) (list x y) (world-pinch-last-dist world) spread)))))

(tt:defmode normal-mode :priority 0
  :enter (enter-shell-mode tt:*current-summary* :normal))
(tt:defmode canvas-mode :priority 10
  :active (>= (tt:n-modifier tt:*current-summary*) 2)
  :enter (enter-shell-mode tt:*current-summary* :canvas))
(tt:defmode focus-mode :priority 20
  :active (and (>= (tt:n-modifier tt:*current-summary*) 2) (= (tt:n-canvas tt:*current-summary*) 1))
  :enter (progn (enter-shell-mode tt:*current-summary* :focus)
                (focus-begin (tt:summary-owner tt:*current-summary*)))
  :exit (focus-end (tt:summary-owner tt:*current-summary*) :commit nil)
  :live (live-focus tt:*current-summary*))
(tt:defmode movement-mode :priority 20
  :active (and (>= (tt:n-modifier tt:*current-summary*) 2) (= (tt:n-canvas tt:*current-summary*) 2))
  :enter (enter-shell-mode tt:*current-summary* :movement)
  :live (live-camera tt:*current-summary* :pan t :zoom nil))
(tt:defmode macro-mode :priority 20
  :active (and (>= (tt:n-modifier tt:*current-summary*) 2) (>= (tt:n-canvas tt:*current-summary*) 3))
  :enter (enter-shell-mode tt:*current-summary* :macro)
  :live (live-camera tt:*current-summary* :pan t :zoom t :gain 2))
(tt:defmode system-corner-mode :priority 30
  :active (and (= (tt:n-modifier tt:*current-summary*) 1) (zerop (tt:n-canvas tt:*current-summary*))
               (member :corner-system (tt:modifier-zones tt:*current-summary*)))
  :enter (enter-shell-mode tt:*current-summary* :corner-system))
(tt:defmode object-corner-mode :priority 30
  :active (and (= (tt:n-modifier tt:*current-summary*) 1) (zerop (tt:n-canvas tt:*current-summary*))
               (member :corner-object (tt:modifier-zones tt:*current-summary*)))
  :enter (enter-shell-mode tt:*current-summary* :corner-object))
(setf *shell-modes* (remove-if-not (lambda (m) (member (tt:mode-name m)
  '(normal-mode canvas-mode focus-mode movement-mode macro-mode system-corner-mode object-corner-mode))) tt:*modes*))

(defun update-world-input (world &optional timestamp)
  ;; Only input events supply timestamps. Device time and rendering time can
  ;; have different origins; idle rendering must not age device samples.
  (let* ((*camera-input-time* timestamp)
         (summary (summarize-world world)) (previous (world-previous-summary world))
         (old-mode (world-gesture-mode world))
         (tt:*modes* (world-modes world)) (tt:*current-mode* (world-mode world)))
    ;; Resolve the directional preview before changing modes. Also supports
    ;; lifting the edge modifiers while the primary hand remains down (the cat
    ;; transition): that commits the current flick.
    (when (and (eq old-mode :focus) previous
               (or (< (tt:n-modifier summary) 2)
                   (set-difference (mapcar #'first (tt:canvas-fingers previous))
                                   (mapcar #'first (tt:canvas-fingers summary)))))
      (focus-end world :commit t))
    (tt:update-modes summary)
    (setf (world-mode world) tt:*current-mode*)
    (tt:run-mode-live summary)
    (when (and previous (plusp (tt:n-canvas previous))
               (zerop (tt:n-canvas summary)) (world-pan-samples world))
      (launch-camera-momentum world timestamp))
    ;; Once a capture participates in navigation, its release belongs to the
    ;; shell even if the modifier hand lifts first. Zones themselves stay live.
    (unless (member (world-input-mode world) '(:canvas :focus :movement :macro))
      (unless (eq (world-gesture-mode world) :normal)
        (setf (world-input-mode world) (world-gesture-mode world))))
    (setf (world-previous-summary world) summary)
    (when *halo-active* (position-halo *halo-active*))))

(defmethod tt:handle-down :before ((session morphic-input-session) finger x y ts)
  (declare (ignore finger x y ts))
  (stop-camera-momentum (session-world session))
  (when (zerop (hash-table-count (tt:active-captures session)))
    (setf (world-input-mode (session-world session)) :normal)))
(defmethod tt:handle-down :after ((session morphic-input-session) finger x y ts)
  (declare (ignore finger x y))
  (let ((world (session-world session)))
    (setf (world-chord-silence world) 0)
    (update-world-input world ts)))
(defmethod tt:handle-move :after ((session morphic-input-session) finger x y ts)
  (declare (ignore finger x y))
  (update-world-input (session-world session) ts))
(defmethod tt:handle-up :around ((session morphic-input-session) finger x y ts)
  ;; Include the actual release position, even when down/up occur between ticks.
  (tt:handle-move session finger x y ts)
  (prog1 (call-next-method)
    (update-world-input (session-world session) ts)))

(defun dispatch-context (world)
  (case (world-input-mode world)
    (:corner-system :morphic-system-corner) (:corner-object :morphic-object-corner)
    (t (gesture-context (or (world-selected world) world)))))
(defun call-with-world-grammar (world context function)
  (unless (eq context (world-buffer-context world)) (setf (world-buffer world) nil))
  (let ((tt:*buffer* (world-buffer world)) (*world* world)
        (*selected* (world-selected world)) (*modulator* (world-modulator world)))
    (unwind-protect (funcall function)
      (setf (world-buffer world) tt:*buffer* (world-buffer-context world) context))))
(defun dispatch-from-gestures (world tokens mod-state)
  (setf (world-chord-silence world) 0 (world-modulator world) mod-state)
  (when (member (world-input-mode world) '(:normal :corner-system :corner-object))
    (let ((context (dispatch-context world)))
      (call-with-world-grammar world context
        (lambda () (tt:feed-gestures (remove :modifier tokens :key #'gesture-kind) context))))))
(defun flush-dispatch (world)
  (let ((context (world-buffer-context world)))
    (when context (call-with-world-grammar world context (lambda () (tt:flush-buffer context))))))

(tt:defcontext :morphic-system-corner)
(tt:defcontext :morphic-object-corner)
(tt:defrule system-listener :morphic-system-corner ((g :half-scratch :inner :circle)) (g)
  (declare (ignore g)) (open-listener (or *selected* *world*)))
(tt:defrule object-inspect :morphic-object-corner ((g :half-scratch :inner :circle)) (g)
  (declare (ignore g)) (when *selected* (inspect-morph *selected*)))

(defun cancel-world-input (world)
  (stop-camera-momentum world)
  (dismiss-ghost-halos)
  (clrhash (tt:active-captures (world-session world)))
  (setf (tt:pending-strokes (world-session world)) nil
        (world-modifier-held world) nil (world-input-mode world) :normal
        (world-previous-summary world) nil (world-buffer world) nil
        (world-focus-anchor world) nil (world-focus-committed world) nil
        *focus-press* nil *focus-gesture-point* nil *focus-preview* nil
        *focus-walk-dir* nil)
  (tt:unschedule-emit (world-session world))
  (update-world-input world))
(defun resize-world (world width height)
  (setf (rect-w (bounds world)) width (rect-h (bounds world)) height
        (tt:session-width (world-session world)) width (tt:session-height (world-session world)) height)
  (when (world-touchpad world)
    (setf (tt::touchpad-window-w (world-touchpad world)) width
          (tt::touchpad-window-h (world-touchpad world)) height)))

(define-handler (world-morph tick) (dt)
  (map-morphs-including-self (lambda (m) (step-morph m dt)) world-morph)
  (when (world-touchpad world-morph) (tt:pump-touchpad (world-touchpad world-morph)))
  (tt:maybe-emit (world-session world-morph) (us))
  (incf *focus-walk-elapsed* dt)
  (update-world-input world-morph)
  (incf (world-chord-silence world-morph) dt)
  (when (and (world-buffer world-morph) (> (world-chord-silence world-morph) (world-chord-timeout world-morph)))
    (flush-dispatch world-morph)))
(defun mouse->session (world pos function)
  (funcall function (world-session world) :mouse (tt:df (vx pos))
                   (tt:df (- (rect-h (bounds world)) (vy pos))) (us)))
(define-handler (world-morph mouse-press) (pos) (mouse->session world-morph pos #'tt:handle-down))
(define-handler (world-morph mouse-move) (pos) (mouse->session world-morph pos #'tt:handle-move))
(define-handler (world-morph mouse-release) (pos) (mouse->session world-morph pos #'tt:handle-up))
(define-handler (world-morph mouse-scroll) (pos delta)
  (let ((x (vx pos)) (y (- (rect-h (bounds world-morph)) (vy pos))))
    (if (world-modifier-held world-morph)
        (camera-zoom-to world-morph (if (> (vy delta) 0) 1.1 0.9) x y)
        (when (world-selected world-morph)
          (handle (world-selected world-morph) (make-instance 'scroll-event :position (vec x y) :delta delta))))))
(define-handler (world-morph key-press) (key modifiers)
  (let ((*world* world-morph) (*selected* (world-selected world-morph)))
    (case key
      ((:left-alt :right-alt :alt-left :alt-right)
       (setf (world-modifier-held world-morph) t) (update-world-input world-morph))
      (:escape (trial:quit trial:*context*))
      (:q (when (member :control modifiers) (trial:quit trial:*context*)))
      (:f1 (open-listener (or *selected* *world*)))
      (:f2 (when *selected* (inspect-morph *selected*)))
      (:f3 (when *selected* (browse-methods *selected*)))
      (t (when *selected* (handle *selected* (make-instance 'keyboard-event :key key :modifiers modifiers)))))))
(define-handler (world-morph key-release) (key)
  (when (member key '(:left-alt :right-alt :alt-left :alt-right))
    (setf (world-modifier-held world-morph) nil) (update-world-input world-morph)))
(define-handler (world-morph text-entered) ((string trial:text))
  (let ((*world* world-morph) (*selected* (world-selected world-morph)))
    (when *selected* (handle *selected* (make-instance 'text-input-event :string string)))))
(define-handler (world-morph lose-focus) () (cancel-world-input world-morph))
(define-handler (world-morph resize) (width height) (resize-world world-morph width height))
