(in-package #:touchtoy-morphic)

;;; ============================================================
;;; The world — the root morph + the Trial scene host + the input
;;; bridge + the gesture FSM (DESIGN §3).
;;;
;;; WORLD-MORPH is a GL-BACKGROUND-MORPH (backdrop). It owns a
;;; touchtoy INPUT-SESSION and runs the gesture finite state machine
;;; every frame from active-captures.
;;;
;;; Coordinate convention: the capture engine and morph bounds are
;;; both +Y DOWN, top-left origin. Trial's mouse positions are +Y UP,
;;; so we flip on the way into the session; dispatch happens in morph
;;; (y-down) space, matching BOUNDS.
;;;
;;; Runtime globals for the listener/REPL:
;;;   *WORLD*     — the active world-morph
;;;   *SELECTED*  — the morph currently wrapped by a halo (or nil)
;;; ============================================================

(declaim (inline df us))
(defun df (x) (coerce x 'double-float))
(defun us () (floor (* 1000000 (/ (get-internal-real-time)
                                  internal-time-units-per-second))))

;;; --- Edge/corner zone detection -------------------------------

(defparameter *edge-width-ratio* 0.12
  "Fraction of screen width used for the left-edge modifier band.")

(defun compute-edge-zone (x y w h &key (mirror nil))
  "Classify screen position (X,Y) within a (W,H) frame into an edge zone.
   Returns :corner-nw, :corner-sw, :edge, :corner-ne, :corner-se, or
   :canvas.  Lefty MIRROR flips to the right edge."
  (let ((left-edge (< x (* (if mirror (- 1 *edge-width-ratio*) *edge-width-ratio*) w)))
        (right-edge (> x (* (if mirror *edge-width-ratio* (- 1 *edge-width-ratio*)) w)))
        (top-third (< y (* 1/3 h)))
        (bot-third (> y (* 2/3 h))))
    (cond
      ((and left-edge top-third) :corner-nw)
      ((and left-edge bot-third) :corner-sw)
      (left-edge :edge)
      ((and right-edge top-third) :corner-ne)
      ((and right-edge bot-third) :corner-se)
      (right-edge :edge)
      (t :canvas))))

;;; --- FSM state keywords ---------------------------------------

(defun fsm-states ()
  '(:normal :canvas :focus :movement :macro :corner-system :corner-object))

;;; --- World class ----------------------------------------------

(define-shader-entity world-morph (gl-background-morph trial:listener)
  ((session           :accessor world-session :initform nil)
   (touchpad          :accessor world-touchpad :initform nil)
   (last-pointer      :accessor world-last-pointer :initform (vec 0 0))
   ;; gesture FSM
   (gesture-mode      :accessor world-gesture-mode :initform :normal)
   (prev-gesture-mode :accessor world-prev-gesture-mode :initform nil)
   (hovered-morph     :accessor world-hovered-morph :initform nil)
   (focus-cursor-x    :accessor world-focus-cursor-x :initform 0.0d0)
   (focus-cursor-y    :accessor world-focus-cursor-y :initform 0.0d0)
   ;; previous frame's finger ids for lift detection
   (prev-edge-ids     :accessor world-prev-edge-ids :initform nil)
   (prev-canvas-ids   :accessor world-prev-canvas-ids :initform nil)
   ;; keyboard modifier state (Alt key → synthetic edge finger)
   (modifier-held     :accessor world-modifier-held :initform nil)
   ;; lefty mirror
   (mirror-edges      :accessor world-mirror-edges :initform nil)
   ;; chord-silence timeout (jester2 witch pattern)
   (chord-silence     :accessor world-chord-silence :initform 0.0)
   (chord-timeout     :accessor world-chord-timeout :initform 0.5)
   ;; camera on the plane
   (camera-x          :initform 0.0d0 :accessor camera-x)
   (camera-y          :initform 0.0d0 :accessor camera-y)
   (camera-zoom       :initform 1.0d0 :accessor camera-zoom)
   ;; live pinch/move tracking
   (pinch-last-dist   :accessor world-pinch-last-dist :initform nil)
   (move-centroid     :accessor world-move-centroid :initform nil)
   (zoom-center-uv    :accessor world-zoom-center-uv :initform nil))
  (:default-initargs :bounds (make-rect 0 0 960 600)
                     :fill (vec 0.0 0.0 0.0 0.0))
  (:documentation "Root morph of a morphic world. Hosts the gesture FSM,
  bridges touchtoy capture engine into the rule engine, and controls the
  camera on the plane."))

;; The river renders behind morphs; skip the world root's solid quad.
(defmethod render ((w world-morph) (program shader-program))
  (values))

(defmethod initialize-instance :after ((w world-morph) &key
                                       (try-touchpad t) (touchpad-grab t))
  (setf (world-session w)
        (tt:make-input-session
         :width (truncate (rect-w (bounds w)))
         :height (truncate (rect-h (bounds w)))
         :on-resolve (lambda (tokens mod-state)
                       (dispatch-from-gestures w tokens mod-state))))
  (when try-touchpad
    (let ((path (tt:find-touchpad)))
      (when path
        (handler-case
            (setf (world-touchpad w)
                  (tt:make-touchpad-source path (world-session w)
                                           (truncate (rect-w (bounds w)))
                                           (truncate (rect-h (bounds w)))
                                           :grab touchpad-grab))
          (error (c)
            (v:info :morphic "touchpad ~a open failed (~a); mouse fallback" path c))))))
  (install-corner-rules w))

(defmethod trial:finalize :before ((w world-morph))
  (when (world-touchpad w)
    (ignore-errors (tt:close-touchpad (world-touchpad w)))))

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

;;; --- FSM helpers ----------------------------------------------

(defun classify-fingers (world)
  "Read active-captures, classify each finger into edge vs canvas.
   Returns (EDGE-FINGERS CANVAS-FINGERS) where each entry is
   (FINGER-ID ZONE (X Y) STROKE)."
  (let ((mirror (world-mirror-edges world))
        (w (rect-w (bounds world)))
        (h (rect-h (bounds world)))
        edge canvas)
    (maphash
     (lambda (id stroke)
       (let* ((pt (first (tt:stroke-points stroke)))
              (x (if pt (point-x pt) 0.0d0))
              (y (if pt (point-y pt) 0.0d0))
              (zone (compute-edge-zone x y w h :mirror mirror)))
         (if (eql zone :canvas)
             (push (list id zone x y stroke) canvas)
             (push (list id zone x y stroke) edge))))
     (tt:active-captures (world-session world)))
    ;; synthetic edge entry from keyboard modifier (Alt counts as 2
    ;; edge fingers, entering Canvas mode, matching DESIGN §3).
    (when (world-modifier-held world)
      (push (list :modifier :edge 0.0d0 0.0d0 nil) edge)
      (push (list :modifier :edge 0.0d0 0.0d0 nil) edge))
    (values edge canvas)))

(defun collect-finger-ids (world)
  "Returns (EDGE-IDS CANVAS-IDS) with keyboard modifier included."
  (let ((mirror (world-mirror-edges world))
        (w (rect-w (bounds world)))
        (h (rect-h (bounds world)))
        edge canvas)
    (maphash
     (lambda (id stroke)
       (let* ((pt (first (tt:stroke-points stroke)))
              (x (if pt (point-x pt) 0.0d0))
              (y (if pt (point-y pt) 0.0d0))
              (zone (compute-edge-zone x y w h :mirror mirror)))
         (if (eql zone :canvas) (push id canvas) (push id edge))))
     (tt:active-captures (world-session world)))
    (when (world-modifier-held world)
      (push :modifier edge) (push :modifier edge))
    (values edge canvas)))

(defun fsm-state-for (n-edge n-canvas edge-fingers)
  "Compute the FSM state from finger counts and edge zones."
  (cond
    ;; Corner zones take priority (within the edge band)
    ((and (= n-edge 1) (= n-canvas 0)
          (member :corner-sw (mapcar #'second edge-fingers)))
     :corner-system)
    ((and (= n-edge 1) (= n-canvas 0)
          (member :corner-nw (mapcar #'second edge-fingers)))
     :corner-object)
    ;; Two edge fingers → canvas-derived mode
    ((>= n-edge 2)
     (cond
       ((>= n-canvas 3) :macro)
       ((= n-canvas 2)  :movement)
       ((= n-canvas 1)  :focus)
       (t                :canvas)))
    ;; No edge fingers → normal
    ((= n-edge 0)
     :normal)
    ;; Single edge finger elsewhere (not corner) → treat as normal
    (t :normal)))

(defun transition-state (world new-state old-state)
  "Execute entry/exit actions for state transitions."
  (setf (world-prev-gesture-mode world) old-state)
  (setf (world-gesture-mode world) new-state)
  (v:info :morphic "FSM: ~a → ~a" old-state new-state)
  (case new-state
    (:normal
     ;; clear focus cursor and hover
     (setf (world-hovered-morph world) nil
           (world-focus-cursor-x world) 0.0d0
           (world-focus-cursor-y world) 0.0d0)
     ;; show/hide cursor indicator based on state
     (update-cursor world))))

(defun update-cursor (world)
  "Visual feedback for the current FSM state (stub: log only)."
  (v:info :morphic "cursor mode: ~a" (world-gesture-mode world)))

;;; --- Live camera control --------------------------------------

(defun camera-pan (world dx dy)
  (let ((z (max (camera-zoom world) 0.001d0)))
    (decf (camera-x world) (/ (df dx) z))
    (decf (camera-y world) (/ (df dy) z))
    (mark-dirty world)))

(defun camera-zoom-to (world factor &optional center-x center-y)
  "Zoom the camera by FACTOR.  If CENTER-X/Y are given (screen coords),
   zoom around that point so it stays fixed on screen."
  (let* ((old-z (camera-zoom world))
         (new-z (clamp (* old-z factor) 0.1d0 10.0d0)))
    (when center-x
      (let ((wx (/ (df center-x) old-z))
            (wy (/ (df center-y) old-z)))
        (setf (camera-x world) (+ (camera-x world) wx (- (/ (df center-x) new-z)))
              (camera-y world) (+ (camera-y world) wy (- (/ (df center-y) new-z))))))
    (setf (camera-zoom world) new-z)
    (mark-dirty world)))

(defun centroid-of (canvas-fingers)
  "Compute centroid (cx cy) of canvas finger positions."
  (when canvas-fingers
    (let ((n (length canvas-fingers)))
      (values (/ (loop for f in canvas-fingers sum (third f)) n)
              (/ (loop for f in canvas-fingers sum (fourth f)) n)))))

;;; --- Trial event handlers -------------------------------------

(define-handler (world-morph tick) (dt)
  ;; Pump touchpad each frame (touchpad is primary input).
  (when (world-touchpad world-morph)
    (ignore-errors (tt:pump-touchpad (world-touchpad world-morph))))
  ;; Resolve any grace-timed group.
  (tt:maybe-emit (world-session world-morph) (us))
  ;; Chord-silence timeout: flush partial gesture sequences.
  (incf (world-chord-silence world-morph) dt)
  (when (and tt:*buffer* (> (world-chord-silence world-morph)
                             (world-chord-timeout world-morph)))
    (flush-dispatch world-morph)
    (setf (world-chord-silence world-morph) 0.0))

  ;; --- Detect finger lifts (release-aim in Focus mode) ---
  (multiple-value-bind (cur-edge cur-canvas) (collect-finger-ids world-morph)
    (let ((old-mode (world-gesture-mode world-morph)))
      (when (and (eq old-mode :focus)
                 (world-prev-canvas-ids world-morph))
        ;; Check if any canvas finger lifted
        (let ((lifted (set-difference (world-prev-canvas-ids world-morph)
                                      cur-canvas)))
          (when lifted
            (handle-focus-selection world-morph nil)
            ;; Stay in canvas-derived mode, but don't overwrite state
            ;; (the FSM below will recompute from captures)
            )))
      (setf (world-prev-edge-ids world-morph) cur-edge
            (world-prev-canvas-ids world-morph) cur-canvas)))

  ;; --- FSM logic from active captures ---
  (multiple-value-bind (edge-fingers canvas-fingers)
      (classify-fingers world-morph)
    (let* ((n-edge (length edge-fingers))
           (n-canvas (length canvas-fingers))
           (old-state (world-gesture-mode world-morph))
           (new-state (fsm-state-for n-edge n-canvas edge-fingers)))
      ;; Transition if state changed
      (unless (eq new-state old-state)
        (transition-state world-morph new-state old-state))

      ;; --- Live actions per state ---
      (case new-state
        (:normal
         ;; Reset pinch/move tracking when leaving canvas-derived mode
         (setf (world-pinch-last-dist world-morph) nil
               (world-move-centroid world-morph) nil
               (world-zoom-center-uv world-morph) nil))

        (:focus
         (when (= n-canvas 1)
           (let ((f (first canvas-fingers)))
             (setf (world-focus-cursor-x world-morph) (third f)
                   (world-focus-cursor-y world-morph) (fourth f))
             ;; update hover for visual feedback
             (multiple-value-bind (wx wy)
                 (screen->world world-morph (third f) (fourth f))
               (setf (world-hovered-morph world-morph)
                     (or (frontmost-at world-morph wx wy)
                         world-morph))))))

        (:movement
         ;; 2 canvas fingers → live camera pan from centroid delta
         (let ((centroid (multiple-value-list (centroid-of canvas-fingers))))
           (when (= n-canvas 2)
             (let* ((prev (world-move-centroid world-morph))
                    (cx (first centroid))
                    (cy (second centroid)))
               (when prev
                 (camera-pan world-morph (- cx (first prev)) (- cy (second prev))))
               (setf (world-move-centroid world-morph) (list cx cy)))
             (setf (world-pinch-last-dist world-morph) nil))))

        (:macro
         ;; 3 canvas fingers → pan + zoom
         (when (= n-canvas 3)
           (let* ((centroid (multiple-value-list (centroid-of canvas-fingers)))
                  (cx (first centroid))
                  (cy (second centroid)))
             ;; Pan from centroid delta
             (let ((prev (world-move-centroid world-morph)))
               (when prev
                 (camera-pan world-morph (- cx (first prev)) (- cy (second prev)))))
             (setf (world-move-centroid world-morph) (list cx cy))
             ;; distance-based zoom (bounding box diagonal of all fingers)
             (let* ((xs (mapcar (lambda (f) (third f)) canvas-fingers))
                    (ys (mapcar (lambda (f) (fourth f)) canvas-fingers))
                    (minx (reduce #'min xs))
                    (maxx (reduce #'max xs))
                    (miny (reduce #'min ys))
                    (maxy (reduce #'max ys))
                    (d (sqrt (+ (* (- maxx minx) (- maxx minx))
                                (* (- maxy miny) (- maxy miny))))))
               (when (and (world-pinch-last-dist world-morph)
                          (> (world-pinch-last-dist world-morph) 0) (> d 0))
                 (let ((ratio (/ d (world-pinch-last-dist world-morph))))
                   (camera-zoom-to world-morph ratio cx cy)))
               (setf (world-pinch-last-dist world-morph) d)
               ;; store zoom center for the river shader
               (let ((w (rect-w (bounds world-morph)))
                     (h (rect-h (bounds world-morph))))
                 (setf (world-zoom-center-uv world-morph)
                       (list (float (/ cx w) 0f0)
                             (float (/ cy h) 0f0)))))))))

        ;; Canvas mode: reset tracking, no live action
        (:canvas
         (setf (world-pinch-last-dist world-morph) nil
               (world-move-centroid world-morph) nil))

        ;; Corner modes: no live canvas action
        (:corner-system :corner-object
         (setf (world-pinch-last-dist world-morph) nil
               (world-move-centroid world-morph) nil
                (world-zoom-center-uv world-morph) nil)))))

;;; --- Mouse fallback handlers ----------------------------------
;;; Mouse feeds the capture session as finger :mouse.
;;; With Alt held, the keyboard modifier synth triggers Canvas mode.

(define-handler (world-morph mouse-press) (pos)
  (setf (world-chord-silence world-morph) 0.0)
  (let ((x (df (vx pos)))
        (y (df (- (rect-h (bounds world-morph)) (vy pos)))))
    (mouse->session world-morph pos #'tt:handle-down)))

(define-handler (world-morph mouse-release) (pos)
  (setf (world-chord-silence world-morph) 0.0)
  (mouse->session world-morph pos #'tt:handle-up))

(define-handler (world-morph mouse-move) (pos)
  (mouse->session world-morph pos #'tt:handle-move))

(define-handler (world-morph mouse-scroll) (pos delta)
  (let ((x (df (vx pos)))
        (y (df (- (rect-h (bounds world-morph)) (vy pos)))))
    (camera-zoom-to world-morph (if (> (vy delta) 0) 1.1 0.9) x y)))

;;; --- Keyboard fallback for modifier state ---------------------

(define-handler (world-morph key-press) (key)
  (when (eql key :alt-left)
    (setf (world-modifier-held world-morph) t)))

(define-handler (world-morph key-release) (key)
  (when (eql key :alt-left)
    (setf (world-modifier-held world-morph) nil)))

(defun mouse->session (world pos session-fn)
  "Feed a Trial mouse position (y-up) into the capture session as the
  :MOUSE fallback finger (y-down, matching morph bounds)."
  (let ((x (df (vx pos)))
        (y (df (- (rect-h (bounds world)) (vy pos)))))
    (setf (world-last-pointer world) (vec x y))
    (funcall session-fn (world-session world) :mouse x y (us))))

;;; --- Coordinate conversion ------------------------------------

(defun screen->world (world sx sy)
  "Convert screen coordinates (y-down, top-left) to world-plane
   coordinates accounting for camera pan and zoom."
  (let* ((zoom (max (camera-zoom world) 0.001d0))
         (wx (+ (/ (df sx) zoom) (camera-x world)))
         (wy (+ (/ (df sy) zoom) (camera-y world))))
    (values wx wy)))

(defun world->screen (world wx wy)
  (let* ((zoom (camera-zoom world))
         (sx (* (- (df wx) (camera-x world)) zoom))
         (sy (* (- (df wy) (camera-y world)) zoom)))
    (values sx sy)))

;;; --- Gesture dispatch (the resolve callback) ------------------
;;;
;;; Called on gesture resolution (finger lift).  Routes gestures
;;; according to the current FSM state:
;;;   :normal            → feed rule engine (app's language)
;;;   :corner-system     → feed rule engine (shell world commands)
;;;   :corner-object     → feed rule engine (shell object commands)
;;;   :focus             → handle selection, do NOT feed rule engine
;;;   :movement / :macro → state transition only, sigils are consumed
;;;   :canvas            → edge fingers lifted, no-op
;;;
;;; Productions (defrule) in the :morphic context handle the shell
;;; commands; the app registers its own context.

(defvar *modulator* nil
  "Concurrent left-hand modulator state from the last resolve.")
(defvar *pending-modulator* nil)

(defun dispatch-from-gestures (world tokens mod-state)
  (setf *pending-modulator* mod-state)
  (setf (world-chord-silence world) 0.0)
  (let* ((*modulator* mod-state)
         (mode (world-gesture-mode world))
         (non-mods (remove-if (lambda (tok) (eq (gesture-kind tok) :modifier))
                              tokens)))
    (case mode
      (:normal
       ;; App's vocabulary: feed rule engine, no shell interception.
       (feed-sigils world non-mods))

      (:corner-system
       ;; Shell world commands: feed rule engine with zone context.
       ;; Productions match on zone + gesture kind.
       (feed-sigils world non-mods))

      (:corner-object
       ;; Shell object commands: feed rule engine.
       (feed-sigils world non-mods))

      (:focus
       ;; The canvas finger lifted → release-aim selection.
       (handle-focus-selection world non-mods)
       ;; Transition to :canvas (edge fingers may still be held).
       (setf (world-gesture-mode world) :canvas)
       ;; Do NOT feed these sigils to the rule engine — they were
       ;; shell aiming gestures, not app sigils.
       (setf (world-move-centroid world) nil))

      (:movement
       ;; Canvas finger(s) lifted while in movement mode.
       ;; The live tracking already handled camera control.
       ;; Transition to :canvas.
       (setf (world-gesture-mode world) :canvas)
       (setf (world-move-centroid world) nil
             (world-pinch-last-dist world) nil))

      (:macro
       (setf (world-gesture-mode world) :canvas)
       (setf (world-move-centroid world) nil
             (world-pinch-last-dist world) nil))

      (:canvas
       ;; Edge fingers lifted, no canvas fingers active.
       ;; Transition to :normal handled by next tick.
       ))))

(defun feed-sigils (world sigils)
  "Feed resolved gesture sigils into the rule engine under :morphic."
  (declare (ignore world))
  (when sigils
    (tt:set-context :morphic)
    (dolist (g sigils)
      (tt:feed-gesture g :morphic))))

(defun flush-dispatch (world)
  "Flush the gesture buffer on chord timeout."
  (declare (ignore world))
  (let ((*modulator* *pending-modulator*))
    (tt:set-context :morphic)
    (tt:flush-buffer :morphic)))

;;; --- Focus selection ------------------------------------------

(defun handle-focus-selection (world tokens)
  "Release-aim: select the morph under the tracked focus cursor.
   Uses the focus cursor position tracked by the FSM tick handler.
   If tokens contain a dot or line, use its position instead."
  (let* ((pos (or (gesture-position (first tokens))
                  (list (world-focus-cursor-x world)
                        (world-focus-cursor-y world))))
         (sx (first pos))
         (sy (second pos)))
    (multiple-value-bind (wx wy) (screen->world world sx sy)
      (let ((target (frontmost-at world wx wy)))
        (cond
          ((null target)
           (dismiss-halo)
           (setf *selected* nil))
          (t
           (setf *selected* target)
           (show-halo-for target)
           (v:info :morphic "focus selected: ~a" target)))))))

(defun gesture-position (g)
  "Extract position from a resolved gesture, if available."
  (when g
    (let ((pts (gesture-points g)))
      (when pts
        (list (point-x (first pts)) (point-y (first pts)))))))

;;; --- Corner shell productions (defrule) ------------------------

(defun install-corner-rules (world)
  "Register shell productions for corner gestures under :morphic."
  (declare (ignore world))

  ;; System corner (SW): circle half-scratch → listener/dismiss
  (tt:defrule system-listener :morphic
      ((g :half-scratch :zone :sw :inner :circle)) (g)
    (declare (ignore g))
    (v:info :morphic "system corner: toggle listener")
    ;; TODO: open/focus the listener morph
    )

  ;; Object corner (NW): circle half-scratch → inspect focused morph
  (tt:defrule object-inspect :morphic
      ((g :half-scratch :zone :nw :inner :circle)) (g)
    (declare (ignore g))
    (when *selected*
      (v:info :morphic "inspect ~a" *selected*)
      (inspect-morph *selected*))))

;;; --- Old direct-manipulation helpers (removed) ----------------
;;;
;;; The old on-dot, on-line, on-zoom, halo-active-p are withdrawn.
;;; Selection is via release-aim (Focus state). Morph movement is
;;; the app's responsibility via defrule productions.
;;; Camera control is live via FSM Movement/Macro states.
