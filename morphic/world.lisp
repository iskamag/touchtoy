(in-package #:touchtoy-morphic)

;;; ============================================================
;;; The world — the root morph + the Trial scene host + the input
;;; bridge from the touchtoy gesture capture engine.
;;;
;;; WORLD-MORPH is a GL-BACKGROUND-MORPH (backdrop). It owns a touchtoy
;;; INPUT-SESSION configured with an ON-RESOLVE callback that turns resolved
;;; gesture tokens into morphic pointer events (a purely gesture-based input
;;; model: dots -> taps, lines -> drags, scratches/circles -> semantic
;;; events). On each frame the controller dispatches a tick to our registered
;;; handler, which pumps the touchpad (if present); if there is none, mouse
;;; events feed the same session as the fallback finger.
;;;
;;; Coordinate convention: the capture engine and morph bounds are both
;;; +Y DOWN, top-left origin. Trial's mouse positions are +Y UP, so we
;;; flip on the way into the session; dispatch happens in morph (y-down)
;;; space, matching BOUNDS.
;;;
;;; Runtime globals for the listener/REPL:
;;;   *WORLD*     — the active world-morph
;;;   *SELECTED*  — the morph currently wrapped by a halo (or nil)
;;; ============================================================

;;; *WORLD* and *SELECTED* are defined in morph.lisp (the listener, which
;;; loads before this file, references them).

(declaim (inline df us))
(defun df (x) (coerce x 'double-float))
(defun us () (floor (* 1000000 (/ (get-internal-real-time)
                                  internal-time-units-per-second))))

(define-shader-entity world-morph (gl-background-morph)
  ((session :accessor world-session :initform nil)
   (touchpad :accessor world-touchpad :initform nil)
   (last-pointer :accessor world-last-pointer :initform (vec 0 0))
   ;; gesture->pointer state
   (pointer-down-p :accessor world-pointer-down-p :initform nil)
   (drag-target :accessor world-drag-target :initform nil))
  (:default-initargs :bounds (make-rect 0 0 960 600)
                     :fill (vec 0.12 0.12 0.16 1.0))
  (:documentation "The root morph of a morphic world. Hosts user morphs and
  bridges the touchtoy gesture capture engine into morphic pointer events.
  Purely gesture-based: the touchpad is primary, mouse is the fallback."))

(defmethod initialize-instance :after ((w world-morph) &key
                                       (try-touchpad t) (touchpad-grab t))
  ;; Wire the capture session: every resolved gesture group becomes morphic
  ;; pointer/semantic events via DISPATCH-FROM-GESTURES below.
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
            (v:info :morphic "touchpad ~a open failed (~a); mouse fallback" path c)))))))

(defmethod trial:finalize :before ((w world-morph))
  (when (world-touchpad w)
    (ignore-errors (tt:close-touchpad (world-touchpad w)))))

;;; --- Event pool repair -------------------------------------
;;;
;;; Trial's define-event generates slots with initforms that error
;;; for required initargs.  make-event-pool uses allocate-instance,
;;; so all slots of pooled instances are unbound.  When compiled
;;; FASLs get stale and the class is redefined at load time, SBCL's
;;; update-instance-for-redefined-class evaluates those initforms
;;; for every existing instance — hence "KEY required."
;;;
;;; make-event has a compiler macro that caches (gethash class
;;; +event-pools+) via load-time-value.  So replacing the pool
;;; entry in the hash table doesn't help — the GLFW backend's
;;; compiled code still holds a reference to the old pool with
;;; its broken instances.  We must fix the instances in place.

(defun warm-event-pool (class initargs)
  "Initialize every instance in CLASS's event pool with INITARGS,
  then release them back.  This binds all required slots so that
  the errorful initforms are never triggered."
  (let ((pool (gethash class trial::+event-pools+)))
    (when pool
      (let* ((instances (trial::event-pool-instances pool))
             (n (length instances)))
        (dotimes (i n)
          (let ((instance (aref instances i)))
            ;; Allocate copies via make-instance for the right layout
            (setf (aref instances i)
                  (apply #'make-instance class initargs))))
        (setf (trial::event-pool-index pool) 0)))))

(defun repair-event-pools ()
  "Re-initialise all instances in the event pools for key-press,
  key-release, and text-entered, replacing the stale allocate-instance
  slots with properly initialized ones."
  (warm-event-pool 'trial:key-press   '(:key nil :modifiers nil :repeat nil))
  (warm-event-pool 'trial:key-release '(:key nil :modifiers nil :repeat nil))
  (warm-event-pool 'trial:text-entered '(:text "" :replace nil)))

;;; --- Trial event handlers ----------------------------------
;;;
;;; Instead of using define-handler (which requires the LISTENER mixin and
;;; enters the world into Trial's event dispatch chain — causing class
;;; redefinition / event-pool issues), we register a single dispatch
;;; function with the scene controller. The controller's event :after
;;; handler calls (handle event FUN) for every registered function;
;;; Trial's handle method for functions does (funcall FUN event).
;;;
;;; The dispatch function checks event type and routes to the world.
;;; Registered via WORLD-EVENT-HANDLER-FOR / INSTALL-WORLD-HANDLER.

(defun make-world-event-handler (world)
  "Return a function that handles Trial events on behalf of WORLD.
  Tested for: tick (pump touchpad), mouse-press/move/release (feed session).
  Key events are deliberately ignored — we use gesture input only."
  (lambda (event)
    (typecase event
      (tick
       (let ((dt (slot-value event 'trial::dt)))
         (declare (ignore dt))
         ;; Pump the touchpad each frame
         (when (world-touchpad world)
           (ignore-errors (tt:pump-touchpad (world-touchpad world))))
         ;; Resolve any grace-timed group even without new events:
         (tt:maybe-emit (world-session world) (us))))
      (mouse-press
       (let* ((pos (slot-value event 'trial::pos))
              (x (df (vx pos)))
              (y (df (- (rect-h (bounds world)) (vy pos)))))
         (setf (world-last-pointer world) (vec x y))
         (tt:handle-down (world-session world) :mouse x y (us))))
      (mouse-move
       (let* ((pos (slot-value event 'trial::pos))
              (x (df (vx pos)))
              (y (df (- (rect-h (bounds world)) (vy pos)))))
         (setf (world-last-pointer world) (vec x y))
         (tt:handle-move (world-session world) :mouse x y (us))))
      (mouse-release
       (let* ((pos (slot-value event 'trial::pos))
              (x (df (vx pos)))
              (y (df (- (rect-h (bounds world)) (vy pos)))))
         (setf (world-last-pointer world) (vec x y))
         (tt:handle-up (world-session world) :mouse x y (us)))))))

(defun install-world-handler (world scene)
  "Register WORLD's event-dispatch function with the scene controller.
  The controller is entered into the scene by Trial's setup-scene :after
  for main, which runs AFTER our setup-scene.  So we also hook into
  setup-scene :after for our main class to install the handler."
  (let ((controller (trial:node :controller scene)))
    (when controller
      (push (make-world-event-handler world)
            (slot-value controller 'trial::handlers)))))



;;; --- gesture -> morphic pointer / semantic events ----------
;;;
;;; A purely gesture-based mapping. The classic direct-manipulation
;;; primitives:
;;;   :dot      a tap (down + up at one point) -> selects / activates
;;;   :line     a drag (down at from, move to to) -> moves the target
;;;   :scratch  dismiss the current halo / cancel
;;;   :circle   reset / "home" gesture
;;; A meta tap (alt held on mouse, or a :modifier in the modulator state)
;;; opens a halo on the morph under the pointer instead of activating it.

(defun meta-p (mod-state)
  "Is this a meta (halo-invoking) gesture? Cut 1: any held modulator finger."
  (and mod-state (plusp (getf mod-state :finger-count 0))))

(defun dispatch-from-gestures (world tokens mod-state)
  "Turn a resolved gesture group into morphic events. Position-bearing
  tokens carry world coords (y-down, matching morph bounds)."
  (let ((meta (meta-p mod-state))
        (lp (world-last-pointer world)))
    (dolist (tok tokens)
      (let ((kind (gesture-kind tok)))
        (cond
          ;; a tap: down then up at the token's point
          ((eq kind :dot)
           (let* ((p (first (gesture-points tok)))
                  (x (if p (point-x p) (vx lp)))
                  (y (if p (point-y p) (vy lp))))
             (dispatch-tap world x y meta)))
          ;; a line: a drag from -> to (move/resize via halo if active)
          ((eq kind :line)
           (let ((x0 (point-x (gesture-from tok))) (y0 (point-y (gesture-from tok)))
                 (x1 (point-x (gesture-to tok)))   (y1 (point-y (gesture-to tok))))
             (dispatch-drag world x0 y0 x1 y1)))
          ;; a scratch: cancel/dismiss
          ((eq kind :scratch)
           (dismiss-halo))
          ((eq kind :circle)
           (on-circle-gesture world))
          ((eq kind :modifier) nil))))))

(defun dispatch-tap (world x y meta)
  "A tap at (X,Y): with META, open a halo on the morph there; otherwise
  send a pointer event to the frontmost morph."
  (let ((target (frontmost-at world x y)))
    (cond
      (meta
       (setf *selected* target)
       (show-halo-for target))
      (t
       (let ((event (make-instance 'pointer-event :position (vec x y)
                                   :button :left :modifiers nil)))
         (handle target event))))))

(defun dispatch-drag (world x0 y0 x1 y1)
  "A drag: if a halo is active, move/resize its target (defaulting to a move
  if no specific handle was grabbed); else drag-move the frontmost morph
  under (X0,Y0)."
  (cond
    ((halo-active-p)
     ;; gesture path: if no handle was grabbed (mouse path sets the handle),
     ;; treat the drag as a move of the halo's target.
     (unless *halo-drag-handle*
       (setf *halo-drag-handle*
             (find :move (halo-handles *halo-active*) :key #'handle-role)))
     (%halo-drag (make-instance 'pointer-event :position (vec x1 y1))))
    (t
     (let ((target (frontmost-at world x0 y0)))
       (when target
         (let ((dx (- x1 x0)) (dy (- y1 y0)))
           (incf (rect-x (bounds target)) dx)
           (incf (rect-y (bounds target)) dy)
           (mark-dirty target))
         (setf (world-drag-target world) target))))))

(defun on-circle-gesture (world)
  "Circle = home/reset: clear the halo + selection."
  (dismiss-halo)
  (setf *selected* nil))

(defun halo-active-p ()
  "Is a halo currently shown? (halo.lisp stores the active halo in
  *HALO-ACTIVE*; it may be a halo-morph or, during a drag, a hash table.)"
  (and (boundp '*halo-active*) *halo-active*))
