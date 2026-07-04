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

(define-shader-entity world-morph (gl-background-morph trial:listener)
  ((session :accessor world-session :initform nil)
   (touchpad :accessor world-touchpad :initform nil)
   (last-pointer :accessor world-last-pointer :initform (vec 0 0))
   ;; gesture->pointer state
   (pointer-down-p :accessor world-pointer-down-p :initform nil)
   (drag-target :accessor world-drag-target :initform nil)
   ;; chord-silence timeout (jester2 witch pattern): a partial gesture
   ;; sequence flushes after this many seconds quiet.
   (chord-silence :accessor world-chord-silence :initform 0.0)
   (chord-timeout :accessor world-chord-timeout :initform 0.5))
  (:default-initargs :bounds (make-rect 0 0 960 600)
                     :fill (vec 0.12 0.12 0.16 1.0))
  (:documentation "The root morph of a morphic world. Hosts user morphs and
  bridges the touchtoy gesture capture engine into morphic pointer events.
  Purely gesture-based: the touchpad is primary, mouse is the fallback.
  A LISTENER so it receives Trial tick/mouse events directly (the event-
  pool class-redefinition issue is handled by REPAIR-EVENT-POOLS)."))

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

;;; --- Trial event handlers (world-morph is a LISTENER) -------

(define-handler (world-morph tick) (dt)
  ;; Pump the touchpad each frame (touchpad primary).
  (when (world-touchpad world-morph)
    (ignore-errors (tt:pump-touchpad (world-touchpad world-morph))))
  ;; Resolve any grace-timed group even without new events.
  (tt:maybe-emit (world-session world-morph) (us))
  ;; Chord-silence timeout: if the gesture buffer has gone quiet, flush a
  ;; partial sequence so a complete-but-extendable sigil fires instead of
  ;; waiting forever. (jester2 witch.lisp pattern.)
  (incf (world-chord-silence world-morph) dt)
  (when (and tt:*buffer* (> (world-chord-silence world-morph)
                            (world-chord-timeout world-morph)))
    (flush-dispatch world-morph)
    (setf (world-chord-silence world-morph) 0.0)))

(define-handler (world-morph mouse-press) (pos)
  (setf (world-chord-silence world-morph) 0.0)
  (mouse->session world-morph pos #'tt:handle-down))

(define-handler (world-morph mouse-move) (pos)
  (mouse->session world-morph pos #'tt:handle-move))

(define-handler (world-morph mouse-release) (pos)
  (setf (world-chord-silence world-morph) 0.0)
  (mouse->session world-morph pos #'tt:handle-up))

(defun mouse->session (world pos session-fn)
  "Feed a Trial mouse position (y-up) into the capture session as the
  :MOUSE fallback finger (y-down, matching morph bounds)."
  (let ((x (df (vx pos)))
        (y (df (- (rect-h (bounds world)) (vy pos)))))
    (setf (world-last-pointer world) (vec x y))
    (funcall session-fn (world-session world) :mouse x y (us))))

;;; --- gesture -> rule engine (the jester2 cast/flush-cast model) -----
;;;
;;; On resolve we FEED the touchtoy rule engine (tt:feed-gesture), binding
;;; *MODULATOR* to the concurrent left-hand state — exactly as jester2's
;;; witch did. Non-modifier tokens become sigils in the :morphic context;
;;; defrule productions (below) do the real routing. A chord-silence
;;; timeout (in the tick handler) calls FLUSH-DISPATCH to resolve partial
;;; sequences that have gone quiet.
;;;
;;; "Concurrency" here = the modulator (a held left-hand finger) captured
;;; WHILE the right hand drew — that's the live, concurrent context the
;;; capture engine already resolves and hands us in MOD-STATE. No threads.

(defvar *modulator* nil
  "The concurrent left-hand modulator state from the last resolve: a plist
  (:finger-count N :modifiers ...). Bound dynamically around dispatch so
  productions/gesture handlers can read it. (Mirrors jester2 *modulator*.)")
(defvar *pending-modulator* nil "Mod-state from the last resolve; used at flush.")

(defun dispatch-from-gestures (world tokens mod-state)
  "Feed non-modifier tokens into the rule engine under :morphic, binding
  the concurrent modulator. The buffer persists across resolves so
  cross-stroke compounds (e.g. dot-then-scratch) hold until the chord
  timeout. Position-bearing tokens also drive immediate direct
  manipulation (a dot selects/activates the morph under it)."
  (setf *pending-modulator* mod-state)
  (setf (world-chord-silence world) 0.0)
  (let* ((*modulator* mod-state)
         (sigils (remove-if (lambda (tok) (eq (gesture-kind tok) :modifier))
                            tokens)))
    ;; immediate direct manipulation for the cut-1 primitives (these will
    ;; migrate into defrule productions as the shell firms up)
    (dolist (tok sigils)
      (case (gesture-kind tok)
        (:dot    (on-dot world tok))
        (:line   (on-line world tok))
        (:scratch (dismiss-halo))
        (:circle (progn (dismiss-halo) (setf *selected* nil)))))
    ;; also feed the rule engine for sequenced productions
    (tt:set-context :morphic)
    (dolist (tok sigils) (tt:feed-gesture tok :morphic))))

(defun flush-dispatch (world)
  "Resolve any pending gesture buffer on the chord timeout."
  (let ((*modulator* *pending-modulator*))
    (tt:set-context :morphic)
    (tt:flush-buffer :morphic)))

;;; --- cut-1 direct-manipulation primitives (immediate, on-resolve) ---

(defun on-dot (world tok)
  "A dot activates the morph under it. A code-morph evaluates its form;
  a meta dot (modulator held) opens a halo instead."
  (let* ((p (first (gesture-points tok)))
         (lp (world-last-pointer world))
         (x (if p (point-x p) (vx lp)))
         (y (if p (point-y p) (vy lp)))
         (target (frontmost-at world x y))
         (meta (and *modulator* (plusp (getf *modulator* :finger-count 0)))))
    (when target
      (cond
        (meta
         (setf *selected* target)
         (show-halo-for target))
        ((typep target 'code-morph)
         (eval-code-morph target))
        (t
         (setf *selected* target)
         (v:info :morphic "selected ~a" target))))))

(defun on-line (world tok)
  "A line is a drag: move the frontmost morph under the line's start by the
  line's delta. If a halo is active, the halo's target moves instead."
  (let* ((x0 (point-x (gesture-from tok))) (y0 (point-y (gesture-from tok)))
         (x1 (point-x (gesture-to tok)))   (y1 (point-y (gesture-to tok))))
    (cond
      ((halo-active-p)
       (unless *halo-drag-handle*
         (setf *halo-drag-handle*
               (find :move (halo-handles *halo-active*) :key #'handle-role)))
       (%halo-drag (make-instance 'pointer-event :position (vec x1 y1))))
      (t
       (let ((target (frontmost-at world x0 y0)))
         (when target
           (incf (rect-x (bounds target)) (- x1 x0))
           (incf (rect-y (bounds target)) (- y1 y0))
           (mark-dirty target)
           (setf (world-drag-target world) target)))))))

(defun halo-active-p ()
  "Is a halo currently shown?"
  (and (boundp '*halo-active*) *halo-active*))
