(in-package #:touchtoy)

;;; ============================================================
;;; Declarative modal FSM.
;;;
;;; The morphic shell used to embed its whole state machine in the
;;; tick method: a case on finger counts + a hard-coded fsm-state-for.
;;; That made the system stateful but the *states themselves* were
;;; implicit, and adding a mode meant editing the tick.
;;;
;;; Here a MODE is a CLOS object with generic hooks:
;;;   MODE-ACTIVE-P  guard  — is this mode on, given the live summary?
;;;   MODE-ENTER     action — run on transition into the mode
;;;   MODE-EXIT      action — run on transition out of the mode
;;;   MODE-LIVE      action — run every tick while in the mode
;;; Modes are priority-ordered; UPDATE-MODES picks the first active
;;; guard each tick and runs enter/exit on change. This is the
;;; "modal by construction" layer — the app/device declares modes with
;;; DEFMODE instead of forking a case statement.
;;;
;;; The modal system is driven by TWO axes (DESIGN §3):
;;;   (1) the modifier hand's PRECISE screen position (modifier-zones),
;;;       which carries meaning per pre-spec (a modifier hold at different
;;;       parts of the screen means different things);
;;;   (2) the canvas-finger count (the camera / multitasking axis, §6).
;;; live-summary carries both.
;;; ============================================================

(defclass live-summary ()
  ((n-modifier :accessor n-modifier :initarg :n-modifier :initform 0 :type integer
               :documentation "Number of modifier-hand contacts.")
   (n-canvas :accessor n-canvas :initarg :n-canvas :initform 0 :type integer
             :documentation "Number of fingers on the canvas.")
   (modifiers :accessor modifiers :initarg :modifiers :initform nil
              :documentation "Device-agnostic modifier descriptors: each is
              (KIND . ANCHOR), e.g. (:screen . :corner-sw), (:morph . <morph>),
              (:button . :grip-l). The mode guards interpret these.")
   (modifier-zones :accessor modifier-zones :initarg :modifier-zones :initform nil
                   :documentation "Convenience: the :screen anchors flattened
                   to zone keywords (for the laptop).")
   (canvas-fingers :accessor canvas-fingers :initarg :canvas-fingers :initform nil
                   :documentation "List of (id x y) for canvas fingers.")
   (owner :accessor summary-owner :initarg :owner :initform nil
          :documentation "The host object (e.g. world-morph) live hooks act on."))
  (:documentation "Per-tick snapshot the FSM guards/live-hooks reason over.
   Carries BOTH axes: (1) the modifier's structured description and (2) the
   canvas-finger count. The device-model builds one each tick via SUMMARIZE."))

(defclass mode ()
  ((name :reader mode-name :initarg :name)
   (priority :reader mode-priority :initarg :priority :initform 0 :type integer))
  (:documentation "A modal state. Subclass (via DEFMODE) and specialize the
   generic hooks; do not instantiate MODE directly."))

(defvar *modes* nil
  "Priority-ordered list of registered mode instances.")

(defvar *current-mode* nil
  "The active mode instance, or NIL.")

;;; --- Generic hooks -------------------------------------------

(defgeneric mode-active-p (mode summary)
  (:method ((m mode) (s live-summary)) (declare (ignore m s)) nil)
  (:documentation "T if MODE should be active for SUMMARY."))

(defgeneric mode-enter (mode summary)
  (:method ((m mode) (s live-summary)) (declare (ignore m s)))
  (:documentation "Run on transition into MODE."))

(defgeneric mode-exit (mode summary)
  (:method ((m mode) (s live-summary)) (declare (ignore m s)))
  (:documentation "Run on transition out of MODE."))

(defgeneric mode-live (mode summary)
  (:method ((m mode) (s live-summary)) (declare (ignore m s)))
  (:documentation "Run every tick while MODE is active."))

;;; --- Registry / transition -----------------------------------

(defun mode< (a b)
  (> (mode-priority a) (mode-priority b)))

(defun add-mode (instance)
  "Register a mode instance (priority-ordered). Replaces any prior instance
   of the same MODE-NAME so re-DEFMODE redefines cleanly."
  (setf *modes* (stable-sort (cons instance
                                   (remove (mode-name instance) *modes*
                                           :key #'mode-name :test #'eq))
                             #'mode<))
  instance)

(defun update-modes (summary)
  "Evaluate guards in priority order; transition to the first active mode.
   Runs MODE-EXIT of the old and MODE-ENTER of the new on change. Returns
   the active mode instance (or NIL)."
  (let ((next (find-if (lambda (m) (mode-active-p m summary)) *modes*)))
    (unless (eq (and next (mode-name next))
                (and *current-mode* (mode-name *current-mode*)))
      (when *current-mode* (mode-exit *current-mode* summary))
      (setf *current-mode* next)
      (when next (mode-enter next summary)))
    next))

(defun run-mode-live (summary)
  "Invoke the active mode's per-tick hook."
  (when *current-mode* (mode-live *current-mode* summary)))

(defun current-mode-name ()
  (and *current-mode* (mode-name *current-mode*)))

(defun clear-modes ()
  (setf *modes* nil *current-mode* nil))

;;; --- Declarative surface -------------------------------------

(defvar *current-summary* nil
  "Bound by UPDATE-MODES / RUN-MODE-LIVE so that DEFMODE hooks can
   access the live-summary without package-hygiene issues.  Consumers
   refer to *CURRENT-SUMMARY* in their mode bodies.")

(defmacro defmode (name &key (priority 0) active enter exit live)
  "Define a mode named NAME (a subclass of MODE) and register an
   instance. ACTIVE/ENTER/EXIT/LIVE are body forms.  Inside these
   forms, refer to *CURRENT-SUMMARY* for the live-summary.
   ACTIVE defaults to T so a base mode can anchor the machine."
  `(progn
     (defclass ,name (touchtoy:mode) ())
     (defmethod mode-active-p ((m ,name) (sum live-summary))
       (declare (ignorable m))
       (let ((*current-summary* sum)) ,(or active t)))
     ,@(when enter
         `((defmethod mode-enter ((m ,name) (sum live-summary))
             (declare (ignorable m))
             (let ((*current-summary* sum)) ,enter))))
     ,@(when exit
         `((defmethod mode-exit ((m ,name) (sum live-summary))
             (declare (ignorable m))
             (let ((*current-summary* sum)) ,exit))))
     ,@(when live
         `((defmethod mode-live ((m ,name) (sum live-summary))
             (declare (ignorable m))
             (let ((*current-summary* sum)) ,live))))
     (add-mode (make-instance ',name :name ',name :priority ,priority))))
