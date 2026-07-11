(in-package #:touchtoy)

;;; ============================================================
;;; Device models.
;;;
;;; A device model is the bridge between raw capture data (finger
;;; positions on a surface) and the modal FSM. It owns:
;;;   - a ZONE-LAYOUT (where the modifier edge/corner bands sit),
;;;   - a SUMMARIZE method that turns active-captures into a
;;;     LIVE-SUMMARY (the two-axis snapshot the modes reason over),
;;;   - a BUILD-MODES method that declares this device's mode set.
;;;
;;; The laptop is the primary dev target (DESIGN §3): one relative
;;; trackpad, a left-edge modifier band, SW=system / NW=object corners,
;;; and canvas-finger count drives the camera/multitasking axis (§6).
;;; Tablet/desktop are NOT defined here — the user designs them; the
;;; class + generics are the extension point.
;;;
;;; Crucially the device model does NOT consume the gesture grammar.
;;; It only classifies *where* contacts are; the rule engine owns what
;;; gestures mean (pre-spec: "it is a language, not a mapping").
;;; ============================================================

(defclass device-model ()
  ((zone-layout :accessor device-zone-layout :initarg :zone-layout
                :initform (laptop-layout)
                :documentation "Zone layout mapping screen position to shell zone
                (the laptop's anchoring strategy). Other devices may ignore it."))
  (:documentation "Base class for input-device interaction models. Subclass
   and specialize SUMMARIZE / BUILD-MODES."))

(defgeneric summarize (device session)
  (:documentation "Return a LIVE-SUMMARY for the current ACTIVE-CAPTURES of
   SESSION.

   The summary describes WHERE the modifier(s) are in a DEVICE-AGNOSTIC way:
   each modifier is a descriptor (KIND . ANCHOR), where KIND is :screen /
   :morph / :button / ... and ANCHOR is whatever that kind needs (a screen
   zone keyword, a morph object, a button id). The mode guards decide what a
   modifier means — the device model does NOT pre-decide the semantics.

   This is the fix for the laptop-assumption: a tablet's SUMMARIZE returns
   (:morph . <morph>) anchors; a Deck returns (:button . <grip>); the laptop
   returns (:screen . <zone>). The FSM reasons over descriptors, not baked
   screen-zones.")
  (:method ((d device-model) session)
    (let ((layout (device-zone-layout d))
          (w (or (session-width session) 1.0d0))
          (h (or (session-height session) 1.0d0)))
      (let (modifiers canvas-fingers)
        (maphash
         (lambda (id stroke)
           (let* ((pt (first (stroke-points stroke)))
                  (x (if pt (point-x pt) 0.0d0))
                  (y (if pt (point-y pt) 0.0d0))
                  (zone (classify-zone layout x y w h)))
             (ecase zone
               ((:corner-system :corner-object :edge)
                (push (cons :screen zone) modifiers))
               (:canvas
                (push (list id x y) canvas-fingers)))))
         (active-strokes session))
        (make-instance 'live-summary
          :n-modifier (length modifiers)
          :n-canvas (length canvas-fingers)
          :modifiers (nreverse modifiers)
          :modifier-zones (let ((r (nreverse (mapcar #'cdr modifiers))))
                            (delete-duplicates r :test #'eq))
          :canvas-fingers (nreverse canvas-fingers)
          :owner d)))))

(defgeneric build-modes (device)
  (:documentation "Declare this device's mode set (via DEFMODE). Called once
   at world init. The base method does nothing; subclasses declare modes.")
  (:method ((d device-model)) (declare (ignore d)) nil))

;;; --- Laptop (primary dev target, DESIGN §3) -------------------

(defclass laptop-device (device-model)
  ()
  (:default-initargs :zone-layout (laptop-layout))
  (:documentation "Laptop trackpad: left-edge modifier band, SW=system,
   NW=object corners. Canvas-finger count drives camera/multitasking."))
