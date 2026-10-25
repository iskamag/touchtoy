(in-package #:touchtoy)

;;; ============================================================
;;; Device-aware zone layout.
;;;
;;; The shell maps a contact's position to a coarse zone (edge band,
;;; corner, canvas) to drive the modal FSM. The old code baked this
;;; into world.lisp as a single left-edge model — a laptop assumption.
;;;
;;; Here ZONE-LAYOUT is a CLOS class with device presets; CLASSIFY-ZONE
;;; is a generic function so a new device subclasses instead of forking
;;; the FSM.
;;;
;;; IMPORTANT: this is the LAPTOP's screen-position model of "where the
;;; modifier is". A tablet may hold a modifier on a specific morph, a
;;; Deck on a grip button — see device.lisp's SUMMARIZE method, which
;;; produces a device-agnostic modifier description; the mode guards
;;; decide what it means.
;;;
;;; The 3x3 token zone (compute-zone, language-standard.lisp) is untouched.
;;; ============================================================

(defclass zone-layout ()
  ((edge-width-ratio :accessor edge-width-ratio :initarg :edge-width-ratio
                     :initform 0.12 :type real
                     :documentation
                     "Fraction of frame width used for a side edge band.")
   (band-rows :accessor band-rows :initarg :band-rows
              :initform 1/3 :type real
              :documentation
              "Fraction of frame height used for a top/bottom edge band.")
   (corner-cols :accessor corner-cols :initarg :corner-cols
                :initform 1/3 :type real
                :documentation
                "Fraction of frame width for the corner-col band.")
   (mirror :accessor layout-mirror :initarg :mirror
           :initform nil :type boolean
           :documentation
           "When true, mirror the modifier edge for left-handed use.")
   (system-corner :accessor system-corner :initarg :system-corner
                  :initform :sw :type keyword
                  :documentation
                  "Corner that scopes world/system commands.")
   (object-corner :accessor object-corner :initarg :object-corner
                  :initform :nw :type keyword
                  :documentation
                  "Corner that scopes focused-object commands.")
   (edge-side :accessor edge-side :initarg :edge-side
              :initform :left :type keyword
              :documentation
              "Which side(s) host the modifier edge band: :LEFT, :RIGHT."))
  (:documentation
   "Mapping from screen position to a shell zone (corner/edge/canvas)."))

(defgeneric classify-zone (layout x y w h)
  (:documentation
   "Return the shell zone for point (X,Y) in frame (W,H):
    one of :corner-system, :corner-object, :edge, :canvas.")
  (:method ((layout zone-layout) x y w h)
    (let* ((mirror (layout-mirror layout))
           (sides (edge-side layout))
           ;; Mirror the user's perspective: user's left = physical right when
           ;; mirrored.  We flip x so that "left" in the user's frame always
           ;; means the modifier side.
           (ux (if mirror (- w x) x))
           (ew (* (edge-width-ratio layout) w))
           (eh (* (band-rows layout) h))
           (left-edge   (and (member sides '(:left :both))
                             (< ux ew)))
           (right-edge  (and (member sides '(:right :both))
                             (> ux (- w ew))))
           (top-band (< y eh))
           (bot-band (> y (- h eh)))
           (icc (or (< ux (* (corner-cols layout) w))
                    (> ux (* (- 1 (corner-cols layout)) w)))))
      (flet ((cm (corner)
               (ecase corner
                 (:sw (and bot-band left-edge))
                 (:nw (and top-band left-edge))
                 (:se (and bot-band right-edge))
                 (:ne (and top-band right-edge))
                 (:s  (and bot-band icc))
                 (:n  (and top-band icc))
                 (:w  (and (not top-band) (not bot-band) left-edge))
                 (:e  (and (not top-band) (not bot-band) right-edge)))))
        (cond
          ((cm (system-corner layout)) :corner-system)
          ((cm (object-corner layout)) :corner-object)
          ((or left-edge right-edge) :edge)
          (t :canvas))))))

(defun laptop-layout ()
  "Default laptop touchpad: left-edge modifier band, SW=system, NW=object."
  (make-instance 'zone-layout))

(defun desktop-layout ()
  "Right-edge modifier band (mouse right-hand reach), SE=system, NE=object."
  (make-instance 'zone-layout :edge-side :right :system-corner :se :object-corner :ne))
