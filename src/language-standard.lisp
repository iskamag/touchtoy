(in-package #:touchtoy)

;;; ============================================================
;;; The STANDARD gesture language.
;;;
;;; This is the canonical grammar the touchtoy classifier emits and the
;;; rule engine (src/language.lisp) matches over. A *dialect* - the
;;; Jesture witch game being a strong one - assigns concrete effects to
;;; these forms; the standard defines what the forms ARE and how they
;;; compose, never what they DO.
;;;
;;; Three layers:
;;;   * BASE sigils  - dot, line, corner, circle
;;;   * OPERATORS    - scratch   = ECHO     (retrace the inner)
;;;                    half-scratch = MIRROR (fork/split the inner)
;;;                    expand    = AMPLIFY
;;;                    shrink    = CONVERGE
;;;   * MODULATOR    - a held finger (the "DJ" left hand). It carries a
;;;                    ZONE and a finger-count and modulates whatever
;;;                    sigil it accompanies, rather than being a sigil.
;;;
;;; Every form is fully parameterized for the matcher:
;;;   line/corner/half-scratch :direction in the 8 compass
;;;   corner/circle            :orientation in {cw,ccw}
;;;   scratch/half-scratch     :inner = a base sigil kind
;;;   dot/modifier             :zone
;;;   expand/shrink            :count, :zone
;;; The matcher (GESTURE-ATTRIBUTE) is extended here with :zone and :count.
;;; ============================================================

;;; --- Direction / orientation / zone vocabularies ----------------------

(defparameter +cardinals+ '(:n :e :s :w))
(defparameter +diagonals+ '(:ne :se :sw :nw))
(defparameter +compass+ '(:n :ne :e :se :s :sw :w :nw))
(defparameter +orientations+ '(:cw :ccw))
(defparameter +zones+ '(:nw :n :ne :w :c :e :sw :s :se))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter +base-sigils+ '(:dot :line :corner :circle))
  (defparameter +operator-roles+
    '((:scratch      . :echo)
      (:half-scratch . :mirror)
      (:expand       . :amplify)
      (:shrink       . :converge))))

(defun base-sigil-p (g)
  (member (gesture-kind g) +base-sigils+ :test #'eq))

(defun modulator-p (g)
  (eq (gesture-kind g) :modifier))

(defun operator-kind-p (kind)
  (and (assoc kind +operator-roles+ :test #'eq) t))

(defun operator-p (g)
  (operator-kind-p (gesture-kind g)))

(defun gesture-operator-role (g)
  "Standard role of a gesture: :base, :echo, :mirror, :amplify, :converge,
   :modulate, or NIL."
  (let ((kind (gesture-kind g)))
    (cond ((eq kind :modifier) :modulate)
          ((cdr (assoc kind +operator-roles+ :test #'eq)))
          ((member kind +base-sigils+ :test #'eq) :base)
          (t nil))))

(defun gesture-parameter-domain (kind parameter)
  "Non-NIL if PARAMETER is a declared parameter for sigil KIND in the standard.
   Lets a dialect enumerate the language (e.g. for an unlock / knowledge system)."
  (member parameter
          (ecase kind
            (:dot          '(:zone))
            (:line         '(:direction))
            (:corner       '(:direction :orientation))
            (:circle       '(:orientation))
            (:scratch      '(:inner))
            (:half-scratch '(:inner :direction))
            (:expand       '(:count :zone))
            (:shrink       '(:count :zone))
            (:modifier     '(:zone :count)))))

;;; --- Zones ------------------------------------------------------------

(defun compute-zone (x y w h)
  "Coarse 3x3 screen zone for position (x,y) within a (w,h) frame."
  (let ((ci (cond ((< x (* 1/3 w)) 0) ((< x (* 2/3 w)) 1) (t 2)))
        (ri (cond ((< y (* 1/3 h)) 0) ((< y (* 2/3 h)) 1) (t 2))))
    (aref (aref #(#(:nw :n :ne) #(:w :c :e) #(:sw :s :se)) ri) ci)))

(defun zone-row (zone)
  (case zone ((:nw :n :ne) :top) ((:w :c :e) :mid) ((:sw :s :se) :bot)
    (t nil)))

(defun zone-col (zone)
  (case zone ((:nw :w :sw) :left) ((:n :c :s) :mid) ((:ne :e :se) :right)
    (t nil)))

;;; --- Extend the matcher with :zone and :count -------------------------

(defmethod gesture-attribute ((g gesture) (key (eql :zone))) (gesture-zone g))
(defmethod gesture-attribute ((g gesture) (key (eql :count))) (gesture-count g))
