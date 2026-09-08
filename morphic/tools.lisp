(in-package #:touchtoy-morphic)

;;; Tools use the same tree, events and gesture grammar as other morphs.
;;; A context is inherited through ownership; it does not define an app boundary.
(defgeneric gesture-context (morph)
  (:method ((m morph-mixin))
    (if (owner m) (gesture-context (owner m)) :morphic)))

(defclass text-input-event (morph-event)
  ((string :initarg :string :reader input-string)))
(defclass activation-event (pointer-event) ())
(defclass scroll-event (pointer-event)
  ((delta :initarg :delta :reader scroll-delta)))

(define-shader-entity tool-morph (gl-background-morph) ()
  (:default-initargs :fill (vec 0.045 0.075 0.10 0.97)))
(defmethod gesture-context ((m tool-morph)) :morphic-tools)

(define-shader-entity command-morph (gl-background-morph)
  ((action :initarg :action :reader command-action))
  (:default-initargs :fill (vec 0.12 0.23 0.28 0.95)))
(defmethod handle ((m command-morph) (event activation-event))
  (funcall (command-action m)))

(defun tool-label (string x y width &optional (height 20))
  (make-instance 'text-morph :text string :font-size 14
    :bounds (make-rect x y width height)))

(defun tool-command (parent label x y width action)
  (let ((command (make-instance 'command-morph :action action
                   :bounds (make-rect x y width 24))))
    (add-submorph command (tool-label label 5 3 (- width 10)))
    (add-submorph parent command)))

(defun object-summary (object &optional (limit 64))
  "Bounded display only. Tools retain OBJECT itself separately."
  (handler-case
      (let* ((*print-circle* t) (*print-level* 2) (*print-length* 5)
             (*print-pretty* nil) (*package* (find-package :touchtoy-morphic))
             (string (write-to-string object)))
        (substitute #\Space #\Newline
          (if (> (length string) limit)
              (concatenate 'string (subseq string 0 (max 0 (- limit 3))) "...") string)))
    (error () "<printing failed>")))

(defun open-tool (tool &optional (world *world*))
  "Place this ordinary morph near the camera. Return the morph, not its subject."
  (when world
    (unless (owner tool)
      (setf (rect-x (bounds tool)) (+ (camera-x world) (/ 150 (camera-zoom world)))
            (rect-y (bounds tool)) (+ (camera-y world) (/ 60 (camera-zoom world)))))
    (add-submorph world tool)
    (focus-morph world tool))
  tool)

(defun close-tool (tool)
  (let ((world (find-world tool)))
    (when (and world (loop for node = *selected* then (owner node)
                          while node thereis (eq node tool)))
      (focus-morph world nil))
    (remove-from-owner tool)))

(tt:defcontext :morphic-tools :parent :morphic)
(tt:defrule activate-tool :morphic-tools ((g :dot)) (g)
  (let ((pos (gesture-position g)))
    (when (and *world* pos)
      (multiple-value-bind (x y) (screen->world *world* (first pos) (second pos))
        (let ((target (frontmost-at *world* x y)))
          (when (and target (eq :morphic-tools (gesture-context target)))
            (handle target (make-instance 'activation-event :position (vec x y)))))))))
