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
  (:default-initargs :fill (vec 0.045 0.075 0.10 0.97) :window t))
(defmethod gesture-context ((m tool-morph)) :morphic-tools)

(defgeneric tool-action (morph action)
  (:documentation "Execute a tool's local gesture production, bubbling through ownership.")
  (:method ((m morph-mixin) action)
    (when (owner m) (tool-action (owner m) action))))
(defmethod tool-action ((m tool-morph) action)
  (when (eq action :close) (close-tool m)))

(defun tool-label (string x y width &optional (height 30) (size 22))
  (make-instance 'text-morph :text (fitting-text string width size) :font-size size
    :bounds (make-rect x y width height)))
(defun tool-guide (parent string y)
  (add-submorph parent (tool-label string 20 y (- (rect-w (bounds parent)) 40) 27 19)))
(defun containing-tool (morph)
  (loop for node = morph then (owner node) while node
        when (typep node 'tool-morph) return node))

(defun clear-tool-view (tool retained)
  "Keep focus attached when replacing a tool's labels and rows. If the focus
   was a descendant being replaced, move it up to the tool itself."
  (let* ((world (find-world tool))
         (selected (and world (world-selected world)))
         (branch (loop for node = selected then (owner node) while node
                       when (eq (owner node) tool) return node)))
    (when (and branch (not (member branch retained)))
      (focus-morph world tool)))
  (dolist (child (copy-list (submorphs tool))) (remove-submorph tool child)))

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
            (rect-y (bounds tool)) (+ (camera-y world) (/ 36 (camera-zoom world)))))
    (add-submorph world tool)
    (focus-morph world tool))
  tool)

(defun close-tool (tool)
  "Close TOOL. If it held focus, re-home focus to the last-focused window
   still open, else the window nearest where TOOL was."
  (let* ((world (find-world tool))
         (held (and world (loop for node = (world-selected world) then (owner node)
                                while node thereis (eq node tool)))))
    (remove-from-owner tool)
    (when (and world held)
      (focus-morph world (rehome-focus world tool)))
    tool))

(tt:defcontext :morphic-tools :parent :morphic)
(tt:defrule activate-tool :morphic-tools ((g :dot)) (g)
  (let ((pos (gesture-position g)))
    (when (and *world* pos)
      (multiple-value-bind (x y) (screen->world *world* (first pos) (second pos))
        (let ((target (frontmost-at *world* x y)))
          (when (and target (containing-tool target))
            (handle target (make-instance 'activation-event :position (vec x y)))))))))

;;; These productions belong to tools, not to the shell's canvas vocabulary.
;;; Commands use focus, so their strokes need not land on a small on-screen target.
(defmacro tool-gesture (name context pattern action)
  `(tt:defrule ,name ,context ,pattern (&rest gestures)
     (declare (ignore gestures))
     (when *selected* (tool-action *selected* ,action))))
(tt:defcontext :morphic-source :parent :morphic-tools)
(tt:defcontext :morphic-inspector :parent :morphic-tools)
(tt:defcontext :morphic-methods :parent :morphic-tools)
(tool-gesture close-tool-gesture :morphic-tools (:circle (:line :direction :w)) :close)
(tool-gesture source-do :morphic-source ((:line :direction :e)) :do)
(tool-gesture source-inspect :morphic-source ((:line :direction :n)) :inspect)
(tool-gesture source-print :morphic-source ((:line :direction :s)) :print)
(tool-gesture source-accept :morphic-source (:circle (:line :direction :e)) :accept)
(tool-gesture source-receiver :morphic-source (:circle (:line :direction :n)) :receiver)
(tool-gesture source-record :morphic-source (:circle (:line :direction :s)) :record)
(tool-gesture inspector-previous :morphic-inspector ((:line :direction :n)) :previous)
(tool-gesture inspector-next :morphic-inspector ((:line :direction :s)) :next)
(tool-gesture inspector-follow :morphic-inspector ((:line :direction :e)) :follow)
(tool-gesture inspector-back :morphic-inspector ((:line :direction :w)) :back)
(tool-gesture inspector-edit :morphic-inspector (:circle (:line :direction :e)) :edit)
(tool-gesture inspector-store :morphic-inspector (:circle (:line :direction :s)) :store)
(tool-gesture inspector-methods :morphic-inspector (:circle (:line :direction :n)) :methods)
(tool-gesture method-previous :morphic-methods ((:line :direction :n)) :previous)
(tool-gesture method-next :morphic-methods ((:line :direction :s)) :next)
(tool-gesture method-read :morphic-methods ((:line :direction :e)) :read)
(tool-gesture method-accept :morphic-methods (:circle (:line :direction :e)) :accept)
(tool-gesture method-receiver :morphic-methods (:circle (:line :direction :n)) :receiver)
