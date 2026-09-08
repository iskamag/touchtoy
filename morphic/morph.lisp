(in-package #:touchtoy-morphic)

;;; ============================================================
;;; Morphs — the live, composable, directly-manipulable objects.
;;;
;;; A morph is a node in a display tree: it has BOUNDS (a rect in its
;;; owner's local coords), an affine TRANSFORM mapping its own local
;;; space, a list of SUBMORPHS, and a back-pointer to its OWNER. The
;;; three protocols every morph answers:
;;;
;;;   PAINT-ON (morph canvas)   record vector draw commands (no GL)
;;;   HANDLE   (morph event)    dispatch an input event; default bubbles up
;;;   LAYOUT   (morph available) arrange this morph's submorphs
;;;
;;; Hit-testing walks the tree frontmost-first in LOCAL coords, so the
;;; protocols above are transform-agnostic: a morph reasons about its
;;; children in its own space, and only the world root projects to GL.
;;;
;;; This file is pure CL — no Trial yet. The Trial join (so morphs can
;;; live in a Trial scene and draw through a shader-pass) happens in
;;; world.lisp by mixing trial:entity into the morph root. Everything
;;; structural — the tree, hit-testing, the protocols — works headless.
;;; ============================================================

;;; --- events ------------------------------------------------

(defvar *world* nil
  "The active world-morph, bound while the world runs. Listener/REPL use it.")
(defvar *selected* nil
  "The morph the halo currently wraps (or nil).")

(defclass morph-event () ())
(defclass pointer-event (morph-event)
  ((position :initarg :position :reader pointer-event-position :type vec2)
   (button :initarg :button :initform nil :reader button)
   (modifiers :initarg :modifiers :initform nil :reader modifiers)))
(defclass keyboard-event (morph-event)
  ((key :initarg :key :reader event-key)
   (modifiers :initarg :modifiers :initform nil :reader modifiers)))

(defun meta-event-p (event)
  "Was a modifier (alt) held? Used by the world to trigger a halo."
  (find :alt (modifiers event)))

;;; --- the morph-mixin (capability, not the root) ------------

(defclass morph-mixin ()
  ((bounds    :accessor bounds   :initarg :bounds   :initform (make-rect 0 0 0 0))
   (owner     :accessor owner    :initform nil)
   (submorphs :accessor submorphs :initform nil)
   (transform :accessor morph-transform :initarg :transform :initform (identity-transform))
   (dirty-p   :accessor dirty-p  :initform t)
   (%local-hit-cache :accessor %local-hit-cache :initform nil))
  (:documentation "The morph capability: bounds + tree + transform + dirty flag."))

(defun mark-dirty (m &optional (propagate-up t))
  "Mark M as needing repaint (and re-layout). Propagates up so ancestors
  repaint too; layout propagation is the owner's LAYOUT method to handle."
  (setf (dirty-p m) t)
  (when (and propagate-up (owner m))
    (mark-dirty (owner m))))

(defun clear-dirty (m)
  (setf (dirty-p m) nil))

;;; --- tree operations ---------------------------------------
;;;
;;; ADD-SUBMORPH / REMOVE-SUBMORPH are generic so :after methods can hook
;;; them (the GL-MORPH scene-sync at the bottom of this file).

(defgeneric add-submorph (parent child &key &allow-other-keys)
  (:documentation "Insert CHILD into PARENT's submorphs (front = start of list
  = drawn first; back = end = drawn last/on top). Reparents CHILD from any
  previous owner. Returns CHILD."))

(defgeneric remove-submorph (parent child)
  (:documentation "Remove CHILD from PARENT. Returns CHILD (or NIL)."))

(defmethod add-submorph ((parent morph-mixin) (child morph-mixin) &key (index nil indexp))
  (when (loop for node = parent then (owner node)
              while node thereis (eq node child))
    (error "A morph cannot contain itself or one of its ancestors."))
  (when (and indexp index (or (not (integerp index)) (minusp index)))
    (error "Invalid submorph index: ~S" index))
  (when (owner child) (remove-from-owner child))
  (let ((subs (submorphs parent)))
    (cond ((and subs indexp index (plusp index))
           (let* ((n (min index (length subs)))
                  (tail (nthcdr (1- n) subs)))
             (setf (cdr tail) (cons child (cdr tail)))))
          ((and indexp index (zerop index))
           (push child (submorphs parent)))
          (t
           (setf (submorphs parent) (nconc subs (list child))))))
  (setf (owner child) parent)
  (mark-dirty parent)
  child)

(defmethod remove-submorph ((parent morph-mixin) (child morph-mixin))
  (setf (submorphs parent) (delete child (submorphs parent)))
  (when (eq (owner child) parent) (setf (owner child) nil))
  (mark-dirty parent)
  child)

(defun remove-from-owner (child)
  (when (owner child) (remove-submorph (owner child) child))
  child)

;;; --- hit-testing -------------------------------------------
;;;
;;; Children are kept frontmost-last (index 0 is backmost). To find the
;;; topmost morph at a world point, we descend from the root, at each
;;; node checking its children front-to-back (reverse submorphs order),
;;; and the node itself last. The check is in the NODE's local coords
;;; for its children: a child's bounds are stored in the node's space.

(defgeneric hittable-p (morph)
  (:documentation "Does MORPH participate in hit-testing? Defaults to T.
  Override to NIL for transparent chrome (e.g. halo backgrounds) that
  should not intercept pointer events.")
  (:method ((m morph-mixin)) t))

(defun point-in-morph (morph x y)
  "Map a point in the owner's coordinates into MORPH's local coordinates."
  (transform-point-into (morph-transform morph)
                        (- x (rect-x (bounds morph)))
                        (- y (rect-y (bounds morph)))))

(defun point-from-morph (morph x y)
  (multiple-value-bind (px py) (apply-transform-to-point (morph-transform morph) x y)
    (values (+ px (rect-x (bounds morph))) (+ py (rect-y (bounds morph))))))

(defun morph-to-world (morph x y)
  (loop for node = morph then (owner node)
        while (and node (owner node))
        do (multiple-value-setq (x y) (point-from-morph node x y)))
  (values x y))

(defun world-to-morph (morph x y)
  (let ((chain (loop for node = morph then (owner node)
                     while (and node (owner node)) collect node)))
    (dolist (node (reverse chain))
      (multiple-value-setq (x y) (point-in-morph node x y))))
  (values x y))

(defun frontmost-at (morph lx ly)
  "Hit-test in MORPH-local coordinates. Transparent parents allow child hits."
  (or (loop for child in (reverse (submorphs morph))
            for (cx cy) = (multiple-value-list (point-in-morph child lx ly))
            for hit = (frontmost-at child cx cy)
            when hit return hit)
      (when (and (hittable-p morph)
                 (rect-contains-p (make-rect 0 0 (rect-w (bounds morph))
                                             (rect-h (bounds morph))) lx ly))
        morph)))

(defun map-morphs (fn morph)
  "Apply FN to each SUBMORPH of MORPH (not MORPH itself), depth-first."
  (dolist (child (submorphs morph)) (funcall fn child) (map-morphs fn child)))

(defun map-morphs-including-self (fn morph)
  (funcall fn morph)
  (map-morphs fn morph))

;;; --- the three protocols -----------------------------------

(defgeneric paint-on (morph canvas)
  (:documentation "Record vector draw commands into CANVAS. Default: do
  nothing special; the owner's PAINT-ON usually draws a background, then
  children are painted by the renderer. Subclasses override to draw shape.")
  (:method ((m morph-mixin) canvas) (declare (ignore canvas)) (values)))

(defgeneric handle (morph event)
  (:documentation "Dispatch EVENT to MORPH. Default: bubble up to owner.
  Subclasses override to react; call (call-next-method) to keep bubbling.")
  (:method ((m morph-mixin) (event morph-event))
    (when (owner m) (handle (owner m) event))))

(defgeneric layout (morph available)
  (:documentation "Arrange MORPH's submorphs within AVAILABLE (a rect in
  MORPH's local space). Default: leave submorphs' bounds alone (they're
  positioned manually). Layout morphs override to stack/flow their children.")
  (:method ((m morph-mixin) (available rect)) (declare (ignore available)) (values)))

;;; Convenience pointer-event handlers — override these in subclasses
;;; instead of dispatching on event types. They default to bubbling.
(defgeneric pointer-enter (morph) (:method ((m morph-mixin)) (values)))
(defgeneric pointer-leave (morph) (:method ((m morph-mixin)) (values)))
(defgeneric pointer-down (morph event)
  (:method ((m morph-mixin) (event pointer-event))
    (when (owner m) (pointer-down (owner m) event))))
(defgeneric pointer-move (morph event)
  (:method ((m morph-mixin) (event pointer-event))
    (when (owner m) (pointer-move (owner m) event))))
(defgeneric pointer-up (morph event)
  (:method ((m morph-mixin) (event pointer-event))
    (when (owner m) (pointer-up (owner m) event))))

(defmethod handle :before ((m morph-mixin) (event pointer-event))
  ;; Route the convenient pointer-* hooks, but only on the actual target.
  ;; (Bubbling for unhandled events happens in the explicit HANDLE methods above.)
  nil)

;;; --- the morph root (pure-CL; Trial join is in world.lisp) --

(defclass morph (morph-mixin) ()
  (:documentation "The base morph. Subclass this, or one of the shape/layout
  morphs. To host morphs in a Trial scene, see WORLD-MORPH (world.lisp) which
  mixes in the Trial entity/transform pieces."))

;;; --- painting the tree (backend-neutral traversal) ---------

(defgeneric paint-tree (morph canvas)
  (:documentation "Paint MORPH then its submorphs (back-to-front) into CANVAS.
  This is the traversal the renderer drives; backends just implement the
  canvas protocol. MORPH's own transform is applied around the children.")
  (:method ((m morph) canvas)
    ;; A morph paints its own content, then its children on top. The transform
    ;; applies to both so children inherit the parent's placement. Backends
    ;; push the matrix; here we don't (the canvas protocol is stateless for now).
    (paint-on m canvas)
    (dolist (child (submorphs m))
      (paint-tree child canvas))))

;;; --- Trial bridge: morph bounds/affine -> Trial model-matrix ---
;;;
;;; Per the Trial manual (docs/internals/transforms.mess): the rendering
;;; pass calls APPLY-TRANSFORMS inside a WITH-PUSHED-MATRIX for each
;;; entity, and APPLY-TRANSFORMS acts on the *model-matrix* via the
;;; documented verbs (translate / scale / rotate).  This is the only
;;; correct place to position a morph — not a slot-sync into
;;; location/scaling at init time (which would fight transformed-entity's
;;; own apply-transforms and read stale context state), and not a render
;;; :before hack.
;;;
;;; GL-MORPH is the join of the (pure-CL) morph capability and Trial's
;;; transformed-entity.  Its APPLY-TRANSFORMS progn method composes with
;;; transformed-entity's own.  We emit bounds directly in Trial's
;;; coordinate space (bottom-left origin, +Y up); the morph convention
;;; (top-left / +Y down) is reconciled at the *world* layer, not per
;;; morph.  Stage 2's camera replaces the screen-height assumption that
;;; used to live here.

(defclass gl-morph (morph-mixin trial:transformed-entity) ()
  (:documentation "The Trial join for renderable morphs. Combines the morph
  capability (bounds/owner/submorphs/transform) with Trial's transformed-
  entity, so the rendering pipeline positions the morph via the standard
  apply-transforms machinery."))

(defun apply-morph-frame (m)
  "Compose the camera and every ancestor's local frame into the GL matrix."
  (let* ((world (find-world m))
         (zoom (if world (camera-zoom world) 1.0d0))
         (height (if world (rect-h (bounds world)) 0)))
    (trial:reset-matrix (model-matrix))
    (trial:translate-by 0 height 0 (model-matrix))
    (trial:scale-by zoom (- zoom) 1 (model-matrix))
    (when world
      (trial:translate-by (- (camera-x world)) (- (camera-y world)) 0 (model-matrix)))
    (dolist (node (reverse (loop for node = m then (owner node)
                                while (and node (not (eq node world))) collect node)))
      (let ((b (bounds node)) (af (morph-transform node)))
        (trial:translate-by (+ (rect-x b) (affine-tx af))
                            (+ (rect-y b) (affine-ty af)) 0 (model-matrix))
        (trial:rotate-by 0 0 1 (- (affine-rotate af)) (model-matrix))
        (trial:scale-by (affine-sx af) (affine-sy af) 1 (model-matrix))))))

(defmethod apply-transforms :around ((m gl-morph))
  (apply-morph-frame m)
  (let ((b (bounds m)))
    (trial:translate-by (* 0.5 (rect-w b)) (* 0.5 (rect-h b)) 0 (model-matrix))
    (trial:scale-by (rect-w b) (- (rect-h b)) 1 (model-matrix))))

;;; --- morph-tree <-> Trial-scene sync -----------------------
;;;
;;; The morph tree (owner/submorphs) and the Trial scene (container/enter)
;;; are two views of the same display tree. GL-MORPHS render only if they
;;; are ENTERed into the Trial scene the render-pass draws. So when a
;;; gl-morph joins a tree whose root is in a scene, we also enter it into
;;; that scene; on removal we leave. Non-GL morphs (pure layouts) are
;;; skipped — they don't render directly. (Defined here, after GL-MORPH,
;;; so the specializer class exists.)

(defun %scene-of (morph)
  "Walk owners to find the Trial scene this morph ultimately lives in (or NIL
  if the root isn't in a scene)."
  (loop for m = morph then (owner m)
        when (null m) return nil
        when (and (typep m 'trial:entity) (trial:container m))
          return (trial:scene m)))

(defun find-world (morph)
  "Walk owners to find the nearest WORLD-MORPH ancestor (or NIL)."
  (loop for m = morph then (owner m)
        when (null m) return nil
        when (typep m 'world-morph) return m))

(defun enter-morph-tree (morph scene)
  (map-morphs-including-self
   (lambda (node)
     (when (and (typep node 'gl-morph) (not (trial:container node)))
       (if (and trial:+main+ (eq scene (trial:scene trial:+main+))
                (eq (trial:state trial:+main+) 'trial:render-loop))
           (trial:enter-and-load node scene trial:+main+)
           (trial:enter node scene)))) morph))

(defmethod add-submorph :after ((parent morph-mixin) (child morph-mixin)
                               &key &allow-other-keys)
  (let ((scene (%scene-of parent)))
    (when scene (enter-morph-tree child scene))))

(defmethod remove-submorph :before ((parent morph-mixin) (child morph-mixin))
  (when (eq parent (owner child))
    (map-morphs-including-self
     (lambda (node)
       (when (and (typep node 'gl-morph) (trial:container node))
         (trial:leave node (trial:container node)))) child)))

(defgeneric step-morph (morph dt)
  (:documentation "Advance a live morph by DT seconds. The default does nothing.")
  (:method ((m morph-mixin) dt) (declare (ignore dt)) (values)))
