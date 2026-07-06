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
  (when (owner child) (remove-from-owner child))
  (let ((subs (submorphs parent)))
    (cond ((and indexp index (plusp index))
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

(defun frontmost-at (morph lx ly)
  "Topmost submorph of MORPH (frontmost = last in submorphs) whose LOCAL
  bounds contain local point (LX,LY), after accounting for each child's
  own transform. Returns the child morph (descended into) or MORPH itself.
  MORPH's own transform is NOT applied — the caller must already be in
  MORPH's local space."
  (loop for child in (reverse (submorphs morph))
        ;; project the local point into the child's coordinate frame
        for (cx cy) = (multiple-value-list (transform-point-into (morph-transform child) lx ly))
        when (and (hittable-p child) (rect-contains-p (bounds child) cx cy))
          do (return (frontmost-at child cx cy))
        finally (return morph)))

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

(defmethod apply-transforms progn ((m gl-morph))
  ;; The Y-flip: morph bounds are top-left / +Y down (screen-like); Trial's
  ;; 2d-camera is bottom-left / +Y up. We convert here, in the model-matrix
  ;; (the documented place for per-entity transforms), so a morph at top-left
  ;; (x,y) with size (w,h) centers at world (x+w/2, H-y-h/2). H is read at
  ;; render time (the context exists); the old slot-sync bug was reading it
  ;; at MAKE-INSTANCE time.
  ;;
  ;; Stage 2 camera: we also apply the world's pan + zoom so the plane is
  ;; navigable.  World-space (WX,WY) -> screen:
  ;;   sx = (wx - cam-x) * zoom
  ;;   sy = (wy - cam-y) * zoom
  ;; Then the usual y-flip to Trial space:  cy = H - sy - h/2.
  (let* ((b (bounds m))
         (af (morph-transform m))
         (H  (let ((ctx (ignore-errors (trial:context trial:+main+))))
               (if ctx (trial:height ctx) 0.0)))
         (world (find-world m))
         (zoom (if world (camera-zoom world) 1.0d0))
         (cam-x (if world (camera-x world) 0.0d0))
         (cam-y (if world (camera-y world) 0.0d0))
         (wx (- (rect-x b) cam-x))
         (wy (- (rect-y b) cam-y))
         (cx (* (+ wx (* 0.5 (rect-w b))) zoom))
         (cy (- H (* (+ wy (* 0.5 (rect-h b))) zoom)))
         (sx (* (rect-w b) (transform-sx af) zoom))
         (sy (* (rect-h b) (transform-sy af) zoom)))
    (trial:translate-by cx cy 0.0 (model-matrix))
    (unless (zerop (transform-rotate af))
      ;; negate: the y-flip inverts chirality, so a +theta morph-rotate
      ;; must rotate the other way in y-up space.
      (trial:rotate-by 0.0 0.0 1.0 (- (transform-rotate af)) (model-matrix)))
    (trial:scale-by sx sy 1.0 (model-matrix))))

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

(defmethod add-submorph :after (parent (child gl-morph) &key &allow-other-keys)
  (let ((scene (%scene-of child)))
    (when (and scene (typep child 'trial:entity) (not (trial:container child)))
      (trial:enter child scene))))

(defmethod remove-submorph :after (parent (child gl-morph))
  (when (and (typep child 'trial:entity) (trial:container child))
    (trial:leave child (trial:container child))))

