(in-package #:touchtoy-morphic)

;;; ============================================================
;;; Inspector — built from morphs, using the MOP to introspect a
;;; target object's slots. The inspector IS a column-layout of slot-
;;; editors; each slot-editor IS a row-layout of a label text-morph
;;; and a value editor. No second toolkit: the inspector is the
;;; framework applied to itself, so you can alt-click the inspector
;;; to inspect the inspector.
;;; ============================================================

(defclass slot-editor-morph (row-layout)
  ((target :initarg :target :accessor slot-editor-target)
   (slot-name :initarg :slot-name :accessor slot-editor-slot-name)
   (value-morph :accessor slot-editor-value-morph))
  (:default-initargs :bounds (make-rect 0 0 200 20))
  (:documentation "Edits one slot of TARGET. Left: the slot name (a text-morph);
  right: the value (a text-morph you can edit; cut 1 = display + REPL-edit)."))

(defclass inspector-morph (column-layout)
  ((target :initarg :target :accessor inspector-target))
  (:default-initargs :bounds (make-rect 0 0 220 200)
                     :fill (vec 0.1 0.1 0.12 0.95))
  (:documentation "A column-layout of slot-editor-morphs for TARGET's slots.
  Edits write back via (setf slot-value). Built entirely from morphs."))

(defvar *inspector-panel* nil
  "The current on-screen inspector text-morph, if any. A single text-morph
  for cut 1; the rich multi-morph column-layout panel is cut 2.")

(defun inspect-morph (morph)
  "Open an inspector on MORPH. CUT 1: renders as a single text-morph panel
  (top-right of the world) listing the target's class + bound slots, added
  to the world so it's visible. The rich column-layout version
  (INSPECTOR-MORPH + slot-editors) is built by BUILD-INSPECTOR but isn't
  wired into the GL render path yet (cut 2: needs layout morphs to render).
  Also prints the dump to *TERMINAL* / the REPL for live use."
  (setf *selected* morph)
  (let ((lines (list (format nil "~a" (class-name (class-of morph))))))
    (dolist (sd (c2mop:class-slots (class-of morph)))
      (let ((name (c2mop:slot-definition-name sd)))
        (when (slot-exists-p morph name)
          (push (format nil "  ~a = ~a" name
                        (if (slot-boundp morph name)
                            (slot-value morph name)
                            "<<unbound>>"))
                lines))))
    (let ((dump (apply #'concatenate 'string
                       (mapcar (lambda (l) (format nil "~a~%" l))
                               (nreverse lines)))))
      ;; REPL echo for live use
      (format t "~&=== inspector ===~%~a" dump)
      ;; visible panel: a text-morph in the world, top-right
      (when *world*
        (cond (*inspector-panel*
               (setf (trial:text *inspector-panel*) dump))
              (t
               (setf *inspector-panel*
                     (make-instance 'text-morph :text dump
                                    :bounds (make-rect 600 20 340 260)
                                    :foreground (vec 0.9 0.9 0.7 1)))
               (add-submorph *world* *inspector-panel*)))))
    morph))

(defun build-inspector (inspector)
  "Populate INSPECTOR with a slot-editor-morph per bound slot of its target."
  (let ((target (inspector-target inspector)))
    (dolist (child (copy-list (submorphs inspector)))
      (remove-submorph inspector child))
    ;; a header
    (let ((header (make-instance 'text-morph
                                 :text (format nil "~a" (class-name (class-of target)))
                                 :bounds (make-rect 0 0 200 20))))
      (add-submorph inspector header))
    ;; one editor per slot
    (dolist (sd (c2mop:class-slots (class-of target)))
      (let ((name (c2mop:slot-definition-name sd)))
        (when (slot-exists-p target name)
          (let ((editor (make-instance 'slot-editor-morph
                                       :target target :slot-name name
                                       :bounds (make-rect 0 0 200 18))))
            (setf (slot-editor-value-morph editor)
                  (make-instance 'text-morph
                                 :text (if (slot-boundp target name)
                                           (format nil "~a" (slot-value target name))
                                           "<<unbound>>")
                                 :bounds (make-rect 0 0 120 18)))
            (add-submorph inspector
                          (add-submorph editor
                                        (make-instance 'text-morph
                                                       :text (string-downcase (string name))
                                                       :bounds (make-rect 0 0 70 18))))
            (add-submorph editor (slot-editor-value-morph editor))
            (add-submorph inspector editor)))))
    (layout inspector (bounds inspector))
    inspector))

(defun (setf slot-editor-value) (new-value editor)
  "Write NEW-VALUE back to the editor's target slot and refresh."
  (setf (slot-value (slot-editor-target editor) (slot-editor-slot-name editor))
        new-value)
  (build-inspector (loop for o = editor then (owner o)
                         when (typep o 'inspector-morph) return o
                         while (owner o)))
  new-value)
