(in-package #:touchtoy)

;;; ============================================================
;;; Rule-engine contexts (CLOS).
;;;
;;; A context is an interaction regime: it owns a rule table and knows
;;; its relationship to other contexts. The morphic shell and the
;;; app-on-the-canvas are different contexts because they own different
;;; rule sets; the shell context has the app context as its PARENT so
;;; that, when the shell is active, app productions still apply.
;;;
;;; A MODE (modes.lisp) activates a context: its MODE-ENTER does
;;; (set-context (system-context)) so the act of being in a state
;;; selects the rule namespace. DEFRULE/SET-CONTEXT/FEED-GESTURE accept
;;; a context object or a keyword (resolved via FIND-CONTEXT).
;;; ============================================================

(defclass context ()
  ((name :reader context-name :initarg :name :type keyword)
   (rules :accessor context-rules :initarg :rules :initform nil
          :documentation "Priority-ordered list of rules registered here.")
   (doc :accessor context-documentation :initarg :doc :initform nil)
   (parent :accessor context-parent :initarg :parent :initform nil
           :documentation "Parent context; when active, parent rules also apply."))
  (:documentation "A named rule namespace with an optional parent."))

(defvar *contexts* (make-hash-table :test 'eq)
  "Registry of all live context objects, keyed by their NAME keyword.")

(defvar *current-context* nil
  "The active context object (or NIL).")

(defun find-context (name)
  "Return the context named NAME (a keyword), or NIL if none."
  (gethash name *contexts*))

(defun (setf find-context) (ctx name)
  (check-type name keyword)
  (setf (gethash name *contexts*) ctx))

(defun context-p (c) (typep c 'context))

(defun ensure-context (name &key (parent nil parent-p) (doc nil doc-p))
  "Get or create a stable context. Redefinition preserves registered rules."
  (check-type name keyword)
  (let* ((ctx (or (find-context name)
                  (setf (find-context name) (make-instance 'context :name name))))
         (ancestor (when parent-p
                     (etypecase parent
                       (null nil)
                       (context parent)
                       (keyword (ensure-context parent))))))
    (when parent-p
      (when (member ctx (context-lineage ancestor))
        (error "Context ~S cannot inherit from itself." name))
      (setf (context-parent ctx) ancestor))
    (when doc-p (setf (context-documentation ctx) doc))
    ctx))

(defmacro defcontext (name &key (parent nil parent-p) doc)
  "Define a named rule namespace, preserving its identity on reload."
  `(ensure-context ',name ,@(when parent-p `(:parent ',parent)) :doc ,doc))

(defun set-context (c)
  "Make context C active. C is a context object, a keyword name, or NIL
   (which selects the :global context)."
  (let ((ctx (cond ((null c) (ensure-context :global))
                   ((context-p c) c)
                   (t (ensure-context c)))))
    (setf *current-context* ctx)))

;;; Resolve a context-designator (object or keyword) to an object.
(defun resolve-context (designator)
  (cond ((context-p designator) designator)
        ((keywordp designator) (ensure-context designator))
        ((null designator) (ensure-context :global))
        (t (error "touchtoy: not a context designator: ~S" designator))))

;;; Walk the active context + its parents (for rule lookup).
(defun context-lineage (ctx)
  (loop for c = ctx then (context-parent c)
        while c collect c))

;;; Declare the standard contexts. The shell contexts nest under :global
;;; so global productions remain visible wherever a shell context is active.
(defcontext :global :doc "Default rule-engine context.")
(defcontext :morphic :parent :global
  :doc "Morphic shell rule set (world-morph corners + app).")
(defcontext :touchpad :parent :global
  :doc "Touchpad monitor/canvas demo apps.")
(defcontext :canvas :parent :global
  :doc "SDL canvas demo app.")

;;; Default active context is :global until something selects otherwise.
(set-context :global)
