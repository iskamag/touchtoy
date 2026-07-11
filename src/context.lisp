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
   (parent :reader context-parent :initarg :parent :initform nil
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

(defun ensure-context (name &key parent)
  "Idempotently get-or-create the context named NAME, optionally with a
   PARENT context object. Returns the context object."
  (check-type name keyword)
  (or (find-context name)
      (setf (find-context name)
            (make-instance 'context :name name
                           :parent (if (context-p parent) parent
                                       (and parent (find-context parent)))))))

(defmacro defcontext (name &key parent doc)
  "Define a context object named NAME (a keyword) and register it.
   PARENT is a keyword naming an already-defined context. DOC is an
   optional docstring."
  (check-type name keyword)
  `(progn
     (setf (find-context ',name)
           (make-instance 'context :name ',name
                          :parent ,(when parent
                                     `(find-context ',parent))))
     ,@(when (and doc (stringp doc))
         `((setf (documentation (find-context ',name) t) ,doc)))
     (find-context ',name)))

(defun set-context (c)
  "Make context C active. C is a context object, a keyword name, or NIL
   (which selects the :global context)."
  (let ((ctx (cond ((null c) (ensure-context :global))
                   ((context-p c) c)
                   (t (ensure-context c)))))
    (setf *current-context* ctx)))

(defun context-p (c) (typep c 'context))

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
