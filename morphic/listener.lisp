(in-package #:touchtoy-morphic)

;;; ============================================================
;;; Listener + transcript — the Smalltalk Workspace, as morphs.
;;;
;;; CUT 1 (renderable): a single text-morph transcript panel (the lines
;;; concatenated) added to the world, plus a `morph>` function you call
;;; from the REPL/keyboard to evaluate forms in the morphic package with
;;; *WORLD* and *SELECTED* bound, results appended to the transcript.
;;;
;;; The richer version — a live column-layout transcript of per-line
;;; text-morphs + an editable single-line listener morph driven by Trial
;;; key events — is cut 2 (needs layout containers to render and a key-
;;; event-to-text editor).
;;; ============================================================

(defvar *transcript* nil
  "The active transcript text-morph panel, if any. MORPH>/TRANSCRIPT-ADD write here.")
(defvar *transcript-lines* nil
  "The transcript's line history (newest first), rendered into *TRANSCRIPT*.")

(defun transcript-add (string &key (fill (vec 0.85 0.85 0.85 1.0)))
  "Append STRING as a new line to the transcript panel (and the REPL echo).
  Creates the panel in the world on first use."
  (declare (ignore fill))
  (push string *transcript-lines*)
  (setf *transcript-lines*
        (subseq *transcript-lines*
                0 (min (length *transcript-lines*) 50)))
  (let ((dump (apply #'concatenate 'string
                     (mapcar (lambda (l) (format nil "~a~%" l))
                             (reverse *transcript-lines*)))))
    (format t "~&~a" string) (terpri)
    (cond ((null *world*))
          ((and *transcript* (trial:container *transcript*))
           (setf (trial:text *transcript*) dump))
          (t
            (setf *transcript*
                  (make-instance 'text-morph :text dump
                                 :bounds (make-rect 500 20 440 120)
                                 :foreground (vec 0.85 0.85 0.85 1)))
            (add-submorph *world* *transcript*)))))

(defun eval-in-world (&rest forms)
  "Evaluate FORMS in the morphic package with *WORLD* and *SELECTED* bound,
  printing each form + its values/condition to the transcript. This is the
  Smalltalk Workspace entry point — call (morph (setf (fill (first
  (submorphs *world*))) (vec 1 0 0 1))) from the REPL to live-edit the world."
  (let ((pkg (find-package :touchtoy-morphic)))
    (dolist (form forms)
      (let ((form-string (format nil "~a" form)))
        (transcript-add (format nil "morph> ~a" form-string)
                        :fill (vec 0.6 0.8 0.6 1.0))
        (handler-case
            (let* ((*package* pkg)
                   (*world* (when (boundp '*world*) *world*))
                   (*selected* (when (boundp '*selected*) *selected*))
                   (expr (read-from-string form-string)))
              (multiple-value-bind (vals err)
                  (ignore-errors (multiple-value-list (eval expr)))
                (cond
                  (err (transcript-add (format nil "  !! ~a" err)
                                       :fill (vec 0.95 0.4 0.4 1.0)))
                  (vals (transcript-add (format nil "  => ~{~a~^, ~}" vals)
                                        :fill (vec 0.7 0.7 0.95 1.0)))
                  (t (transcript-add "  => (no values)")))))
          (error (c)
            (transcript-add (format nil "  !! ~a" c)
                            :fill (vec 0.95 0.4 0.4 1.0))))))))

;;; The fuller morph-based versions below are NOT yet wired to the GL render
;;; path (they need layout containers to render); kept for cut 2.

(defclass transcript-morph (column-layout)
  ((lines :accessor transcript-lines :initform nil)
   (max-lines :initarg :max-lines :initform 50 :accessor max-lines))
  (:default-initargs :bounds (make-rect 0 0 400 200)
                     :fill (vec 0.08 0.08 0.1 0.9)))

(defclass listener-morph (background-morph)
  ((input :initarg :input :initform "" :accessor listener-input)
   (prompt :initarg :prompt :initform "morph> " :accessor listener-prompt))
  (:default-initargs :bounds (make-rect 0 0 400 24)
                     :fill (vec 0.12 0.12 0.14 0.95)))

(defun eval-listener (listener)
  "Read-eval-print the listener's INPUT (cut-2 morph text-box path)."
  (let* ((form-string (listener-input listener))
         (pkg (find-package :touchtoy-morphic)))
    (transcript-add (format nil "~a~a" (listener-prompt listener) form-string)
                    :fill (vec 0.6 0.8 0.6 1.0))
    (handler-case
        (let* ((*package* pkg)
               (*world* (when (boundp '*world*) *world*))
               (*selected* (when (boundp '*selected*) *selected*))
               (form (read-from-string form-string)))
          (multiple-value-bind (vals cond)
              (ignore-errors (multiple-value-list (eval form)))
            (declare (ignore cond))
            (if vals
                (transcript-add (format nil "  => ~{~a~^, ~}" vals)
                                :fill (vec 0.7 0.7 0.95 1.0))
                (transcript-add "  => (no values)"))))
      (error (c)
        (transcript-add (format nil "  !! ~a" c)
                        :fill (vec 0.95 0.4 0.4 1.0))))
    (setf (listener-input listener) "")))

;;; --- code-morph: gesture-driven live eval -------------------
;;;
;;; A CODE-MORPH is a text-morph whose string is a Lisp form. DOTting it
;;; (the gesture-driven eval path chosen in design review) evaluates the
;;; form in the morphic package with *WORLD*/*SELECTED*/*MODULATOR* bound,
;;; printing the result to the transcript. This is the in-app live-eval
;;; loop — no external REPL, no listener text-box: you gesture at code to
;;; run it.

(define-shader-entity code-morph (text-morph)
  ()
  (:default-initargs :foreground (vec 0.75 0.95 0.8 1.0))
  (:documentation "A text-morph whose TEXT is a Lisp form. Dotting it
  (on-dot in world.lisp) evaluates the form in the morphic package with
  *WORLD*/*SELECTED*/*MODULATOR* bound; the result goes to the transcript.
  This is the gesture-driven live-eval primitive."))

(defun eval-code-morph (code)
  "Evaluate CODE-MORPH's text in the morphic package, result -> transcript."
  (let ((form-string (trial:text code))
        (pkg (find-package :touchtoy-morphic)))
    (transcript-add (format nil "eval> ~a" form-string)
                    :fill (vec 0.6 0.85 0.7 1.0))
    (handler-case
        (let* ((*package* pkg)
               (*world* (when (boundp '*world*) *world*))
               (*selected* (when (boundp '*selected*) *selected*))
               (*modulator* (when (boundp '*modulator*) *modulator*))
               (form (read-from-string form-string)))
          (multiple-value-bind (vals err)
              (ignore-errors (multiple-value-list (eval form)))
            (cond
              (err (transcript-add (format nil "  !! ~a" err)
                                   :fill (vec 0.95 0.4 0.4 1.0)))
              (vals (transcript-add (format nil "  => ~{~a~^, ~}" vals)
                                    :fill (vec 0.75 0.8 0.95 1.0)))
              (t (transcript-add "  => (no values)")))))
      (error (c)
        (transcript-add (format nil "  !! ~a" c)
                        :fill (vec 0.95 0.4 0.4 1.0))))))
