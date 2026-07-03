(in-package #:touchtoy-morphic)

;;; ============================================================
;;; Listener + transcript — the Smalltalk Workspace, as morphs.
;;;
;;; The transcript is a column-layout of text-morph lines (output +
;;; history). The listener is a single-line text input that EVALs its
;;; contents in the TOUCHTOY-MORPHIC package (with *WORLD* and *SELECTED*
;;; bound), printing results/conditions to the transcript. This is the
;;; answer to "how do you make scripts?": live Lisp at the running world.
;;;
;;; CUT 1: single-line input + transcript. A multi-line code editor
;;; morph (cursor/selection/kill-ring) is cut 2.
;;; ============================================================

(defvar *transcript* nil
  "The active transcript-morph, if any. EVAL-LISTENER writes here.")

(defclass transcript-morph (column-layout)
  ((lines :accessor transcript-lines :initform nil)
   (max-lines :initarg :max-lines :initform 50 :accessor max-lines))
  (:default-initargs :bounds (make-rect 0 0 400 200)
                     :fill (vec 0.08 0.08 0.1 0.9))
  (:documentation "A scrolling log of text lines, newest at the bottom."))

(defun transcript-add (string &key (fill (vec 0.85 0.85 0.85 1.0)))
  "Append STRING as a new line to the active transcript (and rebuild)."
  (let ((tline (make-instance 'text-morph :text string
                              :foreground fill
                              :bounds (make-rect 0 0 390 16))))
    (push tline (transcript-lines *transcript*))
    ;; bound the history
    (setf (transcript-lines *transcript*)
          (subseq (transcript-lines *transcript*)
                  0 (min (length (transcript-lines *transcript*))
                         (max-lines *transcript*)))))
  (rebuild-transcript *transcript*))

(defun rebuild-transcript (transcript)
  "Recreate transcript's child text-morphs from its LINES (oldest first)."
  (dolist (child (copy-list (submorphs transcript)))
    (remove-submorph transcript child))
  (dolist (line (reverse (transcript-lines transcript)))
    (add-submorph transcript line))
  (layout transcript (bounds transcript)))

(defclass listener-morph (background-morph)
  ((input :initarg :input :initform "" :accessor listener-input)
   (prompt :initarg :prompt :initform "morph> " :accessor listener-prompt))
  (:default-initargs :bounds (make-rect 0 0 400 24)
                     :fill (vec 0.12 0.12 0.14 0.95))
  (:documentation "A single-line Lisp input. Evaluates its INPUT on submit."))

(defun eval-listener (listener)
  "Read-eval-print the listener's INPUT in the TOUCHTOY-MORPHIC package,
  binding *WORLD* and *SELECTED*, writing results/conditions to *TRANSCRIPT*."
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
