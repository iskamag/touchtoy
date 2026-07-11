(in-package #:touchtoy-morphic)

;;; ============================================================
;;; Listener + transcript — the Smalltalk Workspace, as morphs.
;;;
;;; Collapsed from three near-identical eval harnesses (eval-in-world,
;;; eval-listener, eval-code-morph) into one EVAL-FORMS helper. The
;;; three entry points are thin wrappers.
;;; ============================================================

(defvar *transcript* nil
  "The active transcript text-morph panel, if any.")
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

(defun eval-forms (forms &key (prefix "morph>") (print-name nil)
                          (line-fill (vec 0.6 0.8 0.6 1.0))
                          (result-fill (vec 0.7 0.7 0.95 1.0))
                          (error-fill (vec 0.95 0.4 0.4 1.0))
                          extra-specials)
  "Evaluate FORMS in the morphic package with *WORLD* and *SELECTED* bound.
   EXTRA-SPECIALS is an alist of (VAR VALUE) to bind additionally (e.g.
   (*modulator* ...)). Each form is printed with PREFIX, results with
   RESULT-FILL, errors with ERROR-FILL."
  (let ((pkg (find-package :touchtoy-morphic)))
    (dolist (form forms)
      (let ((form-string (format nil "~a" form)))
        (when print-name
          (transcript-add (format nil "~a ~a" prefix form-string)
                          :fill line-fill))
        (handler-case
            (let* ((*package* pkg)
                   (*world* (when (boundp '*world*) *world*))
                   (*selected* (when (boundp '*selected*) *selected*))
                   (expr (read-from-string form-string)))
              ;; bind extra specials
              (loop for (var val) in extra-specials
                    do (set var val))
              (multiple-value-bind (vals err)
                  (ignore-errors (multiple-value-list (eval expr)))
                (cond
                  (err (transcript-add (format nil "  !! ~a" err)
                                       :fill error-fill))
                  (vals (transcript-add (format nil "  => ~{~a~^, ~}" vals)
                                        :fill result-fill))
                  (t (transcript-add "  => (no values)")))))
          (error (c)
            (transcript-add (format nil "  !! ~a" c)
                            :fill error-fill)))))))

(defun eval-in-world (&rest forms)
  "Evaluate FORMS from the REPL with *WORLD* and *SELECTED* bound."
  (eval-forms forms :print-name t))

(defun eval-code-morph (code)
  "Evaluate CODE-MORPH's text with *MODULATOR* also bound."
  (eval-forms (list (read-from-string (trial:text code)))
              :prefix "eval>"
              :print-name t
              :line-fill (vec 0.6 0.85 0.7 1.0)
              :result-fill (vec 0.75 0.8 0.95 1.0)
              :extra-specials (list (list '*modulator*
                                          (when (boundp '*modulator*)
                                            *modulator*)))))

;;; --- Morph/class definitions (kept for cut 2) --------------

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

(define-shader-entity code-morph (text-morph)
  ()
  (:default-initargs :foreground (vec 0.75 0.95 0.8 1.0))
  (:documentation "A text-morph whose TEXT is a Lisp form. Dotting it
  evaluates the form in the morphic package; result goes to transcript."))
