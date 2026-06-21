(in-package #:touchtoy)

;;; ============================================================
;;; Gesture-language engine
;;;
;;; Gesture tokens accumulate in *BUFFER* and are matched against
;;; per-context rules registered with DEFRULE.  Rules are tried
;;; longest-pattern-first; the buffer is kept as long as it is
;;; still a prefix of some rule's pattern — that gives us Emacs-
;;; style key-chord sequencing.
;;; ============================================================

(defparameter *rules*          (make-hash-table :test 'eq))
(defparameter *buffer*         nil
  "FIFO queue of gesture tokens waiting to be matched.")
(defparameter *buffer-max*     32
  "Maximum buffer length (safety trim).")
(defparameter *current-context* :global)

;;; ============================================================
;;; Rule registration
;;; ============================================================

(defstruct rule
  name context pattern action priority)

(defun set-context (context)
  (setf *current-context* context))

(defun reset-buffer ()
  (setf *buffer* nil))

(defun rule< (a b)
  "Comparison for stable-sort: highest priority first, then longest pattern."
  (or (> (rule-priority a) (rule-priority b))
      (and (= (rule-priority a) (rule-priority b))
           (> (length (rule-pattern a)) (length (rule-pattern b))))))

(defun register-rule (name context pattern action &key (priority 0))
  (let ((r (make-rule :name name :context context :pattern pattern
                      :action action :priority priority)))
    (setf (gethash context *rules*)
          (stable-sort (cons r (delete name (gethash context *rules*)
                                       :key #'rule-name))
                       #'rule<))
    name))

(defun clear-rules (&optional context)
  (if context
      (remhash context *rules*)
      (clrhash *rules*))
  (values))

(defmacro defrule (name context pattern args &body body)
  "Define a gesture-sequence rule.

   PATTERN is a list of pattern items:

     :keyword       — exact gesture type, no binding
     (var keyword)  — typed bind: gesture-type must match keyword, binds VAR
     var            — bind VAR to any gesture

   ARGS receives one positional argument per pattern position."
  `(register-rule ',name ',context ',pattern (lambda ,args ,@body)))

;;; ============================================================
;;; Pattern matching
;;; ============================================================

(defun parse-pattern-item (item)
  (cond
    ((keywordp item)
     (list :exact item))
    ((and (consp item) (= 2 (length item))
          (symbolp (first item)) (keywordp (second item)))
     (list :typed-bind (first item) (second item)))
    ((and (consp item) (= 1 (length item)) (symbolp (first item)))
     (list :bind (first item)))
    ((symbolp item)
     (list :bind item))
    (t (error "Bad pattern item: ~A" item))))

(defun item-matches-p (parsed gesture)
  (ecase (first parsed)
    (:exact      (eq (gesture-type gesture) (second parsed)))
    (:bind       t)
    (:typed-bind (eq (gesture-type gesture) (third parsed)))))

(defun match-pattern (pattern gestures)
  "Try to match PATTERN against the TAIL of GESTURES (same length).
   Returns the matched gesture list on success, or :FAIL."
  (if (> (length pattern) (length gestures))
      :fail
      (let* ((n (length pattern))
             (relevant (last gestures n))
             (matched nil)
             (failed nil))
        (loop for p in pattern
              for g in relevant
              for parsed = (parse-pattern-item p)
              unless (item-matches-p parsed g)
                do (setf failed t) (loop-finish)
              do (push g matched))
        (if failed :fail (nreverse matched)))))

;;; ============================================================
;;; Rule lookup
;;; ============================================================

(defun find-matching-rule (context)
  "Return (values rule matched-gestures) for the first rule that
   matches the tail of *BUFFER*, or NIL."
  (dolist (rule (gethash context *rules*))
    (let ((matched (match-pattern (rule-pattern rule) *buffer*)))
      (unless (eq matched :fail)
        (return-from find-matching-rule (values rule matched))))))

(defun buffer-can-extend-p (context)
  "Is *BUFFER* a strict prefix of some rule's pattern?
   If so we should wait for more gestures instead of firing now."
  (let ((buf-len (length *buffer*)))
    (when (zerop buf-len)
      (return-from buffer-can-extend-p nil))
    (dolist (rule (gethash context *rules*))
      (let ((pattern (rule-pattern rule)))
        (when (> (length pattern) buf-len)
          (let ((prefix (subseq pattern 0 buf-len)))
            (unless (eq (match-pattern prefix *buffer*) :fail)
              (return-from buffer-can-extend-p t))))))
    nil))

;;; ============================================================
;;; Feeding gestures
;;; ============================================================

(defun %drain-buffer (context)
  "Greedily match and fire rules from *BUFFER*.  After each match
   the consumed tokens are removed.  When no rule matches and the
   buffer cannot be extended, the oldest token is dropped and we
   retry.  Stops when the buffer is empty or a rule's tail matches
   and is extendable."
  (loop
    (when (null *buffer*) (return nil))
    (when (buffer-can-extend-p context)
      (return :pending))
    (multiple-value-bind (rule matched) (find-matching-rule context)
      (if rule
          (let ((pattern-len (length (rule-pattern rule))))
            (apply (rule-action rule) matched)
            (if (>= (length *buffer*) pattern-len)
                (setf *buffer* (subseq *buffer* pattern-len))
                (setf *buffer* nil)))
          ;; No match, can't extend — drop oldest token, retry
          (pop *buffer*)))))

(defun feed-gesture (gesture &optional context)
  "Push a single gesture token onto the buffer and try to match."
  (let ((ctx (or context *current-context*)))
    (setf *buffer* (append *buffer* (list gesture)))
    (when (> (length *buffer*) *buffer-max*)
      (setf *buffer* (subseq *buffer* (- (length *buffer*) *buffer-max*))))
    (%drain-buffer ctx)))

(defun feed-gestures (gestures &optional context)
  "Push a list of gesture tokens onto the buffer atomically,
   then drain.  All tokens from one stroke are buffered before
   any matching is attempted — this makes multi-token strokes
   (e.g. scratch) work correctly."
  (let ((ctx (or context *current-context*)))
    (dolist (g gestures)
      (setf *buffer* (append *buffer* (list g))))
    (when (> (length *buffer*) *buffer-max*)
      (setf *buffer* (subseq *buffer* (- (length *buffer*) *buffer-max*))))
    (%drain-buffer ctx)))
