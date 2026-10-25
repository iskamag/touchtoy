(in-package #:touchtoy)

;;; ============================================================
;;; Gesture-language engine
;;;
;;; Rules live in *rules*, keyed by CONTEXT OBJECT (see context.lisp).
;;; When looking up the active context, we walk its parent lineage so
;;; that a child context (e.g. :morphic) also matches rules registered
;;; in its parent (:global). *current-context* and set-context live in
;;; context.lisp.
;;; ============================================================

(defparameter *rules* (make-hash-table :test 'eq))
(defparameter *buffer* nil)
(defparameter *buffer-max* 32)

;;; ============================================================
;;; Rule registration
;;; ============================================================

(defstruct rule name context pattern action priority)

(defun reset-buffer () (setf *buffer* nil))

(defun rule< (a b)
  (or (> (rule-priority a) (rule-priority b))
      (and (= (rule-priority a) (rule-priority b))
           (> (length (rule-pattern a)) (length (rule-pattern b))))))

(defun register-rule (name context pattern action &key (priority 0))
  (let ((ctx (resolve-context context)))
    (setf (gethash ctx *rules*)
          (stable-sort (cons (make-rule :name name :context ctx :pattern pattern
                                        :action action :priority priority)
                             (delete name (gethash ctx *rules*) :key #'rule-name))
                       #'rule<))
    (setf (context-rules ctx) (gethash ctx *rules*))
    name))

(defun clear-rules (&optional context)
  (if context
      (let ((ctx (resolve-context context)))
        (setf (context-rules ctx) nil)
        (remhash ctx *rules*))
      (progn
        (maphash (lambda (ctx rules) (declare (ignore rules))
                   (setf (context-rules ctx) nil)) *rules*)
        (clrhash *rules*)))
  (values))

(defmacro defrule (name context pattern args &body body)
  `(register-rule ',name ',context ',pattern (lambda ,args ,@body)))

;;; ============================================================
;;; Pattern matching
;;; ============================================================

(defun parse-pattern-item (item)
  (cond
    ((keywordp item)           (list :exact item))
    ;; parameterized exact: the item is (:kind . params), e.g. (:line :direction :n)
    ((and (consp item) (keywordp (first item)))
     (list :param-exact (first item) (rest item)))
    ;; typed bind WITH parameter constraints: (var :kind . params)
    ((and (consp item) (>= (length item) 3)
          (symbolp (first item)) (keywordp (second item)))
     (list :param-typed (first item) (second item) (cddr item)))
    ;; typed bind (no constraints): (var :kind)
    ((and (consp item) (= 2 (length item))
          (symbolp (first item)) (keywordp (second item)))
     (list :typed-bind (first item) (second item)))
    ((and (consp item) (= 1 (length item)) (symbolp (first item)))
     (list :bind (first item)))
    ((symbolp item)            (list :bind item))
    (t (error "Bad pattern item: ~A" item))))

(defun item-matches-p (parsed gesture)
  (ecase (first parsed)
    (:exact        (eq (gesture-kind gesture) (second parsed)))
    (:bind         t)
    (:typed-bind   (eq (gesture-kind gesture) (third parsed)))
    (:param-exact  (and (eq (gesture-kind gesture) (second parsed))
                        (params-match-p gesture (third parsed))))
    (:param-typed  (and (eq (gesture-kind gesture) (third parsed))
                        (params-match-p gesture (fourth parsed))))))

;;; Parameterized matching. A constraint value may be a single value
;;; (eq match) or a non-empty list (membership). Parameter access is
;;; routed through the generic GESTURE-ATTRIBUTE so the standard
;;; language layer can add parameters (:zone, :count, ...) without this
;;; file depending on it.
(defgeneric gesture-attribute (gesture key)
  (:method ((g gesture) (key (eql :kind)))       (gesture-kind g))
  (:method ((g gesture) (key (eql :direction)))  (gesture-direction g))
  (:method ((g gesture) (key (eql :orientation))) (gesture-orientation g))
  (:method ((g gesture) (key (eql :inner)))
    (let ((inner (gesture-inner g))) (and inner (gesture-kind inner))))
  (:method (gesture key) (declare (ignore gesture key)) nil))

(defun params-match-p (gesture params)
  (loop for (key val) on params by #'cddr
        always (params-match-1 gesture key val)))

(defun params-match-1 (gesture key val)
  (let ((actual (gesture-attribute gesture key)))
    (cond ((and (consp val) (not (null val)))
           (and actual (member actual val :test #'equal)))
          (t (equal actual val)))))

(defun match-pattern (pattern gestures)
  (if (> (length pattern) (length gestures))
      :fail
      (let* ((n (length pattern))
             (relevant (subseq gestures 0 n))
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
;;; Rule lookup (walks the active context's parent lineage)
;;; ============================================================

(defun %rules-for (context)
  "All rules visible in CONTEXT: its own first, then each ancestor's.
   Priority is the rule's own PRIORITY slot, not its context: ancestors are
   not demoted. A child context only wins against a parent when both rules
   tie on priority and pattern length, because the stable sort keeps the
   child's rule (merged first) ahead of the parent's."
  (let ((seen (make-hash-table :test 'eq))
        (merged nil))
    (dolist (ctx (context-lineage (resolve-context context)))
      (dolist (r (gethash ctx *rules*))
        (unless (gethash r seen)
          (setf (gethash r seen) t)
          (push r merged))))
    (stable-sort (nreverse merged) #'rule<)))

(defun find-matching-rule (context)
  (dolist (rule (%rules-for context))
    (let ((matched (match-pattern (rule-pattern rule) *buffer*)))
      (unless (eq matched :fail)
        (return-from find-matching-rule (values rule matched))))))

(defun buffer-can-extend-p (context)
  (let ((buf-len (length *buffer*)))
    (when (zerop buf-len) (return-from buffer-can-extend-p nil))
    (dolist (rule (%rules-for context))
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
  (loop
    (when (null *buffer*) (return nil))
    (when (buffer-can-extend-p context) (return :pending))
    (multiple-value-bind (rule matched) (find-matching-rule context)
      (if rule
          (let ((pattern-len (length (rule-pattern rule))))
            (if (>= (length *buffer*) pattern-len)
                (setf *buffer* (subseq *buffer* pattern-len))
                (setf *buffer* nil))
            (apply (rule-action rule) matched))
          (pop *buffer*)))))

(defun feed-gesture (gesture &optional context)
  (let ((ctx (or context *current-context*)))
    (setf *buffer* (append *buffer* (list gesture)))
    (when (> (length *buffer*) *buffer-max*)
      (setf *buffer* (subseq *buffer* (- (length *buffer*) *buffer-max*))))
    (%drain-buffer ctx)))

(defun flush-buffer (&optional context)
  "Resolve the buffer NOW, ignoring the extend-hold.  Called on a chord timeout
   so a complete-but-extendable sigil (e.g. a lone :line that could still grow
   into :line :line) fires instead of waiting forever.  Fires the best current
   match, then clears, abandoning any unmatched remainder as a fizzle."
  (let ((ctx (or context *current-context*)))
    (when *buffer*
      (multiple-value-bind (rule matched) (find-matching-rule ctx)
        (when rule (apply (rule-action rule) matched)))
      (reset-buffer)
      t)))

(defun feed-gestures (gestures &optional context)
  (let ((ctx (or context *current-context*)))
    (dolist (g gestures)
      (setf *buffer* (append *buffer* (list g))))
    (when (> (length *buffer*) *buffer-max*)
      (setf *buffer* (subseq *buffer* (- (length *buffer*) *buffer-max*))))
    (%drain-buffer ctx)))
