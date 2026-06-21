(in-package #:touchtoy)

;;; ============================================================
;;; Gesture-language engine
;;; ============================================================

(defparameter *rules* (make-hash-table :test 'eq))
(defparameter *buffer* nil)
(defparameter *buffer-max* 32)
(defparameter *current-context* :global)

;;; ============================================================
;;; Gesture-type dispatch — works with CLOS gesture objects
;;; and the legacy (:tap-object . obj) dotted-pair convention.
;;; ============================================================

(defun gesture-type (g)
  "Return the keyword tag for a gesture token.
   CLOS objects return their gesture-kind; dotted pairs return their car."
  (cond ((typep g 'gesture) (gesture-kind g))
        ((and (consp g) (keywordp (car g))) (car g))
        (t g)))

(defun gesture-direction-token (g)
  "Extract direction from a gesture token (CLOS object or list)."
  (cond ((typep g 'gesture) (gesture-direction g))
        ((consp g) (cadr g))
        (t nil)))

;;; ============================================================
;;; Rule registration
;;; ============================================================

(defstruct rule name context pattern action priority)

(defun set-context (c) (setf *current-context* c))
(defun reset-buffer () (setf *buffer* nil))

(defun rule< (a b)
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
  (if context (remhash context *rules*) (clrhash *rules*))
  (values))

(defmacro defrule (name context pattern args &body body)
  `(register-rule ',name ',context ',pattern (lambda ,args ,@body)))

;;; ============================================================
;;; Pattern matching
;;; ============================================================

(defun parse-pattern-item (item)
  (cond
    ((keywordp item)           (list :exact item))
    ((and (consp item) (= 2 (length item))
          (symbolp (first item)) (keywordp (second item)))
     (list :typed-bind (first item) (second item)))
    ((and (consp item) (= 1 (length item)) (symbolp (first item)))
     (list :bind (first item)))
    ((symbolp item)            (list :bind item))
    (t (error "Bad pattern item: ~A" item))))

(defun item-matches-p (parsed gesture)
  (ecase (first parsed)
    (:exact      (eq (gesture-type gesture) (second parsed)))
    (:bind       t)
    (:typed-bind (eq (gesture-type gesture) (third parsed)))))

(defun match-pattern (pattern gestures)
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
  (dolist (rule (gethash context *rules*))
    (let ((matched (match-pattern (rule-pattern rule) *buffer*)))
      (unless (eq matched :fail)
        (return-from find-matching-rule (values rule matched))))))

(defun buffer-can-extend-p (context)
  (let ((buf-len (length *buffer*)))
    (when (zerop buf-len) (return-from buffer-can-extend-p nil))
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
  (loop
    (when (null *buffer*) (return nil))
    (when (buffer-can-extend-p context) (return :pending))
    (multiple-value-bind (rule matched) (find-matching-rule context)
      (if rule
          (let ((pattern-len (length (rule-pattern rule))))
            (apply (rule-action rule) matched)
            (if (>= (length *buffer*) pattern-len)
                (setf *buffer* (subseq *buffer* pattern-len))
                (setf *buffer* nil)))
          (pop *buffer*)))))

(defun feed-gesture (gesture &optional context)
  (let ((ctx (or context *current-context*)))
    (setf *buffer* (append *buffer* (list gesture)))
    (when (> (length *buffer*) *buffer-max*)
      (setf *buffer* (subseq *buffer* (- (length *buffer*) *buffer-max*))))
    (%drain-buffer ctx)))

(defun feed-gestures (gestures &optional context)
  (let ((ctx (or context *current-context*)))
    (dolist (g gestures)
      (setf *buffer* (append *buffer* (list g))))
    (when (> (length *buffer*) *buffer-max*)
      (setf *buffer* (subseq *buffer* (- (length *buffer*) *buffer-max*))))
    (%drain-buffer ctx)))
