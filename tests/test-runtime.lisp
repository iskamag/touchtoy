;;; Runtime tests for the gesture-language runtime: math, contexts (CLOS),
;;; zones (device layouts), the declarative modal FSM, and device models.
;;; Loads with: sbcl --load quicklisp/setup.lisp
;;;   --eval '(asdf:load-system :touchtoy :force t)'
;;;   --load tests/test-runtime.lisp
;;;   --eval '(touchtoy-runtime-tests::run)'
(require :asdf)
(asdf:load-system :fiveam)
(asdf:load-system :touchtoy)

(defpackage #:touchtoy-runtime-tests
  (:use #:cl #:5am #:touchtoy)
  (:shadow #:run)
  (:export #:run #:run-tests))

(in-package #:touchtoy-runtime-tests)

(def-suite* touchtoy-runtime-tests)

;;; ============================================================
;;; Shared math
;;; ============================================================

(test df-coerces
  (is (eql 'double-float (type-of (df 3))))
  (is (= 3.0d0 (df 3)))
  (is (= 3.0d0 (df* 3))))

(test centroid-xy-empty
  (is (equal (multiple-value-list (centroid-xy nil)) '(0.0d0 0.0d0))))

(test centroid-xy-mean
  (multiple-value-bind (cx cy) (centroid-xy '((0 0) (10 20) (20 10)))
    (is (= cx 10.0d0))
    (is (= cy 10.0d0))))

;;; ============================================================
;;; Rule-engine contexts (CLOS)
;;; ============================================================

(test context-declares-and-finds
  (let ((c (defcontext :test-ctx :doc "test")))
    (is (eq c (find-context :test-ctx)))
    (is (context-p c))
    (is (eq :test-ctx (context-name c)))))

(test context-parent-lineage
  (defcontext :child :parent :test-ctx :doc "child")
  (let ((c (find-context :child)))
    (is (eq (find-context :test-ctx) (context-parent c)))
    (is (equal (context-lineage c) (list c (find-context :test-ctx))))))

(test context-resolve-designator
  (is (eq (find-context :morphic) (resolve-context :morphic)))
  (is (eq (find-context :morphic) (resolve-context (find-context :morphic))))
  (signals error (resolve-context 42)))

(test context-rule-scoped
  (clear-rules :ctx-a)
  (clear-rules :ctx-b)
  (let ((hits nil))
    ;; rule in ctx-a only
    (register-rule 'r-a :ctx-a '((:line :direction :n))
                   (lambda (&rest g) (declare (ignore g)) (push :a hits)))
    (reset-buffer)
    (feed-gesture (make-instance 'line :direction :n) :ctx-a)
    (is (equal '(:a) hits))
    ;; same gesture in ctx-b (empty) -> no match, no error
    (setf hits nil)
    (reset-buffer)
    (feed-gesture (make-instance 'line :direction :n) :ctx-b)
    (is (null hits))))

(test context-parent-visible
  ;; a rule registered in the parent (:global) is visible under a child
  (clear-rules :global)
  (let ((hits nil))
    (register-rule 'r-g :global '((:line :direction :e))
                   (lambda (&rest g) (declare (ignore g)) (push :g hits)))
    (reset-buffer)
    (feed-gesture (make-instance 'line :direction :e) :morphic)
    (is (equal '(:g) hits))))

;;; ============================================================
;;; Zones (device layouts)
;;; ============================================================

(test zone-laptop-corners
  (let ((l (laptop-layout)))
    (is (eq :corner-system (classify-zone l 5 595 960 600)))
    (is (eq :corner-object (classify-zone l 5 5 960 600)))
    (is (eq :canvas (classify-zone l 480 300 960 600)))
    (is (eq :edge (classify-zone l 5 300 960 600)))))

(test zone-desktop-right
  (let ((d (desktop-layout)))
    (is (eq :edge (classify-zone d 955 300 960 600)))
    (is (eq :canvas (classify-zone d 5 300 960 600)))))

(test zone-mirror
  (let ((l (laptop-layout)))
    (setf (layout-mirror l) t)
    ;; mirrored: right edge is now the modifier band
    (is (eq :edge (classify-zone l 955 300 960 600)))
    (is (eq :corner-system (classify-zone l 955 595 960 600))))) ; SW mirrors to right

;;; ============================================================
;;; Declarative modal FSM
;;;
;;; IMPORTANT: defmode is a macro; add-mode fires at compile/load
;;; time.  Therefore mode definitions MUST be at file level, NOT
;;; inside test bodies.  Tests clear and update *current-mode*.
;;; ============================================================

(defun install-mode-priority-test ()
  (clear-modes)
  (let ((lo (defclass pri-low (mode) ()))
        (hi (defclass pri-hi (mode) ())))
    (let ((m (make-instance lo :name :pri-low :priority 0)))
      ;; Set the active-p method BEFORE add-mode so the default nil is overridden
      (defmethod mode-active-p ((m pri-low) (sum live-summary))
        (declare (ignore m sum)) t)
      (add-mode m))
    (let ((m (make-instance hi :name :pri-hi :priority 10)))
      (defmethod mode-active-p ((m pri-hi) (sum live-summary))
        (< (n-modifier sum) 10))
      (defmethod mode-enter ((m pri-hi) (sum live-summary))
        (declare (ignore sum)) (push :hi *entered*))
      (defmethod mode-exit ((m pri-hi) (sum live-summary))
        (declare (ignore sum)) (push :hi *exited*))
      (add-mode m))))

(defun install-mode-summary-test ()
  (clear-modes)
  (let ((cv (defclass sum-canvas (mode) ()))
        (md (defclass sum-modifier (mode) ())))
    (let ((m (make-instance cv :name :sum-canvas :priority 0)))
      (add-mode m))     ; default mode-active-p returns nil = never
    (let ((m (make-instance md :name :sum-modifier :priority 5)))
      (defmethod mode-active-p ((m sum-modifier) (sum live-summary))
        (plusp (n-modifier sum)))
      (add-mode m))))

(test mode-guard-priority-and-transition
  (install-mode-priority-test)
  (setf *entered* nil *exited* nil)
  (let ((s (make-instance 'live-summary :n-modifier 1))
        (s10 (make-instance 'live-summary :n-modifier 10)))
    (update-modes s)
    (is (eq :pri-hi (current-mode-name)))
    (is (equal '(:hi) *entered*))
    (update-modes s)                      ; same guard, no re-enter
    (is (equal '(:hi) *entered*))
    (setf *entered* nil)
    (update-modes s10)                    ; hi fails, low wins
    (is (eq :pri-low (current-mode-name)))
    (is (equal '(:hi) *exited*))))

(test mode-guard-on-summary
  (install-mode-summary-test)
  (let ((s1 (make-instance 'live-summary :n-modifier 1))
        (s0 (make-instance 'live-summary :n-modifier 0)))
    (update-modes s1)
    (is (eq :sum-modifier (current-mode-name)))
    (update-modes s0)
    (is (null (current-mode-name)))))     ; nothing active (canvas-mode guard = nil)

;;; ============================================================
;;; Device model: summarize produces structured modifiers
;;; ============================================================

(defun %mk-session (contacts)
  "CONTACTS = list of (id x y zone-kind) where zone-kind is :mod (edge/corner)
   or :canvas. Builds an input-session with those active strokes."
  (let ((s (make-input-session :width 960 :height 600)))
    (dolist (c contacts)
      (destructuring-bind (id x y kind) c
        (declare (ignore kind))
        (setf (gethash id (active-strokes s))
              (make-stroke :points (list (make-point :x (df x) :y (df y) :t 0))
                           :finger id :start 0 :end 0))))
    s))

(test device-summarize-laptop
  (let* ((dev (make-instance 'laptop-device))
         (s (%mk-session '((:m 5 595 :mod)        ; SW corner = modifier
                          (:c 480 300 :canvas))))) ; canvas finger
    (let ((summary (summarize dev s)))
      (is (= 1 (n-modifier summary)))
      (is (= 1 (n-canvas summary)))
      ;; modifier is described structurally, not pre-flattened
      (is (equal '((:screen . :corner-system)) (modifiers summary)))
      (is (equal '(:corner-system) (modifier-zones summary))))))

(test device-summarize-canvas-only
  (let* ((dev (make-instance 'laptop-device))
         (s (%mk-session '((:c1 480 300 :canvas) (:c2 500 320 :canvas)))))
    (let ((summary (summarize dev s)))
      (is (zerop (n-modifier summary)))
      (is (= 2 (n-canvas summary)))
      (is (null (modifiers summary))))))

(defun run () (run! 'touchtoy-runtime-tests))
(defun run-tests () (run))
