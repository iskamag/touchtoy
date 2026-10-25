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
(defvar *entered* nil)
(defvar *exited* nil)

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
              (make-stroke :points (list (make-point :x (df x) :y (df y) :time 0))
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


(test context-redefinition-preserves-rules
  (let ((c (defcontext :reloadable)))
    (register-rule 'reload-rule c '(:dot) (lambda (g) (declare (ignore g))))
    (is (eq c (defcontext :reloadable :doc "updated")))
    (is (= 1 (length (context-rules c))))
    (signals error (ensure-context :reloadable :parent c))))


(test child-rules-shadow-parent
  (defcontext :precedence-parent)
  (defcontext :precedence-child :parent :precedence-parent)
  (let ((hits nil))
    (register-rule 'same :precedence-parent '(:dot)
                   (lambda (g) (declare (ignore g)) (push :parent hits)))
    (register-rule 'same :precedence-child '(:dot)
                   (lambda (g) (declare (ignore g)) (push :child hits)))
    (reset-buffer)
    (feed-gesture (make-instance 'dot) :precedence-child)
    (is (equal '(:child) hits))))


(test sequence-fallback-preserves-order
  (clear-rules :sequence-test)
  (let ((hits nil))
    (register-rule 'one :sequence-test '(:line)
                   (lambda (g) (declare (ignore g)) (push :line hits)))
    (register-rule 'two :sequence-test '(:line :circle)
                   (lambda (&rest g) (declare (ignore g)) (push :combo hits)))
    (register-rule 'tap :sequence-test '(:dot)
                   (lambda (g) (declare (ignore g)) (push :dot hits)))
    (reset-buffer)
    (feed-gestures (list (make-instance 'line) (make-instance 'dot)) :sequence-test)
    (is (equal '(:dot :line) hits))
    (setf hits nil)
    (feed-gesture (make-instance 'line) :sequence-test)
    (is (null hits))
    (flush-buffer :sequence-test)
    (is (equal '(:line) hits))))


(test input-release-is-final-point-and-history-is-drained
  (let ((deliveries nil))
    (let ((s (make-input-session :on-resolve
                                 (lambda (tokens mods) (declare (ignore mods))
                                   (push tokens deliveries)))))
      (handle-down s :a 200 200 0)
      (handle-up s :a 400 200 100000)
      (is (eq :line (gesture-kind (first (first deliveries)))))
      (is (null (pending-strokes s)))
      (emit-now s)
      (is (= 1 (length deliveries)))
      (handle-down s :a 400 200 200000)
      (handle-up s :a 400 200 210000)
      (is (= 2 (length deliveries)))
      (is (eq :dot (gesture-kind (first (first deliveries))))))))


(test input-preserves-classifier-sequence
  (let* ((s (make-input-session))
         (points (loop for (x y) in '((200 200) (250 200) (300 200)
                                     (350 200) (350 250) (350 300) (350 350))
                       for time from 0 by 20000
                       collect (make-point :x (df x) :y (df y) :time time)))
         (stroke (make-stroke :points points :finger :a :start 0 :end 120000))
         (expected (mapcar #'gesture-direction (classify stroke))))
    (is (< 1 (length expected)))
    (setf (pending-strokes s) (list stroke))
    (emit-now s)
    (is (equal expected (mapcar #'gesture-direction (last-gesture s))))))


(test device-summary-keeps-all-modifier-zones
  (let ((s (%mk-session '((:a 5 5 :mod) (:b 5 595 :mod)))))
    (let ((summary (summarize (make-instance 'laptop-device) s)))
      (is (= 2 (length (modifiers summary))))
      (is (= 2 (length (modifier-zones summary)))))))


(test grace-period-drains-disjoint-strokes-in-order
  (let ((directions nil))
    (let ((s (make-input-session :group-grace 50000
               :on-resolve (lambda (tokens mods) (declare (ignore mods))
                             (push (gesture-direction (first tokens)) directions)))))
      (handle-down s :a 200 200 0)
      (handle-up s :a 400 200 100000)
      (handle-down s :a 400 200 110000)
      (handle-up s :a 200 200 210000)
      (maybe-emit s 270000)
      (is (equal '(:w :e) directions))
      (is (null (pending-strokes s))))))


(test capture-tool-retains-completed-strokes
  (uiop:with-temporary-file (:pathname path :type "sexp")
    (let ((app (make-instance 'touchtoy::capture-app :path path)))
      (setf (touchtoy::session app) (touchtoy::%make-capture-session app))
      (let ((session (touchtoy::session app)))
        (handle-down session :a 200 200 0)
        (handle-up session :a 400 200 100000)
        (handle-down session :a 400 200 200000)
        (handle-up session :a 200 200 300000)
        (is (= 2 (length (history session))))
        (is (= 2 (length (touchtoy::%read-strokes path)))))
      (touchtoy::capture-flush app)
      (is (= 2 (length (touchtoy::%read-strokes path)))))))


(test bounded-history-does-not-drop-pending-grace-groups
  (let ((deliveries 0))
    (let ((session (make-input-session :history-limit 1 :group-grace 50000
                     :on-resolve (lambda (tokens mods) (declare (ignore tokens mods)) (incf deliveries)))))
      (dotimes (i 3)
        (handle-down session :a 200 200 (* i 20000))
        (handle-up session :a 200 200 (+ (* i 20000) 10000)))
      (maybe-emit session 100000)
      (is (= 3 deliveries))
      (is (= 1 (length (history session)))))))

(test single-touch-uses-complete-frames
  (let* ((session (make-input-session))
         (source (make-instance 'touchtoy::touchpad-source :fd -1 :session session
                                :window-w 1024 :window-h 1024)))
    (flet ((event (type code value time)
             (touchtoy::handle-event source type code value 0 time)))
      (event touchtoy::+ev-key+ touchtoy::+btn-touch+ 1 0)
      (is (zerop (hash-table-count (active-captures session))))
      (event touchtoy::+ev-abs+ touchtoy::+abs-x+ 400 0)
      (event touchtoy::+ev-abs+ touchtoy::+abs-y+ 300 0)
      (event touchtoy::+ev-sync+ touchtoy::+syn-report+ 0 0)
      (let ((point (first (stroke-points (gethash 0 (active-captures session))))))
        (is (= 400 (point-x point)))
        (is (= 300 (point-y point))))
      (event touchtoy::+ev-abs+ touchtoy::+abs-x+ 500 10000)
      (event touchtoy::+ev-abs+ touchtoy::+abs-y+ 350 10000)
      (event touchtoy::+ev-sync+ touchtoy::+syn-report+ 0 10000)
      (event touchtoy::+ev-key+ touchtoy::+btn-touch+ 0 20000)
      (event touchtoy::+ev-sync+ touchtoy::+syn-report+ 0 20000)
      (is (zerop (hash-table-count (active-captures session))))
      (is (= 1 (length (history session))))
      (let ((points (stroke-points (first (history session)))))
        (is (equal '(400.0d0 500.0d0 500.0d0) (mapcar #'point-x points)))
        (is (equal '(300.0d0 350.0d0 350.0d0) (mapcar #'point-y points)))))))
