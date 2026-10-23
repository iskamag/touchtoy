;; Headless tests for the morphic math, tree, transforms, and SDF model.
;; Loads touchtoy-morphic, then runs. No GL needed.
(require :asdf)
(asdf:load-system :fiveam)
;; load the morphic system
(asdf:load-system :touchtoy-morphic)

(defpackage #:touchtoy-morphic-tests
  (:use #:cl #:fiveam #:touchtoy-morphic)
  ;; morphic's fill/text/color/background/accessors shadow the CL ones; pull
  ;; morphic's versions in explicitly to avoid the CL conflict (don't shadow
  ;; them here, since we WANT morphic's accessors).
  (:shadowing-import-from #:touchtoy-morphic #:fill #:text #:color #:background)
  (:shadow #:run)  ; fiveam also exports run
  (:import-from #:org.shirakumo.fraf.math #:vec #:vec3 #:vx #:vy #:vz)
  (:import-from #:touchtoy-morphic #:build-inspector
                #:slot-editor-slot-name #:slot-editor-target
                #:panel-morph #:*focus-preview* #:halo-for)
  (:export #:run #:run-tests))

(in-package #:touchtoy-morphic-tests)

(def-suite* touchtoy-morphic-tests)

(defun ≈ (a b &optional (eps 1.0d-4))
  (<= (abs (- a b)) eps))

;;; ============================================================
;;; Rectangles
;;; ============================================================

(test rect-contains
  (let ((r (make-rect 10 20 100 50)))
    (is (rect-contains-p r 10 20))        ; top-left inclusive
    (is (rect-contains-p r 50 45))        ; interior
    (is (not (rect-contains-p r 110 20))) ; right edge exclusive
    (is (not (rect-contains-p r 50 70)))  ; below
    (is (not (rect-contains-p r 9 20))))) ; left of

(test rect-intersect/union
  (let ((a (make-rect 0 0 10 10)) (b (make-rect 5 5 10 10)))
    (is (equalp (rect-intersect a b) (make-rect 5 5 5 5)))
    (is (equalp (rect-union a b) (make-rect 0 0 15 15)))
    (is (null (rect-intersect a (make-rect 100 100 5 5)))))) ; disjoint

;;; ============================================================
;;; Transforms: forward + inverse, identity, composition
;;; ============================================================

(test transform-identity
  (let ((tr (identity-transform)))
    (multiple-value-bind (wx wy) (apply-transform-to-point tr 5 7)
      (is (≈ wx 5.0d0))
      (is (≈ wy 7.0d0)))))

(test transform-translate
  (let ((tr (make-transform :translate (vec 10 20))))
    (multiple-value-bind (wx wy) (apply-transform-to-point tr 0 0)
      (is (≈ wx 10.0d0))
      (is (≈ wy 20.0d0)))))

(test transform-rotate-90
  ;; +Y is DOWN (screen convention), so +θ rotates clockwise on screen.
  ;; Rotating (1,0) by +90° lands at (0,-1).
  (let ((tr (make-transform :rotate (/ pi 2))))
    (multiple-value-bind (wx wy) (apply-transform-to-point tr 1 0)
      (is (≈ wx 0.0d0 1.0d-3))
      (is (≈ wy -1.0d0 1.0d-3)))))

(test transform-scale
  (let ((tr (make-transform :scale (vec 2 3))))
    (multiple-value-bind (wx wy) (apply-transform-to-point tr 5 4)
      (is (≈ wx 10.0d0))
      (is (≈ wy 12.0d0)))))

(test transform-point-into-roundtrip
  ;; apply then invert = identity (translate + rotate + scale together)
  (let* ((tr (make-transform :translate (vec 30 40) :rotate 0.7 :scale (vec 2 3)))
         (wx 11.0d0) (wy 22.0d0))
    (multiple-value-bind (sx sy) (apply-transform-to-point tr wx wy)
      (multiple-value-bind (rx ry) (transform-point-into tr sx sy)
        (is (≈ rx wx 1.0d-3))
        (is (≈ ry wy 1.0d-3))))))

;;; ============================================================
;;; Morph tree: add/remove/reparent, hit-testing
;;; ============================================================

(test tree-add-remove-reparent
  (let ((parent (make-instance 'morph))
        (child (make-instance 'morph :bounds (make-rect 0 0 10 10)))
        (other (make-instance 'morph)))
    (add-submorph parent child)
    (is (eq (owner child) parent))
    (is (equal (submorphs parent) (list child)))
    ;; reparent
    (add-submorph other child)
    (is (eq (owner child) other))
    (is (null (submorphs parent)))
    (is (equal (submorphs other) (list child)))
    ;; remove
    (remove-from-owner child)
    (is (null (owner child)))
    (is (null (submorphs other)))))

(test frontmost-hit-test
  ;; two children of parent; the frontmost (last) wins at an overlap.
  ;; bounds are in parent's local space; child transforms are identity here.
  (let* ((parent (make-instance 'morph :bounds (make-rect 0 0 100 100)))
         (back (make-instance 'morph :bounds (make-rect 0 0 50 50)))
         (front (make-instance 'morph :bounds (make-rect 0 0 50 50))))
    (add-submorph parent back)
    (add-submorph parent front)
    (is (eq (frontmost-at parent 10 10) front))    ; front wins
    (is (eq (frontmost-at parent 60 60) parent)))) ; outside both -> parent

(test frontmost-descends-into-children
  (let* ((world (make-instance 'morph :bounds (make-rect 0 0 200 200)))
         (panel (make-instance 'morph :bounds (make-rect 10 10 100 100)))
         (button (make-instance 'morph :bounds (make-rect 20 20 30 30))))
    (add-submorph world panel)
    (add-submorph panel button)
    ;; child (20,20) is relative to panel (10,10).
    (is (eq (frontmost-at world 35 35) button))
    (is (eq (frontmost-at world 25 25) panel))
    ;; click inside panel but outside button
    (is (eq (frontmost-at world 50 80) panel))))

;;; ============================================================
;;; Layout morphs: column/row arrange their children
;;; ============================================================

(test column-layout-stacks-vertically
  (let ((col (make-instance 'column-layout :bounds (make-rect 0 0 100 0)))
        (a (make-instance 'morph :bounds (make-rect 0 0 10 30)))
        (b (make-instance 'morph :bounds (make-rect 0 0 10 20))))
    (add-submorph col a)
    (add-submorph col b)
    (layout col (bounds col))
    (is (≈ (rect-y (bounds a)) (padding col)))
    (is (≈ (rect-y (bounds b)) (+ (rect-h (bounds a)) (spacing col) (padding col))))))

(test row-layout-stacks-horizontally
  (let ((row (make-instance 'row-layout :bounds (make-rect 0 0 0 24)))
        (a (make-instance 'morph :bounds (make-rect 0 0 40 24)))
        (b (make-instance 'morph :bounds (make-rect 0 0 60 24))))
    (add-submorph row a)
    (add-submorph row b)
    (layout row (bounds row))
    (is (≈ (rect-x (bounds a)) (padding row)))
    (is (≈ (rect-x (bounds b)) (+ (rect-w (bounds a)) (spacing row) (padding row))))))

;;; ============================================================
;;; SDF model: leaves, CSG, smooth blends, the sphere tracer
;;; ============================================================

(test sdf-sphere-distance
  (let ((s (make-instance 'sdf-sphere :radius 1.0d0)))
    ;; at center -> -radius (inside)
    (is (≈ (sd s 0 0 0) -1.0d0))
    ;; on surface (2 units along x, radius 1) -> +1
    (is (≈ (sd s 2 0 0) 1.0d0))))

(test sdf-box-distance
  (let ((b (make-instance 'sdf-box :half (vec3 1 1 1))))
    ;; center inside -> -1 (half-size)
    (is (≈ (sd b 0 0 0) -1.0d0))
    ;; outside at (2,0,0) -> +1
    (is (≈ (sd b 2 0 0) 1.0d0))))

(test sdf-torus-distance
  ;; a point on the tube ring at (major+minor, 0, 0): on surface -> ~0
  (let ((tor (make-instance 'sdf-torus :major 2.0d0 :minor 0.5d0)))
    (is (≈ (sd tor 2.5d0 0.0d0 0.0d0) 0.0d0 1.0d-3))))

(test sdf-union-is-min
  (let* ((s1 (make-instance 'sdf-sphere :radius 1.0d0))
         (s2 (make-instance 'sdf-sphere :radius 1.0d0))
         (u (make-instance 'sdf-union :a s1 :b s2)))
    ;; union = min of the two
    (is (≈ (sd u 0 0 0) -1.0d0))
    ;; offset one sphere; union at the gap should track the min
    (let* ((s3 (make-instance 'sdf-sphere :radius 1.0d0))
           (s4 (make-instance 'sdf-translate :offset (vec3 5 0 0)
                              :field (make-instance 'sdf-sphere :radius 1.0d0)))
           (u2 (make-instance 'sdf-union :a s3 :b s4)))
      (declare (ignore s3))
      (is (≈ (sd u2 5 0 0) -1.0d0)))))   ; inside the translated sphere

(test sdf-smooth-union
  ;; The polynomial smin dips below min(a,b) by up to k/4 at coincidence
  ;; (iquilezles). So smin(x,x,k) ~ x - k/4, NOT exactly x.
  (let ((k 0.3d0))
    (is (≈ (smin -1.0d0 -1.0d0 k) (- -1.0d0 (/ k 4.0d0)) 1.0d-2)))
  (let* ((a (make-instance 'sdf-sphere :radius 1.0d0))
         (b (make-instance 'sdf-translate :offset (vec3 1.5 0 0)
                           :field (make-instance 'sdf-sphere :radius 1.0d0)))
         (u (make-instance 'sdf-smooth-union :a a :b b :k 0.5d0)))
    ;; between the two spheres the smooth union should be < min (softer)
    (let ((hard (min (sd a 0.75d0 0 0) (sd b 0.75d0 0 0)))
          (soft (sd u 0.75d0 0 0)))
      (is (< soft hard)))))   ; smooth blend is inside where hard union is on surface

(test sdf-subtract
  (let* ((big (make-instance 'sdf-sphere :radius 2.0d0))
         (hole (make-instance 'sdf-sphere :radius 1.0d0))
         (sub (make-instance 'sdf-subtract :a big :b hole)))
    ;; at center: big is -2, hole is -1; subtract = max(-2, -(-1)) = max(-2,1) = 1 (outside)
    (is (≈ (sd sub 0 0 0) 1.0d0))
    ;; at (1.5,0,0): big is -0.5, hole is +0.5; subtract = max(-0.5, -0.5) = -0.5 (inside)
    (is (≈ (sd sub 1.5d0 0 0) -0.5d0 1.0d-3))))

(test trace-ray-hits-sphere
  ;; ray from (0,0,5) toward -z should hit a unit sphere at origin
  (let ((sphere (make-instance 'sdf-sphere :radius 1.0d0)))
    (multiple-value-bind (hit dist steps)
        (trace-ray sphere 0.0d0 0.0d0 5.0d0 0.0d0 0.0d0 -1.0d0)
      (declare (ignore steps))
      (is-true hit)
      (is (≈ dist 4.0d0 1.0d-2)))))   ; traveled 5-1=4 to reach surface

(test trace-ray-misses
  (let ((sphere (make-instance 'sdf-sphere :radius 1.0d0)))
    ;; ray far off to the side
    (multiple-value-bind (hit)
        (trace-ray sphere 10.0d0 10.0d0 5.0d0 0.0d0 0.0d0 -1.0d0
                   :max-dist 20.0d0 :max-steps 32)
      (is-false hit))))

;;; ============================================================
;;; Inspector builds from a target's slots (self-application)
;;; ============================================================

(test clamp-takes-value-first-not-trial-order
  ;; MORPHIC:CLAMP is (value low high). TRIAL:CLAMP is (low mid high); calling
  ;; it with value-first silently returns wrong bounds and corrupts every
  ;; index/page computation (inspector nav, listener line clamp, browser paging).
  (is (= 4 (touchtoy-morphic::clamp 5 0 4)))
  (is (= 0 (touchtoy-morphic::clamp -1 0 4)))
  (is (= 2 (touchtoy-morphic::clamp 2 0 4)))
  (is (= 0 (touchtoy-morphic::clamp 1 0 0))))

(test inspector-navigates-a-vector-without-erroring
  ;; Regression: inspecting a vec (a structure-object) and stepping the field
  ;; selection used to signal "NIL is not of type NUMBER" because (nth (clamp
  ;; index 0 0) rows) got a bad index from trial's clamp.
  (let* ((v (vec 1 2 3 4))
         (inspector (build-inspector (make-instance 'inspector-morph :target v))))
    (is (= 1 (object-field-count v)))
    (is (not (null (touchtoy-morphic::inspector-rows inspector))))
    (is (eq v (inspector-target (progn (touchtoy-morphic::inspector-select-relative inspector 1) inspector))))))

(test inspector-introspects-slots
  (let* ((target (make-instance 'morph :bounds (make-rect 1 2 3 4)))
         (insp (make-instance 'inspector-morph :target target)))
    (build-inspector insp)
    ;; should have a header + at least one slot-editor for BOUNDS
    (is (some (lambda (c) (typep c 'slot-editor-morph)) (submorphs insp)))
    (is (some (lambda (c) (and (typep c 'slot-editor-morph)
                               (eq (slot-editor-slot-name c) 'bounds)))
              (submorphs insp)))))

;;; ============================================================
;;; Recording canvas captures paint-on
;;; ============================================================

(test record-canvas-captures-rect
  (let ((c (make-record-canvas))
        (m (make-instance 'rectangle-morph :bounds (make-rect 10 20 30 40)
                          :fill (vec 1 0 0 1))))
    (canvas-begin c)
    (paint-on m c)
    (canvas-end c)
    (is (= 1 (length (canvas-commands c))))
    (is (eq (first (first (canvas-commands c))) :rect))))

(defun run ()
  "Run the morphic test suite and print results."
  (let ((*package* (find-package :touchtoy-morphic-tests)))
    (run! 'touchtoy-morphic-tests)))

(defun run-tests ()
  "Alias for RUN."
  (run))


(test tree-rejects-cycles-and-handles-index-on-empty
  (let ((parent (make-instance 'morph)) (child (make-instance 'morph)))
    (add-submorph parent child :index 5)
    (is (eq parent (owner child)))
    (signals error (add-submorph child parent))
    (signals error (add-submorph parent parent))
    (is (null (owner parent)))))


(test nested-hit-testing-and-transforms
  (let ((root (make-instance 'morph :bounds (make-rect 0 0 800 600)))
        (panel (make-instance 'morph :bounds (make-rect 200 100 300 300)
                                    :transform (make-transform :scale (vec 2 2))))
        (button (make-instance 'morph :bounds (make-rect 10 20 50 30))))
    (add-submorph root panel)
    (add-submorph panel button)
    (is (eq button (frontmost-at root 230 150)))
    (is (eq panel (frontmost-at root 205 105)))
    (multiple-value-bind (x y) (touchtoy-morphic::morph-to-world button 5 5)
      (is (≈ x 230)) (is (≈ y 150))
      (multiple-value-bind (lx ly) (touchtoy-morphic::world-to-morph button x y)
        (is (≈ lx 5)) (is (≈ ly 5))))))


(test halo-is-non-interactive-chrome
  ;; The halo is pure chrome: it must not intercept input at all, and must
  ;; not cover the target's centre. (Selection is by flicking, not tapping.)
  (let* ((root (make-instance 'morph :bounds (make-rect 0 0 500 500)))
         (target (make-instance 'morph :bounds (make-rect 100 100 100 100))))
    (add-submorph root target)
    (let ((halo (halo-for target)))
      (is (eq target (frontmost-at root 120 120)))       ; centre: the target
      (is (eq target (frontmost-at root 100 120)))       ; on the rim: still the target
      (is (eq target (frontmost-at root 150 100)))       ; top rim, no grip
      (dismiss-halo halo))))

(test source-evaluates-against-live-receiver
  (let* ((target (make-instance 'morph))
         (source (format nil "(setf (rect-w (bounds *receiver*)) 42)~%*receiver*"))
         (code (make-instance 'code-morph :text source :receiver target)))
    (select-code code 0 (length source))
    (let ((result (evaluate-code code)))
      (is (null (evaluation-condition result)))
      (is (eq target (first (evaluation-values result))))
      (is (eq target (evaluation-receiver result)))
      (is (= 42 (rect-w (bounds target))))
      (is (string= source (text code))))))

(test source-keeps-values-output-and-reader-errors
  (let ((code (make-instance 'code-morph :text "(format t \"hello\") (values nil (list 1 2))")))
    (let ((result (evaluate-code code)))
      (is (equal '(nil (1 2)) (evaluation-values result)))
      (is (string= "hello" (evaluation-output result))))
    (setf (text code) "(")
    (let ((result (evaluate-code code)))
      (is (typep (evaluation-condition result) 'end-of-file))
      (is (string= "(" (text code))))))

(defvar *test-binding* :outside)
(test source-package-and-dynamic-binding
  (let* ((code (make-instance 'code-morph :package (find-package :touchtoy-morphic-tests)
                 :text "(list *test-binding* 'rect-x)"
                 :bindings (list (list '*test-binding* :inside))))
         (result (evaluate-code code)))
    (is (equal '((:inside rect-x)) (evaluation-values result)))
    (is (eq :outside *test-binding*))))

(test source-selection-and-multiline-editing
  (let ((code (make-instance 'code-morph :text (format nil "(+ 1 2)~%(+ 4 5)"))))
    (select-code code 8 15)
    (is (equal '(9) (evaluation-values (evaluate-code code))))
    (handle code (make-instance 'text-input-event :string "*receiver*"))
    (is (string= (format nil "(+ 1 2)~%*receiver*") (text code)))
    (handle code (make-instance 'keyboard-event :key :enter :modifiers nil))
    (handle code (make-instance 'text-input-event :string "q"))
    (is (string= (format nil "(+ 1 2)~%*receiver*~%q") (text code)))
    (is (= 1 (length (code-evaluations code))))))

(test inspector-follows-identity-and-stores-objects
  (let* ((nested (list :first)) (target (vector nested))
         (inspector (build-inspector (make-instance 'inspector-morph :target target)))
         (row (first (touchtoy-morphic::inspector-rows inspector))))
    (is (= 2 (length (submorphs row))))
    (is (eq nested (slot-editor-value row)))
    (touchtoy-morphic::select-inspector-field inspector row)
    (touchtoy-morphic::inspector-edit-field inspector)
    (is (string= "*value*" (text (touchtoy-morphic::inspector-editor inspector))))
    (touchtoy-morphic::inspector-store-field inspector)
    (is (eq nested (aref target 0)))
    (touchtoy-morphic::inspector-navigate inspector nested)
    (is (eq nested (inspector-target inspector)))
    (is (eq nested (code-receiver (touchtoy-morphic::inspector-editor inspector))))
    (is (eq target (first (touchtoy-morphic::inspector-history inspector))))))

(defclass live-test-morph (morph) ())
(defmethod live-test-value ((m live-test-morph)) 10)
(test method-edit-changes-existing-object
  (let* ((target (make-instance 'live-test-morph))
         (browser (make-instance 'method-browser-morph :receiver target))
         (code (browser-editor browser))
         (source "(defmethod touchtoy-morphic-tests::live-test-value ((m touchtoy-morphic-tests::live-test-morph)) 27)"))
    (setf (text code) source)
    (let ((method (accept-method browser)))
      (is (not (null method)))
      (is (= 27 (live-test-value target)))
      (is (string= source (touchtoy-morphic::method-source method))))
    (setf (text code) "(defmethod")
    (is (null (accept-method browser)))
    (is (= 27 (live-test-value target)))))

(test method-browser-recovers-checkout-source
  (let ((method (find-method #'touchtoy-morphic::gesture-context nil (list (find-class 'touchtoy-morphic::tool-morph)))))
    (multiple-value-bind (source package) (touchtoy-morphic::method-source method)
      (is (search "defmethod" source))
      (is (eq (find-package :touchtoy-morphic) package)))))

(defun test-world () (make-instance 'world-morph :try-touchpad nil))

(test first-multitouch-frame-routes-to-canvas
  ;; BTN_TOUCH is first in a Linux touch frame, before MT identification.
  ;; Also cover nonzero slots, where a phantom slot-zero contact could survive.
  (dolist (slot '(0 2))
    (let* ((world (test-world)) (session (world-session world))
           (source (make-instance 'touchtoy::touchpad-source :fd -1 :session session
                                  :window-w 960 :window-h 600)))
      (flet ((event (type code value time)
               (touchtoy::handle-event source type code value 0 time)))
        (event touchtoy::+ev-key+ touchtoy::+btn-touch+ 1 0)
        (event touchtoy::+ev-abs+ touchtoy::+abs-mt-slot+ slot 0)
        (event touchtoy::+ev-abs+ touchtoy::+abs-mt-tracking-id+ 1 0)
        (event touchtoy::+ev-abs+ touchtoy::+abs-mt-position-x+ 512 0)
        (event touchtoy::+ev-abs+ touchtoy::+abs-mt-position-y+ 512 0)
        (event touchtoy::+ev-sync+ touchtoy::+syn-report+ 0 0)
        (is (= 1 (hash-table-count (touchtoy:active-captures session))))
        (is (eq :normal (touchtoy-morphic::world-gesture-mode world)))
        (is (eq :morphic (touchtoy-morphic::dispatch-context world)))
        (event touchtoy::+ev-key+ touchtoy::+btn-touch+ 0 10000)
        (event touchtoy::+ev-abs+ touchtoy::+abs-mt-tracking-id+ -1 10000)
        (event touchtoy::+ev-sync+ touchtoy::+syn-report+ 0 10000)
        (is (zerop (hash-table-count (touchtoy:active-captures session))))
        (is (= 1 (length (touchtoy:history session))))))))

(test returning-to-focus-deadzone-stops-walking
  (let* ((world (test-world)) (session (world-session world))
         (left (make-instance 'panel-morph :bounds (make-rect 100 200 120 120)))
         (right (make-instance 'panel-morph :bounds (make-rect 640 200 120 120)))
         (touchtoy-morphic::*focus-walk-elapsed* 0.0d0))
    (unwind-protect
         (progn
           (add-submorph world left) (add-submorph world right)
           (focus-morph world left)
           (touchtoy:handle-down session :mod-a 5 595 0)
           (touchtoy:handle-down session :mod-b 5 300 0)
           (touchtoy:handle-down session :canvas 300 300 0)
           (touchtoy:handle-move session :canvas 400 300 10000)
           (is (eq right touchtoy-morphic::*focus-preview*))
           (touchtoy:handle-move session :canvas 300 300 20000)
           (is (eq left touchtoy-morphic::*focus-preview*))
           (is (null touchtoy-morphic::*focus-walk-dir*))
           (setf touchtoy-morphic::*focus-walk-elapsed* 1.0d0)
           (touchtoy-morphic::update-world-input world)
           (is (eq left (world-selected world)))
           (touchtoy:handle-up session :canvas 300 300 30000)
           (is (eq left (world-selected world))))
      (touchtoy-morphic::cancel-world-input world)
      (dismiss-halo))))

(test print-it-preserves-complete-values
  (let* ((source "(values (make-list 10 :initial-element 1) (make-string 100 :initial-element #\\x) (list (list (list 42))))")
         (code (make-instance 'code-morph :text source)))
    (select-code code 0 (length source))
    (let* ((*print-length* 2) (*print-level* 1)
           (record (evaluate-code code :action :print))
           (printed (touchtoy-morphic::selected-code code)))
      (is (null (evaluation-condition record)))
      (is (equal (evaluation-values record)
                 (with-input-from-string (stream printed)
                   (loop with eof = (gensym) for value = (read stream nil eof)
                         until (eq value eof) collect value)))))))

(test directional-focus-commits-the-flicked-window
  (let* ((*world* (test-world)) (*selected* nil)
         (session (world-session *world*))
         (left (make-instance 'panel-morph :bounds (make-rect 100 200 120 120)))
         (right (make-instance 'panel-morph :bounds (make-rect 640 200 120 120))))
    (add-submorph *world* left)
    (add-submorph *world* right)
    ;; Modifier held (Alt): one canvas contact at screen centre, flicked right
    ;; of the screen centre anchor, commits the window to the right.
    (setf (touchtoy-morphic::world-modifier-held *world*) t)
    (touchtoy:handle-down session :a 480 300 0)
    (touchtoy:handle-move session :a 600 300 10000)
    (is (eq right *focus-preview*))
    (is (null (world-selected *world*)))      ; preview does not commit
    (touchtoy:handle-up session :a 600 300 20000)
    (is (eq right (world-selected *world*)))
    ;; A dot cancels: the committed focus is unchanged.
    (touchtoy:handle-down session :a 480 300 30000)
    (touchtoy:handle-up session :a 480 300 40000)
    (is (eq right (world-selected *world*)))
    (dismiss-halo)))

(test focus-anchor-is-the-focused-window-centre
  (let* ((*world* (test-world)) (*selected* nil)
         (session (world-session *world*))
         (left (make-instance 'panel-morph :bounds (make-rect 100 200 120 120)))
         (right (make-instance 'panel-morph :bounds (make-rect 640 200 120 120))))
    (add-submorph *world* left)
    (add-submorph *world* right)
    (focus-morph *world* left)
    (setf (touchtoy-morphic::world-modifier-held *world*) t)
    ;; Flick right of LEFT's centre (~160,260): the anchor is the focused
    ;; window, not the screen centre, so RIGHT (640+) is picked.
    (touchtoy:handle-down session :a 260 260 0)
    (touchtoy:handle-move session :a 500 260 10000)
    (is (eq right *focus-preview*))
    (touchtoy:handle-up session :a 500 260 20000)
    (is (eq right (world-selected *world*)))
    (dismiss-halo)))

(test pick-directional-window-scores-angle-then-distance
  (let* ((near (make-instance 'panel-morph))
         (far (make-instance 'panel-morph))
         (off (make-instance 'panel-morph))
         (behind (make-instance 'panel-morph)))
    ;; Directly right but far, 40° off but near, and one behind the flick.
    (let ((candidates (list (cons far (list 1000.0d0 0.0d0))
                            (cons off (list 76.6d0 64.3d0))
                            (cons behind (list -500.0d0 0.0d0)))))
      ;; Straight right: FAR (on-axis) beats OFF (40° off) despite the distance.
      (is (eq far (touchtoy-morphic::pick-directional-window
                   0.0d0 0.0d0 1.0d0 0.0d0 candidates)))
      ;; NE: OFF (45°) is now the on-axis choice.
      (is (eq off (touchtoy-morphic::pick-directional-window
                   0.0d0 0.0d0 0.7071d0 0.7071d0 candidates)))
      ;; Left: BEHIND is the only candidate that way.
      (is (eq behind (touchtoy-morphic::pick-directional-window
                      0.0d0 0.0d0 -1.0d0 0.0d0 candidates))))
    ;; An empty candidate set, and one whose only candidate is behind the
    ;; flick (outside the cone), both return NIL.
    (is (null (touchtoy-morphic::pick-directional-window 0.0d0 0.0d0 1.0d0 0.0d0 nil)))
    (is (null (touchtoy-morphic::pick-directional-window
               0.0d0 0.0d0 1.0d0 0.0d0 (list (cons near (list -100.0d0 0.0d0))))))))

(test directional-focus-only-window-morphs-are-focus-candidates
  (let* ((world (test-world))
         (panel (make-instance 'panel-morph :bounds (make-rect 0 0 50 50)))
         (plain (make-instance 'rectangle-morph :bounds (make-rect 0 0 50 50)))
         (label (make-instance 'text-morph :text "hi" :bounds (make-rect 0 0 50 20))))
    (add-submorph world panel) (add-submorph world plain) (add-submorph world label)
    (is (equal (list panel) (touchtoy-morphic::focus-windows world)))))

(test cat-transition-commits-the-preview
  (let* ((*world* (test-world)) (*selected* nil)
         (session (world-session *world*))
         (left (make-instance 'panel-morph :bounds (make-rect 100 200 120 120)))
         (right (make-instance 'panel-morph :bounds (make-rect 640 200 120 120))))
    (add-submorph *world* left)
    (add-submorph *world* right)
    (setf (touchtoy-morphic::world-modifier-held *world*) t)
    (touchtoy:handle-down session :a 480 300 0)
    (touchtoy:handle-move session :a 600 300 10000)
    (is (eq right *focus-preview*))
    ;; The modifier hand lifts while the flicking finger is still down.
    (setf (touchtoy-morphic::world-modifier-held *world*) nil)
    (touchtoy:handle-up session :a 600 300 20000)
    (is (eq right (world-selected *world*)))
    (dismiss-halo)))

(test dot-keeps-the-current-focus-and-ghosts-are-cleaned-up
  (let* ((*world* (test-world)) (*selected* nil)
         (session (world-session *world*))
         (left (make-instance 'panel-morph :bounds (make-rect 100 200 120 120)))
         (right (make-instance 'panel-morph :bounds (make-rect 640 200 120 120))))
    (add-submorph *world* left)
    (add-submorph *world* right)
    (focus-morph *world* left)
    (setf (touchtoy-morphic::world-modifier-held *world*) t)
    ;; A dot (no movement): focus must stay on LEFT, and no ghost halos may
    ;; be left behind in the tree.
    (touchtoy:handle-down session :a 480 300 0)
    (touchtoy:handle-up session :a 480 300 1000)
    (is (eq left (world-selected *world*)))
    (is (null touchtoy-morphic::*ghost-halos*))
    (dismiss-halo)))

(test focus-uses-the-last-window-anchor-not-the-stale-selection
  (let* ((*world* (test-world)) (*selected* nil)
         (session (world-session *world*))
         (left (make-instance 'panel-morph :bounds (make-rect 100 200 120 120)))
         (right (make-instance 'panel-morph :bounds (make-rect 640 200 120 120))))
    (add-submorph *world* left)
    (add-submorph *world* right)
    ;; Left is the committed window; a tool/child has been selected on top of
    ;; it (a non-window). The next flick must anchor on LEFT, not the tool, so
    ;; a rightward flick still reaches RIGHT.
    (focus-morph *world* left)
    (let ((tool (make-instance 'touchtoy-morphic::tool-morph :bounds (make-rect 0 0 10 10))))
      (add-submorph *world* tool)
      (focus-morph *world* tool)
      (setf (touchtoy-morphic::world-modifier-held *world*) t)
      (touchtoy:handle-down session :a 260 260 0)
      (touchtoy:handle-move session :a 560 260 10000)
      (is (eq right *focus-preview*))
      (touchtoy:handle-up session :a 560 260 20000)
      (is (eq right (world-selected *world*))))
    (dismiss-halo)))

(test halo-rim-frames-without-covering-the-centre
  (let* ((root (make-instance 'morph :bounds (make-rect 0 0 500 500)))
         (target (make-instance 'morph :bounds (make-rect 100 100 100 100))))
    (add-submorph root target)
    (let* ((halo (halo-for target))
           (centre (frontmost-at root 150 150))
           (rim (frontmost-at root 130 100)))   ; top rim
      ;; The rim is pure chrome: hittable nowhere, centre still the target.
      (is (eq target centre))
      (is (eq target rim))
      (dismiss-halo))))

(test window-centre-is-the-true-screen-centre
  ;; MORPH-TO-WORLD already applies the window's bounds; passing a
  ;; bounds-relative centre added them twice. Assert the absolute value.
  (let* ((world (test-world))
         (panel (make-instance 'panel-morph :bounds (make-rect 100 200 120 120))))
    (add-submorph world panel)
    (multiple-value-bind (x y) (touchtoy-morphic::window-centre-screen world panel)
      (is (= 160 (round x)))
      (is (= 260 (round y))))))

(test closing-a-window-rehomes-to-the-last-focused-window
  (let* ((world (test-world))
         (a (make-instance 'panel-morph :bounds (make-rect 60 240 120 120)))
         (b (make-instance 'panel-morph :bounds (make-rect 400 240 120 120)))
         (tool (make-instance 'touchtoy-morphic::tool-morph :bounds (make-rect 760 240 200 200))))
    (add-submorph world a) (add-submorph world b) (add-submorph world tool)
    ;; Focus A, then the tool. Closing the tool must return focus to A.
    (focus-morph world a)
    (focus-morph world tool)
    (touchtoy-morphic::close-tool tool)
    (is (null (owner tool)))
    (is (eq a (world-selected world)))
    (dismiss-halo)))

(test closing-a-window-falls-back-to-the-nearest-window
  (let* ((world (test-world))
         (far (make-instance 'panel-morph :bounds (make-rect 60 240 120 120)))
         (near (make-instance 'panel-morph :bounds (make-rect 400 240 120 120)))
         (tool (make-instance 'touchtoy-morphic::tool-morph :bounds (make-rect 500 260 160 160))))
    (add-submorph world far) (add-submorph world near) (add-submorph world tool)
    ;; Nothing in the focus history (the tool was focused from nothing), so
    ;; closing it picks the window nearest the tool's centre: NEAR.
    (focus-morph world tool)
    (touchtoy-morphic::close-tool tool)
    (is (eq near (world-selected world)))
    (dismiss-halo)))

(test closing-an-unfocused-window-leaves-focus-alone
  (let* ((world (test-world))
         (a (make-instance 'panel-morph :bounds (make-rect 60 240 120 120)))
         (tool (make-instance 'touchtoy-morphic::tool-morph :bounds (make-rect 760 240 160 160))))
    (add-submorph world a) (add-submorph world tool)
    (focus-morph world a)
    (touchtoy-morphic::close-tool tool)
    (is (eq a (world-selected world)))
    (dismiss-halo)))

(test walk-focus-advances-and-eases-the-camera
  (let* ((world (test-world))
         (left (make-instance 'panel-morph :bounds (make-rect 100 200 120 120)))
         (right (make-instance 'panel-morph :bounds (make-rect 640 200 120 120))))
    (add-submorph world left)
    (add-submorph world right)
    (focus-morph world left)
    (let ((before (camera-x world)))
      (touchtoy-morphic::walk-focus world 1.0d0 0.0d0)
      (is (eq right (world-selected world)))
      ;; The camera eases toward the window: it moves, but not all the way in
      ;; one step (a glide, not a jump).
      (is (> (camera-x world) before))
      (is (< (camera-x world) 220.0d0)))
    (dismiss-halo)))

(test shell-corners-do-not-consume-canvas-language
  (let* ((*world* (test-world)) (*selected* nil) (hits 0)
         (gesture (make-instance 'touchtoy:half-scratch :inner (make-instance 'touchtoy:circle))))
    (touchtoy:register-rule 'ordinary-loop :morphic '((:half-scratch :inner :circle))
      (lambda (g) (declare (ignore g)) (incf hits)))
    (touchtoy-morphic::dispatch-from-gestures *world* (list gesture) nil)
    (is (= 1 hits))
    (is (null (submorphs *world*)))
    (setf (touchtoy-morphic::world-input-mode *world*) :corner-system)
    (touchtoy-morphic::dispatch-from-gestures *world* (list gesture) nil)
    (is (typep (world-selected *world*) 'listener-morph))
    (is (= 1 hits))
    (dismiss-halo)))

(test source-command-uses-focus-without-a-button-target
  (let* ((*world* (test-world)) (*selected* nil)
         (target (make-instance 'morph)) (listener (open-listener target))
         (code (listener-editor listener)))
    (setf (text code) "(setf (rect-w (bounds *receiver*)) 77)")
    (let ((session (world-session *world*)))
      (touchtoy:handle-down session :mouse 250 590 0)
      (touchtoy:handle-up session :mouse 450 590 100000))
    (is (= 77 (rect-w (bounds target))))
    (is (= 1 (length (code-evaluations code))))
    (is (string= "(setf (rect-w (bounds *receiver*)) 77)" (text code)))
    (dismiss-halo)))

(test keyboard-bridge-inserts-source-and-evaluates-selection
  (let* ((*world* (test-world)) (*selected* nil) (listener (open-listener nil))
         (code (listener-editor listener)))
    (select-code code 0 (length (text code)))
    (trial:handle (make-instance 'trial:text-entered :text "(values 3 4)" :replace nil) *world*)
    (trial:handle (make-instance 'trial:key-press :key :d :modifiers '(:control) :repeat nil) *world*)
    (is (equal '(3 4) (evaluation-values (first (code-evaluations code)))))
    (trial:handle (make-instance 'trial:key-press :key :left-alt :modifiers nil :repeat nil) *world*)
    (is (eq :canvas (touchtoy-morphic::world-gesture-mode *world*)))
    (trial:handle (make-instance 'trial:lose-focus) *world*)
    (is (null (touchtoy-morphic::world-modifier-held *world*)))
    (is (eq :normal (touchtoy-morphic::world-gesture-mode *world*)))
    (dismiss-halo)))

(test movement-pans-without-zoom-and-macro-zooms
  (let* ((world (test-world)) (session (world-session world)))
    (setf (touchtoy-morphic::world-modifier-held world) t)
    ;; Two canvas fingers: Movement. It pans but must NOT zoom.
    (touchtoy:handle-down session :a 300 300 0)
    (touchtoy:handle-down session :b 500 300 0)
    (touchtoy:handle-move session :b 600 300 10000)
    (is (eq :movement (touchtoy-morphic::world-gesture-mode world)))
    (is (= 1 (camera-zoom world)))
    (is (/= 0 (camera-x world)))
    (touchtoy-morphic::cancel-world-input world)
    ;; Three canvas fingers: Macro. It zooms.
    (setf (touchtoy-morphic::world-modifier-held world) t)
    (touchtoy:handle-down session :a 300 300 20000)
    (touchtoy:handle-down session :b 500 300 20000)
    (touchtoy:handle-down session :c 700 300 20000)
    (touchtoy:handle-move session :c 900 300 30000)
    (is (eq :macro (touchtoy-morphic::world-gesture-mode world)))
    (is (> (camera-zoom world) 1))
    (touchtoy-morphic::cancel-world-input world)
    (setf (touchtoy-morphic::world-mirror-edges world) t)
    (touchtoy:handle-down session :a 955 595 40000)
    (is (eq :corner-system (touchtoy-morphic::world-gesture-mode world)))
    (touchtoy-morphic::cancel-world-input world)))

(defun fling-test-world (&key (drift 0.5d0) (zoom 1.0d0) (release-time 20000))
  (let* ((world (test-world)) (session (world-session world)))
    (setf (world-pan-momentum world) drift (camera-zoom world) zoom
          (touchtoy-morphic::world-modifier-held world) t)
    (touchtoy:handle-down session :a 300 300 0)
    (touchtoy:handle-down session :b 500 300 0)
    (touchtoy:handle-move session :a 320 310 20000)
    (touchtoy:handle-up session :a 320 310 release-time)
    (touchtoy:handle-up session :b 500 300 release-time)
    world))

(test pan-momentum-runs-through-the-frame-handler
  (let* ((world (fling-test-world)) (before (camera-x world)))
    (trial:handle (make-instance 'trial:tick :dt 0.016d0 :tt 1.0d0 :fc 1) world)
    (is (< (camera-x world) before))
    (touchtoy-morphic::update-world-input world 220000)
    (let ((before (camera-x world)))
      (trial:handle (make-instance 'trial:tick :dt 0.016d0 :tt 1.016d0 :fc 2) world)
      (is (< (camera-x world) before)))))

(test pan-momentum-matches-driftwm-decay
  (let* ((world (fling-test-world :drift 0.5d0))
         (vx (touchtoy-morphic::world-pan-velocity-x world))
         (vy (touchtoy-morphic::world-pan-velocity-y world))
         (speed (sqrt (+ (* vx vx) (* vy vy))))
         (half-life (* 0.05d0 (sqrt 46.0d0)
                       (expt 0.28d0 (- 1.0d0 (min 1.0d0 (/ speed 2500.0d0))))))
         (decay (expt (min 0.995d0 (expt 0.5d0 (/ 1.0d0 (* 60 half-life)))) 1.2d0))
         (before (camera-x world)))
    (step-morph world 0.02d0)
    (is (≈ (+ before (* vx 0.02d0)) (camera-x world)))
    (is (≈ (* vx decay) (touchtoy-morphic::world-pan-velocity-x world)))))

(test pan-momentum-handles-device-timestamps-and-split-axes
  (let* ((world (test-world)) (session (world-session world)) (epoch 1700000000000000))
    (setf (world-pan-momentum world) 0.5d0
          (touchtoy-morphic::world-modifier-held world) t)
    (touchtoy:handle-down session :a 300 300 epoch)
    (touchtoy:handle-down session :b 500 300 epoch)
    (touchtoy:handle-move session :a 320 300 (+ epoch 20000))
    (touchtoy:handle-move session :a 320 310 (+ epoch 20000))
    (touchtoy-morphic::update-world-input world)
    (touchtoy:handle-up session :a 320 310 (+ epoch 20000))
    (touchtoy:handle-up session :b 500 300 (+ epoch 20000))
    (step-morph world 0.1d0)
    (let ((combined (fling-test-world)))
      (step-morph combined 0.1d0)
      (is (≈ (camera-x world) (camera-x combined)))
      (is (≈ (camera-y world) (camera-y combined))))))

(test pan-momentum-uses-the-whole-recent-motion
  (let* ((world (test-world)) (session (world-session world))
         (smooth (fling-test-world)))
    (setf (world-pan-momentum world) 0.5d0
          (touchtoy-morphic::world-modifier-held world) t)
    (touchtoy:handle-down session :a 300 300 0)
    (touchtoy:handle-down session :b 500 300 0)
    (touchtoy:handle-move session :a 319.8d0 309.9d0 10000)
    (touchtoy:handle-move session :a 320 310 20000)
    (touchtoy:handle-up session :a 320 310 20000)
    (touchtoy:handle-up session :b 500 300 20000)
    (step-morph world 0.02d0) (step-morph smooth 0.02d0)
    (is (≈ (camera-x world) (camera-x smooth)))
    (is (≈ (camera-y world) (camera-y smooth)))))

(test macro-pan-keeps-momentum-when-fingers-lift
  (let* ((world (test-world)) (session (world-session world)))
    (setf (touchtoy-morphic::world-modifier-held world) t)
    (touchtoy:handle-down session :a 300 300 0)
    (touchtoy:handle-down session :b 500 300 0)
    (touchtoy:handle-down session :c 700 300 0)
    (touchtoy:handle-move session :a 330 300 20000)
    (touchtoy:handle-move session :b 530 300 20000)
    (touchtoy:handle-move session :c 730 300 20000)
    (touchtoy:handle-up session :a 330 300 20000)
    (touchtoy:handle-up session :b 530 300 20000)
    (touchtoy:handle-up session :c 730 300 20000)
    (let ((before (camera-x world)))
      (step-morph world 0.1d0)
      (is (< (camera-x world) before)))))

(test pan-momentum-settings-and-zoom
  (dolist (setting '(nil 0))
    (let* ((world (fling-test-world :drift setting)) (before (camera-x world)))
      (step-morph world 0.1d0)
      (is (= before (camera-x world)))))
  (let ((short (fling-test-world :drift 0.1d0))
        (long (fling-test-world :drift 0.4d0))
        (zoomed (fling-test-world :drift 0.1d0 :zoom 2.0d0)))
    (step-morph short 0.01d0) (step-morph long 0.01d0) (step-morph zoomed 0.01d0)
    (is (≈ (camera-x short) (* 2 (camera-x zoomed))))
    (step-morph short 0.01d0) (step-morph long 0.01d0)
    (is (< (camera-x long) (camera-x short))))
  (let ((world (fling-test-world)))
    (dotimes (i 200) (step-morph world 0.02d0))
    (let ((before (camera-x world)))
      (step-morph world 1.0d0)
      (is (= before (camera-x world))))))

(test pan-momentum-stops-on-hold-new-touch-and-cancel
  (let* ((held (fling-test-world :release-time 200000)) (before (camera-x held)))
    (step-morph held 0.1d0)
    (is (= before (camera-x held))))
  (let* ((world (fling-test-world)) (before (camera-x world)))
    (touchtoy:handle-down (world-session world) :c 400 300 30000)
    (step-morph world 0.1d0)
    (is (= before (camera-x world))))
  (let* ((world (fling-test-world)) (before (camera-x world)))
    (touchtoy-morphic::cancel-world-input world)
    (step-morph world 0.1d0)
    (is (= before (camera-x world)))))

(test render-order-follows-tree-after-reparenting
  (let* ((root (make-instance 'morph)) (a (make-instance 'morph))
         (b (make-instance 'morph)) (child (make-instance 'morph))
         (pass (make-instance 'touchtoy-morphic::morphic-render-pass))
         (frame (vector (cons child nil) (cons b nil) (cons root nil) (cons a nil))))
    (add-submorph root a) (add-submorph root b) (add-submorph a child)
    (is (equal (list root a child b) (map 'list #'car (trial:sort-frame pass frame))))
    (add-submorph b child)
    (is (equal (list root a b child) (map 'list #'car (trial:sort-frame pass frame))))))

(test inspector-updates-values-without-replacing-editors
  (let* ((target (make-rect 0 0 30 40))
         (inspector (build-inspector (make-instance 'inspector-morph :target target)))
         (children (copy-list (submorphs inspector))))
    (setf (rect-w target) 99)
    (step-morph inspector 0.3)
    (is (equal children (submorphs inspector)))
    (is (some (lambda (row) (search "99" (text (touchtoy-morphic::slot-editor-value-morph row))))
              (touchtoy-morphic::inspector-rows inspector)))))

(test large-array-inspection-only-builds-visible-fields
  (let* ((array (make-array 10000 :initial-element nil))
         (inspector (make-instance 'inspector-morph :target array)))
    (is (= 10000 (object-field-count array)))
    (is (= 8 (length (object-fields array :start 9000 :limit 8))))
    (setf (touchtoy-morphic::inspector-page inspector) 2499)
    (build-inspector inspector)
    (is (= 4 (length (touchtoy-morphic::inspector-rows inspector))))
    (is (some (lambda (row) (= 9999 (slot-editor-slot-name row)))
              (touchtoy-morphic::inspector-rows inspector)))))

(test proportional-type-and-caret-use-the-same-metrics
  (is (> (touchtoy-morphic::text-width "WWW") (* 2 (touchtoy-morphic::text-width "iii"))))
  (let* ((code (make-instance 'code-morph :text "Wiii"))
         (x (touchtoy-morphic::text-width "W")))
    (select-code code 1 1)
    (is (≈ x (rect-x (bounds (touchtoy-morphic::code-caret code)))))
    (handle code (make-instance 'activation-event :position (vec (+ x 1) 12)))
    (is (= 1 (touchtoy-morphic::code-point code)))))

(test focused-inspector-gestures-navigate-and-edit-without-tapping-rows
  (let* ((*world* (test-world)) (*selected* nil)
         (array (vector :a :b :c :d (list :nested)))
         (inspector (inspect-morph array)))
    (focus-morph *world* (first (submorphs (first (touchtoy-morphic::inspector-rows inspector)))))
    (dotimes (i 4)
      (touchtoy-morphic::dispatch-from-gestures *world* (list (make-instance 'touchtoy:line :direction :s)) nil))
    (is (eq inspector (world-selected *world*)))
    (is (= 4 (touchtoy-morphic::inspector-index inspector)))
    (is (= 1 (touchtoy-morphic::inspector-page inspector)))
    (touchtoy-morphic::dispatch-from-gestures *world* (list (make-instance 'touchtoy:line :direction :e)) nil)
    (is (eq (aref array 4) (inspector-target inspector)))
    (touchtoy-morphic::dispatch-from-gestures *world* (list (make-instance 'touchtoy:line :direction :w)) nil)
    (is (eq array (inspector-target inspector)))
    (touchtoy-morphic::dispatch-from-gestures *world* (list (make-instance 'touchtoy:circle)) nil)
    (touchtoy-morphic::dispatch-from-gestures *world* (list (make-instance 'touchtoy:line :direction :e)) nil)
    (is (typep (world-selected *world*) 'code-morph))
    (setf (text (world-selected *world*)) ":changed")
    (touchtoy-morphic::dispatch-from-gestures *world*
      (list (make-instance 'touchtoy:circle) (make-instance 'touchtoy:line :direction :e)) nil)
    (is (eq :changed (aref array 0)))
    (dismiss-halo)))

(test new-tool-gestures-do-not-become-canvas-bindings
  (let ((*world* (test-world)) (*selected* nil))
    (touchtoy-morphic::dispatch-from-gestures *world*
      (list (make-instance 'touchtoy:circle) (make-instance 'touchtoy:line :direction :e)) nil)
    (is (null (submorphs *world*)))))
