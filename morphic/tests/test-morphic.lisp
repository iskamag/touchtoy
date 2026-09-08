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
                #:slot-editor-slot-name #:slot-editor-target)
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


(test transparent-halo-does-not-hide-handles
  (let* ((root (make-instance 'morph :bounds (make-rect 0 0 500 500)))
         (target (make-instance 'morph :bounds (make-rect 100 100 100 100))))
    (add-submorph root target)
    (let ((halo (halo-for target)))
      (is (typep (frontmost-at root 100 100) 'handle-morph))
      (is (eq target (frontmost-at root 120 120)))
      (dismiss-halo halo))))
