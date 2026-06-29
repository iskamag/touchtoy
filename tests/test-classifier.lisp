;; Bootstrap: load everything in CL-USER first
(require :asdf)
(asdf:load-system :fiveam)
(asdf:load-system :touchtoy :force t)

(defpackage #:touchtoy-tests
  (:use #:cl #:5am #:touchtoy)
  (:export #:run-tests #:repeatable))

(in-package #:touchtoy-tests)

(defun pt (x y &optional (tm 0))
  (make-point :x (coerce x 'double-float) :y (coerce y 'double-float) :t tm))

(defun arc (cx cy r a0 a1 n)
  "N points along a circular arc from angle A0 to A1 (radians)."
  (loop for i from 0 below n
        for a = (+ a0 (* (- a1 a0) (/ i (max 1 (1- n)))))
        collect (pt (+ cx (* r (cos a))) (+ cy (* r (sin a))))))

(defun ellipse (cx cy a b rot n &key (a0 0d0) (a1 (* 2d0 pi)))
  "N points along an ellipse (semi-axes A, B) rotated by ROT."
  (loop for i from 0 below n
        for ta = (+ a0 (* (- a1 a0) (/ i (max 1 (1- n)))))
        for x = (* a (cos ta)) for y = (* b (sin ta))
        collect (pt (+ cx (* x (cos rot)) (- (* y (sin rot))))
                    (+ cy (* x (sin rot)) (* y (cos rot))))))

(defvar *points*
  (let ((cx 300d0) (cy 300d0) (r 120d0))
    (list
     ;; --- primitives ---
     :line-e   (loop for i from 0 below 50 collect (pt (+ 100 (* i 4d0)) 200))
     :line-n   (loop for i from 0 below 50 collect (pt 300 (- 500 (* i 4d0))))
      :diag-ne  (loop for i from 0 below 90 collect (pt (+ 100 (* i 4d0)) (- 500 (* i 4d0))))
     ;; a real quarter-circle arc => corner (its chord is diagonal)
     :corner   (arc cx cy r 0d0 (* 0.5d0 pi) 50)
     :circle      (arc cx cy r 0d0 (* 2d0 pi) 70)
     :circle-scratch (let ((a (arc cx cy r 0d0 (* 2d0 pi) 40)))
                        (append a (reverse (butlast a))))
     :3/4-circle  (arc cx cy r 0d0 (* 1.5d0 pi) 70)
     :half-circle (arc cx cy r 0d0 pi 70)
     ;; ovals of increasing eccentricity -- a loop of ANY shape is a `circle`
     :oval-06     (ellipse cx cy 140 84 0 64)
     :oval-04     (ellipse cx cy 150 60 0 64)
     :oval-03     (ellipse cx cy 160 48 (/ pi 6) 64)
     ;; --- scratch (retrace) ---
     :scratch-line   (append (loop for i from 0 below 40 collect (pt 200 (- 600 (* i 5d0))))
                              (loop for i from 0 below 40 collect (pt 200 (+ 400 (* i 5d0)))))
     :scratch-corner (let ((a (arc cx cy r 0d0 (* 0.5d0 pi) 40)))
                        (append a (reverse (butlast a))))
     ;; --- half-scratch (mirror) ---
     ;; arrow / V : two straight arms meeting at a bottom vertex.  Its arms are
     ;; diagonal, so the inner shape is a corner (a straight diagonal IS a corner).
     :hs-line  (append (loop for i from 0 below 30 collect (pt (+ 180 (* i 4d0)) (- 200 (* i 4d0))))
                        (loop for i from 1 below 30 collect (pt (+ 300 (* i 4d0)) (+ 80 (* i 4d0)))))
     ;; Aries: two mirrored quarter arcs meeting at the bottom (inner=corner)
     :hs-corner (append (arc (- cx r) cy r (* -0.5d0 pi) 0d0 35)
                        (rest (arc (+ cx r) cy r pi (* 1.5d0 pi) 35)))
     ;; --- half-scratch of a circle: the Pluto glyph (loop + crossing chord) ---
     :pluto     (let ((loop (loop for i from 0 below 50
                                  for a = (+ (/ pi -2) (* 2d0 pi (/ i 49)))
                                  collect (pt (+ cx (* r (cos a))) (+ cy (* r (sin a)))))))
                 ;; the chord crosses straight through the loop's interior
                 (append loop (loop for i from 1 below 20 for u = (/ i 19)
                                    collect (pt (+ (- cx r 20) (* u (* 2 (+ r 20))))
                                                (+ cy (* u 30) -15))))))))

;; Per-sample IID noise added to synthetic strokes.  Real touchpads emit
;; kernel-filtered absolute positions whose per-sample noise is well under a
;; pixel and temporally correlated; 2px of IID jitter is already a harsher
;; stress than the hardware delivers.
(defvar *jitter* 2.0d0)

(defun jitter (pts)
  (if (<= *jitter* 0.0d0) pts
      (loop for p in pts
            collect (make-point :x (+ (point-x p) (random (* 2.0d0 *jitter*)) (- *jitter*))
                                :y (+ (point-y p) (random (* 2.0d0 *jitter*)) (- *jitter*))
                                :t (point-t p)))))

;; Single-instance jittered tests are SEEDED so they are reproducible across
;; processes; the *statistical* robustness to imperfect input is asserted
;; separately by the *-robust-imperfect hit-rate tests below.
(defun classify-key (key)
  (let ((*random-state* (sb-ext:seed-random-state 1234)))
    (classify (make-stroke :points (jitter (getf *points* key)) :finger 0 :start 0 :end 1000000))))

(defun classify-clean (key)
  (classify (make-stroke :points (getf *points* key) :finger 0 :start 0 :end 1000000)))

(defun first-type (key) (type-of (car (classify-key key))))

(defun repeatable (&optional (n 10))
  (loop repeat n for i from 0 do
    (setf *random-state* (make-random-state t))
    (format t "~&=== run ~D ===~%" (1+ i))
    (5am:run! 'touchtoy-tests)))

(def-suite* touchtoy-tests)

(test dot
  (is (typep (car (classify
                   (make-stroke :points (list (pt 100 200) (pt 101 201) (pt 100 200))
                                :finger 0 :start 0 :end 1)))
             'dot)))

(test stationary-tap-is-dot
  ;; a tap with NO movement (path-length ~0) must still be a dot, not default to
  ;; a line.  The bug: a zero-length stroke resamples to the original few points,
  ;; which then fall below *seg-min-pts* and hit the line fallback before DOT-P.
  (is (typep (car (classify
                   (make-stroke :points (list (pt 300 300 0) (pt 300 300 50000) (pt 300 300 100000))
                                :finger 0 :start 0 :end 100000)))
             'dot)))

(test line-cardinal
  ;; a `line` is one of the 4 cardinals ONLY (not 8-way)
  (is (eql 'line (first-type :line-e)))
  (is (eq :e (gesture-direction (car (classify-key :line-e)))))
  (is (eql 'line (first-type :line-n)))
  (is (eq :n (gesture-direction (car (classify-key :line-n))))))

(test diagonal-is-corner
  ;; a short straight diagonal drag (under *diagonal-line-min-length*)
  ;; is still a CORNER nil, not a diagonal-line.
  (let* ((pts (loop for i from 0 below 8 collect (pt (+ 100 (* i 4d0)) (- 500 (* i 4d0)))))
         (g (car (classify (make-stroke :points pts :finger 0 :start 0 :end 1000000)))))
    (is (eql 'corner (type-of g)))
    (is (eq :ne (gesture-direction g)))
    (is (null (corner-orientation g)))))

(test long-diagonal-is-diagonal-line
  ;; a long straight diagonal stroke is unambiguously a diagonal-line
  (let ((g (car (classify-key :diag-ne))))
    (is (eql 'diagonal-line (type-of g)))
    (is (eq :ne (gesture-direction g)))))

(test corner-is-arc
  ;; a corner is a quarter-circle ARC (its chord is a diagonal)
  (is (eql 'corner (first-type :corner))))

(test circle
  (is (eql 'circle (first-type :circle)))
  (is (eql 'circle (first-type :3/4-circle))))

(test oval-is-circle
  ;; a loop of ANY shape -- circle, oval, blob -- is a `circle`.  This is the
  ;; failure the tangent-turning detector had: an oval split at its closure
  ;; point and read as a corner/scratch.  Orbit detection does not care.
  (is (eql 'circle (first-type :oval-06)))
  (is (eql 'circle (first-type :oval-04)))
  (is (eql 'circle (first-type :oval-03))))

(test half-circle-is-arc
  ;; a half-circle (~pi sweep) has enough turning for an arc primitive
  (is (eql 'arc (first-type :half-circle))))

(test scratch                            ; kind is robust under jitter
  (is (eql 'scratch (first-type :scratch-line)))
  (is (eql 'scratch (first-type :scratch-corner))))

(test scratch-inner                      ; inner shape on clean geometry
  (is (typep (scratch-inner (car (classify-clean :scratch-line))) 'line))
  (is (typep (scratch-inner (car (classify-clean :scratch-corner))) 'corner)))

(test circle-scratch-is-scratch
  ;; a circle drawn forwards then backwards (a "scratch of a circle") is a
  ;; scratch whose inner is a circle.  Its signed sweep cancels to ~0 while
  ;; gross sweep is ~4pi (double traversal); the double-traversal check in
  ;; CLASSIFY catches it before circle-orbit-p rejects it.
  (let ((a (arc 300d0 300d0 110d0 0d0 (* 2d0 pi) 40)))
    (is (eql 'scratch (first-type :circle-scratch)))
    (is (typep (scratch-inner (car (classify-key :circle-scratch))) 'circle))
    (is (typep (car (classify (make-stroke
                               :points (append a (reverse (butlast a)))
                               :finger 0 :start 0 :end 1000000)))
              'scratch))))

(test half-scratch                       ; kind is robust under jitter
  (is (eql 'half-scratch (first-type :hs-line)))
  (is (eql 'half-scratch (first-type :hs-corner))))

(test half-scratch-inner                 ; Aries inner is a corner
  (is (typep (half-scratch-inner (car (classify-clean :hs-corner))) 'corner)))

(test checkmark-is-half-scratch
  ;; a checkmark (steep down-stroke, shallow up-stroke) is a line half-scratch,
  ;; NOT a scratch.  Its opening (~45-70 deg) is well above the fold angle, so a
  ;; too-high fold angle is the bug this guards against.
  (let ((pts (append (loop for i from 0 to 20 for u = (/ i 20)
                           collect (pt (- 300 (* u 5)) (+ 220 (* u 80))))   ; down to (300,300)
                     (loop for i from 1 to 24 for u = (/ i 24)
                           collect (pt (+ 300 (* u 150)) (- 300 (* u 90))))))) ; up-right
    (is (eql :half-scratch
             (gesture-kind (car (classify
                                 (make-stroke :points pts :finger 0 :start 0 :end 1000000))))))))

;;; ---------------------------------------------------------------
;;; The half-scratch of a circle: the Pluto glyph (German Pluto symbol)
;;; ---------------------------------------------------------------

(test circle-half-scratch
  ;; a loop with a chord crossing its interior is ONE token, a half-scratch
  ;; whose inner shape is a circle and whose direction is the chord's.
  (let ((g (car (classify-clean :pluto))))
    (is (eql 'half-scratch (type-of g)))
    (is (typep (half-scratch-inner g) 'circle))
    (is (find (half-scratch-direction g) '(:e :w)))))   ; the chord runs ~E-W

;;; ---------------------------------------------------------------
;;; Multitouch: only expand/shrink are tokens; a swipe is NOT
;;; ---------------------------------------------------------------

(defun mt (start-end-pairs)
  "Build N strokes from a list of ((x0 y0) (x1 y1)) start/end pairs."
  (loop for ((sx sy) (ex ey)) in start-end-pairs
        for f from 0
        collect (make-stroke
                 :points (list (pt sx sy) (pt (/ (+ sx ex) 2) (/ (+ sy ey) 2)) (pt ex ey))
                 :finger f :start 0 :end 200000)))

(test multitouch-expand
  (is (eql 'expand (type-of (car (classify-multitouch
                                   (mt '(((250 300) (150 300))
                                         ((350 300) (450 300))))))))))

(test multitouch-shrink
  (is (eql 'shrink (type-of (car (classify-multitouch
                                   (mt '(((150 300) (270 300))
                                         ((450 300) (330 300))))))))))

(test multitouch-swipe-is-not-a-token
  ;; both fingers translate right together: pairwise distance constant.  There
  ;; is no `pan` token in pre-spec.txt -- a multitouch swipe is just each finger
  ;; drawing its own line.  classify-multitouch returns NIL so EMIT-NOW falls
  ;; through to per-finger classification.
  (is (null (classify-multitouch
             (mt '(((200 300) (360 300))
                   ((300 300) (460 300)))))))
  ;; and each finger, classified on its own, is a line
  (is (every (lambda (g) (eql (gesture-kind g) :line))
             (mapcan #'classify
                     (mt '(((200 300) (360 300))
                           ((300 300) (460 300))))))))

(test multitouch-twist-is-not-a-token
  ;; two fingers orbit the centroid (radius ~constant): rotation is deliberately
  ;; NOT a token, and must not be misread as a pinch.  classify-multitouch
  ;; returns NIL so the caller handles the strokes individually (each is a
  ;; corner -- a quarter arc -- which is the spec's model of "rotation".
  (let ((twist (mt '(((200 300) (300 200))
                     ((400 300) (300 400))))))
    (is (null (classify-multitouch twist)))
    (is (every (lambda (g) (eql (gesture-kind g) :corner))
               (mapcan #'classify twist)))))

;;; ---------------------------------------------------------------
;;; Tap vs modifier: by duration, not just displacement
;;; ---------------------------------------------------------------

(test tap-vs-modifier
  (let ((tap (make-stroke :points (list (pt 100 100) (pt 101 101))
                          :finger 0 :start 0 :end 80000))      ; 80ms
        (hold (make-stroke :points (list (pt 100 100) (pt 101 101))
                           :finger 0 :start 0 :end 600000)))   ; 600ms
    (is (not (stroke-is-modifier-p tap)))
    (is (stroke-is-modifier-p hold))
    (is (typep (car (classify tap)) 'dot))))

;;; ---------------------------------------------------------------
;;; Robustness: IMPERFECT scratches / half-scratches / loops
;;;   arcing arms, imperfect return angles, inconsistent arm lengths.
;;; These are the cases brittle classifiers fail.  We assert a hit-RATE over
;;; many randomised instances (seeded, so reproducible) rather than a single
;;; idealised shape.
;;; ---------------------------------------------------------------

(defun rnd (lo hi) (+ lo (random (coerce (- hi lo) 'double-float))))

(defun bowed-arm (x0 y0 th len curve n)
  "Straight-ish arm of length LEN heading TH, bowed sideways by CURVE px."
  (let ((nx (- (sin th))) (ny (cos th)))
    (loop for i from 0 to n for u = (/ i n)
          for bow = (* curve (sin (* pi u)))
          collect (pt (+ x0 (* u len (cos th)) (* bow nx))
                      (+ y0 (* u len (sin th)) (* bow ny))))))

(defun gen-scratch ()
   "Forward arm then an imperfect retrace: return angle off antiparallel by up
    to ±20 deg, length 0.55-1.25x the forward, and the 'line' itself bows (arcs)."
  (let* ((th (rnd 0 (* 2 pi))) (len (rnd 100 190)) (curve (rnd -20 20))
         (aerr (* (/ pi 180d0) (rnd -20 20)))
         (rlen (* len (rnd 0.55 1.25)))
         (fwd (bowed-arm 300 300 th len curve 30)) (tip (car (last fwd)))
         (back (bowed-arm (point-x tip) (point-y tip) (+ th pi aerr) rlen (- curve) 26)))
    (append fwd (rest back))))

(defun gen-arrow ()
   "Line half-scratch (arrow) with opening in the unambiguous 60-100 deg band,
    inconsistent arm lengths and slight arc on each arm."
  (let* ((th (rnd 0 (* 2 pi))) (len (rnd 100 190))
         (open (* (/ pi 180d0) (rnd 62 98)))
         (rlen (* len (rnd 0.75 1.2)))
         (fwd (bowed-arm 300 300 th len (rnd -10 10) 30)) (tip (car (last fwd)))
         (back (bowed-arm (point-x tip) (point-y tip) (+ th pi open) rlen (rnd -10 10) 26)))
    (append fwd (rest back))))

(defun gen-loop ()
   "A messy oval: random eccentricity, rotation, and a partial (not-necessarily-
    closed) sweep, to mimic a real touchpad circle."
  (let* ((cx (rnd 260 340)) (cy (rnd 260 340))
         (a (rnd 70 130)) (b (* a (rnd 0.3 1.0))) (rot (rnd 0 (* 2 pi)))
         (a0 (rnd 0 (* 2 pi))) (span (rnd (* 1.45 pi) (* 2 pi)))   ; >= ~260 degrees
         (a1 (+ a0 span)))
    (ellipse cx cy a b rot (rnd 48 64) :a0 a0 :a1 a1)))

(defun gen-pluto ()
   "A loop with a chord across it (the Pluto glyph), random orientation."
  (let* ((cx (rnd 270 330)) (cy (rnd 270 330)) (r (rnd 80 130))
         (rot (rnd 0 (* 2 pi)))
         (loop (loop for i from 0 below 50
                     for a = (+ (/ pi -2) (* 2d0 pi (/ i 49)))
                     collect (pt (+ cx (* r (cos a))) (+ cy (* r (sin a))))))
         (off (rnd -0.3 0.3))
         (chord (loop for i from 1 below 18 for u = (/ i 17)
                      collect (pt (+ cx (- (* 0.9 r)) (* u (* 1.8 r)))
                                  (+ cy (* u (* (+ 0.3 off) r)))))))
    (flet ((rot2 (p) (let ((x (- (point-x p) cx)) (y (- (point-y p) cy)))
                       (pt (+ cx (* x (cos rot)) (- (* y (sin rot))))
                           (+ cy (* x (sin rot)) (* y (cos rot)))))))
      (append (mapcar #'rot2 loop) (mapcar #'rot2 chord)))))

(defun hit-rate (gen want n &optional (j 1.5d0))
  (let ((*random-state* (sb-ext:seed-random-state 20260622)) (hit 0))
    (dotimes (i n)
      (let* ((raw (funcall gen))
             (pts (loop for p in raw
                        collect (make-point :x (+ (point-x p) (random (* 2d0 j)) (- j))
                                             :y (+ (point-y p) (random (* 2d0 j)) (- j)))))
             (r (classify (make-stroke :points pts :finger 0 :start 0 :end 1000000))))
        (when (and r (eq (gesture-kind (car r)) want)) (incf hit))))
    (/ hit (float n))))

(test scratch-robust-imperfect
  (let ((rate (hit-rate #'gen-scratch :scratch 250)))
    (format t "~&  imperfect scratch hit-rate: ~,1F%~%" (* 100 rate))
    (is (>= rate 0.95))))

(test half-scratch-robust-imperfect
  (let ((rate (hit-rate #'gen-arrow :half-scratch 250)))
    (format t "~&  imperfect arrow (60-100°) hit-rate: ~,1F%~%" (* 100 rate))
    (is (>= rate 0.92))))

(test loop-robust-imperfect
  ;; the case the old tangent-turning detector failed: messy ovals that don't
  ;; close, with jitter.  Must classify as a circle.
  (let ((rate (hit-rate #'gen-loop :circle 250 2.0d0)))
    (format t "~&  messy-oval circle hit-rate: ~,1F%~%" (* 100 rate))
    (is (>= rate 0.90))))

(test pluto-robust-imperfect
  (let ((rate (hit-rate #'gen-pluto :half-scratch 200 1.5d0)))
    (format t "~&  pluto (loop+chord) hit-rate: ~,1F%~%" (* 100 rate))
    (is (>= rate 0.85))))

(defun run-tests () (run! 'touchtoy-tests))
