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

(defvar *points*
  (let ((cx 300d0) (cy 300d0) (r 120d0))
    (list
     ;; --- primitives ---
     :line-e   (loop for i from 0 below 50 collect (pt (+ 100 (* i 4d0)) 200))
     :line-n   (loop for i from 0 below 50 collect (pt 300 (- 500 (* i 4d0))))
     :diag-ne  (loop for i from 0 below 50 collect (pt (+ 100 (* i 4d0)) (- 500 (* i 4d0))))
     ;; a real quarter-circle arc => corner
     :corner   (arc cx cy r 0d0 (* 0.5d0 pi) 50)
     :circle      (arc cx cy r 0d0 (* 2d0 pi) 70)
     :3/4-circle  (arc cx cy r 0d0 (* 1.5d0 pi) 70)
     :half-circle (arc cx cy r 0d0 pi 70)
     ;; --- scratch (retrace) ---
     :scratch-line   (append (loop for i from 0 below 40 collect (pt 200 (- 600 (* i 5d0))))
                             (loop for i from 0 below 40 collect (pt 200 (+ 400 (* i 5d0)))))
     :scratch-corner (let ((a (arc cx cy r 0d0 (* 0.5d0 pi) 40)))
                       (append a (reverse (butlast a))))
     ;; --- half-scratch (mirror) ---
     ;; arrow / V : two straight arms meeting at a bottom vertex (inner=line)
     :hs-line  (append (loop for i from 0 below 30 collect (pt (+ 180 (* i 4d0)) (- 200 (* i 4d0))))
                       (loop for i from 1 below 30 collect (pt (+ 300 (* i 4d0)) (+ 80 (* i 4d0)))))
      ;; Aries: two mirrored quarter arcs meeting at the bottom (inner=corner)
     :hs-corner (append (arc (- cx r) cy r (* -0.5d0 pi) 0d0 35)
                        (rest (arc (+ cx r) cy r pi (* 1.5d0 pi) 35))))))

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

(test line-cardinal
  (is (eql 'line (first-type :line-e)))
  (is (eq :e (gesture-direction (car (classify-key :line-e)))))
  (is (eql 'line (first-type :line-n)))
  (is (eq :n (gesture-direction (car (classify-key :line-n))))))

(test diagonal-is-line
  ;; a straight diagonal drag is a LINE (NE), not a corner
  (is (eql 'line (first-type :diag-ne)))
  (is (eq :ne (gesture-direction (car (classify-key :diag-ne))))))

(test corner-is-arc
  ;; a corner is a quarter-circle ARC
  (is (eql 'corner (first-type :corner))))

(test circle
  (is (eql 'circle (first-type :circle)))
  (is (eql 'circle (first-type :3/4-circle))))

(test half-circle-is-line
  (is (eql 'line (first-type :half-circle))))

(test scratch                            ; kind is robust under jitter
  (is (eql 'scratch (first-type :scratch-line)))
  (is (eql 'scratch (first-type :scratch-corner))))

(test scratch-inner                      ; inner shape on clean geometry
  (is (typep (scratch-inner (car (classify-clean :scratch-line))) 'line))
  (is (typep (scratch-inner (car (classify-clean :scratch-corner))) 'corner)))

(test half-scratch                       ; kind is robust under jitter
  (is (eql 'half-scratch (first-type :hs-line)))
  (is (eql 'half-scratch (first-type :hs-corner))))

(test half-scratch-inner                 ; inner shape on clean geometry
  (is (typep (half-scratch-inner (car (classify-clean :hs-line))) 'line))
  (is (typep (half-scratch-inner (car (classify-clean :hs-corner))) 'corner)))

;;; ---------------------------------------------------------------
;;; Multitouch decomposition: pinch must be isolated from pan & twist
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

(test multitouch-pan-not-pinch
  ;; both fingers translate right together: pairwise distance constant => PAN
  (let ((g (car (classify-multitouch
                 (mt '(((200 300) (360 300))
                       ((300 300) (460 300))))))))
    (is (eql 'pan (type-of g)))
    (is (eq :e (gesture-direction g)))))

(test multitouch-twist-is-not-a-token
  ;; two fingers orbit the centroid (radius ~constant): rotation is deliberately
  ;; NOT a token, and crucially must not be misread as a pinch.  classify-multitouch
  ;; returns NIL so the caller handles the strokes individually.
  (is (null (classify-multitouch
             (mt '(((200 300) (300 200))
                   ((400 300) (300 400))))))))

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
;;; Robustness: IMPERFECT scratches / half-scratches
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

(defun run-tests () (run! 'touchtoy-tests))
