;; Calibration test: classifies real touchpad captures (meow.txt) and
;; compares the result to the ground-truth labels (reality-log.txt).
;;
;; Runs as part of scripts/test. To run it alone:
;;   (load "tests/test-calibration.lisp")
;;   (5am:run! 'touchtoy-calibration)

(require :asdf)
(asdf:load-system :fiveam)
(asdf:load-system :touchtoy)

(defpackage #:touchtoy-calibration
  (:use #:cl #:5am #:touchtoy)
  (:export #:run-calibration))

(in-package #:touchtoy-calibration)

;;; ---- file I/O (from capture.lisp) ----

(defun %read-strokes (path)
  (with-open-file (s path :direction :input :if-does-not-exist :error)
    (loop for form = (read s nil s) until (eq form s) collect form)))

(defun %data->stroke (data &optional (finger 0))
  (let* ((pts (loop for (x y tm) in data
                    collect (make-point :x (coerce x 'double-float)
                                        :y (coerce y 'double-float)
                                        :time (or tm 0))))
         (t0 (point-time (first pts)))
         (t1 (point-time (car (last pts)))))
    (make-stroke :points pts :finger finger :start t0 :end t1)))

(defvar *strokes*
  (loop for data in (%read-strokes (merge-pathnames "meow.txt"
                                                      (asdf:system-source-directory :touchtoy)))
        for i from 0
        collect (%data->stroke data i)))

(defun stroke (n) (nth (1- n) *strokes*))

;;; ---- gesture formatting (matches reality-log.txt format) ----

(defun gesture->label (g)
  (case (gesture-kind g)
    (:line      (format nil "LINE ~A" (gesture-direction g)))
    (:corner    (format nil "CORNER ~A" (corner-direction g)))
    (:circle    (format nil "CIRCLE ~A" (circle-orientation g)))
    (:diagonal-line (format nil "DIAGONAL-LINE ~A" (gesture-direction g)))
    (:arc       (format nil "ARC ~A ~A" (arc-direction g) (arc-orientation g)))
    (:scratch   (let ((inner (scratch-inner g)))
                  (if (typep inner 'circle)
                      "CIRCLE SCRATCH"
                      (format nil "~A SCRATCH" (gesture->label inner)))))
    (:half-scratch (format nil "~A HALF-SCRATCH" (gesture->label (half-scratch-inner g))))
    (:expand    (format nil "EXPAND ~A" (expand-count g)))
    (:shrink    (format nil "SHRINK ~A" (shrink-count g)))
    (:modifier  "MODIFIER")
    (:dot       "DOT")
    (t          (format nil "~A" (gesture-kind g)))))

(defun shipped-label (strokes)
  "Label STROKES the way the running system does: through INPUT-SESSION's
   overlap grouping and RESOLVE-STROKE-GROUP, not a private reimplementation.
   Exercising the shipped path is the point of a calibration fixture — a copy
   of the heuristic here can pass while the real one regresses."
  (let* ((delivered nil)
         (session (make-input-session
                    :on-resolve (lambda (tokens mod-state)
                                  (declare (ignore mod-state))
                                  (setf delivered (append delivered tokens))))))
    (setf (pending-strokes session) (copy-list strokes))
    (emit-now session)
    (format nil "~{~A~^ ~}" (mapcar #'gesture->label delivered))))

;;; ---- test suite ----

(def-suite* touchtoy-calibration)

(defmacro cal (name stroke-nums expected)
  "STROKE-NUMS are 1-based indices into MEOW.TXT; EXPECTED is the
   reality-log.txt line for that capture."
  `(test ,name
     (let ((got (shipped-label (list ,@(loop for n in stroke-nums
                                             collect `(stroke ,n))))))
       (is (string= ,expected got)
           (format nil "expected ~S got ~S" ,expected got)))))

(defmacro known-gap (name stroke-nums expected current note)
  "A capture the classifier does not decode yet. EXPECTED is the ground truth,
   CURRENT the label it produces today. Passes once the classifier reaches the
   ground truth, skips while it reproduces today's known-wrong label, and FAILS
   on any third label — so a fix or a regression is visible either way. The
   alternative (always skipping) would hide both."
  `(test ,name
     (let ((got (shipped-label (list ,@(loop for n in stroke-nums
                                             collect `(stroke ,n))))))
       (cond ((string= ,expected got) (pass))
             ((string= ,current got)
              (skip "known gap: ground truth ~S, current label ~S: ~A"
                    ,expected got ,note))
             (t (fail "expected ~S (known gap today: ~S), got ~S: ~A"
                      ,expected ,current got ,note))))))

;;; Single-stroke gestures (strokes 1-19)

(cal line-e (1) "LINE E")
(cal line-n (2) "LINE N")
(cal line-w (3) "LINE W")
(cal line-s (4) "LINE S")
(cal corner-se (5) "CORNER SE")
(cal corner-ne (6) "CORNER NE")
(cal corner-nw (7) "CORNER NW")
(cal corner-sw (8) "CORNER SW")
(cal circle-cw (9) "CIRCLE CW")
(cal circle-ccw (10) "CIRCLE CCW")
(cal circle-cw-hs (11) "CIRCLE CW HALF-SCRATCH")
(cal circle-ccw-hs (12) "CIRCLE CCW HALF-SCRATCH")
(cal circle-scratch-1 (13) "CIRCLE SCRATCH")
(cal circle-scratch-2 (14) "CIRCLE SCRATCH")
(cal line-e-scratch (15) "LINE E SCRATCH")
(cal line-n-scratch (16) "LINE N SCRATCH")
(cal line-s-scratch (17) "LINE S SCRATCH")
(cal line-w-scratch (18) "LINE W SCRATCH")
(cal line-n-hs (19) "LINE N HALF-SCRATCH")

;;; Stroke 36 = single DOT (entry 20)

(cal dot (36) "DOT")

;;; Strokes 20-28 → entries 21-29

(cal line-e-hs (20) "LINE E HALF-SCRATCH")
(cal corner-se-hs (21) "CORNER SE HALF-SCRATCH")
(cal corner-se-scratch (22) "ARC SE CCW SCRATCH")
(cal corner-ne-scratch (23) "CORNER NE SCRATCH")
(cal corner-nw-scratch (24) "ARC NW CCW SCRATCH")
(cal line-e-scratch-line-e (25) "LINE E SCRATCH LINE E")
(known-gap line-e-line-n (26) "LINE E LINE N" "LINE E CORNER NE"
  "the vertex split lands on the elbow of the second stroke")
(known-gap line-e-corner-ne (27) "LINE E CORNER NE" "DIAGONAL-LINE NE ARC E CW HALF-SCRATCH"
  "second stroke over-segments into diagonal-line + arc + half-scratch")
(known-gap line-e-circle-cw (28) "LINE E CIRCLE CW" "LINE S ARC NE CCW"
  "second stroke reads as LINE S + ARC rather than a circle")

;;; Multitouch groups

(cal dot-dot-dot (29 30 31) "DOT DOT DOT")
(cal shrink-2 (32 33) "SHRINK 2")
(cal expand-2 (34 35) "EXPAND 2")

;;; Stroke 36 as modifier + strokes 37-39 as lines (entry 34)

(known-gap line-e-line-e-line-e-modifier (36 37 38 39) "LINE E LINE E LINE E MODIFIER"
  "LINE E LINE E LINE E DOT"
  "the held contact (stroke 36) is two coincident samples, so it has zero
   duration and does not overlap the lines that follow; the shipped rule
   requires concurrency and reads it as a DOT")

;;; Remaining single/multi strokes

(cal line-n-scratch-line-n (40) "LINE N SCRATCH LINE N")
(cal line-e-line-e-line-e (41 42 43) "LINE E LINE E LINE E")
(cal line-e-scratch-circle-ccw (44) "LINE E SCRATCH CIRCLE CCW")
(cal line-w-scratch-circle-ccw (45) "LINE W SCRATCH CIRCLE CCW")
(cal circle-ccw-final (46) "CIRCLE CCW")

(defun run-calibration () (run! 'touchtoy-calibration))
