;; Calibration test: classifies real touchpad captures (meow.txt) and
;; compares to the ground-truth labels (reality-log.txt).  Run with:
;;   (load "tests/test-calibration.lisp")
;;   (5am:run! 'touchtoy-calibration)

(require :asdf)
(asdf:load-system :fiveam)
(asdf:load-system :touchtoy :force t)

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
                                        :t (or tm 0))))
         (t0 (point-t (first pts)))
         (t1 (point-t (car (last pts)))))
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

(defun gestures->label (tokens)
  (format nil "~{~A~^ ~}" (mapcar #'gesture->label tokens)))

;;; ---- helpers for multitouch ----

(defun strokes-overlap-p (a b)
  (<= (max (stroke-start a) (stroke-start b))
      (min (stroke-end   a) (stroke-end   b))))

(defun near-in-time-p (a b &optional (tolerance 200000))
  "True if A and B start within TOLERANCE microseconds of each other."
  (< (abs (- (stroke-start a) (stroke-start b))) tolerance))

(defun group-modifier-p (st group)
  (and (stroke-is-stationary-p st)
       (or (>= (stroke-duration st) touchtoy::*tap-max-ms*)
           (some (lambda (other)
                   (and (not (eq other st))
                        (not (stroke-is-stationary-p other))
                        (or (strokes-overlap-p st other)
                            (near-in-time-p st other 2000000))))
                 group))))

(defun classify-group (strokes)
  (let* ((mods (remove-if-not (lambda (st) (group-modifier-p st strokes)) strokes))
         (moving (set-difference strokes mods))
         (tokens nil))
    (dolist (m mods)
      (push (make-instance 'modifier
                           :position (list (point-x (first (stroke-points m)))
                                           (point-y (first (stroke-points m))))) tokens))
    (cond
      ((= (length moving) 0))
      ((= (length moving) 1)
       (setf tokens (append tokens (classify (first moving)))))
      (t
       (let ((mt (classify-multitouch moving)))
         (setf tokens (append tokens (if mt mt (mapcan #'classify moving)))))))
    (nreverse tokens)))

;;; ---- test suite ----

(def-suite* touchtoy-calibration)

(defmacro cal (name stroke-nums expected)
  `(test ,name
     (let* ((sts (list ,@(loop for n in stroke-nums
                                collect `(stroke ,n))))
            (tokens (if (= (length sts) 1)
                        (classify (first sts))
                        (classify-group sts)))
            (got (gestures->label tokens)))
       (is (string= ,expected got)
           (format nil "expected ~S got ~S" ,expected got)))))

;;; Single-stroke gestures (strokes 1-19 → entries 1-19)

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
(cal corner-se-scratch (22) "ARC NE CCW SCRATCH")
(cal corner-ne-scratch (23) "CORNER NE SCRATCH")
(cal corner-nw-scratch (24) "ARC SW CCW SCRATCH")
(cal line-e-scratch-line-e (25) "LINE E SCRATCH LINE E")
(cal line-e-line-n (26) "LINE E LINE N")
(cal line-e-corner-ne (27) "LINE E CORNER NE")
(cal line-e-circle-cw (28) "LINE E CIRCLE CW")

;;; Multitouch groups

(cal dot-dot-dot (29 30 31) "DOT DOT DOT")
(cal shrink-2 (32 33) "SHRINK 2")
(cal expand-2 (34 35) "EXPAND 2")

;;; Stroke 36 as modifier + strokes 37-39 as lines (entry 34)

(cal line-e-line-e-line-e-modifier (36 37 38 39) "LINE E LINE E LINE E MODIFIER")

;;; Remaining single/multi strokes

(cal line-n-scratch-line-n (40) "LINE N SCRATCH LINE N")
(cal line-e-line-e-line-e (41 42 43) "LINE E LINE E LINE E")
(cal line-e-scratch-circle-ccw (44) "LINE E SCRATCH CIRCLE CCW")
(cal line-w-scratch-circle-ccw (45) "LINE W SCRATCH CIRCLE CCW")
(cal circle-ccw-final (46) "CIRCLE CCW")

(defun run-calibration () (run! 'touchtoy-calibration))
