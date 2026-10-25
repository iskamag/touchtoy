(in-package #:touchtoy)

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

(let ((strokes (%read-strokes "meow.txt")))
  (dolist (n '(15 19 26 27 28 44 45))
    (let* ((stroke (%data->stroke (nth (1- n) strokes)))
           (raw (stroke-points stroke))
           (rn (max *seg-min-pts* (min *resample-n* (floor (path-length raw) 2))))
           (res (resample-list raw rn))
           (pts-sharp (smooth-points res))
           (vertices (find-vertices pts-sharp))
           ;; timing on resampled points
           (dts (loop for (a b) on res while b
                      collect (- (point-time b) (point-time a))))
           (sorted (sort (copy-list dts) #'<))
           (median (nth (floor (length dts) 2) sorted)))
      (format t "~&Stroke ~d: ~d raw pts, rn=~d, vertices=~a~%" n (length raw) rn vertices)
      ;; show dt at each vertex
      (dolist (v vertices)
        (let ((dt (if (< v (length dts)) (nth v dts) 0)))
          (format t "  vertex ~d: dt=~Dus (~,1Fx median)~%" v dt (/ (float dt) median))))
      ;; show top-3 pauses
      (let ((top (subseq (sort (loop for dt in dts for i from 0
                                     collect (cons dt i)) #'> :key #'car) 0 (min 3 (length dts)))))
        (format t "  top pauses: ~{~{idx ~D (~Dus, ~,1Fx)~}~^, ~}~%"
                (loop for (dt . i) in top collect (list i dt (/ (float dt) median))))))))
