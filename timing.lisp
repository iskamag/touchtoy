(in-package #:touchtoy)

(defun %read-strokes (path)
  (with-open-file (s path :direction :input :if-does-not-exist :error)
    (loop for form = (read s nil s) until (eq form s) collect form)))

(let ((strokes (%read-strokes "meow.txt")))
  (dolist (n '(15 19 26 27 28 44 45 22 11))
    (let* ((data (nth (1- n) strokes))
           (pts (loop for (x y tm) in data collect tm))
           (dts (loop for (a b) on pts while b collect (- b a)))
           (sorted (sort (copy-list dts) #'<))
           (median (nth (floor (length dts) 2) sorted))
           (max-dt (reduce #'max dts))
           (pauses (loop for dt in dts for i from 0
                         when (> dt (* 3 median)) collect (list i dt))))
      (format t "~&Stroke ~d: ~d pts, median dt=~Dus, max dt=~Dus, ~d pauses~%"
              n (length pts) median max-dt (length pauses))
      (when pauses
        (format t "  pauses: ~{~{idx ~D (~Dus)~}~^, ~}~%" pauses)))))
