(in-package #:touchtoy)

(defun draw-stroke (renderer stroke &optional (r 230) (g 230) (b 230))
  (sdl2:set-render-draw-color renderer r g b 255)
  (loop for rest on (stroke-points stroke) while (rest rest)
        do (let ((a (first rest)) (b (second rest)))
             (sdl2:render-draw-line renderer
                                    (round (point-x a)) (round (point-y a))
                                    (round (point-x b)) (round (point-y b))))))

(defun fill-circle (renderer cx cy radius r g b)
  (sdl2:set-render-draw-color renderer r g b 255)
  (let ((r2 (* radius radius)))
    (loop for ry from (- radius) to radius
          for width = (floor (sqrt (max 0 (- r2 (* ry ry)))))
          do (sdl2:render-draw-line renderer
                                    (- cx width) (+ cy ry)
                                    (+ cx width) (+ cy ry)))))

(defun draw-circle-outline (renderer cx cy radius r g b)
  (sdl2:set-render-draw-color renderer r g b 255)
  (let ((r2 (* radius radius)))
    (loop for ry from (- radius) to radius
          for w = (sqrt (max 0 (- r2 (* ry ry))))
          for wx = (floor w)
          for edge-l = (- cx wx)
          for edge-r = (+ cx wx)
          do (sdl2:render-draw-point renderer edge-l (+ cy ry))
             (sdl2:render-draw-point renderer edge-r (+ cy ry))
             (sdl2:render-draw-point renderer edge-l (- cy ry))
             (sdl2:render-draw-point renderer edge-r (- cy ry)))))

(defun gesture->string (g)
  "Format one gesture token as a human-readable string."
  (cond
    ((null g) "-")
    ;; Dotted pair → (:tap-object . obj)
    ((and (consp g) (not (listp (cdr g))))
     (format nil "TAP-OBJECT ~A" (tt-object-name (cdr g))))
    ;; Scratch / half-scratch wrapping an inner gesture
    ((and (consp g) (eq (car g) :scratch))
     (format nil "~A SCRATCH" (gesture->string (cadr g))))
    ((and (consp g) (eq (car g) :half-scratch))
     (format nil "~A HALF-SCRATCH" (gesture->string (cadr g))))
    ;; Non-cons token (shouldn't happen now, but handle gracefully)
    ((not (consp g))
     (princ-to-string g))
    ;; Format recognized gesture types with their primary arg
    ((eq (car g) :dot)    (format nil "DOT"))
    ((eq (car g) :line)   (format nil "LINE ~A" (cadr g)))
    ((eq (car g) :corner) (format nil "CORNER ~A" (cadr g)))
    ((eq (car g) :circle) (format nil "CIRCLE ~A" (cadr g)))
    ((eq (car g) :expand) (format nil "EXPAND ~A" (cadr g)))
    ((eq (car g) :shrink) (format nil "SHRINK ~A" (cadr g)))
    (t (princ-to-string g))))

(defun gestures->string (gestures)
  "Format a list of gesture tokens."
  (format nil "~{~A~^ ~}" (mapcar #'gesture->string gestures)))
