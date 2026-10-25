(in-package #:touchtoy)

(defclass touchpad-source ()
  ((fd :accessor touchpad-fd :initarg :fd)
   (grab :reader touchpad-grab :initarg :grab :initform nil)
   (current-slot :accessor touchpad-current-slot :initform 0)
   (slots :accessor touchpad-slots :initform (make-hash-table))
   (mt-active :accessor touchpad-mt-active :initform nil)
   (st-x :accessor touchpad-st-x :initform 0)
   (st-y :accessor touchpad-st-y :initform 0)
   (st-down :accessor touchpad-st-down :initform nil)
   (st-active :accessor touchpad-st-active :initform nil)
   (x-min :accessor touchpad-x-min :initform 0)
   (x-max :accessor touchpad-x-max :initform 1024)
   (y-min :accessor touchpad-y-min :initform 0)
   (y-max :accessor touchpad-y-max :initform 1024)
   (invert-y :accessor touchpad-invert-y :initarg :invert-y :initform nil)
   (session :accessor touchpad-session :initarg :session)
   (window-w :accessor touchpad-window-w :initarg :window-w)
   (window-h :accessor touchpad-window-h :initarg :window-h)
   (water :accessor touchpad-water :initarg :water :initform nil)
   (last-splash :accessor touchpad-last-splash :initform (make-hash-table))))

(defun make-touchpad-source (device-path session window-w window-h
                             &key grab water invert-y)
  (let ((fd (open-device device-path :grab grab :nonblock t)))
    (multiple-value-bind (xmin xmax) (query-absinfo fd +abs-mt-position-x+)
      (multiple-value-bind (ymin ymax) (query-absinfo fd +abs-mt-position-y+)
        (let ((source (make-instance 'touchpad-source
                                     :fd fd :grab grab :session session
                                     :window-w window-w :window-h window-h
                                     :water water :invert-y invert-y)))
          (cond
            ((and (> xmax xmin) (> ymax ymin))
             (setf (touchpad-x-min source) xmin
                   (touchpad-x-max source) xmax
                   (touchpad-y-min source) ymin
                   (touchpad-y-max source) ymax))
            (t
             (multiple-value-bind (xmin2 xmax2) (query-absinfo fd +abs-x+)
               (multiple-value-bind (ymin2 ymax2) (query-absinfo fd +abs-y+)
                 (setf (touchpad-x-min source) xmin2
                       (touchpad-x-max source) xmax2
                       (touchpad-y-min source) ymin2
                       (touchpad-y-max source) ymax2)))))
          (format t "~&touchtoy: touchpad X=[~A..~A] Y=[~A..~A] (multitouch=~A, invert-y=~A)~%"
                  (touchpad-x-min source) (touchpad-x-max source)
                  (touchpad-y-min source) (touchpad-y-max source)
                  (and (> xmax xmin) "yes" "no")
                  invert-y)
          source)))))

(defun close-touchpad (source)
  (close-device (touchpad-fd source)))

(defun map-x (source x)
  (* (/ (coerce (- x (touchpad-x-min source)) 'double-float)
        (max 1.0d0 (coerce (- (touchpad-x-max source) (touchpad-x-min source)) 'double-float)))
     (touchpad-window-w source)))

(defun map-y (source y)
  (let ((ratio (/ (coerce (- y (touchpad-y-min source)) 'double-float)
                  (max 1.0d0 (coerce (- (touchpad-y-max source) (touchpad-y-min source)) 'double-float)))))
    (if (touchpad-invert-y source)
        (* (- 1.0d0 ratio) (touchpad-window-h source))
        (* ratio (touchpad-window-h source)))))

(defun handle-event (source type code value sec usec)
  (let ((session (touchpad-session source))
        (ts (+ (* sec 1000000) usec)))
    (declare (ignorable ts))
    (flet ((splash-at (wx wy)
             (when (touchpad-water source)
               (let ((prev (gethash (list type code) (touchpad-last-splash source))))
                 (when (or (null prev)
                           (> (distance-2d prev wx wy) 3.0))
                   (water-splash-window (touchpad-water source)
                                        wx wy
                                        (touchpad-window-w source)
                                        (touchpad-window-h source))
                   (setf (gethash (list type code) (touchpad-last-splash source))
                         (cons wx wy)))))))
      (declare (inline splash-at))
      (cond
        ((and (= type +ev-abs+) (= code +abs-mt-slot+))
         (setf (touchpad-current-slot source) value))
        ((and (= type +ev-abs+) (= code +abs-mt-tracking-id+))
         (setf (touchpad-mt-active source) t)
         (let* ((slot (touchpad-current-slot source))
                (cell (or (gethash slot (touchpad-slots source))
                          (setf (gethash slot (touchpad-slots source))
                                (list -1 -1 -1 nil)))))
           (cond
             ((minusp value)
              (remhash slot (touchpad-slots source))
              (handle-up session slot (map-x source (second cell))
                                      (map-y source (third cell)) ts))
             (t
              (setf (first cell) value)
              ;; Cell: (tracking-id X Y pending-down-p).
              ;; X and Y start at -1 (impossible touchpad coordinate).
              ;; Defer handle-down until real coordinates arrive.
              (setf (fourth cell) t)))))
        ((and (= type +ev-abs+) (= code +abs-mt-position-x+))
         (let* ((slot (touchpad-current-slot source))
                (cell (or (gethash slot (touchpad-slots source))
                          (setf (gethash slot (touchpad-slots source))
                                (list -1 -1 -1 nil)))))
            (setf (second cell) value)
           (when (>= (first cell) 0)
             (let ((wx (map-x source value))
                   (wy (map-y source (if (>= (third cell) 0) (third cell) 0))))
               (splash-at wx wy)
               (when (and (fourth cell) (>= (third cell) 0))
                 (handle-down session slot wx wy ts)
                 (setf (fourth cell) nil))
               (when (>= (third cell) 0)
                 (handle-move session slot wx wy ts))))))
        ((and (= type +ev-abs+) (= code +abs-mt-position-y+))
         (let* ((slot (touchpad-current-slot source))
                (cell (or (gethash slot (touchpad-slots source))
                          (setf (gethash slot (touchpad-slots source))
                                (list -1 -1 -1 nil)))))
           (setf (third cell) value)
           (when (>= (first cell) 0)
             (let ((wx (map-x source (if (>= (second cell) 0) (second cell) 0)))
                   (wy (map-y source value)))
               (splash-at wx wy)
               (when (and (fourth cell) (>= (second cell) 0))
                 (handle-down session slot wx wy ts)
                 (setf (fourth cell) nil))
               (when (>= (second cell) 0)
                 (handle-move session slot wx wy ts))))))
        ((and (= type +ev-key+) (= code +btn-touch+))
         (unless (touchpad-mt-active source)
           ;; BTN_TOUCH can precede the first MT event and the coordinates.
           ;; Wait for the complete frame before deciding this is single-touch.
           (setf (touchpad-st-down source) (plusp value))))
        ((and (not (touchpad-mt-active source))
              (= type +ev-abs+)
              (or (= code +abs-x+) (= code +abs-y+)))
         (cond
           ((= code +abs-x+) (setf (touchpad-st-x source) value))
           ((= code +abs-y+) (setf (touchpad-st-y source) value))))
        ((and (not (touchpad-mt-active source))
              (= type +ev-sync+) (= code +syn-report+))
           (let ((wx (map-x source (touchpad-st-x source)))
                 (wy (map-y source (touchpad-st-y source))))
             (cond
               ((touchpad-st-down source)
                (splash-at wx wy)
                (if (touchpad-st-active source)
                    (handle-move session 0 wx wy ts)
                    (handle-down session 0 wx wy ts)))
               ((touchpad-st-active source)
                (handle-up session 0 wx wy ts)))
             (setf (touchpad-st-active source) (touchpad-st-down source))))))))

(defun distance-2d (prev x y)
  (declare (type cons prev)
           (type number x y))
  (let ((dx (- (car prev) x))
        (dy (- (cdr prev) y)))
    (sqrt (+ (* dx dx) (* dy dy)))))

(defun pump-touchpad (source)
  "Read all available events and feed them. Non-blocking."
  (loop for ok = (multiple-value-bind (type code value sec usec)
                     (read-event (touchpad-fd source))
                   (and type (list type code value sec usec)))
        while ok
        do (apply #'handle-event source ok)))

(defun resolve-device (device)
  (or device
      (find-touchpad)
      (error "touchtoy: no touchpad found in /proc/bus/input/devices.~%~
              Pass :device \"/dev/input/eventN\" explicitly.")))

(defclass touchpad-monitor ()
  ((session :accessor session :initform nil)
   (last-trail :accessor last-trail :initform nil)))

(defmethod touchpad-emit ((app touchpad-monitor) gestures)
  (let ((recent (and (session app) (history (session app)))))
    (when recent (setf (last-trail app) (first recent))))
  (format t "~&gestures: (~{~A~^ ~})~%" (mapcar #'gesture->string gestures))
  (force-output))

(defun start-touchpad-monitor (&key (width 800) (height 600)
                                     (device nil) (grab nil) (use-water t)
                                     (invert-y nil))
  (let ((path (resolve-device device))
        (app (make-instance 'touchpad-monitor)))
    (format t "~&touchtoy: using ~A~@[ (EXCLUSIVE GRAB; touchpad won't move the cursor while the app runs)~]~%"
            path grab)
    (set-context :touchpad)
    (install-monitor-rules)
    (reset-buffer)
    (sdl2:with-init (:everything)
      (sdl2:with-window (win :title "touchtoy (touchpad)" :w width :h height
                              :flags '(:shown))
        (sdl2:with-renderer (rend win :flags '(:accelerated))
          (setf (session app)
                (make-input-session
                  :on-resolve (lambda (tokens mods)
                                (declare (ignore mods))
                                (touchpad-emit app tokens)
                                (feed-gestures tokens :touchpad))))
          (let* ((water (and use-water (make-water-surface :dest-w width :dest-h height)))
                 (source (make-touchpad-source path (session app) width height
                                                :grab grab :water water
                                                :invert-y invert-y)))
            (format t "~&Draw on the touchpad. ESC in the window quits.~%")
            (unwind-protect
                 (handler-case
                     (sdl2:with-event-loop (:method :poll)
                       (:quit ()
                        (when water (destroy-water-surface water))
                        t)
                       (:keydown (:keysym keysym)
                        (when (sdl2:scancode= (sdl2:scancode-value keysym)
                                              :scancode-escape)
                          (sdl2:push-event :quit)))
                        (:idle ()
                         (sdl2:delay 16)
                         (handler-case
                             (progn
                               (pump-touchpad source)
                               (maybe-emit (session app) (sdl2:get-ticks))
                               (when water
                                 (water-update water)
                                 (water-render water rend width height))
                               (unless water
                                 (sdl2:set-render-draw-color rend 12 12 18 255)
                                 (sdl2:render-clear rend))
                               (when (last-trail app)
                                 (draw-stroke rend (last-trail app) 200 200 220))
                               (render-active-fingers rend (session app))
                               (sdl2:render-present rend))
                           (error (e)
                             (format *error-output* "~&idle: ~A~%" e)
                             (force-output *error-output*)))))
                   (error (e)
                     (format *error-output* "~&event loop: ~A~%" e)
                     (force-output *error-output*)))
              (when water (destroy-water-surface water))
              (close-touchpad source))))))))

(defclass touchpad-canvas ()
  ((session :accessor session :initform nil)
   (objects :accessor objects :initform nil)
   (selected :accessor selected :initform nil)
   (width :reader canvas-width :initarg :width :initform 800)
   (height :reader canvas-height :initarg :height :initform 600)))

(defmethod initialize-instance :after ((app touchpad-canvas) &key)
  (setf (objects app)
        (list (make-tt-object :name "A" :x 220 :y 300 :color (list 220 100 80))
              (make-tt-object :name "B" :x 580 :y 300 :color (list 90  170 230)))))

(defmethod touchpad-emit ((app touchpad-canvas) gestures)
  (dolist (g gestures)
    (when (typep g 'tap-object)
      (setf (selected app) (tap-object-target g))))
  (format t "~&gestures: (~{~A~^ ~})   buffer: (~{~A~^ ~})~%"
          (mapcar #'gesture->string gestures)
          (mapcar #'gesture->string *buffer*))
  (force-output))

(defun install-touchpad-canvas-rules (app)
  (clear-rules :touchpad)
  (labels ((do-swap (ga gb)
            (let ((oa (tap-object-target ga)) (ob (tap-object-target gb)))
              (rotatef (tt-object-x oa) (tt-object-x ob))
              (rotatef (tt-object-y oa) (tt-object-y ob))
              (setf (selected app) nil)
              (format t "~&  >> SWAPPED ~A <-> ~A~%"
                      (tt-object-name oa) (tt-object-name ob)))))
    (defrule swap-with-line :touchpad
        ((a :tap-object) (b :tap-object) (l :line) :scratch) (ga gb gl gs)
      (declare (ignore gl gs))
      (do-swap ga gb))
    (defrule swap-with-corner :touchpad
        ((a :tap-object) (b :tap-object) (c :corner) :scratch) (ga gb gc gs)
      (declare (ignore gc gs))
      (do-swap ga gb))
    (defrule swap-bare :touchpad
        ((a :tap-object) (b :tap-object) :scratch) (ga gb gs)
      (declare (ignore gs))
      (do-swap ga gb)))
  (defrule move :touchpad ((o :tap-object) (l :line)) (go gl)
    (let* ((obj (tap-object-target go)) (dir (gesture-direction gl)))
      (multiple-value-bind (dx dy) (move-direction-offset dir)
        (incf (tt-object-x obj) dx)
        (incf (tt-object-y obj) dy))
      (setf (selected app) nil)
      (format t "~&  >> MOVED ~A ~A~%" (tt-object-name obj) dir)))
  (defrule reset :touchpad (:circle) (g)
    (declare (ignore g))
    (setf (objects app)
          (list (make-tt-object :name "A" :x 220 :y 300 :color (list 220 100 80))
                (make-tt-object :name "B" :x 580 :y 300 :color (list 90  170 230))))
    (setf (selected app) nil)
    (format t "~&  >> RESET~%")))

(defun start-touchpad-canvas (&key (width 800) (height 600)
                                    (device nil) (grab nil) (use-water t)
                                    (invert-y nil))
  (let ((path (resolve-device device))
        (app (make-instance 'touchpad-canvas :width width :height height)))
    (format t "~&touchtoy: using ~A~@[ (EXCLUSIVE GRAB; touchpad won't move the cursor while the app runs)~]~%"
            path grab)
    (set-context :touchpad)
    (install-touchpad-canvas-rules app)
    (reset-buffer)
    (format t "~&canvas: tap A, tap B, scratch to swap. circle resets.~%")
    (sdl2:with-init (:everything)
      (sdl2:with-window (win :title "touchtoy canvas (touchpad)" :w width :h height
                              :flags '(:shown))
        (sdl2:with-renderer (rend win :flags '(:accelerated))
          (setf (session app)
                (make-input-session
                   :on-resolve
                   (lambda (raw-list mods)
                     (declare (ignore mods))
                     (let ((annotated
                             (loop for g in raw-list
                                   collect (if (typep g 'dot)
                                               (let* ((pts (gesture-points g))
                                                      (p (and pts (first pts)))
                                                      (hit (and p (object-at app (point-x p) (point-y p)))))
                                                 (if hit (make-instance 'tap-object :points pts :target hit) g))
                                               g))))
                       (touchpad-emit app annotated)
                       (feed-gestures annotated :touchpad)))))
          (let* ((water (and use-water (make-water-surface :dest-w width :dest-h height)))
                 (source (make-touchpad-source path (session app) width height
                                                :grab grab :water water
                                                :invert-y invert-y)))
            (unwind-protect
                 (handler-case
                     (sdl2:with-event-loop (:method :poll)
                       (:quit ()
                        (when water (destroy-water-surface water))
                        t)
                       (:keydown (:keysym keysym)
                        (when (sdl2:scancode= (sdl2:scancode-value keysym)
                                              :scancode-escape)
                          (sdl2:push-event :quit)))
                        (:idle ()
                         (sdl2:delay 16)
                         (handler-case
                             (progn
                               (pump-touchpad source)
                               (maybe-emit (session app) (sdl2:get-ticks))
                               (when water
                                 (water-update water)
                                 (water-render water rend width height))
                               (unless water
                                 (sdl2:set-render-draw-color rend 12 12 18 255)
                                 (sdl2:render-clear rend))
                               (dolist (o (objects app))
                                 (apply #'fill-circle rend
                                        (round (tt-object-x o)) (round (tt-object-y o))
                                        (tt-object-r o) (tt-object-color o))
                                 (when (eq o (selected app))
                                   (draw-circle-outline rend
                                                        (round (tt-object-x o))
                                                        (round (tt-object-y o))
                                                        (+ (tt-object-r o) 6)
                                                        240 240 100)))
                               (render-active-fingers rend (session app))
                               (sdl2:render-present rend))
                           (error (e)
                             (format *error-output* "~&idle: ~A~%" e)
                             (force-output *error-output*)))))
                   (error (e)
                     (format *error-output* "~&event loop: ~A~%" e)
                     (force-output *error-output*)))
              (when water (destroy-water-surface water))
              (close-touchpad source))))))))

(defun render-active-fingers (renderer session)
  "Draw a small marker at each currently-pressed finger position."
  (maphash
   (lambda (finger stroke)
     (declare (ignore finger))
     (let ((last (first (stroke-points stroke))))
       (when last
         (draw-circle-outline renderer
                              (round (point-x last)) (round (point-y last))
                              14 220 240 255)
         (fill-circle renderer
                      (round (point-x last)) (round (point-y last))
                      5 240 250 255))))
   (active-strokes session)))
