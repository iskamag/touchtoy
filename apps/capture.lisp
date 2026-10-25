(in-package #:touchtoy)

;;; ============================================================
;;; Capture / replay tool for real touchpad input.
;;;
;;;   (touchtoy:capture-touchpad "strokes.txt")   -- grab the evdev touchpad,
;;;       draw gestures; each completed stroke is appended to the file and
;;;       classified live.  ESC in the window quits.
;;;   (touchtoy:capture "strokes.txt")             -- same, but using the mouse
;;;       (for testing on a machine without a touchpad).
;;;   (touchtoy:replay "strokes.txt")              -- read the file, classify
;;;       every captured stroke, print the tokens.
;;;
;;; The file format is one stroke per line, a Lisp-readable list of
;;; (x y t) triples:  ((300.0 200.0 0) (302.0 201.0 12000) ...)
;;; so you can also build test fixtures by hand and replay them.
;;; ============================================================

(defun %stroke->data (stroke)
  (loop for p in (stroke-points stroke)
        collect (list (point-x p) (point-y p) (point-time p))))

(defun %data->stroke (data &optional (finger 0))
  (make-stroke
   :points (loop for (x y tm) in data
                 collect (make-point :x (coerce x 'double-float)
                                     :y (coerce y 'double-float)
                                     :time (or tm 0)))
   :finger finger :start 0 :end 1000000))

(defun %append-stroke (path stroke)
  (with-open-file (s path :direction :output
                     :if-does-not-exist :create :if-exists :append)
    (write (%stroke->data stroke) :stream s :pretty nil :escape nil)
    (terpri s)
    (force-output s)))

(defun %read-strokes (path)
  (with-open-file (s path :direction :input :if-does-not-exist :error)
    (loop for form = (read s nil s)
          until (eq form s)
          collect form)))

(defun %describe-gesture (g)
  (case (gesture-kind g)
    (:line (list :line (gesture-direction g)))
    (:corner (let ((dir (gesture-direction g))
                   (ori (corner-orientation g)))
               (if ori (list :corner dir ori) (list :corner dir))))
    (:circle (list :circle (circle-orientation g)))
    (:diagonal-line (list :diagonal-line (gesture-direction g)))
    (:arc (list :arc (gesture-direction g) (arc-orientation g)))
    (:scratch (list :scratch (gesture-kind (scratch-inner g))))
    (:half-scratch (list :half-scratch (gesture-kind (half-scratch-inner g))
                         (half-scratch-direction g)))
    (:expand (list :expand (expand-count g)))
    (:shrink (list :shrink (shrink-count g)))
    (:modifier :modifier)
    (:dot :dot)
    (t (gesture-kind g))))

;; ------------------------------------------------------------
;; Capture app: records every completed stroke to a file.
;; ------------------------------------------------------------

(defclass capture-app ()
  ((session :accessor session :initform nil)
   (path :reader capture-path :initarg :path)
   (count :accessor capture-count :initform 0)
   (saved :accessor capture-saved :initform 0)   ; strokes already written
   (last-trail :accessor last-trail :initform nil)))

;; Save every stroke in the session history that hasn't been saved yet.
;; History only grows (emit-now never removes from it), so a running count
;; suffices.  Multitouch groups emit together and all their strokes get saved.
(defmethod capture-flush ((app capture-app))
  (let ((hist (history (session app))))
    (when (> (length hist) (capture-saved app))
      (loop for i from 0 below (- (length hist) (capture-saved app))
            for st = (nth i hist)
            when st
              do (incf (capture-count app))
                 (%append-stroke (capture-path app) st)
                 (setf (last-trail app) st))
      (setf (capture-saved app) (length hist))
      (format t "~&  [~d strokes saved]~%" (capture-count app)))))

(defun %make-capture-session (app)
  (make-input-session
   :on-resolve (lambda (tokens mods)
                 (declare (ignore mods))
                 (capture-flush app)
                 (format t "~&gesture: ~A~%" (gestures->string tokens))
                 (force-output))))

;; ------------------------------------------------------------
;; Touchpad capture (evdev).
;; ------------------------------------------------------------

(defun capture-touchpad (path &key (width 800) (height 600)
                              (device nil) (grab nil) (invert-y nil))
  "Grab the evdev touchpad; each completed stroke is appended to PATH and
   classified live.  ESC in the window quits."
  (let ((dev (resolve-device device))
        (app (make-instance 'capture-app :path path)))
    (format t "~&touchtoy: capturing touchpad ~A to ~A (ESC to stop)~%" dev path)
    (format t "~@[~&  (EXCLUSIVE GRAB; touchpad won't move the cursor while capturing)~]~%" grab)
    (sdl2:with-init (:everything)
      (sdl2:with-window (win :title "touchtoy capture" :w width :h height
                              :flags '(:shown))
        (sdl2:with-renderer (rend win :flags '(:accelerated))
          (setf (session app) (%make-capture-session app))
          (let ((source (make-touchpad-source dev (session app) width height
                                              :grab grab :water nil
                                              :invert-y invert-y)))
            (format t "~&Draw on the touchpad. ESC in the window quits.~%")
            (unwind-protect
                 (handler-case
                     (sdl2:with-event-loop (:method :poll)
                       (:quit () t)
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
                              (sdl2:set-render-draw-color rend 12 12 18 255)
                              (sdl2:render-clear rend)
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
              (close-touchpad source))))))))

;; ------------------------------------------------------------
;; Mouse capture (SDL2 only, no touchpad needed).
;; ------------------------------------------------------------

(defun capture (path &key (width 800) (height 600))
  "Open a window; each mouse stroke is appended to PATH and classified live.
   ESC to quit.  Use CAPTURE-TOUCHPAD for real touchpad input."
  (let ((app (make-instance 'capture-app :path path)))
    (format t "~&touchtoy: capturing mouse to ~A (ESC to stop)~%" path)
    (sdl2:with-init (:everything)
      (sdl2:with-window (win :title "touchtoy capture" :w width :h height
                              :flags '(:shown))
        (sdl2:with-renderer (rend win :flags '(:accelerated))
          (setf (session app) (%make-capture-session app))
          (sdl2:with-event-loop (:method :poll)
            (:quit () t)
            (:keydown (:keysym keysym)
             (when (sdl2:scancode= (sdl2:scancode-value keysym)
                                   :scancode-escape)
               (sdl2:push-event :quit)))
            (:mousebuttondown (:button button :x x :y y :timestamp ts)
             (when (= button 1) (handle-down (session app) :mouse x y ts)))
            (:mousemotion (:x x :y y :state state :timestamp ts)
             (when (logbitp 0 state) (handle-move (session app) :mouse x y ts)))
            (:mousebuttonup (:button button :x x :y y :timestamp ts)
             (when (= button 1) (handle-up (session app) :mouse x y ts)))
            (:fingerdown (:finger-id fid :x x :y y :timestamp ts)
             (handle-down (session app) fid (* x width) (* y height) ts))
            (:fingermotion (:finger-id fid :x x :y y :timestamp ts)
             (handle-move (session app) fid (* x width) (* y height) ts))
            (:fingerup (:finger-id fid :x x :y y :timestamp ts)
             (handle-up (session app) fid (* x width) (* y height) ts))
            (:idle ()
             (maybe-emit (session app) (sdl2:get-ticks))
             (sdl2:set-render-draw-color rend 12 12 18 255)
             (sdl2:render-clear rend)
             (when (last-trail app) (draw-stroke rend (last-trail app) 60 60 80))
             (let ((live (gethash :mouse (active-strokes (session app)))))
               (when live (draw-stroke rend live 235 235 235)))
             (sdl2:render-present rend))))))))

;; ------------------------------------------------------------
;; Replay: classify every captured stroke and print the tokens.
;; ------------------------------------------------------------

(defun replay (path &key (verbose t))
  "Read every captured stroke from PATH, classify it, print the token sequence.
   Returns a list of (stroke-data token-kind-list) pairs."
  (let ((strokes (%read-strokes path)))
    (format t "~&replay: ~d strokes from ~A~%" (length strokes) path)
    (loop for data in strokes
          for i from 1
          for stroke = (%data->stroke data)
          for tokens = (classify stroke)
          collect (cons data (mapcar #'gesture-kind tokens))
          do (when verbose
               (format t "~&[~d] ~d pts -> ~{~A~^, ~}~%"
                       i (length data) (mapcar #'%describe-gesture tokens))))))
