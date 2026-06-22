(in-package #:touchtoy)

(defclass water-surface ()
  ((grid-w :reader water-grid-w :initarg :grid-w :initform 800)
   (grid-h :reader water-grid-h :initarg :grid-h :initform 600)
   (cur :accessor water-cur)
   (prev :accessor water-prev)
   (damping :reader water-damping :initarg :damping :initform 0.978s0)
   (splash-strength :reader water-splash-strength :initarg :splash-strength :initform 1.5s0)
   (pixels :accessor water-pixels)
   (texture :accessor water-texture :initform nil)
   (dest-w :accessor water-dest-w :initarg :dest-w :initform 800)
   (dest-h :accessor water-dest-h :initarg :dest-h :initform 600)
   (deep-r :reader water-deep-r :initarg :deep-r :initform 6)
   (deep-g :reader water-deep-g :initarg :deep-g :initform 22)
   (deep-b :reader water-deep-b :initarg :deep-b :initform 52)
   (high-r :reader water-high-r :initarg :high-r :initform 160)
   (high-g :reader water-high-g :initarg :high-g :initform 220)
   (high-b :reader water-high-b :initarg :high-b :initform 240)))

(defun make-water-surface (&rest args &key (grid-w 800) (grid-h 600) (dest-w 800) (dest-h 600)
                           &allow-other-keys)
  (declare (ignore args))
  (let ((s (make-instance 'water-surface
                          :grid-w grid-w :grid-h grid-h
                          :dest-w dest-w :dest-h dest-h)))
    (let ((n (* grid-w grid-h)))
      (setf (water-cur s) (make-array n :element-type 'single-float :initial-element 0.0s0)
            (water-prev s) (make-array n :element-type 'single-float :initial-element 0.0s0)
            (water-pixels s) (static-vectors:make-static-vector
                              n :element-type '(unsigned-byte 32) :initial-element 0)))
    s))

(defun destroy-water-surface (s)
  (when (and (slot-boundp s 'texture) (water-texture s))
    (ignore-errors (sdl2:destroy-texture (water-texture s)))
    (setf (water-texture s) nil))
  (when (and (slot-boundp s 'pixels) (water-pixels s))
    (ignore-errors (static-vectors:free-static-vector (water-pixels s)))
    (setf (water-pixels s) nil)))

(defun water-splash (s fx fy &optional (strength nil))
  "Gaussian splash over a small area. Softer than a single-cell spike,
so noise from finger jitter doesn't make the surface scintillate."
  (let* ((w (water-grid-w s))
         (h (water-grid-h s))
         (cur (water-cur s))
         (val (coerce (or strength (water-splash-strength s)) 'single-float))
         (cx (round fx))
         (cy (round fy))
         (radius 3))
    (declare (type single-float val)
             (type (simple-array single-float (*)) cur)
             (type fixnum w h cx cy radius))
    (loop for dy of-type fixnum from (- radius) to radius
          for y of-type fixnum = (+ cy dy)
          when (and (<= 0 y (1- h)))
            do (loop for dx of-type fixnum from (- radius) to radius
                     for x of-type fixnum = (+ cx dx)
                     for dist2 of-type single-float =
                       (coerce (+ (* dx dx) (* dy dy)) 'single-float)
                      for weight of-type single-float =
                        (exp (- (/ dist2 2.5s0)))
                     when (and (<= 0 x (1- w)))
                       do (incf (aref cur (the fixnum (+ x (the fixnum (* y w)))))
                                (the single-float (* val weight)))))))

(defun water-update (s)
  (declare (optimize (speed 3) (safety 0)))
  (let ((cur (water-cur s))
        (prev (water-prev s))
        (w (water-grid-w s))
        (h (water-grid-h s))
        (damping (water-damping s)))
    (declare (type (simple-array single-float (*)) cur prev)
             (type fixnum w h)
             (type single-float damping))
    (loop for y of-type fixnum from 1 below (1- h)
          do (loop for x of-type fixnum from 1 below (1- w)
                   for idx of-type fixnum = (the fixnum (+ x (the fixnum (* y w))))
                   for sum of-type single-float =
                     (the single-float
                       (+ (aref cur (the fixnum (1- idx)))
                          (aref cur (the fixnum (1+ idx)))
                          (aref cur (the fixnum (- idx w)))
                          (aref cur (the fixnum (+ idx w)))))
                   for new-val of-type single-float =
                     (the single-float
                       (* damping
                          (the single-float
                            (- (the single-float (* sum 0.5s0))
                               (aref prev idx)))))
                   do (setf (aref prev idx) new-val)))
    (rotatef (water-cur s) (water-prev s))))

(defun water-render (s renderer &optional (dest-w nil dw-p) (dest-h nil dh-p))
  (unless (water-texture s)
    (setf (water-texture s)
          (sdl2:create-texture renderer :argb8888 :streaming
                               (water-grid-w s) (water-grid-h s)))
    (ignore-errors
      (cffi:foreign-funcall "SDL_SetTextureScaleMode"
                            :pointer (water-texture s)
                            :int 1 :int)))
  (let ((cur (water-cur s))
        (pixels (water-pixels s))
        (w (water-grid-w s))
        (h (water-grid-h s))
        (dr (water-deep-r s))
        (dg (water-deep-g s))
        (db (water-deep-b s))
        (hr (water-high-r s))
        (hg (water-high-g s))
        (hb (water-high-b s)))
    (declare (type (simple-array single-float (*)) cur)
             (type fixnum w h dr dg db hr hg hb))
    (loop for i of-type fixnum below (the fixnum (* w h))
          for hv of-type single-float = (aref cur i)
          for norm of-type single-float =
            (max 0.0s0 (min 1.0s0 (* (+ hv 2.0s0) 0.2s0)))
          for r of-type fixnum = (max 0 (min 255
                                            (the fixnum (+ dr (round (* norm hr))))))
          for g of-type fixnum = (max 0 (min 255
                                            (the fixnum (+ dg (round (* norm hg))))))
          for b of-type fixnum = (max 0 (min 255
                                            (the fixnum (+ db (round (* norm hb))))))
          do (setf (aref pixels i)
                   (logand #xFFFFFFFF
                           (logior #xFF000000
                                   (ash r 16)
                                   (ash g 8)
                                   b)))))
  (sdl2:update-texture (water-texture s) nil
                       (static-vectors:static-vector-pointer (water-pixels s))
                       (* (water-grid-w s) 4))
  (let ((dw (if dw-p dest-w (water-dest-w s)))
        (dh (if dh-p dest-h (water-dest-h s))))
    (sdl2:with-rects ((dst 0 0 dw dh))
      (sdl2:render-copy renderer (water-texture s) :dest-rect dst))))

(defun water-splash-window (s window-x window-y window-w window-h
                            &optional (strength nil))
  "Splash at window-pixel coords; converts to grid coords."
  (water-splash s
                (* (/ window-x window-w) (water-grid-w s))
                (* (/ window-y window-h) (water-grid-h s))
                strength))
