(in-package #:touchtoy)

(cffi:define-foreign-library libc
  (:default "libc.so.6"))
(cffi:use-foreign-library libc)

(cffi:defcfun ("open"  %open)  :int (path :string) (flags :int) (mode :int))
(cffi:defcfun ("read"  %read)  :long (fd :int) (buf :pointer) (count :long))
(cffi:defcfun ("close" %close) :int (fd :int))
(cffi:defcfun ("fcntl" %fcntl2) :int (fd :int) (cmd :int))
(cffi:defcfun ("fcntl" %fcntl3) :int (fd :int) (cmd :int) (arg :int))

(defun %ioctl (fd request arg-ptr)
  (cffi:foreign-funcall "ioctl" :int fd :unsigned-long request :pointer arg-ptr :int))

(defconstant +o-rdonly+     0)
(defconstant +o-nonblock+   2048)
(defconstant +f-getfl+      3)
(defconstant +f-setfl+      4)

(defconstant +ev-sync+      #x00)
(defconstant +ev-key+       #x01)
(defconstant +ev-abs+       #x03)
(defconstant +syn-report+   #x00)

(defconstant +abs-x+                #x00)
(defconstant +abs-y+                #x01)
(defconstant +abs-mt-slot+          #x2f)
(defconstant +abs-mt-position-x+    #x35)
(defconstant +abs-mt-position-y+    #x36)
(defconstant +abs-mt-tracking-id+   #x39)

(defconstant +btn-touch+       #x14a)
(defconstant +btn-tool-finger+ #x145)

(cffi:defcstruct input-event
  (tv-sec :long)
  (tv-usec :long)
  (type :uint16)
  (code :uint16)
  (value :int32))

(cffi:defcstruct absinfo
  (value :int32)
  (minimum :int32)
  (maximum :int32)
  (fuzz :int32)
  (flat :int32)
  (resolution :int32))

(defconstant +size-absinfo+ 24)

(defun ioc (dir type nr size)
  (logior (ash dir 30)
          (ash (char-code type) 8)
          (ash size 16)
          nr))

(defun eviocgrab ()    (ioc 1 #\E #x90 4))
(defun eviocgabs (abs) (ioc 2 #\E (+ #x40 abs) +size-absinfo+))

(defun open-device (path &key grab nonblock)
  (let ((fd (%open path +o-rdonly+ 0)))
    (when (minusp fd)
      (error "touchtoy: open ~A failed (permissions? add yourself to group 'input')"
             path))
    (when nonblock
      (let ((flags (%fcntl2 fd +f-getfl+)))
        (when (minusp (%fcntl3 fd +f-setfl+ (logior flags +o-nonblock+)))
          (%close fd)
          (error "touchtoy: fcntl O_NONBLOCK on ~A" path))))
    (when grab
      (cffi:with-foreign-object (arg :int)
        (setf (cffi:mem-ref arg :int) 1)
        (when (minusp (%ioctl fd (eviocgrab) arg))
          (%close fd)
          (error "touchtoy: EVIOCGRAB on ~A failed (already grabbed?)"
                 path))))
    fd))

(defun close-device (fd)
  (when (plusp fd) (%close fd))
  (values))

(defun read-event (fd)
  "Read one input_event. Returns (values type code value sec usec) or NIL."
  (cffi:with-foreign-object (ev '(:struct input-event))
    (let ((n (%read fd ev (cffi:foreign-type-size '(:struct input-event)))))
      (cond
        ((minusp n) nil)
        ((zerop n) nil)
        (t
         (values (cffi:foreign-slot-value ev '(:struct input-event) 'type)
                 (cffi:foreign-slot-value ev '(:struct input-event) 'code)
                 (cffi:foreign-slot-value ev '(:struct input-event) 'value)
                 (cffi:foreign-slot-value ev '(:struct input-event) 'tv-sec)
                 (cffi:foreign-slot-value ev '(:struct input-event) 'tv-usec)))))))

(defun query-absinfo (fd abs)
  "Return (values min max) for absolute axis ABS."
  (cffi:with-foreign-object (info '(:struct absinfo))
    (when (minusp (%ioctl fd (eviocgabs abs) info))
      (return-from query-absinfo (values 0 1)))
    (values (cffi:foreign-slot-value info '(:struct absinfo) 'minimum)
            (cffi:foreign-slot-value info '(:struct absinfo) 'maximum))))

(defun find-touchpad ()
  "Scan /proc/bus/input/devices; return \"/dev/input/eventN\" for the first
device whose name contains \"Touchpad\". NIL if none."
  (with-open-file (s #P"/proc/bus/input/devices" :if-does-not-exist nil)
    (unless s (return-from find-touchpad nil))
    (let (name handler)
      (loop for line = (read-line s nil nil)
            while line
            do (cond
                 ((uiop:string-prefix-p "N: Name=" line)
                  (setf name line handler nil))
                 ((uiop:string-prefix-p "H: Handlers=" line)
                  (setf handler line))
                 ((and handler name
                       (search "Touchpad" name :test #'char-equal)
                       (not (uiop:string-prefix-p "B:" line)))
                  (let* ((ep (search "event" handler))
                         (ns (and ep (+ ep 5))))
                    (when (and ns
                               (> (length handler) ns)
                               (digit-char-p (char handler ns)))
                      (return-from find-touchpad
                        (format nil "/dev/input/event~A"
                                (subseq handler ns
                                        (position-if (lambda (c)
                                                       (not (digit-char-p c)))
                                                     handler :start ns))))))))))))
