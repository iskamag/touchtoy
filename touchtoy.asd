(asdf:defsystem #:touchtoy
  :description "Toy gesture-language interpreter"
  :author "iskam"
  :license "MIT"
  :depends-on (#:sdl2 #:cffi #:static-vectors)
  :serial t
  :components
  ((:file "package")
   (:file "src/stroke")
   (:file "src/language")
   (:file "src/language-standard")
   (:file "src/math")
   (:file "src/context")
   (:file "src/zones")
   (:file "src/modes")
   (:file "src/device")
   (:file "src/input")
   (:file "src/ui")
   (:file "src/evdev")
   (:file "src/water")
   (:file "apps/monitor")
   (:file "apps/capture")
   (:file "apps/canvas")
   (:file "apps/touchpad")))
