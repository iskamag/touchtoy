(asdf:defsystem #:touchtoy-morphic
  :description "A morphic / lively-kernel graphical design system on Trial.
                 Morphs are composable, live, directly-manipulable CLOS objects.
                 2D = SDF-shaded vector shapes; 3D = a Dreams-style SDF expression
                 tree (CPU-evaluable now, GL renderer later)."
  :author "Iska Mag"
  :license "MIT"
  :depends-on (#:touchtoy
               #:trial
               #:trial-glfw)
  :serial t
  ;; This .asd lives inside morphic/ alongside its files; no :module wrapper
  ;; (a :module would double the path to morphic/morphic/*.lisp).
  :components ((:file "package")
               (:file "math")
               (:file "sdf")
               (:file "morph")
               (:file "render")
               (:file "canvas")
               (:file "shapes")
               (:file "text")
               (:file "layouts")
               (:file "halo")
               (:file "tools")
               (:file "listener")
               (:file "inspector")
               (:file "browser")
               (:file "world")
               (:file "background")
               (:file "main")))
