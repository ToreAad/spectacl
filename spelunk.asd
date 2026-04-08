(asdf:defsystem "spelunk"
  :version "0.1.0"
  :serial t
  :depends-on ()
  :components ((:file "src/package")
               (:file "src/cli")
               (:file "src/transport")
               (:file "src/main")))
