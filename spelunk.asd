(asdf:defsystem "spelunk"
  :version "0.1.0"
  :serial t
  :depends-on ()
  :in-order-to ((asdf:test-op (asdf:test-op "spelunk/tests")))
  :components ((:file "src/package")
               (:file "src/cli")
               (:file "src/transport")
               (:file "src/main")))

(asdf:defsystem "spelunk/tests"
  :depends-on ("spelunk" "fiveam")
  :serial t
  :components ((:file "tests/package")
               (:file "tests/helpers")
               (:file "tests/cli")
               (:file "tests/transport")
               (:file "tests/main"))
  :perform (asdf:test-op (op c)
            (declare (ignore op c))
            (uiop:symbol-call :spelunk-tests :run-tests)))
