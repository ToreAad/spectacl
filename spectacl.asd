(asdf:defsystem "spectacl"
  :version "0.1.0"
  :serial t
  :depends-on ()
  :in-order-to ((asdf:test-op (asdf:test-op "spectacl/tests")))
  :components ((:file "src/package")
               (:file "src/cli")
               (:file "src/transport")
               (:file "src/source")
               (:file "src/output")
               (:file "src/query")
               (:file "src/eval")
               (:file "src/structured")
               (:file "src/recompile")
               (:file "src/edit")
               (:file "src/main")))

(asdf:defsystem "spectacl/tests"
  :depends-on ("spectacl" "fiveam")
  :serial t
  :components ((:file "tests/package")
               (:file "tests/helpers")
               (:file "tests/cli")
               (:file "tests/transport")
               (:file "tests/query")
               (:file "tests/eval")
               (:file "tests/recompile")
               (:file "tests/fixtures")
               (:file "tests/structured")
               (:file "tests/edit")
               (:file "tests/main"))
  :perform (asdf:test-op (op c)
            (declare (ignore op c))
            (uiop:symbol-call :spectacl-tests :run-tests)))
