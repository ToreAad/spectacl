(in-package #:spectacl-tests)

(in-suite main-suite)

(test run-cli-help
  (multiple-value-bind (exit-code stdout stderr)
      (capture-main-run '("-h"))
    (is (= 0 exit-code))
    (is (search "Usage: spectacl" stdout))
    (is (search "Global options:" stdout))
    (is (search "spectacl replace-symbol" stdout))
    (is (search "spectacl insert-before" stdout))
    (is (search "spectacl insert-after" stdout))
    (is (search "spectacl recompile" stdout))
    (is (search "spectacl recompile-file" stdout))
    (is (string= "" stderr))))

(test main-runtime-error-omits-usage
  (multiple-value-bind (exit-code stdout stderr)
      (capture-main-run '("missingcmd"))
    (is (= 1 exit-code))
    (is (string= "" stdout))
    (is (search "Unknown or unimplemented command: missingcmd" stderr))
    (is-false (search "Usage: spectacl" stderr))))

(test main-usage-error-includes-usage
  (multiple-value-bind (exit-code stdout stderr)
      (capture-main-run '("--port"))
    (is (= 1 exit-code))
    (is (string= "" stdout))
    (is (search "Missing value for option: --port" stderr))
    (is (search "Usage: spectacl" stderr))))

(test main-unhandled-error-path
  (let ((spectacl::*command-handlers* (make-hash-table :test #'equal)))
    (setf (gethash "explode" spectacl::*command-handlers*)
          (lambda (context)
            (declare (ignore context))
            (error "boom")))
    (multiple-value-bind (exit-code stdout stderr)
        (capture-main-run '("explode"))
      (is (= 1 exit-code))
      (is (string= "" stdout))
      (is (search "Unhandled error: boom" stderr))
      (is-false (search "Usage: spectacl" stderr)))))
