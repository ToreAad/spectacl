(in-package #:spectacl-tests)

(in-suite cli-suite)

(test parse-cli-defaults
  (let ((context (spectacl::parse-cli-arguments '("inspect" "target"))))
    (is (typep context 'spectacl::cli-context))
    (is (string= "localhost" (spectacl::cli-context-host context)))
    (is (= 4005 (spectacl::cli-context-port context)))
    (is (string= "CL-USER" (spectacl::cli-context-package context)))
    (is (= 300000 (spectacl::cli-context-timeout-ms context)))
    (is (eq :text (spectacl::cli-context-format context)))
    (is (string= "inspect" (spectacl::cli-context-command context)))
    (is (equal '("target") (spectacl::cli-context-command-arguments context)))))

(test parse-cli-help
  (is (eq :help (spectacl::parse-cli-arguments '("-h"))))
  (is (eq :help (spectacl::parse-cli-arguments '("--help")))))

(test parse-cli-valid-options
  (let ((context (spectacl::parse-cli-arguments
                  '("--host" "example.com"
                    "--port" "4010"
                    "--package" "MY-PACKAGE"
                    "--timeout-ms" "2500"
                    "--format" "json"
                    "signature"
                    "thing"))))
    (is (string= "example.com" (spectacl::cli-context-host context)))
    (is (= 4010 (spectacl::cli-context-port context)))
    (is (string= "MY-PACKAGE" (spectacl::cli-context-package context)))
    (is (= 2500 (spectacl::cli-context-timeout-ms context)))
    (is (eq :json (spectacl::cli-context-format context)))
    (is (string= "signature" (spectacl::cli-context-command context)))
    (is (equal '("thing") (spectacl::cli-context-command-arguments context)))))

(test parse-cli-invalid-format-error
  (let ((condition (capture-spectacl-error
                    (lambda ()
                      (spectacl::parse-cli-arguments
                       '("--format" "yaml" "cmd"))))))
    (is (typep condition 'spectacl::spectacl-error))
    (is (string= "Format must be one of: text, lisp, json"
                 (spectacl::spectacl-error-message condition)))
    (is-true (spectacl::spectacl-error-show-usage-p condition))))

(test parse-cli-duplicate-option-error
  (let ((condition (capture-spectacl-error
                    (lambda ()
                      (spectacl::parse-cli-arguments
                       '("--host" "localhost" "--host" "remote" "cmd"))))))
    (is (typep condition 'spectacl::spectacl-error))
    (is (string= "Duplicate option: --host"
                 (spectacl::spectacl-error-message condition)))
    (is-true (spectacl::spectacl-error-show-usage-p condition))))

(test parse-cli-invalid-port-error
  (let ((condition (capture-spectacl-error
                    (lambda ()
                      (spectacl::parse-cli-arguments
                       '("--port" "abc" "cmd"))))))
    (is (typep condition 'spectacl::spectacl-error))
    (is (string= "Port must be an integer: abc"
                 (spectacl::spectacl-error-message condition)))
    (is-true (spectacl::spectacl-error-show-usage-p condition))))

(test parse-cli-invalid-timeout-error
  (let ((condition (capture-spectacl-error
                    (lambda ()
                      (spectacl::parse-cli-arguments
                       '("--timeout-ms" "0" "cmd"))))))
    (is (typep condition 'spectacl::spectacl-error))
    (is (string= "Timeout must be a positive integer in milliseconds or none: 0"
                 (spectacl::spectacl-error-message condition)))
    (is-true (spectacl::spectacl-error-show-usage-p condition))))

(test parse-cli-missing-value-error
  (let ((condition (capture-spectacl-error
                    (lambda ()
                      (spectacl::parse-cli-arguments
                       '("--package"))))))
    (is (typep condition 'spectacl::spectacl-error))
    (is (string= "Missing value for option: --package"
                 (spectacl::spectacl-error-message condition)))
    (is-true (spectacl::spectacl-error-show-usage-p condition))))

(test parse-cli-unknown-option-error
  (let ((condition (capture-spectacl-error
                    (lambda ()
                      (spectacl::parse-cli-arguments
                       '("--bogus" "cmd"))))))
    (is (typep condition 'spectacl::spectacl-error))
    (is (string= "Unknown option: --bogus"
                 (spectacl::spectacl-error-message condition)))
    (is-true (spectacl::spectacl-error-show-usage-p condition))))

(test parse-cli-missing-command-error
  (let ((condition (capture-spectacl-error
                    (lambda ()
                      (spectacl::parse-cli-arguments '())))))
    (is (typep condition 'spectacl::spectacl-error))
    (is (string= "Missing command"
                 (spectacl::spectacl-error-message condition)))
    (is-true (spectacl::spectacl-error-show-usage-p condition))))

(test parse-cli-environment-defaults
  (with-environment ("SPECTACL_HOST" "image.local"
                     "SPECTACL_PORT" "4101"
                     "SPECTACL_PACKAGE" "MY-APP")
    (let ((context (spectacl::parse-cli-arguments '("ping"))))
      (is (string= "image.local" (spectacl::cli-context-host context)))
      (is (= 4101 (spectacl::cli-context-port context)))
      (is (string= "MY-APP" (spectacl::cli-context-package context)))
      (is (string= "image.local:4101 (host from SPECTACL_HOST, port from SPECTACL_PORT)"
                   (spectacl::connection-target-description context))))))

(test parse-cli-flags-override-environment
  (with-environment ("SPECTACL_HOST" "image.local"
                     "SPECTACL_PORT" "4101"
                     "SPECTACL_PACKAGE" "MY-APP")
    (let ((context (spectacl::parse-cli-arguments
                    '("--port" "4200" "--package" "OTHER" "ping"))))
      (is (string= "image.local" (spectacl::cli-context-host context)))
      (is (= 4200 (spectacl::cli-context-port context)))
      (is (string= "OTHER" (spectacl::cli-context-package context)))
      (is (string= "image.local:4200 (host from SPECTACL_HOST, port from --port)"
                   (spectacl::connection-target-description context))))))

(test parse-cli-empty-environment-values-are-ignored
  (with-environment ("SPECTACL_HOST" "" "SPECTACL_PORT" "")
    (let ((context (spectacl::parse-cli-arguments '("ping"))))
      (is (string= "localhost" (spectacl::cli-context-host context)))
      (is (= 4005 (spectacl::cli-context-port context)))
      (is (string= "localhost:4005 (host from default, port from default)"
                   (spectacl::connection-target-description context))))))

(test parse-cli-invalid-environment-port-names-variable
  (with-environment ("SPECTACL_PORT" "abc")
    (let ((condition (capture-spectacl-error
                      (lambda ()
                        (spectacl::parse-cli-arguments '("ping"))))))
      (is (typep condition 'spectacl::spectacl-error))
      (is (string= "Invalid SPECTACL_PORT: Port must be an integer: abc"
                   (spectacl::spectacl-error-message condition))))))

(test environment-port-reaches-transport
  (with-environment ("SPECTACL_PORT" "4101")
    (let ((original (symbol-function 'spectacl::eval-with-slynk))
          (seen nil))
      (unwind-protect
           (progn
             (setf (symbol-function 'spectacl::eval-with-slynk)
                   (lambda (host port form &key package-name timeout-ms)
                     (declare (ignore form package-name timeout-ms))
                     (setf seen (list host port))
                     (values "" "3")))
             (capture-main-run '("eval" "(+ 1 2)"))
             (is (equal '("localhost" 4101) seen))
             (capture-main-run '("--port" "4300" "eval" "(+ 1 2)"))
             (is (equal '("localhost" 4300) seen)))
        (setf (symbol-function 'spectacl::eval-with-slynk) original)))))

(test quickstart-reports-resolved-target
  (with-environment ("SPECTACL_PORT" "4101")
    (multiple-value-bind (exit-code stdout stderr)
        (capture-main-run '("quickstart"))
      (is (= 0 exit-code))
      (is (search "Target: localhost:4101 (host from default, port from SPECTACL_PORT)"
                  stdout))
      (is (string= "" stderr)))))

(test usage-documents-environment-precedence
  (let ((text (with-output-to-string (stream)
                (spectacl::print-usage stream))))
    (is (search "SPECTACL_PORT" text))
    (is (search "built-in default < environment variable < command-line flag" text))))

(test parse-cli-timeout-none-disables-default
  (is-false (spectacl::cli-context-timeout-ms
             (spectacl::parse-cli-arguments '("--timeout-ms" "none" "ping"))))
  (with-environment ("SPECTACL_TIMEOUT_MS" "1500")
    (is (= 1500 (spectacl::cli-context-timeout-ms
                 (spectacl::parse-cli-arguments '("ping")))))))
