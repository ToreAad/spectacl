(in-package #:spectacl-tests)

(in-suite cli-suite)

(test parse-cli-defaults
  (let ((context (spectacl::parse-cli-arguments '("inspect" "target"))))
    (is (typep context 'spectacl::cli-context))
    (is (string= "localhost" (spectacl::cli-context-host context)))
    (is (= 4005 (spectacl::cli-context-port context)))
    (is (string= "CL-USER" (spectacl::cli-context-package context)))
    (is-false (spectacl::cli-context-timeout-ms context))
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
    (is (string= "Timeout must be a positive integer in milliseconds: 0"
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
