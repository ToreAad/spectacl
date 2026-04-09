(in-package #:spectacl-tests)

(in-suite cli-suite)

(test parse-cli-defaults
  (let ((context (spectacl::parse-cli-arguments '("inspect" "target"))))
    (is (typep context 'spectacl::cli-context))
    (is (string= "localhost" (spectacl::cli-context-host context)))
    (is (= 4005 (spectacl::cli-context-port context)))
    (is (string= "CL-USER" (spectacl::cli-context-package context)))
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
                    "signature"
                    "thing"))))
    (is (string= "example.com" (spectacl::cli-context-host context)))
    (is (= 4010 (spectacl::cli-context-port context)))
    (is (string= "MY-PACKAGE" (spectacl::cli-context-package context)))
    (is (string= "signature" (spectacl::cli-context-command context)))
    (is (equal '("thing") (spectacl::cli-context-command-arguments context)))))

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
