(in-package #:spelunk-tests)

(in-suite cli-suite)

(test parse-cli-defaults
  (let ((context (spelunk::parse-cli-arguments '("inspect" "target"))))
    (is (typep context 'spelunk::cli-context))
    (is (string= "localhost" (spelunk::cli-context-host context)))
    (is (= 4005 (spelunk::cli-context-port context)))
    (is (string= "CL-USER" (spelunk::cli-context-package context)))
    (is (string= "inspect" (spelunk::cli-context-command context)))
    (is (equal '("target") (spelunk::cli-context-command-arguments context)))))

(test parse-cli-help
  (is (eq :help (spelunk::parse-cli-arguments '("-h"))))
  (is (eq :help (spelunk::parse-cli-arguments '("--help")))))

(test parse-cli-valid-options
  (let ((context (spelunk::parse-cli-arguments
                  '("--host" "example.com"
                    "--port" "4010"
                    "--package" "MY-PACKAGE"
                    "signature"
                    "thing"))))
    (is (string= "example.com" (spelunk::cli-context-host context)))
    (is (= 4010 (spelunk::cli-context-port context)))
    (is (string= "MY-PACKAGE" (spelunk::cli-context-package context)))
    (is (string= "signature" (spelunk::cli-context-command context)))
    (is (equal '("thing") (spelunk::cli-context-command-arguments context)))))

(test parse-cli-duplicate-option-error
  (let ((condition (capture-spelunk-error
                    (lambda ()
                      (spelunk::parse-cli-arguments
                       '("--host" "localhost" "--host" "remote" "cmd"))))))
    (is (typep condition 'spelunk::spelunk-error))
    (is (string= "Duplicate option: --host"
                 (spelunk::spelunk-error-message condition)))
    (is-true (spelunk::spelunk-error-show-usage-p condition))))

(test parse-cli-invalid-port-error
  (let ((condition (capture-spelunk-error
                    (lambda ()
                      (spelunk::parse-cli-arguments
                       '("--port" "abc" "cmd"))))))
    (is (typep condition 'spelunk::spelunk-error))
    (is (string= "Port must be an integer: abc"
                 (spelunk::spelunk-error-message condition)))
    (is-true (spelunk::spelunk-error-show-usage-p condition))))

(test parse-cli-missing-value-error
  (let ((condition (capture-spelunk-error
                    (lambda ()
                      (spelunk::parse-cli-arguments
                       '("--package"))))))
    (is (typep condition 'spelunk::spelunk-error))
    (is (string= "Missing value for option: --package"
                 (spelunk::spelunk-error-message condition)))
    (is-true (spelunk::spelunk-error-show-usage-p condition))))

(test parse-cli-unknown-option-error
  (let ((condition (capture-spelunk-error
                    (lambda ()
                      (spelunk::parse-cli-arguments
                       '("--bogus" "cmd"))))))
    (is (typep condition 'spelunk::spelunk-error))
    (is (string= "Unknown option: --bogus"
                 (spelunk::spelunk-error-message condition)))
    (is-true (spelunk::spelunk-error-show-usage-p condition))))

(test parse-cli-missing-command-error
  (let ((condition (capture-spelunk-error
                    (lambda ()
                      (spelunk::parse-cli-arguments '())))))
    (is (typep condition 'spelunk::spelunk-error))
    (is (string= "Missing command"
                 (spelunk::spelunk-error-message condition)))
    (is-true (spelunk::spelunk-error-show-usage-p condition))))
