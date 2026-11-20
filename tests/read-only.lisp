(in-package #:spectacl-tests)

(in-suite cli-suite)

(defun call-main-counting-remote-calls (arguments)
  "Run ARGUMENTS with a Slynk stub that counts calls and answers like a
symbol-info query. Returns exit code, stdout, stderr and the call count."
  (let ((calls 0))
    (multiple-value-bind (exit-code stdout stderr)
        (call-main-with-stub arguments
                             (lambda (host port form &key package-name)
                               (declare (ignore host port form package-name))
                               (incf calls)
                               (values "" (make-printed-response :status :symbol-not-found) '())))
      (values exit-code stdout stderr calls))))

(test read-only-refuses-code-running-commands
  (dolist (arguments '(("eval" "(+ 1 2)")
                       ("class-of" "(make-thing)")
                       ("slots" "(make-thing)")
                       ("macroexpand" "(when x y)")
                       ("recompile" "cl-user::thing")
                       ("recompile-file" "thing.lisp")
                       ("replace-symbol" "thing" "new.lisp")
                       ("insert-before" "thing" "new.lisp")
                       ("insert-after" "thing" "new.lisp")))
    (multiple-value-bind (exit-code stdout stderr calls)
        (call-main-counting-remote-calls (cons "--read-only" arguments))
      (is (= 1 exit-code) "~A should fail" (first arguments))
      (is (string= "" stdout))
      (is (search (format nil "Refused in read-only mode: ~A" (first arguments)) stderr))
      (is (search "Allowed in read-only mode:" stderr))
      (is (= 0 calls) "~A must not reach the image" (first arguments)))))

(test read-only-json-envelope
  (multiple-value-bind (exit-code stdout stderr calls)
      (call-main-counting-remote-calls '("--read-only" "--format" "json" "eval" "(+ 1 2)"))
    (is (= 1 exit-code))
    (is (search "\"ok\":false,\"command\":\"eval\",\"status\":\"refused\",\"reason\":\"read-only\"" stdout))
    (is (string= "" stderr))
    (is (= 0 calls))))

(test read-only-from-environment
  (with-environment ("SPECTACL_READ_ONLY" "1")
    (multiple-value-bind (exit-code stdout stderr calls)
        (call-main-counting-remote-calls '("eval" "(+ 1 2)"))
      (declare (ignore stdout))
      (is (= 1 exit-code))
      (is (search "Refused in read-only mode" stderr))
      (is (= 0 calls))))
  (with-environment ("SPECTACL_READ_ONLY" "0")
    (is-false (spectacl::cli-context-read-only
               (spectacl::parse-cli-arguments '("eval" "1"))))))

(test read-only-allows-queries
  (dolist (arguments '(("symbol-info" "thing")
                       ("find-definition" "thing")
                       ("describe" "thing")))
    (multiple-value-bind (exit-code stdout stderr calls)
        (call-main-counting-remote-calls (cons "--read-only" arguments))
      (declare (ignore exit-code stdout))
      (is-false (search "Refused" stderr))
      (is (= 1 calls) "~A should reach the image" (first arguments)))))

(test read-only-allowed-list-excludes-refused-commands
  (let ((allowed (spectacl::read-only-allowed-commands)))
    (is (member "find-definition" allowed :test #'string=))
    (is (member "ping" allowed :test #'string=))
    (is-false (member "eval" allowed :test #'string=))
    (is-false (member "macroexpand" allowed :test #'string=))))
