(in-package #:spectacl-tests)

(in-suite eval-suite)

(defun local-structured-eval-stub (host port form &key package-name)
  "Evaluate the remote eval wrapper FORM locally, as the image would, and
return its value printed like Slynk's echo."
  (declare (ignore host port))
  (let ((*package* (or (find-package (or package-name "CL-USER"))
                       (find-package "CL-USER"))))
    (values "" (prin1-to-string (eval (read-from-string form))) '())))

(defun run-structured-eval (arguments &key (stdin nil stdin-p))
  (if stdin-p
      (call-main-with-stub arguments #'local-structured-eval-stub :stdin stdin)
      (call-main-with-stub arguments #'local-structured-eval-stub)))

(test eval-json-single-value
  (multiple-value-bind (exit-code stdout stderr)
      (run-structured-eval '("--format" "json" "eval" "(+ 1 2)"))
    (is (= 0 exit-code))
    (is (string= (format nil "{\"ok\":true,\"command\":\"eval\",\"status\":\"ok\",\"result\":{\"values\":[\"3\"],\"output\":\"\"}}~%")
                 stdout))
    (is (string= "" stderr))))

(test eval-json-multiple-values-and-output
  (multiple-value-bind (exit-code stdout stderr)
      (run-structured-eval
       '("--format" "json" "eval"
         "(progn (format t \"hello~%\") (format *error-output* \"warn\") (values 1 \"two\" :three))"))
    (is (= 0 exit-code))
    (is (search "\"values\":[\"1\",\"\\\"two\\\"\",\":THREE\"]" stdout))
    (is (search "\"output\":\"hello\\nwarn\"" stdout))
    (is (string= "" stderr))))

(test eval-json-no-values-is-empty-array
  (multiple-value-bind (exit-code stdout stderr)
      (run-structured-eval '("--format" "json" "eval" "(values)"))
    (declare (ignore stderr))
    (is (= 0 exit-code))
    (is (search "\"values\":[]" stdout))))

(test eval-lisp-envelope-reads-back
  (multiple-value-bind (exit-code stdout stderr)
      (run-structured-eval '("--format" "lisp" "eval" "(values 4 5)"))
    (declare (ignore stderr))
    (is (= 0 exit-code))
    (let ((envelope (read-from-string stdout)))
      (is (eq t (getf envelope :ok)))
      (is (eq :ok (getf envelope :status)))
      (is (equal '("4" "5") (getf (getf envelope :result) :values))))))

(test eval-json-signalled-error
  (multiple-value-bind (exit-code stdout stderr)
      (run-structured-eval
       '("--format" "json" "eval" "(progn (princ \"before\") (error \"boom ~A\" 42))"))
    (is (= 1 exit-code))
    (is (search "\"ok\":false" stdout))
    (is (search "\"status\":\"eval-error\"" stdout))
    (is (search "\"message\":\"boom 42\"" stdout))
    (is (search "\"type\":\"COMMON-LISP:SIMPLE-ERROR\"" stdout))
    (is (search "\"output\":\"before\"" stdout))
    (is (search "\"values\":[]" stdout))
    (is (search "\"restarts\":[" stdout))
    (is (string= "" stderr))))

(test eval-lisp-error-lists-restarts-at-signal-time
  (multiple-value-bind (exit-code stdout stderr)
      (run-structured-eval
       '("--format" "lisp" "eval"
         "(with-simple-restart (use-new \"Use the new definition\") (error \"changed\"))"))
    (declare (ignore stderr))
    (is (= 1 exit-code))
    (let* ((envelope (read-from-string stdout))
           (condition (getf (getf envelope :result) :condition)))
      (is (eq :eval-error (getf envelope :status)))
      (is (string= "changed" (getf condition :message)))
      (is (find "Use the new definition"
                (getf condition :restarts)
                :key (lambda (restart) (getf restart :description))
                :test #'string=)))))

(test eval-json-unreadable-form-is-read-error
  (multiple-value-bind (exit-code stdout stderr)
      (run-structured-eval
       '("--format" "json" "eval" "(no-such-package-xyz::thing)"))
    (declare (ignore stderr))
    (is (= 1 exit-code))
    (is (search "\"status\":\"read-error\"" stdout))
    (is (search "\"condition\":{" stdout))))

(test eval-json-handled-errors-stay-inside-the-form
  (multiple-value-bind (exit-code stdout stderr)
      (run-structured-eval
       '("--format" "json" "eval" "(ignore-errors (error \"inner\"))"))
    (declare (ignore stderr))
    (is (= 0 exit-code))
    (is (search "\"values\":[\"NIL\",\"#<SIMPLE-ERROR" stdout))))

(test eval-json-reads-stdin
  (multiple-value-bind (exit-code stdout stderr)
      (run-structured-eval '("--format" "json" "eval" "--stdin")
                           :stdin (format nil "(* 6 7)~%"))
    (declare (ignore stderr))
    (is (= 0 exit-code))
    (is (search "\"values\":[\"42\"]" stdout))))

(test structured-eval-form-is-package-qualified
  (let ((form (spectacl::make-structured-eval-form "(+ 1 2)")))
    (is-false (search "SPECTACL::" form))
    (is (search "COMMON-LISP:LET" form))
    (is (search "COMMON-LISP-USER::ENCODE-RESULT" form))))

(test eval-text-separates-output-from-value
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("eval" "(progn (princ \"hi\") 3)")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values "hi" "3" '())))
    (is (= 0 exit-code))
    (is (string= (format nil "hi~%3~%") stdout))
    (is (string= "" stderr))))

(defun numbered-lines (count)
  (with-output-to-string (stream)
    (loop for index from 1 to count
          do (format stream "line ~D~%" index))))

(test cut-text-keeps-head-and-tail
  (multiple-value-bind (text cut-p)
      (spectacl::cut-text (numbered-lines 10) 4)
    (is-true cut-p)
    (is (string= (format nil "line 1~%line 2~%[... 6 lines cut; use --max-output all to see everything ...]~%line 9~%line 10~%")
                 text))))

(test cut-text-leaves-short-text-alone
  (multiple-value-bind (text cut-p)
      (spectacl::cut-text (numbered-lines 3) 3)
    (is-false cut-p)
    (is (string= (numbered-lines 3) text)))
  (multiple-value-bind (text cut-p)
      (spectacl::cut-text (numbered-lines 3) nil)
    (is-false cut-p)
    (is (string= (numbered-lines 3) text))))

(test cut-text-limits-characters-of-long-lines
  (multiple-value-bind (text cut-p)
      (spectacl::cut-text (make-string 1000 :initial-element #\a) 2)
    (is-true cut-p)
    (is (search "[... 800 characters cut" text))
    (is (< (length text) 300))))

(test parse-cli-max-output
  (is (= 200 (spectacl::cli-context-max-output
              (spectacl::parse-cli-arguments '("eval" "1")))))
  (is (= 5 (spectacl::cli-context-max-output
            (spectacl::parse-cli-arguments '("--max-output" "5" "eval" "1")))))
  (is-false (spectacl::cli-context-max-output
             (spectacl::parse-cli-arguments '("--max-output" "all" "eval" "1"))))
  (is (typep (capture-spectacl-error
              (lambda ()
                (spectacl::parse-cli-arguments '("--max-output" "0" "eval" "1"))))
             'spectacl::spectacl-error)))

(defun ten-thousand-line-stub (host port form &key package-name)
  (declare (ignore host port form package-name))
  (values (numbered-lines 10000) "42" '()))

(test eval-text-cuts-long-output-but-keeps-value
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub '("eval" "(dotimes (i 10000) (print i))")
                           #'ten-thousand-line-stub)
    (is (= 0 exit-code))
    (is (string= "" stderr))
    (is (search "[... 9800 lines cut; use --max-output all to see everything ...]" stdout))
    (is (search "line 1" stdout))
    (is (search "line 10000" stdout))
    (is (string= (format nil "~%42~%") (subseq stdout (- (length stdout) 4))))
    (is (< (count #\Newline stdout) 210))))

(test eval-text-max-output-all-keeps-everything
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub '("--max-output" "all" "eval" "(dotimes (i 10000) (print i))")
                           #'ten-thousand-line-stub)
    (declare (ignore stderr))
    (is (= 0 exit-code))
    (is-false (search "lines cut" stdout))
    (is (= 10001 (count #\Newline stdout)))))

(test eval-json-cuts-output-and-flags-truncation
  (multiple-value-bind (exit-code stdout stderr)
      (run-structured-eval
       '("--format" "json" "--max-output" "4" "eval"
         "(progn (dotimes (i 10) (format t \"~D~%\" i)) :done)"))
    (declare (ignore stderr))
    (is (= 0 exit-code))
    (is (search "\"values\":[\":DONE\"]" stdout))
    (is (search "lines cut" stdout))
    (is (search "\"truncated\":true" stdout))))
