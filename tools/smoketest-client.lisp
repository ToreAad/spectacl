(require :asdf)
(asdf:load-system "spectacl")

(defparameter *smoketest-host*
  (or (uiop:getenv "SPECTACL_SMOKETEST_HOST")
      "localhost"))

(defparameter *smoketest-port*
  (parse-integer
   (or (uiop:getenv "SPECTACL_SMOKETEST_PORT")
       "4005")))

(defun port-string ()
  (write-to-string *smoketest-port*))

(defun capture-cli-run (arguments &key (stdin nil stdin-p))
  (let ((stdout (make-string-output-stream))
        (stderr (make-string-output-stream)))
    (let ((*standard-input* (if stdin-p
                                (make-string-input-stream (or stdin ""))
                                *standard-input*))
          (*standard-output* stdout)
          (*error-output* stderr))
      (values (spectacl:main arguments)
              (get-output-stream-string stdout)
              (get-output-stream-string stderr)))))

(defun fail-smoketest (control-string &rest arguments)
  (apply #'format *error-output* control-string arguments)
  (finish-output *error-output*)
  (sb-ext:exit :code 1 :abort t))

(defun assert-cli-success (label arguments predicate &key (stdin nil stdin-p))
  (multiple-value-bind (exit-code stdout stderr)
      (if stdin-p
          (capture-cli-run arguments :stdin stdin)
          (capture-cli-run arguments))
    (unless (= 0 exit-code)
      (fail-smoketest "~A failed with exit code ~D, stdout ~S, stderr ~S~%"
                      label
                      exit-code
                      stdout
                      stderr))
    (unless (string= "" stderr)
      (fail-smoketest "~A wrote to stderr: ~S~%" label stderr))
    (unless (funcall predicate stdout)
      (fail-smoketest "~A returned unexpected stdout: ~S~%" label stdout))
    stdout))

(defun assert-cli-failure (label arguments predicate &key (stdin nil stdin-p))
  (multiple-value-bind (exit-code stdout stderr)
      (if stdin-p
          (capture-cli-run arguments :stdin stdin)
          (capture-cli-run arguments))
    (when (= 0 exit-code)
      (fail-smoketest "~A unexpectedly succeeded, stdout ~S, stderr ~S~%"
                      label
                      stdout
                      stderr))
    (unless (string= "" stdout)
      (fail-smoketest "~A wrote to stdout on failure: ~S~%" label stdout))
    (unless (funcall predicate stderr)
      (fail-smoketest "~A returned unexpected stderr: ~S~%" label stderr))
    stderr))

(defun write-smoke-source (path function-name value)
  (with-open-file (stream path
                          :direction :output
                          :if-exists :supersede
                          :if-does-not-exist :create)
    (format stream "(in-package #:cl-user)~%")
    (format stream "(defun ~A () ~D)~%" function-name value)))

(defun make-temp-source-path ()
  (merge-pathnames (format nil "spectacl-smoketest-~A.lisp" (gensym))
                   (uiop:temporary-directory)))

(defun write-smoke-form (path form-text)
  (with-open-file (stream path
                          :direction :output
                          :if-exists :supersede
                          :if-does-not-exist :create)
    (write-string form-text stream)))

(defun edit-temp-artifacts (path)
  (directory
   (merge-pathnames ".spectacl-edit-*"
                    (make-pathname :name nil :type nil :defaults path))))

(defun string-contains-all-p (string substrings)
  (every (lambda (substring) (search substring string)) substrings))

(defun numeric-stdout-prefix-p (stdout expected)
  (let ((prefix (write-to-string expected)))
    (and (>= (length stdout) (length prefix))
         (string= prefix stdout :end2 (length prefix))
         (or (= (length stdout) (length prefix))
              (member (char stdout (length prefix))
                      '(#\Space #\Newline))))))

(defun smoketest-command-arguments (&rest arguments)
  (append (list "--host" *smoketest-host*
                "--port" (port-string))
          arguments))

(defun risky-fixture-asd-path ()
  (namestring
   (truename
    (merge-pathnames "tests/fixtures/risky-live-image/risky-live-image.asd"
                     (uiop:getcwd)))))

(defun load-risky-fixture-system-smoke-test ()
  (let ((form (format nil
                      "(progn (require :asdf) (funcall (symbol-function (find-symbol ~S ~S)) ~S) (funcall (symbol-function (find-symbol ~S ~S)) ~S) :risky-live-image-loaded)"
                      "LOAD-ASD"
                      "ASDF"
                      (risky-fixture-asd-path)
                      "LOAD-SYSTEM"
                      "ASDF"
                      "risky-live-image")))
    (assert-cli-success
     "Load risky fixture system"
     (smoketest-command-arguments "eval" form)
     (lambda (stdout)
       (search "RISKY-LIVE-IMAGE-LOADED" stdout)))))

(defun assert-risky-symbol-info (label symbol-name expected-substrings)
  (assert-cli-success
   label
   (smoketest-command-arguments "symbol-info" symbol-name)
   (lambda (stdout)
     (string-contains-all-p stdout expected-substrings))))

(defun assert-temp-function-value (label call-form expected)
  (assert-cli-success
   label
   (smoketest-command-arguments "eval" call-form)
   (lambda (stdout)
     (numeric-stdout-prefix-p stdout expected))))

(defun assert-temp-definition-location (label canonical-symbol path-string)
  (assert-cli-success
   label
   (smoketest-command-arguments "find-definition" canonical-symbol)
   (lambda (stdout)
     (string-contains-all-p stdout (list path-string ":")))))

(defun run-risky-fixture-introspection-smoke-test ()
  (load-risky-fixture-system-smoke-test)
  (assert-cli-success
   "Risky fixture system-files command"
   (smoketest-command-arguments "system-files" "risky-live-image")
   (lambda (stdout)
     (string-contains-all-p stdout
                            (list "risky-live-image.asd"
                                  "package.lisp"
                                  "macros-specials.lisp"
                                  "model.lisp"))))
  (assert-risky-symbol-info
   "Risky fixture function symbol-info"
   "risky-live-image.model:risk-summary"
   '("Symbol: RISKY-LIVE-IMAGE.MODEL:RISK-SUMMARY"
     "Kinds: function"
     "Source:"))
  (assert-risky-symbol-info
   "Risky fixture macro symbol-info"
   "risky-live-image.core:with-risk-context"
   '("Symbol: RISKY-LIVE-IMAGE.CORE:WITH-RISK-CONTEXT"
     "Kinds: macro"
     "Source:"))
  (assert-risky-symbol-info
   "Risky fixture class symbol-info"
   "risky-live-image.model:risk-item"
   '("Symbol: RISKY-LIVE-IMAGE.MODEL:RISK-ITEM"
     "Kinds: class"
     "Source:"))
  (assert-risky-symbol-info
   "Risky fixture special symbol-info"
   "risky-live-image.core:*risk-limit*"
   '("Symbol: RISKY-LIVE-IMAGE.CORE:*RISK-LIMIT*"
     "Kinds: variable"
     "Boundp: true"
     "Value: 10"))
  (assert-risky-symbol-info
   "Risky fixture generated function symbol-info"
   "risky-live-image.core:generated-risk-score"
   '("Symbol: RISKY-LIVE-IMAGE.CORE:GENERATED-RISK-SCORE"
     "Kinds: function"
     "Source:"))
  (assert-cli-success
   "Risky fixture methods command"
   (smoketest-command-arguments "methods" "risky-live-image.model:risk-score")
   (lambda (stdout)
     (string-contains-all-p stdout
                            '("RISKY-LIVE-IMAGE.MODEL:RISK-SCORE"
                              "specializers: RISK-ITEM"
                              "specializers: SPECIAL-RISK-ITEM"
                              "source:"))))
  (assert-cli-success
   "Risky fixture class-info command"
   (smoketest-command-arguments "class-info" "risky-live-image.model:risk-item")
   (lambda (stdout)
     (string-contains-all-p stdout
                            '("Class RISKY-LIVE-IMAGE.MODEL:RISK-ITEM"
                              "slot LEVEL"
                              "slot NAME"
                              "source:"))))
  (assert-cli-success
   "Risky fixture class-of command"
   (smoketest-command-arguments
    "class-of"
    "(risky-live-image.model:make-risk-item :name \"smoke\" :level 3)")
   (lambda (stdout)
     (string-contains-all-p stdout
                            '("Class RISKY-LIVE-IMAGE.MODEL:RISK-ITEM"
                              "source:"))))
  (assert-cli-success
   "Risky fixture slots command"
   (smoketest-command-arguments
    "slots"
    "(risky-live-image.model:make-risk-item :name \"smoke\" :level 3)")
   (lambda (stdout)
     (string-contains-all-p stdout
                            '("Class RISKY-LIVE-IMAGE.MODEL:RISK-ITEM"
                              "slot LEVEL | boundp: true | value: 3"
                              "slot NAME | boundp: true | value: \"smoke\""))))
  (assert-cli-success
   "Risky fixture subclasses command"
   (smoketest-command-arguments "subclasses" "risky-live-image.model:risk-item")
   (lambda (stdout)
     (string-contains-all-p stdout
                            '("Subclass RISKY-LIVE-IMAGE.MODEL:SPECIAL-RISK-ITEM"
                              "source:"))))
  (assert-cli-success
   "Risky fixture macroexpand command"
   (smoketest-command-arguments
    "macroexpand"
    "(risky-live-image.core:with-risk-context (7) (risky-live-image.core:generated-risk-score 2))")
   (lambda (stdout)
     (string-contains-all-p stdout
                            '("LET"
                              "RISKY-LIVE-IMAGE.CORE:*RISK-LIMIT*"
                              "RISKY-LIVE-IMAGE.CORE:GENERATED-RISK-SCORE"))))
  (assert-cli-success
   "Risky fixture find-variable-refs command"
   (smoketest-command-arguments
    "find-variable-refs"
    "risky-live-image.core:*risk-limit*"
    "--mode"
    "refs")
   (lambda (stdout)
     (string-contains-all-p stdout
                            '("reference"
                              "RISK-LIMIT")))))

(defun run-recompile-file-smoke-phase (path-string function-name canonical-symbol call-form)
  (write-smoke-source path-string function-name 7)
  (assert-cli-success
   "Recompile-file command"
   (smoketest-command-arguments "recompile-file" path-string)
   (lambda (stdout)
     (string-contains-all-p stdout
                            (list "Compiled and loaded"
                                  path-string))))
  (assert-temp-function-value "Eval temp function after recompile-file" call-form 7)
  (assert-temp-definition-location "Find-definition temp function after recompile-file"
                                   canonical-symbol
                                   path-string))

(defun run-recompile-symbol-smoke-phase (path-string function-name canonical-symbol call-form)
  (write-smoke-source path-string function-name 9)
  (assert-cli-success
   "Recompile command"
   (smoketest-command-arguments "recompile" canonical-symbol)
   (lambda (stdout)
     (search (format nil "Recompiled ~A" canonical-symbol) stdout)))
  (assert-temp-function-value "Eval temp function after recompile" call-form 9)
  (assert-temp-definition-location "Find-definition temp function after recompile"
                                   canonical-symbol
                                   path-string))

(defun run-recompile-workflow-smoke-test ()
  (let* ((path (make-temp-source-path))
         (function-name (format nil "spectacl-smoketest-~A"
                                 (string-downcase (symbol-name (gensym "FN-")))))
         (canonical-symbol (format nil "COMMON-LISP-USER::~A"
                                   (string-upcase function-name)))
         (call-form (format nil "(~A)" function-name))
         (path-string (namestring path)))
    (unwind-protect
         (progn
           (run-recompile-file-smoke-phase path-string
                                           function-name
                                           canonical-symbol
                                           call-form)
           (run-recompile-symbol-smoke-phase path-string
                                             function-name
                                             canonical-symbol
                                             call-form))
      (when (probe-file path)
        (delete-file path)))))

(defun run-runtime-introspection-smoke-test ()
  (let* ((path (make-temp-source-path))
         (parent-name (format nil "spectacl-smoketest-parent-~A"
                              (string-downcase (symbol-name (gensym "CLS-")))))
         (child-name (format nil "spectacl-smoketest-child-~A"
                             (string-downcase (symbol-name (gensym "CLS-")))))
         (maker-name (format nil "spectacl-smoketest-instance-~A"
                             (string-downcase (symbol-name (gensym "FN-")))))
         (canonical-child (format nil "COMMON-LISP-USER::~A"
                                  (string-upcase child-name)))
         (path-string (namestring path)))
    (unwind-protect
         (progn
           (write-smoke-form
            path-string
            (format nil
                    "(in-package #:cl-user)~%(defclass ~A () ())~%(defclass ~A (~A) ((value :initform 17)))~%(defun ~A () (make-instance '~A))~%"
                    parent-name
                    child-name
                    parent-name
                    maker-name
                    child-name))
           (assert-cli-success
            "Load temp source for runtime introspection"
            (smoketest-command-arguments "recompile-file" path-string)
            (lambda (stdout)
              (string-contains-all-p stdout
                                     (list "Compiled and loaded"
                                           path-string))))
           (assert-cli-success
            "Class-of command"
            (smoketest-command-arguments "class-of" (format nil "(~A)" maker-name))
            (lambda (stdout)
              (and (search "Class" stdout)
                   (search canonical-child stdout))))
           (assert-cli-success
            "Slots command"
            (smoketest-command-arguments "slots" (format nil "(~A)" maker-name))
            (lambda (stdout)
              (and (search canonical-child stdout)
                   (search "slot VALUE | boundp: true | value: 17" stdout))))
           (assert-cli-success
            "Subclasses command"
            (smoketest-command-arguments "subclasses" parent-name)
            (lambda (stdout)
              (search canonical-child stdout))))
      (when (probe-file path)
        (delete-file path)))))

(defun run-edit-workflow-smoke-test ()
  (let* ((source-path (make-temp-source-path))
         (replacement-path (make-temp-source-path))
         (failing-replacement-path (make-temp-source-path))
         (function-name (format nil "spectacl-smoketest-edit-~A"
                                (string-downcase (symbol-name (gensym "FN-")))))
         (canonical-symbol (format nil "COMMON-LISP-USER::~A"
                                   (string-upcase function-name)))
         (call-form (format nil "(~A)" function-name))
         (source-path-string (namestring source-path))
         (replacement-path-string (namestring replacement-path))
         (failing-path-string (namestring failing-replacement-path)))
    (unwind-protect
         (progn
           (write-smoke-source source-path-string function-name 9)
           (assert-cli-success
            "Load temp source for edit workflow"
            (smoketest-command-arguments "recompile-file" source-path-string)
            (lambda (stdout)
              (string-contains-all-p stdout
                                     (list "Compiled and loaded"
                                           source-path-string))))
           (write-smoke-form replacement-path-string
                             (format nil "(defun ~A () 11)~%" function-name))
           (assert-cli-success
            "Replace-symbol command"
            (smoketest-command-arguments
             "replace-symbol" "--stdin" "--recompile" function-name)
            (lambda (stdout)
              (search (format nil "Replaced COMMON-LISP-USER::~A" (string-upcase function-name))
                      stdout))
            :stdin (format nil "(defun ~A () 11)~%" function-name))
           (assert-temp-function-value "Eval temp function after replace-symbol" call-form 11)
           (unless (search "(defun" (uiop:read-file-string source-path-string))
             (fail-smoketest "Edit workflow source file was not rewritten as expected~%"))
           (write-smoke-form failing-path-string
                             (format nil "(defun ~A () (handler-case 1 (error)))~%"
                                     function-name))
           (let ((artifacts-before (length (edit-temp-artifacts source-path))))
             (assert-cli-failure
              "Replace-symbol rollback command"
              (smoketest-command-arguments
               "replace-symbol"
               "--recompile"
               "--rollback-on-compile-failure"
               function-name
               failing-path-string)
              (lambda (stderr)
                (and (search "recompilation failed" stderr)
                     (search "rolled back" stderr))))
             (unless (string= (format nil "(in-package #:cl-user)~%(defun ~A () 11)~%"
                                      function-name)
                              (uiop:read-file-string source-path-string))
               (fail-smoketest "Rollback did not restore the prior source file contents~%"))
             (unless (= artifacts-before
                        (length (edit-temp-artifacts source-path)))
               (fail-smoketest "Edit workflow left temporary files behind~%")))
           (assert-temp-function-value "Eval temp function after rollback" call-form 11)
           (assert-temp-definition-location "Find-definition temp function after edit workflow"
                                            canonical-symbol
                                            source-path-string))
      (dolist (path (list source-path replacement-path failing-replacement-path))
        (when (probe-file path)
          (delete-file path))))))

(defun fixture-style-smoke-source (package-name extra-value)
  (format nil
          "(defpackage #:~A (:use #:cl) (:export #:fixture-score #:*fixture-limit*))~%(in-package #:~A)~%(defparameter *fixture-limit* 4)~%(defun fixture-score (value) (+ value *fixture-limit* ~D))~%"
          package-name
          package-name
          extra-value))

(defun write-fixture-style-smoke-source (path package-name extra-value)
  (write-smoke-form path (fixture-style-smoke-source package-name extra-value)))

(defun run-fixture-style-edit-workflow-smoke-test ()
  (let* ((source-path (make-temp-source-path))
         (failing-replacement-path (make-temp-source-path))
         (package-name (format nil "spectacl-smoke-fixture-~A"
                               (string-downcase (symbol-name (gensym "PKG-")))))
         (canonical-symbol (format nil "~A:FIXTURE-SCORE"
                                   (string-upcase package-name)))
         (call-form (format nil "(~A:fixture-score 5)" package-name))
         (source-path-string (namestring source-path))
         (failing-path-string (namestring failing-replacement-path))
         (successful-source (fixture-style-smoke-source package-name 10)))
    (unwind-protect
         (progn
           (write-fixture-style-smoke-source source-path-string package-name 0)
           (assert-cli-success
            "Load fixture-style temp source for edit workflow"
            (smoketest-command-arguments "recompile-file" source-path-string)
            (lambda (stdout)
              (string-contains-all-p stdout
                                     (list "Compiled and loaded"
                                           source-path-string))))
           (assert-temp-function-value
            "Eval fixture-style temp function before edit"
            call-form
            9)
           (assert-cli-success
            "Replace fixture-style symbol command"
            (smoketest-command-arguments
             "replace-symbol" "--stdin" "--recompile" canonical-symbol)
            (lambda (stdout)
              (search (format nil "Replaced ~A" canonical-symbol) stdout))
            :stdin "(defun fixture-score (value) (+ value *fixture-limit* 10))")
           (assert-temp-function-value
            "Eval fixture-style temp function after edit"
            call-form
            19)
           (unless (string= successful-source
                            (uiop:read-file-string source-path-string))
             (fail-smoketest "Fixture-style edit did not produce expected source contents~%"))
           (write-smoke-form failing-path-string
                             "(defun fixture-score (value) (handler-case value (error)))")
           (let ((artifacts-before (length (edit-temp-artifacts source-path))))
             (assert-cli-failure
              "Replace fixture-style rollback command"
              (smoketest-command-arguments
               "replace-symbol"
               "--recompile"
               "--rollback-on-compile-failure"
               canonical-symbol
               failing-path-string)
              (lambda (stderr)
                (and (search "recompilation failed" stderr)
                     (search "rolled back" stderr))))
             (unless (string= successful-source
                              (uiop:read-file-string source-path-string))
               (fail-smoketest "Fixture-style rollback did not restore source contents~%"))
             (unless (= artifacts-before
                        (length (edit-temp-artifacts source-path)))
               (fail-smoketest "Fixture-style rollback left temporary files behind~%")))
           (assert-temp-function-value
            "Eval fixture-style temp function after rollback"
            call-form
            19)
           (assert-temp-definition-location
            "Find-definition fixture-style temp function after edit workflow"
            canonical-symbol
            source-path-string))
      (dolist (path (list source-path failing-replacement-path))
        (when (probe-file path)
          (delete-file path))))))

(defun run-basic-smoke-test ()
  (assert-cli-success
   "Ping command"
   (smoketest-command-arguments "ping")
   (lambda (stdout)
     (and (search "Pong from" stdout)
          (search "implementation:" stdout))))

  (assert-cli-success
   "Image-info command"
   (smoketest-command-arguments "image-info")
   (lambda (stdout)
     (and (search "Implementation:" stdout)
          (search "Current directory:" stdout))))

  (assert-cli-success
   "Capabilities command"
   (smoketest-command-arguments "capabilities")
   (lambda (stdout)
     (and (search "file-discovery" stdout)
          (search "system-discovery" stdout))))

  (assert-cli-success
   "System-files command"
   (smoketest-command-arguments "system-files" "spectacl")
   (lambda (stdout)
     (and (search "spectacl.asd" stdout)
          (search "src/structured.lisp" stdout))))

  (assert-cli-success
   "Eval command"
   (list "--host" *smoketest-host*
         "--port" (port-string)
         "eval"
         "(+ 1 2)")
   (lambda (stdout)
     (numeric-stdout-prefix-p stdout 3)))

  (assert-cli-success
   "Eval stdin command"
   (list "--host" *smoketest-host*
         "--port" (port-string)
         "eval"
         "--stdin")
   (lambda (stdout)
     (numeric-stdout-prefix-p stdout 7))
   :stdin (format nil "(+ 3 4)~%"))

  (assert-cli-success
   "Signature command"
   (list "--host" *smoketest-host*
         "--port" (port-string)
         "signature"
         "spectacl:main")
   (lambda (stdout)
     (search "ARGUMENTS" stdout)))

  (assert-cli-success
   "Find-definition command"
   (list "--host" *smoketest-host*
         "--port" (port-string)
         "find-definition"
         "spectacl:main")
   (lambda (stdout)
     (string-contains-all-p stdout
                            (list "src/main.lisp" ":")))))

(defun assert-cli-exit (label arguments expected-exit-code predicate)
  "Run ARGUMENTS and check the exit code and STDOUT (machine-readable
failures are written to stdout)."
  (multiple-value-bind (exit-code stdout stderr)
      (capture-cli-run arguments)
    (unless (= expected-exit-code exit-code)
      (fail-smoketest "~A exited with ~D instead of ~D, stdout ~S, stderr ~S~%"
                      label exit-code expected-exit-code stdout stderr))
    (unless (funcall predicate stdout)
      (fail-smoketest "~A returned unexpected stdout: ~S~%" label stdout))
    stdout))

(defun run-structured-eval-smoke-test ()
  (assert-cli-exit
   "Eval JSON values and output"
   (smoketest-command-arguments "--format" "json" "eval"
                                "(progn (princ \"smoke\") (values 1 \"two\"))")
   0
   (lambda (stdout)
     (string-contains-all-p stdout
                            '("\"status\":\"ok\""
                              "\"values\":[\"1\",\"\\\"two\\\"\"]"
                              "\"output\":\"smoke\""))))
  (assert-cli-exit
   "Eval JSON error"
   (smoketest-command-arguments "--format" "json" "eval" "(error \"smoke json boom\")")
   1
   (lambda (stdout)
     (string-contains-all-p stdout
                            '("\"status\":\"eval-error\""
                              "\"message\":\"smoke json boom\""
                              "\"type\":\"COMMON-LISP:SIMPLE-ERROR\""))))
  (assert-cli-success
   "Text eval long string"
   (smoketest-command-arguments "eval" "(make-string 400 :initial-element #\\a)")
   (lambda (stdout)
     (and (search (make-string 400 :initial-element #\a) stdout)
          (not (search "elided" stdout)))))
  (assert-cli-success
   "Text eval long string cut by --max-output"
   (smoketest-command-arguments "--max-output" "2" "eval"
                                "(make-string 400 :initial-element #\\a)")
   (lambda (stdout)
     (search "characters cut; use --max-output all" stdout)))
  (assert-cli-success
   "Eval output limit"
   (smoketest-command-arguments "--max-output" "10" "eval"
                                "(progn (dotimes (i 1000) (print i)) :limited)")
   (lambda (stdout)
     (and (search "lines cut" stdout)
          (search ":LIMITED" stdout)
          (< (count #\Newline stdout) 20)))))

(defun slynk-worker-count-form ()
  "(count \"slynk-worker\" (sb-thread:list-all-threads) :key (function sb-thread:thread-name) :test (function equal))")

(defun run-debugger-fail-fast-smoke-test ()
  (let ((start (get-internal-real-time)))
    (assert-cli-failure
     "Eval entering the debugger"
     (smoketest-command-arguments "eval" "(error \"smoke boom\")")
     (lambda (stderr)
       (string-contains-all-p stderr
                              '("entered the debugger"
                                "smoke boom"
                                "[Condition of type SIMPLE-ERROR]"
                                "Restarts:"))))
    (let ((seconds (/ (- (get-internal-real-time) start)
                      internal-time-units-per-second)))
      (when (> seconds 5)
        (fail-smoketest "Eval entering the debugger took ~,1F seconds~%" seconds))))
  (assert-cli-exit
   "JSON eval entering the debugger"
   (smoketest-command-arguments "--format" "json" "eval" "(break \"smoke break\")")
   1
   (lambda (stdout)
     (string-contains-all-p stdout
                            '("\"status\":\"debugger\""
                              "\"message\":\"smoke break\""
                              "\"aborted\":true"))))
  ;; An aborted request leaves no worker thread waiting in the debugger:
  ;; only the worker serving this eval is left.
  (assert-temp-function-value "No lingering debugger threads"
                              (slynk-worker-count-form)
                              1))

(defun foreign-features-form (feature-name)
  ;; A fresh name each run, so the push always changes *features*.
  (setf feature-name (format nil "~A-~A" feature-name (symbol-name (gensym))))
  (format nil "(progn (unless (find-package \"SPECTACL-FIXTURE-FEATURES\") (make-package \"SPECTACL-FIXTURE-FEATURES\" :use nil)) (pushnew (intern ~S \"SPECTACL-FIXTURE-FEATURES\") *features*) :feature-pushed)"
          feature-name))

(defun run-foreign-features-smoke-test ()
  ;; Like CFFI-FEATURES:UNIX: a feature from a package spectacl doesn't
  ;; have. Changing *features* during a call makes Slynk send :new-features.
  (assert-cli-success
   "Eval pushing a foreign-package feature"
   (smoketest-command-arguments "eval" (foreign-features-form "SMOKE-FEATURE"))
   (lambda (stdout)
     (search "FEATURE-PUSHED" stdout)))
  (assert-cli-success
   "Ping with a foreign-package feature present"
   (smoketest-command-arguments "ping")
   (lambda (stdout)
     (search "Pong from" stdout)))
  (assert-cli-success
   "Eval changing foreign-package features during the call"
   (smoketest-command-arguments "eval" (foreign-features-form "SMOKE-FEATURE-2"))
   (lambda (stdout)
     (search "FEATURE-PUSHED" stdout)))
  (assert-temp-function-value "Eval after foreign-package features changed"
                              "(+ 40 2)"
                              42))

(defun run-read-only-smoke-test ()
  (assert-cli-success
   "Read-only find-definition"
   (smoketest-command-arguments "--read-only" "find-definition" "spectacl:main")
   (lambda (stdout)
     (search "src/main.lisp" stdout)))
  (assert-cli-failure
   "Read-only eval"
   (smoketest-command-arguments "--read-only" "eval" "(+ 1 2)")
   (lambda (stderr)
     (search "Refused in read-only mode: eval" stderr))))

(defun run-find-source-smoke-test ()
  (let* ((path (make-temp-source-path))
         (path-string (namestring path))
         (table (format nil "*spectacl-smoke-handlers-~A*"
                        (string-downcase (symbol-name (gensym "T-"))))))
    (unwind-protect
         (progn
           (write-smoke-form
            path-string
            (format nil "(in-package #:cl-user)~%(defvar ~A (make-hash-table :test 'equal))~%(setf (gethash \"x\" ~A)~%      (let ((count 0)) (lambda () (incf count))))~%"
                    table table))
           (assert-cli-success
            "Load temp source for find-source"
            (smoketest-command-arguments "recompile-file" path-string)
            (lambda (stdout) (search "Compiled and loaded" stdout)))
           (assert-cli-exit
            "Find-source of a closure in a hash table"
            (smoketest-command-arguments "--format" "json" "find-source"
                                         (format nil "(gethash \"x\" ~A)" table))
            0
            (lambda (stdout)
              (string-contains-all-p stdout
                                     (list "\"status\":\"ok\""
                                           (format nil "\"file\":\"~A\"" path-string)
                                           "\"line\":4"))))
           (assert-cli-success
            "Find-source of a non-function"
            (smoketest-command-arguments "find-source" "(+ 1 2)")
            (lambda (stdout) (search "Not a function" stdout))))
      (when (probe-file path)
        (delete-file path)))))

(defun smoke-suffix ()
  (string-downcase (symbol-name (gensym "S"))))

(defun source-offset-of (content needle)
  (1+ (search needle content)))

(defun run-stale-source-smoke-test ()
  ;; A file edited after it was loaded: the image's locations for the
  ;; definitions below the edit now point at their neighbours.
  (let* ((path (make-temp-source-path))
         (path-string (namestring path))
         (new-form-path (make-temp-source-path))
         (suffix (smoke-suffix))
         (target (format nil "stale-target-~A" suffix))
         (target-symbol (format nil "cl-user::~A" target))
         (maker-symbol (format nil "cl-user::make-stale-box-~A" suffix))
         (head (format nil "(in-package #:cl-user)~%~%(defvar *stale-a-~A* 1)~%" suffix))
         (tail (format nil "~%(define-condition stale-condition-~A (error) ())~%~%(defstruct stale-box-~A value)~%"
                       suffix suffix))
         (target-form (lambda (value)
                        (format nil "(defun ~A ()~%  ~D)" target value)))
         (edited (format nil "~A~%(defvar *stale-b-~A* 2)~%~A~%~A~%"
                         head suffix tail (funcall target-form 2))))
    (unwind-protect
         (progn
           (write-smoke-form path-string
                             (format nil "~A~A~%~A~%" head tail (funcall target-form 1)))
           (assert-cli-success
            "Load source for the stale-location checks"
            (smoketest-command-arguments "recompile-file" path-string)
            (lambda (stdout) (search "Compiled and loaded" stdout)))
           ;; File write dates have a resolution of one second.
           (sleep 1.1)
           (write-smoke-form path-string edited)
           (assert-cli-success
            "Find-definition after a form was added above"
            (smoketest-command-arguments "find-definition" target-symbol)
            (lambda (stdout)
              (search (format nil "~A:~D" path-string
                              (source-offset-of edited (format nil "(defun ~A" target)))
                      stdout)))
           (assert-cli-success
            "Recompile after a form was added above"
            (smoketest-command-arguments "recompile" target-symbol)
            (lambda (stdout) (search "Recompiled" stdout)))
           (assert-temp-function-value "Recompile compiled the named definition"
                                       (format nil "(~A)" target)
                                       2)
           (assert-cli-failure
            "Recompile of a definition that no form names, in a changed file"
            (smoketest-command-arguments "recompile" maker-symbol)
            (lambda (stderr)
              (string-contains-all-p stderr
                                     '("Cannot confirm the definition"
                                       "the file changed after it was loaded"
                                       "recompile-file"))))
           (write-smoke-form (namestring new-form-path) (funcall target-form 3))
           (assert-cli-success
            "Replace-symbol after a form was added above"
            (smoketest-command-arguments "replace-symbol" target-symbol
                                         (namestring new-form-path))
            (lambda (stdout) (search "Replaced" stdout)))
           (let ((content (uiop:read-file-string path)))
             (unless (and (search (funcall target-form 3) content)
                          (search (format nil "(define-condition stale-condition-~A (error) ())" suffix)
                                  content)
                          (search (format nil "(defstruct stale-box-~A value)" suffix) content)
                          (not (search (funcall target-form 2) content)))
               (fail-smoketest "Replace-symbol changed the wrong form: ~S~%" content))))
      (dolist (file (list path new-form-path))
        (when (probe-file file)
          (delete-file file))))))

(defun run-character-literal-smoke-test ()
  (let* ((path (make-temp-source-path))
         (path-string (namestring path))
         (new-form-path (make-temp-source-path))
         (suffix (smoke-suffix))
         (name (format nil "close-paren-~A-p" suffix))
         (symbol (format nil "cl-user::~A" name))
         (after (format nil "(defun after-~A () 1)" suffix))
         (old-form (format nil "(defun ~A (c)~%  (char= c #\\)))" name))
         (new-form (format nil "(defun ~A (c)~%  (eql c #\\)))" name)))
    (unwind-protect
         (progn
           (write-smoke-form path-string
                             (format nil "(in-package #:cl-user)~%~%~A~%~%~A~%" old-form after))
           (assert-cli-success
            "Load source with a character literal"
            (smoketest-command-arguments "recompile-file" path-string)
            (lambda (stdout) (search "Compiled and loaded" stdout)))
           (assert-cli-success
            "Recompile a definition containing #\\)"
            (smoketest-command-arguments "recompile" symbol)
            (lambda (stdout) (search "Recompiled" stdout)))
           (write-smoke-form (namestring new-form-path) (format nil "~A~%" new-form))
           (assert-cli-success
            "Replace a definition containing #\\)"
            (smoketest-command-arguments "replace-symbol" symbol
                                         (namestring new-form-path))
            (lambda (stdout) (search "Replaced" stdout)))
           (let ((content (uiop:read-file-string path))
                 (expected (format nil "(in-package #:cl-user)~%~%~A~%~%~A~%" new-form after)))
             (unless (string= expected content)
               (fail-smoketest "Replace-symbol left ~S, expected ~S~%" content expected)))
           (assert-cli-success
            "Eval --stdin with read-time evaluation"
            (smoketest-command-arguments "eval" "--stdin")
            (lambda (stdout) (search "(3)" stdout))
            :stdin (format nil "(list #.(+ 1 2))~%")))
      (dolist (file (list path new-form-path))
        (when (probe-file file)
          (delete-file file))))))

(defun owned-symbol-count-form (package-name)
  (format nil "(let ((count 0) (package (find-package ~S))) (do-symbols (symbol package count) (when (eq (symbol-package symbol) package) (incf count))))"
          package-name))

(defun run-hostile-package-smoke-test ()
  ;; --package decides how the user's names are read, not how spectacl's own
  ;; helper code is read, and queries intern nothing in the user's packages.
  (let* ((suffix (string-upcase (smoke-suffix)))
         (shadowing (format nil "SMOKE-SHADOW-~A" suffix))
         (empty (format nil "SMOKE-EMPTY-~A" suffix)))
    (assert-cli-success
     "Define a package that shadows CL names"
     (smoketest-command-arguments
      "eval"
      (format nil "(progn (make-package ~S :use (list \"COMMON-LISP\")) (shadow (list \"SEARCH\" \"POSITION\" \"FIND-SYMBOL\" \"LIST\") ~S) (make-package ~S :use nil) :packages-made)"
              shadowing shadowing empty))
     (lambda (stdout) (search "PACKAGES-MADE" stdout)))
    (assert-cli-success
     "Define functions in the shadowing package"
     (smoketest-command-arguments
      "eval"
      (format nil "(progn (dolist (name (list \"SEARCH\" \"POSITION\" \"FIND-SYMBOL\" \"LIST\")) (setf (fdefinition (intern name ~S)) (lambda (&rest arguments) (declare (ignore arguments)) (error \"the application's function was called\")))) (setf (fdefinition (intern \"THING\" ~S)) (lambda () 1)) :functions-made)"
              shadowing shadowing))
     (lambda (stdout) (search "FUNCTIONS-MADE" stdout)))
    (let ((cl-user-before
            (assert-cli-success "Count CL-USER symbols"
                                (smoketest-command-arguments
                                 "eval" (owned-symbol-count-form "COMMON-LISP-USER"))
                                (lambda (stdout) (parse-integer stdout :junk-allowed t))))
          (shadowing-before
            (assert-cli-success "Count the shadowing package's symbols"
                                (smoketest-command-arguments
                                 "eval" (owned-symbol-count-form shadowing))
                                (lambda (stdout) (parse-integer stdout :junk-allowed t)))))
      (assert-cli-success
       "Symbol-info with --package naming a package that shadows CL names"
       (smoketest-command-arguments "--package" shadowing "symbol-info" "thing")
       (lambda (stdout)
         (string-contains-all-p stdout (list (format nil "Symbol: ~A::THING" shadowing)
                                             "Kinds: function"))))
      (assert-cli-success
       "Find-definition with --package naming a package that shadows CL names"
       (smoketest-command-arguments "--package" shadowing "find-definition" "spectacl:main")
       (lambda (stdout) (search "src/main.lisp" stdout)))
      (assert-cli-success
       "Ping with --package naming a package that uses nothing"
       (smoketest-command-arguments "--package" empty "ping")
       (lambda (stdout) (search "Pong from" stdout)))
      (assert-cli-success
       "Eval with --package naming a package that uses nothing"
       (smoketest-command-arguments "--package" empty "eval" "(cl:+ 40 2)")
       (lambda (stdout) (numeric-stdout-prefix-p stdout 42)))
      ;; The development image has spectacl loaded and so already has the
      ;; SPECTACL-REMOTE package; other images get it on first use.
      (assert-cli-success
       "Delete the helper package, as in an image that never saw spectacl"
       (smoketest-command-arguments
        "eval" "(progn (delete-package \"SPECTACL-REMOTE\") (null (find-package \"SPECTACL-REMOTE\")))")
       (lambda (stdout) (search "T" stdout)))
      (assert-cli-success
       "Symbol-info creates the helper package on first use"
       (smoketest-command-arguments "--package" shadowing "symbol-info" "thing")
       (lambda (stdout) (search "Kinds: function" stdout)))
      (assert-cli-success
       "Queries intern nothing in the request package"
       (smoketest-command-arguments "eval" (owned-symbol-count-form shadowing))
       (lambda (stdout) (string= stdout shadowing-before)))
      (assert-cli-success
       "The empty request package stays empty"
       (smoketest-command-arguments "eval" (owned-symbol-count-form empty))
       (lambda (stdout) (numeric-stdout-prefix-p stdout 0)))
      (assert-cli-success
       "Queries intern nothing in CL-USER"
       (smoketest-command-arguments "eval" (owned-symbol-count-form "COMMON-LISP-USER"))
       (lambda (stdout) (string= stdout cl-user-before))))))

(defun run-large-result-smoke-test ()
  ;; Slynk's echo of a value cuts lists of more than a few hundred elements.
  (assert-cli-success
   "Apropos with thousands of matches"
   (smoketest-command-arguments "apropos" "e")
   (lambda (stdout)
     (and (> (count #\Newline stdout) 2000)
          (search "COMMON-LISP:DEFUN" stdout))))
  (assert-cli-exit
   "List-package-symbols of a large package, as JSON"
   (smoketest-command-arguments "--format" "json" "list-package-symbols" "common-lisp")
   0
   (lambda (stdout)
     (string-contains-all-p stdout '("\"status\":\"ok\""
                                     "\"symbol\":\"COMMON-LISP:CAR\""
                                     "\"symbol\":\"COMMON-LISP:ZEROP\"")))))

(defun run-json-values-smoke-test ()
  ;; Values come back as printed text, whatever they are, and the JSON
  ;; around them stays valid.
  (let* ((suffix (string-upcase (smoke-suffix)))
         (struct (format nil "SMOKE-POINT-~A" suffix)))
    (flet ((variable (kind)
             (format nil "cl-user::*smoke-~A-~A*" kind suffix)))
      (assert-cli-success
       "Define variables holding awkward values"
       (smoketest-command-arguments
        "eval"
        (format nil "(progn (defstruct ~A x y) (defvar ~A 1/3) (defvar ~A 1.5d0) (defvar ~A (make-~A :x 1 :y 2)) (defvar ~A (list \"a\" \"b\")) :variables-made)"
                struct (variable "ratio") (variable "double") (variable "struct")
                struct (variable "strings")))
       (lambda (stdout) (search "VARIABLES-MADE" stdout)))
      (loop for (kind expected) in `(("ratio" "\"value\":\"1/3\"")
                                     ("double" "\"value\":\"1.5d0\"")
                                     ("struct" ,(format nil "\"value\":\"#S(~A :X 1 :Y 2)\"" struct))
                                     ("strings" "\"value\":\"(\\\"a\\\" \\\"b\\\")\""))
            do (assert-cli-exit
                (format nil "JSON symbol-info of a ~A" kind)
                (smoketest-command-arguments "--format" "json" "symbol-info" (variable kind))
                0
                (lambda (stdout) (search expected stdout))))
      (assert-cli-success
       "Text symbol-info of a struct"
       (smoketest-command-arguments "symbol-info" (variable "struct"))
       (lambda (stdout) (search (format nil "Value: #S(~A :X 1 :Y 2)" struct) stdout)))
      (assert-cli-exit
       "JSON eval output with a control character"
       (smoketest-command-arguments "--format" "json" "eval" "(princ (code-char 27))")
       0
       (lambda (stdout)
         (and (search "\"output\":\"\\u001B\"" stdout)
              (not (find (code-char 27) stdout)))))
      (assert-cli-success
       "Class-of a form that prints"
       (smoketest-command-arguments "class-of" "(progn (print :side) 42)")
       (lambda (stdout) (search "Class COMMON-LISP:FIXNUM" stdout))))))

(defparameter *smoke-groups*
  '(("basic" . run-basic-smoke-test)
    ("foreign-features" . run-foreign-features-smoke-test)
    ("structured-eval" . run-structured-eval-smoke-test)
    ("debugger" . run-debugger-fail-fast-smoke-test)
    ("read-only" . run-read-only-smoke-test)
    ("find-source" . run-find-source-smoke-test)
    ("hostile-package" . run-hostile-package-smoke-test)
    ("large-result" . run-large-result-smoke-test)
    ("json-values" . run-json-values-smoke-test)
    ("risky-fixture" . run-risky-fixture-introspection-smoke-test)
    ("recompile" . run-recompile-workflow-smoke-test)
    ("stale-source" . run-stale-source-smoke-test)
    ("character-literals" . run-character-literal-smoke-test)
    ("runtime-introspection" . run-runtime-introspection-smoke-test)
    ("edit" . run-edit-workflow-smoke-test)
    ("fixture-edit" . run-fixture-style-edit-workflow-smoke-test))
  "Smoke groups in run order. SPECTACL_SMOKETEST_ONLY=name,name runs a subset.")

(defun selected-smoke-groups ()
  (let ((only (uiop:getenv "SPECTACL_SMOKETEST_ONLY")))
    (if (and only (plusp (length only)))
        (let ((names (uiop:split-string only :separator ",")))
          (dolist (name names)
            (unless (assoc name *smoke-groups* :test #'string=)
              (fail-smoketest "Unknown smoke group ~S~%" name)))
          (remove-if-not (lambda (group) (member (car group) names :test #'string=))
                         *smoke-groups*))
        *smoke-groups*)))

(let ((groups (selected-smoke-groups)))
  (dolist (group groups)
    (funcall (cdr group)))
  (format t "Smoke test groups ~{~A~^, ~} passed against ~A:~D~%"
          (mapcar #'car groups)
          *smoketest-host*
          *smoketest-port*))
(finish-output)

(sb-ext:exit :code 0 :abort t)
