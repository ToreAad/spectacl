(require :asdf)
(asdf:load-system "spectacl")

(defparameter *smoketest-host*
  (or (uiop:getenv "spectacl_SMOKETEST_HOST")
      "localhost"))

(defparameter *smoketest-port*
  (parse-integer
   (or (uiop:getenv "spectacl_SMOKETEST_PORT")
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
                          (list "src/main.lisp" ":"))))

(run-risky-fixture-introspection-smoke-test)
(run-recompile-workflow-smoke-test)
(run-runtime-introspection-smoke-test)
(run-edit-workflow-smoke-test)
(run-fixture-style-edit-workflow-smoke-test)

(format t "Smoke test ping/image-info/capabilities/system-files/eval/symbol-info/methods/class-info/class-of/slots/subclasses/macroexpand/find-variable-refs/signature/find-definition/recompile-file/recompile/replace-symbol passed against ~A:~D~%"
        *smoketest-host*
        *smoketest-port*)
(finish-output)

(sb-ext:exit :code 0 :abort t)
