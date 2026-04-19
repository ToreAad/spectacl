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

(run-recompile-workflow-smoke-test)
(run-runtime-introspection-smoke-test)
(run-edit-workflow-smoke-test)

(format t "Smoke test ping/image-info/capabilities/system-files/eval/class-of/slots/subclasses/signature/find-definition/recompile-file/recompile/replace-symbol passed against ~A:~D~%"
        *smoketest-host*
        *smoketest-port*)
(finish-output)

(sb-ext:exit :code 0 :abort t)
