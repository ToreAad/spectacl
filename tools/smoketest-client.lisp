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

(defun capture-cli-run (arguments)
  (let ((stdout (make-string-output-stream))
        (stderr (make-string-output-stream)))
    (let ((*standard-output* stdout)
          (*error-output* stderr))
      (values (spectacl:main arguments)
              (get-output-stream-string stdout)
              (get-output-stream-string stderr)))))

(defun fail-smoketest (control-string &rest arguments)
  (apply #'format *error-output* control-string arguments)
  (finish-output *error-output*)
  (sb-ext:exit :code 1 :abort t))

(defun assert-cli-success (label arguments predicate)
  (multiple-value-bind (exit-code stdout stderr)
      (capture-cli-run arguments)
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

(assert-cli-success
 "Eval command"
 (list "--host" *smoketest-host*
       "--port" (port-string)
       "eval"
       "(+ 1 2)")
 (lambda (stdout)
   (numeric-stdout-prefix-p stdout 3)))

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

(format t "Smoke test eval/signature/find-definition/recompile-file/recompile passed against ~A:~D~%"
        *smoketest-host*
        *smoketest-port*)
(finish-output)

(sb-ext:exit :code 0 :abort t)
