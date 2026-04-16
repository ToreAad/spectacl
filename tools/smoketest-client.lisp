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
           (write-smoke-source path function-name 7)
           (assert-cli-success
            "Recompile-file command"
            (list "--host" *smoketest-host*
                  "--port" (port-string)
                  "recompile-file"
                  path-string)
            (lambda (stdout)
              (string-contains-all-p stdout
                                     (list "Compiled and loaded"
                                           path-string))))
           (assert-cli-success
            "Eval temp function after recompile-file"
            (list "--host" *smoketest-host*
                  "--port" (port-string)
                  "eval"
                  call-form)
            (lambda (stdout)
              (numeric-stdout-prefix-p stdout 7)))
           (assert-cli-success
            "Find-definition temp function after recompile-file"
            (list "--host" *smoketest-host*
                  "--port" (port-string)
                  "find-definition"
                  canonical-symbol)
            (lambda (stdout)
              (string-contains-all-p stdout
                                     (list path-string ":"))))
           (write-smoke-source path function-name 9)
           (assert-cli-success
            "Recompile command"
            (list "--host" *smoketest-host*
                  "--port" (port-string)
                  "recompile"
                  canonical-symbol)
            (lambda (stdout)
              (search (format nil "Recompiled ~A" canonical-symbol) stdout)))
           (assert-cli-success
            "Eval temp function after recompile"
            (list "--host" *smoketest-host*
                  "--port" (port-string)
                  "eval"
                  call-form)
            (lambda (stdout)
              (numeric-stdout-prefix-p stdout 9)))
           (assert-cli-success
            "Find-definition temp function after recompile"
            (list "--host" *smoketest-host*
                  "--port" (port-string)
                  "find-definition"
                  canonical-symbol)
            (lambda (stdout)
              (string-contains-all-p stdout
                                     (list path-string ":")))))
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
