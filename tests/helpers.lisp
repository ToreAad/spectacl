(in-package #:spectacl-tests)

(defun capture-main-run (arguments &key (stdin nil stdin-p))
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

(defun local-structured-eval-stub (host port form &key package-name)
  "Evaluate the remote eval wrapper FORM locally, as the image would, and
return its value printed like Slynk's echo."
  (declare (ignore host port))
  (let ((*package* (or (find-package (or package-name "CL-USER"))
                       (find-package "CL-USER"))))
    (values "" (prin1-to-string (eval (read-from-string form))) '())))

(defun capture-spectacl-error (thunk)
  (handler-case
      (progn
        (funcall thunk)
        nil)
    (spectacl::spectacl-error (condition)
      condition)))

(defun read-eval-sentinel-form-string ()
  "#.(setf cl-user::*spectacl-read-eval-sentinel* :changed)")

(defun call-with-read-eval-sentinel (thunk)
  (let* ((package (find-package "CL-USER"))
         (symbol (intern "*SPECTACL-READ-EVAL-SENTINEL*" package))
         (had-binding-p (boundp symbol))
         (original-value (when had-binding-p
                           (symbol-value symbol))))
    (unwind-protect
         (progn
           (set symbol :unchanged)
           (funcall thunk symbol))
      (if had-binding-p
          (set symbol original-value)
          (makunbound symbol)))))

(defun fake-environment (&rest bindings)
  "Return an environment lookup function for BINDINGS, a plist of names and values."
  (lambda (name)
    (loop for (key value) on bindings by #'cddr
          when (string= key name)
            return value)))

(defmacro with-environment ((&rest bindings) &body body)
  `(let ((spectacl::*environment-lookup* (fake-environment ,@bindings)))
     ,@body))

(defun run-tests ()
  ;; Isolate the suite from SPECTACL_* variables in the caller's environment.
  (let ((results (let ((spectacl::*environment-lookup* (constantly nil)))
                   (fiveam:run 'spectacl-suite))))
    (fiveam:explain! results)
    (unless (fiveam:results-status results)
      (error "Unit tests failed."))
    t))
