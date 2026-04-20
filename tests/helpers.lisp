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

(defun run-tests ()
  (let ((results (fiveam:run 'spectacl-suite)))
    (fiveam:explain! results)
    (unless (fiveam:results-status results)
      (error "Unit tests failed."))
    t))
