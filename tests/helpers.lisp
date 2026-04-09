(in-package #:spectacl-tests)

(defun capture-main-run (arguments)
  (let ((stdout (make-string-output-stream))
        (stderr (make-string-output-stream)))
    (let ((*standard-output* stdout)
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

(defun run-tests ()
  (let ((results (fiveam:run 'spectacl-suite)))
    (fiveam:explain! results)
    (unless (fiveam:results-status results)
      (error "Unit tests failed."))
    t))
