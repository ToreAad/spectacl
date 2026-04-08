(in-package #:spelunk-tests)

(defun capture-main-run (arguments)
  (let ((stdout (make-string-output-stream))
        (stderr (make-string-output-stream)))
    (let ((*standard-output* stdout)
          (*error-output* stderr))
      (values (spelunk:main arguments)
              (get-output-stream-string stdout)
              (get-output-stream-string stderr)))))

(defun capture-spelunk-error (thunk)
  (handler-case
      (progn
        (funcall thunk)
        nil)
    (spelunk::spelunk-error (condition)
      condition)))

(defun run-tests ()
  (let ((results (fiveam:run 'spelunk-suite)))
    (fiveam:explain! results)
    (unless (fiveam:results-status results)
      (error "Unit tests failed."))
    t))
