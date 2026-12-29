(in-package #:spectacl)

(defun default-command-line-arguments ()
  #+sbcl (rest sb-ext:*posix-argv*)
  #-sbcl (uiop:command-line-arguments))

(defun main (&optional (arguments (default-command-line-arguments)))
  (with-usage-log ()
    (run-main arguments)))

(defparameter +broken-pipe-exit-code+ 141
  "128 + SIGPIPE, as a shell reports a command ended by a closed pipe.")

(defun broken-pipe-condition-p (condition)
  (let ((symbol (find-symbol "BROKEN-PIPE" "SB-INT")))
    (and symbol
         (typep condition symbol))))

(defun discard-pending-output ()
  "Drop what is still buffered for standard output, so that nothing tries to
write it when the process exits."
  (ignore-errors (clear-output *standard-output*))
  #+sbcl (ignore-errors (clear-output sb-sys:*stdout*)))

(defun run-main (arguments)
  (handler-case
      (let ((exit-code (run-cli arguments)))
        (finish-output *standard-output*)
        exit-code)
    (spectacl-error (condition)
      (setf *usage-condition* condition)
      (format *error-output* "~A~%" (spectacl-error-message condition))
      (when (spectacl-error-show-usage-p condition)
        (terpri *error-output*)
        (print-usage *error-output*))
      (finish-output *error-output*)
      (spectacl-error-exit-code condition))
    (error (condition)
      (setf *usage-condition* condition)
      (cond
        ((broken-pipe-condition-p condition)
         ;; The reader of our output has had enough (spectacl ... | head).
         (discard-pending-output)
         +broken-pipe-exit-code+)
        (t
         (format *error-output* "Unhandled error: ~A~%" condition)
         (finish-output *error-output*)
         1)))))

(defun start-dev ()
  (format t "Development environment loaded.~%")
  (finish-output))
