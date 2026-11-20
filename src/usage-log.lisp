(in-package #:spectacl)

;;; Opt-in usage log: with SPECTACL_USAGE_LOG=<path>, every invocation
;;; appends one JSON line (time, command, status, exit code, duration).
;;; Arguments are never logged: they can hold code or private data.

(defun note-usage-status (status)
  (setf *usage-status* status))

(defun usage-log-path ()
  (environment-value "SPECTACL_USAGE_LOG"))

(defun iso-8601-utc (universal-time)
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time universal-time 0)
    (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0DZ"
            year month day hour minute second)))

(defun condition-usage-status (condition)
  (typecase condition
    (debugger-entered :debugger)
    (transport-error :transport-failed)
    (spectacl-error (if (spectacl-error-show-usage-p condition)
                        :usage-error
                        :error))
    (t :error)))

(defun usage-record (exit-code duration-ms &optional condition)
  (list "time" (iso-8601-utc (get-universal-time))
        "command" *usage-command*
        "status" (string-downcase
                  (symbol-name
                   (or *usage-status*
                       (and condition (condition-usage-status condition))
                       (if (eql exit-code 0) :ok :error))))
        "exit" exit-code
        "duration-ms" duration-ms
        "format" (and *usage-format* (string-downcase (symbol-name *usage-format*)))))

(defun append-usage-record (path record)
  (with-open-file (stream path
                          :direction :output
                          :if-exists :append
                          :if-does-not-exist :create
                          :external-format :utf-8)
    (write-line (encode-json-string record) stream)))

(defun write-usage-log (exit-code start-time &optional condition)
  "Append a usage record when SPECTACL_USAGE_LOG is set. Never fails the
command: a log that can't be written is skipped."
  (let ((path (usage-log-path)))
    (when path
      (ignore-errors
        (append-usage-record
         path
         (usage-record exit-code
                       (round (* 1000 (- (get-internal-real-time) start-time))
                              internal-time-units-per-second)
                       condition))))))

(defmacro with-usage-log (() &body body)
  "Run BODY (which returns an exit code) and log the invocation."
  (let ((start (gensym "START"))
        (exit-code (gensym "EXIT-CODE")))
    `(let ((*usage-command* nil)
           (*usage-status* nil)
           (*usage-format* nil)
           (*usage-condition* nil)
           (,start (get-internal-real-time))
           (,exit-code 1))
       (unwind-protect
            (setf ,exit-code (progn ,@body))
         (write-usage-log ,exit-code ,start *usage-condition*)))))
