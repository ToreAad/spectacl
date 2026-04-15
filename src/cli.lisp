(in-package #:spectacl)

(defparameter +default-host+ "localhost")
(defparameter +default-port+ 4005)
(defparameter +default-package+ "CL-USER")

(define-condition spectacl-error (error)
  ((message
    :initarg :message
    :reader spectacl-error-message)
   (exit-code
    :initarg :exit-code
    :initform 1
    :reader spectacl-error-exit-code)
   (show-usage-p
    :initarg :show-usage-p
    :initform nil
    :reader spectacl-error-show-usage-p)))

(defstruct cli-context
  (host +default-host+ :type string)
  (port +default-port+ :type integer)
  (package +default-package+ :type string)
  (command nil :type (or null string))
  (command-arguments '() :type list))

(defparameter *command-handlers* (make-hash-table :test #'equal))
(defparameter *command-descriptions* (make-hash-table :test #'equal))
(defparameter *command-order* '())

(defun signal-cli-error (control-string &rest arguments)
  (error 'spectacl-error
         :message (apply #'format nil control-string arguments)
         :show-usage-p t))

(defun signal-runtime-error (control-string &rest arguments)
  (error 'spectacl-error
         :message (apply #'format nil control-string arguments)))

(defun print-usage (&optional (stream *standard-output*))
  (format stream "Usage: spectacl [--host <host>] [--port <port>] [--package <package>] <command> [arguments]~%")
  (format stream "~%")
  (format stream "Global options:~%")
  (format stream "  --host <host>       Slynk/Swank host (default: ~A)~%" +default-host+)
  (format stream "  --port <port>       Slynk/Swank port (default: ~D)~%" +default-port+)
  (format stream "  --package <package> Default package for bare symbols (default: ~A)~%" +default-package+)
  (format stream "  -h                  Show this help text~%")
  (format stream "~%")
  (format stream "Commands:~%")
  (if *command-order*
      (dolist (command-name (reverse *command-order*))
        (format stream "  spectacl ~A~36T~A~%"
                command-name
                (gethash command-name *command-descriptions*)))
      (format stream "  No user-facing commands are implemented in this build yet.~%"))
  (finish-output stream))

(defun register-command (name handler &key description)
  (let ((key (string-downcase name)))
    (setf (gethash key *command-handlers*) handler)
    (when description
      (unless (member key *command-order* :test #'equal)
        (push key *command-order*))
      (setf (gethash key *command-descriptions*) description))
    key))

(defun require-exact-command-arguments (context expected-count synopsis)
  (let ((arguments (cli-context-command-arguments context)))
    (unless (= (length arguments) expected-count)
      (signal-cli-error "Usage: spectacl ~A" synopsis))
    arguments))

(defun parse-port (value)
  (handler-case
      (let ((port (parse-integer value)))
        (unless (<= 1 port 65535)
          (signal-cli-error "Port must be between 1 and 65535: ~A" value))
        port)
    (parse-error ()
      (signal-cli-error "Port must be an integer: ~A" value))))

(defun duplicate-option-p (seen-option option-name)
  (when seen-option
    (signal-cli-error "Duplicate option: ~A" option-name)))

(defun missing-option-value (option-name)
  (signal-cli-error "Missing value for option: ~A" option-name))

(defun parse-cli-arguments (arguments)
  (let ((host +default-host+)
        (port +default-port+)
        (package +default-package+)
        (seen-host nil)
        (seen-port nil)
        (seen-package nil))
    (loop while arguments
          for argument = (pop arguments)
          do (cond
               ((or (string= argument "--help")
                    (string= argument "-h"))
                (return-from parse-cli-arguments :help))
               ((string= argument "--host")
                (duplicate-option-p seen-host "--host")
                (setf seen-host t)
                (unless arguments
                  (missing-option-value "--host"))
                (setf host (pop arguments)))
               ((string= argument "--port")
                (duplicate-option-p seen-port "--port")
                (setf seen-port t)
                (unless arguments
                  (missing-option-value "--port"))
                (setf port (parse-port (pop arguments))))
               ((string= argument "--package")
                (duplicate-option-p seen-package "--package")
                (setf seen-package t)
                (unless arguments
                  (missing-option-value "--package"))
                (setf package (pop arguments)))
               ((and (> (length argument) 2)
                     (char= (char argument 0) #\-)
                     (char= (char argument 1) #\-))
                (signal-cli-error "Unknown option: ~A" argument))
               (t
                (return-from parse-cli-arguments
                  (make-cli-context
                   :host host
                   :port port
                   :package package
                   :command argument
                   :command-arguments arguments)))))
    (signal-cli-error "Missing command")))

(defun dispatch-command (context)
  (let* ((command-name (cli-context-command context))
         (handler (and command-name
                       (gethash (string-downcase command-name) *command-handlers*))))
    (unless handler
      (signal-runtime-error "Unknown or unimplemented command: ~A" command-name))
    (funcall handler context)))

(defun run-cli (arguments)
  (let ((parsed-arguments (parse-cli-arguments arguments)))
    (if (eq parsed-arguments :help)
        (progn
          (print-usage)
          0)
        (dispatch-command parsed-arguments))))
