(in-package #:spectacl)

(defparameter +default-host+ "localhost")
(defparameter +default-port+ 4005)
(defparameter +default-package+ "CL-USER")
(defparameter +default-format+ :text)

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

(define-condition transport-error (spectacl-error) ())

(defstruct cli-context
  (host +default-host+ :type string)
  (port +default-port+ :type integer)
  (package +default-package+ :type string)
  (format +default-format+ :type keyword)
  (command nil :type (or null string))
  (command-arguments '() :type list))

(defparameter *command-handlers* (make-hash-table :test #'equal))
(defparameter *command-descriptions* (make-hash-table :test #'equal))
(defparameter *command-machine-readable* (make-hash-table :test #'equal))
(defparameter *command-order* '())

(defun signal-cli-error (control-string &rest arguments)
  (error 'spectacl-error
         :message (apply #'format nil control-string arguments)
         :show-usage-p t))

(defun signal-runtime-error (control-string &rest arguments)
  (error 'spectacl-error
         :message (apply #'format nil control-string arguments)))

(defun signal-transport-error (control-string &rest arguments)
  (error 'transport-error
         :message (apply #'format nil control-string arguments)))

(defun print-usage (&optional (stream *standard-output*))
  (format stream "Usage: spectacl [--host <host>] [--port <port>] [--package <package>] [--format <format>] <command> [arguments]~%")
  (format stream "~%")
  (format stream "Global options:~%")
  (format stream "  --host <host>       Slynk/Swank host (default: ~A)~%" +default-host+)
  (format stream "  --port <port>       Slynk/Swank port (default: ~D)~%" +default-port+)
  (format stream "  --package <package> Default package for bare symbols (default: ~A)~%" +default-package+)
  (format stream "  --format <format>   Output format: text, lisp, or json (default: text)~%")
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

(defun print-quickstart (&optional (stream *standard-output*))
  (format stream "spectacl quickstart~%")
  (format stream "Live Common Lisp image CLI. Optimized for shell use and coding agents.~%")
  (format stream "~%")
  (format stream "1. START A SLYNK IMAGE~%")
  (format stream "~%")
  (format stream "  Development server in this repo:~%")
  (format stream "    $ task dev~%")
  (format stream "~%")
  (format stream "  spectacl defaults to localhost:4005. Override with --host / --port when needed.~%")
  (format stream "~%")
  (format stream "2. CHECK THE CONNECTION~%")
  (format stream "~%")
  (format stream "    $ spectacl.exe eval \"(+ 1 2)\"~%")
  (format stream "    $ spectacl.exe signature spectacl:main~%")
  (format stream "    $ spectacl.exe find-definition spectacl:main~%")
  (format stream "~%")
  (format stream "3. INSPECT BEFORE EDITING~%")
  (format stream "~%")
  (format stream "  Prefer structured queries when you do not yet know what a symbol is:~%")
  (format stream "    $ spectacl.exe symbol-info spectacl:main~%")
  (format stream "    $ spectacl.exe list-package-symbols spectacl~%")
  (format stream "    $ spectacl.exe methods my-app:generic-fn~%~%")
  (format stream "  Use --package for bare names:~%")
  (format stream "    $ spectacl.exe --package spectacl symbol-info main~%")
  (format stream "~%")
  (format stream "  Ask for machine-readable output when you need stable contracts:~%")
  (format stream "    $ spectacl.exe --format json symbol-info spectacl:main~%")
  (format stream "    $ spectacl.exe --format lisp find-definition spectacl:main~%")
  (format stream "~%")
  (format stream "4. RECOMPILE WITHOUT RELOADING EVERYTHING~%")
  (format stream "~%")
  (format stream "    $ spectacl.exe recompile spectacl:main~%")
  (format stream "    $ spectacl.exe recompile-file src/main.lisp~%")
  (format stream "~%")
  (format stream "5. EDIT TOP-LEVEL FORMS SAFELY~%")
  (format stream "~%")
  (format stream "    $ spectacl.exe replace-symbol --recompile spectacl:main new-form.lisp~%")
  (format stream "    $ spectacl.exe insert-before spectacl:main helper-form.lisp~%")
  (format stream "    $ spectacl.exe insert-after spectacl:main helper-form.lisp~%")
  (format stream "~%")
  (format stream "REFERENCE~%")
  (format stream "~%")
  (format stream "  - Commands accept package:symbol, package::symbol, or bare names.~%")
  (format stream "  - Bare names resolve in CL-USER unless --package is set.~%")
  (format stream "  - task run -- --help shows the full command surface through the dev wrapper.~%")
  (format stream "  - --format text is human-oriented; --format lisp/json uses the shared machine envelope.~%")
  (finish-output stream))

(defun register-command (name handler &key description machine-readable-p)
  (let ((key (string-downcase name)))
    (setf (gethash key *command-handlers*) handler)
    (setf (gethash key *command-machine-readable*) (if machine-readable-p t nil))
    (when description
      (unless (member key *command-order* :test #'equal)
        (push key *command-order*))
      (setf (gethash key *command-descriptions*) description))
    key))

(defun command-machine-readable-p (command-name)
  (and command-name
       (gethash (string-downcase command-name) *command-machine-readable*)))

(defun require-exact-command-arguments (context expected-count synopsis)
  (let ((arguments (cli-context-command-arguments context)))
    (unless (= (length arguments) expected-count)
      (signal-cli-error "Usage: spectacl ~A" synopsis))
    arguments))

(defun handle-quickstart-command (context)
  (require-exact-command-arguments context 0 "quickstart")
  (print-quickstart)
  0)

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

(defun parse-format (value)
  (cond
    ((string-equal value "text")
     :text)
    ((string-equal value "lisp")
     :lisp)
    ((string-equal value "json")
     :json)
    (t
     (signal-cli-error "Format must be one of: text, lisp, json"))))

(defun parse-cli-arguments (arguments)
  (let ((host +default-host+)
        (port +default-port+)
        (package +default-package+)
        (format +default-format+)
        (seen-host nil)
        (seen-port nil)
        (seen-package nil)
        (seen-format nil))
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
               ((string= argument "--format")
                (duplicate-option-p seen-format "--format")
                (setf seen-format t)
                (unless arguments
                  (missing-option-value "--format"))
                (setf format (parse-format (pop arguments))))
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
                   :format format
                   :command argument
                   :command-arguments arguments)))))
    (signal-cli-error "Missing command")))

(defun dispatch-command (context)
  (let* ((command-name (cli-context-command context))
         (handler (and command-name
                       (gethash (string-downcase command-name) *command-handlers*))))
    (unless handler
      (signal-runtime-error "Unknown or unimplemented command: ~A" command-name))
    (when (and (machine-readable-format-p context)
               (not (command-machine-readable-p command-name)))
      (return-from dispatch-command
        (emit-unsupported-command-result context command-name)))
    (if (machine-readable-format-p context)
        (handler-case
            (funcall handler context)
          (transport-error (condition)
            (emit-machine-result
             context
             (make-command-result
              command-name
              :transport-failed
              :reason :transport-error
              :message (spectacl-error-message condition)))))
        (funcall handler context))))

(defun run-cli (arguments)
  (let ((parsed-arguments (parse-cli-arguments arguments)))
    (if (eq parsed-arguments :help)
        (progn
          (print-usage)
          0)
        (dispatch-command parsed-arguments))))

(register-command "quickstart"
                  #'handle-quickstart-command
                  :description "print a practical getting-started guide")
