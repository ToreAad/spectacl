(in-package #:spectacl)

(defparameter +default-host+ "localhost")
(defparameter +default-port+ 4005)
(defparameter +default-package+ "CL-USER")
(defparameter +default-format+ :text)
(defparameter +default-max-output-lines+ 200
  "Default line limit for relayed text (eval output and values, describe).
The character limit is 100 times the line limit.")
(defparameter +max-output-characters-per-line+ 100)
(defparameter +default-timeout-ms+ 300000
  "Five minutes: no command waits forever. --timeout-ms none disables it.")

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

(define-condition transport-error (spectacl-error)
  ((reason
    :initarg :reason
    :initform :connection-failed
    :reader transport-error-reason)
   (result
    :initarg :result
    :initform nil
    :reader transport-error-result)))

(defparameter +environment-option-variables+
  '(("--host" . "SPECTACL_HOST")
    ("--port" . "SPECTACL_PORT")
    ("--package" . "SPECTACL_PACKAGE")
    ("--timeout-ms" . "SPECTACL_TIMEOUT_MS")
    ("--max-output" . "SPECTACL_MAX_OUTPUT"))
  "Global options whose default can come from an environment variable.
Precedence: built-in default < environment variable < command-line flag.")

(defparameter +read-only-refused-commands+
  '(("eval" . "evaluates arbitrary code")
    ("class-of" . "evaluates its form argument")
    ("slots" . "evaluates its form argument")
    ("find-source" . "evaluates its form argument")
    ("macroexpand" . "runs macro functions, which can execute arbitrary code")
    ("recompile" . "compiles and loads code")
    ("recompile-file" . "compiles and loads code")
    ("replace-symbol" . "edits source files and can recompile them")
    ("insert-before" . "edits source files and can recompile them")
    ("insert-after" . "edits source files and can recompile them"))
  "Commands refused in read-only mode, with the reason.")

(defvar *usage-command* nil
  "Name of the command being run, once the command line has been parsed.")

(defvar *usage-status* nil
  "Status of the command's result, when it produced one.")

(defvar *usage-condition* nil
  "The error that ended the command, if any.")

(defvar *usage-format* nil
  "Output format of the command being run.")

(defvar *environment-lookup* #'sb-ext:posix-getenv
  "Function of one argument (a variable name) returning its value or NIL.
Tests rebind it to supply a fake environment.")

(define-condition debugger-entered (spectacl-error)
  ((result
    :initarg :result
    :initform nil
    :reader debugger-entered-result))
  (:documentation "The image entered the debugger while serving a request.
spectacl aborted that request, so the image is not left waiting."))

(defstruct cli-context
  (host +default-host+ :type string)
  (port +default-port+ :type integer)
  (package +default-package+ :type string)
  (timeout-ms +default-timeout-ms+ :type (or null integer))
  (format +default-format+ :type keyword)
  (max-output +default-max-output-lines+ :type (or null integer))
  (read-only nil :type boolean)
  (sources '() :type list)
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

(defun safe-read-from-string (string &key
                                       (eof-error-p t)
                                       eof-value
                                       (start 0)
                                       end
                                       preserve-whitespace)
  ;; Slynk responses can mention symbols from packages this CLI doesn't
  ;; have, e.g. CFFI-FEATURES:UNIX in *features* (connection info and
  ;; :new-features frames). Read those into the current package instead of
  ;; failing the whole response.
  (let ((*read-eval* nil))
    (handler-bind ((sb-int:simple-reader-package-error
                     (lambda (condition)
                       (let ((restart (find-restart 'continue condition)))
                         (when restart (invoke-restart restart))))))
      (read-from-string string
                        eof-error-p
                        eof-value
                        :start start
                        :end end
                        :preserve-whitespace preserve-whitespace))))

(defun maybe-append-field (plist key value &key include-nil)
  (if (or include-nil value)
      (append plist (list key value))
      plist))

(defun make-transport-result (&key host port timeout-ms phase payload raw-frames errno)
  (let ((result '()))
    (setf result (maybe-append-field result :host host))
    (setf result (maybe-append-field result :port port))
    (setf result (maybe-append-field result :timeout-ms timeout-ms))
    (setf result (maybe-append-field result :phase phase))
    (setf result (maybe-append-field result :payload payload))
    (setf result (maybe-append-field result :raw-frames raw-frames))
    (setf result (maybe-append-field result :errno errno))
    result))

(defun cli-context-transport-result (context &key phase payload raw-frames errno)
  (make-transport-result :host (and context (cli-context-host context))
                         :port (and context (cli-context-port context))
                         :timeout-ms (and context (cli-context-timeout-ms context))
                         :phase phase
                         :payload payload
                         :raw-frames raw-frames
                         :errno errno))

(defun signal-detailed-transport-error (reason result control-string &rest arguments)
  (error 'transport-error
         :reason reason
         :result result
         :message (apply #'format nil control-string arguments)))

(defun signal-transport-error (control-string &rest arguments)
  (error 'transport-error
         :reason :connection-failed
         :message (apply #'format nil control-string arguments)))

(defun print-usage (&optional (stream *standard-output*))
  (format stream "Usage: spectacl [--host <host>] [--port <port>] [--package <package>] [--timeout-ms <ms>] [--format <format>] [--max-output <n|all>] [--read-only] <command> [arguments]~%")
  (format stream "~%")
  (format stream "Global options:~%")
  (format stream "  --host <host>       Slynk/Swank host (default: ~A, env SPECTACL_HOST)~%" +default-host+)
  (format stream "  --port <port>       Slynk/Swank port (default: ~D, env SPECTACL_PORT)~%" +default-port+)
  (format stream "  --package <package> Default package for bare symbols (default: ~A, env SPECTACL_PACKAGE)~%" +default-package+)
  (format stream "  --timeout-ms <ms>   Remote operation timeout in milliseconds, or none (default: ~D, env SPECTACL_TIMEOUT_MS)~%" +default-timeout-ms+)
  (format stream "  --format <format>   Output format: text, lisp, or json (default: text)~%")
  (format stream "  --max-output <n>    Cut relayed text to n lines (and 100*n characters), keeping~%")
  (format stream "                      head and tail; all disables (default: ~D, env SPECTACL_MAX_OUTPUT)~%"
          +default-max-output-lines+)
  (format stream "  --read-only         Refuse commands that run code or edit files (env SPECTACL_READ_ONLY=1)~%")
  (format stream "  -h                  Show this help text~%")
  (format stream "~%")
  (format stream "Precedence: built-in default < environment variable < command-line flag.~%")
  (format stream "Empty environment variables are ignored.~%")
  (format stream "~%")
  (format stream "Commands:~%")
  (if *command-order*
      (dolist (command-name (reverse *command-order*))
        (format stream "  spectacl ~A~36T~A~%"
                command-name
                (gethash command-name *command-descriptions*)))
      (format stream "  No user-facing commands are implemented in this build yet.~%"))
  (finish-output stream))

(defun option-source-label (context option)
  (let ((source (getf (cli-context-sources context) option :default)))
    (case source
      (:default "default")
      (:flag (format nil "--~(~A~)" option))
      (t source))))

(defun connection-target-description (context)
  (format nil "~A:~D (host from ~A, port from ~A)"
          (cli-context-host context)
          (cli-context-port context)
          (option-source-label context :host)
          (option-source-label context :port)))

(defun print-quickstart-startup (stream &optional context)
  (format stream "spectacl quickstart~%")
  (format stream "Live Common Lisp image CLI. Optimized for shell use and coding agents.~%")
  (format stream "~%")
  (when context
    (format stream "Target: ~A~%" (connection-target-description context))
    (format stream "~%"))
  (format stream "1. START A SLYNK IMAGE~%")
  (format stream "~%")
  (format stream "  Development server in this repo:~%")
  (format stream "    $ task dev~%")
  (format stream "~%")
  (format stream "  spectacl defaults to localhost:4005. Set SPECTACL_HOST / SPECTACL_PORT~%")
  (format stream "  (and SPECTACL_PACKAGE) once for a session, or pass --host / --port per call.~%")
  (format stream "  Flags override the environment, which overrides the built-in defaults.~%")
  (format stream "  Remote calls time out after 5 minutes; change it with --timeout-ms <ms|none>.~%")
  (format stream "  If a form enters the debugger, spectacl reports the condition, aborts the~%")
  (format stream "  request (no debugger is left waiting) and exits non-zero.~%")
  (format stream "~%")
  (format stream "2. CHECK THE CONNECTION~%")
  (format stream "~%")
  (format stream "    $ spectacl.exe ping~%")
  (format stream "    $ spectacl.exe image-info~%")
  (format stream "    $ spectacl.exe capabilities~%")
  (format stream "~%"))

(defun print-quickstart-inspection (stream)
  (format stream "3. INSPECT BEFORE EDITING~%")
  (format stream "~%")
  (format stream "  Prefer structured queries when you do not yet know what a symbol is:~%")
  (format stream "    $ spectacl.exe symbol-info spectacl:main~%")
  (format stream "    $ spectacl.exe list-package-symbols spectacl~%")
  (format stream "    $ spectacl.exe system-files spectacl~%")
  (format stream "    $ spectacl.exe file-definitions src/main.lisp~%")
  (format stream "    $ spectacl.exe methods my-app:generic-fn~%")
  (format stream "    $ spectacl.exe class-of \"(make-instance 'my-app:job)\"~%")
  (format stream "    $ spectacl.exe slots \"(make-instance 'my-app:job)\"~%")
  (format stream "    $ spectacl.exe subclasses my-app:job~%")
  (format stream "    $ spectacl.exe find-source \"(gethash \\\"/route\\\" my-app::*handlers*)\"~%~%")
  (format stream "  Use --package for bare names:~%")
  (format stream "    $ spectacl.exe --package spectacl symbol-info main~%")
  (format stream "~%")
  (format stream "  Ask for machine-readable output when you need stable contracts:~%")
  (format stream "    $ spectacl.exe --format json ping~%")
  (format stream "    $ spectacl.exe --format json eval \"(+ 1 2)\"~%")
  (format stream "    $ spectacl.exe --format json symbol-info spectacl:main~%")
  (format stream "    $ spectacl.exe --format lisp find-definition spectacl:main~%")
  (format stream "~%"))

(defun print-quickstart-agent-questions (stream)
  (format stream "3b. ASK THE IMAGE BEFORE GREPPING~%")
  (format stream "~%")
  (format stream "  The image knows what is loaded now; files only say what was written.~%")
  (format stream "  These answer in one call what otherwise takes several greps and reads:~%")
  (format stream "    Where is it defined?          $ spectacl find-definition my-app:render-page~%")
  (format stream "    Who calls it?                 $ spectacl find-refs my-app:render-page~%")
  (format stream "    Who reads or sets a global?   $ spectacl find-variable-refs my-app:*config*~%")
  (format stream "    What is it (arglist, type)?   $ spectacl describe my-app:render-page~%")
  (format stream "    Which code is in this table?  $ spectacl find-source \"(gethash \\\"/x\\\" my-app::*routes*)\"~%")
  (format stream "    What does this macro make?    $ spectacl macroexpand \"(my-app:define-tab ...)\"~%")
  (format stream "    Which files make the system?  $ spectacl system-files my-app~%")
  (format stream "  Grep is still right for text: comments, strings, files that are not loaded.~%")
  (format stream "~%"))

(defun print-quickstart-debugging (stream)
  (format stream "4. INSPECT A LIVE DEBUGGER STOP~%")
  (format stream "~%")
  (format stream "  When the image is stopped in the debugger, attach first and reuse the returned session id:~%")
  (format stream "    $ spectacl.exe debugger-attach~%")
  (format stream "    $ spectacl.exe backtrace dbg-1~%")
  (format stream "    $ spectacl.exe frame-locals dbg-1 0~%")
  (format stream "~%")
  (format stream "5. RECOMPILE WITHOUT RELOADING EVERYTHING~%")
  (format stream "~%")
  (format stream "    $ spectacl.exe recompile spectacl:main~%")
  (format stream "    $ spectacl.exe recompile-file src/main.lisp~%")
  (format stream "~%"))

(defun print-quickstart-editing (stream)
  (format stream "6. EDIT TOP-LEVEL FORMS SAFELY~%")
  (format stream "~%")
  (format stream "    $ spectacl.exe eval --stdin~%")
  (format stream "    $ spectacl.exe replace-symbol --recompile spectacl:main new-form.lisp~%")
  (format stream "    $ Get-Content new-form.lisp | spectacl.exe replace-symbol --stdin spectacl:main~%")
  (format stream "    $ spectacl.exe insert-before spectacl:main helper-form.lisp~%")
  (format stream "    $ spectacl.exe insert-after spectacl:main helper-form.lisp~%")
  (format stream "~%")
  (format stream "REFERENCE~%")
  (format stream "~%")
  (format stream "  - Commands accept package:symbol, package::symbol, or bare names.~%")
  (format stream "  - Bare names resolve in CL-USER unless --package is set.~%")
  (format stream "  - task run -- --help shows the full command surface through the dev wrapper.~%")
  (format stream "  - --format text is human-oriented; --format lisp/json uses the shared machine envelope.~%")
  (format stream "  - --read-only (or SPECTACL_READ_ONLY=1) refuses eval, macroexpand, class-of, slots,~%")
  (format stream "    recompile and edit commands; it guards against mistakes, not against attackers.~%")
  (finish-output stream))

(defun print-quickstart (&optional (stream *standard-output*) context)
  (print-quickstart-startup stream context)
  (print-quickstart-inspection stream)
  (print-quickstart-agent-questions stream)
  (print-quickstart-debugging stream)
  (print-quickstart-editing stream)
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
  (print-quickstart *standard-output* context)
  0)

(defun parse-port (value)
  (handler-case
      (let ((port (parse-integer value)))
        (unless (<= 1 port 65535)
          (signal-cli-error "Port must be between 1 and 65535: ~A" value))
        port)
    (parse-error ()
      (signal-cli-error "Port must be an integer: ~A" value))))

(defun parse-timeout-ms (value)
  (when (string-equal value "none")
    (return-from parse-timeout-ms nil))
  (handler-case
      (let ((timeout-ms (parse-integer value)))
        (unless (plusp timeout-ms)
          (signal-cli-error "Timeout must be a positive integer in milliseconds or none: ~A"
                            value))
        timeout-ms)
    (parse-error ()
      (signal-cli-error "Timeout must be a positive integer in milliseconds or none: ~A"
                        value))))

(defun parse-max-output (value)
  (when (string-equal value "all")
    (return-from parse-max-output nil))
  (let ((lines (ignore-errors (parse-integer value))))
    (unless (and lines (plusp lines))
      (signal-cli-error "Max output must be a positive number of lines or all: ~A"
                        value))
    lines))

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

(defun environment-value (name)
  (let ((value (funcall *environment-lookup* name)))
    (and value
         (plusp (length value))
         value)))

(defun parse-environment-option (option variable value)
  (handler-case
      (parse-global-option-value option value)
    (spectacl-error (condition)
      (signal-cli-error "Invalid ~A: ~A"
                        variable
                        (spectacl-error-message condition)))))

(defun apply-environment-defaults (state)
  (loop for (option . variable) in +environment-option-variables+
        for value = (environment-value variable)
        for value-key = (intern (string-upcase (subseq option 2)) "KEYWORD")
        when value
          do (setf (getf state value-key)
                   (parse-environment-option option variable value))
             (setf (getf (getf state :sources) value-key) variable))
  state)

(defun environment-flag-p (name)
  "True when the variable NAME is set to something other than 0, false, no
or off (case-insensitive). Empty or unset is false."
  (let ((value (environment-value name)))
    (and value
         (not (member value '("0" "false" "no" "off") :test #'string-equal)))))

(defun apply-environment-flags (state)
  (when (environment-flag-p "SPECTACL_READ_ONLY")
    (setf (getf state :read-only) t)
    (setf (getf (getf state :sources) :read-only) "SPECTACL_READ_ONLY"))
  state)

(defun make-cli-parse-state ()
  (apply-environment-flags
   (apply-environment-defaults
   (list :host +default-host+
         :port +default-port+
         :package +default-package+
         :timeout-ms +default-timeout-ms+
         :format +default-format+
         :max-output +default-max-output-lines+
         :sources '()
         :seen-host nil
         :seen-port nil
         :seen-package nil
         :seen-timeout-ms nil
         :seen-format nil
         :seen-max-output nil
         :read-only nil))))

(defun long-option-p (argument)
  (and (> (length argument) 2)
       (char= (char argument 0) #\-)
       (char= (char argument 1) #\-)))

(defun known-global-option-p (argument)
  (member argument
          '("--host" "--port" "--package" "--timeout-ms" "--format" "--max-output")
          :test #'string=))

(defun parse-global-option-value (option value)
  (cond
    ((string= option "--port")
     (parse-port value))
    ((string= option "--timeout-ms")
     (parse-timeout-ms value))
    ((string= option "--format")
     (parse-format value))
    ((string= option "--max-output")
     (parse-max-output value))
    (t
     value)))

(defun parse-global-option (option arguments state)
  (let ((seen-key (intern (format nil "SEEN-~A"
                                  (string-upcase (subseq option 2)))
                          "KEYWORD"))
        (value-key (intern (string-upcase (subseq option 2)) "KEYWORD")))
    (duplicate-option-p (getf state seen-key) option)
    (setf (getf state seen-key) t)
    (unless arguments
      (missing-option-value option))
    (setf (getf state value-key)
          (parse-global-option-value option (first arguments)))
    (setf (getf (getf state :sources) value-key) :flag)
    (rest arguments)))

(defun cli-context-from-parse-state (state command arguments)
  (make-cli-context
   :host (getf state :host)
   :port (getf state :port)
   :package (getf state :package)
   :timeout-ms (getf state :timeout-ms)
   :format (getf state :format)
   :max-output (getf state :max-output)
   :read-only (getf state :read-only)
   :sources (getf state :sources)
   :command command
   :command-arguments arguments))

(defun parse-cli-arguments (arguments)
  (let ((state (make-cli-parse-state)))
    (loop while arguments
          for argument = (pop arguments)
          do (cond
               ((or (string= argument "--help")
                    (string= argument "-h"))
                (return-from parse-cli-arguments :help))
               ((string= argument "--read-only")
                (setf (getf state :read-only) t)
                (setf (getf (getf state :sources) :read-only) :flag))
               ((known-global-option-p argument)
                (setf arguments
                      (parse-global-option argument arguments state)))
               ((long-option-p argument)
                (signal-cli-error "Unknown option: ~A" argument))
               (t
                (return-from parse-cli-arguments
                  (cli-context-from-parse-state state argument arguments)))))
    (signal-cli-error "Missing command")))

(defun read-only-refusal-reason (command-name)
  (cdr (assoc (string-downcase command-name) +read-only-refused-commands+
              :test #'string=)))

(defun read-only-allowed-commands ()
  (remove-if #'read-only-refusal-reason (reverse *command-order*)))

(defun refuse-read-only-command (context command-name reason)
  (let ((message (format nil "Refused in read-only mode: ~A ~A."
                         command-name reason)))
    (if (machine-readable-format-p context)
        (emit-machine-result
         context
         (make-command-result command-name
                              :refused
                              :reason :read-only
                              :message message
                              :result (list :command command-name)))
        (error 'spectacl-error
               :message (format nil "~A~%Allowed in read-only mode: ~{~A~^, ~}"
                                message
                                (read-only-allowed-commands))
               :exit-code 1))))

(defun dispatch-command (context)
  (let* ((command-name (cli-context-command context))
         (handler (and command-name
                       (gethash (string-downcase command-name) *command-handlers*))))
    (setf *usage-command* (and command-name (string-downcase command-name))
          *usage-format* (cli-context-format context))
    (unless handler
      (signal-runtime-error "Unknown or unimplemented command: ~A" command-name))
    (when (cli-context-read-only context)
      (let ((reason (read-only-refusal-reason command-name)))
        (when reason
          (return-from dispatch-command
            (refuse-read-only-command context command-name reason)))))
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
              :reason (transport-error-reason condition)
              :message (spectacl-error-message condition)
              :result (transport-error-result condition))))
          (debugger-entered (condition)
            (emit-machine-result
             context
             (make-command-result
              command-name
              :debugger
              :reason :debugger-entered
              :message (getf (getf (debugger-entered-result condition) :condition)
                             :message)
              :result (debugger-entered-result condition)))))
        (funcall handler context))))

(defun run-cli (arguments)
  (let ((parsed-arguments (parse-cli-arguments arguments)))
    (if (eq parsed-arguments :help)
        (progn
          (setf *usage-command* "help")
          (print-usage)
          0)
        (dispatch-command parsed-arguments))))

(register-command "quickstart"
                  #'handle-quickstart-command
                  :description "print a practical getting-started guide")
