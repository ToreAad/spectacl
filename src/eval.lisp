(in-package #:spectacl)

;;; eval: text output relays Slynk's own echo; --format lisp|json wraps the
;;; form so the image reports values, printed output and errors separately.

(defun remote-eval-helper-definitions ()
  '((qualified-name (symbol)
     (let ((package (symbol-package symbol)))
       (if (null package)
           (symbol-name symbol)
           (format nil "~A~A~A"
                   (package-name package)
                   (if (eq (nth-value 1 (find-symbol (symbol-name symbol) package))
                           :external)
                       ":"
                       "::")
                   (symbol-name symbol)))))
    (safe-princ (object)
     (handler-case (princ-to-string object)
       (error () "#<error printing object>")))
    (safe-prin1 (object)
     (handler-case (prin1-to-string object)
       (error () "#<error printing value>")))
    (condition-type-name (condition)
     (let ((type (type-of condition)))
       (if (symbolp type)
           (qualified-name type)
           (safe-prin1 type))))
    (describe-restart (restart)
     (list :name (if (restart-name restart)
                     (qualified-name (restart-name restart))
                     "")
           :description (safe-princ restart)))
    (describe-condition (condition)
     (list :type (condition-type-name condition)
           :message (safe-princ condition)
           :restarts (mapcar #'describe-restart (compute-restarts condition))))
    (encode-result (plist)
     (let ((*print-length* nil)
           (*print-level* nil)
           (*print-readably* nil)
           (*print-circle* nil)
           (*package* (find-package "KEYWORD")))
       (prin1-to-string plist)))))

(defun remote-eval-body-form (form-text)
  `(let ((eval-output (make-string-output-stream))
         (eval-status :ok)
         (eval-values '())
         (eval-condition nil))
     (block evaluate
       (let ((*standard-output* eval-output)
             (*error-output* eval-output))
         (let ((eval-form
                 (handler-case (read-from-string ,form-text)
                   (error (condition)
                     (setf eval-status :read-error
                           eval-condition (describe-condition condition))
                     (return-from evaluate)))))
           (handler-bind ((error
                            (lambda (condition)
                              (setf eval-status :eval-error
                                    eval-condition (describe-condition condition))
                              (return-from evaluate))))
             (setf eval-values
                   (mapcar #'safe-prin1
                           (multiple-value-list (eval eval-form))))))))
     ;; A list around the string: Slynk's echo elides long top-level strings.
     (list (encode-result (list :status eval-status
                                :values eval-values
                                :output (get-output-stream-string eval-output)
                                :condition eval-condition)))))

(defun make-structured-eval-form (form-text)
  "Return the text of a form that evaluates FORM-TEXT in the image and
returns a one-element list holding a printed plist with :status, :values,
:output and :condition. Symbols are printed package-qualified, so the form reads the
same whatever the request's package."
  (let ((*package* (find-package "KEYWORD")))
    (prin1-to-string
     (sanitize-remote-form
      `(labels ,(remote-eval-helper-definitions)
         ,(remote-eval-body-form form-text))))))

(defun first-or-self (value)
  (if (consp value) (first value) value))

(defun execute-structured-eval (context form-text)
  (let ((encoded (first-or-self
                  (execute-query-form context (make-structured-eval-form form-text)))))
    (unless (stringp encoded)
      (signal-detailed-transport-error
       :protocol-parse-failed
       (cli-context-transport-result context
                                     :phase :parse-response
                                     :payload (prin1-to-string encoded))
       "Unexpected eval response: ~S"
       encoded))
    (parse-printed-object encoded context)))

(defun eval-condition-result (response)
  (let ((condition (getf response :condition)))
    (list :type (getf condition :type)
          :message (getf condition :message)
          :restarts (getf condition :restarts))))

(defun cut-eval-response (context response)
  "Apply --max-output to the output and to each value of RESPONSE. Adds
:truncated t when anything was cut."
  (let ((truncated nil))
    (flet ((cut (text)
             (multiple-value-bind (cut-text cut-p) (context-cut-text context text)
               (when cut-p (setf truncated t))
               cut-text)))
      (let ((output (cut (or (getf response :output) "")))
            (printed-values (mapcar #'cut (getf response :values))))
        (append (list :status (getf response :status)
                      :output output
                      :values printed-values
                      :condition (getf response :condition))
                (and truncated (list :truncated t)))))))

(defun eval-success-result (response)
  (append (list :values (getf response :values)
                :output (getf response :output))
          (and (getf response :truncated) (list :truncated t))))

(defun eval-command-result (response)
  (let ((output (or (getf response :output) "")))
    (case (getf response :status)
      (:ok
       (make-command-result "eval" :ok
                            :result (eval-success-result response)))
      (:eval-error
       (make-command-result "eval" :eval-error
                            :reason :error-signalled
                            :message (getf (getf response :condition) :message)
                            :result (list :values '()
                                          :output output
                                          :condition (eval-condition-result response))))
      (:read-error
       (make-command-result "eval" :read-error
                            :reason :form-read-failed
                            :message (getf (getf response :condition) :message)
                            :result (list :values '()
                                          :output output
                                          :condition (eval-condition-result response))))
      (t
       (signal-runtime-error "Unexpected eval response: ~S" response)))))

(defun parse-eval-command-arguments (context)
  (let ((arguments (copy-list (cli-context-command-arguments context)))
        (stdin-p nil)
        (form-text nil)
        (synopsis "eval [--stdin] <form>"))
    (loop while arguments
          for argument = (pop arguments)
          do (cond
               ((string= argument "--stdin")
                (when stdin-p
                  (signal-cli-error "Duplicate option: --stdin~%Usage: spectacl ~A"
                                    synopsis))
                (setf stdin-p t))
               ((and (> (length argument) 2)
                     (char= (char argument 0) #\-)
                     (char= (char argument 1) #\-))
                (signal-cli-error "Unknown option: ~A~%Usage: spectacl ~A"
                                  argument
                                  synopsis))
               (form-text
                (signal-cli-error "Usage: spectacl ~A" synopsis))
               (t
                (setf form-text argument))))
    (cond
      ((and stdin-p form-text)
       (signal-cli-error "Use either --stdin or an inline form~%Usage: spectacl ~A"
                         synopsis))
      ((and (not stdin-p) (null form-text))
       (signal-cli-error "Usage: spectacl ~A" synopsis))
      (t
       (values stdin-p form-text)))))

(defun eval-command-form-text (context)
  (multiple-value-bind (stdin-p inline-form)
      (parse-eval-command-arguments context)
    (if stdin-p
        (nth-value 0
                   (read-single-top-level-form-stdin-data
                    :package-name (cli-context-package context)))
        inline-form)))

(defun emit-eval-text (context output value)
  ;; Output and value are cut separately, so a long compile log can't hide
  ;; the value.
  (emit-text (context-cut-text context output))
  (emit-text (context-cut-text context value)))

(defun handle-text-eval-command (context form)
  (multiple-value-bind (output value)
      (eval-with-slynk (cli-context-host context)
                       (cli-context-port context)
                       form
                       :package-name (cli-context-package context)
                       :timeout-ms (cli-context-timeout-ms context))
    (emit-eval-text context output value)))

(defun handle-eval-command (context)
  (let ((form (eval-command-form-text context)))
    (if (machine-readable-format-p context)
        (emit-machine-result context
                             (eval-command-result
                              (cut-eval-response
                               context
                               (execute-structured-eval context form))))
        (handle-text-eval-command context form))))

(register-command "eval"
                  #'handle-eval-command
                  :description "evaluate an arbitrary form"
                  :machine-readable-p t)
