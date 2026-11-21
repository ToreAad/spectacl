(in-package #:spectacl)

;;; find-source <form>: the source of a function value, such as a handler or
;;; closure kept in a table, which find-definition can't reach by name.

(defun find-source-body-form (form-text)
  `(let ((form (handler-case (parse-single-form-string ,form-text)
                 (error (condition)
                   (return-from find-source-query
                     (list :status :read-error
                           :message (princ-to-string condition)))))))
     (let ((object (handler-case
                       (let ((*standard-output* (make-broadcast-stream))
                             (*error-output* (make-broadcast-stream)))
                         (eval form))
                     (error (condition)
                       (return-from find-source-query
                         (list :status :eval-error
                               :type (prin1-to-string (type-of condition))
                               :message (princ-to-string condition)))))))
       (if (not (functionp object))
           (list :status :not-a-function
                 :type (prin1-to-string (type-of object)))
           (let* ((name (nth-value 2 (function-lambda-expression object)))
                  (location (ignore-errors
                              (call-remote "SLYNK-BACKEND"
                                           "FIND-SOURCE-LOCATION"
                                           object)))
                  (source (location-source location)))
             (let ((*print-pretty* nil))
               (list :status (if source :ok :no-source-location)
                     :function (prin1-to-string object)
                     :name (and name (prin1-to-string name))
                     :location source)))))))

(defun make-find-source-form (form-text)
  (make-structured-query-form
   `(block find-source-query
      ,(find-source-body-form form-text))))

(defun find-source-function-fields (response)
  (list :function (getf response :function)
        :name (getf response :name)))

(defun find-source-ok-result (form-text response)
  (make-command-result
   "find-source"
   :ok
   :result (append (list :form form-text)
                   (find-source-function-fields response)
                   (list :locations (normalize-location-list
                                     (list (getf response :location)))))))

(defun find-source-command-result (form-text response)
  (case (normalize-response-status response)
    (:ok
     (find-source-ok-result form-text response))
    (:no-source-location
     (make-command-result
      "find-source"
      :no-source
      :reason :no-source-location
      :message (format nil "No source location for ~A" (getf response :function))
      :result (append (list :form form-text)
                      (find-source-function-fields response)
                      (list :locations '()))))
    (:not-a-function
     (make-command-result
      "find-source"
      :not-found
      :reason :not-a-function
      :message (format nil "Not a function: the value is of type ~A"
                       (getf response :type))
      :result (list :form form-text :type (getf response :type))))
    (:read-error
     (make-command-result
      "find-source"
      :read-error
      :message (getf response :message)
      :result (list :form form-text)))
    (:eval-error
     (make-command-result
      "find-source"
      :eval-error
      :reason :error-signalled
      :message (getf response :message)
      :result (list :form form-text
                    :condition (list :type (getf response :type)
                                     :message (getf response :message)))))
    (t
     (signal-runtime-error "Unexpected find-source response: ~S" response))))

(defun emit-find-source-text (result)
  (case (getf result :status)
    (:ok
     (emit-text (first-result-location-text result)))
    ((:not-found :no-source)
     (emit-text (getf result :message)))
    (t
     (signal-runtime-error "~A" (getf result :message)))))

(defun handle-find-source-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "find-source <form>"))
         (form-text (first arguments)))
    (emit-command-result
     context
     (find-source-command-result form-text
                                 (execute-query-form context
                                                     (make-find-source-form form-text)))
     #'emit-find-source-text)))

(register-command "find-source"
                  #'handle-find-source-command
                  :description "source file and offset of a function value (lambda, closure)"
                  :machine-readable-p t)
