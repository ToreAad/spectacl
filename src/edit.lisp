(in-package #:spectacl)

(defun command-option-argument-p (argument)
  (and (> (length argument) 2)
       (char= (char argument 0) #\-)
       (char= (char argument 1) #\-)))

(defun parse-edit-command-arguments (context command-name)
  (let ((arguments (copy-list (cli-context-command-arguments context)))
        (recompile-p nil)
        (synopsis (format nil "~A [--recompile] <symbol> <new-form-file>"
                          command-name)))
    (loop while (and arguments
                     (command-option-argument-p (first arguments)))
          for option = (pop arguments)
          do (cond
               ((string= option "--recompile")
                (when recompile-p
                  (signal-cli-error "Duplicate option: --recompile~%Usage: spectacl ~A"
                                    synopsis))
                (setf recompile-p t))
               (t
                (signal-cli-error "Unknown option: ~A~%Usage: spectacl ~A"
                                  option
                                  synopsis))))
    (unless (= (length arguments) 2)
      (signal-cli-error "Usage: spectacl ~A" synopsis))
    (values recompile-p
            (first arguments)
            (second arguments))))

(defun string-starts-with-newline-p (text)
  (and (plusp (length text))
       (newline-character-p (char text 0))))

(defun string-ends-with-newline-p (text)
  (and (plusp (length text))
       (newline-character-p (char text (1- (length text))))))

(defun blank-line-separator (newline-style)
  (concatenate 'string newline-style newline-style))

(defun separator-before-adjacent-content (prefix newline-style)
  (cond
    ((zerop (length prefix))
     "")
    ((string-ends-with-newline-p prefix)
     newline-style)
    (t
     (blank-line-separator newline-style))))

(defun separator-after-adjacent-content (suffix newline-style)
  (cond
    ((zerop (length suffix))
     "")
    ((string-starts-with-newline-p suffix)
     newline-style)
    (t
     (blank-line-separator newline-style))))

(defun write-source-file-string (path content)
  (handler-case
      (with-open-file (stream path
                              :direction :output
                              :if-exists :supersede
                              :if-does-not-exist :create)
        (write-string content stream))
    (error (condition)
      (signal-runtime-error "Unable to write source file ~A: ~A" path condition))))

(defun recompile-response-for-source (context content start-index source-file)
  (let* ((offset (1+ start-index))
         (location (make-source-location :file source-file :offset offset))
         (end (scan-top-level-form-end content start-index
                                       (source-location-display-string location)))
         (form-text (subseq content start-index end)))
    (multiple-value-bind (line column)
        (line-column-for-index content start-index)
      (execute-query-form context
                          (make-recompile-form form-text
                                               source-file
                                               offset
                                               line
                                               column)))))

(defun replace-source-form (content start end new-form-text)
  (values (concatenate 'string
                       (subseq content 0 start)
                       new-form-text
                       (subseq content end))
          start))

(defun insert-source-form-before (content start new-form-text newline-style)
  (let* ((prefix (subseq content 0 start))
         (suffix (subseq content start))
         (inserted-block (concatenate 'string
                                      (separator-before-adjacent-content prefix newline-style)
                                      new-form-text
                                      (separator-after-adjacent-content suffix newline-style))))
    (values (concatenate 'string prefix inserted-block suffix)
            (+ (length prefix) (length inserted-block)))))

(defun insert-source-form-after (content start end new-form-text newline-style)
  (let* ((prefix (subseq content 0 end))
         (suffix (subseq content end))
         (inserted-block (concatenate 'string
                                      (separator-before-adjacent-content prefix newline-style)
                                      new-form-text
                                      (separator-after-adjacent-content suffix newline-style))))
    (values (concatenate 'string prefix inserted-block suffix)
            start)))

(defun edit-command-success-message (command-name target)
  (ecase command-name
    ("replace-symbol"
     (format nil "Replaced ~A in ~A" (getf target :symbol) (getf target :file)))
    ("insert-before"
     (format nil "Inserted before ~A in ~A" (getf target :symbol) (getf target :file)))
    ("insert-after"
     (format nil "Inserted after ~A in ~A" (getf target :symbol) (getf target :file)))))

(defun apply-source-edit-operation (command-name content start end new-form-text newline-style)
  (ecase command-name
    ("replace-symbol"
     (replace-source-form content start end new-form-text))
    ("insert-before"
     (insert-source-form-before content start new-form-text newline-style))
    ("insert-after"
     (insert-source-form-after content start end new-form-text newline-style))))

(defun edit-target-status-result (command-name symbol-name target)
  (case (normalize-response-status target)
    (:symbol-not-found
     (make-command-result
      command-name
      :not-found
      :reason :symbol-not-found
      :message "Symbol not found"
      :result (list :symbol symbol-name)))
    (:no-source-location
     (make-command-result
      command-name
      :no-source
      :reason :no-source-location
      :message (format nil "No source location for ~A" symbol-name)
      :result (list :symbol symbol-name)))
    (t
     (signal-runtime-error "Unexpected edit target response: ~S" target))))

(defun edit-base-payload (command-name target-symbol source-file recompile-p)
  (list :operation command-name
        :symbol target-symbol
        :file source-file
        :edit-applied t
        :recompile-requested (if recompile-p t nil)))

(defun make-edit-result (command-name target-symbol source-file edit-message recompile-p
                          &optional recompile-response)
  (let ((payload (edit-base-payload command-name target-symbol source-file recompile-p)))
    (if (null recompile-response)
        (make-command-result
         command-name
         :ok
         :message edit-message
         :result (append payload (list :recompiled nil)))
        (let* ((diagnostics (normalize-diagnostics (getf recompile-response :notes)))
               (extended-payload (append payload
                                         (list :recompiled (if (eq (getf recompile-response :status) :ok)
                                                               t
                                                               nil)
                                               :duration (getf recompile-response :duration)
                                               :recompile-message
                                               (format nil "Recompiled ~A" target-symbol)))))
          (when (getf recompile-response :message)
            (setf extended-payload
                  (append extended-payload
                          (list :detail-message (getf recompile-response :message)))))
          (case (normalize-response-status recompile-response)
            (:ok
             (make-command-result
              command-name
              :ok
              :message edit-message
              :result extended-payload
              :diagnostics diagnostics))
            (:compile-failed
             (make-command-result
              command-name
              :compile-failed
              :message (format nil "~A, but recompilation failed for ~A"
                               edit-message
                               target-symbol)
              :result extended-payload
              :diagnostics diagnostics))
            (t
             (signal-runtime-error "Unexpected recompile response: ~S"
                                   recompile-response)))))))

(defun signal-edit-compilation-failure (result)
  (let* ((payload (getf result :result))
         (diagnostics (getf result :diagnostics))
         (lines (remove nil
                        (append
                         (list (getf result :message)
                               (getf payload :detail-message)
                               (compilation-note-summary diagnostics))
                         (mapcar #'render-note-diagnostic
                                 (important-failure-notes diagnostics))))))
    (signal-runtime-error "~{~A~^~%~}" lines)))

(defun emit-edit-text (result)
  (case (getf result :status)
    (:ok
     (let ((payload (getf result :result)))
       (if (getf payload :recompile-requested)
           (emit-lines
            (remove nil
                    (list (getf result :message)
                          (getf payload :recompile-message)
                          (compilation-note-summary (getf result :diagnostics)))))
           (emit-text (getf result :message)))))
    (:compile-failed
     (signal-edit-compilation-failure result))
    (t
     (emit-text (getf result :message)))))

(defun emit-result-message-text (result)
  (emit-text (getf result :message)))

(defun finish-edit-command (context command-name recompile-p edit-message
                             target-symbol updated-content target-start source-file)
  (write-source-file-string source-file updated-content)
  (make-edit-result command-name
                    target-symbol
                    source-file
                    edit-message
                    recompile-p
                    (and recompile-p
                         (recompile-response-for-source context
                                                        updated-content
                                                        target-start
                                                        source-file))))

(defun perform-edit-command (context command-name recompile-p target new-form-file)
  (multiple-value-bind (source-file offset line column content start end form-text)
      (source-form-data-at-location (getf target :location))
    (declare (ignore offset line column form-text))
    (let* ((new-form-text (read-single-top-level-form-file new-form-file))
           (newline-style (detect-newline-style content)))
      (setf (getf target :file) source-file)
      (multiple-value-bind (updated-content target-start)
          (apply-source-edit-operation command-name
                                       content
                                       start
                                       end
                                       new-form-text
                                       newline-style)
        (finish-edit-command context
                             command-name
                             recompile-p
                             (edit-command-success-message command-name target)
                             (getf target :symbol)
                             updated-content
                             target-start
                             source-file)))))

(defun apply-edit-command (context command-name)
  (multiple-value-bind (recompile-p symbol-name new-form-file)
      (parse-edit-command-arguments context command-name)
    (let ((target (execute-query-form context
                                      (make-source-location-target-form symbol-name
                                                                        (cli-context-package context)))))
      (if (eq (normalize-response-status target) :ok)
          (emit-command-result
           context
           (perform-edit-command context command-name recompile-p target new-form-file)
           #'emit-edit-text)
          (emit-command-result
           context
           (edit-target-status-result command-name symbol-name target)
           #'emit-result-message-text)))))

(defun handle-replace-symbol-command (context)
  (apply-edit-command context "replace-symbol"))

(defun handle-insert-before-command (context)
  (apply-edit-command context "insert-before"))

(defun handle-insert-after-command (context)
  (apply-edit-command context "insert-after"))

(register-command "replace-symbol"
                  #'handle-replace-symbol-command
                  :description "replace a top-level form from a file"
                  :machine-readable-p t)
(register-command "insert-before"
                  #'handle-insert-before-command
                  :description "insert a form before a definition"
                  :machine-readable-p t)
(register-command "insert-after"
                  #'handle-insert-after-command
                  :description "insert a form after a definition"
                  :machine-readable-p t)
