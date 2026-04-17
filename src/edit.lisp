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
         (location-string (format nil "~A:~D" source-file offset))
         (end (scan-top-level-form-end content start-index location-string))
         (form-text (subseq content start-index end)))
    (multiple-value-bind (line column)
        (line-column-for-index content start-index)
      (execute-query-form context
                          (make-recompile-form form-text
                                               source-file
                                               offset
                                               line
                                               column)))))

(defun signal-edit-compilation-failure (edit-message target response)
  (let ((lines (remove nil
                       (append
                        (list (format nil "~A, but recompilation failed for ~A"
                                      edit-message
                                      target)
                              (getf response :message)
                              (compilation-note-summary (getf response :notes)))
                        (mapcar #'render-note-diagnostic
                                (important-failure-notes
                                 (getf response :notes)))))))
    (signal-runtime-error "~{~A~^~%~}" lines)))

(defun emit-edit-success (edit-message target response)
  (emit-lines (remove nil
                      (list edit-message
                            (format nil "Recompiled ~A" target)
                            (compilation-note-summary (getf response :notes))))))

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

(defun finalize-edit-recompile (context edit-message target-symbol updated-content target-start source-file)
  (let ((response (recompile-response-for-source context
                                                 updated-content
                                                 target-start
                                                 source-file)))
    (case (normalize-response-status response)
      (:ok
       (emit-edit-success edit-message target-symbol response))
      (:compile-failed
       (signal-edit-compilation-failure edit-message target-symbol response))
      (t
       (signal-runtime-error "Unexpected recompile response: ~S" response)))))

(defun finish-edit-command (context recompile-p edit-message target-symbol updated-content target-start source-file)
  (write-source-file-string source-file updated-content)
  (if recompile-p
      (finalize-edit-recompile context
                               edit-message
                               target-symbol
                               updated-content
                               target-start
                               source-file)
      (emit-text edit-message)))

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
                             recompile-p
                             (edit-command-success-message command-name target)
                             (getf target :symbol)
                             updated-content
                             target-start
                             source-file)))))

(defun handle-edit-target-status (status symbol-name target)
  (case status
    (:symbol-not-found
     (emit-text "Symbol not found"))
    (:no-source-location
     (emit-text (format nil "No source location for ~A" symbol-name)))
    (t
     (signal-runtime-error "Unexpected edit target response: ~S" target))))

(defun apply-edit-command (context command-name)
  (multiple-value-bind (recompile-p symbol-name new-form-file)
      (parse-edit-command-arguments context command-name)
    (let ((target (execute-query-form context
                                      (make-source-location-target-form symbol-name
                                                                        (cli-context-package context)))))
      (if (eq (normalize-response-status target) :ok)
          (perform-edit-command context command-name recompile-p target new-form-file)
          (handle-edit-target-status (normalize-response-status target)
                                     symbol-name
                                     target)))))

(defun handle-replace-symbol-command (context)
  (apply-edit-command context "replace-symbol"))

(defun handle-insert-before-command (context)
  (apply-edit-command context "insert-before"))

(defun handle-insert-after-command (context)
  (apply-edit-command context "insert-after"))

(register-command "replace-symbol"
                  #'handle-replace-symbol-command
                  :description "replace a top-level form from a file")
(register-command "insert-before"
                  #'handle-insert-before-command
                  :description "insert a form before a definition")
(register-command "insert-after"
                  #'handle-insert-after-command
                  :description "insert a form after a definition")
