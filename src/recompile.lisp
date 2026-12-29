(in-package #:spectacl)

(defparameter +compilation-severity-order+
  '(:read-error :error :warning :style-warning :note :redefinition))

(defun call-with-buffer-package-form (package-name body-form)
  "Wrap BODY-FORM so Slynk compiles in PACKAGE-NAME (when it exists in the
image): compile-string-for-emacs reads the form in *BUFFER-PACKAGE*."
  (if (null package-name)
      body-form
      `(let* ((buffer-package (find-package ,package-name))
              (buffer-package-symbol (find-symbol "*BUFFER-PACKAGE*" "SLYNK")))
         (if (and buffer-package buffer-package-symbol)
             (progv (list buffer-package-symbol) (list buffer-package)
               ,body-form)
             ,body-form))))

(defun make-recompile-form (form-text source-file offset line column
                            &optional package-name)
  (remote-helper-form
   `(labels ((normalize-note (note)
               (let ((record (list :message (getf note :message)
                                   :severity (getf note :severity)))
                     (source (location-source (getf note :location))))
                 (when source
                   (setf record (append record (list :source source))))
                 record))
             (normalize-result (result status)
               (destructuring-bind (tag notes successp duration loadp faslfile) result
                 (declare (ignore tag loadp faslfile))
                 (list :status status
                       :successp (if successp t nil)
                       :duration duration
                       :notes (mapcar #'normalize-note notes)))))
      (let ((*standard-output* (make-broadcast-stream))
            (*error-output* (make-broadcast-stream))
            (*trace-output* (make-broadcast-stream)))
        ;; A buffer name makes Slynk record the definition as
        ;; (:buffer-and-file buffer file) at (:offset position start);
        ;; without one it records the position of the file's first form.
        (let ((result ,(call-with-buffer-package-form
                        package-name
                        `(call-remote "SLYNK"
                                      "COMPILE-STRING-FOR-EMACS"
                                      ,form-text
                                      ,source-file
                                      '((:position ,offset) (:line ,line ,column))
                                      ,source-file
                                      nil))))
          (normalize-result result
                            (if (third result)
                                :ok
                                :compile-failed)))))))

(defun make-recompile-file-form (source-file)
  (remote-helper-form
   `(labels ((normalize-note (note)
               (let ((record (list :message (getf note :message)
                                   :severity (getf note :severity)))
                     (source (location-source (getf note :location))))
                 (when source
                   (setf record (append record (list :source source))))
                 record))
             (normalize-result (result status &optional message loaded)
               (destructuring-bind (tag notes successp duration loadp faslfile) result
                 (declare (ignore tag loadp))
                 (list :status status
                       :successp (if successp t nil)
                       :duration duration
                       :faslfile faslfile
                       :loaded (if loaded t nil)
                       :message message
                       :notes (mapcar #'normalize-note notes)))))
      (let ((*standard-output* (make-broadcast-stream))
            (*error-output* (make-broadcast-stream))
            (*trace-output* (make-broadcast-stream)))
        (let ((result (call-remote "SLYNK"
                                   "COMPILE-FILE-FOR-EMACS"
                                   ,source-file
                                   t)))
          (cond
            ((not (third result))
             (normalize-result result :compile-failed))
            ((null (sixth result))
             (normalize-result result
                               :compile-failed
                               "Compilation did not produce an output file"))
            (t
             (handler-case
                 (progn
                   (call-remote "SLYNK" "LOAD-FILE" (sixth result))
                   (normalize-result result :ok nil t))
               (error (condition)
                 (normalize-result result
                                   :load-failed
                                   (princ-to-string condition)))))))))))

(defun normalize-diagnostic (note)
  (let ((record (list :message (getf note :message)
                      :severity (getf note :severity)))
        (source (or (getf note :source)
                    (getf note :location))))
    (when source
      (setf record
            (append record
                    (list :source (normalize-source-location
                                   source)))))
    record))

(defun normalize-diagnostics (notes)
  (mapcar #'normalize-diagnostic notes))

(defun compilation-note-summary (diagnostics)
  (let ((pieces
          (loop for severity in +compilation-severity-order+
                for count = (count severity diagnostics
                                   :key (lambda (note) (getf note :severity)))
                when (plusp count)
                  collect (format nil "~D ~A~A"
                                  count
                                  (case severity
                                    (:read-error "read error")
                                    (:error "error")
                                    (:warning "warning")
                                    (:style-warning "style warning")
                                    (:note "note")
                                    (:redefinition "redefinition")
                                    (t (string-downcase (symbol-name severity))))
                                  (if (= count 1) "" "s")))))
    (when pieces
      (format nil "Compiler notes: ~{~A~^, ~}" pieces))))

(defun important-failure-notes (diagnostics)
  (let ((critical-notes (remove-if-not
                         (lambda (note)
                           (member (getf note :severity)
                                   '(:read-error :error)))
                         diagnostics)))
    (if critical-notes
        critical-notes
        diagnostics)))

(defun render-note-diagnostic (note)
  (let ((message (getf note :message))
        (severity (getf note :severity))
        (source (getf note :source)))
    (if source
        (format nil "~A: ~A (~A)"
                (string-downcase (symbol-name severity))
                message
                (source-location-text source))
        (format nil "~A: ~A"
                (string-downcase (symbol-name severity))
                message))))

(defun make-recompile-operation-result (command target response success-message failure-message)
  (let* ((diagnostics (normalize-diagnostics (getf response :notes)))
         (payload (list :target target
                        :successp (getf response :successp)
                        :duration (getf response :duration))))
    (when (getf response :faslfile)
      (setf payload (append payload (list :faslfile (getf response :faslfile)))))
    (when (member command '("recompile-file" "replace-symbol" "insert-before" "insert-after")
                  :test #'string=)
      (setf payload (append payload (list :loaded (getf response :loaded)))))
    (when (getf response :message)
      (setf payload (append payload (list :detail-message (getf response :message)))))
    (case (normalize-response-status response)
      (:ok
       (make-command-result command
                            :ok
                            :message success-message
                            :result payload
                            :diagnostics diagnostics))
      (:compile-failed
       (make-command-result command
                            :compile-failed
                            :message failure-message
                            :result payload
                            :diagnostics diagnostics))
      (:load-failed
       (make-command-result command
                            :load-failed
                            :message failure-message
                            :result payload
                            :diagnostics diagnostics))
      (t
       (signal-runtime-error "Unexpected recompile response: ~S" response)))))

(defun signal-compilation-failure (result)
  (let* ((payload (getf result :result))
         (diagnostics (getf result :diagnostics))
         (lines (remove nil
                        (append (list (getf result :message)
                                      (getf payload :detail-message)
                                      (compilation-note-summary diagnostics))
                                (mapcar #'render-note-diagnostic
                                        (important-failure-notes diagnostics))))))
    (signal-runtime-error "~{~A~^~%~}" lines)))

(defun signal-load-failure (result)
  (let* ((payload (getf result :result))
         (diagnostics (getf result :diagnostics))
         (lines (remove nil
                        (list (getf result :message)
                              (getf payload :detail-message)
                              (compilation-note-summary diagnostics)))))
    (signal-runtime-error "~{~A~^~%~}" lines)))

(defun emit-compilation-text (result)
  (case (getf result :status)
    (:ok
     (emit-lines
      (remove nil
              (list (getf result :message)
                    (compilation-note-summary (getf result :diagnostics))))))
    (:compile-failed
     (signal-compilation-failure result))
    (:load-failed
     (signal-load-failure result))
    (:stale-source
     (signal-runtime-error "~A" (getf result :message)))
    (t
     (emit-text (getf result :message)))))

(defun recompile-target-status-result (command symbol-name target)
  (case (normalize-response-status target)
    (:symbol-not-found
     (make-command-result
      command
      :not-found
      :reason :symbol-not-found
      :message "Symbol not found"
      :result (list :symbol symbol-name)))
    (:no-source-location
     (make-command-result
      command
      :no-source
      :reason :no-source-location
      :message (format nil "No source location for ~A" symbol-name)
      :result (list :symbol symbol-name)))
    (t
     (signal-runtime-error "Unexpected recompile target response: ~S" target))))

(defun stale-source-command-result (command symbol-name condition)
  "Result for a definition whose form could not be confirmed in its file."
  (make-command-result
   command
   :stale-source
   :reason :definition-not-confirmed
   :message (spectacl-error-message condition)
   :result (list :symbol symbol-name)))

(defun emit-recompile-target-text (result)
  (emit-text (getf result :message)))

(defun recompile-target-symbol-result (context target)
  (multiple-value-bind (source-file offset line column content start end form-text)
      (target-source-form-data target)
    (declare (ignore end))
    (make-recompile-operation-result
     "recompile"
     (getf target :symbol)
     (execute-query-form context
                         (make-recompile-form form-text
                                              source-file
                                              offset
                                              line
                                              column
                                              (source-package-at content start)))
     (format nil "Recompiled ~A" (getf target :symbol))
     (format nil "Compilation failed for ~A" (getf target :symbol)))))

(defun recompile-file-command-result (input-path response)
  (let ((result (make-recompile-operation-result
                 "recompile-file"
                 input-path
                 response
                 (format nil "Compiled and loaded ~A" input-path)
                 (format nil "Load failed for ~A" input-path))))
    (if (eq (getf result :status) :compile-failed)
        (make-command-result
         "recompile-file"
         :compile-failed
         :message (format nil "Compilation failed for ~A" input-path)
         :result (getf result :result)
         :diagnostics (getf result :diagnostics))
        result)))

(defun handle-recompile-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "recompile <symbol>"))
         (symbol-name (first arguments))
         (target (execute-query-form context
                                     (make-source-location-target-form symbol-name
                                                                       (cli-context-package context)))))
    (if (eq (normalize-response-status target) :ok)
        (emit-command-result
         context
         (handler-case (recompile-target-symbol-result context target)
           (unconfirmed-definition (condition)
             (stale-source-command-result "recompile" symbol-name condition)))
         #'emit-compilation-text)
        (emit-command-result
         context
         (recompile-target-status-result "recompile" symbol-name target)
         #'emit-recompile-target-text))))

(defun handle-recompile-file-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "recompile-file <file>"))
         (input-path (first arguments))
         (resolved-path (resolve-existing-source-file input-path))
         (result (recompile-file-command-result
                  input-path
                  (execute-query-form context
                                      (make-recompile-file-form resolved-path)))))
    (emit-command-result context result #'emit-compilation-text)))

(register-command "recompile"
                  #'handle-recompile-command
                  :description "recompile a single definition"
                  :machine-readable-p t)
(register-command "recompile-file"
                  #'handle-recompile-file-command
                  :description "recompile and reload a file"
                  :machine-readable-p t)
