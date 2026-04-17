(in-package #:spectacl)

(defparameter +compilation-severity-order+
  '(:read-error :error :warning :style-warning :note :redefinition))

(defun make-recompile-form (form-text source-file offset line column)
  (remote-helper-form
   `(labels ((normalize-note (note)
               (list :message (getf note :message)
                     :severity (getf note :severity)
                     :location (location-to-string (getf note :location))))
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
        (let ((result (call-remote "SLYNK"
                                   "COMPILE-STRING-FOR-EMACS"
                                   ,form-text
                                   nil
                                   '((:position ,offset) (:line ,line ,column))
                                   ,source-file
                                   nil)))
          (normalize-result result
                            (if (third result)
                                :ok
                                :compile-failed)))))))

(defun make-recompile-file-form (source-file)
  (remote-helper-form
   `(labels ((normalize-note (note)
               (list :message (getf note :message)
                     :severity (getf note :severity)
                     :location (location-to-string (getf note :location))))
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

(defun compilation-note-summary (notes)
  (let ((pieces
          (loop for severity in +compilation-severity-order+
                for count = (count severity notes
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

(defun important-failure-notes (notes)
  (let ((critical-notes (remove-if-not
                         (lambda (note)
                           (member (getf note :severity)
                                   '(:read-error :error)))
                         notes)))
    (if critical-notes
        critical-notes
        notes)))

(defun render-note-diagnostic (note)
  (let ((message (getf note :message))
        (severity (getf note :severity))
        (location (getf note :location)))
    (if location
        (format nil "~A: ~A (~A)"
                (string-downcase (symbol-name severity))
                message
                location)
        (format nil "~A: ~A"
                (string-downcase (symbol-name severity))
                message))))

(defun emit-compilation-success (message notes)
  (emit-lines (remove nil (list message
                                (compilation-note-summary notes)))))

(defun signal-compilation-failure (target response)
  (let ((lines (remove nil
                       (append (list (format nil "Compilation failed for ~A" target)
                                     (getf response :message)
                                     (compilation-note-summary (getf response :notes)))
                               (mapcar #'render-note-diagnostic
                                       (important-failure-notes
                                        (getf response :notes)))))))
    (signal-runtime-error "~{~A~^~%~}" lines)))

(defun signal-load-failure (target response)
  (let ((lines (remove nil
                       (list (format nil "Load failed for ~A" target)
                             (getf response :message)
                             (compilation-note-summary (getf response :notes))))))
    (signal-runtime-error "~{~A~^~%~}" lines)))

(defun handle-recompile-response (target response success-message)
  (case (normalize-response-status response)
    (:ok
     (emit-compilation-success success-message (getf response :notes)))
    (:compile-failed
     (signal-compilation-failure target response))
    (:load-failed
     (signal-load-failure target response))
    (t
     (signal-runtime-error "Unexpected recompile response: ~S" response))))

(defun handle-recompile-target-status (status symbol-name target)
  (case status
    (:symbol-not-found
     (emit-text "Symbol not found"))
    (:no-source-location
     (emit-text (format nil "No source location for ~A" symbol-name)))
    (t
     (signal-runtime-error "Unexpected recompile target response: ~S" target))))

(defun recompile-target-symbol (context target)
  (multiple-value-bind (source-file offset line column content start end form-text)
      (source-form-data-at-location (getf target :location))
    (declare (ignore content start end))
    (handle-recompile-response
     (getf target :symbol)
     (execute-query-form context
                         (make-recompile-form form-text
                                              source-file
                                              offset
                                              line
                                              column))
     (format nil "Recompiled ~A" (getf target :symbol)))))

(defun handle-recompile-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "recompile <symbol>"))
         (symbol-name (first arguments))
         (target (execute-query-form context
                                      (make-source-location-target-form symbol-name
                                                                        (cli-context-package context)))))
    (if (eq (normalize-response-status target) :ok)
        (recompile-target-symbol context target)
        (handle-recompile-target-status (normalize-response-status target)
                                        symbol-name
                                        target))))

(defun handle-recompile-file-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "recompile-file <file>"))
         (input-path (first arguments))
         (resolved-path (resolve-existing-source-file input-path))
         (response (execute-query-form context
                                       (make-recompile-file-form resolved-path))))
    (handle-recompile-response input-path
                               response
                               (format nil "Compiled and loaded ~A" input-path))))

(register-command "recompile" #'handle-recompile-command :description "recompile a single definition")
(register-command "recompile-file" #'handle-recompile-file-command :description "recompile and reload a file")
