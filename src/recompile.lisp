(in-package #:spectacl)

(defparameter +compilation-severity-order+
  '(:read-error :error :warning :style-warning :note :redefinition))

(defparameter +source-trim-characters+
  '(#\Space #\Tab #\Newline #\Return #\Page))

(defun make-recompile-target-form (symbol-name default-package)
  (make-symbol-query-form
   symbol-name
   default-package
   `(cond
      ((null resolved-symbol)
       '(:status :symbol-not-found))
      (t
       (let* ((definitions (call-remote "SLYNK"
                                        "FIND-DEFINITIONS-FOR-EMACS"
                                        (canonical-symbol-name resolved-symbol)))
              (location (loop for entry in definitions
                              for raw-location = (second entry)
                              for location-string = (and (location-file-name raw-location)
                                                         (location-offset raw-location)
                                                         (location-to-string raw-location))
                              when location-string
                                return location-string)))
         (if location
             (list :status :ok
                   :symbol (canonical-symbol-name resolved-symbol)
                   :location location)
             '(:status :no-source-location)))))))

(defun make-recompile-form (form-text source-file offset line column)
  (remote-helper-form
   `(flet ((normalize-note (note)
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
                                   ,source-file
                                   '((:position ,offset) (:line ,line ,column))
                                   ,source-file
                                   nil)))
          (normalize-result result
                            (if (third result)
                                :ok
                                :compile-failed)))))))

(defun make-recompile-file-form (source-file)
  (remote-helper-form
   `(flet ((normalize-note (note)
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

(defun parse-file-offset (location-string)
  (let ((separator (position #\: location-string :from-end t)))
    (unless separator
      (signal-runtime-error "Malformed source location: ~A" location-string))
    (let ((file-name (subseq location-string 0 separator))
          (offset-string (subseq location-string (1+ separator))))
      (unless (plusp (length file-name))
        (signal-runtime-error "Malformed source location: ~A" location-string))
      (handler-case
          (let ((offset (parse-integer offset-string)))
            (unless (plusp offset)
              (signal-runtime-error "Malformed source location: ~A" location-string))
            (values file-name offset))
        (parse-error ()
          (signal-runtime-error "Malformed source location: ~A" location-string))))))

(defun local-source-index (offset)
  (if (plusp offset)
      (1- offset)
      (signal-runtime-error "Malformed source offset: ~D" offset)))

(defun line-column-for-index (content index)
  (let ((line 1)
        (column 1))
    (loop for position from 0 below index
          for character = (char content position)
          do (if (char= character #\Newline)
                 (setf line (1+ line)
                       column 1)
                 (incf column)))
    (values line column)))

(defun extract-top-level-form-at-location (location-string)
  (multiple-value-bind (file-name offset)
      (parse-file-offset location-string)
    (handler-case
        (let* ((content (uiop:read-file-string file-name))
               (start (local-source-index offset)))
          (when (>= start (length content))
            (signal-runtime-error "Malformed source location: ~A" location-string))
          (multiple-value-bind (form end)
              (read-from-string content nil nil :start start)
            (declare (ignore form))
            (unless end
              (signal-runtime-error "Unable to read top-level form at ~A" location-string))
            (multiple-value-bind (line column)
                (line-column-for-index content start)
              (values file-name
                      offset
                      line
                      column
                      (string-right-trim +source-trim-characters+
                                         (subseq content start end))))))
      (error (condition)
        (signal-runtime-error "Unable to read top-level form at ~A: ~A"
                              location-string
                              condition)))))

(defun resolve-existing-source-file (input-path)
  (let ((resolved (probe-file input-path)))
    (unless resolved
      (signal-runtime-error "Unable to read source file ~A: file does not exist"
                            input-path))
    (namestring (truename resolved))))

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

(defun handle-recompile-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "recompile <symbol>"))
         (symbol-name (first arguments))
         (target (execute-query-form context
                                     (make-recompile-target-form symbol-name
                                                                 (cli-context-package context)))))
    (case (normalize-response-status target)
      (:ok
       (multiple-value-bind (source-file offset line column form-text)
           (extract-top-level-form-at-location (getf target :location))
         (let ((response (execute-query-form context
                                             (make-recompile-form form-text
                                                                  source-file
                                                                  offset
                                                                  line
                                                                  column))))
           (case (normalize-response-status response)
             (:ok
              (emit-compilation-success
               (format nil "Recompiled ~A" (getf target :symbol))
               (getf response :notes)))
             (:compile-failed
              (signal-compilation-failure (getf target :symbol) response))
             (:load-failed
              (signal-load-failure (getf target :symbol) response))
             (t
              (signal-runtime-error "Unexpected recompile response: ~S"
                                    response))))))
      (:symbol-not-found
       (emit-text "Symbol not found"))
      (:no-source-location
       (emit-text (format nil "No source location for ~A" symbol-name)))
      (t
       (signal-runtime-error "Unexpected recompile target response: ~S" target)))))

(defun handle-recompile-file-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "recompile-file <file>"))
         (input-path (first arguments))
         (resolved-path (resolve-existing-source-file input-path))
         (response (execute-query-form context
                                       (make-recompile-file-form resolved-path))))
    (case (normalize-response-status response)
      (:ok
       (emit-compilation-success
        (format nil "Compiled and loaded ~A" input-path)
        (getf response :notes)))
      (:compile-failed
       (signal-compilation-failure input-path response))
      (:load-failed
       (signal-load-failure input-path response))
      (t
       (signal-runtime-error "Unexpected recompile-file response: ~S" response)))))

(register-command "recompile" #'handle-recompile-command :description "recompile a single definition")
(register-command "recompile-file" #'handle-recompile-file-command :description "recompile and reload a file")
