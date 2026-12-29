(in-package #:spectacl)

(defparameter +unified-diff-context-lines+ 3)

(defun command-option-argument-p (argument)
  (and (> (length argument) 2)
       (char= (char argument 0) #\-)
       (char= (char argument 1) #\-)))

(defun edit-command-synopsis (command-name)
  (format nil
          "~A [--dry-run] [--diff] [--recompile] [--rollback-on-compile-failure] [--stdin] <symbol> [<new-form-file>]"
          command-name))

(defun signal-edit-option-error (synopsis control-string &rest arguments)
  (error 'spectacl-error
         :message (apply #'format nil
                         (concatenate 'string control-string "~%Usage: spectacl ~A")
                         (append arguments (list synopsis)))
         :show-usage-p t))

(defun edit-option-key (option)
  (cond
    ((string= option "--dry-run") :dry-run-p)
    ((string= option "--diff") :diff-p)
    ((string= option "--recompile") :recompile-p)
    ((string= option "--rollback-on-compile-failure") :rollback-p)
    ((string= option "--stdin") :stdin-p)
    (t nil)))

(defun mark-edit-option (options option synopsis)
  (let ((key (edit-option-key option)))
    (unless key
      (signal-edit-option-error synopsis "Unknown option: ~A" option))
    (when (getf options key)
      (signal-edit-option-error synopsis "Duplicate option: ~A" option))
    (setf (getf options key) t)
    options))

(defun validate-edit-option-combination (options synopsis)
  (let ((preview-p (or (getf options :dry-run-p)
                       (getf options :diff-p))))
    (when (and (getf options :dry-run-p)
               (getf options :diff-p))
      (signal-edit-option-error synopsis
                                "Choose at most one preview option: --dry-run or --diff"))
    (when (and preview-p (getf options :recompile-p))
      (signal-edit-option-error synopsis
                                "Preview options cannot be combined with --recompile"))
    (when (and preview-p (getf options :rollback-p))
      (signal-edit-option-error synopsis
                                "Preview options cannot be combined with --rollback-on-compile-failure"))
    (when (and (getf options :rollback-p)
               (not (getf options :recompile-p)))
      (signal-edit-option-error synopsis
                                "--rollback-on-compile-failure requires --recompile"))))

(defun validate-edit-operand-count (options arguments synopsis)
  (cond
    ((getf options :stdin-p)
     (unless (= (length arguments) 1)
       (signal-cli-error "Usage: spectacl ~A" synopsis)))
    ((/= (length arguments) 2)
     (signal-cli-error "Usage: spectacl ~A" synopsis))))

(defun edit-options-with-preview (options)
  (list :dry-run-p (getf options :dry-run-p)
        :diff-p (getf options :diff-p)
        :preview-p (or (getf options :dry-run-p)
                       (getf options :diff-p))
        :recompile-p (getf options :recompile-p)
        :rollback-p (getf options :rollback-p)
        :stdin-p (getf options :stdin-p)))

(defun parse-edit-command-arguments (context command-name)
  (let ((arguments (copy-list (cli-context-command-arguments context)))
        (options '())
        (synopsis (edit-command-synopsis command-name)))
    (loop while (and arguments
                     (command-option-argument-p (first arguments)))
          for option = (pop arguments)
          do (setf options (mark-edit-option options option synopsis)))
    (validate-edit-option-combination options synopsis)
    (validate-edit-operand-count options arguments synopsis)
    (values (edit-options-with-preview options)
            (first arguments)
            (second arguments))))

(defun string-starts-with-newline-p (text)
  (and (plusp (length text))
       (newline-character-p (char text 0))))

(defun string-ends-with-newline-p (text)
  (let ((length (length text)))
    (and (plusp length)
         (newline-character-p (char text (1- length))))))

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

(defun make-edit-temp-path (source-file)
  (let* ((pathname (pathname source-file))
         (directory (make-pathname :name nil :type nil :defaults pathname))
         (temp-name (format nil
                            ".spectacl-edit-~A-~A.tmp"
                            (file-namestring pathname)
                            (string-downcase (symbol-name (gensym "TMP"))))))
    (merge-pathnames temp-name directory)))

(defun cleanup-edit-temp-file (temp-path)
  (when (probe-file temp-path)
    (ignore-errors
      (delete-file temp-path))))

(defun write-source-file-string (path content)
  (let ((temp-path (make-edit-temp-path path)))
    (unwind-protect
         (handler-case
             (progn
               (with-open-file (stream temp-path
                                       :direction :output
                                       :if-exists :supersede
                                       :if-does-not-exist :create)
                 (write-string content stream)
                 (finish-output stream))
               (uiop:rename-file-overwriting-target temp-path path))
           (error (condition)
             (signal-runtime-error "Unable to write source file ~A: ~A" path condition)))
      (cleanup-edit-temp-file temp-path))))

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
                                               column
                                               (source-package-at content start-index))))))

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

(defun edit-command-preview-message (command-name target)
  (ecase command-name
    ("replace-symbol"
     (format nil "Would replace ~A in ~A" (getf target :symbol) (getf target :file)))
    ("insert-before"
     (format nil "Would insert before ~A in ~A" (getf target :symbol) (getf target :file)))
    ("insert-after"
     (format nil "Would insert after ~A in ~A" (getf target :symbol) (getf target :file)))))

(defun apply-source-edit-operation (command-name content start end new-form-text newline-style)
  (ecase command-name
    ("replace-symbol"
     (replace-source-form content start end new-form-text))
    ("insert-before"
     (insert-source-form-before content start new-form-text newline-style))
    ("insert-after"
     (insert-source-form-after content start end new-form-text newline-style))))

(defun target-symbol-package-name (target-symbol)
  (let ((separator (and target-symbol
                        (position #\: target-symbol))))
    (when (and separator (plusp separator))
      (subseq target-symbol 0 separator))))

(defun lambda-list-keyword-p (form)
  (and (symbolp form)
       (plusp (length (symbol-name form)))
       (char= (char (symbol-name form) 0) #\&)))

(defun method-required-parameter-specializer (parameter)
  (cond
    ((symbolp parameter)
     t)
    ((and (consp parameter)
          (symbolp (first parameter)))
     (or (second parameter) t))
    (t
     parameter)))

(defun method-required-specializers (lambda-list)
  (loop for parameter in lambda-list
        until (lambda-list-keyword-p parameter)
        collect (method-required-parameter-specializer parameter)))

(defun defmethod-lambda-list-position (tail)
  (position-if #'listp tail))

(defun defmethod-identity (form)
  (let* ((tail (cddr form))
         (lambda-list-position (defmethod-lambda-list-position tail))
         (qualifiers (subseq tail 0 lambda-list-position))
         (lambda-list (and lambda-list-position
                           (nth lambda-list-position tail))))
    (values (second form)
            qualifiers
            (and lambda-list
                 (method-required-specializers lambda-list)))))

(defparameter +definition-identity-operators+
  '("defun"
    "defmacro"
    "defgeneric"
    "defclass"
    "defvar"
    "defparameter"
    "defconstant"))

(defun definition-identity-operator-p (operator-name)
  (member operator-name +definition-identity-operators+ :test #'string=))

(defun known-defmethod-identity (operator-name form)
  (multiple-value-bind (generic-function qualifiers specializers)
      (defmethod-identity form)
    (values operator-name
            (list generic-function qualifiers specializers))))

(defun known-definition-identity (form)
  (when (and (consp form)
             (symbolp (first form)))
    (let ((operator-name (string-downcase (symbol-name (first form)))))
      (cond
        ((string= operator-name "defmethod")
         (known-defmethod-identity operator-name form))
        ((definition-identity-operator-p operator-name)
         (values operator-name (second form)))
        (t
         (values nil nil))))))

(defun definition-designator-text (designator)
  (let ((*print-case* :upcase))
    (prin1-to-string designator)))

(defun validate-replacement-definition (command-name target-symbol source-form replacement-form)
  (when (and (string= command-name "replace-symbol")
             source-form)
    (multiple-value-bind (source-operator source-designator)
        (known-definition-identity source-form)
      (when source-operator
        (multiple-value-bind (replacement-operator replacement-designator)
            (known-definition-identity replacement-form)
          (unless (and replacement-operator
                       (string= source-operator replacement-operator)
                       (equal source-designator replacement-designator))
            (signal-runtime-error
             "Replacement form for ~A must preserve definition identity as ~A ~A"
             target-symbol
             source-operator
             (definition-designator-text source-designator))))))))

(defun trim-diff-line-ending (line)
  (let ((end (length line)))
    (if (and (plusp end)
             (char= (char line (1- end)) #\Return))
        (subseq line 0 (1- end))
        line)))

(defun cons-trimmed-diff-line (text start end lines)
  (cons (trim-diff-line-ending (subseq text start end))
        lines))

(defun split-text-into-diff-lines (text)
  (if (zerop (length text))
      '()
      (let ((lines '())
            (start 0)
            (limit (length text)))
        (loop for newline = (position #\Newline text :start start)
              while newline
              do (setf lines (cons-trimmed-diff-line text start newline lines)
                       start (1+ newline)))
        (when (< start limit)
          (setf lines (cons-trimmed-diff-line text start limit lines)))
        (nreverse lines))))

(defun line-diff-cell-value (old-vector new-vector matrix old-index new-index)
  (if (string= (aref old-vector old-index)
               (aref new-vector new-index))
      (1+ (aref matrix (1+ old-index) (1+ new-index)))
      (max (aref matrix (1+ old-index) new-index)
           (aref matrix old-index (1+ new-index)))))

(defun make-line-diff-matrix (old-vector new-vector)
  (let* ((old-count (length old-vector))
         (new-count (length new-vector))
         (matrix (make-array (list (1+ old-count) (1+ new-count))
                             :element-type 'fixnum
                             :initial-element 0)))
    (loop for old-index downfrom (1- old-count) to 0
          do (loop for new-index downfrom (1- new-count) to 0
                   do (setf (aref matrix old-index new-index)
                            (line-diff-cell-value old-vector
                                                  new-vector
                                                  matrix
                                                  old-index
                                                  new-index))))
    matrix))

(defun line-diff-step (old-vector new-vector matrix old-index new-index)
  (cond
    ((string= (aref old-vector old-index)
              (aref new-vector new-index))
     (values :equal
             (aref old-vector old-index)
             (1+ old-index)
             (1+ new-index)))
    (t
     (let ((delete-score (aref matrix (1+ old-index) new-index))
           (insert-score (aref matrix old-index (1+ new-index))))
       (if (>= delete-score insert-score)
           (values :delete (aref old-vector old-index) (1+ old-index) new-index)
           (values :insert (aref new-vector new-index) old-index (1+ new-index)))))))

(defun compute-line-diff-operations (old-lines new-lines)
  (let* ((old-vector (coerce old-lines 'vector))
         (new-vector (coerce new-lines 'vector))
         (old-count (length old-vector))
         (new-count (length new-vector))
         (matrix (make-line-diff-matrix old-vector new-vector)))
    (let ((old-index 0)
          (new-index 0)
          (operations '()))
      (loop while (and (< old-index old-count)
                       (< new-index new-count))
            do (multiple-value-bind (tag line next-old-index next-new-index)
                   (line-diff-step old-vector new-vector matrix old-index new-index)
                 (push (list tag line) operations)
                 (setf old-index next-old-index
                       new-index next-new-index)))
      (loop while (< old-index old-count)
            do (push (list :delete (aref old-vector old-index)) operations)
               (incf old-index))
      (loop while (< new-index new-count)
            do (push (list :insert (aref new-vector new-index)) operations)
               (incf new-index))
      (nreverse operations))))

(defun annotate-diff-operations (operations)
  (let ((old-line 1)
        (new-line 1))
    (mapcar
     (lambda (operation)
       (destructuring-bind (tag line) operation
         (prog1 (list :tag tag
                      :line line
                      :old-line old-line
                      :new-line new-line)
           (unless (eq tag :insert)
             (incf old-line))
           (unless (eq tag :delete)
             (incf new-line)))))
     operations)))

(defun diff-hunk-old-count (operations)
  (count-if (lambda (operation)
              (not (eq (getf operation :tag) :insert)))
            operations))

(defun diff-hunk-new-count (operations)
  (count-if (lambda (operation)
              (not (eq (getf operation :tag) :delete)))
            operations))

(defun write-unified-diff-hunk (stream operations)
  (let* ((first-operation (first operations))
         (old-start (getf first-operation :old-line))
         (new-start (getf first-operation :new-line))
         (old-count (diff-hunk-old-count operations))
         (new-count (diff-hunk-new-count operations)))
    (format stream "@@ -~D,~D +~D,~D @@~%" old-start old-count new-start new-count)
    (dolist (operation operations)
      (write-char (ecase (getf operation :tag)
                    (:equal #\Space)
                    (:delete #\-)
                    (:insert #\+))
                  stream)
      (write-string (getf operation :line) stream)
      (terpri stream))))

(defun changed-diff-operation-p (operation)
  (not (eq (getf operation :tag) :equal)))

(defun skip-equal-diff-operations (operations index operation-count)
  (loop while (and (< index operation-count)
                   (not (changed-diff-operation-p (nth index operations))))
        do (incf index))
  index)

(defun scan-diff-hunk-last-change (operations index operation-count)
  (let ((last-change index)
        (scan (1+ index)))
    (loop while (< scan operation-count)
          do (if (changed-diff-operation-p (nth scan operations))
                 (setf last-change scan
                       scan (1+ scan))
                 (if (> (- scan last-change) +unified-diff-context-lines+)
                     (return)
                     (incf scan))))
    last-change))

(defun diff-hunk-range (operations first-change operation-count)
  (let* ((last-change (scan-diff-hunk-last-change operations
                                                  first-change
                                                  operation-count))
         (hunk-start (max 0 (- first-change +unified-diff-context-lines+)))
         (hunk-end (min operation-count
                        (+ last-change +unified-diff-context-lines+ 1))))
    (values hunk-start hunk-end)))

(defun write-unified-diff-hunks (stream operations)
  (let ((index 0)
        (operation-count (length operations)))
    (loop while (< index operation-count)
          do (setf index
                   (skip-equal-diff-operations operations index operation-count))
             (when (< index operation-count)
               (multiple-value-bind (hunk-start hunk-end)
                   (diff-hunk-range operations index operation-count)
                 (write-unified-diff-hunk stream
                                          (subseq operations hunk-start hunk-end))
                 (setf index hunk-end))))))

(defun render-unified-diff (original-content updated-content)
  (let* ((operations (annotate-diff-operations
                      (compute-line-diff-operations
                       (split-text-into-diff-lines original-content)
                       (split-text-into-diff-lines updated-content)))))
    (when (find-if #'changed-diff-operation-p operations)
      (with-output-to-string (stream)
        (format stream "--- current~%+++ updated~%")
        (write-unified-diff-hunks stream operations)))))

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

(defun edit-base-payload (plan &key edit-applied write-succeeded rolled-back recompiled)
  (let ((payload (list :operation (getf plan :command-name)
                       :symbol (getf plan :target-symbol)
                       :file (getf plan :source-file)
                       :preview (getf plan :preview-p)
                       :edit-applied edit-applied
                       :write-succeeded write-succeeded
                       :recompile-requested (getf plan :recompile-p)
                       :rollback-requested (getf plan :rollback-p)
                       :rolled-back rolled-back
                       :recompiled recompiled)))
    (when (getf plan :diff-text)
      (setf payload (append payload (list :diff (getf plan :diff-text)))))
    payload))

(defun make-edit-preview-result (plan)
  (make-command-result
   (getf plan :command-name)
   :ok
   :message (getf plan :preview-message)
   :result (edit-base-payload plan
                              :edit-applied nil
                              :write-succeeded nil
                               :rolled-back nil
                               :recompiled nil)))

(defun append-detail-message-field (payload message)
  (if message
      (append payload (list :detail-message message))
      payload))

(defun edit-recompiled-p (recompile-response)
  (and recompile-response
       (eq (getf recompile-response :status) :ok)))

(defun edit-recompile-success-payload (plan payload recompile-response)
  (append-detail-message-field
   (append payload
           (list :duration (getf recompile-response :duration)
                 :recompile-message
                 (format nil "Recompiled ~A" (getf plan :target-symbol))))
   (getf recompile-response :message)))

(defun make-edit-success-recompile-result (plan payload recompile-response)
  (let ((diagnostics (normalize-diagnostics (getf recompile-response :notes))))
    (make-command-result
     (getf plan :command-name)
     :ok
     :message (getf plan :edit-message)
     :result (edit-recompile-success-payload plan payload recompile-response)
     :diagnostics diagnostics)))

(defun make-edit-success-result (plan &optional recompile-response)
  (let ((payload (edit-base-payload plan
                                     :edit-applied t
                                     :write-succeeded t
                                     :rolled-back nil
                                     :recompiled (edit-recompiled-p recompile-response))))
    (if (null recompile-response)
        (make-command-result
         (getf plan :command-name)
         :ok
         :message (getf plan :edit-message)
         :result payload)
        (make-edit-success-recompile-result plan payload recompile-response))))

(defun make-edit-compile-failed-result (plan recompile-response rolled-back-p)
  (let* ((diagnostics (normalize-diagnostics (getf recompile-response :notes)))
         (payload (append (edit-base-payload plan
                                            :edit-applied (if rolled-back-p nil t)
                                            :write-succeeded t
                                            :rolled-back rolled-back-p
                                            :recompiled nil)
                          (list :duration (getf recompile-response :duration)))))
    (when (getf recompile-response :message)
      (setf payload
            (append payload
                    (list :detail-message (getf recompile-response :message)))))
    (make-command-result
     (getf plan :command-name)
     :compile-failed
     :message (if rolled-back-p
                  (format nil
                          "~A, but recompilation failed for ~A and changes were rolled back"
                          (getf plan :edit-message)
                          (getf plan :target-symbol))
                  (format nil
                          "~A, but recompilation failed for ~A"
                          (getf plan :edit-message)
                          (getf plan :target-symbol)))
     :result payload
     :diagnostics diagnostics)))

(defun edit-read-error-reason (message)
  (cond
    ((search "does not contain a top-level form" message :test #'char-equal)
     :replacement-form-missing)
    ((search "must contain exactly one top-level form" message :test #'char-equal)
     :replacement-form-multiple)
    ((search "Unable to read new form file" message :test #'char-equal)
     :replacement-form-unreadable)
    ((search "must preserve definition identity" message :test #'char-equal)
     :replacement-form-mismatch)
    (t
     :edit-input-invalid)))

(defun make-edit-read-error-result (command-name symbol-name target condition)
  (let ((payload (list :operation command-name
                       :symbol (or (and target (getf target :symbol))
                                   symbol-name))))
    (when (and target (getf target :file))
      (setf payload (append payload (list :file (getf target :file)))))
    (make-command-result
     command-name
     :read-error
     :reason (edit-read-error-reason (spectacl-error-message condition))
     :message (spectacl-error-message condition)
     :result payload)))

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

(defun edit-preview-output (result)
  (let* ((payload (getf result :result))
         (diff (getf payload :diff)))
    (if (and diff (plusp (length diff)))
        (format nil "~A~%~A"
                (getf result :message)
                diff)
        (getf result :message))))

(defun edit-recompile-success-lines (result payload)
  (remove nil
          (list (getf result :message)
                (getf payload :recompile-message)
                (compilation-note-summary (getf result :diagnostics)))))

(defun emit-edit-ok-text (result)
  (let ((payload (getf result :result)))
    (cond
      ((getf payload :preview)
       (emit-text (edit-preview-output result)))
      ((getf payload :recompile-requested)
       (emit-lines (edit-recompile-success-lines result payload)))
      (t
       (emit-text (getf result :message))))))

(defun emit-edit-text (result)
  (case (getf result :status)
    (:ok
     (emit-edit-ok-text result))
    (:compile-failed
     (signal-edit-compilation-failure result))
    ((:read-error :stale-source)
     (signal-runtime-error "~A" (getf result :message)))
    (t
     (emit-text (getf result :message)))))

(defun emit-result-message-text (result)
  (emit-text (getf result :message)))

(defun parse-source-definition-form (form-text source-file package-name)
  (handler-case
      (nth-value 1
                 (read-single-top-level-form-string-data form-text
                                                         source-file
                                                         :package-name package-name))
    (spectacl-error ()
      nil)))

(defun read-edit-input-form-data (options new-form-file package-name)
  (if (getf options :stdin-p)
      (read-single-top-level-form-stdin-data :package-name package-name)
      (read-single-top-level-form-file-data new-form-file
                                            :package-name package-name)))

(defun make-edit-plan-data (command-name options source-data edit-data)
  (destructuring-bind (source-file content updated-content target-start)
      source-data
    (destructuring-bind (target-symbol diff-text) edit-data
      (let ((edit-target (list :symbol target-symbol :file source-file)))
        (list :command-name command-name
              :target-symbol target-symbol
              :source-file source-file
              :original-content content
              :updated-content updated-content
              :target-start target-start
              :preview-p (getf options :preview-p)
              :recompile-p (getf options :recompile-p)
              :rollback-p (getf options :rollback-p)
              :diff-text diff-text
              :preview-message (edit-command-preview-message command-name edit-target)
              :edit-message (edit-command-success-message command-name edit-target))))))

(defun prepare-edit-plan (command-name options target new-form-file)
  (multiple-value-bind (source-file offset line column content start end form-text)
      (target-source-form-data target)
    (declare (ignore offset line column))
    (let* ((target-symbol (getf target :symbol))
           (package-name (target-symbol-package-name target-symbol))
           (source-form (parse-source-definition-form form-text source-file package-name))
           (newline-style (detect-newline-style content)))
      (multiple-value-bind (new-form-text new-form)
          (read-edit-input-form-data options new-form-file package-name)
        (validate-replacement-definition command-name target-symbol source-form new-form)
        (multiple-value-bind (updated-content target-start)
            (apply-source-edit-operation command-name
                                         content
                                         start
                                          end
                                          new-form-text
                                          newline-style)
          (let ((diff-text (and (getf options :diff-p)
                                (render-unified-diff content updated-content))))
            (make-edit-plan-data command-name
                                 options
                                 (list source-file content
                                       updated-content target-start)
                                 (list target-symbol diff-text))))))))

(defun restore-original-definition (context plan)
  "Slynk loads a form even when its compilation failed, so after rolling back
replace-symbol's file edit, recompile the original form to bring the image
back in line with the file. Inserted forms cannot be unloaded this way."
  (when (string= (getf plan :command-name) "replace-symbol")
    (recompile-response-for-source context
                                   (getf plan :original-content)
                                   (getf plan :target-start)
                                   (getf plan :source-file))))

(defun handle-edit-recompile-response (context plan recompile-response)
  (case (normalize-response-status recompile-response)
    (:ok
     (make-edit-success-result plan recompile-response))
    (:compile-failed
     (when (getf plan :rollback-p)
       (write-source-file-string (getf plan :source-file)
                                 (getf plan :original-content))
       (restore-original-definition context plan))
     (make-edit-compile-failed-result plan
                                      recompile-response
                                      (getf plan :rollback-p)))
    (t
     (signal-runtime-error "Unexpected recompile response: ~S"
                           recompile-response))))

(defun execute-edit-recompile-plan (context plan)
  (let ((recompile-response
          (recompile-response-for-source context
                                         (getf plan :updated-content)
                                         (getf plan :target-start)
                                         (getf plan :source-file))))
    (handle-edit-recompile-response context plan recompile-response)))

(defun execute-edit-plan (context plan)
  (if (getf plan :preview-p)
      (make-edit-preview-result plan)
      (progn
        (write-source-file-string (getf plan :source-file)
                                  (getf plan :updated-content))
        (if (getf plan :recompile-p)
            (execute-edit-recompile-plan context plan)
            (make-edit-success-result plan)))))

(defun emit-edit-read-error (context command-name symbol-name target condition)
  (emit-command-result
   context
   (make-edit-read-error-result command-name symbol-name target condition)
   #'emit-edit-text))

(defun apply-edit-command (context command-name)
  (multiple-value-bind (options symbol-name new-form-file)
      (parse-edit-command-arguments context command-name)
    (let ((target (execute-query-form context
                                      (make-source-location-target-form symbol-name
                                                                        (cli-context-package context)))))
      (if (eq (normalize-response-status target) :ok)
          (let ((plan (handler-case
                          (prepare-edit-plan command-name options target new-form-file)
                        (unconfirmed-definition (condition)
                          (return-from apply-edit-command
                            (emit-command-result
                             context
                             (stale-source-command-result command-name
                                                          symbol-name
                                                          condition)
                             #'emit-edit-text)))
                        (spectacl-error (condition)
                          (if (machine-readable-format-p context)
                              (return-from apply-edit-command
                                (emit-edit-read-error context
                                                      command-name
                                                      symbol-name
                                                      target
                                                      condition))
                              (error condition))))))
            (emit-command-result
             context
             (execute-edit-plan context plan)
             #'emit-edit-text))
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
