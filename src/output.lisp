(in-package #:spectacl)

(defparameter +machine-status-exit-codes+
  '((:ok . 0)
    (:not-found . 0)
    (:no-source . 0)
    (:stale-source . 1)
    (:no-debugger . 1)
    (:session-not-found . 1)
    (:frame-not-found . 1)
    (:unsupported . 1)
    (:read-error . 1)
    (:eval-error . 1)
    (:debugger . 1)
    (:refused . 1)
    (:compile-failed . 1)
    (:load-failed . 1)
    (:transport-failed . 1)))

(defparameter +json-boolean-keys+
  '("ok"
    "boundp"
    "fboundp"
    "loaded"
    "successp"
    "edit-applied"
    "preview"
    "write-succeeded"
    "recompile-requested"
    "rollback-requested"
    "rolled-back"
    "recompiled"
    "aborted"
    "truncated"))

(defparameter +json-array-keys+
  '("kinds"
    "locations"
    "references"
    "diagnostics"
    "frames"
    "locals"
    "catch-tags"
    "restarts"
    "qualifiers"
    "specializers"
    "commands"
    "initargs"
    "readers"
    "writers"
    "nicknames"
    "superclasses"
    "slots"
    "records"
    "form-path"
    "values"))

(defun emit-text (text)
  (when (plusp (length text))
    (write-string text)
    (unless (char= (char text (1- (length text))) #\Newline)
      (terpri)))
  (finish-output)
  0)

(defun text-line-starts (text)
  (cons 0 (loop for position = (position #\Newline text)
                  then (position #\Newline text :start (1+ position))
                while position
                when (< (1+ position) (length text))
                  collect (1+ position))))

(defun cut-lines (text max-lines)
  (let* ((starts (text-line-starts text))
         (line-count (length starts)))
    (if (<= line-count max-lines)
        (values text nil)
        (let* ((head-lines (ceiling max-lines 2))
               (tail-lines (floor max-lines 2))
               (head-end (nth head-lines starts))
               (tail-start (if (plusp tail-lines)
                               (nth (- line-count tail-lines) starts)
                               (length text))))
          (values (format nil "~A[... ~D lines cut; use --max-output all to see everything ...]~%~A"
                          (subseq text 0 head-end)
                          (- line-count head-lines tail-lines)
                          (subseq text tail-start))
                  t)))))

(defun cut-characters (text max-characters)
  (if (<= (length text) max-characters)
      (values text nil)
      (let* ((head (ceiling max-characters 2))
             (tail (floor max-characters 2)))
        (values (format nil "~A~%[... ~D characters cut; use --max-output all to see everything ...]~%~A"
                        (subseq text 0 head)
                        (- (length text) head tail)
                        (subseq text (- (length text) tail)))
                t))))

(defun cut-text (text max-lines)
  "Cut TEXT to MAX-LINES lines and 100 * MAX-LINES characters, keeping its
head and tail around a note. NIL MAX-LINES keeps everything. The second
value is true when something was cut."
  (if (or (null text) (null max-lines))
      (values text nil)
      (multiple-value-bind (by-lines lines-cut-p)
          (cut-lines text max-lines)
        (multiple-value-bind (by-characters characters-cut-p)
            (cut-characters by-lines (* max-lines +max-output-characters-per-line+))
          (values by-characters (or lines-cut-p characters-cut-p))))))

(defun context-cut-text (context text)
  (cut-text text (cli-context-max-output context)))

(defun emit-lines (lines)
  (dolist (line lines)
    (format t "~A~%" line))
  (finish-output)
  0)

(defun machine-readable-format-p (context)
  (not (eq (cli-context-format context) :text)))

(defun result-status-exit-code (status)
  (or (cdr (assoc status +machine-status-exit-codes+))
      1))

(defun keyword-name-string (value)
  (string-downcase (symbol-name value)))

(defun plist-like-p (value)
  (and (consp value)
       (evenp (length value))
       (loop for (key nil) on value by #'cddr
             always (or (keywordp key)
                        (and (symbolp key)
                             (null (symbol-package key)))
                        (stringp key)))))

(defun json-boolean-key-p (key-name)
  (member key-name +json-boolean-keys+ :test #'string=))

(defun json-array-key-p (key-name)
  (member key-name +json-array-keys+ :test #'string=))

(defun write-json-string (string stream)
  (write-char #\" stream)
  (loop for character across string
        do (case character
             (#\\
              (write-string "\\\\" stream))
             (#\"
              (write-string "\\\"" stream))
             (#\Backspace
              (write-string "\\b" stream))
             (#\Page
              (write-string "\\f" stream))
             (#\Newline
              (write-string "\\n" stream))
             (#\Return
              (write-string "\\r" stream))
             (#\Tab
              (write-string "\\t" stream))
             (t
              (if (< (char-code character) 32)
                  (format stream "\\u~4,'0X" (char-code character))
                  (write-char character stream)))))
  (write-char #\" stream))

(defun json-float-text (value)
  "VALUE, a finite float, as a JSON number: no exponent marker such as d0."
  (let ((*read-default-float-format* (type-of value)))
    (prin1-to-string value)))

(defun write-json-number (value stream)
  "Integers and finite floats are JSON numbers. A ratio, a complex number,
an infinity or a NaN has no JSON number, so its printed form is a string."
  (cond
    ((integerp value)
     (let ((*print-base* 10)
           (*print-radix* nil))
       (princ value stream)))
    ((and (floatp value)
          (not (sb-ext:float-infinity-p value))
          (not (sb-ext:float-nan-p value)))
     (write-string (json-float-text value) stream))
    (t
     (write-json-string (prin1-to-string value) stream))))

(defun write-json-list (items stream)
  (write-char #\[ stream)
  (loop for item in items
        for firstp = t then nil
        do (unless firstp
             (write-char #\, stream))
           (write-json-value item stream))
  (write-char #\] stream))

(defun plist-pairs (plist)
  (loop for (key value) on plist by #'cddr
        collect (cons key value)))

(defun write-json-object (plist stream)
  (write-char #\{ stream)
  (loop for (key . value) in (plist-pairs plist)
        for firstp = t then nil
        for key-name = (if (stringp key)
                           key
                           (keyword-name-string key))
        do (unless firstp
             (write-char #\, stream))
           (write-json-string key-name stream)
           (write-char #\: stream)
           (write-json-value value stream key-name))
  (write-char #\} stream))

(defun write-json-value (value stream &optional key-name)
  (cond
    ((stringp value)
     (write-json-string value stream))
    ((numberp value)
     (write-json-number value stream))
    ((eq value t)
     (write-string "true" stream))
    ((null value)
     (cond
       ((and key-name (json-boolean-key-p key-name))
        (write-string "false" stream))
       ((and key-name (json-array-key-p key-name))
        (write-string "[]" stream))
       (t
        (write-string "null" stream))))
    ((and key-name (json-array-key-p key-name) (listp value))
     (write-json-list value stream))
    ((keywordp value)
     (write-json-string (keyword-name-string value) stream))
    ((plist-like-p value)
     (write-json-object value stream))
    ((listp value)
     (write-json-list value stream))
    (t
     (write-json-string (prin1-to-string value) stream))))

(defun encode-json-string (value)
  (with-output-to-string (stream)
    (write-json-value value stream)))

(defun maybe-add-field (plist key value &key include-nil)
  (if (or include-nil value)
      (append plist (list key value))
      plist))

(defun make-command-result (command status &key reason message result diagnostics)
  (let ((envelope (list :ok (eq status :ok)
                        :command command
                        :status status)))
    (setf envelope (maybe-add-field envelope :reason reason))
    (setf envelope (maybe-add-field envelope :message message))
    (setf envelope (maybe-add-field envelope :result result))
    (setf envelope (maybe-add-field envelope :diagnostics diagnostics))
    envelope))

(defun emit-machine-result (context result)
  (note-usage-status (getf result :status))
  (case (cli-context-format context)
    (:lisp
     (prin1 result)
     (terpri)
     (finish-output))
    (:json
     (write-string (encode-json-string result))
     (terpri)
     (finish-output))
    (t
     (signal-runtime-error "Unsupported output format: ~A"
                           (cli-context-format context))))
  (result-status-exit-code (getf result :status)))

(defun emit-command-result (context result text-emitter)
  (note-usage-status (getf result :status))
  (if (machine-readable-format-p context)
      (emit-machine-result context result)
      (progn
        (funcall text-emitter result)
        (result-status-exit-code (getf result :status)))))

(defun emit-unsupported-command-result (context command-name)
  (emit-machine-result
   context
   (make-command-result
    command-name
    :unsupported
    :reason :command-not-covered
    :message (format nil
                     "Machine-readable output is not implemented for ~A"
                     command-name)
    :result (list :command command-name))))

(defun source-location-text (location)
  (and location
       (source-location-display-string location)))
