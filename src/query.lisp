(in-package #:spectacl)

(defparameter +list-symbols-supported-forms+
  '(defun defmacro defclass defvar defparameter defgeneric))

(defparameter +list-symbols-eof+ (gensym "LIST-SYMBOLS-EOF"))

(defun emit-text (text)
  (when (plusp (length text))
    (write-string text)
    (unless (char= (char text (1- (length text))) #\Newline)
      (terpri)))
  (finish-output)
  0)

(defun emit-lines (lines)
  (dolist (line lines)
    (format t "~A~%" line))
  (finish-output)
  0)

(defun parse-printed-object (printed)
  (handler-case
      (multiple-value-bind (object position)
          (read-from-string printed)
        (unless (loop for index from position below (length printed)
                      always (whitespace-character-p (char printed index)))
          (signal-runtime-error "Unexpected trailing data in remote response: ~A" printed))
        object)
    (error (condition)
      (signal-runtime-error "Unable to parse remote response: ~A~%Payload: ~A"
                            condition
                            printed))))

(defun execute-query-form (context form)
  (multiple-value-bind (output value)
      (eval-with-slynk (cli-context-host context)
                       (cli-context-port context)
                       form
                       :package-name (cli-context-package context))
    (unless (string= output "")
      (signal-runtime-error "Unexpected output from remote query: ~A" output))
    (parse-printed-object value)))

(defun normalize-response-status (response)
  (or (getf response :status)
      (signal-runtime-error "Malformed remote response: ~S" response)))

(defun sanitize-remote-form (form)
  (let ((source-package (find-package "SPECTACL"))
        (target-package (find-package "CL-USER"))
        (symbol-cache (make-hash-table :test #'eq)))
    (labels ((sanitize (node)
               (cond
                 ((consp node)
                  (cons (sanitize (car node))
                        (sanitize (cdr node))))
                 ((symbolp node)
                  (cond
                    ((or (keywordp node)
                         (null (symbol-package node))
                         (not (eq (symbol-package node) source-package)))
                     node)
                    (t
                     (or (gethash node symbol-cache)
                         (setf (gethash node symbol-cache)
                               (intern (symbol-name node) target-package))))))
                 (t
                   node))))
      (sanitize form))))

(defun remote-helper-remote-function-definition ()
  '(remote-function (package-name symbol-name)
    (let* ((package (find-package package-name))
           (symbol (and package (find-symbol symbol-name package))))
      (unless (and symbol (fboundp symbol))
        (error "Missing remote function ~A:~A" package-name symbol-name))
      (symbol-function symbol))))

(defun remote-helper-call-remote-definition ()
  '(call-remote (package-name symbol-name &rest arguments)
    (apply (remote-function package-name symbol-name) arguments)))

(defun remote-helper-resolve-package-definition ()
  '(resolve-package (package-name)
    (and package-name (find-package (string-upcase package-name)))))

(defun remote-helper-resolve-symbol-definition ()
  '(resolve-symbol (name default-package-name)
    (let ((double-colon (search "::" name))
          (single-colon (position #\: name)))
      (cond
        (double-colon
         (let ((package (resolve-package (subseq name 0 double-colon))))
           (and package
                (find-symbol (string-upcase (subseq name (+ double-colon 2)))
                             package))))
        (single-colon
         (let ((package (resolve-package (subseq name 0 single-colon))))
           (and package
                (find-symbol (string-upcase (subseq name (1+ single-colon)))
                             package))))
        (t
         (let ((package (resolve-package default-package-name)))
           (and package
                (find-symbol (string-upcase name) package))))))))

(defun remote-helper-canonical-symbol-name-definition ()
  '(canonical-symbol-name (symbol)
    (let ((package (symbol-package symbol)))
      (if (null package)
          (symbol-name symbol)
          (multiple-value-bind (present status)
              (find-symbol (symbol-name symbol) package)
            (declare (ignore present))
            (format nil "~A~A~A"
                    (package-name package)
                    (if (eq status :external) ":" "::")
                    (symbol-name symbol)))))))

(defun remote-helper-location-file-name-definition ()
  '(location-file-name (location)
    (let ((buffer (second location)))
      (cond
        ((and (consp buffer) (eq (first buffer) :file))
         (second buffer))
        ((and (consp buffer) (eq (first buffer) :buffer-and-file))
         (third buffer))
        (t
         nil)))))

(defun remote-helper-location-offset-definition ()
  '(location-offset (location)
    (let ((position (third location)))
      (cond
        ((and (consp position) (eq (first position) :position))
         (second position))
        ((listp position)
         (second (assoc :position position)))
        (t
         nil)))))

(defun remote-helper-location-to-string-definition ()
  '(location-to-string (location)
    (let ((file-name (and (consp location) (location-file-name location)))
          (offset (and (consp location) (location-offset location))))
      (when file-name
        (if offset
            (format nil "~A:~D" file-name offset)
            file-name)))))

(defun remote-helper-definition-locations-definition ()
  '(definition-locations (symbol)
    (let ((definitions (call-remote "SLYNK"
                                    "FIND-DEFINITIONS-FOR-EMACS"
                                    (canonical-symbol-name symbol))))
      (remove nil
              (mapcar (lambda (entry) (location-to-string (second entry)))
                      definitions)))))

(defun remote-helper-xref-references-definition ()
  '(xref-references (symbol)
    (let ((xrefs (call-remote "SLYNK"
                              "XREF"
                              :calls
                              (canonical-symbol-name symbol))))
      (if (eq xrefs :not-implemented)
          :not-implemented
          (mapcar (lambda (entry)
                    (cons (first entry)
                          (location-to-string (second entry))))
                  xrefs)))))

(defun remote-helper-definitions ()
  (list (remote-helper-remote-function-definition)
        (remote-helper-call-remote-definition)
        (remote-helper-resolve-package-definition)
        (remote-helper-resolve-symbol-definition)
        (remote-helper-canonical-symbol-name-definition)
        (remote-helper-location-file-name-definition)
        (remote-helper-location-offset-definition)
        (remote-helper-location-to-string-definition)
        (remote-helper-definition-locations-definition)
        (remote-helper-xref-references-definition)))

(defun remote-helper-form (body-form)
  (prin1-to-string
   (sanitize-remote-form
    `(labels ,(remote-helper-definitions)
       ,body-form))))

(defun make-symbol-query-form (symbol-name default-package body-form)
  (remote-helper-form
   `(let ((resolved-symbol (resolve-symbol ,symbol-name ,default-package)))
      ,body-form)))

(defun make-signature-form (symbol-name default-package)
  (make-symbol-query-form
   symbol-name
   default-package
   `(cond
      ((null resolved-symbol)
       '(:status :symbol-not-found))
      ((not (fboundp resolved-symbol))
       '(:status :no-function))
      (t
       (let ((arglist (ignore-errors
                        (call-remote "SLYNK-BACKEND" "ARGLIST" resolved-symbol))))
         (if (or (null arglist) (eq arglist :not-available))
             '(:status :no-function)
             (list :status :ok :signature (prin1-to-string arglist))))))))

(defun make-doc-form (symbol-name default-package)
  (make-symbol-query-form
   symbol-name
   default-package
   `(cond
      ((null resolved-symbol)
       '(:status :symbol-not-found))
      (t
       (let ((documentation (and (fboundp resolved-symbol)
                                 (documentation resolved-symbol 'function))))
         (if documentation
             (list :status :ok :documentation documentation)
             '(:status :no-documentation)))))))

(defun make-describe-form (symbol-name default-package)
  (make-symbol-query-form
   symbol-name
   default-package
   `(if resolved-symbol
        (list :status :ok
              :text (with-output-to-string (stream)
                      (describe resolved-symbol stream)))
        '(:status :symbol-not-found))))

(defun make-apropos-form (term)
  (remote-helper-form
   `(let ((matches '())
          (needle (string-upcase ,term)))
      (do-all-symbols (symbol)
        (let ((canonical-name (canonical-symbol-name symbol)))
          (when (search needle
                        (string-upcase canonical-name)
                        :test #'char=)
            (push canonical-name matches))))
      (list :status :ok
            :symbols (sort (remove-duplicates matches :test #'string=) #'string<)))))

(defun make-find-definition-form (symbol-name default-package)
  (make-symbol-query-form
   symbol-name
   default-package
   `(cond
      ((null resolved-symbol)
       '(:status :symbol-not-found))
      (t
       (list :status :ok :locations (definition-locations resolved-symbol))))))

(defun make-source-location-target-form (symbol-name default-package)
  (make-symbol-query-form
   symbol-name
   default-package
   `(cond
      ((null resolved-symbol)
       '(:status :symbol-not-found))
      (t
       (let ((location (first (definition-locations resolved-symbol))))
         (if location
             (list :status :ok
                   :symbol (canonical-symbol-name resolved-symbol)
                   :location location)
             '(:status :no-source-location)))))))

(defun make-find-refs-form (symbol-name default-package)
  (make-symbol-query-form
   symbol-name
   default-package
   `(cond
      ((null resolved-symbol)
       '(:status :symbol-not-found))
      (t
       (let ((references (xref-references resolved-symbol)))
         (if (eq references :not-implemented)
             '(:status :xref-not-implemented)
             (list :status :ok :references references)))))))

(defun sort-references (references)
  (sort (copy-list references)
        (lambda (left right)
          (let ((left-name (car left))
                (right-name (car right))
                (left-location (or (cdr left) ""))
                (right-location (or (cdr right) "")))
            (or (string< left-name right-name)
                (and (string= left-name right-name)
                     (string< left-location right-location)))))))

(defun render-reference (reference)
  (format nil "(~S . ~A)"
          (car reference)
          (if (cdr reference)
              (format nil "~S" (cdr reference))
              "NIL")))

(defun emit-definition-location (symbol-name locations)
  (let ((location (first locations)))
    (if location
        (emit-text location)
        (emit-text (format nil "No source location for ~A" symbol-name)))))

(defun render-reference-lines (references)
  (mapcar #'render-reference (sort-references references)))

(defun handle-signature-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "signature <symbol>"))
         (symbol-name (first arguments))
         (response (execute-query-form context
                                       (make-signature-form symbol-name
                                                            (cli-context-package context)))))
    (case (normalize-response-status response)
      (:ok
       (emit-text (getf response :signature)))
      (:symbol-not-found
       (emit-text "Symbol not found"))
      (:no-function
       (emit-text (format nil "No function binding for ~A" symbol-name)))
      (t
       (signal-runtime-error "Unexpected signature response: ~S" response)))))

(defun handle-doc-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "doc <symbol>"))
         (symbol-name (first arguments))
         (response (execute-query-form context
                                       (make-doc-form symbol-name
                                                      (cli-context-package context)))))
    (case (normalize-response-status response)
      (:ok
       (emit-text (getf response :documentation)))
      (:symbol-not-found
       (emit-text "Symbol not found"))
      (:no-documentation
       (emit-text (format nil "No function documentation for ~A" symbol-name)))
      (t
       (signal-runtime-error "Unexpected doc response: ~S" response)))))

(defun handle-describe-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "describe <symbol>"))
         (symbol-name (first arguments))
         (response (execute-query-form context
                                       (make-describe-form symbol-name
                                                           (cli-context-package context)))))
    (case (normalize-response-status response)
      (:ok
       (emit-text (getf response :text)))
      (:symbol-not-found
       (emit-text "Symbol not found"))
      (t
       (signal-runtime-error "Unexpected describe response: ~S" response)))))

(defun handle-apropos-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "apropos <term>"))
         (response (execute-query-form context
                                       (make-apropos-form (first arguments)))))
    (case (normalize-response-status response)
      (:ok
       (emit-lines (getf response :symbols)))
      (t
       (signal-runtime-error "Unexpected apropos response: ~S" response)))))

(defun handle-find-definition-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "find-definition <symbol>"))
         (symbol-name (first arguments))
         (response (execute-query-form context
                                       (make-find-definition-form symbol-name
                                                                  (cli-context-package context)))))
    (case (normalize-response-status response)
      (:ok
       (emit-definition-location symbol-name (getf response :locations)))
      (:symbol-not-found
       (emit-text "Symbol not found"))
      (t
        (signal-runtime-error "Unexpected find-definition response: ~S" response)))))

(defun handle-find-refs-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "find-refs <symbol>"))
         (symbol-name (first arguments))
         (response (execute-query-form context
                                       (make-find-refs-form symbol-name
                                                            (cli-context-package context)))))
    (case (normalize-response-status response)
      (:ok
       (emit-lines (render-reference-lines (getf response :references))))
      (:symbol-not-found
       (emit-text "Symbol not found"))
      (:xref-not-implemented
       (signal-runtime-error "Xref support is not available in the connected image"))
      (t
       (signal-runtime-error "Unexpected find-refs response: ~S" response)))))

(defun handle-eval-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "eval <form>"))
         (form (first arguments)))
    (multiple-value-bind (output value)
        (eval-with-slynk (cli-context-host context)
                         (cli-context-port context)
                         form
                         :package-name (cli-context-package context))
      (emit-text (concatenate 'string output value)))))

(defun top-level-definition-entry (form offset)
  (when (and (consp form) (symbolp (first form)))
    (let ((operator (first form))
          (name (second form)))
      (when (and (member operator +list-symbols-supported-forms+)
                 (symbolp name))
        (list (string-downcase (symbol-name operator))
              (string-downcase (symbol-name name))
              offset)))))

(defun push-top-level-definition-entry (form offset entries)
  (let ((entry (top-level-definition-entry form offset)))
    (if entry
        (cons entry entries)
        entries)))

(defun read-top-level-definition-form (content offset)
  (multiple-value-bind (form next-offset)
      (read-from-string content nil +list-symbols-eof+ :start offset)
    (values form next-offset (eq form +list-symbols-eof+))))

(defun collect-top-level-symbol-entries (content)
  (let ((offset 0)
        (entries '()))
    (loop
      (setf offset (skip-insignificant-content content offset))
      (when (>= offset (length content))
        (return (nreverse entries)))
      (multiple-value-bind (form next-offset eof-p)
          (read-top-level-definition-form content offset)
        (when eof-p
          (return (nreverse entries)))
        (setf entries (push-top-level-definition-entry form offset entries))
        (setf offset next-offset)))))

(defun collect-top-level-symbols (file-path)
  (handler-case
      (collect-top-level-symbol-entries (uiop:read-file-string file-path))
    (error (condition)
      (signal-runtime-error "Unable to read source file ~A: ~A" file-path condition))))

(defun handle-list-symbols-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "list-symbols <file>"))
         (entries (collect-top-level-symbols (first arguments))))
    (emit-lines
     (mapcar (lambda (entry)
               (destructuring-bind (kind name offset) entry
                 (format nil "~A ~A ~D" kind name offset)))
             entries))))

(register-command "signature" #'handle-signature-command :description "argument list")
(register-command "doc" #'handle-doc-command :description "docstring")
(register-command "describe" #'handle-describe-command :description "full describe (good for classes/generics)")
(register-command "apropos" #'handle-apropos-command :description "search symbols by substring")
(register-command "find-definition" #'handle-find-definition-command :description "source file and offset")
(register-command "find-refs" #'handle-find-refs-command :description "all call sites")
(register-command "eval" #'handle-eval-command :description "evaluate an arbitrary form")
(register-command "list-symbols" #'handle-list-symbols-command :description "all top-level definitions in a file")
