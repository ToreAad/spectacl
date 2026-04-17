(in-package #:spectacl)

(defparameter +structured-value-print-length+ 8)
(defparameter +structured-value-print-level+ 4)
(defparameter +find-variable-refs-usage+
  "spectacl find-variable-refs <symbol> [--mode refs|sets|binds|all]")

(defun emit-printed-object (object)
  (prin1 object)
  (terpri)
  (finish-output)
  0)

(defun emit-printed-objects (objects)
  (dolist (object objects)
    (prin1 object)
    (terpri))
  (finish-output)
  0)

(defun plist-remove-key (plist key)
  (loop for (name value) on plist by #'cddr
        unless (eq name key)
          append (list name value)))

(defun normalize-structured-record (record)
  (let ((raw-source (getf record :raw-source)))
    (if raw-source
        (let* ((clean-record (plist-remove-key record :raw-source))
               (location (definition-source-location-string raw-source)))
          (if location
              (append clean-record (list :source location))
              clean-record))
        record)))

(defun normalize-structured-records (records)
  (mapcar #'normalize-structured-record records))

(defun structured-runtime-helper-definitions ()
  `((runtime-function (package-name symbol-name)
      (let* ((package (find-package package-name))
             (symbol (and package (find-symbol symbol-name package))))
        (and symbol
             (fboundp symbol)
             (symbol-function symbol))))
    (call-runtime-function (package-name symbol-name &rest arguments)
      (let ((function (runtime-function package-name symbol-name)))
        (when function
          (apply function arguments))))
    (runtime-class (package-name symbol-name)
      (let* ((package (find-package package-name))
             (symbol (and package (find-symbol symbol-name package))))
        (and symbol
             (find-class symbol nil))))
    (runtime-typep (object package-name symbol-name)
      (let ((class (runtime-class package-name symbol-name)))
        (and class
             (typep object class))))
    (call-mop-function (symbol-name &rest arguments)
      (apply #'call-runtime-function "SB-MOP" symbol-name arguments))
    (bounded-value (value)
      (let ((*print-length* ,+structured-value-print-length+)
            (*print-level* ,+structured-value-print-level+)
            (*print-circle* nil))
        (handler-case
            (car (multiple-value-list
                  (read-from-string (prin1-to-string value))))
          (error ()
            (prin1-to-string value)))))))

(defun structured-symbol-core-helper-definitions ()
  '((symbol-visibility-keyword (symbol)
      (let ((package (symbol-package symbol)))
        (when package
          (multiple-value-bind (present status)
              (find-symbol (symbol-name symbol) package)
            (declare (ignore present))
            status))))
    (symbol-kinds (symbol)
      (let ((kinds '()))
        (when (ignore-errors (find-class symbol nil))
          (push :class kinds))
        (when (boundp symbol)
          (push (if (constantp symbol) :constant :variable) kinds))
        (cond
          ((special-operator-p symbol)
           (push :special-operator kinds))
          ((macro-function symbol)
           (push :macro kinds))
          ((fboundp symbol)
           (push (if (typep (symbol-function symbol) 'generic-function)
                     :generic-function
                     :function)
                 kinds)))
        (nreverse kinds)))
    (best-documentation (symbol)
      (or (ignore-errors (documentation symbol 'function))
          (ignore-errors (documentation symbol 'variable))
          (ignore-errors (documentation symbol 'type))))
    (normalize-definition-source (source)
      (when source
        (list
         :pathname (let ((pathname (ignore-errors
                                     (call-runtime-function
                                      "SB-INTROSPECT"
                                      "DEFINITION-SOURCE-PATHNAME"
                                      source))))
                     (and pathname (namestring pathname)))
         :character-offset (ignore-errors
                             (call-runtime-function
                              "SB-INTROSPECT"
                              "DEFINITION-SOURCE-CHARACTER-OFFSET"
                              source))
         :form-path (ignore-errors
                      (call-runtime-function
                       "SB-INTROSPECT"
                       "DEFINITION-SOURCE-FORM-PATH"
                       source)))))))

(defun structured-specializer-helper-definitions ()
  '((bare-symbol-name (thing)
      (etypecase thing
        (symbol (symbol-name thing))
        (string thing)))
    (class-name-string (class)
      (let ((name (ignore-errors
                    (call-mop-function "CLASS-NAME" class))))
        (typecase name
          (symbol (symbol-name name))
          (t (prin1-to-string name)))))
    (specializer-name (specializer)
      (cond
        ((typep specializer 'class)
         (class-name-string specializer))
        ((and (runtime-class "SB-MOP" "EQL-SPECIALIZER")
              (runtime-function "SB-MOP" "EQL-SPECIALIZER-OBJECT")
              (runtime-typep specializer
                             "SB-MOP"
                             "EQL-SPECIALIZER"))
         (format nil "(EQL ~A)"
                 (prin1-to-string
                  (bounded-value
                   (call-runtime-function
                    "SB-MOP"
                    "EQL-SPECIALIZER-OBJECT"
                    specializer)))))
        (t
         (prin1-to-string specializer))))))

(defun structured-record-core-helper-definitions ()
  '((symbol-info-record (symbol)
      (let ((record (list :symbol (canonical-symbol-name symbol)
                          :package (let ((package (symbol-package symbol)))
                                     (and package (package-name package)))
                          :visibility (symbol-visibility-keyword symbol)
                          :kinds (symbol-kinds symbol)
                          :boundp (if (boundp symbol) t nil)
                          :fboundp (if (fboundp symbol) t nil))))
        (when (boundp symbol)
          (setf record
                (append record
                        (list :value (bounded-value (symbol-value symbol))))))
        (when (fboundp symbol)
          (let ((arglist (ignore-errors
                           (call-remote "SLYNK-BACKEND"
                                        "ARGLIST"
                                        symbol))))
            (when (and arglist
                       (not (eq arglist :not-available)))
              (setf record
                    (append record
                            (list :arglist (prin1-to-string arglist)))))))
        (let ((documentation (best-documentation symbol)))
          (when documentation
            (setf record
                  (append record (list :documentation documentation)))))
        (let ((source (first (definition-locations symbol))))
          (when source
            (setf record
                  (append record (list :source source)))))
        record))
    (package-owned-symbols (package include-internal-p)
      (let ((symbols '()))
        (flet ((collect (symbol)
                 (when (eq (symbol-package symbol) package)
                   (push symbol symbols))))
          (if include-internal-p
              (do-symbols (symbol package)
                (collect symbol))
              (do-external-symbols (symbol package)
                (collect symbol))))
        (sort (remove-duplicates symbols :test #'eq)
              #'string<
              :key #'canonical-symbol-name)))))

(defun structured-member-record-helper-definitions ()
  '((method-record (generic-name method)
      (list :generic-function generic-name
            :qualifiers (mapcar #'bare-symbol-name
                                (or (call-mop-function "METHOD-QUALIFIERS"
                                                       method)
                                    '()))
            :specializers (mapcar #'specializer-name
                                  (or (call-mop-function "METHOD-SPECIALIZERS"
                                                         method)
                                      '()))
            :lambda-list (prin1-to-string
                          (or (call-mop-function "METHOD-LAMBDA-LIST"
                                                 method)
                              '()))
            :raw-source
            (normalize-definition-source
             (ignore-errors
               (call-runtime-function "SB-INTROSPECT"
                                      "FIND-DEFINITION-SOURCE"
                                      method)))))
    (slot-record (slot)
      (list :slot (symbol-name
                   (or (call-mop-function "SLOT-DEFINITION-NAME" slot)
                       (error "Missing slot definition name")))
            :initargs (mapcar #'prin1-to-string
                              (or (call-mop-function "SLOT-DEFINITION-INITARGS"
                                                     slot)
                                  '()))
            :readers (mapcar #'bare-symbol-name
                             (or (call-mop-function "SLOT-DEFINITION-READERS"
                                                    slot)
                                 '()))
            :writers (mapcar #'bare-symbol-name
                             (or (call-mop-function "SLOT-DEFINITION-WRITERS"
                                                    slot)
                                 '()))))))

(defun structured-parser-helper-definitions ()
  '((string-whitespace-p (character)
      (member character '(#\Space #\Tab #\Newline #\Return #\Page)))
    (parse-single-form-string (text)
      (multiple-value-bind (form position)
          (read-from-string text)
        (unless (loop for index from position below (length text)
                      always (string-whitespace-p (char text index)))
          (error "Unexpected trailing data in form input"))
        form))
    (xref-records (kind symbol)
      (let ((rows (call-remote "SLYNK"
                               "XREF"
                               kind
                               (canonical-symbol-name symbol))))
        (if (eq rows :not-implemented)
            :not-implemented
            (mapcar (lambda (row)
                      (list :kind (case kind
                                    (:references :reference)
                                    (:sets :set)
                                    (:binds :bind)
                                    (t kind))
                            :name (first row)
                            :source (second row)))
                    rows))))))

(defun structured-helper-definitions ()
  (append (structured-runtime-helper-definitions)
          (structured-symbol-core-helper-definitions)
          (structured-specializer-helper-definitions)
          (structured-record-core-helper-definitions)
          (structured-member-record-helper-definitions)
          (structured-parser-helper-definitions)))

(defun make-structured-query-form (body-form)
  (remote-helper-form
   `(labels ,(structured-helper-definitions)
      ,body-form)))

(defun parse-list-package-symbols-arguments (context)
  (let ((arguments (copy-list (cli-context-command-arguments context)))
        (all-p nil)
        (package-name nil))
    (loop while arguments
          for argument = (pop arguments)
          do (cond
               ((string= argument "--all")
                (when all-p
                  (signal-cli-error
                   "Duplicate option: --all~%Usage: spectacl list-package-symbols [--all] <package>"))
                (setf all-p t))
               ((and (> (length argument) 2)
                     (char= (char argument 0) #\-)
                     (char= (char argument 1) #\-))
                (signal-cli-error
                 "Unknown option: ~A~%Usage: spectacl list-package-symbols [--all] <package>"
                 argument))
               (package-name
                (signal-cli-error
                 "Usage: spectacl list-package-symbols [--all] <package>"))
               (t
                (setf package-name argument))))
    (unless package-name
      (signal-cli-error
       "Usage: spectacl list-package-symbols [--all] <package>"))
    (values all-p package-name)))

(defun parse-macroexpand-arguments (context)
  (let ((arguments (copy-list (cli-context-command-arguments context)))
        (all-p nil)
        (form-text nil))
    (loop while arguments
          for argument = (pop arguments)
          do (cond
               ((string= argument "--all")
                (when all-p
                  (signal-cli-error
                   "Duplicate option: --all~%Usage: spectacl macroexpand [--all] <form>"))
                (setf all-p t))
               ((and (> (length argument) 2)
                     (char= (char argument 0) #\-)
                     (char= (char argument 1) #\-))
                (signal-cli-error
                 "Unknown option: ~A~%Usage: spectacl macroexpand [--all] <form>"
                 argument))
               (form-text
                (signal-cli-error "Usage: spectacl macroexpand [--all] <form>"))
               (t
                (setf form-text argument))))
    (unless form-text
     (signal-cli-error "Usage: spectacl macroexpand [--all] <form>"))
    (values all-p form-text)))

(defun parse-find-variable-refs-mode (value)
  (case (intern (string-upcase value) "KEYWORD")
    (:REFS :refs)
    (:SETS :sets)
    (:BINDS :binds)
    (:ALL :all)
    (t
     (signal-cli-error "Invalid value for --mode~%Usage: ~A"
                       +find-variable-refs-usage+))))

(defun parse-find-variable-refs-arguments (context)
  (let ((arguments (copy-list (cli-context-command-arguments context)))
        (mode :all)
        (symbol-name nil))
    (loop while arguments
          for argument = (pop arguments)
          do (cond
               ((string= argument "--mode")
                 (unless arguments
                   (signal-cli-error
                    "Missing value for option: --mode~%Usage: ~A"
                    +find-variable-refs-usage+))
                 (setf mode (parse-find-variable-refs-mode (pop arguments))))
                ((and (> (length argument) 2)
                      (char= (char argument 0) #\-)
                      (char= (char argument 1) #\-))
                 (signal-cli-error
                  "Unknown option: ~A~%Usage: ~A"
                  argument
                  +find-variable-refs-usage+))
                (symbol-name
                 (signal-cli-error
                  "Usage: ~A"
                  +find-variable-refs-usage+))
                (t
                 (setf symbol-name argument))))
    (unless symbol-name
      (signal-cli-error "Usage: ~A" +find-variable-refs-usage+))
    (values symbol-name mode)))

(defun make-symbol-info-form (symbol-name default-package)
  (make-structured-query-form
   `(let ((resolved-symbol (resolve-symbol ,symbol-name ,default-package)))
      (if resolved-symbol
          (list :status :ok
                :record (symbol-info-record resolved-symbol))
          '(:status :symbol-not-found)))))

(defun make-list-package-symbols-form (package-name include-internal-p)
  (make-structured-query-form
   `(let ((package (resolve-package ,package-name)))
      (cond
        ((null package)
         '(:status :package-not-found))
        (t
         (list :status :ok
               :records (mapcar (lambda (symbol)
                                  (list :symbol (canonical-symbol-name symbol)
                                        :visibility (symbol-visibility-keyword symbol)
                                        :kinds (symbol-kinds symbol)))
                                (package-owned-symbols package
                                                       ,include-internal-p))))))))

(defun make-methods-form (symbol-name default-package)
  (make-structured-query-form
   `(let ((resolved-symbol (resolve-symbol ,symbol-name ,default-package)))
      (cond
        ((null resolved-symbol)
         '(:status :symbol-not-found))
        ((or (not (fboundp resolved-symbol))
             (not (typep (symbol-function resolved-symbol) 'generic-function)))
         '(:status :no-generic-function))
        (t
         (let ((generic-name (canonical-symbol-name resolved-symbol)))
           (list :status :ok
                 :records
                 (sort (mapcar (lambda (method)
                                 (method-record generic-name method))
                               (or (call-mop-function "GENERIC-FUNCTION-METHODS"
                                                      (symbol-function resolved-symbol))
                                   '()))
                       #'string<
                       :key (lambda (record)
                              (format nil "~{~A~^|~}:~{~A~^|~}"
                                      (getf record :specializers)
                                      (getf record :qualifiers)))))))))))

(defun make-class-info-form (symbol-name default-package)
  (make-structured-query-form
   `(let* ((resolved-symbol (resolve-symbol ,symbol-name ,default-package))
           (class (and resolved-symbol
                       (ignore-errors (find-class resolved-symbol nil)))))
      (cond
        ((null resolved-symbol)
         '(:status :symbol-not-found))
        ((null class)
         '(:status :no-class))
        (t
         (list :status :ok
               :records
               (cons (list :class (canonical-symbol-name resolved-symbol)
                           :superclasses (mapcar #'class-name-string
                                                 (or (call-mop-function "CLASS-DIRECT-SUPERCLASSES"
                                                                        class)
                                                     '()))
                           :documentation
                           (ignore-errors (documentation resolved-symbol 'type))
                           :raw-source
                           (normalize-definition-source
                            (ignore-errors
                              (call-runtime-function "SB-INTROSPECT"
                                                     "FIND-DEFINITION-SOURCE"
                                                     class))))
                     (mapcar #'slot-record
                             (or (call-mop-function "CLASS-DIRECT-SLOTS"
                                                    class)
                                 '())))))))))

(defun make-macroexpand-form (form-text all-p)
  (make-structured-query-form
   `(handler-case
        (let* ((form (parse-single-form-string ,form-text))
               (expanded (if ,all-p
                             (macroexpand form)
                             (macroexpand-1 form))))
          (list :status :ok
                :text (with-output-to-string (stream)
                        (let ((*print-pretty* t)
                              (*print-length* ,+structured-value-print-length+)
                              (*print-level* ,+structured-value-print-level+))
                          (pprint expanded stream)))))
      (error (condition)
        (list :status :read-error
              :message (princ-to-string condition))))))

(defun make-find-variable-refs-form (symbol-name default-package relations)
  (make-structured-query-form
   `(let ((resolved-symbol (resolve-symbol ,symbol-name ,default-package)))
      (cond
        ((null resolved-symbol)
         '(:status :symbol-not-found))
        (t
         (let ((records '())
               (unsupported-p nil))
           (dolist (relation ',relations)
             (let ((rows (xref-records relation resolved-symbol)))
               (if (eq rows :not-implemented)
                   (setf unsupported-p t)
                   (setf records (nconc records rows)))))
           (if unsupported-p
               '(:status :xref-not-implemented)
               (list :status :ok
                     :records
                     (sort (remove-duplicates records :test #'equal)
                           #'string<
                           :key (lambda (record)
                                  (format nil "~A|~A|~A"
                                          (symbol-name (getf record :kind))
                                          (getf record :name)
                                          (or (getf record :source) ""))))))))))))

(defun make-list-packages-form ()
  (make-structured-query-form
   `(list :status :ok
          :records (sort
                    (mapcar (lambda (package)
                              (list :package (package-name package)
                                    :nicknames
                                    (sort (copy-list (package-nicknames package))
                                          #'string<)))
                            (list-all-packages))
                    #'string<
                    :key (lambda (record) (getf record :package))))))

(defun make-loaded-systems-form ()
  (make-structured-query-form
   `(labels ((system-loaded-p (system)
               (if (ignore-errors
                     (call-runtime-function "ASDF"
                                            "COMPONENT-LOADED-P"
                                            system))
                   t
                   nil))
             (system-pathname (system)
               (let ((pathname (ignore-errors
                                 (call-runtime-function "ASDF"
                                                        "SYSTEM-SOURCE-FILE"
                                                        system))))
                 (and pathname (namestring pathname))))
             (system-record (system)
               (list :system (call-runtime-function "ASDF"
                                                    "COMPONENT-NAME"
                                                    system)
                     :loaded (system-loaded-p system)
                     :pathname (system-pathname system)))
             (sorted-system-records (records)
               (sort (remove-duplicates records
                                        :test #'string=
                                        :key (lambda (record) (getf record :system)))
                     #'string<
                     :key (lambda (record) (getf record :system)))))
      (let ((records '())
            (map-systems (runtime-function "ASDF" "MAP-SYSTEMS")))
        (if (null map-systems)
            '(:status :asdf-not-available)
            (progn
              (funcall map-systems
                       (lambda (system)
                         (push (system-record system) records)))
              (list :status :ok
                    :records (sorted-system-records records))))))))

(defun emit-structured-response-records (response)
  (emit-printed-objects
   (normalize-structured-records (getf response :records))))

(defun emit-structured-response-record (response)
  (emit-printed-object
   (normalize-structured-record (getf response :record))))

(defun variable-ref-relations (mode)
  (case mode
    (:refs '(:references))
    (:sets '(:sets))
    (:binds '(:binds))
    (t '(:references :sets :binds))))

(defun handle-symbol-info-command (context)
  (let* ((arguments (require-exact-command-arguments context 1
                                                     "symbol-info <symbol>"))
         (symbol-name (first arguments))
         (response (execute-query-form
                     context
                     (make-symbol-info-form symbol-name
                                            (cli-context-package context)))))
    (case (normalize-response-status response)
      (:ok
       (emit-structured-response-record response))
      (:symbol-not-found
       (emit-text "Symbol not found"))
      (t
        (signal-runtime-error "Unexpected symbol-info response: ~S" response)))))

(defun handle-list-package-symbols-command (context)
  (multiple-value-bind (all-p package-name)
      (parse-list-package-symbols-arguments context)
    (let ((response (execute-query-form
                     context
                     (make-list-package-symbols-form package-name all-p))))
      (case (normalize-response-status response)
        (:ok
         (emit-structured-response-records response))
        (:package-not-found
         (emit-text "Package not found"))
        (t
          (signal-runtime-error
          "Unexpected list-package-symbols response: ~S"
          response))))))

(defun handle-methods-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "methods <symbol>"))
         (symbol-name (first arguments))
         (response (execute-query-form
                     context
                     (make-methods-form symbol-name
                                        (cli-context-package context)))))
    (case (normalize-response-status response)
      (:ok
       (emit-structured-response-records response))
      (:symbol-not-found
       (emit-text "Symbol not found"))
      (:no-generic-function
       (emit-text (format nil "No generic function binding for ~A" symbol-name)))
      (t
       (signal-runtime-error "Unexpected methods response: ~S" response)))))

(defun handle-class-info-command (context)
  (let* ((arguments (require-exact-command-arguments context 1
                                                     "class-info <symbol>"))
         (symbol-name (first arguments))
         (response (execute-query-form
                     context
                     (make-class-info-form symbol-name
                                           (cli-context-package context)))))
    (case (normalize-response-status response)
      (:ok
       (emit-structured-response-records response))
      (:symbol-not-found
       (emit-text "Symbol not found"))
      (:no-class
       (emit-text (format nil "No class named ~A" symbol-name)))
      (t
       (signal-runtime-error "Unexpected class-info response: ~S" response)))))

(defun handle-macroexpand-command (context)
  (multiple-value-bind (all-p form-text)
      (parse-macroexpand-arguments context)
    (let ((response (execute-query-form
                     context
                     (make-macroexpand-form form-text all-p))))
      (case (normalize-response-status response)
        (:ok
         (emit-text (getf response :text)))
        (:read-error
         (signal-runtime-error "~A" (getf response :message)))
        (t
         (signal-runtime-error "Unexpected macroexpand response: ~S"
                               response))))))

(defun handle-find-variable-refs-command (context)
  (multiple-value-bind (symbol-name mode)
      (parse-find-variable-refs-arguments context)
    (let* ((relations (variable-ref-relations mode))
           (response (execute-query-form
                      context
                      (make-find-variable-refs-form symbol-name
                                                    (cli-context-package context)
                                                    relations))))
      (case (normalize-response-status response)
        (:ok
         (emit-structured-response-records response))
        (:symbol-not-found
         (emit-text "Symbol not found"))
        (:xref-not-implemented
         (signal-runtime-error
          "Variable xref support is not available in the connected image"))
        (t
         (signal-runtime-error
          "Unexpected find-variable-refs response: ~S"
          response))))))

(defun handle-list-packages-command (context)
  (let ((response (execute-query-form context (make-list-packages-form))))
    (case (normalize-response-status response)
      (:ok
       (emit-structured-response-records response))
      (t
        (signal-runtime-error "Unexpected list-packages response: ~S"
                              response)))))

(defun handle-loaded-systems-command (context)
  (let ((response (execute-query-form context (make-loaded-systems-form))))
    (case (normalize-response-status response)
      (:ok
       (emit-structured-response-records response))
      (:asdf-not-available
       (signal-runtime-error "ASDF is not available in the connected image"))
      (t
       (signal-runtime-error "Unexpected loaded-systems response: ~S"
                             response)))))

(register-command "symbol-info"
                  #'handle-symbol-info-command
                  :description "structured symbol/variable/function info")
(register-command "list-package-symbols"
                  #'handle-list-package-symbols-command
                  :description "discover exported symbols in a package")
(register-command "methods"
                  #'handle-methods-command
                  :description "methods of a generic function")
(register-command "class-info"
                  #'handle-class-info-command
                  :description "structured class and slot metadata")
(register-command "macroexpand"
                  #'handle-macroexpand-command
                  :description "inspect macro expansion")
(register-command "find-variable-refs"
                  #'handle-find-variable-refs-command
                  :description "read/write/bind references for globals")
(register-command "list-packages"
                  #'handle-list-packages-command
                  :description "discover package contexts in the image")
(register-command "loaded-systems"
                  #'handle-loaded-systems-command
                  :description "list ASDF systems present in the image")
