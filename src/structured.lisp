(in-package #:spectacl)

(defparameter +structured-value-print-length+ 8)
(defparameter +structured-value-print-level+ 4)
(defparameter +find-variable-refs-usage+
  "spectacl find-variable-refs <symbol> [--mode refs|sets|binds|all]")

(defun plist-remove-key (plist key)
  (loop for (name value) on plist by #'cddr
        unless (eq name key)
          append (list name value)))

(defun normalize-structured-record (record)
  (let ((normalized record))
    (when (getf normalized :raw-source)
      (let ((source (normalize-definition-source-location
                     (getf normalized :raw-source))))
        (setf normalized (plist-remove-key normalized :raw-source))
        (when source
          (setf normalized (append normalized (list :source source))))))
    (when (getf normalized :source)
      (setf normalized
            (append (plist-remove-key normalized :source)
                    (list :source
                          (normalize-source-location
                           (getf normalized :source))))))
    normalized))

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
    (mop-functions-available-p (&rest symbol-names)
      (every (lambda (symbol-name)
               (if (runtime-function "SB-MOP" symbol-name) t nil))
             symbol-names))
    (bounded-value (value)
      ;; The value as text. It is never read back, here or in the CLI: a
      ;; printed object need not be readable, and reading can run code.
      (let ((*print-length* ,+structured-value-print-length+)
            (*print-level* ,+structured-value-print-level+)
            (*print-circle* nil)
            (*print-readably* nil)
            (*print-pretty* nil))
        (handler-case (prin1-to-string value)
          (error ()
            "#<error printing value>"))))))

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
      ;; Writers can be (SETF NAME) function names.
      (typecase thing
        (symbol (symbol-name thing))
        (string thing)
        (cons (format nil "(~{~A~^ ~})" (mapcar #'bare-symbol-name thing)))
        (t (princ-to-string thing))))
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
              (runtime-typep specializer "SB-MOP" "EQL-SPECIALIZER"))
         (format nil "(EQL ~A)"
                 (bounded-value
                  (call-runtime-function
                   "SB-MOP"
                   "EQL-SPECIALIZER-OBJECT"
                   specializer))))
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

(defun structured-method-record-helper-definitions ()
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
                                      method)))))))

(defun structured-slot-record-helper-definitions ()
  '((slot-record (slot)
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

(defun structured-class-record-helper-definitions ()
  '((class-record (class)
      (let ((name (ignore-errors
                    (call-mop-function "CLASS-NAME" class))))
        (list :class (typecase name
                       (symbol (canonical-symbol-name name))
                       (t (prin1-to-string name)))
              :raw-source (normalize-definition-source
                           (ignore-errors
                             (call-runtime-function "SB-INTROSPECT"
                                                    "FIND-DEFINITION-SOURCE"
                                                    class))))))))

(defun structured-runtime-slot-value-helper-definitions ()
  '((runtime-slot-value-record (object slot)
      (let* ((slot-name (or (call-mop-function "SLOT-DEFINITION-NAME" slot)
                            (error "Missing slot definition name")))
             (boundp (ignore-errors (slot-boundp object slot-name)))
             (record (list :slot (symbol-name slot-name)
                           :boundp (if boundp t nil))))
        (when boundp
          (setf record
                (append record
                        (list :value (bounded-value
                                      (ignore-errors
                                        (slot-value object slot-name)))))))
        record))
    (runtime-slot-value-records (object)
      (sort (mapcar (lambda (slot)
                 (runtime-slot-value-record object slot))
                    (or (call-mop-function "CLASS-SLOTS" (class-of object))
                        '()))
            #'string<
            :key (lambda (record) (getf record :slot))))))

(defun structured-subclass-record-helper-definitions ()
  '((subclass-records (class)
      (sort (mapcar #'class-record
                    (or (call-mop-function "CLASS-DIRECT-SUBCLASSES" class)
                        '()))
            #'string<
            :key (lambda (record) (getf record :class))))))

(defun structured-member-record-helper-definitions ()
  (append (structured-method-record-helper-definitions)
          (structured-slot-record-helper-definitions)
          (structured-class-record-helper-definitions)
          (structured-runtime-slot-value-helper-definitions)
          (structured-subclass-record-helper-definitions)))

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
                            :source (location-source (second row))))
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
                (signal-cli-error "Usage: ~A" +find-variable-refs-usage+))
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
               :records (mapcar
                         (lambda (symbol)
                           (list :symbol (canonical-symbol-name symbol)
                                 :visibility (symbol-visibility-keyword symbol)
                                 :kinds (symbol-kinds symbol)))
                         (package-owned-symbols package ,include-internal-p))))))))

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
                 (sort (mapcar
                        (lambda (method)
                          (method-record generic-name method))
                        (or (call-mop-function
                             "GENERIC-FUNCTION-METHODS"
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
               (cons (list
                      :class (canonical-symbol-name resolved-symbol)
                      :superclasses (mapcar #'class-name-string
                                            (or (call-mop-function
                                                 "CLASS-DIRECT-SUPERCLASSES"
                                                 class)
                                                '()))
                      :documentation (ignore-errors
                                       (documentation resolved-symbol 'type))
                      :raw-source (normalize-definition-source
                                   (ignore-errors
                                     (call-runtime-function
                                      "SB-INTROSPECT"
                                      "FIND-DEFINITION-SOURCE"
                                      class))))
                      (mapcar #'slot-record
                              (or (call-mop-function "CLASS-DIRECT-SLOTS" class)
                                  '())))))))))

(defun make-class-of-form (form-text)
  (make-structured-query-form
   `(handler-case
        (cond
          ((not (mop-functions-available-p "CLASS-NAME"))
           '(:status :mop-not-available))
          (t
           (let* ((form (parse-single-form-string ,form-text))
                  (object (eval form)))
             (list :status :ok
                   :record (class-record (class-of object))))))
      (error (condition)
        (list :status :read-error
              :message (princ-to-string condition))))))

(defun make-slots-form (form-text)
  (make-structured-query-form
   `(handler-case
        (cond
          ((not (mop-functions-available-p
                 "CLASS-NAME"
                 "CLASS-SLOTS"
                 "SLOT-DEFINITION-NAME"))
           '(:status :mop-not-available))
          (t
           (let* ((form (parse-single-form-string ,form-text))
                  (object (eval form))
                  (class (class-of object)))
             (list :status :ok
                   :class (class-record class)
                   :records (runtime-slot-value-records object)))))
      (error (condition)
        (list :status :read-error
              :message (princ-to-string condition))))))

(defun make-subclasses-form (symbol-name default-package)
  (make-structured-query-form
   `(cond
      ((not (mop-functions-available-p
             "CLASS-NAME"
             "CLASS-DIRECT-SUBCLASSES"))
       '(:status :mop-not-available))
      (t
       (let* ((resolved-symbol (resolve-symbol ,symbol-name ,default-package))
              (class (and resolved-symbol
                          (ignore-errors (find-class resolved-symbol nil)))))
         (cond
           ((null resolved-symbol)
            '(:status :symbol-not-found))
           ((null class)
            '(:status :no-class))
           (t
            (list :status :ok
                  :records (subclass-records class)))))))))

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
               ;; Sorted locally, after source locations are normalized.
               (list :status :ok
                     :records (remove-duplicates records :test #'equal)))))))))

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
                                        :key (lambda (record)
                                               (getf record :system)))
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

(defun make-ping-form ()
  (make-structured-query-form
   `(list :status :ok
          :record (list :implementation (lisp-implementation-type)
                        :version (lisp-implementation-version)))))

(defun make-image-info-form ()
  (make-structured-query-form
   `(list :status :ok
          :record (list :implementation (lisp-implementation-type)
                        :version (lisp-implementation-version)
                        :machine-instance (machine-instance)
                        :machine-type (machine-type)
                        :cwd (namestring *default-pathname-defaults*)))))

(defparameter +capability-requirements+
  '(("system-discovery"
     ("loaded-systems" "system-files")
     (("ASDF" "MAP-SYSTEMS")
      ("ASDF" "SYSTEM-SOURCE-FILE")
      ("ASDF" "FIND-SYSTEM")
      ("ASDF" "COMPONENT-CHILDREN")
      ("ASDF" "COMPONENT-PATHNAME"))
     :asdf-not-available
     "ASDF runtime support is not available.")
    ("source-locations"
     ("find-definition" "symbol-info" "find-source")
     (("SLYNK" "FIND-DEFINITIONS-FOR-EMACS"))
     :definition-locations-not-available
     "Definition lookup support is not available.")
    ("class-introspection"
     ("methods" "class-info" "class-of" "slots" "subclasses")
     (("SB-MOP" "CLASS-NAME")
      ("SB-MOP" "CLASS-SLOTS")
      ("SB-MOP" "CLASS-DIRECT-SLOTS")
      ("SB-MOP" "CLASS-DIRECT-SUBCLASSES")
      ("SB-MOP" "CLASS-DIRECT-SUPERCLASSES")
      ("SB-MOP" "GENERIC-FUNCTION-METHODS")
      ("SB-MOP" "METHOD-QUALIFIERS")
      ("SB-MOP" "METHOD-SPECIALIZERS")
      ("SB-MOP" "METHOD-LAMBDA-LIST")
      ("SB-MOP" "SLOT-DEFINITION-NAME"))
     :mop-not-available
     "Metaobject protocol support is not available.")
    ("variable-xref"
     ("find-variable-refs")
     (("SLYNK" "XREF"))
     :xref-not-available
     "Variable xref support is not available.")
    ("debugger"
     ("debugger-attach"
      "backtrace"
      "frame-locals"
      "frame-source"
      "restarts"
      "condition-info")
     (("SLYNK" "DEBUGGER-INFO-FOR-EMACS")
      ("SLYNK" "BACKTRACE")
      ("SLYNK" "FRAME-LOCALS-AND-CATCH-TAGS")
      ("SLYNK" "FRAME-SOURCE-LOCATION"))
     :debugger-not-available
     "Debugger support is not available.")))

(defun static-capability-record-forms ()
  '((capability-record "identity"
                       :available
                       :image
                       '("ping" "image-info"))))

(defun requirement-capability-record-form (requirement)
  (destructuring-bind (capability commands requirements reason message)
      requirement
    `(requirement-capability-record ,capability
                                    ',commands
                                    ',requirements
                                    ,reason
                                    ,message)))

(defun capability-record-forms ()
  (append (static-capability-record-forms)
          (mapcar #'requirement-capability-record-form
                  +capability-requirements+)))

(defun make-capabilities-form ()
  (make-structured-query-form
   `(labels ((capability-record (capability status scope commands
                                &optional reason message)
               (let ((record (list :capability capability
                                   :status status
                                   :scope scope
                                   :commands commands)))
                 (when reason
                   (setf record (append record (list :reason reason))))
                 (when message
                   (setf record (append record (list :message message))))
                 record))
             (function-available-p (package-name symbol-name)
               (if (runtime-function package-name symbol-name) t nil))
             (missing-function-names (requirements)
               (remove nil
                       (mapcar (lambda (requirement)
                                 (destructuring-bind (package-name symbol-name)
                                     requirement
                                   (unless (function-available-p
                                            package-name
                                            symbol-name)
                                     (format nil "~A:~A"
                                             package-name
                                             symbol-name))))
                               requirements)))
             (requirement-capability-record
                 (capability commands requirements unavailable-reason
                  unavailable-message)
               (let ((missing (missing-function-names requirements)))
                 (if missing
                     (capability-record capability
                                        :unavailable
                                        :image
                                        commands
                                        unavailable-reason
                                        (format nil "~A Missing: ~{~A~^, ~}"
                                                unavailable-message
                                                missing))
                      (capability-record capability
                                         :available
                                         :image
                                         commands)))))
       (list :status :ok
             :records
             (list ,@(capability-record-forms))))))

(defun system-files-helper-definitions ()
  '((pathname-file-text (pathname)
      (and pathname
           (or (pathname-name pathname)
               (pathname-type pathname))
           (namestring pathname)))
    (component-file-text (component)
      (pathname-file-text
       (ignore-errors
         (call-runtime-function "ASDF" "COMPONENT-PATHNAME" component))))
    (component-children (component)
      (or (ignore-errors
            (call-runtime-function "ASDF" "COMPONENT-CHILDREN" component))
          '()))
    (collect-component-files (component seen-components files)
      (if (gethash component seen-components)
          files
          (progn
            (setf (gethash component seen-components) t)
            (let ((file-name (component-file-text component)))
              (when file-name
                (push file-name files)))
            (dolist (child (component-children component))
              (setf files
                    (collect-component-files child seen-components files)))
            files)))))

(defun system-file-records-form ()
  ;; The system's own component pathname is its directory, so add its
  ;; definition file (.asd) explicitly: agents editing a system need it.
  '(let* ((seen-components (make-hash-table :test #'eq))
          (file-names (collect-component-files system seen-components '()))
          (source-file (pathname-file-text
                        (ignore-errors
                          (call-runtime-function "ASDF" "SYSTEM-SOURCE-FILE" system)))))
    (when source-file
      (push source-file file-names))
    (mapcar (lambda (file-name)
              (list :file file-name))
            (sort (remove-duplicates file-names :test #'string=)
                  #'string<))))

(defun system-files-response-form (system-name)
  `(let ((find-system (runtime-function "ASDF" "FIND-SYSTEM")))
     (cond
       ((null find-system)
        '(:status :asdf-not-available))
       (t
        (let ((system (ignore-errors (funcall find-system ,system-name nil))))
          (if system
              (list :status :ok :records ,(system-file-records-form))
              '(:status :system-not-found)))))))

(defun make-system-files-form (system-name)
  (make-structured-query-form
   `(labels ,(system-files-helper-definitions)
      ,(system-files-response-form system-name))))

(defun variable-ref-relations (mode)
  (case mode
    (:refs '(:references))
    (:sets '(:sets))
    (:binds '(:binds))
    (t '(:references :sets :binds))))

(defun keyword-list-text (values)
  (if values
      (format nil "~{~A~^, ~}" (mapcar #'keyword-name-string values))
      ""))

(defun string-list-text (values)
  (if values
      (format nil "~{~A~^, ~}" values)
      ""))

(defun boolean-text (value)
  (if value "true" "false"))

(defun format-source-fragment (source)
  (let ((text (source-location-text source)))
    (and text (format nil "source: ~A" text))))

(defun make-joined-line (&rest parts)
  (format nil "~{~A~^ | ~}" (remove nil parts)))

(defun context-discovery-record (context)
  (list :host (cli-context-host context)
        :port (cli-context-port context)
        :timeout-ms (cli-context-timeout-ms context)
        :package-context (cli-context-package context)))

(defun merge-context-discovery-record (context record)
  (append (context-discovery-record context) record))

(defun make-local-capability-records ()
  (list (list :capability "file-discovery"
              :status :available
              :scope :local
              :commands '("file-definitions"))))

(defun collect-file-definition-records (file-path)
  (multiple-value-bind (entries resolved-path)
      (collect-top-level-definition-records-from-file
       file-path
       :supported-operators +discovery-top-level-definition-operators+
        :resolve-path-p t)
    (values
     (mapcar (lambda (entry)
               (file-definition-entry-record entry resolved-path))
             entries)
     resolved-path)))

(defun file-definition-entry-record (entry resolved-path)
  (let ((source (make-source-location :file resolved-path
                                      :offset (1+ (getf entry :offset)))))
    (list :kind (getf entry :kind)
          :name (getf entry :name)
          :source (normalize-source-location source))))

(defun capability-status-text (status)
  (keyword-name-string status))

(defun ping-command-result (context response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "ping"
      :ok
      :result (merge-context-discovery-record context
                                              (getf response :record))))
    (t
     (signal-runtime-error "Unexpected ping response: ~S" response))))

(defun emit-ping-text (result)
  (let ((payload (getf result :result)))
    (emit-lines
     (list (make-joined-line
            (format nil "Pong from ~A:~D"
                    (getf payload :host)
                    (getf payload :port))
            (format nil "package: ~A" (getf payload :package-context))
            (format nil "implementation: ~A ~A"
                    (getf payload :implementation)
                    (getf payload :version)))))))

(defun image-info-command-result (context response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "image-info"
      :ok
      :result (merge-context-discovery-record context
                                              (getf response :record))))
    (t
     (signal-runtime-error "Unexpected image-info response: ~S" response))))

(defun emit-image-info-text (result)
  (let ((payload (getf result :result)))
    (emit-lines
     (remove nil
             (list (format nil "Host: ~A" (getf payload :host))
                   (format nil "Port: ~D" (getf payload :port))
                   (format nil "Package context: ~A"
                           (getf payload :package-context))
                   (format nil "Implementation: ~A ~A"
                           (getf payload :implementation)
                           (getf payload :version))
                   (when (getf payload :machine-instance)
                     (format nil "Machine instance: ~A"
                             (getf payload :machine-instance)))
                   (when (getf payload :machine-type)
                     (format nil "Machine type: ~A"
                             (getf payload :machine-type)))
                   (when (getf payload :cwd)
                     (format nil "Current directory: ~A"
                             (getf payload :cwd))))))))

(defun capabilities-command-result (context response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "capabilities"
      :ok
      :result (list :transport (context-discovery-record context)
                    :records (append (make-local-capability-records)
                                     (getf response :records)))))
    (t
     (signal-runtime-error "Unexpected capabilities response: ~S" response))))

(defun capability-transport-line (transport)
  (make-joined-line
   (format nil "Transport ~A:~D"
           (getf transport :host)
           (getf transport :port))
   (format nil "package: ~A" (getf transport :package-context))
   (when (getf transport :timeout-ms)
     (format nil "timeout-ms: ~A" (getf transport :timeout-ms)))))

(defun capability-record-line (record)
  (make-joined-line
   (format nil "~A" (getf record :capability))
   (format nil "[~A]" (keyword-name-string (getf record :scope)))
   (capability-status-text (getf record :status))
   (format nil "commands: ~A" (string-list-text (getf record :commands)))
   (when (getf record :reason)
     (format nil "reason: ~A" (keyword-name-string (getf record :reason))))
   (getf record :message)))

(defun emit-capabilities-text (result)
  (let* ((payload (getf result :result))
         (transport (getf payload :transport))
         (records (getf payload :records)))
    (emit-lines
     (cons (capability-transport-line transport)
           (mapcar #'capability-record-line records)))))

(defun file-definitions-command-result (file-path)
  (let ((resolved (probe-file file-path)))
    (cond
      ((null resolved)
       (make-command-result
        "file-definitions"
        :not-found
        :reason :file-not-found
        :message "Source file not found"
        :result (list :file file-path)))
      (t
       (handler-case
           (multiple-value-bind (records resolved-path)
               (collect-file-definition-records file-path)
             (make-command-result
              "file-definitions"
              :ok
              :result (list :file resolved-path
                            :records records)))
         (spectacl-error (condition)
           (make-command-result
            "file-definitions"
            :read-error
             :message (spectacl-error-message condition)
             :result (list :file file-path))))))))

(defun file-definition-record-line (record)
  (make-joined-line
   (getf record :kind)
   (getf record :name)
   (format-source-fragment (getf record :source))))

(defun emit-file-definitions-text (result)
  (case (getf result :status)
    (:ok
     (emit-lines
      (mapcar #'file-definition-record-line
              (getf (getf result :result) :records))))
    (:not-found
     (emit-text (getf result :message)))
    (:read-error
     (signal-runtime-error "~A" (getf result :message)))
    (t
     (emit-text (getf result :message)))))

(defun system-files-command-result (system-name response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "system-files"
      :ok
      :result (list :system system-name
                    :records (getf response :records))))
    (:asdf-not-available
     (make-command-result
      "system-files"
      :unsupported
      :reason :asdf-not-available
      :message "ASDF is not available in the connected image"
      :result (list :system system-name)))
    (:system-not-found
     (make-command-result
      "system-files"
      :not-found
      :reason :system-not-found
      :message "ASDF system not found"
      :result (list :system system-name)))
    (t
     (signal-runtime-error "Unexpected system-files response: ~S" response))))

(defun emit-system-files-text (result)
  (case (getf result :status)
    (:ok
     (emit-lines
      (mapcar (lambda (record) (getf record :file))
              (getf (getf result :result) :records))))
    (:unsupported
     (signal-runtime-error "~A" (getf result :message)))
    (t
     (emit-text (getf result :message)))))

(defun symbol-info-record-with-confirmed-source (record)
  (let ((source (getf record :source)))
    (if (and source (getf record :symbol))
        (append (plist-remove-key record :source)
                (list :source (confirmed-source-location
                               source
                               (canonical-symbol-name-part
                                (getf record :symbol)))))
        record)))

(defun symbol-info-command-result (symbol-name response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "symbol-info"
      :ok
      :result (normalize-structured-record
               (symbol-info-record-with-confirmed-source
                (getf response :record)))))
    (:symbol-not-found
     (make-command-result
      "symbol-info"
      :not-found
      :reason :symbol-not-found
      :message "Symbol not found"
      :result (list :symbol symbol-name)))
    (t
     (signal-runtime-error "Unexpected symbol-info response: ~S" response))))

(defun symbol-info-lines (record)
  (remove nil
          (list
           (format nil "Symbol: ~A" (getf record :symbol))
           (format nil "Package: ~A" (getf record :package))
           (format nil "Visibility: ~A"
                   (keyword-name-string (getf record :visibility)))
           (format nil "Kinds: ~A" (keyword-list-text (getf record :kinds)))
           (format nil "Boundp: ~A" (boolean-text (getf record :boundp)))
           (format nil "Fboundp: ~A" (boolean-text (getf record :fboundp)))
           (when (getf record :value)
             (format nil "Value: ~A" (getf record :value)))
           (when (getf record :arglist)
             (format nil "Arglist: ~A" (getf record :arglist)))
           (when (getf record :documentation)
             (format nil "Documentation: ~A" (getf record :documentation)))
           (when (getf record :source)
             (format nil "Source: ~A"
                     (source-location-text (getf record :source)))))))

(defun emit-symbol-info-text (result)
  (case (getf result :status)
    (:ok
     (let ((record (getf result :result)))
       (emit-lines (symbol-info-lines record))))
    (t
     (emit-text (getf result :message)))))

(defun list-package-symbols-command-result (package-name all-p response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "list-package-symbols"
      :ok
      :result (list :package package-name
                    :all-p all-p
                    :records (normalize-structured-records
                              (getf response :records)))))
    (:package-not-found
     (make-command-result
      "list-package-symbols"
      :not-found
      :reason :package-not-found
      :message "Package not found"
      :result (list :package package-name
                    :all-p all-p)))
    (t
     (signal-runtime-error
      "Unexpected list-package-symbols response: ~S"
       response))))

(defun package-symbol-line (record)
  (format nil "~A [~A] ~A"
          (getf record :symbol)
          (keyword-name-string (getf record :visibility))
          (keyword-list-text (getf record :kinds))))

(defun emit-list-package-symbols-text (result)
  (case (getf result :status)
    (:ok
     (emit-lines
      (mapcar #'package-symbol-line
              (getf (getf result :result) :records))))
    (t
     (emit-text (getf result :message)))))

(defun methods-command-result (symbol-name response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "methods"
      :ok
      :result (list :symbol symbol-name
                    :records (normalize-structured-records
                              (getf response :records)))))
    (:symbol-not-found
     (make-command-result
      "methods"
      :not-found
      :reason :symbol-not-found
      :message "Symbol not found"
      :result (list :symbol symbol-name)))
    (:no-generic-function
     (make-command-result
      "methods"
      :not-found
      :reason :no-generic-function
      :message (format nil "No generic function binding for ~A" symbol-name)
      :result (list :symbol symbol-name)))
    (t
     (signal-runtime-error "Unexpected methods response: ~S" response))))

(defun method-record-line (record)
  (make-joined-line
   (getf record :generic-function)
   (getf record :lambda-list)
   (when (getf record :specializers)
     (format nil "specializers: ~A"
             (string-list-text (getf record :specializers))))
   (when (getf record :qualifiers)
     (format nil "qualifiers: ~A"
             (string-list-text (getf record :qualifiers))))
   (format-source-fragment (getf record :source))))

(defun emit-methods-text (result)
  (case (getf result :status)
    (:ok
     (emit-lines
      (mapcar #'method-record-line
              (getf (getf result :result) :records))))
    (t
     (emit-text (getf result :message)))))

(defun class-info-command-result (symbol-name response)
  (case (normalize-response-status response)
    (:ok
     (let* ((records (normalize-structured-records (getf response :records)))
            (class-record (first records))
            (slots (rest records)))
       (make-command-result
        "class-info"
        :ok
        :result (list :symbol symbol-name
                      :class class-record
                      :slots slots))))
    (:symbol-not-found
     (make-command-result
      "class-info"
      :not-found
      :reason :symbol-not-found
      :message "Symbol not found"
      :result (list :symbol symbol-name)))
    (:no-class
     (make-command-result
      "class-info"
      :not-found
      :reason :no-class
      :message (format nil "No class named ~A" symbol-name)
      :result (list :symbol symbol-name)))
    (t
     (signal-runtime-error "Unexpected class-info response: ~S" response))))

(defun class-info-class-line (class-record)
  (make-joined-line
   (format nil "Class ~A" (getf class-record :class))
   (when (getf class-record :superclasses)
     (format nil "superclasses: ~A"
             (string-list-text (getf class-record :superclasses))))
   (when (getf class-record :documentation)
     (format nil "documentation: ~A" (getf class-record :documentation)))
   (format-source-fragment (getf class-record :source))))

(defun class-info-slot-line (slot)
  (make-joined-line
   (format nil "slot ~A" (getf slot :slot))
   (format nil "initargs: ~A" (string-list-text (getf slot :initargs)))
   (format nil "readers: ~A" (string-list-text (getf slot :readers)))
   (format nil "writers: ~A" (string-list-text (getf slot :writers)))))

(defun class-info-lines (class-record slot-records)
  (cons (class-info-class-line class-record)
        (mapcar #'class-info-slot-line slot-records)))

(defun emit-class-info-text (result)
  (case (getf result :status)
    (:ok
     (let* ((payload (getf result :result))
            (class-record (getf payload :class))
            (slot-records (getf payload :slots)))
       (emit-lines (class-info-lines class-record slot-records))))
    (t
     (emit-text (getf result :message)))))

(defun class-of-command-result (form-text response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "class-of"
      :ok
      :result (list :form form-text
                    :class (normalize-structured-record
                            (getf response :record)))))
    (:mop-not-available
     (make-command-result
      "class-of"
      :unsupported
      :reason :mop-not-available
      :message "Metaobject protocol support is not available in the connected image"
      :result (list :form form-text)))
    (:read-error
     (make-command-result
      "class-of"
      :read-error
      :message (getf response :message)
      :result (list :form form-text)))
    (t
     (signal-runtime-error "Unexpected class-of response: ~S" response))))

(defun emit-class-of-text (result)
  (case (getf result :status)
    (:ok
     (let ((record (getf (getf result :result) :class)))
       (emit-lines (list (class-of-record-line record)))))
    (:unsupported
     (signal-runtime-error "~A" (getf result :message)))
    (:read-error
     (signal-runtime-error "~A" (getf result :message)))
    (t
     (emit-text (getf result :message)))))

(defun class-of-record-line (record)
  (make-joined-line
   (format nil "Class ~A" (getf record :class))
   (format-source-fragment (getf record :source))))

(defun slots-command-result (form-text response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "slots"
      :ok
      :result (list :form form-text
                    :class (normalize-structured-record
                            (getf response :class))
                    :slots (normalize-structured-records
                            (getf response :records)))))
    (:mop-not-available
     (make-command-result
      "slots"
      :unsupported
      :reason :mop-not-available
      :message "Metaobject protocol support is not available in the connected image"
      :result (list :form form-text)))
    (:read-error
     (make-command-result
      "slots"
      :read-error
      :message (getf response :message)
      :result (list :form form-text)))
    (t
     (signal-runtime-error "Unexpected slots response: ~S" response))))

(defun slot-value-record-line (slot)
  (make-joined-line
   (format nil "slot ~A" (getf slot :slot))
   (format nil "boundp: ~A" (boolean-text (getf slot :boundp)))
   (when (getf slot :boundp)
     (format nil "value: ~A" (getf slot :value)))))

(defun slots-text-lines (class-record slot-records)
  (cons (make-joined-line
         (format nil "Class ~A" (getf class-record :class))
         (format-source-fragment (getf class-record :source)))
        (mapcar #'slot-value-record-line slot-records)))

(defun emit-slots-text (result)
  (case (getf result :status)
    (:ok
     (let* ((payload (getf result :result))
            (class-record (getf payload :class))
            (slot-records (getf payload :slots)))
       (emit-lines (slots-text-lines class-record slot-records))))
    (:unsupported
     (signal-runtime-error "~A" (getf result :message)))
    (:read-error
     (signal-runtime-error "~A" (getf result :message)))
    (t
     (emit-text (getf result :message)))))

(defun subclasses-command-result (symbol-name response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "subclasses"
      :ok
      :result (list :symbol symbol-name
                    :records (normalize-structured-records
                              (getf response :records)))))
    (:symbol-not-found
     (make-command-result
      "subclasses"
      :not-found
      :reason :symbol-not-found
      :message "Symbol not found"
      :result (list :symbol symbol-name)))
    (:no-class
     (make-command-result
      "subclasses"
      :not-found
      :reason :no-class
      :message (format nil "No class named ~A" symbol-name)
      :result (list :symbol symbol-name)))
    (:mop-not-available
     (make-command-result
      "subclasses"
      :unsupported
      :reason :mop-not-available
      :message "Metaobject protocol support is not available in the connected image"
      :result (list :symbol symbol-name)))
    (t
     (signal-runtime-error "Unexpected subclasses response: ~S" response))))

(defun emit-subclasses-text (result)
  (case (getf result :status)
    (:ok
     (emit-lines
      (mapcar #'subclass-record-line
              (getf (getf result :result) :records))))
    (:unsupported
     (signal-runtime-error "~A" (getf result :message)))
    (t
     (emit-text (getf result :message)))))

(defun subclass-record-line (record)
  (make-joined-line
   (format nil "Subclass ~A" (getf record :class))
   (format-source-fragment (getf record :source))))

(defun macroexpand-command-result (form-text all-p response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "macroexpand"
      :ok
      :result (list :form form-text
                    :all-p all-p
                    :expansion (getf response :text))))
    (:read-error
     (make-command-result
      "macroexpand"
      :read-error
      :message (getf response :message)
      :result (list :form form-text
                    :all-p all-p)))
    (t
     (signal-runtime-error "Unexpected macroexpand response: ~S" response))))

(defun emit-macroexpand-text (result)
  (case (getf result :status)
    (:ok
     (emit-text (getf (getf result :result) :expansion)))
    (:read-error
     (signal-runtime-error "~A" (getf result :message)))
    (t
     (emit-text (getf result :message)))))

(defun variable-ref-record-sort-key (record)
  (format nil "~A|~A|~A"
          (let ((kind (getf record :kind)))
            (if (symbolp kind) (symbol-name kind) kind))
          (getf record :name)
          (or (source-location-text (getf record :source)) "")))

(defun sort-variable-ref-records (records)
  (sort (copy-list records) #'string< :key #'variable-ref-record-sort-key))

(defun find-variable-refs-command-result (symbol-name mode response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "find-variable-refs"
      :ok
      :result (list :symbol symbol-name
                    :mode mode
                    :records (sort-variable-ref-records
                              (normalize-structured-records
                               (getf response :records))))))
    (:symbol-not-found
     (make-command-result
      "find-variable-refs"
      :not-found
      :reason :symbol-not-found
      :message "Symbol not found"
      :result (list :symbol symbol-name
                    :mode mode)))
    (:xref-not-implemented
     (make-command-result
      "find-variable-refs"
      :unsupported
      :reason :xref-not-implemented
      :message "Variable xref support is not available in the connected image"
      :result (list :symbol symbol-name
                    :mode mode)))
    (t
     (signal-runtime-error "Unexpected find-variable-refs response: ~S"
                           response))))

(defun variable-reference-record-line (record)
  (format nil "~{~A~^ ~}"
          (remove nil
                  (list (keyword-name-string (getf record :kind))
                        (getf record :name)
                        (source-location-text (getf record :source))))))

(defun emit-find-variable-refs-text (result)
  (case (getf result :status)
    (:ok
     (emit-lines
      (mapcar #'variable-reference-record-line
              (getf (getf result :result) :records))))
    (:unsupported
     (signal-runtime-error "~A" (getf result :message)))
    (t
     (emit-text (getf result :message)))))

(defun list-packages-command-result (response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "list-packages"
      :ok
      :result (list :records (normalize-structured-records
                              (getf response :records)))))
    (t
     (signal-runtime-error "Unexpected list-packages response: ~S"
                           response))))

(defun emit-list-packages-text (result)
  (emit-lines
   (mapcar (lambda (record)
             (if (getf record :nicknames)
                 (format nil "~A nicknames: ~A"
                         (getf record :package)
                         (string-list-text (getf record :nicknames)))
                 (getf record :package)))
           (getf (getf result :result) :records))))

(defun loaded-systems-command-result (response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "loaded-systems"
      :ok
      :result (list :records (normalize-structured-records
                              (getf response :records)))))
    (:asdf-not-available
     (make-command-result
      "loaded-systems"
      :unsupported
      :reason :asdf-not-available
      :message "ASDF is not available in the connected image"))
    (t
     (signal-runtime-error "Unexpected loaded-systems response: ~S"
                           response))))

(defun loaded-system-record-line (record)
  (format nil "~{~A~^ ~}"
          (remove nil
                  (list (getf record :system)
                        (if (getf record :loaded)
                            "loaded"
                            "not-loaded")
                        (getf record :pathname)))))

(defun emit-loaded-systems-text (result)
  (case (getf result :status)
    (:ok
     (emit-lines
      (mapcar #'loaded-system-record-line
              (getf (getf result :result) :records))))
    (:unsupported
     (signal-runtime-error "~A" (getf result :message)))
    (t
     (emit-text (getf result :message)))))

(defun handle-ping-command (context)
  (emit-command-result
   context
   (ping-command-result context
                        (execute-query-form context (make-ping-form)))
   #'emit-ping-text))

(defun handle-image-info-command (context)
  (emit-command-result
   context
   (image-info-command-result context
                              (execute-query-form context
                                                  (make-image-info-form)))
   #'emit-image-info-text))

(defun handle-capabilities-command (context)
  (emit-command-result
   context
   (capabilities-command-result context
                                (execute-query-form context
                                                    (make-capabilities-form)))
   #'emit-capabilities-text))

(defun handle-file-definitions-command (context)
  (let* ((arguments (require-exact-command-arguments
                     context
                     1
                     "file-definitions <file>"))
         (result (file-definitions-command-result (first arguments))))
    (emit-command-result context result #'emit-file-definitions-text)))

(defun handle-system-files-command (context)
  (let* ((arguments (require-exact-command-arguments context 1
                                                     "system-files <system>"))
         (system-name (first arguments))
         (result (system-files-command-result
                  system-name
                  (execute-query-form context
                                      (make-system-files-form system-name)))))
    (emit-command-result context result #'emit-system-files-text)))

(defun handle-symbol-info-command (context)
  (let* ((arguments (require-exact-command-arguments context 1
                                                     "symbol-info <symbol>"))
         (symbol-name (first arguments))
         (result (symbol-info-command-result
                  symbol-name
                  (execute-query-form
                   context
                   (make-symbol-info-form symbol-name
                                          (cli-context-package context))))))
    (emit-command-result context result #'emit-symbol-info-text)))

(defun handle-list-package-symbols-command (context)
  (multiple-value-bind (all-p package-name)
      (parse-list-package-symbols-arguments context)
    (let ((result (list-package-symbols-command-result
                   package-name
                   all-p
                   (execute-query-form
                    context
                    (make-list-package-symbols-form package-name all-p)))))
      (emit-command-result context result #'emit-list-package-symbols-text))))

(defun handle-methods-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "methods <symbol>"))
         (symbol-name (first arguments))
         (result (methods-command-result
                  symbol-name
                  (execute-query-form
                   context
                   (make-methods-form symbol-name
                                      (cli-context-package context))))))
    (emit-command-result context result #'emit-methods-text)))

(defun handle-class-info-command (context)
  (let* ((arguments (require-exact-command-arguments context 1
                                                     "class-info <symbol>"))
         (symbol-name (first arguments))
         (result (class-info-command-result
                  symbol-name
                  (execute-query-form
                   context
                   (make-class-info-form symbol-name
                                         (cli-context-package context))))))
    (emit-command-result context result #'emit-class-info-text)))

(defun handle-class-of-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "class-of <form>"))
         (form-text (first arguments))
         (result (class-of-command-result
                  form-text
                  (execute-query-form context
                                      (make-class-of-form form-text)))))
    (emit-command-result context result #'emit-class-of-text)))

(defun handle-slots-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "slots <form>"))
         (form-text (first arguments))
         (result (slots-command-result
                  form-text
                  (execute-query-form context
                                      (make-slots-form form-text)))))
    (emit-command-result context result #'emit-slots-text)))

(defun handle-subclasses-command (context)
  (let* ((arguments (require-exact-command-arguments context 1
                                                     "subclasses <class>"))
         (symbol-name (first arguments))
         (result (subclasses-command-result
                  symbol-name
                  (execute-query-form context
                                      (make-subclasses-form
                                       symbol-name
                                       (cli-context-package context))))))
    (emit-command-result context result #'emit-subclasses-text)))

(defun handle-macroexpand-command (context)
  (multiple-value-bind (all-p form-text)
      (parse-macroexpand-arguments context)
    (let ((result (macroexpand-command-result
                   form-text
                   all-p
                   (execute-query-form
                    context
                    (make-macroexpand-form form-text all-p)))))
      (emit-command-result context result #'emit-macroexpand-text))))

(defun handle-find-variable-refs-command (context)
  (multiple-value-bind (symbol-name mode)
      (parse-find-variable-refs-arguments context)
    (let* ((relations (variable-ref-relations mode))
           (result (find-variable-refs-command-result
                    symbol-name
                    mode
                    (execute-query-form
                     context
                     (make-find-variable-refs-form symbol-name
                                                   (cli-context-package context)
                                                   relations)))))
      (emit-command-result context result #'emit-find-variable-refs-text))))

(defun handle-list-packages-command (context)
  (emit-command-result
   context
   (list-packages-command-result
    (execute-query-form context (make-list-packages-form)))
   #'emit-list-packages-text))

(defun handle-loaded-systems-command (context)
  (emit-command-result
   context
   (loaded-systems-command-result
    (execute-query-form context (make-loaded-systems-form)))
   #'emit-loaded-systems-text))

(register-command "ping"
                  #'handle-ping-command
                  :description "cheaply verify the target image"
                  :machine-readable-p t)
(register-command "image-info"
                  #'handle-image-info-command
                  :description "show target image identity details"
                  :machine-readable-p t)
(register-command "capabilities"
                  #'handle-capabilities-command
                  :description "report supported discovery and runtime features"
                  :machine-readable-p t)
(register-command "file-definitions"
                  #'handle-file-definitions-command
                  :description "structured top-level definitions for a file"
                  :machine-readable-p t)
(register-command "system-files"
                  #'handle-system-files-command
                  :description "list files that belong to an ASDF system"
                  :machine-readable-p t)
(register-command "symbol-info"
                  #'handle-symbol-info-command
                  :description "structured symbol/variable/function info"
                  :machine-readable-p t)
(register-command "list-package-symbols"
                  #'handle-list-package-symbols-command
                  :description "discover exported symbols in a package"
                  :machine-readable-p t)
(register-command "methods"
                  #'handle-methods-command
                  :description "methods of a generic function"
                  :machine-readable-p t)
(register-command "class-info"
                  #'handle-class-info-command
                  :description "structured class and slot metadata"
                  :machine-readable-p t)
(register-command "class-of"
                  #'handle-class-of-command
                  :description "show the runtime class of a form"
                  :machine-readable-p t)
(register-command "slots"
                  #'handle-slots-command
                  :description "show effective runtime slot values for a form"
                  :machine-readable-p t)
(register-command "subclasses"
                  #'handle-subclasses-command
                  :description "list direct subclasses of a class"
                  :machine-readable-p t)
(register-command "macroexpand"
                  #'handle-macroexpand-command
                  :description "inspect macro expansion"
                  :machine-readable-p t)
(register-command "find-variable-refs"
                  #'handle-find-variable-refs-command
                  :description "read/write/bind references for globals"
                  :machine-readable-p t)
(register-command "list-packages"
                  #'handle-list-packages-command
                  :description "discover package contexts in the image"
                  :machine-readable-p t)
(register-command "loaded-systems"
                  #'handle-loaded-systems-command
                  :description "list ASDF systems present in the image"
                  :machine-readable-p t)
