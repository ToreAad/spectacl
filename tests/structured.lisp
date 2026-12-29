(in-package #:spectacl-tests)

(in-suite structured-suite)

(test symbol-info-command-renders-property-list-and-respects-package
  (let (captured-form captured-package)
    (multiple-value-bind (exit-code stdout stderr)
        (call-main-with-stub
         '("--package" "MY-PACKAGE" "symbol-info" "thing")
         (lambda (host port form &key package-name)
           (declare (ignore host port))
           (setf captured-form form
                 captured-package package-name)
           (values ""
                   (make-printed-response
                    :status :ok
                    :record '(:symbol "MY-PACKAGE:THING"
                              :package "MY-PACKAGE"
                              :visibility :external
                              :kinds (:function)
                              :boundp nil
                              :fboundp t
                              :arglist "(THING)"
                              :documentation "Doc"
                              :source "sample.lisp:9"))
                   '())))
      (is (= 0 exit-code))
      (is (string=
           (format nil
                   "Symbol: MY-PACKAGE:THING~%Package: MY-PACKAGE~%Visibility: external~%Kinds: function~%Boundp: false~%Fboundp: true~%Arglist: (THING)~%Documentation: Doc~%Source: sample.lisp:9~%")
           stdout))
      (is (string= "" stderr))
      (is (string= "MY-PACKAGE" captured-package))
      (is (search "\"MY-PACKAGE\"" captured-form)))))

(test json-array-keys-preserve-array-shape
  (let ((json (spectacl::encode-json-string
               '(:result
                 (:kinds (:function :variable)
                  :commands ("ping" "image-info")
                  :records ((:symbol "A"
                             :kinds (:function :variable))))))))
    (is (search "\"kinds\":[\"function\",\"variable\"]" json))
    (is (search "\"commands\":[\"ping\",\"image-info\"]" json))
    (is (search "\"records\":[{\"symbol\":\"A\",\"kinds\":[\"function\",\"variable\"]}]"
                json))))

(test list-package-symbols-default-renders-records
  (let (captured-form)
    (multiple-value-bind (exit-code stdout stderr)
        (call-main-with-stub
         '("list-package-symbols" "my-package")
         (lambda (host port form &key package-name)
           (declare (ignore host port package-name))
           (setf captured-form form)
           (values ""
                   (make-printed-response
                    :status :ok
                    :records '((:symbol "MY-PACKAGE:ALPHA"
                                 :visibility :external
                                 :kinds (:function))
                               (:symbol "MY-PACKAGE:*BETA*"
                                 :visibility :external
                                 :kinds (:variable))))
                   '())))
      (is (= 0 exit-code))
      (is (string=
           (format nil "MY-PACKAGE:ALPHA [external] function~%MY-PACKAGE:*BETA* [external] variable~%")
           stdout))
      (is (string= "" stderr))
      (is (search "PACKAGE-OWNED-SYMBOLS COMMON-LISP:PACKAGE COMMON-LISP:NIL" captured-form)))))

(test list-package-symbols-all-uses-owned-symbol-scan
  (let (captured-form)
    (multiple-value-bind (exit-code stdout stderr)
        (call-main-with-stub
         '("list-package-symbols" "--all" "my-package")
         (lambda (host port form &key package-name)
           (declare (ignore host port package-name))
           (setf captured-form form)
           (values ""
                   (make-printed-response :status :ok :records nil)
                   '())))
      (is (= 0 exit-code))
      (is (string= "" stdout))
      (is (string= "" stderr))
      (is (search "PACKAGE-OWNED-SYMBOLS COMMON-LISP:PACKAGE COMMON-LISP:T" captured-form)))))

(test methods-command-renders-records-with-normalized-source
  (let ((content (format nil "(defun alpha () 1)~%(defmethod beta ((thing t)) thing)~%")))
    (call-main-with-temp-source
     content
     (lambda (path)
       (multiple-value-bind (exit-code stdout stderr)
           (call-main-with-stub
            '("methods" "beta")
            (lambda (host port form &key package-name)
              (declare (ignore host port form package-name))
              (values ""
                      (make-printed-response
                       :status :ok
                       :records
                       (list (list :generic-function "CL-USER:BETA"
                                   :qualifiers '()
                                   :specializers '("T")
                                   :lambda-list "(THING)"
                                   :raw-source (list :pathname (namestring path)
                                                     :character-offset nil
                                                     :form-path '(1)))))
                      '())))
         (is (= 0 exit-code))
         (is (string=
              (format nil "CL-USER:BETA | (THING) | specializers: T | source: ~A:~D~%"
                      (namestring path)
                      (1+ (search "(defmethod beta" content)))
              stdout))
         (is (string= "" stderr)))))))

(test methods-command-non-generic-is-stdout-result
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("methods" "alpha")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values "" (make-printed-response :status :no-generic-function) '())))
    (is (= 0 exit-code))
    (is (string= (format nil "No generic function binding for alpha~%") stdout))
    (is (string= "" stderr))))

(test class-info-command-renders-summary-and-slots
  (let ((content (format nil "(defclass batch-result () ())~%(defun helper () nil)~%")))
    (call-main-with-temp-source
     content
     (lambda (path)
       (multiple-value-bind (exit-code stdout stderr)
           (call-main-with-stub
            '("class-info" "batch-result")
            (lambda (host port form &key package-name)
              (declare (ignore host port form package-name))
              (values ""
                      (make-printed-response
                       :status :ok
                       :records
                       (list (list :class "CL-USER:BATCH-RESULT"
                                   :superclasses '("STANDARD-OBJECT")
                                   :documentation "Batch result."
                                   :raw-source (list :pathname (namestring path)
                                                     :character-offset nil
                                                     :form-path '(0)))
                             '(:slot "ITEMS" :initargs (":ITEMS")
                               :readers ("BATCH-RESULT-ITEMS") :writers ())
                             '(:slot "ERRORS" :initargs (":ERRORS")
                               :readers ("BATCH-RESULT-ERRORS") :writers ())))
                      '())))
         (is (= 0 exit-code))
         (is (string=
              (format nil
                      "Class CL-USER:BATCH-RESULT | superclasses: STANDARD-OBJECT | documentation: Batch result. | source: ~A:~D~%slot ITEMS | initargs: :ITEMS | readers: BATCH-RESULT-ITEMS | writers: ~%slot ERRORS | initargs: :ERRORS | readers: BATCH-RESULT-ERRORS | writers: ~%"
                      (namestring path)
                      (1+ (search "(defclass batch-result" content)))
              stdout))
         (is (string= "" stderr)))))))

(test class-of-command-renders-runtime-class
  (let ((content (format nil "(defclass batch-result () ())~%(defun helper () nil)~%")))
    (call-main-with-temp-source
     content
     (lambda (path)
       (multiple-value-bind (exit-code stdout stderr)
           (call-main-with-stub
            '("class-of" "(make-instance 'batch-result)")
            (lambda (host port form &key package-name)
              (declare (ignore host port form package-name))
              (values ""
                      (make-printed-response
                       :status :ok
                       :record (list :class "CL-USER:BATCH-RESULT"
                                     :raw-source (list :pathname (namestring path)
                                                       :character-offset nil
                                                       :form-path '(0))))
                      '())))
         (is (= 0 exit-code))
         (is (string= (format nil "Class CL-USER:BATCH-RESULT | source: ~A:~D~%"
                              (namestring path)
                              (1+ (search "(defclass batch-result" content)))
                      stdout))
         (is (string= "" stderr)))))))

(test slots-command-renders-runtime-slot-values
  (let ((content (format nil "(defclass batch-result () ())~%(defun helper () nil)~%")))
    (call-main-with-temp-source
     content
     (lambda (path)
       (multiple-value-bind (exit-code stdout stderr)
           (call-main-with-stub
            '("slots" "(make-instance 'batch-result)")
            (lambda (host port form &key package-name)
              (declare (ignore host port form package-name))
              (values ""
                      (make-printed-response
                       :status :ok
                       :class (list :class "CL-USER:BATCH-RESULT"
                                    :raw-source (list :pathname (namestring path)
                                                      :character-offset nil
                                                      :form-path '(0)))
                       :records (list '(:slot "ITEMS" :boundp t :value (1 2))
                                      '(:slot "ERRORS" :boundp nil)))
                      '())))
         (is (= 0 exit-code))
         (is (string=
              (format nil
                      "Class CL-USER:BATCH-RESULT | source: ~A:~D~%slot ITEMS | boundp: true | value: (1 2)~%slot ERRORS | boundp: false~%"
                      (namestring path)
                      (1+ (search "(defclass batch-result" content)))
              stdout))
         (is (string= "" stderr)))))))

(test subclasses-command-renders-direct-subclasses
  (let ((content (format nil "(defclass parent () ())~%(defclass child () ())~%(defclass grandchild () ())~%")))
    (call-main-with-temp-source
     content
     (lambda (path)
       (multiple-value-bind (exit-code stdout stderr)
           (call-main-with-stub
            '("subclasses" "parent")
            (lambda (host port form &key package-name)
              (declare (ignore host port form package-name))
              (values ""
                      (make-printed-response
                       :status :ok
                       :records (list (list :class "CL-USER:CHILD"
                                            :raw-source (list :pathname (namestring path)
                                                              :character-offset nil
                                                              :form-path '(1)))))
                      '())))
         (is (= 0 exit-code))
         (is (string= (format nil "Subclass CL-USER:CHILD | source: ~A:~D~%"
                              (namestring path)
                              (1+ (search "(defclass child" content)))
                      stdout))
         (is (string= "" stderr)))))))

(test macroexpand-command-default-vs-all-flags
  (let (default-form all-form)
    (multiple-value-bind (default-exit default-stdout default-stderr)
        (call-main-with-stub
         '("macroexpand" "(when ready (work))")
         (lambda (host port form &key package-name)
           (declare (ignore host port package-name))
           (setf default-form form)
           (values ""
                   (make-printed-response
                    :status :ok
                    :text "(IF READY (PROGN (WORK)))")
                   '())))
      (multiple-value-bind (all-exit all-stdout all-stderr)
          (call-main-with-stub
           '("macroexpand" "--all" "(when ready (work))")
           (lambda (host port form &key package-name)
             (declare (ignore host port package-name))
             (setf all-form form)
             (values ""
                     (make-printed-response
                      :status :ok
                      :text "(IF READY (WORK))")
                     '())))
        (is (= 0 default-exit))
        (is (= 0 all-exit))
        (is (string= (format nil "(IF READY (PROGN (WORK)))~%") default-stdout))
        (is (string= (format nil "(IF READY (WORK))~%") all-stdout))
        (is (string= "" default-stderr))
        (is (string= "" all-stderr))
        (is (search "(COMMON-LISP:IF COMMON-LISP:NIL" default-form))
        (is (search "MACROEXPAND-1" default-form))
        (is (search "(COMMON-LISP:IF COMMON-LISP:T" all-form))
        (is (search "COMMON-LISP:MACROEXPAND SPECTACL-REMOTE::FORM" all-form))))))

(test find-variable-refs-command-renders-records-and-mode
  (let (captured-form)
    (multiple-value-bind (exit-code stdout stderr)
        (call-main-with-stub
         '("find-variable-refs" "cl-user:*limit*" "--mode" "binds")
         (lambda (host port form &key package-name)
           (declare (ignore host port package-name))
           (setf captured-form form)
           (values ""
                   (make-printed-response
                    :status :ok
                    :records '((:kind :bind
                                 :name "CL-USER:WITH-LIMIT"
                                 :source "sample.lisp:12")))
                   '())))
      (is (= 0 exit-code))
      (is (string=
           (format nil "bind CL-USER:WITH-LIMIT sample.lisp:12~%")
           stdout))
      (is (string= "" stderr))
      (is (search ":BINDS" captured-form)))))

(test find-variable-refs-command-backend-gap-is-runtime-error
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("find-variable-refs" "cl-user:*limit*")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values "" (make-printed-response :status :xref-not-implemented) '())))
    (is (= 1 exit-code))
    (is (string= "" stdout))
    (is (search "Variable xref support is not available" stderr))))

(test structured-query-forms-avoid-read-time-package-dependencies
  (let ((list-packages-form (spectacl::make-list-packages-form))
        (macroexpand-form (spectacl::make-macroexpand-form "(when ready (work))" nil))
        (symbol-info-form (spectacl::make-symbol-info-form "alpha" "CL-USER"))
        (class-of-form (spectacl::make-class-of-form "(make-instance 'alpha)"))
        (slots-form (spectacl::make-slots-form "(make-instance 'alpha)"))
        (subclasses-form (spectacl::make-subclasses-form "alpha" "CL-USER"))
        (loaded-systems-form (spectacl::make-loaded-systems-form))
        (capabilities-form (spectacl::make-capabilities-form))
        (system-files-form (spectacl::make-system-files-form "spectacl")))
    (is-false (search "ASDF:" list-packages-form))
    (is-false (search "SB-MOP:" list-packages-form))
    (is-false (search "ASDF:" macroexpand-form))
    (is-false (search "SB-MOP:" macroexpand-form))
    (is-false (search "ASDF:" symbol-info-form))
    (is-false (search "SB-MOP:" symbol-info-form))
    (is-false (search "ASDF:" class-of-form))
    (is-false (search "SB-MOP:" class-of-form))
    (is-false (search "ASDF:" slots-form))
    (is-false (search "SB-MOP:" slots-form))
    (is-false (search "ASDF:" subclasses-form))
    (is-false (search "SB-MOP:" subclasses-form))
    (is-false (search "ASDF:" loaded-systems-form))
    (is-false (search "SB-MOP:" loaded-systems-form))
    (is-false (search "ASDF:" capabilities-form))
    (is-false (search "SB-MOP:" capabilities-form))
    (is-false (search "ASDF:" system-files-form))
    (is-false (search "SB-MOP:" system-files-form))
    (is (search "\"ASDF\"" loaded-systems-form))
    (is (search "\"SB-MOP\"" symbol-info-form))
    (is (search "\"SB-MOP\"" class-of-form))
    (is (search "\"SB-MOP\"" slots-form))
    (is (search "\"SB-MOP\"" subclasses-form))
    (is (search "\"ASDF\"" capabilities-form))
    (is (search "\"SB-MOP\"" capabilities-form))
    (is (search "\"ASDF\"" system-files-form))))

(test ping-command-renders-identity
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("--host" "slynk.example" "--port" "4012" "--package" "MY-PACKAGE" "ping")
       (lambda (host port form &key package-name)
         (declare (ignore form))
         (is (string= "slynk.example" host))
         (is (= 4012 port))
         (is (string= "MY-PACKAGE" package-name))
         (values ""
                 (make-printed-response
                  :status :ok
                  :record '(:implementation "SBCL"
                            :version "2.4.4"))
                 '())))
    (is (= 0 exit-code))
    (is (search "Pong from slynk.example:4012 | package: MY-PACKAGE | implementation: SBCL 2.4.4"
                stdout))
    (is (string= "" stderr))))

(test image-info-command-json-envelope
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("--format" "json" "--package" "MY-PACKAGE" "image-info")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values ""
                 (make-printed-response
                  :status :ok
                  :record '(:implementation "SBCL"
                            :version "2.4.4"
                            :machine-instance "devbox"
                            :machine-type "X86-64"
                            :cwd "/tmp/work/"))
                 '())))
    (is (= 0 exit-code))
    (is (search "\"command\":\"image-info\"" stdout))
    (is (search "\"package-context\":\"MY-PACKAGE\"" stdout))
    (is (search "\"implementation\":\"SBCL\"" stdout))
    (is (search "\"machine-instance\":\"devbox\"" stdout))
    (is (search "\"cwd\":\"/tmp/work/\"" stdout))
    (is (string= "" stderr))))

(test capabilities-command-lisp-envelope-includes-local-and-image-records
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("--format" "lisp" "--host" "slynk.example" "--port" "4012" "capabilities")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values ""
                 (make-printed-response
                  :status :ok
                  :records '((:capability "identity"
                              :status :available
                              :scope :image
                              :commands ("ping" "image-info"))
                             (:capability "class-introspection"
                              :status :available
                              :scope :image
                              :commands ("methods" "class-info" "class-of" "slots" "subclasses"))
                             (:capability "system-discovery"
                              :status :unavailable
                              :scope :image
                              :commands ("loaded-systems" "system-files")
                              :reason :asdf-not-available
                              :message "ASDF runtime support is not available.")))
                 '())))
    (let* ((payload (read-from-string stdout))
           (result (getf payload :result))
           (transport (getf result :transport))
           (records (getf result :records)))
      (is (= 0 exit-code))
      (is (eq :ok (getf payload :status)))
      (is (string= "capabilities" (getf payload :command)))
      (is (string= "slynk.example" (getf transport :host)))
      (is (= 4012 (getf transport :port)))
      (is (find "file-definitions"
                records
                :test #'string=
                :key (lambda (record)
                       (first (getf record :commands)))))
      (is (find "system-discovery"
                records
                :test #'string=
                :key (lambda (record) (getf record :capability))))
      (is (find "class-introspection"
                records
                :test #'string=
                :key (lambda (record) (getf record :capability))))
      (is (find "class-of"
                records
                :test #'string=
                :key (lambda (record)
                       (and (find "class-of"
                                  (getf record :commands)
                                  :test #'string=)
                            "class-of"))))
      (is (string= "" stderr)))))

(test list-packages-command-renders-property-lists
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("list-packages")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values ""
                 (make-printed-response
                  :status :ok
                  :records '((:package "CL" :nicknames ("COMMON-LISP"))
                             (:package "MY-PACKAGE" :nicknames ("MP"))))
                 '())))
    (is (= 0 exit-code))
    (is (string=
         (format nil "CL nicknames: COMMON-LISP~%MY-PACKAGE nicknames: MP~%")
         stdout))
    (is (string= "" stderr))))

(test loaded-systems-command-asdf-gap-is-runtime-error
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("loaded-systems")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values "" (make-printed-response :status :asdf-not-available) '())))
    (is (= 1 exit-code))
    (is (string= "" stdout))
    (is (search "ASDF is not available in the connected image" stderr))))

(test loaded-systems-command-renders-property-lists
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("loaded-systems")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values ""
                 (make-printed-response
                  :status :ok
                  :records '((:system "alexandria" :loaded t)
                             (:system "my-project"
                              :loaded t
                              :pathname "/tmp/my-project.asd")))
                 '())))
    (is (= 0 exit-code))
    (is (string=
         (format nil "alexandria loaded~%my-project loaded /tmp/my-project.asd~%")
         stdout))
    (is (string= "" stderr))))

(test file-definitions-command-renders-structured-local-scan
  (let ((content
          "; comment before the first form
(defun alpha () 1)
(defmethod beta ((thing t)) thing)
(defclass gamma () ())
(defconstant +delta+ 4)
"))
    (call-main-with-temp-source
     content
     (lambda (path)
       (multiple-value-bind (exit-code stdout stderr)
           (capture-main-run (list "file-definitions" (namestring path)))
         (is (= 0 exit-code))
         (is (search "defun | alpha | source:" stdout))
         (is (search "defmethod | beta | source:" stdout))
         (is (search "defclass | gamma | source:" stdout))
         (is (search "defconstant | +delta+ | source:" stdout))
         (is (search (namestring path) stdout))
         (is (string= "" stderr)))))))

(test file-definitions-command-missing-file-is-not-found
  (let ((path (merge-pathnames (format nil "spectacl-missing-~A.lisp" (gensym))
                               (uiop:temporary-directory))))
    (multiple-value-bind (exit-code stdout stderr)
        (capture-main-run (list "file-definitions" (namestring path)))
      (is (= 0 exit-code))
      (is (string= (format nil "Source file not found~%") stdout))
      (is (string= "" stderr)))))

(test file-definitions-command-read-error-has-json-envelope
  (let ((content "(defun alpha ("))
    (call-main-with-temp-source
     content
     (lambda (path)
       (multiple-value-bind (exit-code stdout stderr)
           (capture-main-run
            (list "--format" "json" "file-definitions" (namestring path)))
         (is (= 1 exit-code))
         (is (search "\"command\":\"file-definitions\"" stdout))
         (is (search "\"status\":\"read-error\"" stdout))
         (is (search "\"message\":\"Unable to read source file" stdout))
         (is (string= "" stderr)))))))

(test system-files-command-renders-records
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("system-files" "spectacl")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values ""
                 (make-printed-response
                  :status :ok
                  :records '((:file "/tmp/spectacl.asd")
                             (:file "/tmp/src/main.lisp")))
                 '())))
    (is (= 0 exit-code))
    (is (string= (format nil "/tmp/spectacl.asd~%/tmp/src/main.lisp~%")
                 stdout))
    (is (string= "" stderr))))

(test system-files-command-asdf-gap-is-runtime-error
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("system-files" "spectacl")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values "" (make-printed-response :status :asdf-not-available) '())))
    (is (= 1 exit-code))
    (is (string= "" stdout))
    (is (search "ASDF is not available in the connected image" stderr))))

(test symbol-info-lisp-envelope
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("--format" "lisp" "symbol-info" "thing")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values ""
                 (make-printed-response
                  :status :ok
                  :record '(:symbol "MY-PACKAGE:THING"
                            :package "MY-PACKAGE"
                            :visibility :external
                            :kinds (:function)
                            :boundp nil
                            :fboundp t
                            :arglist "(THING)"
                            :documentation "Doc"
                            :source (:file "sample.lisp" :offset 9)))
                 '())))
    (let ((payload (read-from-string stdout)))
      (is (= 0 exit-code))
      (is (eq :ok (getf payload :status)))
      (is (string= "symbol-info" (getf payload :command)))
      (is (equal '(:file "sample.lisp" :offset 9)
                 (getf (getf payload :result) :source)))
      (is (string= "" stderr)))))

(test system-files-form-lists-system-definition-file
  (let* ((response (evaluate-query-remote-form
                    (spectacl::make-system-files-form "spectacl")))
         (files (mapcar (lambda (record) (getf record :file))
                        (getf response :records))))
    (is (eq :ok (getf response :status)))
    (is (find "spectacl.asd" files
              :test (lambda (name file)
                      (string= name (file-namestring file)))))
    (is (find "eval.lisp" files
              :test (lambda (name file)
                      (string= name (file-namestring file)))))))

(defclass setf-writer-fixture ()
  ((level :accessor setf-writer-fixture-level :initform 1)))

(test class-info-form-names-setf-writers
  (let* ((response (evaluate-query-remote-form
                    (spectacl::make-class-info-form "setf-writer-fixture" "SPECTACL-TESTS")))
         (text (prin1-to-string response)))
    (is (eq :ok (getf response :status)))
    (is (search "(SETF SETF-WRITER-FIXTURE-LEVEL)" text))))
