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
           (format nil "~S~%"
                   '(:symbol "MY-PACKAGE:THING"
                     :package "MY-PACKAGE"
                     :visibility :external
                     :kinds (:function)
                     :boundp nil
                     :fboundp t
                     :arglist "(THING)"
                     :documentation "Doc"
                     :source "sample.lisp:9"))
           stdout))
      (is (string= "" stderr))
      (is (string= "MY-PACKAGE" captured-package))
      (is (search "\"MY-PACKAGE\"" captured-form)))))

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
           (format nil "~S~%~S~%"
                   '(:symbol "MY-PACKAGE:ALPHA"
                     :visibility :external
                     :kinds (:function))
                   '(:symbol "MY-PACKAGE:*BETA*"
                     :visibility :external
                     :kinds (:variable)))
           stdout))
      (is (string= "" stderr))
      (is (search "PACKAGE-OWNED-SYMBOLS PACKAGE NIL" captured-form)))))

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
      (is (search "PACKAGE-OWNED-SYMBOLS PACKAGE T" captured-form)))))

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
              (format nil "~S~%"
                      (list :generic-function "CL-USER:BETA"
                            :qualifiers '()
                            :specializers '("T")
                            :lambda-list "(THING)"
                            :source (format nil "~A:~D"
                                            (namestring path)
                                            (1+ (search "(defmethod beta" content)))))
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
              (format nil "~S~%~S~%~S~%"
                      (list :class "CL-USER:BATCH-RESULT"
                            :superclasses '("STANDARD-OBJECT")
                            :documentation "Batch result."
                            :source (format nil "~A:~D"
                                            (namestring path)
                                            (1+ (search "(defclass batch-result"
                                                         content))))
                      '(:slot "ITEMS" :initargs (":ITEMS")
                        :readers ("BATCH-RESULT-ITEMS") :writers ())
                      '(:slot "ERRORS" :initargs (":ERRORS")
                        :readers ("BATCH-RESULT-ERRORS") :writers ()))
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
        (is (search "(IF NIL" default-form))
        (is (search "MACROEXPAND-1" default-form))
        (is (search "(IF T" all-form))
        (is (search "MACROEXPAND COMMON-LISP-USER::FORM" all-form))))))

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
           (format nil "~S~%"
                   '(:kind :bind
                     :name "CL-USER:WITH-LIMIT"
                     :source "sample.lisp:12"))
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
        (loaded-systems-form (spectacl::make-loaded-systems-form)))
    (is-false (search "ASDF:" list-packages-form))
    (is-false (search "SB-MOP:" list-packages-form))
    (is-false (search "ASDF:" macroexpand-form))
    (is-false (search "SB-MOP:" macroexpand-form))
    (is-false (search "ASDF:" symbol-info-form))
    (is-false (search "SB-MOP:" symbol-info-form))
    (is-false (search "ASDF:" loaded-systems-form))
    (is-false (search "SB-MOP:" loaded-systems-form))
    (is (search "\"ASDF\"" loaded-systems-form))
    (is (search "\"SB-MOP\"" symbol-info-form))))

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
         (format nil "~S~%~S~%"
                 '(:package "CL" :nicknames ("COMMON-LISP"))
                 '(:package "MY-PACKAGE" :nicknames ("MP")))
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
         (format nil "~S~%~S~%"
                 '(:system "alexandria" :loaded t)
                 '(:system "my-project" :loaded t :pathname "/tmp/my-project.asd"))
         stdout))
    (is (string= "" stderr))))
