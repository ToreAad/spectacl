(in-package #:spectacl-tests)

(in-suite query-suite)

(defun make-printed-response (&rest pairs)
  (prin1-to-string pairs))

(defun call-main-with-stub (arguments stub)
  (let ((original (symbol-function 'spectacl::eval-with-slynk)))
    (unwind-protect
         (progn
           (setf (symbol-function 'spectacl::eval-with-slynk) stub)
           (capture-main-run arguments))
      (setf (symbol-function 'spectacl::eval-with-slynk) original))))

(defun call-main-with-temp-source (content thunk)
  (let ((path (merge-pathnames (format nil "spectacl-query-~A.lisp" (gensym))
                               (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (with-open-file (stream path
                                   :direction :output
                                   :if-exists :supersede
                                   :if-does-not-exist :create)
             (write-string content stream))
           (funcall thunk path))
      (when (probe-file path)
        (delete-file path)))))

(test signature-command-renders-arglist-and-respects-package
  (let (captured-form captured-package)
    (multiple-value-bind (exit-code stdout stderr)
        (call-main-with-stub
         '("--package" "MY-PACKAGE" "signature" "thing")
         (lambda (host port form &key package-name)
           (declare (ignore host port))
           (setf captured-form form
                 captured-package package-name)
           (values "" (make-printed-response :status :ok :signature "(THING)") '())))
      (is (= 0 exit-code))
      (is (string= (format nil "(THING)~%") stdout))
      (is (string= "" stderr))
      (is (string= "MY-PACKAGE" captured-package))
      (is (search "\"MY-PACKAGE\"" captured-form)))))

(test signature-command-arity-error
  (multiple-value-bind (exit-code stdout stderr)
      (capture-main-run '("signature"))
    (is (= 1 exit-code))
    (is (string= "" stdout))
    (is (search "Usage: spectacl signature <symbol>" stderr))
    (is (search "Usage: spectacl" stderr))))

(test doc-command-symbol-not-found
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("doc" "missing")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values "" (make-printed-response :status :symbol-not-found) '())))
    (is (= 0 exit-code))
    (is (string= (format nil "Symbol not found~%") stdout))
    (is (string= "" stderr))))

(test find-definition-no-source-location
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("find-definition" "spectacl:main")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values "" (make-printed-response :status :ok :locations nil) '())))
    (is (= 0 exit-code))
    (is (string= (format nil "No source location for spectacl:main~%") stdout))
    (is (string= "" stderr))))

(test find-refs-renders-sorted-pairs
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("find-refs" "spectacl:main")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values ""
                 (make-printed-response
                  :status :ok
                  :references '(("ZETA" . "c:3")
                                ("ALPHA" . "a:1")
                                ("ALPHA" . nil)))
                 '())))
    (is (= 0 exit-code))
    (is (string=
         (format nil "(~S . NIL)~%(~S . ~S)~%(~S . ~S)~%"
                 "ALPHA"
                 "ALPHA" "a:1"
                 "ZETA" "c:3")
         stdout))
    (is (string= "" stderr))))

(test find-definition-json-envelope
  (call-main-with-temp-source
   "(defun sample () 1)\n"
   (lambda (path)
     (multiple-value-bind (exit-code stdout stderr)
         (call-main-with-stub
          '("--format" "json" "find-definition" "spectacl:main")
          (lambda (host port form &key package-name)
            (declare (ignore host port form package-name))
            (values ""
                    (make-printed-response
                     :status :ok
                     :locations (list (list :file (namestring path) :offset 1)))
                    '())))
       (is (= 0 exit-code))
       (is (search "\"command\":\"find-definition\"" stdout))
       (is (search "\"status\":\"ok\"" stdout))
       (is (search "\"file\":\"" stdout))
       (is (search "\"offset\":1" stdout))
       (is (string= "" stderr))))))

(test unsupported-machine-readable-command
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("--format" "json" "signature" "thing")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values "" (make-printed-response :status :ok :signature "(THING)") '())))
    (is (= 1 exit-code))
    (is (search "\"status\":\"unsupported\"" stdout))
    (is (search "\"reason\":\"command-not-covered\"" stdout))
    (is (string= "" stderr))))

(test remote-helper-forms-avoid-spectacl-package-qualification
  (let ((signature-form (spectacl::make-signature-form "alpha" "CL-USER"))
        (find-definition-form (spectacl::make-find-definition-form "alpha" "CL-USER"))
        (apropos-form (spectacl::make-apropos-form "alpha")))
    (is-false (search "SPECTACL::" signature-form))
    (is-false (search "SPECTACL::" find-definition-form))
    (is-false (search "SPECTACL::" apropos-form))
    (is (search "COMMON-LISP-USER::REMOTE-FUNCTION" signature-form))
    (is (search "COMMON-LISP-USER::RESOLVE-SYMBOL" find-definition-form))))

(test eval-command-prints-output-and-value
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("eval" "(+ 1 2)")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values (format nil "trace~%") "3" '())))
    (is (= 0 exit-code))
    (is (string= (format nil "trace~%3~%") stdout))
    (is (string= "" stderr))))

(test list-symbols-discovers-supported-top-level-forms
  (let ((content
          "; comment before the first form
(defun alpha () \"; still a string\")
#| block comment |#
(defclass beta () ())
(defparameter *gamma* 1)
(defmethod ignored () nil)
"))
    (call-main-with-temp-source
     content
     (lambda (path)
       (multiple-value-bind (exit-code stdout stderr)
           (capture-main-run (list "list-symbols" (namestring path)))
         (is (= 0 exit-code))
         (is (string=
              (format nil "defun alpha ~D~%defclass beta ~D~%defparameter *gamma* ~D~%"
                      (search "(defun alpha" content)
                      (search "(defclass beta" content)
                      (search "(defparameter *gamma*" content))
              stdout))
         (is (string= "" stderr)))))))

(test list-symbols-missing-file-is-runtime-error
  (let ((path (merge-pathnames (format nil "spectacl-missing-~A.lisp" (gensym))
                               (uiop:temporary-directory))))
    (multiple-value-bind (exit-code stdout stderr)
        (capture-main-run (list "list-symbols" (namestring path)))
      (is (= 1 exit-code))
      (is (string= "" stdout))
      (is (search "Unable to read source file" stderr)))))
