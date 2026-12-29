(in-package #:spectacl-tests)

(in-suite query-suite)

(defun make-printed-response (&rest pairs)
  (prin1-to-string pairs))

(defun call-main-with-stub (arguments stub &key (stdin nil stdin-p))
  (let ((original (symbol-function 'spectacl::eval-with-slynk)))
    (unwind-protect
         (progn
           (setf (symbol-function 'spectacl::eval-with-slynk)
                 (lambda (host port form &key package-name timeout-ms)
                   (declare (ignore timeout-ms))
                   (funcall stub host port form :package-name package-name)))
           (if stdin-p
               (capture-main-run arguments :stdin stdin)
               (capture-main-run arguments)))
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

(defun call-with-query-remote-function-stubs (bindings thunk)
  (let ((created-packages '())
        (original-bindings '()))
    (unwind-protect
         (progn
           (dolist (binding bindings)
             (destructuring-bind (package-name symbol-name function) binding
               (let* ((package (or (find-package package-name)
                                   (let ((new-package (make-package package-name :use '("CL"))))
                                     (push new-package created-packages)
                                     new-package)))
                      (symbol (or (find-symbol symbol-name package)
                                  (intern symbol-name package)))
                      (had-definition-p (fboundp symbol)))
                 (push (list symbol
                             had-definition-p
                             (when had-definition-p
                               (symbol-function symbol)))
                       original-bindings)
                 (setf (symbol-function symbol) function))))
           (funcall thunk))
      (dolist (binding original-bindings)
        (destructuring-bind (symbol had-definition-p original-function) binding
          (if had-definition-p
              (setf (symbol-function symbol) original-function)
              (fmakunbound symbol))))
      (dolist (package created-packages)
        (delete-package package)))))

(defun call-with-bound-symbol-value (package-name symbol-name value thunk)
  (let* ((existing-package (find-package package-name))
         (created-package nil)
         (package (or existing-package
                      (setf created-package
                            (make-package package-name :use '("CL")))))
         (symbol (or (find-symbol symbol-name package)
                     (intern symbol-name package)))
         (had-binding-p (boundp symbol))
         (original-value (when had-binding-p
                           (symbol-value symbol))))
    (unwind-protect
         (progn
           (set symbol value)
           (funcall thunk))
      (if had-binding-p
          (set symbol original-value)
          (makunbound symbol))
      (when created-package
        (delete-package created-package)))))

(defun cleanup-debugger-session-globals ()
  (let ((package (find-package "CL-USER")))
    (when package
      (dolist (name '("*SPECTACL-DEBUGGER-SESSIONS*"
                      "*SPECTACL-DEBUGGER-SESSION-COUNTER*"))
        (multiple-value-bind (symbol presentp)
            (find-symbol name package)
          (when (and presentp (boundp symbol))
            (makunbound symbol)))))))

(defun evaluate-query-remote-form (form-string)
  (eval (read-from-string form-string)))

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

(test parse-printed-object-disables-read-eval
  (call-with-read-eval-sentinel
   (lambda (sentinel)
     (let ((condition
             (capture-transport-error
              (lambda ()
                (spectacl::parse-printed-object
                 (format nil "(:status ~A)"
                         (read-eval-sentinel-form-string)))))))
       (is (typep condition 'spectacl::transport-error))
       (is (eq :protocol-parse-failed
               (spectacl::transport-error-reason condition)))
       (is (eq :unchanged (symbol-value sentinel)))))))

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

(test debugger-attach-command-no-debugger-is-explicit
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("debugger-attach")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values "" (make-printed-response :status :no-debugger) '())))
    (is (= 1 exit-code))
    (is (string= (format nil "No active debugger session in the connected image~%")
                 stdout))
    (is (string= "" stderr))))

(test debugger-backtrace-json-envelope
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("--format" "json" "backtrace" "dbg-1")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values ""
                 (make-printed-response
                  :status :ok
                  :session-id "dbg-1"
                  :frames (list (list :index 0
                                      :description "top frame"
                                      :restartable t)
                                (list :index 1
                                      :description "second frame")))
                 '())))
    (is (= 0 exit-code))
    (is (search "\"command\":\"backtrace\"" stdout))
    (is (search "\"session-id\":\"dbg-1\"" stdout))
    (is (search "\"frames\":[" stdout))
    (is (search "\"description\":\"top frame\"" stdout))
    (is (string= "" stderr))))

(test debugger-session-not-found-is-nonzero
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("restarts" "dbg-missing")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values "" (make-printed-response :status :session-not-found) '())))
    (is (= 1 exit-code))
    (is (string= (format nil "Debugger session not found: dbg-missing~%")
                 stdout))
    (is (string= "" stderr))))

(test frame-source-command-no-source-location
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("frame-source" "dbg-1" "0")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values "" (make-printed-response :status :no-source-location) '())))
    (is (= 0 exit-code))
    (is (string= (format nil "No source location for frame 0 in debugger session dbg-1~%")
                 stdout))
    (is (string= "" stderr))))

(test machine-readable-transport-error-includes-reason-and-result
  (let ((original (symbol-function 'spectacl::eval-with-slynk)))
    (unwind-protect
         (progn
           (setf (symbol-function 'spectacl::eval-with-slynk)
                 (lambda (host port form &key package-name timeout-ms)
                   (declare (ignore form package-name))
                   (spectacl::signal-detailed-transport-error
                    :timeout
                    (spectacl::make-transport-result :host host
                                                     :port port
                                                     :timeout-ms timeout-ms
                                                     :phase :query)
                    "Timed out while waiting for Slynk during query after ~D ms"
                    timeout-ms)))
           (multiple-value-bind (exit-code stdout stderr)
               (capture-main-run
                '("--format" "json" "--timeout-ms" "25" "find-definition" "spectacl:main"))
             (is (= 1 exit-code))
             (is (search "\"status\":\"transport-failed\"" stdout))
             (is (search "\"reason\":\"timeout\"" stdout))
             (is (search "\"host\":\"localhost\"" stdout))
             (is (search "\"port\":4005" stdout))
             (is (search "\"timeout-ms\":25" stdout))
             (is (search "\"phase\":\"query\"" stdout))
             (is (string= "" stderr))))
      (setf (symbol-function 'spectacl::eval-with-slynk) original))))

(test debugger-attach-remote-form-captures-and-reuses-snapshot
  (cleanup-debugger-session-globals)
  (unwind-protect
       (call-with-bound-symbol-value
        "SLYNK-SBCL"
        "*SLY-DB-STACK-TOP*"
        t
        (lambda ()
          (call-with-query-remote-function-stubs
           (list
            (list "SLYNK"
                  "DEBUGGER-INFO-FOR-EMACS"
                  (lambda (start end)
                    (declare (ignore start end))
                    '(("Arithmetic error DIVISION-BY-ZERO signalled."
                       "[Condition of type DIVISION-BY-ZERO]"
                       (:references ("sample.lisp:9")))
                      (("ABORT" "Return to top level."))
                      nil
                      nil)))
            (list "SLYNK"
                  "BACKTRACE"
                  (lambda (start end)
                    (declare (ignore start end))
                    '((0 "top frame" :restartable t)
                      (1 "helper frame"))))
            (list "SLYNK"
                  "FRAME-LOCALS-AND-CATCH-TAGS"
                  (lambda (index)
                    (if (zerop index)
                        (list (list (list :name "X" :id 1 :value "10"))
                              '("OUTER"))
                        (list '() '()))))
            (list "SLYNK"
                  "FRAME-SOURCE-LOCATION"
                  (lambda (index)
                    (if (zerop index)
                        '(:location (:file "sample.lisp") (:position 9))
                        '(:error "No source")))))
           (lambda ()
             (let* ((attach-response
                      (evaluate-query-remote-form
                       (spectacl::make-debugger-attach-form)))
                    (session-id (getf attach-response :session-id))
                    (backtrace-response
                      (evaluate-query-remote-form
                       (spectacl::make-debugger-backtrace-form session-id)))
                    (locals-response
                      (evaluate-query-remote-form
                       (spectacl::make-debugger-frame-locals-form session-id 0)))
                    (source-response
                      (evaluate-query-remote-form
                       (spectacl::make-debugger-frame-source-form session-id 0)))
                    (restarts-response
                      (evaluate-query-remote-form
                       (spectacl::make-debugger-restarts-form session-id)))
                    (condition-response
                      (evaluate-query-remote-form
                       (spectacl::make-debugger-condition-info-form session-id))))
               (is (eq :ok (getf attach-response :status)))
               (is (stringp session-id))
               (is (search "dbg-" session-id))
               (is (= 2 (getf attach-response :frame-count)))
               (is (= 1 (getf attach-response :restart-count)))
               (is (string= "Arithmetic error DIVISION-BY-ZERO signalled."
                            (getf (getf attach-response :condition) :message)))
               (is (eq :ok (getf backtrace-response :status)))
               (is (= 2 (length (getf backtrace-response :frames))))
               (is (eq t (getf (first (getf backtrace-response :frames))
                               :restartable)))
               (is (eq :ok (getf locals-response :status)))
               (is (string= "10"
                            (getf (first (getf locals-response :locals)) :value)))
               (is (equal '("OUTER")
                          (getf locals-response :catch-tags)))
               (is (eq :ok (getf source-response :status)))
               (is (equal '(:file "sample.lisp" :offset 9)
                          (getf source-response :source)))
               (is (eq :ok (getf restarts-response :status)))
               (is (string= "ABORT"
                            (getf (first (getf restarts-response :restarts)) :name)))
               (is (eq :ok (getf condition-response :status)))
               (is (string= "[Condition of type DIVISION-BY-ZERO]"
                            (getf (getf condition-response :condition) :type))))))))
    (cleanup-debugger-session-globals)))

(test debugger-attach-remote-form-explicitly-reports-no-debugger
  (cleanup-debugger-session-globals)
  (unwind-protect
       (let ((response (evaluate-query-remote-form
                        (spectacl::make-debugger-attach-form))))
         (is (eq :no-debugger (getf response :status))))
    (cleanup-debugger-session-globals)))

(test remote-helper-forms-avoid-spectacl-package-qualification
  (let ((signature-form (spectacl::make-signature-form "alpha" "CL-USER"))
        (find-definition-form (spectacl::make-find-definition-form "alpha" "CL-USER"))
        (apropos-form (spectacl::make-apropos-form "alpha"))
        (debugger-form (spectacl::make-debugger-attach-form)))
    (is-false (search "SPECTACL::" signature-form))
    (is-false (search "SPECTACL::" find-definition-form))
    (is-false (search "SPECTACL::" apropos-form))
    (is-false (search "SPECTACL::" debugger-form))
    (is (search "COMMON-LISP-USER::REMOTE-FUNCTION" signature-form))
    (is (search "COMMON-LISP-USER::RESOLVE-SYMBOL" find-definition-form))
    (is (search "COMMON-LISP-USER::DEBUGGER-SESSION-TABLE" debugger-form))))

(test eval-command-prints-output-and-value
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("eval" "(progn (format t \"trace~%\") (+ 1 2))")
       #'local-structured-eval-stub)
    (is (= 0 exit-code))
    (is (string= (format nil "trace~%3~%") stdout))
    (is (string= "" stderr))))

(test eval-command-reads-form-from-stdin
  (let (captured-form)
    (multiple-value-bind (exit-code stdout stderr)
        (call-main-with-stub
         '("eval" "--stdin")
         (lambda (host port form &key package-name)
           (setf captured-form form)
           (local-structured-eval-stub host port form :package-name package-name))
         :stdin (format nil "  (+ 19 23)~%"))
      (is (= 0 exit-code))
      (is (string= (format nil "42~%") stdout))
      (is (string= "" stderr))
      (is (search (prin1-to-string "(+ 19 23)") captured-form)))))

(test eval-command-stdin-and-inline-form-is-usage-error
  (multiple-value-bind (exit-code stdout stderr)
      (capture-main-run '("eval" "--stdin" "(+ 1 2)"))
    (is (= 1 exit-code))
    (is (string= "" stdout))
    (is (search "Use either --stdin or an inline form" stderr))
    (is (search "Usage: spectacl eval [--stdin] <form>" stderr))))

(test eval-command-empty-stdin-is-runtime-error
  (multiple-value-bind (exit-code stdout stderr)
      (capture-main-run '("eval" "--stdin") :stdin "")
    (is (= 1 exit-code))
    (is (string= "" stdout))
    (is (search "Standard input does not contain a top-level form" stderr))))

(test eval-command-stdin-leaves-read-eval-to-the-image
  ;; The CLI only delimits the form; #. is neither evaluated nor refused here.
  (call-with-read-eval-sentinel
   (lambda (sentinel)
     (let ((seen-form nil))
       (multiple-value-bind (exit-code stdout stderr)
           (call-main-with-stub
            '("eval" "--stdin")
            (lambda (host port form &key package-name)
              (declare (ignore host port package-name))
              (setf seen-form form)
              (values "" "(\"(:STATUS :OK :VALUES (\\\":SENT\\\") :OUTPUT \\\"\\\" :CONDITION NIL)\")" '()))
            :stdin (format nil "(list ~A)~%" (read-eval-sentinel-form-string)))
         (is (= 0 exit-code))
         (is (string= (format nil ":SENT~%") stdout))
         (is (string= "" stderr))
         (is (search "#.(setf cl-user::*spectacl-read-eval-sentinel*" seen-form))
         (is (eq :unchanged (symbol-value sentinel))))))))

(test list-symbols-discovers-supported-top-level-forms
  (let ((content
          "; comment before the first form
(defun alpha () \"; still a string\")
#| block comment |#
(defclass beta () ())
(defparameter *gamma* 1)
(defconstant +delta+ 4)
(defmethod ignored () nil)
"))
    (call-main-with-temp-source
     content
     (lambda (path)
       (multiple-value-bind (exit-code stdout stderr)
           (capture-main-run (list "list-symbols" (namestring path)))
         (is (= 0 exit-code))
         (is (string=
              (format nil "defun alpha ~D~%defclass beta ~D~%defparameter *gamma* ~D~%defconstant +delta+ ~D~%defmethod ignored ~D~%"
                      (search "(defun alpha" content)
                      (search "(defclass beta" content)
                      (search "(defparameter *gamma*" content)
                      (search "(defconstant +delta+" content)
                      (search "(defmethod ignored" content))
              stdout))
         (is (string= "" stderr)))))))

(test list-symbols-does-not-evaluate-read-eval
  (call-with-read-eval-sentinel
   (lambda (sentinel)
     (call-main-with-temp-source
      (format nil "(defun alpha () ~A)~%"
              (read-eval-sentinel-form-string))
      (lambda (path)
        (multiple-value-bind (exit-code stdout stderr)
            (capture-main-run (list "list-symbols" (namestring path)))
          (is (= 0 exit-code))
          (is (string= (format nil "defun alpha 0~%") stdout))
          (is (string= "" stderr))
          (is (eq :unchanged (symbol-value sentinel)))))))))

(test list-symbols-missing-file-is-runtime-error
  (let ((path (merge-pathnames (format nil "spectacl-missing-~A.lisp" (gensym))
                               (uiop:temporary-directory))))
    (multiple-value-bind (exit-code stdout stderr)
        (capture-main-run (list "list-symbols" (namestring path)))
      (is (= 1 exit-code))
      (is (string= "" stdout))
      (is (search "Unable to read source file" stderr)))))

(test location-offset-handles-buffer-offsets
  (let ((form (spectacl::remote-helper-form
               '(list (spectacl::location-source
                       '(:location (:buffer-and-file "a.lisp" "/src/a.lisp")
                         (:offset 24 3) (:snippet "x")))
                      (spectacl::location-source
                       '(:location (:file "/src/b.lisp") (:position 7) nil))))))
    (is (equal '((:file "/src/a.lisp" :offset 27)
                 (:file "/src/b.lisp" :offset 7))
               (evaluate-query-remote-form form)))))

(test find-definition-reports-moved-definition
  (call-main-with-temp-source
   (format nil "(defvar *added* 2)~%~%(define-condition neighbour (error) ())~%~%(defun smoke-target ()~%  :new)~%")
   (lambda (path)
     (let* ((file (namestring path))
            (content (uiop:read-file-string path)))
       (multiple-value-bind (exit-code stdout stderr)
           (call-main-with-stub
            '("find-definition" "smoke-target")
            (lambda (host port form &key package-name)
              (declare (ignore host port form package-name))
              (values ""
                      (prin1-to-string
                       `(:status :ok
                         :name "SMOKE-TARGET"
                         :locations ((:file ,file
                                      :offset ,(1+ (search "(define-condition" content))))))
                      '())))
         (is (= 0 exit-code))
         (is (string= "" stderr))
         (is (string= (format nil "~A:~D~%" file (1+ (search "(defun smoke-target" content)))
                      stdout)))))))
