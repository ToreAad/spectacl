(in-package #:spectacl-tests)

(in-suite fixture-suite)

(defun risky-fixture-path (relative-path)
  (asdf:system-relative-pathname
   "spectacl"
   (format nil "tests/fixtures/risky-live-image/~A" relative-path)))

(defun risky-fixture-namestring (relative-path)
  (namestring (truename (risky-fixture-path relative-path))))

(defun risky-fixture-file-string (relative-path)
  (uiop:read-file-string (risky-fixture-path relative-path)))

(defun risky-fixture-offset (relative-path needle)
  (let ((position (search needle (risky-fixture-file-string relative-path)
                          :test #'char=)))
    (or (and position (1+ position))
        (error "Fixture source marker not found: ~A in ~A"
               needle
               relative-path))))

(defun risky-fixture-definition-records (relative-path)
  (getf (getf (spectacl::file-definitions-command-result
               (namestring (risky-fixture-path relative-path)))
             :result)
        :records))

(defun find-fixture-definition (records kind name)
  (find-if (lambda (record)
             (and (string= kind (getf record :kind))
                  (string= name (getf record :name))))
           records))

(defun lisp-envelope (stdout)
  (read-from-string stdout))

(test file-definitions-see-risky-fixture-definitions-across-files
  (let ((macro-records (risky-fixture-definition-records "macros-specials.lisp"))
        (model-records (risky-fixture-definition-records "model.lisp")))
    (is (find-fixture-definition macro-records "defparameter" "*risk-limit*"))
    (is (find-fixture-definition macro-records "defmacro" "with-risk-context"))
    (is (find-fixture-definition macro-records "defmacro" "define-risk-function"))
    (is (find-fixture-definition macro-records "defun" "risk-limit-snapshot"))
    (is (find-fixture-definition model-records "defparameter" "*model-default-label*"))
    (is (find-fixture-definition model-records "defclass" "risk-item"))
    (is (find-fixture-definition model-records "defclass" "special-risk-item"))
    (is (find-fixture-definition model-records "defgeneric" "risk-score"))
    (is (find-fixture-definition model-records "defmethod" "risk-score"))
    (is (find-fixture-definition model-records "defun" "make-risk-item"))
    (is (find-fixture-definition model-records "defun" "risk-summary"))))

(test fixture-source-locations-normalize-windows-namestrings
  (let* ((path-string (risky-fixture-namestring "model.lisp"))
         (offset (risky-fixture-offset "model.lisp" "(defclass risk-item"))
         (location (spectacl::normalize-source-location
                    (format nil "~A:~D" path-string offset)))
         (plist-location (spectacl::normalize-definition-source-location
                          (list :pathname path-string
                                :character-offset (1- offset)
                                :form-path '(1)))))
    ;; Only Windows namestrings have a drive letter; the parsing below must
    ;; work for both kinds.
    (when (uiop:os-windows-p)
      (is (char= #\: (char path-string 1))))
    (is (string= path-string (getf location :file)))
    (is (= offset (getf location :offset)))
    (is (= 5 (getf location :line)))
    (is (= 1 (getf location :column)))
    (is (string= (format nil "~A:~D" path-string offset)
                 (spectacl::source-location-display-string location)))
    (is (string= path-string (getf plist-location :file)))
    (is (= offset (getf plist-location :offset)))))

(test fixture-missing-symbol-json-envelope
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("--format" "json" "symbol-info" "risky-live-image.model:missing")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values "" (make-printed-response :status :symbol-not-found) '())))
    (is (= 0 exit-code))
    (is (search "\"command\":\"symbol-info\"" stdout))
    (is (search "\"ok\":false" stdout))
    (is (search "\"status\":\"not-found\"" stdout))
    (is (search "\"reason\":\"symbol-not-found\"" stdout))
    (is (string= "" stderr))))

(test fixture-missing-source-lisp-envelope
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub
       '("--format" "lisp" "find-definition" "risky-live-image.model:risk-summary")
       (lambda (host port form &key package-name)
         (declare (ignore host port form package-name))
         (values "" (make-printed-response :status :ok :locations nil) '())))
    (let ((payload (lisp-envelope stdout)))
      (is (= 0 exit-code))
      (is (not (getf payload :ok)))
      (is (eq :no-source (getf payload :status)))
      (is (eq :no-source-location (getf payload :reason)))
      (is (string= "" stderr)))))

(test fixture-read-error-json-envelope
  (call-main-with-temp-source
   "(defun broken ("
   (lambda (path)
     (multiple-value-bind (exit-code stdout stderr)
         (capture-main-run
          (list "--format" "json" "file-definitions" (namestring path)))
       (is (= 1 exit-code))
       (is (search "\"command\":\"file-definitions\"" stdout))
       (is (search "\"ok\":false" stdout))
       (is (search "\"status\":\"read-error\"" stdout))
       (is (search "\"message\":\"Unable to read source file" stdout))
       (is (string= "" stderr))))))

(test fixture-compile-failure-json-envelope
  (let* ((path-string (risky-fixture-namestring "model.lisp"))
         (location (format nil "~A:~D"
                           path-string
                           (risky-fixture-offset "model.lisp"
                                                 "(defun risk-summary")))
         (target-symbol "RISKY-LIVE-IMAGE.MODEL:RISK-SUMMARY"))
    (multiple-value-bind (exit-code stdout stderr forms remaining)
        (capture-main-run-with-scripted-slynk
         (list "--format" "json" "recompile" target-symbol)
         (list (list :value `(:status :ok
                              :symbol ,target-symbol
                              :location ,location))
               (list :value '(:status :compile-failed
                              :successp nil
                              :duration 0.1
                              :notes ((:message "fixture compile boom"
                                       :severity :error
                                       :location nil))))))
      (declare (ignore forms))
      (is (= 1 exit-code))
      (is (search "\"command\":\"recompile\"" stdout))
      (is (search "\"status\":\"compile-failed\"" stdout))
      (is (search "\"diagnostics\":[{\"message\":\"fixture compile boom\"" stdout))
      (is (string= "" stderr))
      (is (null remaining)))))

(test fixture-load-failure-lisp-envelope
  (let ((path-string (risky-fixture-namestring "model.lisp")))
    (multiple-value-bind (exit-code stdout stderr forms remaining)
        (capture-main-run-with-scripted-slynk
         (list "--format" "lisp" "recompile-file" path-string)
         (list (list :value '(:status :load-failed
                              :successp t
                              :duration 0.2
                              :loaded nil
                              :faslfile "fixture.fasl"
                              :message "fixture load boom"
                              :notes nil))))
      (declare (ignore forms))
      (let ((payload (lisp-envelope stdout)))
        (is (= 1 exit-code))
        (is (not (getf payload :ok)))
        (is (eq :load-failed (getf payload :status)))
        (is (string= "fixture load boom"
                     (getf (getf payload :result) :detail-message)))
        (is (string= "" stderr))
        (is (null remaining))))))

(test fixture-transport-failure-lisp-envelope
  (let ((original (symbol-function 'spectacl::eval-with-slynk)))
    (unwind-protect
         (progn
           (setf (symbol-function 'spectacl::eval-with-slynk)
                 (lambda (host port form &key package-name timeout-ms)
                   (declare (ignore form package-name))
                   (spectacl::signal-detailed-transport-error
                    :protocol-parse-failed
                    (spectacl::make-transport-result :host host
                                                     :port port
                                                     :timeout-ms timeout-ms
                                                     :phase :parse-response
                                                     :payload "not a frame")
                    "Unable to parse fixture response")))
           (multiple-value-bind (exit-code stdout stderr)
               (capture-main-run
                '("--format" "lisp" "--timeout-ms" "50"
                  "symbol-info" "risky-live-image.model:risk-summary"))
             (let ((payload (lisp-envelope stdout)))
               (is (= 1 exit-code))
               (is (not (getf payload :ok)))
               (is (eq :transport-failed (getf payload :status)))
               (is (eq :protocol-parse-failed (getf payload :reason)))
               (is (eq :parse-response
                       (getf (getf payload :result) :phase)))
               (is (string= "" stderr)))))
      (setf (symbol-function 'spectacl::eval-with-slynk) original))))
