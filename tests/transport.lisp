(in-package #:spectacl-tests)

(in-suite transport-suite)

(defun capture-transport-error (thunk)
  (handler-case
      (progn
        (funcall thunk)
        nil)
    (spectacl::transport-error (condition)
      condition)))

(defun call-with-binary-input-stream (octets thunk)
  (let ((path (merge-pathnames (format nil "spectacl-transport-~A.bin" (gensym))
                               (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (with-open-file (stream path
                                   :direction :output
                                   :element-type '(unsigned-byte 8)
                                   :if-exists :supersede
                                   :if-does-not-exist :create)
             (write-sequence octets stream))
           (with-open-file (stream path
                                   :direction :input
                                   :element-type '(unsigned-byte 8))
             (funcall thunk stream)))
      (when (probe-file path)
        (delete-file path)))))

(test make-eval-request
  (is (string=
       "(:emacs-rex (swank:eval-and-grab-output \"(+ 1 2)\") \"CL-USER\" T 1)"
       (spectacl::make-eval-request "(+ 1 2)" "CL-USER"))))

(test parse-return-frame-ok
  (multiple-value-bind (status output value)
      (spectacl::parse-return-frame
       "(:return :thread (:ok (\"\" \"3 (2 bits, #x3, #o3, #b11)\")) 1)")
    (is (eq :ok status))
    (is (string= "" output))
    (is (string= "3 (2 bits, #x3, #o3, #b11)" value))))

(test parse-return-frame-abort
  (multiple-value-bind (status output value)
      (spectacl::parse-return-frame
       "(:return :thread (:abort \"boom\") 1)")
    (is (eq :abort status))
    (is-false output)
    (is (search "boom" value))))

(test parse-return-frame-non-match
  (multiple-value-bind (status output value)
      (spectacl::parse-return-frame "(:message \"hello\")")
    (is-false status)
    (is-false output)
    (is-false value)))

(test parse-return-frame-tolerates-unknown-packages
  ;; Slynk sends *features*, which can hold symbols from packages this CLI
  ;; lacks (e.g. CFFI-FEATURES:UNIX once CFFI is loaded in the image).
  (multiple-value-bind (status output value)
      (spectacl::parse-return-frame
       "(:new-features (:sbcl cffi-features:unix no-such-package::thing))")
    (is-false status)
    (is-false output)
    (is-false value)))

(test safe-read-from-string-tolerates-unknown-packages
  (let ((form (spectacl::safe-read-from-string "(:a cffi-features:unix)")))
    (is (eq :a (first form)))
    (is (string= "UNIX" (symbol-name (second form))))))

(test parse-return-frame-malformed-return-signals-protocol-parse-failed
  (let ((condition
          (capture-transport-error
           (lambda ()
             (spectacl::parse-return-frame
              "(:return :thread :oops 1)"
              :host "localhost"
              :port 4005
              :timeout-ms 50)))))
    (is (typep condition 'spectacl::transport-error))
    (is (eq :protocol-parse-failed
            (spectacl::transport-error-reason condition)))
    (is (eq :parse-response
            (getf (spectacl::transport-error-result condition) :phase)))
    (is (search "Malformed Slynk return frame"
                (spectacl::spectacl-error-message condition)))))

(test parse-return-frame-disables-read-eval
  (call-with-read-eval-sentinel
   (lambda (sentinel)
     (let ((condition
             (capture-transport-error
              (lambda ()
                (spectacl::parse-return-frame
                 (format nil
                         "(:return :thread (:ok (\"\" ~A)) 1)"
                         (read-eval-sentinel-form-string))
                 :host "localhost"
                 :port 4005
                 :timeout-ms 50)))))
       (is (typep condition 'spectacl::transport-error))
       (is (eq :protocol-parse-failed
               (spectacl::transport-error-reason condition)))
       (is (eq :unchanged (symbol-value sentinel)))))))

(test parse-frame-header-invalid-hex-signals-protocol-parse-failed
  (let ((condition
          (capture-transport-error
           (lambda ()
             (spectacl::parse-frame-header "ZZZZZZ" "localhost" 4005 125)))))
    (is (typep condition 'spectacl::transport-error))
    (is (eq :protocol-parse-failed
            (spectacl::transport-error-reason condition)))
    (is (eq :read-header
            (getf (spectacl::transport-error-result condition) :phase)))
    (is (search "ZZZZZZ" (spectacl::spectacl-error-message condition)))))

(test read-exactly-eof-is-partial-response
  (call-with-binary-input-stream
   #(1 2)
   (lambda (stream)
     (let ((condition
             (capture-transport-error
              (lambda ()
                (spectacl::read-exactly stream 3 "localhost" 4005 nil nil :read-payload)))))
       (is (typep condition 'spectacl::transport-error))
       (is (eq :partial-response
               (spectacl::transport-error-reason condition)))
       (is (= 3 (getf (spectacl::transport-error-result condition) :expected-octets)))
       (is (= 2 (getf (spectacl::transport-error-result condition) :received-octets)))))))

(test expired-deadline-signals-timeout
  (let ((condition
          (capture-transport-error
           (lambda ()
             (spectacl::call-with-deadline
              (1- (get-internal-real-time))
              "localhost"
              4005
              25
              :read-response
              (lambda () :ok))))))
    (is (typep condition 'spectacl::transport-error))
    (is (eq :timeout (spectacl::transport-error-reason condition)))
    (is (= 25 (getf (spectacl::transport-error-result condition) :timeout-ms)))
    (is (eq :read-response
            (getf (spectacl::transport-error-result condition) :phase)))))
