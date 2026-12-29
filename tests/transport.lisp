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
  (let* ((request (spectacl::safe-read-from-string
                   (spectacl::make-eval-request "(common-lisp:+ 1 2)" "MY-APP")))
         (wire-text (second (second request))))
    (is (eq :emacs-rex (first request)))
    (is (string= "MY-APP" (third request)))
    (is (eq t (fourth request)))
    (is (= 1 (fifth request)))
    ;; Every symbol carries its package, so the text reads the same in any
    ;; request package, and the helper form is read in SPECTACL-REMOTE.
    (is (search "(COMMON-LISP:PROGN (COMMON-LISP:UNLESS (COMMON-LISP:FIND-PACKAGE \"SPECTACL-REMOTE\")"
                wire-text))
    (is (search "(COMMON-LISP:READ-FROM-STRING \"(common-lisp:+ 1 2)\")" wire-text))
    (is (equal '("3") (eval (read-from-string wire-text))))))

(test remote-forms-read-the-same-in-any-package
  ;; In a package that uses nothing and one that shadows CL names, the wire
  ;; text still reads to the same form: no symbol depends on *package*.
  (let ((empty (make-package (gensym "SPECTACL-TEST-EMPTY") :use '()))
        (shadowing (make-package (gensym "SPECTACL-TEST-SHADOW") :use '("COMMON-LISP"))))
    (unwind-protect
         (progn
           (shadow '("SEARCH" "LIST" "FIND-SYMBOL") shadowing)
           (let ((wire-text (spectacl::remote-form-wire-text
                             (spectacl::make-signature-form "car" "CL-USER")))
                 (count-before (let ((count 0))
                                 (do-symbols (symbol shadowing count)
                                   (when (eq (symbol-package symbol) shadowing)
                                     (incf count))))))
             (dolist (package (list empty shadowing (find-package "CL-USER")))
               (is (equal (let ((*package* (find-package "KEYWORD")))
                            (read-from-string wire-text))
                          (let ((*package* package))
                            (read-from-string wire-text)))))
             (is (= count-before
                    (let ((count 0))
                      (do-symbols (symbol shadowing count)
                        (when (eq (symbol-package symbol) shadowing)
                          (incf count))))))
             (is (zerop (let ((count 0))
                          (do-symbols (symbol empty count)
                            (incf count)))))))
      (delete-package empty)
      (delete-package shadowing))))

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

(defun frame-octets (&rest payloads)
  (let ((octets '()))
    (dolist (payload payloads)
      (let ((body (spectacl::string-to-octets payload)))
        (setf octets
              (append octets
                      (coerce (spectacl::string-to-octets
                               (format nil "~6,'0X" (length body)))
                              'list)
                      (coerce body 'list)))))
    (coerce octets '(vector (unsigned-byte 8)))))

(defun call-with-scripted-slynk-stream (payloads thunk)
  "Call THUNK with a two-way binary stream that reads PAYLOADS as Slynk frames
and records what is written. THUNK's second argument returns the written text."
  (let ((sink-path (merge-pathnames (format nil "spectacl-transport-out-~A.bin" (gensym))
                                    (uiop:temporary-directory))))
    (unwind-protect
         (call-with-binary-input-stream
          (apply #'frame-octets payloads)
          (lambda (input)
            (with-open-file (output sink-path
                                    :direction :output
                                    :element-type '(unsigned-byte 8)
                                    :if-exists :supersede
                                    :if-does-not-exist :create)
              (funcall thunk
                       (make-two-way-stream input output)
                       (lambda ()
                         (finish-output output)
                         (with-open-file (in sink-path :element-type '(unsigned-byte 8))
                           (let ((buffer (make-array (file-length in)
                                                     :element-type '(unsigned-byte 8))))
                             (read-sequence buffer in)
                             (spectacl::octets-to-string buffer))))))))
      (when (probe-file sink-path)
        (delete-file sink-path)))))

(defparameter *debug-event-frames*
  '("(:debug 7 1 (\"boom\" \"   [Condition of type SIMPLE-ERROR]\" nil) ((\"RETRY\" \"Retry SLY evaluation request.\") (\"*ABORT\" \"Return to SLY's top level.\")) ((0 \"(ERROR \\\"boom\\\")\" (:restartable nil)) (1 \"(EVAL (ERROR \\\"boom\\\"))\" nil)) (1))"
    "(:debug-activate 7 1)"
    "(:return (:abort \"NIL\") 2)"
    "(:debug-return 7 1 nil)"
    "(:return (:abort \"#<SIMPLE-ERROR \\\"boom\\\">\") 1)"))

(test debug-event-is-aborted-and-reported
  (call-with-scripted-slynk-stream
   *debug-event-frames*
   (lambda (stream written)
     (let ((condition
             (handler-case
                 (progn
                   (spectacl::read-slynk-response stream '() "localhost" 4005 nil nil)
                   nil)
               (spectacl::debugger-entered (condition) condition))))
       (is (typep condition 'spectacl::debugger-entered))
       (let ((result (spectacl::debugger-entered-result condition)))
         (is (string= "boom" (getf (getf result :condition) :message)))
         (is (string= "SIMPLE-ERROR" (getf (getf result :condition) :type)))
         (is (equal '("RETRY" "*ABORT")
                    (mapcar (lambda (restart) (getf restart :name))
                            (getf result :restarts))))
         (is (= 2 (length (getf result :frames))))
         (is (eq t (getf result :aborted))))
       (is (search "entered the debugger at localhost:4005: boom"
                   (spectacl::spectacl-error-message condition)))
       (is (search "1: [*ABORT] Return to SLY's top level."
                   (spectacl::spectacl-error-message condition)))
       (is (search "(:emacs-rex (swank:throw-to-toplevel) \"CL-USER\" 7 2)"
                   (funcall written)))))))

(test foreign-return-frames-are-skipped
  (call-with-scripted-slynk-stream
   '("(:return (:ok (\"\" \"other\")) 2)"
     "(:new-features (:sbcl cffi-features:unix))"
     ;; Slynk's echo of the one-element list the wire form returns.
     "(:return (:ok (\"out\" \"(\\\"(:STATUS :OK)\\\")\")) 1)")
   (lambda (stream written)
     (declare (ignore written))
     (multiple-value-bind (output value)
         (spectacl::read-slynk-response stream '() "localhost" 4005 nil nil)
       (is (string= "out" output))
       (is (string= "(:STATUS :OK)" value))))))

(test value-that-is-not-the-wire-list-is-a-protocol-error
  (call-with-scripted-slynk-stream
   '("(:return (:ok (\"\" \"(:STATUS :OK ...)\")) 1)")
   (lambda (stream written)
     (declare (ignore written))
     (let ((condition (capture-transport-error
                       (lambda ()
                         (spectacl::read-slynk-response stream '() "localhost" 4005 nil nil)))))
       (is (typep condition 'spectacl::transport-error))
       (is (eq :protocol-parse-failed (spectacl::transport-error-reason condition)))))))

(test wire-form-returns-the-value-printed-in-full
  ;; Slynk's echo cuts lists of more than a few hundred elements and long
  ;; top-level strings, so the image prints the value itself.
  (let* ((symbols (loop for i below 2000 collect (format nil "PACKAGE::SYMBOL-~D" i)))
         (form-text (spectacl::remote-form-text `(list :status :ok :symbols ',symbols)))
         (returned (let ((*print-length* 10)
                         (*print-level* 2)
                         (*package* (make-package (gensym "SPECTACL-TEST-WIRE") :use '())))
                     (unwind-protect
                          (eval (let ((*package* (find-package "KEYWORD")))
                                  (read-from-string
                                   (spectacl::remote-form-wire-text form-text))))
                       (delete-package *package*))))
         (decoded (spectacl::decode-wire-value (prin1-to-string returned))))
    (is (and (consp returned) (null (rest returned)) (stringp (first returned))))
    (is (stringp decoded))
    (is (equal (list :status :ok :symbols symbols)
               (spectacl::parse-printed-object decoded)))
    (is (null (spectacl::decode-wire-value "(:STATUS :OK)")))
    (is (null (spectacl::decode-wire-value "(\"a\" \"b\")")))
    (is (null (spectacl::decode-wire-value "not a list (")))))

(test eval-debugger-json-envelope
  (let ((original (symbol-function 'spectacl::eval-with-slynk)))
    (unwind-protect
         (progn
           (setf (symbol-function 'spectacl::eval-with-slynk)
                 (lambda (host port form &key package-name timeout-ms)
                   (declare (ignore form package-name))
                   (spectacl::signal-debugger-entered
                    (spectacl::parse-debug-event (first *debug-event-frames*))
                    host port timeout-ms)))
           (multiple-value-bind (exit-code stdout stderr)
               (capture-main-run '("--format" "json" "eval" "(break)"))
             (is (= 1 exit-code))
             (is (search "\"status\":\"debugger\"" stdout))
             (is (search "\"reason\":\"debugger-entered\"" stdout))
             (is (search "\"condition\":{\"message\":\"boom\",\"type\":\"SIMPLE-ERROR\"}" stdout))
             (is (search "\"aborted\":true" stdout))
             (is (string= "" stderr)))
           (multiple-value-bind (exit-code stdout stderr)
               (capture-main-run '("eval" "(break)"))
             (is (= 1 exit-code))
             (is (string= "" stdout))
             (is (search "entered the debugger" stderr))
             (is (search "[Condition of type SIMPLE-ERROR]" stderr))))
      (setf (symbol-function 'spectacl::eval-with-slynk) original))))
