(eval-when (:compile-toplevel :load-toplevel :execute)
  (require "SB-BSD-SOCKETS"))

(in-package #:spectacl)

(defconstant +slynk-message-length-width+ 6)
(defconstant +eval-request-id+ 1)
(defconstant +abort-request-id+ 2)
(defparameter +debug-frame-limit+ 10
  "How many backtrace frames to report when the image enters the debugger.")

(defun make-eval-request (form-string package-name)
  "Request that evaluates the helper form FORM-STRING (see REMOTE-FORM-TEXT)
with PACKAGE-NAME as the current package."
  (format nil "(:emacs-rex (swank:eval-and-grab-output ~S) ~S T ~D)"
          (remote-form-wire-text form-string)
          package-name
          +eval-request-id+))

(defun string-to-octets (string)
  (sb-ext:string-to-octets string :external-format :utf-8))

(defun octets-to-string (octets)
  (sb-ext:octets-to-string octets :external-format :utf-8))

(defun make-transport-deadline (timeout-ms)
  (and timeout-ms
       (+ (get-internal-real-time)
          (ceiling (* timeout-ms internal-time-units-per-second) 1000))))

(defun seconds-until-deadline (deadline)
  (and deadline
       (/ (max 0 (- deadline (get-internal-real-time)))
          (float internal-time-units-per-second 1d0))))

(defun phase-name (phase)
  (string-downcase (if (keywordp phase)
                       (symbol-name phase)
                       (princ-to-string phase))))

(defun transport-whitespace-character-p (character)
  (member character '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun signal-transport-timeout (host port timeout-ms phase)
  (signal-detailed-transport-error
   :timeout
   (make-transport-result :host host
                          :port port
                          :timeout-ms timeout-ms
                          :phase phase)
   "Timed out while waiting for Slynk at ~A:~D during ~A after ~D ms"
   host
   port
   (phase-name phase)
   timeout-ms))

(defun call-with-deadline (deadline host port timeout-ms phase thunk)
  (if (null deadline)
      (funcall thunk)
      (let ((remaining-seconds (seconds-until-deadline deadline)))
        (when (<= remaining-seconds 0d0)
          (signal-transport-timeout host port timeout-ms phase))
        (handler-case
            (sb-ext:with-timeout remaining-seconds
              (funcall thunk))
          (sb-ext:timeout ()
            (signal-transport-timeout host port timeout-ms phase))))))

(defun socket-error-errno (condition)
  (and (typep condition 'sb-bsd-sockets:socket-error)
       (ignore-errors (sb-bsd-sockets::socket-error-errno condition))))

(defun socket-error-symbol (condition)
  (and (typep condition 'sb-bsd-sockets:socket-error)
       (ignore-errors (sb-bsd-sockets::socket-error-symbol condition))))

(defun posix-errno-value (name)
  (let* ((package (find-package "SB-POSIX"))
         (symbol (and package (find-symbol name package))))
    (and symbol
         (boundp symbol)
         (symbol-value symbol))))

(defun connection-refused-condition-p (condition)
  (let ((errno (socket-error-errno condition))
        (symbol (socket-error-symbol condition)))
    (or (and errno
             (let ((refused (posix-errno-value "ECONNREFUSED")))
               (and refused (= errno refused))))
        (and symbol
             (string= (symbol-name symbol) "ECONNREFUSED")))))

(defun signal-partial-response-error (host port timeout-ms phase octet-count bytes-read)
  (signal-detailed-transport-error
   :partial-response
   (append (make-transport-result :host host
                                  :port port
                                  :timeout-ms timeout-ms
                                  :phase phase)
           (list :expected-octets octet-count
                 :received-octets bytes-read))
   "Unexpected EOF while reading Slynk response"))

(defun read-exactly (stream octet-count host port timeout-ms deadline phase)
  (let ((buffer (make-array octet-count :element-type '(unsigned-byte 8)))
        (position 0))
    (loop while (< position octet-count)
          for bytes-read = (call-with-deadline
                            deadline
                            host
                            port
                            timeout-ms
                            phase
                            (lambda ()
                              (read-sequence buffer stream :start position)))
          do
             (when (= bytes-read position)
               (signal-partial-response-error host port timeout-ms phase
                                              octet-count position))
             (setf position bytes-read))
    buffer))

(defun write-framed-message (stream payload host port timeout-ms deadline)
  (let* ((payload-octets (string-to-octets payload))
         (header (format nil "~6,'0X" (length payload-octets))))
    (call-with-deadline
     deadline host port timeout-ms :write-request
     (lambda ()
       (write-sequence (string-to-octets header) stream)
       (write-sequence payload-octets stream)
       (finish-output stream)))))

(defun parse-frame-header (header host port timeout-ms)
  (handler-case
      (parse-integer header :radix 16)
    (error (condition)
      (signal-detailed-transport-error
       :protocol-parse-failed
       (make-transport-result :host host
                              :port port
                              :timeout-ms timeout-ms
                              :phase :read-header
                              :payload header)
       "Unable to parse Slynk frame header ~S: ~A"
       header
       condition))))

(defun read-framed-message (stream host port timeout-ms deadline)
  (let* ((header-octets (read-exactly stream
                                      +slynk-message-length-width+
                                      host
                                      port
                                      timeout-ms
                                      deadline
                                      :read-header))
         (header (octets-to-string header-octets))
         (payload-length (parse-frame-header header host port timeout-ms))
         (payload-octets (read-exactly stream
                                       payload-length
                                       host
                                       port
                                       timeout-ms
                                       deadline
                                       :read-payload)))
    (octets-to-string payload-octets)))

(defun parse-return-result (message)
  (cond
    ((and (>= (length message) 3)
          (consp (third message)))
     (third message))
    ((and (>= (length message) 2)
          (consp (second message)))
     (second message))
    (t
     nil)))

(defun parse-ok-return-frame (result)
  (let ((payload (second result)))
    (when (and (consp payload)
               (stringp (first payload))
               (stringp (second payload)))
      (values :ok
              (first payload)
              (second payload)))))

(defun parse-return-frame-values (result)
  (cond
    ((null result)
     (values nil nil nil))
    ((eq (first result) :ok)
     (parse-ok-return-frame result))
    ((eq (first result) :abort)
     (values :abort nil (prin1-to-string result)))
    (t
     (values nil nil nil))))

(defun parse-return-frame (payload &key host port timeout-ms raw-frames)
  (handler-case
      (multiple-value-bind (message position)
          (safe-read-from-string payload)
        (unless (loop for index from position below (length payload)
                      always (transport-whitespace-character-p
                              (char payload index)))
          (signal-detailed-transport-error
           :protocol-parse-failed
           (make-transport-result :host host
                                  :port port
                                  :timeout-ms timeout-ms
                                  :phase :parse-response
                                  :payload payload
                                  :raw-frames raw-frames)
           "Unexpected trailing data in Slynk response: ~A"
           payload))
        (if (and (consp message)
                 (eq (first message) :return))
            (multiple-value-bind (status output value)
                (parse-return-frame-values (parse-return-result message))
              (if status
                  (values status output value)
                  (signal-detailed-transport-error
                   :protocol-parse-failed
                   (make-transport-result :host host
                                          :port port
                                          :timeout-ms timeout-ms
                                          :phase :parse-response
                                          :payload payload
                                          :raw-frames raw-frames)
                  "Malformed Slynk return frame: ~A"
                   payload)))
            (values nil nil nil)))
    (transport-error (condition)
      (error condition))
    (error (condition)
      (signal-detailed-transport-error
       :protocol-parse-failed
       (make-transport-result :host host
                              :port port
                              :timeout-ms timeout-ms
                              :phase :parse-response
                              :payload payload
                              :raw-frames raw-frames)
       "Unable to parse Slynk response: ~A"
       condition))))

(defun resolve-host-address (host &optional port)
  (handler-case
      (car (sb-bsd-sockets:host-ent-addresses
            (sb-bsd-sockets:get-host-by-name host)))
    (error (condition)
      (signal-detailed-transport-error
       :host-resolution-failed
       (make-transport-result :host host :port port :phase :connect)
       "Failed to resolve host ~A~@[ (port ~D)~]: ~A"
       host
       port
       condition))))

(defun make-slynk-stream (socket)
  (sb-bsd-sockets:socket-make-stream socket
                                     :input t
                                     :output t
                                     :element-type '(unsigned-byte 8)
                                     :buffering :none))

(defun call-with-open-slynk-stream (socket thunk)
  (let ((stream (make-slynk-stream socket)))
    (unwind-protect
         (funcall thunk stream)
      (close stream))))

(defun connect-slynk-socket (socket host port)
  (let ((address (resolve-host-address host port)))
    (sb-bsd-sockets:socket-connect socket address port)))

(defun signal-slynk-communication-error (host port timeout-ms phase condition)
  (signal-detailed-transport-error
   (if (connection-refused-condition-p condition)
       :connection-refused
       :connection-failed)
   (make-transport-result :host host
                          :port port
                          :timeout-ms timeout-ms
                          :phase phase
                          :errno (socket-error-errno condition))
   "Failed to communicate with Slynk at ~A:~D during ~A: ~A"
   host
   port
   (phase-name phase)
   condition))

(defun call-with-slynk-connection (host port timeout-ms deadline thunk)
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket
                               :type :stream
                               :protocol :tcp)))
    (unwind-protect
         (handler-case
             (progn
               (call-with-deadline
                deadline host port timeout-ms :connect
                (lambda ()
                  (connect-slynk-socket socket host port)))
               (call-with-open-slynk-stream socket thunk))
           (spectacl-error (condition)
             (error condition))
            (error (condition)
              (signal-slynk-communication-error host port timeout-ms :connect condition)))
      (sb-bsd-sockets:socket-close socket))))

(defun finish-slynk-evaluation (host port timeout-ms value raw-frames)
  (let ((ordered-frames (nreverse raw-frames)))
    (signal-detailed-transport-error
     :evaluation-aborted
     (make-transport-result :host host
                            :port port
                            :timeout-ms timeout-ms
                            :phase :read-response
                            :payload value
                            :raw-frames ordered-frames)
     "Slynk evaluation aborted: ~A~%Raw frames:~%~{~A~^~%~}"
     value
     ordered-frames)))

(defun handle-slynk-return-frame (payload raw-frames host port timeout-ms)
  (multiple-value-bind (status output value)
      (parse-return-frame payload
                          :host host
                          :port port
                          :timeout-ms timeout-ms
                          :raw-frames (reverse raw-frames))
    (case status
      (:ok
       (values t output value))
      (:abort
       (finish-slynk-evaluation host port timeout-ms value (copy-list raw-frames)))
      (t
       (values nil nil nil)))))

(defun frame-starts-with-p (payload prefix)
  (let ((start (position-if-not #'transport-whitespace-character-p payload)))
    (and start
         (<= (+ start (length prefix)) (length payload))
         (string-equal prefix payload :start2 start :end2 (+ start (length prefix))))))

(defun read-frame-message (payload)
  (ignore-errors (safe-read-from-string payload)))

(defun foreign-return-frame-p (payload)
  "True for a :return frame that answers another request than ours, such as
the abort request sent after a :debug event."
  (and (frame-starts-with-p payload "(:return")
       (let* ((message (read-frame-message payload))
              (id (and (consp message) (car (last message)))))
         (and (integerp id)
              (/= id +eval-request-id+)))))

(defun debug-condition-type-name (type-text)
  ;; Slynk sends "   [Condition of type SIMPLE-ERROR]".
  (let* ((text (string-trim '(#\Space #\Tab #\Newline) (or type-text "")))
         (prefix "[Condition of type ")
         (start (search prefix text)))
    (if (and start (plusp (length text)) (char= (char text (1- (length text))) #\]))
        (subseq text (+ start (length prefix)) (1- (length text)))
        text)))

(defun parse-debug-event (payload)
  "Return a plist describing a Slynk (:debug thread level condition restarts
frames continuations) frame, or NIL for any other frame."
  (when (frame-starts-with-p payload "(:debug ")
    (let ((message (read-frame-message payload)))
      (when (and (consp message) (eq (first message) :debug))
        (destructuring-bind (&optional thread level condition restarts frames
                             &rest ignore)
            (rest message)
          (declare (ignore ignore))
          (list :thread thread
                :level level
                :condition (list :message (and (consp condition)
                                               (first condition))
                                 :type (debug-condition-type-name
                                        (and (consp condition)
                                             (second condition))))
                :restarts (loop for restart in restarts
                                when (consp restart)
                                  collect (list :name (princ-to-string (first restart))
                                                :description (princ-to-string
                                                              (second restart))))
                :frames (loop for frame in frames
                              repeat +debug-frame-limit+
                              when (consp frame)
                                collect (princ-to-string (second frame)))))))))

(defun make-debugger-abort-request (thread)
  (format nil "(:emacs-rex (swank:throw-to-toplevel) ~S ~S ~D)"
          +default-package+
          thread
          +abort-request-id+))

(defun debugger-entered-message (event host port)
  (let ((condition (getf event :condition)))
    (format nil "The image entered the debugger at ~A:~D: ~A~%  [Condition of type ~A]~%~@[Restarts:~%~{  ~A~%~}~]The request was aborted, so no debugger is left waiting."
            host
            port
            (getf condition :message)
            (getf condition :type)
            (loop for restart in (getf event :restarts)
                  for index from 0
                  collect (format nil "~D: [~A] ~A"
                                  index
                                  (getf restart :name)
                                  (getf restart :description))))))

(defun signal-debugger-entered (event host port timeout-ms)
  (error 'debugger-entered
         :message (debugger-entered-message event host port)
         :result (list :condition (getf event :condition)
                       :restarts (getf event :restarts)
                       :frames (getf event :frames)
                       :level (getf event :level)
                       :aborted t
                       :host host
                       :port port
                       :timeout-ms timeout-ms)))

(defun wire-value-text (echo raw-frames host port timeout-ms)
  (or (decode-wire-value echo)
      (signal-detailed-transport-error
       :protocol-parse-failed
       (make-transport-result :host host
                              :port port
                              :timeout-ms timeout-ms
                              :phase :parse-response
                              :payload echo
                              :raw-frames (reverse raw-frames))
       "Unexpected value from Slynk: ~A"
       echo)))

(defun read-slynk-response (stream raw-frames host port timeout-ms deadline)
  (let ((debug-event nil))
    (loop
      for payload = (read-framed-message stream host port timeout-ms deadline)
      do
         (push payload raw-frames)
         (let ((event (and (null debug-event) (parse-debug-event payload))))
           (when event
             ;; Leave the debugger instead of waiting for a human to do it.
             (setf debug-event event)
             (write-framed-message stream
                                   (make-debugger-abort-request (getf event :thread))
                                   host port timeout-ms deadline)))
         (cond
           ((foreign-return-frame-p payload))
           ((and debug-event (frame-starts-with-p payload "(:return"))
            (signal-debugger-entered debug-event host port timeout-ms))
           (t
            (multiple-value-bind (done-p output value)
                (handle-slynk-return-frame payload raw-frames host port timeout-ms)
              (when done-p
                (return (values output
                                (wire-value-text value raw-frames
                                                 host port timeout-ms)
                                (reverse raw-frames))))))))))

(defun eval-with-slynk (host port form-string
                        &key
                          (package-name +default-package+)
                          timeout-ms)
  (let ((request (make-eval-request form-string package-name))
        (raw-frames '())
        (deadline (make-transport-deadline timeout-ms)))
    (call-with-slynk-connection
     host
     port
     timeout-ms
     deadline
     (lambda (stream)
       (write-framed-message stream request host port timeout-ms deadline)
       (return-from eval-with-slynk
         (read-slynk-response stream raw-frames host port timeout-ms deadline))))
    (signal-detailed-transport-error
     :protocol-parse-failed
     (make-transport-result :host host
                            :port port
                            :timeout-ms timeout-ms
                            :phase :read-response
                            :raw-frames (nreverse raw-frames))
     "Unable to parse Slynk response. Raw frames:~%~{~A~^~%~}"
     (nreverse raw-frames))))
