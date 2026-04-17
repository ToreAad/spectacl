(eval-when (:compile-toplevel :load-toplevel :execute)
  (require "SB-BSD-SOCKETS"))

(in-package #:spectacl)

(defconstant +slynk-message-length-width+ 6)

(defun make-eval-request (form-string package-name)
  (format nil "(:emacs-rex (swank:eval-and-grab-output ~S) ~S T 1)"
          form-string
          package-name))

(defun string-to-octets (string)
  (sb-ext:string-to-octets string :external-format :utf-8))

(defun octets-to-string (octets)
  (sb-ext:octets-to-string octets :external-format :utf-8))

(defun read-exactly (stream octet-count)
  (let ((buffer (make-array octet-count :element-type '(unsigned-byte 8)))
        (position 0))
    (loop while (< position octet-count)
          for bytes-read = (read-sequence buffer stream :start position)
          do
             (when (= bytes-read position)
               (signal-transport-error "Unexpected EOF while reading Slynk response"))
             (setf position bytes-read))
    buffer))

(defun write-framed-message (stream payload)
  (let* ((payload-octets (string-to-octets payload))
         (header (format nil "~6,'0X" (length payload-octets))))
    (write-sequence (string-to-octets header) stream)
    (write-sequence payload-octets stream)
    (finish-output stream)))

(defun read-framed-message (stream)
  (let* ((header-octets (read-exactly stream +slynk-message-length-width+))
         (payload-length (parse-integer (octets-to-string header-octets) :radix 16))
         (payload-octets (read-exactly stream payload-length)))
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

(defun parse-return-frame (payload)
  (handler-case
      (let ((message (read-from-string payload)))
        (when (and (consp message)
                   (eq (first message) :return))
          (parse-return-frame-values (parse-return-result message))))
    (error ()
      (values nil nil nil))))

(defun resolve-host-address (host)
  (handler-case
      (car (sb-bsd-sockets:host-ent-addresses
            (sb-bsd-sockets:get-host-by-name host)))
    (error (condition)
      (signal-transport-error "Failed to resolve host ~A: ~A" host condition))))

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

(defun signal-slynk-communication-error (host port condition)
  (signal-transport-error
   "Failed to communicate with Slynk at ~A:~D: ~A"
   host
   port
   condition))

(defun call-with-slynk-connection (host port thunk)
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket
                               :type :stream
                               :protocol :tcp)))
    (unwind-protect
         (handler-case
             (progn
               (sb-bsd-sockets:socket-connect socket (resolve-host-address host) port)
               (call-with-open-slynk-stream socket thunk))
            (error (condition)
              (signal-slynk-communication-error host port condition)))
      (sb-bsd-sockets:socket-close socket))))

(defun finish-slynk-evaluation (value raw-frames)
  (signal-transport-error
   "Slynk evaluation aborted: ~A~%Raw frames:~%~{~A~^~%~}"
   value
   (nreverse raw-frames)))

(defun handle-slynk-return-frame (payload raw-frames)
  (multiple-value-bind (status output value)
      (parse-return-frame payload)
    (case status
      (:ok
       (values t output value))
      (:abort
       (finish-slynk-evaluation value raw-frames))
      (t
       (values nil nil nil)))))

(defun read-slynk-response (stream raw-frames)
  (loop
    for payload = (read-framed-message stream)
    do
       (push payload raw-frames)
       (multiple-value-bind (done-p output value)
           (handle-slynk-return-frame payload raw-frames)
         (when done-p
           (return (values output value (nreverse raw-frames)))))))

(defun eval-with-slynk (host port form-string &key (package-name +default-package+))
  (let ((request (make-eval-request form-string package-name))
        (raw-frames '()))
    (call-with-slynk-connection
     host
     port
     (lambda (stream)
       (write-framed-message stream request)
       (return-from eval-with-slynk
         (read-slynk-response stream raw-frames))))
    (signal-transport-error
     "Unable to parse Slynk response. Raw frames:~%~{~A~^~%~}"
     (nreverse raw-frames))))
