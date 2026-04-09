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
               (signal-runtime-error "Unexpected EOF while reading Slynk response"))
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

(defun parse-return-frame (payload)
  (handler-case
      (let ((message (read-from-string payload)))
        (when (and (consp message)
                   (eq (first message) :return))
          (let ((result (cond
                          ((and (>= (length message) 3)
                                (consp (third message)))
                           (third message))
                          ((and (>= (length message) 2)
                                (consp (second message)))
                           (second message))
                          (t
                           nil))))
            (unless result
              (return-from parse-return-frame (values nil nil nil)))
            (cond
              ((and (eq (first result) :ok)
                    (consp (second result))
                    (stringp (first (second result)))
                    (stringp (second (second result))))
               (values :ok
                       (first (second result))
                       (second (second result))))
              ((eq (first result) :abort)
               (values :abort
                       nil
                       (prin1-to-string result)))))))
    (error ()
      (values nil nil nil))))

(defun resolve-host-address (host)
  (handler-case
      (car (sb-bsd-sockets:host-ent-addresses
            (sb-bsd-sockets:get-host-by-name host)))
    (error (condition)
      (signal-runtime-error "Failed to resolve host ~A: ~A" host condition))))

(defun call-with-slynk-connection (host port thunk)
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket
                               :type :stream
                               :protocol :tcp)))
    (unwind-protect
         (handler-case
             (progn
               (sb-bsd-sockets:socket-connect socket (resolve-host-address host) port)
               (let ((stream (sb-bsd-sockets:socket-make-stream socket
                                                                :input t
                                                                :output t
                                                                :element-type '(unsigned-byte 8)
                                                                :buffering :none)))
                 (unwind-protect
                      (funcall thunk stream)
                   (close stream))))
           (error (condition)
             (signal-runtime-error
              "Failed to communicate with Slynk at ~A:~D: ~A"
              host
              port
              condition)))
      (sb-bsd-sockets:socket-close socket))))

(defun eval-with-slynk (host port form-string &key (package-name +default-package+))
  (let ((request (make-eval-request form-string package-name))
        (raw-frames '()))
    (call-with-slynk-connection
     host
     port
     (lambda (stream)
       (write-framed-message stream request)
       (loop
         for payload = (read-framed-message stream)
         do
            (push payload raw-frames)
            (multiple-value-bind (status output value)
                (parse-return-frame payload)
              (case status
                (:ok
                 (return-from eval-with-slynk
                   (values output value (nreverse raw-frames))))
                (:abort
                 (signal-runtime-error
                  "Slynk evaluation aborted: ~A~%Raw frames:~%~{~A~^~%~}"
                  value
                  (nreverse raw-frames))))))))
    (signal-runtime-error
     "Unable to parse Slynk response. Raw frames:~%~{~A~^~%~}"
     (nreverse raw-frames))))
