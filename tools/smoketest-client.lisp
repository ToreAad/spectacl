(require :asdf)
(asdf:load-system "spectacl")

(defparameter *smoketest-host*
  (or (uiop:getenv "spectacl_SMOKETEST_HOST")
      "localhost"))

(defparameter *smoketest-port*
  (parse-integer
   (or (uiop:getenv "spectacl_SMOKETEST_PORT")
       "4005")))

(defun smoke-value-ok-p (value)
  (and (plusp (length value))
       (char= (char value 0) #\3)
       (or (= (length value) 1)
           (char= (char value 1) #\Space))))

(multiple-value-bind (output value raw-frames)
    (spectacl::eval-with-slynk *smoketest-host* *smoketest-port* "(+ 1 2)")
  (unless (string= output "")
    (format *error-output* "Unexpected output: ~S~%" output)
    (sb-ext:exit :code 1))
  (unless (smoke-value-ok-p value)
    (format *error-output* "Unexpected value: ~S~%" value)
    (sb-ext:exit :code 1))
  (unless (and (listp raw-frames) raw-frames)
    (format *error-output* "Expected at least one raw frame, got: ~S~%" raw-frames)
    (sb-ext:exit :code 1))
  (format t "Smoke test value: ~A from ~A:~D~%" value *smoketest-host* *smoketest-port*)
  (finish-output))

(sb-ext:exit :code 0)
