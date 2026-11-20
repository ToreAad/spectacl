(require :asdf)
(asdf:load-system "spectacl")
(asdf:load-system "slynk")

(spectacl:start-dev)

;; SPECTACL_PORT selects the port, as it does for the client.
(defparameter cl-user::*dev-slynk-port*
  (let ((value (uiop:getenv "SPECTACL_PORT")))
    (if (and value (plusp (length value)))
        (parse-integer value)
        4005)))

(slynk:create-server :port cl-user::*dev-slynk-port* :dont-close t)
(format t "Slynk listening on localhost:~D~%" cl-user::*dev-slynk-port*)
(finish-output)

(loop (sleep 3600))
