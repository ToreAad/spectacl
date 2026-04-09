(require :asdf)
(asdf:load-system "spectacl")
(asdf:load-system "slynk")

(spectacl:start-dev)

(slynk:create-server :port 4005 :dont-close t)
(format t "Slynk listening on localhost:4005~%")
(finish-output)

(loop (sleep 3600))
