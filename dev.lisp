(require :asdf)
(asdf:load-system "spelunk")
(asdf:load-system "slynk")

(spelunk:start-dev)

(slynk:create-server :port 4005 :dont-close t)
(format t "Slynk listening on localhost:4005~%")
(finish-output)

(loop (sleep 3600))
