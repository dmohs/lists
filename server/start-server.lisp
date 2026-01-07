(load "main.lisp")
(setf lists-server.options:*data-dir* "/data")
(lists-server::start-server :tcp-port 8080)
