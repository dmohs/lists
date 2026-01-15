(load "main.lisp")
(setf lists.options:*data-dir* "/data")
(lists.server:start-tcp-server 8080 :proxy-protocol :v2)
