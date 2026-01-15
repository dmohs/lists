(load "main.lisp")
(setf lists.options:*data-dir* "/data")
(setf lists.options:*sqlite3-cmd* (list "sqlite3"))
(lists.server:start-tcp-server 8080 :proxy-protocol :v2)
