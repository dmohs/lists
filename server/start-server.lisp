(load "main.lisp")
(setf lists.options:*data-dir* "/data")
(setf lists.options:*sqlite3-cmd* (list "sqlite3"))
;; 3 threads per core, 4 cores
(setf lists.options:*thread-count* 8)
(setf lists.options:*log-requests* nil)
(setf lists.options:*stack-traces* t)
(lists.server:start-tcp-server 8080 :proxy-protocol :v2)
