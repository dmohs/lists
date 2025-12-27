(defpackage :lists-server
  (:use :cl :sb-bsd-sockets :lists-server.utils)
  (:local-nicknames (:verhoeff :lists-server.verhoeff)
                    (:data :lists-server.data)))
