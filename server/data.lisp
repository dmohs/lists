(defpackage :lists-server.data
  (:use :cl)
  ;; (:local-nicknames (:ls :lists-server))
  (:export lists))
(in-package :lists-server.data)

(defvar list-a
  '((0 "Yogurt drinks")
    (0 "Diapers")
    (0 "Bay leaves")))

(defvar lists
  (list (cons "1111-2222-3333-4444-5555" list-a)))
