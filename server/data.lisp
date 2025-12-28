(defpackage :lists-server.data
  (:use :cl)
  ;; (:local-nicknames (:ls :lists-server))
  (:export lists))
(in-package :lists-server.data)

(defvar status
  '((0 :unchecked)
    (1 :checked)
    (2 :pending-deletion)))

(defvar list-a ; status order label(id)
  '((0 0.01 "Yogurt drinks")
    (0 0.02 "Diapers")
    (0 0.03 "Bay leaves")))

(defvar lists
  (list (cons "1111-2222-3333-4444-5555" list-a)))

(defvar operation
  '((0 :add)
    (1 :set-status)
    (2 :set-order)
    (3 :delete)))
  
(defvar operations-example
  '((0 "Tomatoes")
    (2 "Butter" 0.05)
    (1 "Butter" 0)
    (1 "Sugar" 1)))
