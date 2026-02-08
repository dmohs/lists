(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :lists.options)
    (defpackage :lists.options
      (:use :cl))))
(in-package :lists.options)

(defparameter *data-dir* "data")
(export '*data-dir*)

(defparameter *sqlite3-cmd* (list "toolbox" "run" "sqlite3"))
(export '*sqlite3-cmd*)

(defparameter *log-requests* t)
(export '*log-requests*)

(defparameter *stack-traces* t)
(export '*stack-traces*)

(defparameter *thread-count* 1)
(export '*thread-count*)
