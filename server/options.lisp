(defpackage :lists-server.options
  (:use :cl :lists-server.utils)
  (:export *data-dir*))
(in-package :lists-server.options)

(defparameter *data-dir* "data")
