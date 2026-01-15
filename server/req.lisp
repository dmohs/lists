(defpackage :lists.req
  (:use :cl)
  (:export make-req
           req-id req-method req-full-path req-headers req-stream
           req-http-version req-path-index))
(in-package :lists.req)

(defstruct req
  id
  method
  full-path
  headers
  stream
  http-version
  (path-index 0))

(defun req-path (req)
  (subseq (req-full-path req)
          (req-path-index req)))
(export 'req-path)

(defun advance-path-index (req offset)
  (let ((new-req (copy-req req)))
    (incf (req-path-index new-req) offset)
    new-req))

(defun req-log (req &rest format-args)
  (format t "~a: " (req-id req))
  (apply #'format t format-args)
  (format t "~%"))
(export 'req-log)

