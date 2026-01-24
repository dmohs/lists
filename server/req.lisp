(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :lists.req)
    (defpackage :lists.req
      (:use :cl :lists.options)
      (:export make-req
               req-id req-method req-path req-headers req-stream
               req-http-version))))
(in-package :lists.req)

(defstruct req
  id
  method
  path
  headers
  stream
  http-version)

(defun req-log (req &rest format-args)
  (when *log-requests*
    (format t "~a: " (req-id req))
    (apply #'format t format-args)
    (format t "~%")))
(export 'req-log)

(defun req-content-length (req)
  (let ((cls (cdr (assoc "content-length" (req-headers req) :test #'equalp))))
    (when cls (parse-integer cls :junk-allowed t))))
(export 'req-content-length)
