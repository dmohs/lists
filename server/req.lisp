(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :lists.req)
    (defpackage :lists.req
      (:use :cl)
      (:export make-req
               req-id req-method req-full-path req-headers req-stream
               req-http-version req-path-index))))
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

(defun req-content-length (req)
  (let ((cls (cdr (assoc "content-length" (req-headers req) :test #'equalp))))
    (when cls (parse-integer cls :junk-allowed t))))
(export 'req-content-length)
