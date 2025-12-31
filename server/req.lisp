(in-package :lists-server)

(defstruct req
  id
  method
  full-path
  headers
  stream
  http-version
  client-address
  (path-index 0))

(defun req-path (req)
  (subseq (req-full-path req)
          (req-path-index req)))

(defun advance-path-index (req offset)
  (let ((new-req (copy-req req)))
    (incf (req-path-index new-req) offset)
    new-req))

(defun req-log (req &rest format-args)
  (format t "~a: " (req-id req))
  (apply #'format t format-args)
  (format t "~%"))

