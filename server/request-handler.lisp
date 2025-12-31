(in-package :lists-server)

(defparameter *request-handlers* '())

(defun add-handler (f)
  (setf *request-handlers* (append *request-handlers* (list f))))

(defun http-date ()
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time (get-universal-time))
    (format nil "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d"
            year month day hour min sec)))

(defun handle-get-time (method path headers stream)
  (declare (ignore headers))
  (when (string= "/time" path)
    (if (eq :get method)
	(finish-200-text stream (http-date))
	(finish-405-method-not-allowed stream))))
(add-handler #'handle-get-time)

(defun dispatch (method path headers stream)
  (dolist (h *request-handlers*)
    (when (funcall h method path headers stream)
	(return-from dispatch)))
  (finish-404-not-found stream))

(defun parse-request-line (line)
  (destructuring-bind (method path version)
      (string-split line :split-ch #\Space)
    (values (intern (string-upcase method) :keyword) path version)))

(defun handle-request (req-id stream)
  (multiple-value-bind
	(method path version) (parse-request-line (read-line stream nil))
    (declare (ignore version))
    (let ((headers-acc nil))
      (format t "~a: ~a ~a~%" req-id method path)
      (loop for line = (string-right-trim '(#\Return) (read-line stream nil))
	    while (and line (not (string= line "")))
	    do (push (split-header line) headers-acc))
      (let ((headers (nreverse headers-acc)))
	(dispatch method path headers stream)))))
