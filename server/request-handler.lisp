(in-package :lists-server)

(defparameter *request-handlers* '())

(defun add-handler (f)
  (setf *request-handlers* (append *request-handlers* (list f))))

(defun http-date ()
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time (get-universal-time))
    (format nil "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d"
            year month day hour min sec)))

(defun handle-get-time (req)
  (when (string= "/time" (req-path req))
    (if (eq :get (req-method req))
	(finish-200-text (req-stream req) (http-date))
	(finish-405-method-not-allowed (req-stream req)))))
(add-handler #'handle-get-time)

(defun dispatch (req)
  (dolist (h *request-handlers*)
    (when (funcall h req)
	(return-from dispatch)))
  (finish-404-not-found req))

(defun parse-request-line (line)
  (destructuring-bind (method path version)
      (string-split line :split-ch #\Space)
    (values (intern (string-upcase method) :keyword) path version)))

(defun read-headers (stream)
    (let ((headers-acc nil))
      (loop for line = (string-right-trim '(#\Return) (read-line-octets stream))
	    while (and line (not (string= line "")))
	    do (push (split-header line) headers-acc))
      (nreverse headers-acc)))

(defun ipv4-octets-to-string (octets)
  (format nil "~d.~d.~d.~d"
          (aref octets 0)
          (aref octets 1)
          (aref octets 2)
          (aref octets 3)))

(defun handle-request (req-id client-address stream)
  (if-let (line (read-line-octets stream))
      (multiple-value-bind (method path version) (parse-request-line line)
        (let* ((req (make-req :id req-id
                              :method method :full-path path :http-version version
                              :headers (read-headers stream)
                              :stream stream :client-address client-address))
               (ip (or (cdr (assoc "X-Forwarded-For" (req-headers req) :test #'equalp))
                       (when client-address (ipv4-octets-to-string client-address)))))
            (format t "~a: ~a ~a ~a~%" req-id ip method path)
            ;; (req-log req "headers: ~a" (req-headers req))
            (restart-case
                (dispatch req)
              (continue ()
                (req-log req "ERROR")
                nil))))
    (format t "~a: Empty request.~%" req-id)))
