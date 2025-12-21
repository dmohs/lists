(defpackage :lists-server
  (:use :cl :sb-bsd-sockets)
  (:export :start-server))
(in-package :lists-server)

(defun http-date ()
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time (get-universal-time))
    (format nil "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d"
            year month day hour min sec)))

(defun handle-request (stream)
  (let ((request-line (read-line stream nil))
	(raw-headers nil))
    (format t "request line: ~a~%" request-line)
    ;; Drain remaining headers
    (loop for line = (string-right-trim '(#\Return) (read-line stream nil))
	  while (and line (not (string= line "")))
	  do (push line raw-headers))
    (format t "headers: ")
    (pprint (nreverse raw-headers))
    (format t "~%")
    (let* ((body (http-date))
           (response
            (format nil
                    "HTTP/1.1 200 OK~%~
                     Content-Type: text/plain~%~
                     Content-Length: ~d~%~
                     Connection: close~%~%~
                     ~a"
                    (length body) body)))
      (write-string response stream)
      (finish-output stream))))

(defun start-server (&key (port 8080))
  (let* ((socket (make-instance 'inet-socket
				:type :stream
				:protocol :tcp)))
    (setf (sockopt-reuse-address socket) t)
    (socket-bind socket #(0 0 0 0) port)
    (socket-listen socket 5)
    (format t "Listening on http://localhost:~d/~%" port)
    (loop
     (multiple-value-bind (client client-address) (socket-accept socket)
       (declare (ignore client-address))
       (let ((stream (socket-make-stream client
					 :input t
					 :output t
					 :buffering :none)))
	 (unwind-protect
	      (handle-request stream)
	   (close stream)))))))

;; (lists-server:start-server :port 8080)
;;
;; Then visit:
;; http://localhost:8080/time
