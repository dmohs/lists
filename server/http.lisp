(in-package :lists-server)

(defun split-header (header)
  (let ((pos (position #\: header)))
    (and pos
         (cons (subseq header 0 pos)
               (string-left-trim " " (subseq header (1+ pos)))))))

(defun http-respond (stream status message)
  (write-string (format nil "HTTP/1.1 ~a ~a~%" status message) stream))

(defun respond-200-ok (stream)
  (http-respond stream 200 "OK"))

(defun respond-201-created (stream)
  (http-respond stream 201 "Created"))

(defun respond-400-bad-request (stream)
  (http-respond stream 400 "Bad Request"))

(defun respond-401-unauthorized (stream)
  (http-respond stream 401 "Unauthorized"))

(defun respond-404-not-found (stream)
  (write-str stream (format nil "HTTP/1.1 404 NOT FOUND~%")))

(defun respond-405-method-not-allowed (stream)
  (write-str stream (format nil "HTTP/1.1 405 METHOD NOT ALLOWED~%")))

(defun h-text/html (stream)
  (write-str stream (format nil "content-type: text/html~%")))
  
(defun h-text/javascript (stream)
  (write-str stream (format nil "content-type: text/javascript~%")))

(defun h-text/plain (stream)
  (write-str stream (format nil "content-type: text/plain~%")))

(defun h-content-length (stream l)
  (write-str stream (format nil "content-length: ~d~%" l)))

(defun h-close (stream)
  (write-str stream (format nil "connection: close~%")))

(defun h-end (stream)
  (write-str stream (format nil "~%")))

(defun finish-http-stream (stream &key (status #'respond-200-ok)
                                    body encode)
  (let ((body (case encode
                (:json (json:encode-json-to-string body))
                (:lisp (with-output-to-string (s)
                         (pprint body s)
                         (write-char #\Newline s)))
                (t body))))
    (flet ((finish-status (s) (funcall status s))
           (maybe-content-type (s)
             (when body
               (case encode
                 (:json (h-text/javascript s))
                 (:lisp (h-text/plain s))
                 (t (h-text/plain s)))))
           (maybe-content-length (s)
             (when body
               (h-content-length s (length body))))
           (maybe-write-body (s)
             (when body
               (write-str s body))))
      (->! stream respond-200-ok
           maybe-content-type
           maybe-content-length
           h-close
           h-end
           maybe-write-body
           finish-output))))

(defun finish-200-text (stream body)
  (->! stream respond-200-ok
       h-text/plain
       (h-content-length (length body))
       h-close
       h-end
       (write-str body)
       finish-output))

(defun finish-200-json (stream obj)
  (let ((json (json:encode-json-to-string obj)))
    (->! stream respond-200-ok
	 h-text/javascript
	 (h-content-length (1+ (length json)))
	 h-close
	 h-end
	 (write-str json)
	 (write-ch #\Newline)
	 finish-output)))
  
(defun finish-200-lisp (stream obj)
  (let ((edn (with-output-to-string (s) (pprint obj s))))
    (->! stream respond-200-ok
	 h-text/plain
	 (h-content-length (length edn))
	 h-close
	 h-end
	 (write-str edn)
	 finish-output)))

(defun finish-201-created (stream)
  (->! stream respond-201-created
       h-close
       h-end
       finish-output))

(defun finish-400-bad-request (req message)
  (req-log req "400 Bad request: ~a" message)
  (->! (req-stream req) respond-400-bad-request
       h-text/plain
       (h-content-length (length message))
       h-close
       h-end
       (write-str message)
       finish-output))

(defun finish-401-unauthorized (stream &optional (message "Unauthorized."))
  (->! stream respond-401-unauthorized
       h-text/plain
       (h-content-length (length message))
       h-close
       h-end
       (write-str message)
       finish-output))

(defun finish-404-not-found (req)
  (req-log req "404 Not found")
  (let ((body "Not found"))
    (->! (req-stream req)
	 respond-404-not-found
	 h-text/plain
	 (h-content-length (length body))
	 h-close
	 h-end
	 (write-str body)
	 finish-output)))

(defun finish-405-method-not-allowed (stream)
  (let ((body "Method not allowed"))
    (->! stream
	 respond-405-method-not-allowed
	 h-text/plain
	 (h-content-length (length body))
	 h-close
	 h-end
	 (write-str body)
	 finish-output)))
