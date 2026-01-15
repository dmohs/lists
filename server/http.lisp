(defpackage :lists.http
  (:use :cl :lists.req :lists.utils))
(in-package :lists.http)

(defun http-write-str (stream str)
  "Chat GPT."
  (let* ((len (length str))
         (buf (make-array len :element-type '(unsigned-byte 8))))
    (dotimes (i len)
      (setf (aref buf i) (char-code (char str i))))
    (write-sequence buf stream)))
(export 'http-write-str)

(defun http-write-ln (stream str)
  (http-write-str stream str)
  (write-byte 13 stream)
  (write-byte 10 stream))
(export 'http-write-ln)

(defun split-header (header)
  (let ((pos (position #\: header)))
    (and pos
         (cons (subseq header 0 pos)
               (string-left-trim " " (subseq header (1+ pos)))))))
(export 'split-header)

(defun http-respond (stream status message)
  (http-write-ln stream (format nil "HTTP/1.1 ~a ~a" status message)))
(export 'http-respond)

(defun respond-200-ok (stream)
  (http-respond stream 200 "OK"))
(export 'respond-200-ok)

(defun respond-201-created (stream)
  (http-respond stream 201 "Created"))
(export 'respond-201-created)

(defun respond-400-bad-request (stream)
  (http-respond stream 400 "Bad Request"))
(export 'respond-400-bad-request)

(defun respond-401-unauthorized (stream)
  (http-respond stream 401 "Unauthorized"))
(export 'respond-401-unauthorized)

(defun respond-404-not-found (stream)
  (http-respond stream 404 "Not Found"))
(export 'respond-404-not-found)

(defun respond-405-method-not-allowed (stream)
  (http-respond stream 405 "Method Not Allowed"))
(export 'respond-405-method-not-allowed)

(defun h-allow (stream methods)
  (http-write-ln stream (format nil "allow: ~a" methods)))
(export 'h-allow)

(defun h-text/html (stream)
  (http-write-ln stream "content-type: text/html; charset=utf-8"))
(export 'h-text/html)
  
(defun h-text/javascript (stream)
  (http-write-ln stream "content-type: text/javascript; charset=utf-8"))
(export 'h-text/javascript)

(defun h-text/plain (stream)
  (http-write-ln stream "content-type: text/plain; charset=utf-8"))
(export 'h-text/plain)

(defun h-content-length (stream l)
  (http-write-ln stream (format nil "content-length: ~d" l)))
(export 'h-content-length)

(defun h-close (stream)
  (http-write-ln stream "connection: close"))
(export 'h-close)

(defun h-error-code (stream code)
  (http-write-ln stream (format nil "error-code: ~(~a~)" code)))

(defun h-end (stream)
  (http-write-ln stream ""))
(export 'h-end)

(defun finish-http-stream (req &key (status #'respond-200-ok)
                                    body encode)
  (let ((body (case encode
                (:json (json:encode-json-to-string body))
                (:lisp (with-output-to-string (s)
                         (pprint body s)
                         (write-char #\Newline s)))
                (t body))))
    (req-log req "~a ~a (~a bytes)" status encode (length body))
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
               (http-write-str s body))))
      (->! (req-stream req) respond-200-ok
           maybe-content-type
           maybe-content-length
           h-close
           h-end
           maybe-write-body
           finish-output))))
(export 'finish-http-stream)

(defun finish-200-text (stream body)
  (->! stream respond-200-ok
       h-text/plain
       (h-content-length (length body))
       h-close
       h-end
       (http-write-str body)
       finish-output))
(export 'finish-200-text)

(defun finish-201-created (stream)
  (->! stream respond-201-created
       h-close
       h-end
       finish-output))
(export 'finish-201-created)

(defun finish-400-bad-request (req message)
  (req-log req "400 Bad request: ~a" message)
  (->! (req-stream req) respond-400-bad-request
       h-text/plain
       (h-content-length (length message))
       h-close
       h-end
       (http-write-str message)
       finish-output))
(export 'finish-400-bad-request)

(defun finish-401-unauthorized (req &key code (message "Unauthorized."))
  (req-log req "401 ~a (~a)" message code)
  (flet ((maybe-code (s) (when code (h-error-code s code))))
    (->! (req-stream req) respond-401-unauthorized
         h-text/plain
         (h-content-length (length message))
         maybe-code
         h-close
         h-end
         (http-write-str message)
         finish-output)))
(export 'finish-401-unauthorized)

(defun finish-404-not-found (req)
  (req-log req "404 Not found")
  (let ((body "Not found"))
    (->! (req-stream req)
	 respond-404-not-found
	 h-text/plain
	 (h-content-length (length body))
	 h-close
	 h-end
	 (http-write-str body)
	 finish-output)))
(export 'finish-404-not-found)

(defun finish-405-method-not-allowed (req methods)
  (let ((body "Method not allowed"))
    (->! (req-stream req)
	 respond-405-method-not-allowed
	 h-text/plain
	 (h-content-length (length body))
   (h-allow methods)
	 h-close
	 h-end
	 (http-write-str body)
	 finish-output)))
(export 'finish-405-method-not-allowed)
