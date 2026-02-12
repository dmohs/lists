(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :lists.http)
    (defpackage :lists.http
      (:use :cl :lists.metrics :lists.req :lists.utils))))
(in-package :lists.http)

(defun http-write-seq (stream seq)
  (write-sequence seq stream))
(export 'http-write-seq)

(defun http-write-str (stream str)
  (write-sequence (str->octets str) stream))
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
  (count! +response-200+)
  (http-respond stream 200 "OK"))
(export 'respond-200-ok)

(defun respond-201-created (stream)
  (count! +response-201+)
  (http-respond stream 201 "Created"))
(export 'respond-201-created)

(defun respond-204-no-content (stream)
  (count! +response-204+)
  (http-respond stream 204 "No Content"))
(export 'respond-204-no-content)

(defun respond-301-moved-permanently (stream)
  (count! +response-301+)
  (http-respond stream 301 "Moved Permanently"))
(export 'respond-301-moved-permanently)

(defun respond-400-bad-request (stream)
  (count! +response-400+)
  (http-respond stream 400 "Bad Request"))
(export 'respond-400-bad-request)

(defun respond-401-unauthorized (stream)
  (count! +response-401+)
  (http-respond stream 401 "Unauthorized"))
(export 'respond-401-unauthorized)

(defun respond-404-not-found (stream)
  (count! +response-404+)
  (http-respond stream 404 "Not Found"))
(export 'respond-404-not-found)

(defun respond-405-method-not-allowed (stream)
  (count! +response-405+)
  (http-respond stream 405 "Method Not Allowed"))
(export 'respond-405-method-not-allowed)

(defun respond-500-internal-server-error (stream)
  (count! +response-500+)
  (http-respond stream 500 "Internal Server Error"))
(export 'respond-500-internal-server-error)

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

(defun h-location (stream location)
  (http-write-ln stream (format nil "location: ~a" location)))
(export 'h-location)

(defun h-close (stream)
  (http-write-ln stream "connection: close"))
(export 'h-close)

(defun h-error-code (stream code)
  (http-write-ln stream (format nil "error-code: ~(~a~)" code)))

(defun h-end (stream)
  (http-write-ln stream ""))
(export 'h-end)

(defun finish-200-ok (req)
  (req-log req "200 OK")
  (->! (req-stream req) respond-200-ok
       h-close
       h-end
       finish-output))
(export 'finish-200-ok)

(defun finish-200-text (req body)
  (let ((octets (str->octets body)))
    (req-log req "200 OK (~a bytes [text/plain])" (length octets))
    (->! (req-stream req) respond-200-ok
         h-text/plain
         (h-content-length (length octets))
         h-close
         h-end
         (http-write-seq octets)
         finish-output)))
(export 'finish-200-text)

(defun finish-201-created (req)
  (req-log req "201 Created")
  (->! (req-stream req) respond-201-created
       h-close
       h-end
       finish-output))
(export 'finish-201-created)

(defun finish-301-moved-permanently (req location)
  (req-log req "301 Moved Permanently")
  (->! (req-stream req) respond-301-moved-permanently
       (h-location location)
       h-close
       h-end
       finish-output))
(export 'finish-301-moved-permanently)

(defun finish-400-bad-request (req message)
  (req-log req "400 Bad request: ~a" message)
  (let ((octets (str->octets message)))
    (->! (req-stream req) respond-400-bad-request
         h-text/plain
         (h-content-length (length octets))
         h-close
         h-end
         (http-write-seq octets)
         finish-output)))
(export 'finish-400-bad-request)

(defun finish-401-unauthorized (req &key code (message "Unauthorized"))
  (req-log req "401 ~a (~a)" message code)
  (let ((octets (str->octets message)))
    (flet ((maybe-code (s) (when code (h-error-code s code))))
      (->! (req-stream req) respond-401-unauthorized
           h-text/plain
           (h-content-length (length octets))
           maybe-code
           h-close
           h-end
           (http-write-seq octets)
           finish-output))))
(export 'finish-401-unauthorized)

(defun finish-404-not-found (req)
  (req-log req "404 Not found")
  (let ((octets (str->octets "Not found")))
    (->! (req-stream req)
         respond-404-not-found
         h-text/plain
         (h-content-length (length octets))
         h-close
         h-end
         (http-write-seq octets)
         finish-output)))
(export 'finish-404-not-found)

(defun finish-405-method-not-allowed (req methods)
  (req-log req "405 Method Not Allowed")
  (let* ((octets (str->octets "Method not allowed"))
         (allowed-methods (string-join (mapcar #'symbol-name methods) ", ")))
    (->! (req-stream req)
         respond-405-method-not-allowed
         h-text/plain
         (h-content-length (length octets))
         (h-allow allowed-methods)
         h-close
         h-end
         (http-write-seq octets)
	 finish-output)))
(export 'finish-405-method-not-allowed)

(defun finish-408-request-timeout (req seconds-waited)
  (count! +response-408+)
  (req-log req "408 Request Timeout")
  (let ((octets (str->octets (format nil "Request timed out after ~a seconds."
                                     seconds-waited))))
    (->! (req-stream req)
         (http-respond 408 "Request Timeout")
         h-text/plain
         (h-content-length (length octets))
         h-close
         h-end
         (http-write-seq octets)
         finish-output)))
(export 'finish-408-request-timeout)

(defun finish-411-length-required (req)
  (count! +response-411+)
  (req-log req "411 Length Required")
  (let ((octets (str->octets "Missing or invalid Content-Length header.")))
    (->! (req-stream req)
         (http-respond 411 "Length Required")
         h-text/plain
         (h-content-length (length octets))
         h-close
         h-end
         (http-write-seq octets)
         finish-output)))
(export 'finish-411-length-required)

(defun finish-413-content-too-large (req max-allowed-bytes)
  (count! +response-413+)
  (req-log req "413 Content Too Large")
  (let ((octets (str->octets
                 (format nil "Request body too large. Maximum size is ~a bytes."
                         max-allowed-bytes))))
    (->! (req-stream req)
         (http-respond 413 "Content Too Large")
         h-text/plain
         (h-content-length (length octets))
         h-close
         h-end
         (http-write-seq octets)
         finish-output)))
(export 'finish-413-content-too-large)

(defun finish-500-internal-server-error (stream)
  (let ((octets (str->octets "Server error. Sorry about that.")))
    (->! stream
         respond-500-internal-server-error
         h-text/plain
         (h-content-length (length octets))
         h-close
         h-end
         (http-write-seq octets)
         finish-output)))
(export 'finish-500-internal-server-error)

(defun finish-http-stream (req &key (status #'respond-200-ok)
                                    body encode)
  (let* ((body (case encode
                 (:json (json-encode body))
                 (:lisp (with-output-to-string (s)
                          (pprint body s)
                          (write-char #\Newline s)))
                 (t body)))
         (octets (when body (str->octets body))))
    (req-log req "~a ~a (~a bytes)" status encode (length octets))
    (flet ((finish-status (s) (funcall status s))
           (maybe-content-type (s)
             (when body
               (case encode
                 (:json (h-text/javascript s))
                 (:lisp (h-text/plain s))
                 (t (h-text/plain s)))))
           (maybe-content-length (s)
             (when body
               (h-content-length s (length octets))))
           (maybe-write-body (s)
             (when body
               (http-write-seq s octets))))
      (->! (req-stream req)
           finish-status
           maybe-content-type
           maybe-content-length
           h-close
           h-end
           maybe-write-body
           finish-output))))
(export 'finish-http-stream)

(defun content-type-from-ext (pathname)
  (cond
    ((some #'(lambda (suffix) (string-ends-with-p pathname suffix)) '(".js" ".mjs"))
     "text/javascript")
    ((string-ends-with-p pathname ".css") "text/css")
    ((string-ends-with-p pathname ".ico") "image/x-icon")
    ((string-ends-with-p pathname ".html") "text/html")
    ((string-ends-with-p pathname ".svg") "image/svg+xml")
    ((string-ends-with-p pathname ".json") "application/json")
    (t "text/plain")))
(export 'content-type-from-ext)

(defun finish-with-file (req pathname &key (buffer-size 8192))
  "Chat GPT. Copy PATHNAME to STREAM efficiently. Suitable for sockets or file streams."
  (let ((etype '(unsigned-byte 8)))
    (with-open-file (in pathname
                        :direction :input
                        :element-type etype)
      (let ((len (file-length in)))
        (->! (req-stream req) respond-200-ok
             (http-write-ln (format nil "content-type: ~a; charset=utf-8"
                                    (content-type-from-ext pathname)))
             (h-content-length len)
             h-close
             h-end)
        (let ((buffer (make-array buffer-size :element-type etype)))
          (loop for count = (read-sequence buffer in)
                while (> count 0)
                do (write-sequence buffer (req-stream req) :end count)))
        (req-log req "~a: ~a bytes" pathname len))))
  (finish-output (req-stream req)))
(export 'finish-with-file)

(defmacro with-methods ((req) &body clauses)
  (let ((m (gensym "METHOD"))
        (methods (mapcar #'car clauses)))
    `(let ((,m (req-method ,req)))
       (cond
         ,@(mapcar (lambda (clause)
                     `((eq ,m ,(car clause)) ,@(cdr clause)))
                   clauses)
         (t (finish-405-method-not-allowed ,req ',methods))))))
(export 'with-methods)

(defmacro with-required-content-length ((len-var max-len req) &body body)
  `(let ((len-str (cdr (assoc "content-length" (req-headers ,req) :test #'equalp))))
     (if (null len-str)
         (finish-411-length-required ,req)
         (let ((,len-var (parse-integer len-str :junk-allowed t)))
           (if (> ,len-var ,max-len)
               (finish-413-content-too-large ,req ,max-len)
               (progn ,@body))))))
(export 'with-required-content-length)

(defun http-read (len stream)
  (let* ((buf (make-array len :element-type '(unsigned-byte 8)))
         (len-read (read-sequence buf stream)))
    (decode-utf8 buf :end len-read)))

(defmacro with-request-timeout ((req seconds) &body body)
  `(handler-case
       (sb-sys:with-deadline (:seconds ,seconds)
         ,@body)
     (sb-sys:deadline-timeout ()
       (finish-408-request-timeout ,req ,seconds))))
(export 'with-request-timeout)

(defmacro with-json-body ((req max-len obj) &body body)
  (let ((len '#:len))
  `(with-required-content-length (,len ,max-len ,req)
     (if (zerop ,len)
        (finish-400-bad-request ,req "Empty request body") 
        (let ((,obj
               (handler-case
                   (json-parse (http-read ,len (req-stream ,req)))
                 (error (e)
                   ;; If we want to be more specific:
                   ;; (format t "~s ~a~%" (type-of e) e)
                   (finish-400-bad-request ,req "Failed to parse JSON")
                   e))))
          ,@body)))))
(export 'with-json-body)
