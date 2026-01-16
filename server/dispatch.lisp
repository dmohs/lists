(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :lists.dispatch)
    (defpackage :lists.dispatch
      (:use :cl :sb-bsd-sockets
            :lists.challenge :lists.http :lists.list :lists.req :lists.utils)
      (:local-nicknames (:verhoeff :lists.verhoeff)))))
(in-package :lists.dispatch)

(defparameter *list-groups* '(5 4)) ; n groups of m digits each
(defparameter *group-sep* #\-)

(defun http-date ()
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time (get-universal-time))
    (format nil "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d"
            year month day hour min sec)))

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

(defun reject-pow (req reason)
  (if (eq :missing reason)
      (finish-401-unauthorized
       req :code :pow-missing :message "Missing PoW header.")
      (finish-401-unauthorized
       req :code :pow-invalid :message "Incorrect PoW value.")))

(defun dispatch-api-list-verb (req list-id verb)
  (flet ((method-p (method) (eq method (req-method req))))
    (cond
      ((string= "challenge" verb)
       (if (method-p :get)
           (handle-get-list-challenge req list-id)
           (finish-405-method-not-allowed req '(:get))))
      ((string= "changes" verb)
       (if (method-p :post)
           (handle-post-list-changes req list-id)
           (finish-405-method-not-allowed req '(:post))))
      ((string= "diff" verb)
       (if (method-p :post)
           (handle-create-diff req list-id)
           (finish-405-method-not-allowed req '(:post))))
      (t (finish-404-not-found req)))))

(defun parse-list-id (s)
  (when-let (groups (parse-groups s
                                  (car *list-groups*)
                                  (cadr *list-groups*)
                                  *group-sep*
                                  #'digit-char-p))
    (string-join groups "-")))

(defun verhoeff-valid-or-finish (req list-id)
  (if (verhoeff:valid-p list-id)
      t
      (let ((check-digit (verhoeff:check-digit
                          (subseq list-id 0 (1- (length list-id))))))
        (finish-400-bad-request
         req
         (format nil "Bad check digit ~a. Expected ~a."
                 (subseq list-id (1- (length list-id)))
                 check-digit)))))

(defun dispatch-api (req path-parts)
  (flet ((method-p (method) (eq method (req-method req))))
    (cond
      ((string= "lists" (car path-parts))
       (let ((list-id (parse-list-id (cadr path-parts))))
         (if list-id
             (when (verhoeff-valid-or-finish req list-id)
               (let ((list-verb (caddr path-parts)))
                 (if (null list-verb)
                     (multiple-value-bind (valid? reason)
                         (pow-valid-p (req-headers req) list-id)
                       (if valid?
                           (cond
                             ((method-p :get)
                              (handle-get-list req list-id))
                             ((method-p :post)
                              (handle-create-list req list-id))
                             (t (finish-405-method-not-allowed req '(:get :post))))
                           (reject-pow req reason)))
                     (dispatch-api-list-verb req list-id list-verb))))
             (finish-404-not-found req))))
      ((string= "random-list-id" (car path-parts))
       (finish-http-stream req :body (random-list-id)))
      (t (finish-404-not-found req)))))

(defun content-type-from-ext (pathname)
  (cond
    ((some #'(lambda (suffix) (string-ends-with-p pathname suffix)) '(".js" ".mjs"))
     "text/javascript")
    ((string-ends-with-p pathname ".css") "text/css")
    ((string-ends-with-p pathname ".ico") "image/x-icon")
    ((string-ends-with-p pathname ".html") "text/html")
    ((string-ends-with-p pathname ".svg") "image/svg+xml")
    (t "text/plain")))

(defun finish-http-with-file (req pathname &key (buffer-size 8192))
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

(defun dispatch-lists-endpoints (req path-parts)
  (if-let (list-id (parse-list-id (car path-parts)))
    (when (verhoeff-valid-or-finish req list-id)
      (if (eq :get (req-method req))
          (finish-http-with-file req "../webui/html/list.html")
          (finish-405-method-not-allowed req '(:get))))
    (finish-404-not-found req)))

(defun dispatch-static (req file-path-rel)
    (if (eq :get (req-method req))
        (let ((pathname (format nil "../webui/~a" file-path-rel)))
          (if (probe-file pathname)
              (finish-http-with-file req pathname)
              (finish-404-not-found req)))
        (finish-405-method-not-allowed req '(:get))))
    
(defun dispatch (req)
  (let* ((parts (string-split
                 (normalize-path
                  (decode-url (req-full-path req))) :split-ch #\/))
         (root (car parts)))
    ;; (format t "parts: ~s~%" parts)
    (cond
      ((string= "api" root) (dispatch-api req (cdr parts)))
      ((string= "lists" root) (dispatch-lists-endpoints req (cdr parts)))
      ((string= "favicon.ico" root) (dispatch-static req "img/favicon.ico"))
      ((string= "static" root) (dispatch-static req (string-join (cdr parts) "/")))
      ((string= "time" root) (finish-200-text (req-stream req) (http-date)))
      ((null root) (dispatch-static req "html/index.html"))
      (t (finish-404-not-found req)))))

(defun handle-request (req-id stream)
  (if-let (line (read-line-octets stream))
      (multiple-value-bind (method path version) (parse-request-line line)
        (let* ((req (make-req :id req-id
                              :method method :full-path path :http-version version
                              :headers (read-headers stream)
                              :stream stream)))
          (format t "~a: ~a ~a~%" req-id method path)
          ;; (req-log req "headers: ~a" (req-headers req))
          (dispatch req)))
    (format t "~a: Empty request.~%" req-id)))
(export 'handle-request)
