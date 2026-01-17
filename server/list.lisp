(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :lists.list)
    (defpackage :lists.list
      (:use :cl :sb-bsd-sockets
            :lists.challenge :lists.http :lists.req :lists.utils)
      (:local-nicknames (:verhoeff :lists.verhoeff)
                        (:storage :lists.storage)))))
(in-package :lists.list)

(defun random-list-id ()
  (let* ((list-id
          (string-join
           (mapcar
            (lambda (xs) (coerce xs 'string))
            (partition-n
             (let ((alphabet "0123456789"))
               (loop repeat 19
                     collect (char alphabet (random (length alphabet)))))
             4))
           "-"))
         (check-digit (verhoeff:check-digit list-id)))
    (format nil "~a~a" list-id check-digit)))
(export 'random-list-id)

(defun handle-create-list (req list-id)
  (let ((created? (storage:create-db list-id)))
    (declare (ignore created?))
    (finish-201-created (req-stream req))))
(export 'handle-create-list)

(defun handle-get-list (req list-id)
  (multiple-value-bind (l exists?) (storage:read-list list-id)
    (if exists?
        (finish-http-stream req :body (apply #'vector l) :encode :json)
        (finish-404-not-found req))))
(export 'handle-get-list)

(defun read-content-length (headers)
  (let ((cls (cdr (assoc "content-length" headers :test #'equalp))))
    (when cls (parse-integer cls :junk-allowed t))))

(defun read-http-stream (len stream)
  (let* ((str (make-string len)))
    (read-sequence str stream)
    str))

(defun http-read (len stream)
  (let* ((buf (make-array len :element-type '(unsigned-byte 8)))
         (len-read (read-sequence buf stream)))
    (format t "read ~a bytes~%" len-read)
    buf))

(defun decode-utf8 (octets &key (start 0) end)
  (sb-ext:octets-to-string
   octets
   :start start
   :end end
   :external-format :utf-8))

(defun intern-this-package (str)
  (intern (string-upcase str) (symbol-package 'intern-this-package)))

(defun read-json (req len)
  (handler-case
      (json:decode-json-from-string
       (decode-utf8 (http-read len (req-stream req))))
    (error (e)
      (values nil e))))
  
(defun read-changes (req len)
  (multiple-value-bind (x e) (read-json req len)
    (if e
        (values nil "JSON parsing failed")
        (if (and (consp x) (every (lambda (e) (and (consp e) (>= (length e) 2))) x))
            (values x nil)
            (values nil "JSON has an incorrect shape")))))
              
(defun read-list-http (headers stream)
  (mapcar #'(lambda (x)
	      (apply #'list
		     (intern (string-upcase (car x)) (symbol-package 'read-list-http))
		     (read-string (cadr x))
		     (cddr x)))
	  (json:decode-json-from-string
	   (read-http-stream (or (read-content-length headers) 0) stream))))
  
(defun apply-changes (list-id changes)
  (storage:with-open-list-db (db list-id)
    (let ((results '()))
      (dolist (op changes)
        (destructuring-bind (op-id label &rest args) op
          (push
           (case (string->keyword op-id)
             (:a (storage:add db label))
             (:s (apply #'storage:set-status db label args))
             (:u (storage:move-up db label))
             (:d (storage:move-down db label))
             (:x (storage:del db label))
             (otherwise (list op-id :e "Invalid operator")))
           results)))
      (nreverse results))))

(defun handle-post-list-changes (req list-id)
  (with-required-content-length (len 1000 req)
    (if (zerop len)
        (finish-400-bad-request req "Empty request body")      
        (with-request-timeout (req 3)
          (multiple-value-bind (changes estr) (read-changes req len)
            (if estr
                (finish-400-bad-request req estr)
                (let ((results (apply-changes list-id changes)))
                  (finish-http-stream req
                                      :status #'respond-201-created
                                      :body (apply #'vector results)
                                      :encode :json))))))))
(export 'handle-post-list-changes)

(defun handle-create-diff (req list-id)
  (let ((stored (storage:read-list list-id))
        (given (read-list-http (req-headers req) (req-stream req))))
    (finish-http-stream req
                        :status #'respond-201-created
                        :body (equal stored given)
                        :encode :json)))
(export 'handle-create-diff)

(defun handle-get-config (req list-id)
  (multiple-value-bind (c exists?) (storage:read-config list-id)
    (if exists?
        (finish-http-stream req :body c :encode :json)
        (finish-404-not-found req))))
(export 'handle-get-config)

(defun handle-post-config-values (req list-id)
  (handler-case
      (with-required-content-length (len 1000 req)
        (if (zerop len)
            (finish-400-bad-request req "Empty request body")      
            (let ((alist (json:decode-json-from-string
                          (decode-utf8
                           (http-read len (req-stream req))))))
              (format t "alist: ~s~%" alist)
              (dolist (x alist)
                (format t "x: ~s ~s~%" (car x) (cdr x)))
              (storage:write-config-values list-id alist)
              (finish-http-stream req :body alist :encode :json))))
    (json:json-syntax-error (e)
      (declare (ignore e))
      (finish-400-bad-request req "JSON syntax error parsing request body"))))
(export 'handle-post-config-values)
