(in-package :lists-server)

(defun pow-valid-p (headers list-id)
  (let ((pow (cdr (assoc "PoW" headers :test #'equalp))))
    (if (not pow)
        (values nil :missing)
        (if (and
             (not (string= "invalid" pow)) ; allow for testing
             (challenge-response-suffix-valid-p list-id pow))
            (values t nil)
            (values nil :invalid)))))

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

(defun handle-create-list (req list-id)
  (let ((created? (storage:create-db list-id)))
    (declare (ignore created?))
    (finish-201-created (req-stream req))))

(defun handle-get-list (req list-id)
  (multiple-value-bind (l exists?) (storage:read-list list-id)
    (if exists?
        (finish-http-stream (req-stream req) :body (apply #'vector l)
                            :encode :json)
        (finish-404-not-found req))))

(defun read-content-length (headers)
  (let ((cls (cdr (assoc "content-length" headers :test #'equalp))))
    (when cls (parse-integer cls :junk-allowed t))))

(defun read-http-stream (len stream)
  (let* ((str (make-string len)))
    (read-sequence str stream)
    str))

(defun http-read (len stream)
  (let ((buf (make-array len :element-type '(unsigned-byte 8))))
    (read-sequence buf stream)
    buf))

(defun decode-utf8 (octets &key (start 0) end)
  (sb-ext:octets-to-string
   octets
   :start start
   :end end
   :external-format :utf-8))

(defun intern-this-package (str)
  (intern (string-upcase str) (symbol-package 'intern-this-package)))

(defun read-changes (headers stream)
  (handler-case
      (mapcar #'(lambda (change)
                  (apply #'list (intern-this-package (car change)) (cdr change)))
              (json:decode-json-from-string
               (decode-utf8
                (http-read (or (read-content-length headers) 0) stream))))
    (json:json-syntax-error (e)
      (declare (ignore e))
      (values nil (format nil "JSON syntax error parsing request body")))))
              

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
           (case op-id
             (a (storage:add db label))
             (s (apply #'storage:set-status db label args))
             (u (storage:move-up db label))
             (d (storage:move-down db label))
             (x (storage:del db label)))
           results)))
      (nreverse results))))

(defun handle-post-list-changes (req list-id)
  (multiple-value-bind
        (changes estr) (read-changes (req-headers req) (req-stream req))
    (if estr
        (finish-400-bad-request req estr)
        (let ((results (apply-changes list-id changes)))
          (finish-http-stream (req-stream req)
                              :status #'respond-201-created
                              :body (apply #'vector results)
                              :encode :json)))))

(defun handle-create-diff (req list-id)
  (let ((stored (storage:read-list list-id))
        (given (read-list-http (req-headers req) (req-stream req))))
    (finish-http-stream (req-stream req)
                        :status #'respond-201-created
                        :body (equal stored given)
                        :encode :json)))
