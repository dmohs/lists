(in-package :lists-server)

(defparameter *list-groups* '(5 4)) ; n groups of m digits each
(defparameter *group-sep* #\-)
(defparameter nls (format nil "~%"))

(defun sep-count ()
  (1- (car *list-groups*)))

(defun list-id-length ()
  (let ((n (car *list-groups*))
        (m (cadr *list-groups*)))
    (+ (* m n) (sep-count))))

(defun read-list (list-id)
  (with-open-file (stream (string-concat "data/" list-id ".lisp")
			  :if-does-not-exist nil)
    (when stream
      (let ((*package* (symbol-package 'read-list)))
	(read stream)))))

(defun pow-valid-or-401 (headers stream list-id)
  (let ((pow (cdr (assoc "PoW" headers :test #'equalp))))
    (if (not pow)
        (progn
          (finish-401-unauthorized
           stream :code :pow-missing :message "Missing PoW header.")
          nil)
        (if (challenge-response-suffix-valid-p list-id pow)
            t
            (progn
              (finish-401-unauthorized
               stream :code :pow-invalid :message "Incorrect PoW value.")
              nil)))))

(defun pow-valid-p (headers list-id)
  (let ((pow (cdr (assoc "PoW" headers :test #'equalp))))
    (if (not pow)
        (values nil :missing)
        (if (and
             (not (string= "invalid" pow)) ; allow for testing
             (challenge-response-suffix-valid-p list-id pow))
            (values t nil)
            (values nil :invalid)))))

(defmacro with-method-or-405 ((req method) &body body)
  `(if (eq ,method (req-method ,req))
       (progn
         ,@body
         t) ; This has been handled.
       (finish-405-method-not-allowed (req-stream ,req))))

(defun handle-get-or-create-list (req list-id)
  (multiple-value-bind (valid? ireason) (pow-valid-p (req-headers req) list-id)
    (if valid?
        (case (req-method req)
          (:get
           (multiple-value-bind (l exists?) (storage:read-list list-id)
             (if exists?
                 (finish-http-stream (req-stream req) :body (apply #'vector l)
                                     :encode :json)
                 (finish-404-not-found req))))
          (:post
           (let ((created? (storage:create-db list-id)))
             (declare (ignore created?))
             (finish-201-created (req-stream req))))
          (t (finish-405-method-not-allowed (req-stream req))))
        (finish-401-unauthorized
         (req-stream req)
         :code (case ireason (:missing :pow-missing) (:invalid :pow-invalid))
         :message (case ireason
                    (:missing "Missing PoW header.")
                    (:invalid "Incorrect PoW value.")))))
  t) ; valid path, so no 404
      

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
  (if (eq :post (req-method req))
      (when (pow-valid-or-401 (req-headers req) (req-stream req) list-id)
        (multiple-value-bind
              (changes estr) (read-changes (req-headers req) (req-stream req))
          (if estr
              (finish-400-bad-request req estr)
              (let ((results (apply-changes list-id changes)))
                (finish-http-stream (req-stream req)
                                    :status #'respond-201-created
                                    :body (apply #'vector results)
                                    :encode :json)))))
      (finish-405-method-not-allowed (req-stream req))))

(defun handle-create-diff (req list-id)
  (if (eq :post (req-method req))
      (when (pow-valid-or-401 (req-headers req) (req-stream req) list-id)
	(let ((stored (read-list list-id))
	      (given (read-list-http (req-headers req) (req-stream req))))
	  (finish-http-stream (req-stream req)
			      :status #'respond-201-created
			      :body (equal stored given)
			      :encode :json)))
      (finish-405-method-not-allowed (req-stream req))))

(defun handle-list-id-leaves (req list-id)
  (cond
    ((string= "/challenge" (req-path req))
     (handle-get-list-challenge (advance-path-index req (length "/challenge")) list-id))
    ((string= "/changes" (req-path req))
     (handle-post-list-changes (advance-path-index req (length "/changes")) list-id))
    ((string= "/diff" (req-path req))
     (handle-create-diff (advance-path-index req (length "/diff")) list-id))
    (t (finish-404-not-found req))))

(defun handle-list-id-endpoints (req)
  (when (string-contains-at-p (req-path req) 0 "/api/")
    (let ((relpath (subseq (req-path req) (length "/api/"))))
      (when-let (groups
                 (parse-groups
                  relpath (car *list-groups*) (cadr *list-groups*) *group-sep*
                  #'digit-char-p))
        (let ((list-id (string-join groups "-")))
          (if (verhoeff:valid-p list-id)
              (if (= (list-id-length) (length relpath))
                  (handle-get-or-create-list
                   (advance-path-index req (+ (length "/api/") (list-id-length)))
                   list-id)
                  (if (char= (char relpath (list-id-length)) #\/)
                      (handle-list-id-leaves
                       (advance-path-index req (+ (length "/api/") (list-id-length)))
                       list-id)
                      (finish-404-not-found req)))
              (let ((check-digit (verhoeff:check-digit
                                  (subseq list-id 0 (1- (length list-id))))))
                (finish-400-bad-request
                 req
                 (format nil "Bad check digit ~a. Expected ~a."
                         (subseq list-id (1- (length list-id)))
                         check-digit)))))))))

(add-handler #'handle-list-id-endpoints)
