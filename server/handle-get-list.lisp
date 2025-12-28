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

(defun read-list-v1 (list-id)
  (when-let (list-str (read-file (string-concat "data/" list-id ".txt")))
      (let ((lines (string-split list-str)))
	(mapcar #'(lambda (line) (string-split line :split-ch #\Space))
		lines))))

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
          (finish-401-unauthorized stream "Missing PoW header.")
          nil)
        (if (challenge-response-suffix-valid-p list-id pow)
            t
            (progn
              (finish-401-unauthorized stream "Incorrect PoW value.")
              nil)))))

(defun handle-get-list (method path headers stream list-id)
  (declare (ignore path))
  ;; (format t "headers: ~a~%" headers)
  (if (eq :get method)
      (when (pow-valid-or-401 headers stream list-id)
	(if-let (list (read-list list-id))
	    (finish-http-stream stream :body list
				:encode :json)
	  (finish-404-not-found stream)))
      (finish-405-method-not-allowed stream)))

(defun read-content-length (headers)
  (let ((cls (cdr (assoc "content-length" headers :test #'equalp))))
    (when cls (parse-integer cls :junk-allowed t))))

(defun read-http-stream (len stream)
  (let* ((str (make-string len)))
    (read-sequence str stream)
    str))

(defun read-changes (headers stream)
  (mapcar #'(lambda (change)
	      (apply #'list
		     (intern (string-upcase (car change)) (symbol-package 'read-changes))
		     (cdr change)))
	  (json:decode-json-from-string
	   (read-http-stream (or (read-content-length headers) 0) stream))))

(defun read-list-http (headers stream)
  (mapcar #'(lambda (x)
	      (apply #'list
		     (intern (string-upcase (car x)) (symbol-package 'read-list-http))
		     (read-string (cadr x))
		     (cddr x)))
	  (json:decode-json-from-string
	   (read-http-stream (or (read-content-length headers) 0) stream))))
  

(defun apply-op-add (l label)
  (let* ((found? nil)
	 (modified? nil)
	 (ml (mapcar #'(lambda (e)
			 (if (string= label (caddr e))
			     (progn
			       (setf found? t)
			       (if (eq 'd (car e))
				   (progn
				     (setf modified? t)
				     (apply #'list 'u (cdr e)))
				   e))
			     e))
		     l)))
    (if found?
	(if modified?
	    (values ml (list 'a label 'u))
	    (values l (list 'a label nil)))
	(values
	 (append
	  l
	  (list (list 'u (if l (+ (apply #'max (mapcar #'cadr l)) 0.01) 0.01) label)))
	 (list 'a label 'a)))))

(defun apply-op-set-status (l label status)
  (let ((ssym (intern (string-upcase status)))
	(modified? nil))
    (values
     (mapcar #'(lambda (e)
		 (if (equal label (caddr e))
		     (progn
		       (setf modified? t)
		       (apply #'list ssym (cadr e) (cddr e)))
		     e))
	     l)
     (list 's label ssym (when modified? 's)))))

(defun apply-op-set-order (l label order)
  (let ((modified? nil))
    (values
     (mapcar #'(lambda (e)
		 (if (equal label (caddr e))
		     (progn
		       (setf modified? t)
		       (apply #'list (car e) (read-string order) (cddr e)))
		     e))
	     l)
     (list 'o label order (when modified? 'o)))))

(defun apply-op-delete (l label)
  (let ((modified? (find label l :test #'string= :key #'caddr)))
    (values
     (delete label l :test #'equal :key #'caddr)
     (list 'x label (when modified? 'x)))))

(defun apply-changes (l changes)
  (let ((results '()))
    (dolist (op changes)
      (destructuring-bind (op-id label &rest args) op
	(multiple-value-bind (modified-list result)
	    (case op-id
	      (a (apply-op-add l label))
	      (s (apply #'apply-op-set-status l label args))
	      (o (apply #'apply-op-set-order l label args))
	      (x (apply-op-delete l label)))
	  (setf l modified-list)
	  (push result results))))
    (values (sort l #'< :key #'cadr) (nreverse results))))

(defun write-list (xs stream)
  (let ((fxs (mapcar #'(lambda (x)
			 (format nil "(~a ~s ~s)" (car x) (cadr x) (caddr x)))
		     xs)))
    (format stream "(~a)~%" (string-join fxs (format nil "~% ")))))

(defun handle-post-list-changes (method path headers stream list-id)
  (declare (ignore path))
  (if (eq :post method)
      (when (pow-valid-or-401 headers stream list-id)
	(let* ((changes (read-changes headers stream)))
	  (multiple-value-bind (l results) (apply-changes (read-list list-id) changes)
	    (with-open-file (os (string-concat "data/" list-id ".lisp")
				:direction :output :if-exists :supersede)
	      (write-list l os))
	    (finish-http-stream stream
				:status #'respond-201-created
				:body (apply #'vector results)
				:encode :json))))
      (finish-405-method-not-allowed stream)))

(defun handle-create-diff (method path headers stream list-id)
  (declare (ignore path))
  (if (eq :post method)
      (when (pow-valid-or-401 headers stream list-id)
	(let ((stored (read-list list-id))
	      (given (read-list-http headers stream)))
	  (finish-http-stream stream
			      :status #'respond-201-created
			      :body (equal stored given)
			      :encode :json)))
      (finish-405-method-not-allowed stream)))

(defun handle-list-id-leaves (method path headers stream list-id)
  (let ((subpath (subseq path (1+ (list-id-length)))))
    (cond
      ((equal subpath "/challenge")
       (handle-get-list-challenge method path headers stream list-id))
      ((equal subpath "/changes")
       (handle-post-list-changes method path headers stream list-id))
      ((equal subpath "/diff")
       (handle-create-diff method path headers stream list-id))
      (t (finish-404-not-found stream)))))

(defun handle-list-id-endpoints (method path headers stream)
  (let ((relpath (subseq path 1)))
    (when-let (groups
               (parse-groups
                relpath (car *list-groups*) (cadr *list-groups*) *group-sep*
                #'digit-char-p))
      (let ((list-id (string-join groups "-")))
        (if (verhoeff:valid-p list-id)
            (if (= (list-id-length) (length relpath))
                (handle-get-list method path headers stream list-id)
                (if (char= (char relpath (list-id-length)) #\/)
                    (handle-list-id-leaves method path headers stream list-id)
                    (finish-404-not-found stream)))
            (let ((check-digit (verhoeff:check-digit
                                (subseq list-id 0 (1- (length list-id))))))
              (finish-400-bad-request
               stream
               (format nil "Bad check digit ~a. Expected ~a."
                       (subseq list-id (1- (length list-id)))
                       check-digit))))))))

(add-handler #'handle-list-id-endpoints)
