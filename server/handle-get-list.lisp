(in-package :lists-server)

(defparameter *list-groups* '(5 4)) ; n groups of m digits each
(defparameter *group-sep* #\-)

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
      (read stream))))

(defun pow-valid-or-401 (headers stream list-id)
  (let ((pow (cdr (assoc "PoW" headers :test #'equalp))))
    (if (not pow)
        (progn
          (finish-401-unauthorized stream "Missing PoW header.")
          nil)
        (if (challenge-response-suffix-valid-p list-id pow)
            t
            (progn
              (finish-401-unauthorized stream "Invalid challenge response.")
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

(defun read-http-stream (headers stream)
  (let* ((len (parse-integer (cdr (assoc "content-length" headers :test #'equalp))))
	 (str (make-string len)))
    (read-sequence str stream)
    str))

(defun apply-changes (list-id changes)
  (when-let (list (read-list list-id))
    (flet ((add (label)
	     (format t "ADD: ~a~%" label)
	     (let ((max-order (apply #'max (mapcar #'cadr list))))
	       (when (not (find label list :test #'equal :key #'caddr))
		 (setf list (append list (list (list 0 (+ max-order 0.01) label)))))))
	   (set-status (label status)
	     (format t "SET-STATUS: ~a <- ~a~%" label status)
	     (setf list (mapcar #'(lambda (e)
				    (if (equal label (caddr e))
					(list status (cadr e) (caddr e))
					e))
				list)))
	   (set-order (label order)
	     (format t "SET-ORDER: ~a <- ~a~%" label order)
	     (setf list (mapcar #'(lambda (e)
				    (if (equal label (caddr e))
					(list (car e) order (caddr e))
					e))
				list)))
	   (del (label)
	     (format t "DELETE: ~a~%" label)
	     (setf list (delete label list :test #'equal :key #'caddr))))
      (dolist (op changes)
	(destructuring-bind (op-id label &rest args) op
	  (case op-id
	    (0 (add label))
	    (1 (apply #'set-status label args))
	    (2 (apply #'set-order label args))
	    (3 (del label))))))
    list))

(defun handle-post-list-changes (method path headers stream list-id)
  (declare (ignore path))
  (if (eq :post method)
      (when (pow-valid-or-401 headers stream list-id)
	(let* ((changes (json:decode-json-from-string (read-http-stream headers stream)))
	       (list (apply-changes list-id changes)))
	  (with-open-file (stream (string-concat "data/" list-id ".lisp")
				  :direction :output :if-exists :overwrite)
	    (pprint list stream))
	  (finish-http-stream stream
			      :status #'respond-201-created
			      :body (apply #'vector list)
			      :encode :json)))
      (finish-405-method-not-allowed stream)))

(defun handle-create-diff (method path headers stream list-id)
  (declare (ignore path))
  (if (eq :post method)
      (when (pow-valid-or-401 headers stream list-id)
        (finish-http-stream stream
                            :status #'respond-201-created
                            :body #()
                            :encode :json))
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
