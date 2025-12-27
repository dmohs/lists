(in-package :lists-server)

(defparameter *list-groups* '(5 4)) ; n groups of m digits each
(defparameter *group-sep* #\-)
(defparameter *secret* "notasecret")
(defparameter *difficulty* 1)

(defun sep-count ()
  (1- (car *list-groups*)))

(defun list-id-length ()
  (let ((n (car *list-groups*))
        (m (cadr *list-groups*)))
    (+ (* m n) (sep-count))))

(defun hour-str (&optional (offset-seconds 0))
  (subseq (rfc3339dt offset-seconds) 0 13))
  
(defun create-challenge (list-id &optional (hour-offset 0))
  (subseq (sha256-hex (string-concat *secret* list-id
                                     (hour-str (* hour-offset 3600))))
	  0 16))

(defun string-matches-difficulty-p (s)
  ;; (format t "smdp: ~a~%" s)
  (string= (subseq s 0 *difficulty*)
           (make-string *difficulty* :initial-element #\0)))

(defun challenge-response-suffix-valid-p (list-id suffix)
  (or (string-matches-difficulty-p
       (sha256-hex (string-concat (create-challenge list-id) suffix)))
      (string-matches-difficulty-p
       (sha256-hex (string-concat (create-challenge list-id 1) suffix)))))

(defun read-list (list-id)
  (when-let (list-str (read-file (string-concat "data/" list-id ".txt")))
      (let ((lines (string-split list-str)))
	(mapcar #'(lambda (line) (string-split line :split-ch #\Space))
		lines))))

(defun handle-get-list (method path headers stream list-id)
  (declare (ignore path))
  ;; (format t "headers: ~a~%" headers)
  (if (eq :get method)
      (if (verhoeff:valid-p list-id)
	  (let ((pow (cdr (assoc "PoW" headers :test #'equalp))))
	    (if (not pow)
		(finish-401-unauthorized stream "Missing PoW header.")
		(if (challenge-response-suffix-valid-p list-id pow)
		    (if-let (list (read-list list-id))
		      (finish-200-json stream list)
		      (finish-404-not-found stream))
		    (finish-401-unauthorized stream))))
	  (let ((check-digit (verhoeff:check-digit
			      (subseq list-id 0 (1- (length list-id))))))
	    (finish-400-bad-request
	     stream
	     (format nil "Bad check digit ~a. Expected ~a."
		     (subseq list-id (1- (length list-id))) check-digit))))
      (finish-405-method-not-allowed stream)))

(defun handle-get-list-challenge (method path headers stream list-id)
  (declare (ignore headers))
  (if (eq :get method)
      (funcall (if (string-ends-with-p path ".lisp")
                   #'finish-200-lisp
                   #'finish-200-json)
	       stream
	       `((:challenge . ,(create-challenge list-id 1))
		 (:difficulty . ,*difficulty*)))
      (finish-405-method-not-allowed stream)))

(defun handle-post-list-changes (method path headers stream list-id)
  (declare (ignore path headers list-id))
  (if (eq :post method)
      (finish-http-stream stream
                          :status #'respond-201-created
                          :body #(("A" "Tomatoes")
                                  ("M" "Butter" "O" 0.05)
                                  ("M" "Butter" "C")
                                  ("D" "Sugar"))
                          :encoding :json)
      (finish-405-method-not-allowed stream)))

(defun handle-create-diff (method path headers stream list-id)
  (declare (ignore path headers list-id))
  (if (eq :post method)
      (finish-http-stream stream
                          :status #'respond-201-created
                          :body #()
                          :encoding :json)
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
	(if (= (list-id-length) (length relpath))
	  (handle-get-list method path headers stream list-id)
	  (if (char= (char relpath (list-id-length)) #\/)
	      (handle-list-id-leaves method path headers stream list-id)
	      (finish-404-not-found stream)))))))

(add-handler #'handle-list-id-endpoints)

(defun compute-pow (list-id)
  (let ((challenge (create-challenge list-id 1)))
    (dotimes (i 1000)
      (when (string-matches-difficulty-p
	     (sha256-hex (string-concat challenge (princ-to-string (1+ i)))))
	(return-from compute-pow (1+ i))))
    nil))
