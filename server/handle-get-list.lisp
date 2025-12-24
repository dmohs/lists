(in-package :lists-server)

(defparameter %list-id-length 24)
(defparameter *secret* "notasecret")
(defparameter *difficulty* 1)

(defun parse-dddd-dddd-dddd-dddd-dddd (s)
  (when (and (>= (length s) %list-id-length)
             (loop for i below %list-id-length
                   for c = (char s i)
                   always (or (digit-char-p c)
                              (member i '(4 9 14 19)))))
    (list (subseq s 0 4)
          (subseq s 5 9)
          (subseq s 10 14)
          (subseq s 15 19)
          (subseq s 20 24))))

(defun yyyy-mm-dd-hh (&optional (hour-offset 0))
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time (+ (get-universal-time) (* hour-offset 3600)))
    (declare (ignore sec min))
    (format nil "~4,'0d-~2,'0d-~2,'0d ~2,'0d" year month day hour)))

(defun create-challenge (list-id &optional (hour-offset 0))
  (subseq (sha256-hex (string-concat *secret* list-id
                                     (yyyy-mm-dd-hh hour-offset)))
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
  (if (eq :get method)
      (if (verhoeff-valid-p list-id)
	  (let ((pow (cdr (assoc "PoW" headers :test #'equalp))))
	    (format t "headers: ~a~%pow: ~a~%" headers pow)
	    (if (not pow)
		(finish-401-unauthorized stream "Missing PoW header.")
		(if (challenge-response-suffix-valid-p list-id pow)
		    (if-let (list (read-list list-id))
		      (finish-200-json stream list)
		      (finish-404-not-found stream))
		    (finish-401-unauthorized stream))))
	  (let ((check-digit (verhoeff-check-digit
			      (subseq list-id 0 (1- (length list-id))))))
	    (finish-400-bad-request
	     stream
	     (format nil "Bad check digit ~a. Expected ~a."
		     (subseq list-id (1- (length list-id))) check-digit))))
      (finish-405-method-not-allowed stream)))

(defun handle-get-list-challenge (method path headers stream list-id)
  (declare (ignore headers))
  (if (eq :get method)
      (funcall (if (string-ends-with-p path ".lisp") #'finish-200-lisp #'finish-200-json)
	       stream
	       `((:challenge . ,(create-challenge list-id 1))
		 (:difficulty . ,*difficulty*)))
      (finish-405-method-not-allowed stream)))

(defun handle-list-id-leaves (method path headers stream list-id)
  (if (string-contains-at-p path (1+ %list-id-length) "/challenge")
      (handle-get-list-challenge method path headers stream list-id)
      (finish-404-not-found stream)))

(defun handle-list-id-endpoints (method path headers stream)
  (let ((relpath (subseq path 1)))
    (when-let (groups (parse-dddd-dddd-dddd-dddd-dddd relpath))
      (let ((list-id (string-join groups "-")))
	(if (= %list-id-length (length relpath))
	  (handle-get-list method path headers stream list-id)
	  (if (char= (char relpath %list-id-length) #\/)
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
