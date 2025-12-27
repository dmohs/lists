(in-package :lists-server)

(defparameter *secret* "notasecret")
(defparameter *difficulty* 1)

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

(defun handle-get-list-challenge (method path headers stream list-id)
  (declare (ignore headers))
  (if (eq :get method)
      (finish-http-stream stream
                          :body `((:challenge . ,(create-challenge list-id 1))
                                  (:difficulty . ,*difficulty*))
                          :encode (if (string-ends-with-p path ".lisp")
                                      :lisp :json))
      (finish-405-method-not-allowed stream)))

(defun compute-pow (list-id)
  (let ((challenge (create-challenge list-id 1)))
    (dotimes (i 1000)
      (when (string-matches-difficulty-p
	     (sha256-hex (string-concat challenge (princ-to-string (1+ i)))))
	(return-from compute-pow (1+ i))))
    nil))
