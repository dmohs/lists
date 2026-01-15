(defpackage :lists.challenge
  (:use :cl :lists.http :lists.req :lists.utils))
(in-package :lists.challenge)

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
(export 'challenge-response-suffix-valid-p)

(defun pow-valid-p (headers list-id)
  (let ((pow (cdr (assoc "PoW" headers :test #'equalp))))
    (if (not pow)
        (values nil :missing)
        (if (and
             (not (string= "invalid" pow)) ; allow for testing
             (challenge-response-suffix-valid-p list-id pow))
            (values t nil)
            (values nil :invalid)))))
(export 'pow-valid-p)

(defun handle-get-list-challenge (req list-id)
  (if (eq :get (req-method req))
      (finish-http-stream req
                          :body `((:challenge . ,(create-challenge list-id 1))
                                  (:difficulty . ,*difficulty*))
                          :encode (if (string-ends-with-p (req-path req) ".lisp")
                                      :lisp :json))
      (finish-405-method-not-allowed req '(:get))))
(export 'handle-get-list-challenge)

(defun compute-pow (list-id)
  (let ((challenge (create-challenge list-id 1)))
    (dotimes (i 1000)
      (when (string-matches-difficulty-p
	     (sha256-hex (string-concat challenge (princ-to-string (1+ i)))))
	(return-from compute-pow (1+ i))))
    nil))
