(in-package :lists-server)

(defparameter *queue* '())
(defparameter *queue-lock* (sb-thread:make-mutex :name "queue-lock"))
(defparameter *queue-wq* (sb-thread:make-waitqueue :name "queue-waitqueue"))

(defun enqueue-capair (capair)
  (sb-thread:with-mutex (*queue-lock*)
    (setf *queue* (nconc *queue* (list capair)))
    (sb-thread:condition-notify *queue-wq*)))

(defun dequeue-capair ()
  (sb-thread:with-mutex (*queue-lock*)
    (loop while (null *queue*)
          do (sb-thread:condition-wait *queue-wq* *queue-lock*))
    (pop *queue*)))

(defun worker-loop ()
  (loop
    (destructuring-bind (client . client-address) (dequeue-capair)
      (declare (ignore client-address))
      (let ((stream (socket-make-stream
		     client
		     :input t :output t :buffering :none)))
        (unwind-protect
             (handle-request stream)
          (close stream))))))

(defvar *socket-listen-count* 5) ; TODO: Pick this intelligently
(defvar *thread-count* 1)

(defun start-server (&key (port 8080))
  (let* ((socket (make-instance 'inet-socket :type :stream :protocol :tcp)))
    (setf (sockopt-reuse-address socket) t)
    (socket-bind socket #(0 0 0 0) port)
    (socket-listen socket *socket-listen-count*)
    (format t "Listening on http://localhost:~d/~%" port)
    (dotimes (i *thread-count*)
      (sb-thread:make-thread #'worker-loop :name (format nil "worker ~d" i)))
    (loop
     (multiple-value-bind (client client-address) (socket-accept socket)
       (enqueue-capair (cons client client-address))))))

(defun start-server-thread (&key (port 8080))
  (sb-thread:make-thread (lambda () (start-server :port port))
			 :name "server"))

(defun fatal-error-handler (condition hook)
  (declare (ignore hook))
  (format *error-output* "~&Unhandled error: ~a~%" condition)
  (sb-debug:print-backtrace :stream *error-output*)
  (finish-output *error-output*)
  (sb-ext:exit :code 1))

(defun sigint-handler (sig info context)
  (declare (ignore info context))
  (format *error-output* "~&SIGINT (~a) received, exiting...~%" sig)
  (finish-output *error-output*)
  (sb-ext:exit :code 130))

(setf sb-ext:*invoke-debugger-hook* #'fatal-error-handler)
(sb-sys:enable-interrupt sb-unix:sigint #'sigint-handler)

;; (lists-server:start-server :port 8080)
