(in-package :lists-server)

(defvar *queue* '())
(defvar *queue-lock* (sb-thread:make-mutex :name "queue-lock"))
(defvar *queue-wq* (sb-thread:make-waitqueue :name "queue-waitqueue"))

(defun enqueue-capair (capair)
  (sb-thread:with-mutex (*queue-lock*)
    (setf *queue* (nconc *queue* (list capair)))
    (sb-thread:condition-notify *queue-wq*)))

(defun dequeue-capair ()
  (sb-thread:with-mutex (*queue-lock*)
    (loop while (null *queue*)
          do (sb-thread:condition-wait *queue-wq* *queue-lock*))
    (pop *queue*)))

(defconstant +seconds-per-day+ 86400)

(defun compute-request-id ()
  (multiple-value-bind (sec usec)
      (sb-ext:get-time-of-day)
    (let* ((sec-of-day (mod sec +seconds-per-day+))
           (micros (+ (* sec-of-day 1000000) usec)))
      ;; 10 hex digits = 40 bits (enough for one day of microseconds)
      (format nil "~(~10,'0x~)" micros))))

(defun worker-loop ()
  (loop
   (destructuring-bind (client . client-address) (dequeue-capair)
     (let ((req-id (compute-request-id))
           (stream (socket-make-stream
                    client
                    :input t :output t :buffering :full
                    :element-type '(unsigned-byte 8))))
       (unwind-protect
            (handle-request req-id client-address stream)
         (close stream))))))

(defvar *socket-listen-count* 5) ; TODO: Pick this intelligently
(defvar *thread-count* 1)

(defun create-and-bind-socket (tcp? port-or-path)
  (let ((socket (if tcp?
                    (make-instance 'inet-socket :type :stream :protocol :tcp)
                    (make-instance 'local-socket :type :stream))))
    (when tcp? (setf (sockopt-reuse-address socket) t))
    (when (not tcp?)
      (sb-posix:umask #o007)
      (ignore-errors (delete-file port-or-path)))
    (if tcp?
        (socket-bind socket #(0 0 0 0) port-or-path)
        (socket-bind socket port-or-path))
    (socket-listen socket *socket-listen-count*)
    socket))

(defun start-server (&key tcp-port unix-socket)
  (let ((socket (cond
                   (tcp-port (create-and-bind-socket t tcp-port))
                   (unix-socket (create-and-bind-socket nil unix-socket)))))
    (cond
        (tcp-port (format t "Listening on http://localhost:~d/~%" tcp-port))
        (unix-socket (format t "Listening on ~a~%" unix-socket)))
    (dotimes (i *thread-count*)
      (sb-thread:make-thread #'worker-loop :name (format nil "worker ~d" i)))
    (loop
     (multiple-value-bind (client client-address) (socket-accept socket)
       (if tcp-port
           (enqueue-capair (cons client client-address))
           (enqueue-capair (cons client nil)))))))

(defun start-server-thread (&rest args)
  (sb-thread:make-thread (lambda () (apply #'start-server args))
                         :name "server"))
