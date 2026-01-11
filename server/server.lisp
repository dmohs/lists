(defpackage :lists.server
  (:use :cl :sb-bsd-sockets :lists-server.utils)
  (:export start-tcp-server start-tcp-server-thread))
(in-package :lists.server)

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
   (destructuring-bind (client-sock . (req-id ip stream)) (dequeue-capair)
     (declare (ignore client-sock))
     (handler-case
         (handler-bind
             ((serious-condition
               (lambda (e)
                 (format t "~a: ERROR>>>>>~%" req-id)
                 (princ e)
                 (terpri *standard-output*)
                 (sb-debug:print-backtrace :stream *standard-output*)
                 (finish-output *standard-output*))))
           (unwind-protect
                (lists-server::handle-request req-id ip stream)
             (close stream)))
       (serious-condition ()
         (format t "~a: <<<<<ERROR. See stack trace.~%" req-id))))))

(defvar *socket-listen-count* 5) ; TODO: Pick this intelligently
(defvar *thread-count* 1)

(defun create-and-bind-tcp-socket (port)
  (let ((socket (make-instance 'inet-socket :type :stream :protocol :tcp)))
    (setf (sockopt-reuse-address socket) t) 
    (socket-bind socket #(0 0 0 0) port)
    (socket-listen socket *socket-listen-count*)
    (format t "Listening on http://0.0.0.0:~d/~%" port)
    socket))

(defun sock-make-stream (s)
  (socket-make-stream s
                      :input t :output t :buffering :full
                      :element-type '(unsigned-byte 8)))

(defun ipv4-octets-to-string (octets)
  (format nil "~d.~d.~d.~d"
          (aref octets 0)
          (aref octets 1)
          (aref octets 2)
          (aref octets 3)))

(defun read-proxy-protocol-v1 (stream)
  (when-let (line (read-line-octets stream))
    (destructuring-bind
          (&optional sig proto-version src-ad dst-ad src-port dst-port)
        (string-split line :split-ch #\Space)
      (declare (ignore sig))
      `((:protocol-version . ,proto-version)
        (:src-addr . ,src-ad)
        (:dst-addr . ,dst-ad)
        (:src-port . ,src-port)
        (:dst-port . ,dst-port)))))

(defparameter +proxy-v2-signature+
  #( #x0D #x0A #x0D #x0A #x00 #x0D #x0A #x51 #x55 #x49 #x54 #x0A ))

(defun uint-from-buffer (bits buf index)
  "Read a big-endian unsigned integer from BUF starting at INDEX."
  (loop with acc = 0
        for i from 0 below (/ bits 8)
        do (setf acc
                 (logior (ash acc 8)
                         (aref buf (+ index i))))
        finally (return acc)))

(defun format-ipv4 (u32)
  (string-join
   (loop for i from 3 downto 0
         collect (write-to-string
                  (ldb (byte 8 (* i 8)) u32)))
   "."))

(defun format-ipv6 (u128)
  (flet ((to-hex (u128) (format nil "~(~x~)" u128)))
    (let* ((hextets
            (loop for i from 7 downto 0
                  collect (ldb (byte 16 (* i 16)) u128)))
           (groups
            (partition-by #'zerop hextets))
           ;; longest zero run (len >= 2)
           (longest-zero
            (car (sort (remove-if-not
                        (lambda (g) (and (zerop (car g))
                                         (>= (length g) 2)))
                        groups)
                       #'> :key #'length)))
           (groups*
            (mapcar (lambda (g)
                      (if (eq g longest-zero)
                          "::"
                          (string-join (mapcar #'to-hex g) ":")))
                    groups)))
      (string-join groups*))))

(defun read-proxy-protocol-v2 (stream)
  ;; https://github.com/haproxy/haproxy/blob/master/doc/proxy-protocol.txt
  ;; Bytes 15-16 are the address length in bytes in network endian order.
  (let ((buf (make-array 16 :element-type '(unsigned-byte 8))))
    (when (= 16 (read-sequence buf stream))
      (when (null (mismatch buf +proxy-v2-signature+ :end1 (length +proxy-v2-signature+)))
        (let* ((addrlen (uint-from-buffer 16 buf 14))
               (abuf (make-array addrlen :element-type '(unsigned-byte 8))))
          (when (= addrlen (read-sequence abuf stream))
            (let* ((proto (case addrlen (12 :ipv4) (36 :ipv6) (216 :usock)))
                   (srca (case proto
                           (:ipv4 (format-ipv4 (uint-from-buffer 32 abuf 0)))
                           (:ipv6 (format-ipv6 (uint-from-buffer 128 abuf 0)))))
                   (dsta (case proto
                           (:ipv4 (format-ipv4 (uint-from-buffer 32 abuf 4)))
                           (:ipv6 (format-ipv6 (uint-from-buffer 128 abuf 16)))))
                   (srcp (case proto
                           (:ipv4 (uint-from-buffer 16 abuf 8))
                           (:ipv6 (uint-from-buffer 16 abuf 32))))
                   (dstp (case proto
                           (:ipv4 (uint-from-buffer 16 abuf 10))
                           (:ipv6 (uint-from-buffer 16 abuf 34)))))
              `((:src-addr . ,srca) (:dst-addr . ,dsta)
                (:src-port . ,srcp) (:dst-port . ,dstp)))))))))

(defun start-tcp-server (port &key proxy-protocol)
  (let ((socket (create-and-bind-tcp-socket port)))
    (dotimes (i *thread-count*)
      (sb-thread:make-thread #'worker-loop :name (format nil "worker ~d" i)))
    (loop
     (multiple-value-bind (client-sock client-address) (socket-accept socket)
       (let* ((req-id (compute-request-id))
              (csstream (sock-make-stream client-sock))
              (client-ip
               (case proxy-protocol
                 ((nil) (ipv4-octets-to-string client-address))
                 (:v1 (cdr (assoc :src-addr (read-proxy-protocol-v1 csstream))))
                 (:v2 (cdr (assoc :src-addr (read-proxy-protocol-v2 csstream)))))))
         (if (not client-ip)
             (progn
               (format t "~a: Failed to find client IP~%" req-id)
               (close csstream))
             (progn
               (format t "~a: ~a~%" req-id client-ip)
               (enqueue-capair (cons client-sock (list req-id client-ip csstream))))))))))

(defun start-tcp-server-thread (&rest args)
  (sb-thread:make-thread (lambda () (apply #'start-tcp-server args))
                         :name "server"))
