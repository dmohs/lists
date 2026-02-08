(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :lists.server)
    (defpackage :lists.server
      (:use :cl :sb-bsd-sockets :lists.http :lists.options :lists.utils)
      (:local-nicknames (:metrics :lists.metrics)))))
(in-package :lists.server)
(require :sb-concurrency)

(defstruct ip-addr version addr)

(defparameter +max-requests-per-ip+ 100)
(defparameter +max-active-ips+ 1000)
(defvar +active-ip-count+ 0)

(defvar *ip-mailbox* (sb-concurrency:make-mailbox))
(defvar *ip->requests* (make-hash-table :test #'equalp))
(defvar *ip-lock* (sb-thread:make-mutex :name "ip-map-lock"))

(defun enqueue-client (ip req-id sock stream)
  (let ((client (list req-id sock stream))
        (enqueue-ip? nil)
        (reject-reason nil))
    (sb-thread:with-mutex (*ip-lock*)
      (multiple-value-bind (requests present?) (gethash ip *ip->requests*)
        (cond
          (present?
           (if (>= (length requests) +max-requests-per-ip+)
               (setf reject-reason :too-many-requests)
               (setf (gethash ip *ip->requests*)
                     (nconc requests (list client)))))
          ((>= +active-ip-count+ +max-active-ips+)
           (setf reject-reason :server-overloaded))
          (t
           (setf (gethash ip *ip->requests*) (list client))
           (incf +active-ip-count+)
           (setf enqueue-ip? t)))))
    (cond
      (reject-reason (values nil reject-reason))
      (enqueue-ip?
       (sb-concurrency:send-message *ip-mailbox* ip)
       (values t nil))
      (t
       (values t nil)))))

(defun dequeue-client ()
  (let ((ip (sb-concurrency:receive-message *ip-mailbox*)))
    (sb-thread:with-mutex (*ip-lock*)
      (let* ((requests (gethash ip *ip->requests*))
             (client (pop requests)))
        (destructuring-bind (req-id sock stream) client
          (if requests
              (progn
                (setf (gethash ip *ip->requests*) requests)
                (sb-concurrency:send-message *ip-mailbox* ip))
              (progn
                (remhash ip *ip->requests*)
                (decf +active-ip-count+)))
          (values ip req-id sock stream))))))

(defconstant +seconds-per-day+ 86400)

(defun compute-request-id ()
  (multiple-value-bind (sec usec)
      (sb-ext:get-time-of-day)
    (let* ((sec-of-day (mod sec +seconds-per-day+))
           (micros (+ (* sec-of-day 1000000) usec)))
      ;; 10 hex digits = 40 bits (enough for one day of microseconds)
      (format nil "~(~10,'0x~)" micros))))

(defun worker-loop ()
  (metrics:register-worker!)
  (loop
   (multiple-value-bind (ip-addr req-id sock stream) (dequeue-client)
     (declare (ignore ip-addr sock)) ; TODO
     (unwind-protect
          (handler-case
              (handler-bind
                  ((serious-condition
                    (lambda (e)
                      (when *stack-traces*
                        (format t "~a: ERROR>>>>>~%" req-id)
                        (princ e)
                        (terpri *standard-output*)
                        (sb-debug:print-backtrace :stream *standard-output*)
                        (finish-output *standard-output*)))))
                (lists.dispatch:handle-request req-id stream))
            (serious-condition ()
              (when *stack-traces*
                (format t "~a: <<<<<ERROR. See stack trace.~%" req-id))
              (lists.http:finish-500-internal-server-error stream)))
       (close stream)))))

(defvar *socket-listen-count* 128) ; TODO: Pick this intelligently

(defun create-and-bind-tcp-socket (port)
  (let ((socket (make-instance 'inet-socket :type :stream :protocol :tcp)))
    (setf (sockopt-reuse-address socket) t) 
    (socket-bind socket #(0 0 0 0) port)
    (socket-listen socket *socket-listen-count*)
    (format t "Listening on http://0.0.0.0:~d/~%" port)
    socket))

(defun sock-make-stream (s)
  (socket-make-stream
   s :input t :output t :buffering :full :element-type '(unsigned-byte 8)))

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

(defun format-ip-addr (ip-addr)
  (funcall (if (= 4 (ip-addr-version ip-addr)) #'format-ipv4 #'format-ipv6)
           (ip-addr-addr ip-addr)))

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
                           (:ipv4 (uint-from-buffer 32 abuf 0))
                           (:ipv6 (uint-from-buffer 128 abuf 0))))
                   (dsta (case proto
                           (:ipv4 (uint-from-buffer 32 abuf 4))
                           (:ipv6 (uint-from-buffer 128 abuf 16))))
                   (srcp (case proto
                           (:ipv4 (uint-from-buffer 16 abuf 8))
                           (:ipv6 (uint-from-buffer 16 abuf 32))))
                   (dstp (case proto
                           (:ipv4 (uint-from-buffer 16 abuf 10))
                           (:ipv6 (uint-from-buffer 16 abuf 34)))))
              `((:proto ,proto)
                (:src-addr . ,srca) (:dst-addr . ,dsta)
                (:src-port . ,srcp) (:dst-port . ,dstp)))))))))

(defun reject-request (stream reason)
  (ecase reason
    (:too-many-requests
     (http-write-str
      stream
      "HTTP/1.1 429 Too Many Requests\r\n\
Connection: close\r\n\
Content-Length: 0\r\n\r\n"))
    (:server-overloaded
     (http-write-str
      stream
      "HTTP/1.1 503 Service Unavailable\r\n\
Connection: close\r\n\
Content-Length: 0\r\n\r\n")))
  (finish-output stream)
  (ignore-errors (close stream)))

(defun report-metrics ()
  (let ((report-interval-secs 10))
    (loop
     (format t "~a~%" (lists.metrics:assemble-metrics report-interval-secs))
     (sleep report-interval-secs))))

(defun client-addr->ip-addr (client-addr)
  (make-ip-addr
   :version (if (= 4 (length client-addr)) 4 6)
   :addr (uint-from-buffer (* 8 (length client-addr)) client-addr 0)))

(defun read-proxy-protocol-v2-to-ip-addr (stream)
  (let* ((addr-info (read-proxy-protocol-v2 stream))
         (src-addr (cdr (assoc :src-addr addr-info))))
    (if (eq :ipv4 (car (assoc :proto addr-info)))
        (make-ip-addr :version 4 :addr src-addr)
        (make-ip-addr :version 6 :addr src-addr))))
   
(defun start-tcp-server (port &key proxy-protocol)
  (sb-thread:make-thread #'metrics:start-tick-loop :name "metrics")
  ;; (sb-thread:make-thread #'report-metrics :name "metrics reporting")
  (let ((socket (create-and-bind-tcp-socket port)))
    (dotimes (i *thread-count*)
      (sb-thread:make-thread #'worker-loop :name (format nil "worker ~d" i)))
    (loop
     (multiple-value-bind (client-sock client-address) (socket-accept socket)
       (let* ((req-id (compute-request-id))
              (csstream (sock-make-stream client-sock))
              (client-ip
               (case proxy-protocol
                 ((nil) (client-addr->ip-addr client-address))
                 (:v1 (make-ip-addr :version 4 :addr 0))
                 (:v2 (read-proxy-protocol-v2-to-ip-addr csstream)))))
         (if (not client-ip)
             (progn
               (format t "~a: Failed to find client IP~%" req-id)
               (close csstream)
               (sb-bsd-sockets:socket-close client-sock))
             (progn
               (when *log-requests*
                 (format t "~a: ~a~%" req-id (format-ip-addr client-ip)))
               (multiple-value-bind (enqueued? reject-reason)
                   (enqueue-client client-ip req-id client-sock csstream)
                 (when (not enqueued?)
                   (reject-request csstream reject-reason))))))))))
(export 'start-tcp-server)

(defun start-tcp-server-thread (&rest args)
  (sb-thread:make-thread (lambda () (apply #'start-tcp-server args))
                         :name "server"))
(export 'start-tcp-server-thread)
