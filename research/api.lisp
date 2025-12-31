(defpackage :fair-positional-queue
  (:use :cl))

(in-package :fair-positional-queue)

;;; Data structures
(defstruct request
  id
  ip
  path
  timestamp)

(defvar *request-queue* '()
  "Single queue with fair positioning")

(defvar *queue-lock* (bt:make-lock "queue-lock"))

(defvar *queue-condition* (bt:make-condition-variable :name "queue-condition"))

;;; Core operations

(defun count-ip-in-queue (ip queue)
  "Count how many requests from this IP are in the queue"
  (count-if (lambda (req) (string= ip (request-ip req))) queue))

(defun count-ip-before-position (ip queue position)
  "Count how many requests from this IP appear before given position"
  (count-if (lambda (req) (string= ip (request-ip req)))
            (subseq queue 0 position)))

(defun find-insertion-position (ip queue)
  "Find position to insert: after all requests whose IP has <= same count.
   
   Algorithm: A new request from IP X (which already has N requests queued)
   should be placed after all requests from IPs that have N or fewer requests."
  (let ((current-ip-count (count-ip-in-queue ip queue)))
    ;; We're adding the (N+1)th request from this IP
    ;; It should go after all requests from IPs with counts 1..N
    (loop for pos from 0 to (length queue)
          for req in (append queue (list nil))  ; nil sentinel for end check
          
          ;; Count how many from current IP we've passed
          with same-ip-seen = 0
          
          ;; At each position, count requests from the IP at that position
          for ip-at-pos = (and req (request-ip req))
          for count-at-pos = (and ip-at-pos 
                                  (count-ip-in-queue ip-at-pos queue))
          
          ;; Track how many of our own IP we've passed
          when (and req (string= ip (request-ip req)))
            do (incf same-ip-seen)
          
          ;; Insert when we've passed all our existing requests
          ;; AND the next position has more requests from its IP than we will have
          when (and (= same-ip-seen current-ip-count)
                    (or (null req)  ; End of queue
                        (> count-at-pos current-ip-count)))
            return pos
          
          finally (return (length queue)))))
(defun find-insertion-position (ip queue)
  "Find position by searching backwards. Insert after the last request
   from an IP that has count < (our count + 1)."
  (let ((current-ip-count (count-ip-in-queue ip queue)))
    ;; We will have (current-ip-count + 1) requests after insertion
    (let ((our-new-count (1+ current-ip-count)))
      (loop for pos from (1- (length queue)) downto -1
            
            when (< pos 0)
              return 0  ; Insert at front
            
            for req = (nth pos queue)
            for req-ip = (request-ip req)
            for req-ip-count = (count-ip-in-queue req-ip queue)
            
            ;; Insert after this position if this IP has < our new count
            when (< req-ip-count our-new-count)
              return (1+ pos)
            
            finally (return 0)))))

(defun insert-at-position (item list position)
  "Insert item at given position in list"
  (if (zerop position)
      (cons item list)
      (let ((before (subseq list 0 position))
            (after (subseq list position)))
        (append before (list item) after))))

(defun enqueue-request (ip path)
  "Add request to queue at fair position based on IP count"
  (bt:with-lock-held (*queue-lock*)
    (let* ((req (make-request :id (gensym "REQ-")
                              :ip ip
                              :path path
                              :timestamp (get-universal-time)))
           (same-ip-count (count-ip-in-queue ip *request-queue*))
           (position (find-insertion-position ip *request-queue*)))
      
      (setf *request-queue* 
            (insert-at-position req *request-queue* position))
      
      (bt:condition-notify *queue-condition*)
      
      (format t "~A from ~A enqueued at position ~D (already had ~D from this IP)~%"
              (request-id req) ip position same-ip-count)
      
      req)))

(defun dequeue-request ()
  "Remove and return next request from front of queue (blocking if empty)"
  (bt:with-lock-held (*queue-lock*)
    (loop while (null *request-queue*)
          do (bt:condition-wait *queue-condition* *queue-lock*))
    
    (let ((req (pop *request-queue*)))
      (format t "~A dequeued for processing~%" (request-id req))
      req)))

;;; Worker thread

(defun process-request (req)
  "Simulate processing a request"
  (format t "Processing ~A from ~A: ~A~%" 
          (request-id req)
          (request-ip req)
          (request-path req))
  (sleep (+ 1 (random 2.0)))
  (format t "Finished ~A~%" (request-id req)))

(defun worker-thread ()
  "Worker that processes requests from the queue"
  (loop
    (let ((req (dequeue-request)))
      (process-request req))))

(defun start-workers (n)
  "Start N worker threads"
  (loop repeat n
        collect (bt:make-thread #'worker-thread 
                                :name (format nil "worker-~D" (gensym)))))

;;; Inspection utilities

(defun queue-status ()
  "Print current queue status"
  (bt:with-lock-held (*queue-lock*)
    (format t "~%=== Queue Status ===~%")
    (format t "Queue: ")
    (dolist (req *request-queue*)
      (format t "~A " (request-ip req)))
    (terpri)))

;;; Example usage

(defun test-sequence ()
  "Test the exact sequence from the problem description"
  (format t "~%Starting test sequence...~%~%")
  
  (enqueue-request "A" "/1")
  (queue-status)  ; Should be: [A]
  
  (enqueue-request "B" "/1")
  (queue-status)  ; Should be: [A B]
  
  (enqueue-request "A" "/2")
  (queue-status)  ; Should be: [A B A]
  
  (enqueue-request "B" "/2")
  (queue-status)  ; Should be: [A B A B]
  
  (enqueue-request "C" "/1")
  (queue-status)  ; Should be: [A B C A B]
  
  (enqueue-request "A" "/3")
  (queue-status)  ; Should be: [A B C A B A]
  
  (enqueue-request "C" "/2")
  (queue-status)  ; Should be: [A B C A C B A]
  )
