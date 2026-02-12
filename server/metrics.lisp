(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :lists.metrics)
    (defpackage :lists.metrics
      (:use :cl))))
(in-package :lists.metrics)

(defparameter +counters-categorized+ nil)

(defmacro defmid (category name index)
  `(progn
     (push (cons ',category ,index) +counters-categorized+)
     (defconstant ,name ,index)
     (export ',name)))

(defmid (:responses :2xx :200) +response-200+ 0)
(defmid (:responses :2xx :201) +response-201+ 1)
(defmid (:responses :2xx :204) +response-204+ 2)
(defmid (:responses :3xx :301) +response-301+ 3)
(defmid (:responses :4xx :400) +response-400+ 4)
(defmid (:responses :4xx :401) +response-401+ 5)
(defmid (:responses :4xx :404) +response-404+ 6)
(defmid (:responses :4xx :405) +response-405+ 7)
(defmid (:responses :4xx :408) +response-408+ 8)
(defmid (:responses :4xx :411) +response-411+ 9)
(defmid (:responses :4xx :413) +response-413+ 10)
(defmid (:responses :5xx :500) +response-500+ 11)

(defconstant +counter-count+ 11)

(defparameter *thread-metrics*
  (make-array +counter-count+ :element-type 'fixnum :initial-element 0))
(export '*thread-metrics*)

(defmacro count! (metric-id)
  `(incf (aref *thread-metrics* ,metric-id)))
(export 'count!)

(defconstant +latency-buckets+ 32)

(defparameter *latency-ub-ms*
  #(1 10 20 40 80 160 320 640 1280 2560 5120 10240 20480 40960 81920)) ; ms

;;
;; Aggregation
;;

(defconstant +bucket-count+ 600) ; 10 minutes of 1-second buckets

(defstruct bucket
  (timestamp 0 :type fixnum) ; monotonic second
  (counts (make-array +counter-count+ :element-type 'fixnum :initial-element 0)))

(defparameter *buckets*
  (make-array +bucket-count+))

(dotimes (i +bucket-count+)
  (setf (aref *buckets* i) (make-bucket)))

(defparameter *current-second* 0)
(defparameter *current-index* 0)
(defparameter *publish-lock* (bt:make-lock))

(defun aggregate (seconds)
  (let ((result (make-array +counter-count+ :element-type 'fixnum :initial-element 0))
        (now *current-second*))
    (dotimes (i seconds)
      (let* ((sec (- now i))
             (idx (mod sec +bucket-count+))
             (bucket (aref *buckets* idx)))
        (when (= (bucket-timestamp bucket) sec)
          (let ((counts (bucket-counts bucket)))
            (dotimes (m +counter-count+)
              (incf (aref result m)
                    (aref counts m)))))))
    result))
(export 'aggregate)

(defparameter *workers* (make-array 0 :adjustable t :fill-pointer 0))

(defun register-worker! ()
  (bt:with-lock-held (*publish-lock*)
    (vector-push-extend *thread-metrics* *workers*)))
(export 'register-worker!)

(defun tick! (now-second)
  (bt:with-lock-held (*publish-lock*)
    (let* ((index (mod now-second +bucket-count+))
           (bucket (aref *buckets* index))
           (counts (bucket-counts bucket)))

      ;; reset bucket if reused
      (unless (= (bucket-timestamp bucket) now-second)
        (setf (bucket-timestamp bucket) now-second)
        (dotimes (i +counter-count+)
          (setf (aref counts i) 0)))

      ;; merge worker counters
      (dotimes (w (length *workers*))
        (let ((local (aref *workers* w)))
          (dotimes (i +counter-count+)
            (incf (aref counts i) (aref local i))
            (setf (aref local i) 0))))

      (setf *current-second* now-second
            *current-index* index))))

(defconstant +ticks-per-second+ internal-time-units-per-second)

(declaim (inline monotonic-seconds))
(defun monotonic-seconds ()
  (floor (get-internal-real-time) +ticks-per-second+))

(defun start-tick-loop ()
  (let ((last-second (monotonic-seconds)))
    (loop
      (let ((now (monotonic-seconds)))
        (when (> now last-second)
          ;; catch up if we missed seconds
          (loop for s from (1+ last-second) to now
                do (tick! s))
          (setf last-second now)))

      ;; sleep until just before next second boundary
      (sleep 0.01))))
(export 'start-tick-loop)

;;
;; Reporting
;;

(defun group (cats-and-counts)
  (let ((first-cats (remove-duplicates (mapcar #'caar cats-and-counts))))
    (when (remove 'nil first-cats)
      (mapcar
       #'(lambda (cat)
           (let ((leaves (mapcar
                          #'(lambda (cat-and-count)
                              (list (cdar cat-and-count) (cadr cat-and-count)))
                          (remove-if-not
                           #'(lambda (x) (eq cat (caar x)))
                           cats-and-counts))))
             (list*
              cat
              (reduce #'+ (mapcar #'cadr leaves))
              (nreverse (group leaves)))))
       first-cats))))

(defun assemble-metrics (secs)
  (let ((metrics (aggregate secs)))
    (group
     (mapcar #'(lambda (x)
                 (list (car x) (aref metrics (cdr x))))
             +counters-categorized+))))
(export 'assemble-metrics)

(defun format-metrics (secs)
  (with-output-to-string (out)
    (labels ((format-lvl (lvl metrics)
               (format out "~va~a ~a~%" lvl "" (car metrics) (cadr metrics))
               (when (cddr metrics)
                 (mapcar #'(lambda (m) (format-lvl (1+ lvl) m)) (cddr metrics)))))
      (let ((metrics (assemble-metrics secs)))
        (mapcar #'(lambda (m) (format-lvl 0 m)) metrics)))))
(export 'format-metrics)
    
      
