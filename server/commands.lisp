(defpackage :lists-server.commands
  (:use :cl :lists-server.utils)
  (:local-nicknames (:ls :lists-server) (:options :lists-server.options))
  (:export dispatch main read-dispatch read->main))
(in-package :lists-server.commands)

(defparameter *commands* nil)

(defun add-command (command fn)
  (setf *commands* (append *commands* (list (cons command fn)))))

(add-command
 nil
 (lambda (args)
   (declare (ignore args))
   (format t "Specify a command.")))

(add-command
 :echo
 (lambda (args)
   (format t "Heard: ~a~%" args)))

(add-command
 :options
 (lambda (args)
   (declare (ignore args))
   (dolist (o '(options:*data-dir*))
     (format t "~a: ~a~%" o (symbol-value o)))))

#|
(add-command
 :serve
 (lambda (args)
   (declare (ignore args))
   (lists-server::start-server-thread)))
|#

(add-command
 :validate-challenge-suffix
 (lambda (args)
   (destructuring-bind (c &optional list-id suffix) args
     (declare (ignore c))
     (if (not (and list-id suffix))
	 (format *error-output* "Missing list-id and suffix.")
	 (if (lists-server::challenge-response-suffix-valid-p list-id suffix)
	     (format t "Valid.")
	     (format t "Not valid."))))))

(add-command
 :compute-pow
 (lambda (args)
   (destructuring-bind (c &optional list-id) args
     (declare (ignore c))
     (if (not list-id)
	 (format *error-output* "Missing list-id.~%")
	 (let ((iterations (ls::compute-pow list-id)))
	   (if iterations
	       (format t "Proof of work iterations: ~a~%" iterations)
	       (format t "No solution found.~%")))))))

(defun dispatch (args)
  (let* ((command (car args))
         (kw (string->keyword command))
	 (slot (assoc kw *commands*)))
    (if slot
	(funcall (cdr slot) args)
	(format *error-output* "Command not found: ~a~%" command))))

(defun parse-options (options)
  (mapcar
   (lambda (s)
     (unless (and (> (length s) 1) (char= (char s 0) #\-))
       (error "Invalid argument: ~A" s))
     (let* ((body (subseq s 1))
            (eq-pos (position #\= body)))
       (if eq-pos
           (cons (intern (string-upcase (subseq body 0 eq-pos)) :keyword)
                 (subseq body (1+ eq-pos)))
           (cons (intern (string-upcase body) :keyword)
                 t))))
   options))

(defun collect-global-options (args)
  (loop for rest on args
        while (and rest (char= (char (car rest) 0) #\-))
        collect (car rest) into options
        finally (return (values options rest))))

(defmacro mvb (vars form &body body)
  `(multiple-value-bind ,vars ,form ,@body))

(defun process-string-args (args)
  (multiple-value-bind (opts args) (collect-global-options args)
    (let* ((opts (parse-options opts))
           (options:*data-dir* (or (cdr (assoc :data-dir opts)) options:*data-dir*)))
      (dispatch args))))

(defun main ()
  (let ((exe (car sb-ext:*posix-argv*)))
    (declare (ignore exe))
    (process-string-args (cdr sb-ext:*posix-argv*))))

(defun read-dispatch (stream subchar arg)
  (declare (ignore subchar arg))
  (let ((args (read-delimited-list #\; stream t)))
    `(dispatch
      ',(mapcar (lambda (s) (string s)) args))))

(defun read->main (stream subchar arg)
  (declare (ignore subchar arg))
  (let ((args (read-delimited-list #\; stream t)))
    `(process-string-args
      ',(mapcar (lambda (s) (string s)) args))))
