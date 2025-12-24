(defpackage :lists-server.commands
  (:use :cl :lists-server.utils)
  (:local-nicknames (:ls :lists-server))
  (:export dispatch main))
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
 :serve
 (lambda (args)
   (declare (ignore args))
   (lists-server::start-server-thread)))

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

(defun main ()
  (let ((exe (car sb-ext:*posix-argv*))
	(command-and-args (cdr sb-ext:*posix-argv*)))
    (declare (ignore exe))
    (dispatch command-and-args)))
