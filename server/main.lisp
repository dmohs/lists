(load (merge-pathnames #p"quicklisp/setup.lisp"
                        (user-homedir-pathname)))
(let ((*standard-output* (make-broadcast-stream)))
  (ql:quickload '(:cl-json :ironclad :trivial-utf-8)))

(load "data.lisp")
(load "utils.lisp")
(load "verhoeff.lisp")
(load "package.lisp")
(load "req.lisp")
(load "http.lisp")
(load "request-handler.lisp")
(load "challenge.lisp")
(load "handle-get-list.lisp")
(load "ui.lisp")
(load "server-queue.lisp")
(load "commands.lisp")

;(ql:quickload :slynk)
;(slynk:create-server :port 4005 :dont-close t)
;(format t "Slynk server started.~%")

;; For convenient use in the REPL
(eval-when (:compile-toplevel :load-toplevel :execute)
  (when (find-package :cl-user)
    (add-package-local-nickname :lsc :lists-server.commands :cl-user)
    (add-package-local-nickname :utils :lists-server.utils :cl-user)))

(defun read-dispatch (stream subchar arg)
  (declare (ignore subchar arg))
  (let ((args (read-delimited-list #\; stream t)))
    `(lists-server.commands:dispatch
      ',(mapcar (lambda (s) (string s)) args))))

(set-dispatch-macro-character #\# #\d #'read-dispatch)

(defun fatal-error-handler (condition hook)
  (declare (ignore hook))
  (format *error-output* "~&Unhandled error: ~a~%" condition)
  (sb-debug:print-backtrace :stream *error-output*)
  (finish-output *error-output*)
  (sb-ext:exit :code 1))

;; Uncomment to quit on error:
;; (setf sb-ext:*invoke-debugger-hook* #'fatal-error-handler)

(defun sigint-handler (sig info context)
  (declare (ignore info context))
  (format *error-output* "~&SIGINT (~a) received, exiting...~%" sig)
  (finish-output *error-output*)
  (sb-ext:exit :code 130))

;; Uncomment to quit on Ctrl-c
;; (sb-sys:enable-interrupt sb-unix:sigint #'sigint-handler)

#+(or)
(setf *debugger-hook*
      (lambda (c h)
        (declare (ignore c h))
        (invoke-restart 'abort)))

(setf *debugger-hook*
      (lambda (condition hook)
        (declare (ignore hook))
        (princ condition *debug-io*)
        (sb-debug:print-backtrace)
        (invoke-restart 'continue)))
