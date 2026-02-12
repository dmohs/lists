(load "deps.lisp")
(load "utils.lisp")
(load "options.lisp")
(load "metrics.lisp")
(load "verhoeff.lisp")
(load "storage.lisp")
(load "req.lisp")
(load "http.lisp")
(load "challenge.lisp")
(load "list.lisp")
(load "accounts.lisp")
(load "dispatch.lisp")
(load "server.lisp")
(load "commands.lisp")

;(ql:quickload :slynk)
;(slynk:create-server :port 4005 :dont-close t)
;(format t "Slynk server started.~%")

;; For convenient use in the REPL
(eval-when (:compile-toplevel :load-toplevel :execute)
  (when (find-package :cl-user)
    (add-package-local-nickname :lsc :lists.commands :cl-user)
    (add-package-local-nickname :utils :lists.utils :cl-user)))

(set-dispatch-macro-character #\# #\d #'lists.commands:read-dispatch)
(set-dispatch-macro-character #\# #\c #'lists.commands:read->main)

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

#+(or)
(setf *debugger-hook*
      (lambda (condition hook)
        (declare (ignore hook))
        (princ condition *debug-io*)
        (sb-debug:print-backtrace)
        (invoke-restart 'continue)))

(defun cl-user::nick (pkg-name nickname)
  (add-package-local-nickname nickname pkg-name :cl-user))
