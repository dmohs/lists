(load (merge-pathnames #p"quicklisp/setup.lisp"
                        (user-homedir-pathname)))
(let ((*standard-output* (make-broadcast-stream)))
  (ql:quickload '(:cl-json :ironclad :trivial-utf-8 :sqlite)))
