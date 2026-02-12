(load (merge-pathnames #p"quicklisp/setup.lisp"
                        (user-homedir-pathname)))
(let ((*standard-output* (make-broadcast-stream)))
  (ql:quickload '(:cl-argon2 :ironclad :sqlite :trivial-utf-8 :yason)))
