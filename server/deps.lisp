(load (merge-pathnames #p"quicklisp/setup.lisp"
                        (user-homedir-pathname)))
(let ((*standard-output* (make-broadcast-stream)))
  (ql:quickload '(:ironclad :sqlite :trivial-utf-8 :yason)))
