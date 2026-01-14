(in-package :lists-server)

(defvar +attrs-marker+ :%element-attrs%)

(defun attrs-p (x)
  (and (consp x)
       (eq (car x) 'lists-server::attrs)))

(defun render-html (stream node)
  (labels ((emit (fmt &rest args)
             (apply #'format stream fmt args))
           (render-node (n)
             (cond
               ((stringp n) (emit "~a" n))
               ((consp n) (apply #'render-el n))))
           (render-el (tag &rest parts)
             (let* ((first (car parts))
                    (attrs (when (attrs-p first)
                             (loop for (k v) on (cdr first) by #'cddr
                                   collect (cons k v))))
                    (rattrs (mapcar #'(lambda (a)
                                        (format nil "~(~a~)=\"~a\"" (car a) (cdr a)))
                                    attrs))
                    (children (if (attrs-p first) (cdr parts) parts)))
               (emit "<~(~a~)" tag)
               (if attrs (emit " ~a" (string-join rattrs " ")))
               (emit ">")
               (dolist (c children) (render-node c))
               (emit "</~(~a~)>" tag))))
    (render-node node)))

(defparameter %font-load-elements%
  `((:link (attrs :rel "preconnect" :href "https://fonts.googleapis.com"))
    (:link (attrs :rel "preconnect" :href "https://fonts.gstatic.com" :crossorigin t))
    (:link (attrs :href ,(string-concat
                          "https://fonts.googleapis.com/css2"
                          "?family=Fira+Code:wght@400;500;600&display=swap")
                  :rel "stylesheet"))))

(defun render-page (stream title body)
  (format stream "<!doctype html>~%")
  (render-html
   stream
   `(:html (attrs :lang "en")
           (:head (attrs :charset "utf-8")
                  (:meta (attrs :name "viewport"
                                :content "width=device-width, initial-scale=1"))
                  (:title ,title)
                  ,@%font-load-elements%
                  (:link (attrs :rel "stylesheet" :href "/static/root.css"))
                  (:link (attrs :rel "stylesheet" :href "/static/log.css"))
                  (:link (attrs :rel "stylesheet" :href "/static/list.css")))
           ,body)))

(defparameter list-root
  `(:div (attrs :id "list" :class "list")))

(defparameter log-root
  '(:div (attrs :class "log-root")
    (:h1 "log")
    (:div (attrs :id "log" :class "messages"))))
