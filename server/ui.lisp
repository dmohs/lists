(in-package :lists-server)

(defun content-type-from-ext (pathname)
  (cond
    ((some #'(lambda (suffix) (string-ends-with-p pathname suffix)) '(".js" ".mjs"))
     "text/javascript")
    ((string-ends-with-p pathname ".css") "text/css")
    ((string-ends-with-p pathname ".ico") "image/x-icon")
    ((string-ends-with-p pathname ".html") "text/html")
    ((string-ends-with-p pathname ".svg") "image/svg+xml")
    (t "text/plain")))

(defun finish-http-with-file (req pathname &key (buffer-size 8192))
  "Chat GPT. Copy PATHNAME to STREAM efficiently. Suitable for sockets or file streams."
  (let ((etype '(unsigned-byte 8)))
    (with-open-file (in pathname
                        :direction :input
                        :element-type etype)
      (let ((len (file-length in)))
        (->! (req-stream req) respond-200-ok
             (http-write-ln (format nil "content-type: ~a; charset=utf-8"
                                    (content-type-from-ext pathname)))
             (h-content-length len)
             h-close
             h-end)
        (let ((buffer (make-array buffer-size :element-type etype)))
          (loop for count = (read-sequence buffer in)
                while (> count 0)
                do (write-sequence buffer (req-stream req) :end count)))
        (req-log req "~a: ~a bytes" pathname len))))
  (finish-output (req-stream req)))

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

(defun render-list-ui-v1 (req list-id)
  (if (eq :get (req-method req))
      (let* ((html (with-output-to-string (s)
                     (render-page
                      s
                      (format nil "List ~a" list-id)
                      `(:body
                        (:script (attrs :src "/static/index.mjs"))
                        ,list-root
                        (:button (attrs :class "btn add") "Add Item")
                        (:div
                         (attrs :id "add-item" :class "hidden")
                         (:input (attrs :type "text" :autocapitalize "on")))
                        ,log-root)))))
        (->! (req-stream req) respond-200-ok
             h-text/html
             (h-content-length (length html))
             h-close
             h-end
             (http-write-str html)
             finish-output))
  (finish-405-method-not-allowed (req-stream req))))

(defun render-list-ui (req list-id)
  (declare (ignore list-id))
  (if (eq :get (req-method req))
      (finish-http-with-file req "static/index.html")
  (finish-405-method-not-allowed (req-stream req))))

(defun handle-ui-endpoints (req)
  (when (string-contains-at-p (req-path req) 0 "/lists/")
    (when-let (groups
               (parse-groups
                (subseq (req-path req) (length "/lists/"))
                (car *list-groups*) (cadr *list-groups*) *group-sep*
                #'digit-char-p))
      (let ((list-id (string-join groups "-")))
        (if (verhoeff:valid-p list-id)
            (render-list-ui
             (advance-path-index req (+ (length "/lists/") (list-id-length)))
             list-id)
            (let ((check-digit (verhoeff:check-digit
                                (subseq list-id 0 (1- (length list-id))))))
              (finish-400-bad-request
               req
               (format nil "Bad check digit ~a. Expected ~a."
                       (subseq list-id (1- (length list-id)))
                       check-digit))))))))

(add-handler #'handle-ui-endpoints)

(defun strf (fmt &rest args)
  (apply #'format nil fmt args))

(defun handle-static-endpoints (req)
  (when (string-contains-at-p (req-path req) 0 "/static/")
    (if (eq :get (req-method req))
        (let ((pathname (strf "static/~a"
                              (normalize-path
                               (decode-url
                                (subseq (req-path req) (length "/static/")))))))
          (if (probe-file pathname)
              (progn
                (finish-http-with-file req pathname)
                t)
              (finish-404-not-found req)))
        (finish-405-method-not-allowed (req-stream req)))))

(add-handler #'handle-static-endpoints)

(defun handle-favicon (req)
  (when (string= (req-path req) "/favicon.ico")
    (if (eq :get (req-method req))
        (progn
          (finish-http-with-file req "static/favicon.ico")
          t)
        (finish-405-method-not-allowed (req-stream req)))))
  
(add-handler #'handle-favicon)
