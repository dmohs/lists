(in-package :lists-server)

(defvar +attrs-marker+ :%element-attrs%)

+(or)
(defun mkats (&rest kvs)
  (let ((alist nil))
    (loop for (k v) on kvs by #'cddr
          do (push (cons k v) alist))
    (nreverse alist)))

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

(defun render-page (stream title body)
  (format stream "<!doctype html>~%")
  (render-html
   stream
   `(:html (attrs :lang "en")
           (:head (attrs :charset "utf-8")
                  (:title ,title))
           ,body)))

(defun render-list (l)
  `(:div (attrs :style "white-space: pre-wrap; font-family: monospace;")
         ,(string-join (mapcar #'(lambda (x)
                                   (format nil "~a ~a (~a)"
                                           (if (eq (car x) 'c) "X" "_")
                                           (caddr x)
                                           (cadr x)))
                               l)
                       nls)))

(defun render-list-ui (req list-id)
  (if (eq :get (req-method req))
      (if-let (l (read-list list-id))
          (let* ((html (with-output-to-string (s)
                         (render-page s (format nil "List ~a" list-id)
                                      `(:body ,(render-list l))))))
            (->! (req-stream req) respond-200-ok
                 h-text/html
                 (h-content-length (length html))
                 h-close
                 h-end
                 (write-str html)
                 finish-output))
	  (finish-404-not-found req))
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
