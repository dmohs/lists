(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :lists.dispatch)
    (defpackage :lists.dispatch
      (:use :cl :sb-bsd-sockets
            :lists.challenge :lists.http :lists.list :lists.options :lists.req
            :lists.utils)
      (:local-nicknames (:verhoeff :lists.verhoeff)))))
(in-package :lists.dispatch)

(defparameter *list-groups* '(5 4)) ; n groups of m digits each
(defparameter *group-sep* #\-)

(defun http-date ()
  (multiple-value-bind (sec min hour day month year)
      (decode-universal-time (get-universal-time))
    (format nil "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d"
            year month day hour min sec)))

(defun parse-request-line (line)
  (destructuring-bind (method path version)
      (string-split line :split-ch #\Space)
    (values (intern (string-upcase method) :keyword) path version)))

(defun read-headers (stream)
    (let ((headers-acc nil))
      (loop for line = (string-right-trim '(#\Return) (read-line-octets stream))
	    while (and line (not (string= line "")))
	    do (push (split-header line) headers-acc))
      (nreverse headers-acc)))

(defmacro with-valid-pow-header ((req list-id) &body body)
  `(multiple-value-bind (valid? invalid-reason)
       (pow-valid-p (req-headers ,req) ,list-id)
     (if valid?
         (progn ,@body)
         (if (eq :missing invalid-reason)
             (finish-401-unauthorized
              ,req :code :pow-missing :message "Missing PoW header.")
             (finish-401-unauthorized
              ,req :code :pow-invalid :message "Incorrect PoW value.")))))

(defun dispatch-api-list-verb (req list-id verb)
  (cond
    ;; Challenge is the only one that does not require a PoW header, so perhaps it
    ;; belongs at GET /challenge/list-id.
    ((string= "challenge" verb)
     (with-methods (req)
       (:get (finish-http-stream
              req
              :body (lists.challenge:get-challenge-body list-id)
              :encode :json))))
    ((string= "changes" verb)
     (with-methods (req)
       (:post (with-valid-pow-header (req list-id)
                (handle-post-list-changes req list-id)))))
    ((string= "diff" verb)
     (with-methods (req)
       (:post (with-valid-pow-header (req list-id)
                (handle-create-diff req list-id)))))
    ((string= "config" verb)
     (with-methods (req)
       (:get (with-valid-pow-header (req list-id)
               (lists.list:handle-get-config req list-id)))
       (:post (with-valid-pow-header (req list-id)
                (lists.list:handle-post-config-values req list-id)))))
    (t (finish-404-not-found req))))

(defun parse-list-id (s)
  (when-let (groups (parse-groups s
                                  (car *list-groups*)
                                  (cadr *list-groups*)
                                  *group-sep*
                                  #'digit-char-p))
    (string-join groups "-")))

(defun handle-metrics (req search)
  (let* ((param (cdr (assoc "secs" search)))
         (secs (when param (parse-integer param :junk-allowed t))))
    (finish-200-text
     req
     (lists.metrics:format-metrics (or secs 10)))))

(defmacro with-valid-verhoeff ((req list-id) &body body)
  `(if (verhoeff:valid-p ,list-id)
       (progn ,@body)
       (let ((len (length ,list-id)))
         (finish-400-bad-request
          ,req
          (format nil "Bad check digit ~a. Expected ~a."
                  (subseq ,list-id (1- len))
                  (verhoeff:check-digit (subseq ,list-id 0 (1- len))))))))

(defun dispatch-usernames-verb (req path-parts)
  (if (null (car path-parts))
      (with-methods (req)
        (:post (accounts:handle-create-user req)))
      (let ((username (car path-parts))
            (verb (cadr path-parts)))
        (if (null verb)
            (with-methods (req)
              (:get (if (accounts:username-exists-p username)
                        (finish-200-ok req)
                        (finish-404-not-found req)))
              (:delete (progn (accounts:delete-account username)
                              (finish-200-ok req))))
            (if (string= "sessions" verb)
                (with-methods (req)
                  (:post (accounts:handle-create-session req username)))
                (finish-404-not-found req))))))

(defun dispatch-api (req path-parts search)
  (cond
    ((string= "lists" (car path-parts))
     (let ((list-id (parse-list-id (cadr path-parts))))
       (if list-id
           (with-valid-verhoeff (req list-id)
             (let ((list-verb (caddr path-parts)))
               (if (null list-verb)
                   (with-methods (req)
                     (:get (with-valid-pow-header (req list-id)
                             (handle-get-list req list-id)))
                     (:post (with-valid-pow-header (req list-id)
                              (handle-create-list req list-id))))
                   (dispatch-api-list-verb req list-id list-verb))))
           (finish-404-not-found req))))
    ((string= "usernames" (car path-parts))
     (dispatch-usernames-verb req (cdr path-parts)))
    ((string= "random-list-id" (car path-parts))
     (finish-http-stream req :body (random-list-id)))
    ((string= "session" (car path-parts))
     (cond
       ((null (cadr path-parts))
        (with-methods (req)
          (:get (accounts:handle-get-session req))
          (:delete (accounts:handle-delete-session req))))
       ((string= "lists" (cadr path-parts))
        (with-methods (req)
          (:post (accounts:handle-merge-lists req))))
       (t (finish-404-not-found req))))
    ((string= "metrics" (car path-parts)) (handle-metrics req search))
    (t (finish-404-not-found req))))

(defun dispatch-lists-endpoints (req path-parts)
  (if-let (list-id (parse-list-id (car path-parts)))
      (with-valid-verhoeff (req list-id)
        (with-methods (req)
          (:get (finish-with-file req "../webui/list/list.html"))))
    (finish-404-not-found req)))

(defun dispatch-static (req file-path-rel)
  (with-methods (req)
    (:get
     (let ((pathname (format nil "../webui/~a" file-path-rel)))
       (if (probe-file pathname)
           (finish-with-file req pathname)
           (finish-404-not-found req))))))

(defun dispatch-manual (req path-parts)
  (with-methods (req)
    (:get (if (null path-parts)
              (if (not (string-ends-with-p (req-path req) "/"))
                  (finish-301-moved-permanently req "/manual/")
                  (dispatch-static req "../docs/manual.html"))
              (dispatch-static
               req
               (string-join (append '("../docs") path-parts) "/"))))))

(defun dispatch-well-known (req path-parts)
  (with-methods (req)
    (:get (if (string= "assetlinks.json" (car path-parts))
              (dispatch-static req "../android/assetlinks.json")
              (finish-404-not-found req)))))
    
(defun dispatch (req)
  (let* ((path (normalize-path (decode-url (req-path req))))
         (path-and-search (string-split path :split-ch #\? :limit 2))
         (parts (string-split (car path-and-search) :split-ch #\/))
         (search (mapcar #'(lambda (kv)
                             (let ((pair (string-split kv :split-ch #\= :limit 2)))
                               (cons (car pair) (cadr pair))))
                         (cdr path-and-search)))
         (root (car parts)))
    ;; (format t "parts: ~s~%search: ~s~%" parts search)
    (cond
      ((string= ".well-known" root) (dispatch-well-known req (cdr parts)))
      ((string= "api" root) (dispatch-api req (cdr parts) search))
      ((string= "lists" root) (dispatch-lists-endpoints req (cdr parts)))
      ((string= "favicon.ico" root) (dispatch-static req "common/favicon.ico"))
      ((string= "manual" root) (dispatch-manual req (cdr parts)))
      ((string= "privacy-policy" root)
       (dispatch-static req "../docs/privacy-policy.html"))
      ((string= "static" root) (dispatch-static req (string-join (cdr parts) "/")))
      ((string= "time" root) (finish-200-text req (http-date)))
      ((null root) (dispatch-static req "index/index.html"))
      (t (finish-404-not-found req)))))

(defun handle-request (req-id stream)
  (if-let (line (read-line-octets stream))
      (multiple-value-bind (method path version) (parse-request-line line)
        (let* ((req (make-req :id req-id
                              :method method :path path :http-version version
                              :headers (read-headers stream)
                              :stream stream)))
          (when *log-requests*
            (format t "~a: ~a ~a~%" req-id method path))
          ;; (req-log req "headers: ~a" (req-headers req))
          (dispatch req)))
    (format t "~a: Empty request.~%" req-id)))
(export 'handle-request)
