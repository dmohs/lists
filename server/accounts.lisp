(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :accounts)
    (defpackage :accounts
      (:use :cl :lists.http :lists.req :lists.utils)
      (:local-nicknames (:options :lists.options)))))
(in-package :accounts)

(defmacro with-accounts-db ((db) &body body)
  `(sqlite:with-open-database (,db (format nil "~a/accounts.sqlite3" options:*data-dir*))
     (sqlite:execute-non-query ,db "pragma synchronous = NORMAL")
     (sqlite:execute-non-query ,db "pragma foreign_keys = ON")
     ,@body))

(defun username-exists-p (username)
  (with-accounts-db (db)
    (sqlite:execute-single
     db "select username from accounts where username=?" username)))
(export 'username-exists-p)

(defun create (username password)
  (with-accounts-db (db)
    (sqlite:execute-non-query
     db "insert into accounts (username,saltedhash) values (?,?)"
       username (cl-argon2:argon2-hash-encoded password (cl-argon2:generate-salt)))))
(export 'create)

(defun delete-account (username)
  (with-accounts-db (db)
    (sqlite:execute-non-query
     db "delete from accounts where username=?" username)))
(export 'delete-account)

(defun password-matches-p (username password)
  (with-accounts-db (db)
    (let ((salted-hash
           (sqlite:execute-single
            db "select saltedhash from accounts where username=?" username)))
      (cl-argon2:verify-password salted-hash password))))
(export 'password-matches-p)

(defun create-session (username)
  (let* ((creation (get-universal-time))
         (expiration (+ creation 3600)) ; 1 hour
         (key (random-string-from-alphabet 32 "abcdefghijklmnopqrstuvwxyz0123456789")))
    (with-accounts-db (db)
      (sqlite:execute-non-query
       db "delete from sessions where expiration<?" creation)
      (sqlite:execute-non-query
       db "insert into sessions (username,sessionkey,creation,expiration) values (?,?,?,?)"
       username key creation expiration))
    (values key expiration)))
(export 'create-session)

(defun delete-session (key)
  (with-accounts-db (db)
    (sqlite:execute-non-query
     db "delete from sessions where sessionkey=?" key)))

(defun get-session (key)
  (with-accounts-db (db)
    (sqlite:execute-one-row-m-v
     db "select username,expiration from sessions where sessionkey=?" key)))

(defun maybe-insert-list-id (username list-id)
  (with-accounts-db (db)
    (sqlite:execute-non-query
     db "insert into lists (username,listid) values (?,?)
         on conflict (username,listid) do nothing" username list-id)))

(defun get-list-ids (username)
  (mapcar
   #'car
   (with-accounts-db (db)
     (sqlite:execute-to-list db "select listid from lists where username=?" username))))

(defun handle-create-user (req)
  (with-request-timeout (req 3)
    (with-json-body (req 1000 alist)
      (let ((username (cdr (assoc :username alist)))
            (password (cdr (assoc :password alist))))
        (create username password)
        (finish-201-created req)))))
(export 'handle-create-user)

(defun create-session-cookie (key exp)
  (let ((max-age (- exp (get-universal-time))))
    (format
     nil "session=~a; Path=/api; HttpOnly; SameSite=Strict; Max-Age=~a"
     key max-age)))

(defun finish-session-created (req session-key exp)
  (req-log req "201 Created")
  (->! (req-stream req) respond-201-created
       (http-write-ln
        (format nil "set-cookie: ~a" (create-session-cookie session-key exp)))
       h-close
       h-end
       finish-output))

(defun handle-create-session (req username)
  (with-request-timeout (req 3)
    (with-json-body (req 1000 alist)
      (let ((password (cdr (assoc :password alist))))
        (if (password-matches-p username password)
            (multiple-value-bind (session-key expiration) (create-session username)
              (finish-session-created req session-key expiration))
            (finish-400-bad-request req "Account not found"))))))
(export 'handle-create-session)

(defun finish-session-deleted (req session-key)
  (req-log req "204 No Content")
  (->! (req-stream req) respond-204-no-content
       (http-write-ln
        (format
         nil "set-cookie: ~a" (create-session-cookie session-key (get-universal-time))))
       h-close
       h-end
       finish-output))

(defun read-session-key (req)
 (let* ((cookie (cdr (assoc "Cookie" (req-headers req) :test #'equalp)))
        (parts (string-split cookie :split-ch #\=))
        (value (cadr parts)))
   (when value (string-trim '(#\Space #\Tab #\Newline) value))))

(defmacro with-session ((req username exp &optional key) &body body)
  (let ((sk-var (or key (gensym "session-key-"))))
    `(let ((,sk-var (read-session-key ,req)))
       (if (null ,sk-var)
           (finish-400-bad-request ,req "Missing session key")
           (multiple-value-bind (,username ,exp) (get-session ,sk-var)
             (declare (ignorable ,exp))
             (if (null ,username)
                 (finish-400-bad-request ,req "Invalid session key") 
                 (progn ,@body)))))))

(defun handle-get-session (req)
  (with-session (req username exp)
    (finish-http-stream
     req :body `((:username . ,username) (:exp . ,exp)) :encode :json)))
(export 'handle-get-session)

(defun handle-delete-session (req)
  (with-session (req username exp session-key)
    (delete-session session-key)
    (finish-session-deleted req session-key)))
(export 'handle-delete-session)

(defun handle-merge-lists (req)
  (with-session (req username exp)
    (with-request-timeout (req 3)
      (with-json-body (req 1000 list-ids)
        (dolist (id list-ids)
          (maybe-insert-list-id username id))
        (finish-http-stream
         req :body (get-list-ids username) :encode :json)))))
(export 'handle-merge-lists) 
