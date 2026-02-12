(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :lists.storage)
    (defpackage :lists.storage
      (:use :cl :lists.utils)
      (:local-nicknames (:options :lists.options)))))
(in-package :lists.storage)

(defparameter *ordering-gap* 1000000000)

(defun db-path (list-id)
  (format nil "~a/~a/~a/~a/~a.sqlite"
          options:*data-dir*
          (subseq list-id 0 2)
          (subseq list-id 2 4)
          (subseq list-id 5 7)
          list-id))
(export 'db-path)

(defmacro with-open-list-db ((db list-id) &body body)
  `(sqlite:with-open-database (,db (db-path ,list-id))
     (sqlite:execute-non-query ,db "pragma synchronous = NORMAL")
     (sqlite:execute-non-query ,db "pragma foreign_keys = ON")
     ,@body))
(export 'with-open-list-db)

(defmacro defsqlfun (name lambda-list &body body) ; Chat GPT
  (let* ((sql-var (car lambda-list))
         (args (cdr lambda-list)))
    `(let ((,sql-var (read-file ,(format nil "sql/~(~a~).sql" name))))
       (defun ,name ,args
         ,@body))))

(defun db-exists (list-id)
  (probe-file (db-path list-id)))
(export 'db-exists)

(defun create-db (list-id)
  (let ((dbp (db-path list-id)))
    (ensure-directories-exist dbp)
    (when (not (probe-file dbp))
      (uiop:run-program
       (append options:*sqlite3-cmd* (list dbp ".read sql/schema.sql")))
      t)))
(export 'create-db)

(defsqlfun add (sql db label)
  (let ((new-order (sqlite:execute-single db sql label *ordering-gap*)))
    (list 'a label new-order)))
(export 'add)

(defsqlfun set-status (sql db label status)
  (list 's label (sqlite:execute-single db sql status label)))
(export 'set-status)

(defsqlfun move-up (sql db label)
  (let ((new-order (sqlite:execute-single db sql label *ordering-gap* label)))
    (list 'u label new-order)))
(export 'move-up)
  
(defsqlfun move-down (sql db label)
  (let ((new-order (sqlite:execute-single db sql label *ordering-gap* label)))
    (list 'd label new-order)))
(export 'move-down)

(defsqlfun del (sql db label)
  (let ((deleted? (sqlite:execute-single db sql label)))
    (list 'x label deleted?)))
(export 'del)

(defsqlfun rename (sql db label new-label)
  (list 'r label (sqlite:execute-single db sql new-label label)))
(export 'rename)

(defsqlfun read-list (sql list-id)
  (if (db-exists list-id)
      (with-open-list-db (db list-id)
        (values (sqlite:execute-to-list db sql) t))
      (values nil nil)))
(export 'read-list)

(defsqlfun read-config (sql list-id)
  (if (db-exists list-id)
      (with-open-list-db (db list-id)
        (values
         (mapcar (lambda (x) (apply #'cons x))
                 (sqlite:execute-to-list db sql))
         t))
      (values nil nil)))
(export 'read-config)

(defsqlfun write-config-values (sql list-id alist)
  (when (db-exists list-id)
    (with-open-list-db (db list-id)
      (dolist (kv alist)
        (sqlite:execute-single
         db
         sql
         (string-downcase (symbol-name (car kv))) (cdr kv))))))
(export 'write-config-values)
