(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :lists.storage)
    (defpackage :lists.storage
      (:use :cl :lists.utils)
      (:local-nicknames (:options :lists.options))
      (:export db-path with-open-list-db db-exists create-db
               add set-status move-up move-down del read-list))))
(in-package :lists.storage)

(defun db-path (list-id)
  (format nil "~a/~a/~a/~a/~a.sqlite"
          options:*data-dir*
          (subseq list-id 0 2)
          (subseq list-id 2 4)
          (subseq list-id 5 7)
          list-id))

(defmacro with-open-list-db ((db list-id) &body body)
  `(sqlite:with-open-database (,db (db-path ,list-id))
     ,@body))

(defun db-exists (list-id)
  (probe-file (db-path list-id)))

(defun create-db (list-id)
  (let ((dbp (db-path list-id)))
    (ensure-directories-exist dbp)
    (if (probe-file dbp)
        nil
        (progn
          (uiop:run-program (append options:*sqlite3-cmd* (list dbp ".read schema.sql")))
          t))))

(defun add (db label &key (gap 1000000000))
  (let ((new-order (sqlite:execute-single
                    db
                    "
insert into list (label,status,ord)
values (?,'u',coalesce((select max(ord) from list), 0) + ?)
returning ord
"
                    label gap)))
    (list 'a label new-order)))

(defun set-status (db label status)
  (list
   's
   label
   (sqlite:execute-single
    db
    "update list set status=? where label=? returning status"
    status label)))

(defun move-up (db label &key (gap 1000000000))
  (let ((new-order (sqlite:execute-single
                    db
                    "
update list
set ord=coalesce(
  (
    select (a.ord + b.ord) / 2
      from list a
      join list b on b.ord < a.ord
      where a.ord < (select ord from list where label=?)
      order by a.ord desc
      limit 1
  ),
  (
    select ord - ?
    from list
    where ord < (select ord from list where label=?)
    order by ord desc
    limit 1
  )
)
where label=?
returning ord
"
                    label gap label label)))
    (list 'u label new-order)))
  
(defun move-down (db label &key (gap 1000000000))
  (let ((new-order (sqlite:execute-single
                    db
                    "
update list
set ord=coalesce(
  (
    select (a.ord + b.ord) / 2
    from list a
    join list b on b.ord > a.ord
    where a.ord > (select ord from list where label=?)
    order by a.ord asc
    limit 1
  ),
  (
    select ord + ?
    from list
    where ord > (select ord from list where label=?)
    order by ord asc
    limit 1
  )
)
where label=?
returning ord
"
                    label gap label label)))
    (list 'd label new-order)))

(defun del (db label)
  (let ((deleted? (sqlite:execute-single
                   db "delete from list where label=? returning 1" label)))
    (list 'x label deleted?)))

(defun read-list (list-id)
  (if (db-exists list-id)
      (with-open-list-db (db list-id)
        (values
         (sqlite:execute-to-list
          db "select status,ord,label from list order by ord")
         t))
      (values nil nil)))

(defun read-config (list-id)
  (if (db-exists list-id)
      (with-open-list-db (db list-id)
        (values
         (mapcar (lambda (x) (apply #'cons x))
                 (sqlite:execute-to-list db "select k,v from config"))
         t))
      (values nil nil)))
(export 'read-config)

(defun write-config-values (list-id alist)
  (when (db-exists list-id)
    (with-open-list-db (db list-id)
      (dolist (kv alist)
        (sqlite:execute-single db "
insert into config (k,v) values (?,?)
on conflict(k) do update set v=excluded.v
"
                               (string-downcase (symbol-name (car kv))) (cdr kv))))))
(export 'write-config-values)
