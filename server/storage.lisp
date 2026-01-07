(defpackage :lists-server.storage
  (:use :cl :lists-server.utils)
  (:local-nicknames (:options :lists-server.options))
  (:export db-path with-open-list-db db-exists create-db
           add set-status move-up move-down del read-list))
(in-package :lists-server.storage)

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
          (sqlite:with-open-database (db dbp)
            (sqlite:execute-non-query db (read-file "schema.sql")))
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
  (sqlite:execute-non-query
   db
   "update list set status=? where label=?"
   status label)
  (list 's label status))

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
  (handler-case
      (with-open-list-db (db list-id)
        (values
         (sqlite:execute-to-list
          db "select status,ord,label from list order by ord")
         t))
    (sqlite:sqlite-error (e)
      (if (eq :cantopen (sqlite:sqlite-error-code e))
          (values nil nil)
          (error e)))))
