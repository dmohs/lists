(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :lists.list)
    (defpackage :lists.list
      (:use :cl :sb-bsd-sockets
            :lists.challenge :lists.http :lists.req :lists.utils)
      (:local-nicknames (:verhoeff :lists.verhoeff)
                        (:storage :lists.storage)))))
(in-package :lists.list)

(defun random-list-id ()
  (let* ((digit-string (random-string-from-alphabet 19 "0123456789"))
         (list-id (string-join (partition-n digit-string 4) "-"))
         (check-digit (verhoeff:check-digit list-id)))
    (format nil "~a~a" list-id check-digit)))
(export 'random-list-id)

(defun handle-create-list (req list-id)
  (let ((created? (storage:create-db list-id)))
    (if created?
        (finish-201-created req)
        (finish-200-text req "Found."))))
(export 'handle-create-list)

(defun handle-get-list (req list-id)
  (multiple-value-bind (l exists?) (storage:read-list list-id)
    (if exists?
        (finish-http-stream req :body (apply #'vector l) :encode :json)
        (finish-404-not-found req))))
(export 'handle-get-list)

(defun apply-changes (list-id changes)
  (storage:with-open-list-db (db list-id)
    (let ((results '()))
      (dolist (op changes)
        (destructuring-bind (op-id label &rest args) op
          (push
           (case (string->keyword op-id)
             (:a (storage:add db label))
             (:s (apply #'storage:set-status db label args))
             (:u (storage:move-up db label))
             (:d (storage:move-down db label))
             (:x (storage:del db label))
             (:r (apply #'storage:rename db label args))
             (otherwise (list op-id :e "Invalid operator")))
           results)))
      (nreverse results))))

(defun handle-post-list-changes (req list-id)
  (with-request-timeout (req 3)
    (with-json-body (req 2000 changes)
      (if (and (consp changes)
               (every (lambda (e) (and (consp e) (>= (length e) 2)))
                      changes))
          (let ((results (apply-changes list-id changes)))
            (finish-http-stream req
                                :status #'respond-201-created
                                :body (apply #'vector results)
                                :encode :json))
          (finish-400-bad-request req "JSON has an incorrect shape")))))
(export 'handle-post-list-changes)

(defun handle-create-diff (req list-id)
  (with-request-timeout (req 3)
    (with-json-body (req 5000 given)
      (let ((stored (storage:read-list list-id)))
        (finish-http-stream req
                            :status #'respond-201-created
                            :body (equal stored given)
                            :encode :json)))))
(export 'handle-create-diff)

(defun handle-get-config (req list-id)
  (multiple-value-bind (c exists?) (storage:read-config list-id)
    (if exists?
        (finish-http-stream req :body c :encode :json)
        (finish-404-not-found req))))
(export 'handle-get-config)

(defun handle-post-config-values (req list-id)
  (with-request-timeout (req 3)
    (with-json-body (req 1000 alist)
      (storage:write-config-values list-id alist)
      (finish-http-stream req :body alist :encode :json))))
(export 'handle-post-config-values)
