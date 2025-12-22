(in-package :lists-server)

(defmacro when-let ((var expr) &body body)
  `(let ((,var ,expr))
     (when ,var
       ,@body)))

(defmacro if-let ((var expr) &body body)
  `(let ((,var ,expr))
     (if ,var
       ,@body)))

(defmacro -> (x &rest forms)
  (reduce
   (lambda (acc form)
     (if (listp form)
         (append (list (car form) acc) (cdr form))
         (list form acc)))
   forms
   :initial-value x))

(defmacro ->! (x &rest forms)
  `(progn
     ,@(mapcar (lambda (f)
                 (if (listp f)
                     `(,(car f) ,x ,@(cdr f))
                     `(,f ,x)))
               forms)
     ,x))

(defun split-on-space (line)
  (let ((result '())
        (start 0))
    (loop for i from 0 to (length line)
          when (or (= i (length line))
                   (char= (char line i) #\Space))
            do (push (subseq line start i) result)
               (setf start (1+ i)))
    (nreverse result)))

(defun string-join (strings &optional (separator ""))
  (with-output-to-string (out)
    (loop for s in strings
          for first = t then nil
          do (unless first
               (write-string separator out))
             (write-string s out))))

(defun string-ends-with-p (string suffix)
  (let ((len (length suffix)))
    (and (<= len (length string))
         (string= suffix string
                  :start1 0
                  :start2 (- (length string) len)))))

(defun string-contains-at-p (string index what)
  (string= string what :start1 index :end1 (+ index (length what))))

(defun write-str (stream str)
  (write-string str stream)
  stream)

(defun write-ch (stream ch)
  (write-char ch stream)
  stream)

(defun finish-stream (stream)
  (finish-output stream)
  stream)
