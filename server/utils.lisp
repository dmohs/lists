(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :lists.utils)
    (defpackage :lists.utils
      (:use :cl)
      ;; (:local-nicknames (:ls :lists-server))
      (:export strf
               rfc3339dt
               string->keyword when-let if-let -> ->!
               string-join string-ends-with-p
               string-contains-at-p string-concat
               read-file write-str write-ch finish-stream
               sha256-hex
               parse-groups
               decode-url normalize-path
               read-line-octets))))
(in-package :lists.utils)

(defmacro defun* (name args &body body)
  `(progn
     (defun ,name ,args ,@body)
     (export ',name)))

(defun strf (fmt &rest args)
  (apply #'format nil fmt args))

(defun rfc3339dt (&optional (offset-seconds 0))
  (let ((epoch-seconds (+ offset-seconds (get-universal-time))))
    (multiple-value-bind (sec min hour date month year day daylight-p zone)
        (decode-universal-time epoch-seconds 0)
      (declare (ignore day daylight-p zone))
      (format nil "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0dz"
              year month date hour min sec))))

(defun string->keyword (s)
  (intern (string-upcase s) :keyword))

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

(defun string-split (string &key (split-ch #\Newline)
			      (keep-empty-lines nil)
			      limit)
  (let ((lines '())
        (start 0)
        (len (length string))
        (count 0))
    (labels ((emit (end)
               (let ((line (subseq string start end)))
                 (when (or keep-empty-lines
                           (> (length line) 0))
                   (push line lines)
                   (incf count)))))
      (loop for i from 0 below len
            for ch = (char string i)
            do (when (char= ch split-ch)
                 (if (and limit (>= count (1- limit)))
                     (progn
                       (emit len)
                       (setf start len)
                       (return))
                     (progn
                       (emit i)
                       (setf start (1+ i))))))
      (when (< start len)
        (emit len))
      (nreverse lines))))
(export 'string-split)

(defun string-join (strings &optional (separator ""))
  (let ((sep (etypecase separator
               (string separator)
               (character (string separator))
               (symbol (symbol-name separator)))))
    (with-output-to-string (out)
      (loop for s in strings
            for first = t then nil
            do (unless first
                 (write-string sep out))
            (write-string s out)))))

(defun string-ends-with-p (string suffix)
  (let ((len (length suffix)))
    (and (<= len (length string))
         (string= suffix string
                  :start1 0
                  :start2 (- (length string) len)))))

(defun string-contains-at-p (string index what)
  (when (>= (+ index (length string)) (length what))
    (string= string what :start1 index :end1 (+ index (length what)))))

(defun string-concat (&rest strings)
  (with-output-to-string (s)
    (dolist (str strings)
      (write-string str s))))

(defun read-file (pathname &key (external-format :utf-8))
  (with-open-file (in pathname
                      :direction :input
                      :element-type 'character
                      :external-format external-format)
    (let ((size (file-length in)))
      (if size
          (let ((str (make-string size)))
            (read-sequence str in)
            str)
          (with-output-to-string (out)
            (loop for line = (read-line in nil nil)
                  while line
                  do (write-line line out)))))))

(defun write-str (stream str)
  (write-string str stream)
  stream)

(defun write-ch (stream ch)
  (write-char ch stream)
  stream)

(defun finish-stream (stream)
  (finish-output stream)
  stream)

(defun sha256-hex (string)
  (ironclad:byte-array-to-hex-string
   (ironclad:digest-sequence
    :sha256
    (trivial-utf-8:string-to-utf-8-bytes string))))

(defun parse-groups (s group-count group-size sep valid-char-p)
  (let* ((total-length (+ (* group-count group-size)
                           (1- group-count))))
    (when (>= (length s) total-length)
      (loop
        for i below total-length
        for c = (char s i)
        for pos-in-group = (mod i (1+ group-size))
        always (if (= pos-in-group group-size)
                   (char= c sep)
                   (funcall valid-char-p c)))
      (loop
        for g from 0 below group-count
        collect (subseq s
                        (* g (1+ group-size))
                        (+ (* g (1+ group-size)) group-size))))))

(defun decode-url (str)
  "Chat GPT."
  (let ((len (length str)))
    (with-output-to-string (out)
      (loop for i from 0 below len
            do (let ((c (char str i)))
                 (cond
                   ((char= c #\%)
                    (when (> (+ i 2) len)
                      (error "Malformed URL encoding"))
                    (let* ((hex (subseq str (1+ i) (+ i 3)))
                           (code (parse-integer hex :radix 16 :junk-allowed t)))
                      (write-char (code-char code) out)
                      (incf i 2)))
                   ((char= c #\+)
                    (write-char #\Space out))
                   (t
                    (write-char c out))))))))

(defun normalize-path (path)
  (let ((parts (string-split path :split-ch #\/))
        (stack '()))
    (dolist (p parts (string-join (nreverse stack) #\/))
      (cond
        ((string= p "."))
        ((string= p ".."))
        (t (push p stack))))))

(defun read-line-octets (stream)
  "Chat GPT. Read a CRLF- or LF-terminated line from an octet stream.
   Returns NIL on EOF before any data."
  (let ((buffer (make-array 64 :element-type 'character
                            :adjustable t :fill-pointer 0)))
    (loop
          for byte = (read-byte stream nil :eof)
          do
          (cond
            ((eq byte :eof)
             (return (if (> (length buffer) 0)
                         (coerce buffer 'string)
                         nil)))
            ((= byte 10) ; LF
             (return (coerce buffer 'string)))
            ((= byte 13)) ; CR -> ignore
            (t
             (vector-push-extend (code-char byte) buffer))))))

(defun partition-by (f list &key (test #'eql)) ; Chat GPT
  "Split LIST into contiguous groups where F yields the same value."
  (when list
    (loop
      with result = nil
      with current-key = (funcall f (car list))
      with current-group = (list (car list))
      for x in (cdr list)
      for k = (funcall f x)
      do (if (funcall test k current-key)
             (push x current-group)
             (progn
               (push (nreverse current-group) result)
               (setf current-key k
                     current-group (list x))))
      finally
        (push (nreverse current-group) result)
        (return (nreverse result)))))
(export 'partition-by)

(defun partition-n (seq n) ; Chat GPT
  (let ((len (length seq)))
    (loop for i from 0 below len by n
          collect (subseq seq i (min (+ i n) len)))))
(export 'partition-n)

(defun random-string-from-alphabet (len alphabet)
  (let ((alen (length alphabet))
        (ironclad:*prng* (ironclad:make-prng :os)))
    (coerce
     (map 'list
          (lambda (b)
            (char alphabet (mod b alen)))
          (ironclad:random-data len))
     'string)))
(export 'random-string-from-alphabet)

(defun decode-utf8 (octets &key (start 0) end)
  (sb-ext:octets-to-string
   octets
   :start start
   :end end
   :external-format :utf-8))
(export 'decode-utf8)

(defun json-parse (str)
  (let ((yason:*parse-object-as* :alist)
        (yason:*parse-object-key-fn* #'string->keyword))
    (yason:parse str)))
(export 'json-parse)

(defun json-encode (x)
  (yason:with-output-to-string* (:indent nil)
    (let ((yason:*symbol-encoder* #'yason:encode-symbol-as-lowercase)
          (yason:*symbol-key-encoder* #'yason:encode-symbol-as-lowercase)
          (yason:*list-encoder* #'yason:encode-alist))
      (yason:encode x))))
(export 'json-encode)

(defun str->octets (str)
  (sb-ext:string-to-octets str :external-format :utf-8))
(export 'str->octets)
