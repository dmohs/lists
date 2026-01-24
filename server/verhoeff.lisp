(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package :lists.verhoeff)
    (defpackage :lists.verhoeff
      (:use :cl))))
(in-package :lists.verhoeff)

;;; Verhoeff algorithm (base-10)
;;; Chat-GPT-generated 2025-12-19

(defparameter *verhoeff-d*
  #(#(0 1 2 3 4 5 6 7 8 9)
    #(1 2 3 4 0 6 7 8 9 5)
    #(2 3 4 0 1 7 8 9 5 6)
    #(3 4 0 1 2 8 9 5 6 7)
    #(4 0 1 2 3 9 5 6 7 8)
    #(5 9 8 7 6 0 4 3 2 1)
    #(6 5 9 8 7 1 0 4 3 2)
    #(7 6 5 9 8 2 1 0 4 3)
    #(8 7 6 5 9 3 2 1 0 4)
    #(9 8 7 6 5 4 3 2 1 0)))

(defparameter *verhoeff-p*
  #(#(0 1 2 3 4 5 6 7 8 9)
    #(1 5 7 6 2 8 3 0 9 4)
    #(5 8 0 3 7 9 6 1 4 2)
    #(8 9 1 6 0 4 3 5 2 7)
    #(9 4 5 3 1 2 6 8 7 0)
    #(4 2 8 6 5 7 3 9 0 1)
    #(2 7 9 3 8 0 6 4 1 5)
    #(7 0 4 6 9 1 3 2 5 8)))

(defparameter *verhoeff-inv*
  #(0 4 3 2 1 5 6 7 8 9))

(defun %digits-reversed (string)
  (loop for ch across string
        when (digit-char-p ch)
          collect (digit-char-p ch) into digits
        finally (return (nreverse digits))))

(defun %verhoeff-fold (digits start-offset)
  "Core accumulator. DIGITS must be reversed digits.
   START-OFFSET is 0 for validation, 1 for check-digit generation."
  (loop with c = 0
        for digit in digits
        for i from 0
	for perm = (aref *verhoeff-p*
			 (mod (+ i start-offset) 8))
	do (setf c (aref (aref *verhoeff-d* c) (aref perm digit)))
        finally (return c)))

(defun check-digit (string)
  "Return the Verhoeff check digit (0–9) for STRING."
  (aref *verhoeff-inv*
        (%verhoeff-fold (%digits-reversed string) 1)))
(export 'check-digit)

(defun valid-p (string)
  "Return true if STRING (including check digit) is Verhoeff-valid.
   1111-2222-3333-4444-5555 is valid. 0000-1111-2222-3333-4446 is valid."
  (when (> (length string) 0)
    (zerop
     (%verhoeff-fold (%digits-reversed string) 0))))
(export 'valid-p)
