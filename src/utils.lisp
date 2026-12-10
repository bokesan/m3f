(defpackage :utils
  (:use :cl)
  (:export :parse-as-rational
	   :split-and-trim))

(in-package :utils)


(declaim (ftype (function (string) (or null rational)) parse-as-rational))

(defun parse-as-rational (s)
  "Try to convert the string S into a rational number.
If it can not be parsed, return NIL.

The string must be in one of these formats:

An integer: a non-empty sequence of ASCII digits.
A rational: two integers separated by `/'.
A float: two integers separated by `.'.

The parts of rational and floats must not be empty
and S must not contain any whitespace."
  (flet ((digits-p (x)
	   (and (plusp (length x))
		(every #'(lambda (c) (char<= #\0 c #\9)) x))))
    (let ((sep (position-if #'(lambda (c) (find c "./")) s)))
      (if (null sep)
	  (and (digits-p s) (parse-integer s))
	  (let ((left (subseq s 0 sep))
		(right (subseq s (+ sep 1))))
	    (when (and (digits-p left) (digits-p right))
	      (let ((n (parse-integer left))
		    (d (parse-integer right)))
		(if (char= (char s sep) #\/)
		    (if (zerop d) nil (/ n d))
		    (+ n (/ d (expt 10 (length right))))))))))))


(defun split-and-trim (sep string)
  (declare (type string sep string))
  (mapcar #'(lambda (s) (string-trim '(#\Space #\Tab) s))
	  (uiop:split-string string :separator sep)))
