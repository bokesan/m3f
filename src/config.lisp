(defpackage :config
  (:use :cl)
  (:export :config-error :read-config-file :load-config :config-pathnames))

(in-package :config)


(declaim (inline first-char last-char))

(defun first-char (s)
  "First character of non-empty string."
  (char s 0))

(defun last-char (s)
  "Last character of non-empty string."
  (char s (- (length s) 1)))

(define-condition config-error (simple-error)
  ((source :initarg :source :initform nil :reader config-error-source)
   (line :initarg :line :initform nil :reader config-error-line))
  (:report (lambda (c stream)
	     (format stream "~@[~A:~]~@[~D: ~]~?"
		     (config-error-source c) (config-error-line c)
		     (simple-condition-format-control c)
		     (simple-condition-format-arguments c)))))

(defun read-config-stream (stream table &key source)
  "Read config from STREAM, adding the headers as keys and alists as values to TABLE.
Returns TABLE.
Headers, keys, and values are always strings.
SOURCE (e.g. the file name) is only used in error messages.

The config format is:

[header]
name1 = value1
name2 = value2
..."
  (declare (type stream stream)
	   (type hash-table table))
  (let ((whitespace '(#\Space #\Tab))
	(whitespace-and-brackets '(#\Space #\Tab #\[ #\]))
	(header nil)
	(entries nil))
    (flet ((accept ()
	     (when entries
	       (push (nreverse entries) (gethash header table nil))))
	   (fail (line-number control &rest args)
	     (error 'config-error :source source :line line-number
				  :format-control control :format-arguments args)))
      (loop for line-number from 1
	    for raw = (read-line stream nil)
	    while raw
	    do (let ((line (string-trim whitespace raw)))
		 (cond ((or (zerop (length line)) (char= (first-char line) #\#)))
		       ((char= (first-char line) #\[)
			(unless (char= (last-char line) #\])
			  (fail line-number "[header] expected: ~S" line))
			(accept)
			(setf header (string-trim whitespace-and-brackets line)
			      entries nil))
		       (t
			(let ((sep (position #\= line)))
			  (unless sep
			    (fail line-number "\"key = value\" expected: ~S" line))
			  (unless header
			    (fail line-number "entry before the first [header]: ~S" line))
			  (push (cons (string-right-trim whitespace (subseq line 0 sep))
				      (string-left-trim whitespace (subseq line (+ sep 1))))
				entries))))))
      (accept)
      table)))


(defun read-config-file (filespec &key (add-to (make-hash-table :test #'equalp)))
  (with-open-file (s filespec)
    (read-config-stream s add-to :source (namestring filespec))))

(defun load-config ()
  (let ((config (make-hash-table :test #'equalp)))
    (loop for file in (mapcar #'uiop:file-exists-p
			      (uiop:xdg-config-pathnames "m3f.conf"))
	  when file
	  do (read-config-file file :add-to config))
    (loop for dir in (mapcar #'uiop:directory-exists-p (uiop:xdg-config-pathnames "m3f/"))
	  when dir
	  do (loop for file in (uiop:directory-files dir)
		   when (or (pathname-match-p file "*.conf")
			    (pathname-match-p file "*.txt"))
		   do (read-config-file file :add-to config)))
    config))

(defun config-pathnames ()
  (concatenate
   'list
   (uiop:xdg-config-pathnames "m3f.conf")
   (mapcan #'(lambda (d)
	       (if (uiop:directory-exists-p d)
		   (list d)
		   nil))
	   (uiop:xdg-config-pathnames "m3f/"))))
