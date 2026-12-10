(defpackage :tiff-tests
  (:use :cl :fiveam :tiff))

(in-package :tiff-tests)

(def-suite tiff-tests)
(in-suite tiff-tests)

(test all
      (let ((f (read-tiff "test/resources/raw1.3FR")))
	(is (= 4 (length (collect-ifds f))))
	(let ((ifd0 (elt (tiff-ifds f) 0)))
	  (is (string= "IFD0" (ifd-name ifd0))))))

(defun temp-file-with (bytes)
  (let ((path (uiop:tmpize-pathname (merge-pathnames "m3f-test.tif" (uiop:temporary-directory)))))
    (with-open-file (out path :direction :output :if-exists :supersede
			      :element-type '(unsigned-byte 8))
      (write-sequence (coerce bytes '(vector (unsigned-byte 8))) out))
    path))

(defmacro with-temp-tiff ((var bytes) &body body)
  `(let ((,var (temp-file-with ,bytes)))
     (unwind-protect (progn ,@body)
       (delete-file ,var))))

(defun read-tiff-outcome (path)
  "Read PATH, returning :ok, :eof or :format-error. Any other condition escapes."
  (handler-case (let ((*error-output* (make-broadcast-stream)))
		  (read-tiff path)
		  :ok)
    (end-of-file () :eof)
    (simple-error () :format-error)))

(defun file-prefix (path n)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((buf (make-array (min n (file-length in)) :element-type '(unsigned-byte 8))))
      (read-sequence buf in)
      buf)))

(test truncated-files
      ;; Truncation must yield a clean EOF or format error, never e.g. an array index error.
      (dolist (n '(0 1 2 3 4 7 8 9 10 21 100 1000 3000 3534 8191 8192 8193 20000))
	(with-temp-tiff (p (file-prefix "test/resources/raw1.3FR" n))
	  (is (member (read-tiff-outcome p) '(:ok :eof :format-error))))))

(test ifd-loop
      ;; IFD at 8 with no entries whose next-IFD pointer refers to itself:
      ;; skipped for display, an error when reading images for writing.
      (with-temp-tiff (p #(#x49 #x49 42 0 8 0 0 0  0 0  8 0 0 0))
	(is (eq :ok (read-tiff-outcome p)))
	(is (= 1 (length (tiff-ifds (let ((*error-output* (make-broadcast-stream)))
				       (read-tiff p))))))
	(let ((*read-images* t))
	  (is (eq :format-error (read-tiff-outcome p))))))

(test unknown-type-and-huge-count
      ;; IFD with two entries: tag #x1234 of unknown type 99, and tag #x1235 of type LONG
      ;; with a count far beyond the file size.
      (with-temp-tiff (p #(#x49 #x49 42 0 8 0 0 0
			   2 0
			   #x34 #x12 99 0 1 0 0 0 1 2 3 4
			   #x35 #x12 4 0 #xFF #xFF #xFF #x0F 0 0 0 0
			   0 0 0 0))
	(let ((tiff (let ((*error-output* (make-broadcast-stream)))
		      (read-tiff p))))
	  (let ((entries (ifd-entries (elt (tiff-ifds tiff) 0))))
	    (is (= 99 (ifd-entry-type (elt entries 0))))
	    (is (equalp #(1 2 3 4) (ifd-entry-values (elt entries 0))))
	    (is (eq :EOF (ifd-entry-values (elt entries 1))))))))

(test apex-values
      ;; ShutterSpeedValue: t = 2^-Tv
      (is (eql 1/128 (tiff::apex-value #x9201 7 1)))
      (is (eql 2 (tiff::apex-value #x9201 -1 1)))
      (is (= 160 (round (/ (tiff::apex-value #x9201 732193 100000)))))
      ;; ApertureValue / MaxApertureValue: N = 2^(Av/2)
      (is (eql 4 (tiff::apex-value #x9202 4 1)))
      (is (eql 8 (tiff::apex-value #x9205 6 1)))
      (is (< 5.65 (tiff::apex-value #x9202 5 1) 5.66))
      ;; undefined or absurd values
      (is (null (tiff::apex-value #x9201 1 0)))
      (is (null (tiff::apex-value #x9202 #x7FFFFFFF 1))))
