(defpackage :tiff
  (:use :cl :binary-buffer :lenses)
  (:import-from :alexandria :array-index :array-length :if-let :when-let)
  (:export :tiff :tiff-ifds :tiff-regions :read-tiff :write-metadata :tag-value
	   :collect-ifds
           :*read-images*
	   :*supported-cameras*
           :ifd :ifd-name :ifd-address :ifd-entries
           :ifd-entry :ifd-entry-tag :ifd-entry-type :ifd-entry-count :ifd-entry-values
	   :find-ifd
	   :map-ifds
	   :make-tag-table :*standard-tags*
	   :tiff-type-name
	   :metering-mode-name
           :decode-orientation :portrait-orientation-p
	   :volatile-tag-p :sensitive-tag-p
	   :read-hex :hex-string-p
           :region :region-start :region-end :region-description))

(in-package :tiff)


(defparameter *read-images* nil
  "Read image data when parsing TIFF?")

(defun hex-string-p (s &optional length)
  "Is S a string of hex digits (of the given LENGTH, if specified)?"
  (and (stringp s)
       (or (null length) (= (length s) length))
       (every #'(lambda (c) (digit-char-p c 16)) s)))

(declaim (inline read-hex))
(defun read-hex (s start end)
  (parse-integer s :start start :end end :radix 16))


(defstruct ifd-entry
  (tag 0 :type (unsigned-byte 16) :read-only t)
  ;; Usually 1-12, but files may contain other types. Their values are kept as raw bytes.
  (type 0 :type (unsigned-byte 16) :read-only t)
  (count 0 :type (unsigned-byte 32) :read-only t)
  ;; If count = 1, values is the single value. Otherwise, it's a vector of the values.
  ;; The exception is type ASCII, which may have a single string even with count > 1.
  (values nil :type (or atom simple-vector))
  (ifds (vector) :type (vector ifd)))

(declaim (ftype (function (ifd-entry) boolean) empty-value-p))
(defun empty-value-p (entry)
  (let ((v (ifd-entry-values entry)))
    (or (null v)
	(and (vectorp v) (zerop (length v)))
	(equal v "Unknown")
	(and (numberp v) (zerop v)))))

(defstruct ifd
  (name "" :type string :read-only t)
  (address 0 :type (unsigned-byte 32) :read-only t)
  (entries nil :type (simple-array ifd-entry (*)))
  (original-image-offset nil :type (or null (unsigned-byte 32)))
  (image nil :type (or null (simple-array (unsigned-byte 8) (*)))))

(defstruct region
  (start 0 :type array-index :read-only t)
  (end 0 :type array-index :read-only t)
  (description "" :type string :read-only t))

(defstruct tiff
  (big-endian-p nil :read-only t)
  (ifds (vector) :type (vector ifd))
  regions)

(declaim (ftype (function (tiff array-index array-index string)) note-region))
(defun note-region (f start len name)
  (push (make-region :start start :end (+ start len) :description name) (tiff-regions f)))

#+SBCL (declaim (sb-ext:freeze-type ifd ifd-entry region tiff))


(declaim (ftype (function (ifd (unsigned-byte 16)) (or null ifd-entry)) find-entry))

(defun find-entry (ifd tag)
  (find-if #'(lambda (e) (= (ifd-entry-tag e) tag)) (ifd-entries ifd)))


(declaim (ftype (function (tiff (unsigned-byte 16))
			  (or null ifd-entry))
		find-tag))

(defun find-tag (raw tag)
  (declare (optimize speed))
  (labels ((search-ifds (ifds)
	     (loop for ifd across ifds do (search-entries (ifd-entries ifd))))
	   (search-entries (entries)
	     (loop for e across entries do (check-entry e)))
	   (check-entry (e)
	     (when (= (ifd-entry-tag e) tag)
	       (return-from find-tag e))
	     (search-ifds (ifd-entry-ifds e))))
    (search-ifds (tiff-ifds raw))))

(defun tag-value (raw &rest tags)
  "Return the value of the first tag that is present and has a non-empty value.
Values that could not be read (:EOF) count as absent."
  (declare (type tiff raw))
  (do ((tags tags (cdr tags))
       (default nil))
      ((null tags) default)
    (let ((tag (car tags)))
      (if (eq tag :default)
	  (progn (setq tags (cdr tags))
		 (setq default (car tags)))
	  (when-let ((entry (find-tag raw tag)))
            (let ((value (ifd-entry-values entry)))
	      (unless (or (null value) (equalp value "") (eq value :EOF))
		(return-from tag-value value))))))))


(declaim (ftype (function (string tiff) (or null ifd)) find-ifd))
(defun find-ifd (name tiff)
  (labels ((ifds (ifds)
	     (map 'nil
		  #'(lambda (ifd)
		      (when (string= (ifd-name ifd) name)
			(return-from find-ifd ifd))
		      (map 'nil 
			   #'(lambda (e) (ifds (ifd-entry-ifds e)))
			   (ifd-entries ifd)))
		  ifds)))
    (ifds (tiff-ifds tiff))))
  
(defun map-ifds (f tiff &key (order :bfs))
  (declare (type tiff tiff)
	   (type (member :bfs :dfs) order))
  (labels ((ifds-bfs (ifds)
	     (nconc (map 'list f ifds)
		    (mapcan #'collect-from-entries (coerce ifds 'list))))
	   (collect-from-entries (ifd)
	     (mapcan #'(lambda (e)
			 (ifds-bfs (ifd-entry-ifds e)))
		     (coerce (ifd-entries ifd) 'list)))
	   (ifds-dfs (ifds)
	     (mapcan #'(lambda (ifd)
			 (cons (funcall f ifd)
			       (mapcan #'(lambda (e)
					   (ifds-dfs (ifd-entry-ifds e)))
				       (coerce (ifd-entries ifd) 'list))))
		     (coerce ifds 'list))))
    (ecase order
      (:bfs (ifds-bfs (tiff-ifds tiff)))
      (:dfs (ifds-dfs (tiff-ifds tiff))))))


(declaim (ftype (function (tiff &key (:order (member :breadth-first :depth-first)))
			  (vector ifd))
		collect-ifds))

(defun collect-ifds (tiff &key (order :depth-first))
  (let ((result (make-array 0 :element-type 'ifd :fill-pointer t :adjustable t)))
    (labels ((dfs (ifds)
	       (loop for ifd across ifds do
		     (vector-push-extend ifd result)
		     (loop for entry across (ifd-entries ifd) do
			   (dfs (ifd-entry-ifds entry)))))
	     (bfs (ifds)
	       (declare (ignore ifds))
	       (error "BFS not implemented")))
      (ecase order
	(:depth-first (dfs (tiff-ifds tiff)))
	(:breadth-first (bfs (tiff-ifds tiff))))
      result)))


(declaim (ftype (function (region region) t) region-precedes-p))
(defun region-precedes-p (a b)
  (declare (optimize speed))
  (or (< (region-start a) (region-start b))
      (and (= (region-start a) (region-start b))
	   (< (region-end a) (region-end b)))))


(declaim (ftype (function (binary-buffer) tiff)
		parse-tiff))

(defun read-tiff (filename)
  "Read tiff file."
  (with-open-file (in filename :element-type '(unsigned-byte 8))
    (with-binary-buffer (raw in :chunk-size 8192)
      (parse-tiff raw))))

;; Data types:
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +BYTE+ 1)
  (defconstant +ASCII+ 2)
  (defconstant +SHORT+ 3)
  (defconstant +LONG+ 4)
  (defconstant +RATIONAL+ 5)
  (defconstant +SBYTE+ 6)
  (defconstant +UNDEFINED+ 7)
  (defconstant +SSHORT+ 8)
  (defconstant +SLONG+ 9)
  (defconstant +SRATIONAL+ 10)
  (defconstant +FLOAT+ 11)
  (defconstant +DOUBLE+ 12))

;; A few important tags
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +strip-offsets+ 273)
  (defconstant +rows-per-strip+ 278)
  (defconstant +strip-byte-counts+ 279))

(declaim (ftype (function ((unsigned-byte 16)) string) tiff-type-name))
(let ((names (vector "0" "BYTE" "ASCII" "SHORT" "LONG" "RATIONAL"
		     "SBYTE" "UNDEFINED" "SSHORT" "SLONG" "SRATIONAL"
		     "FLOAT" "DOUBLE")))
  (declare (type (simple-array string (#.(1+ +DOUBLE+))) names))
  (defun tiff-type-name (type)
    (if (<= 0 type +DOUBLE+)
	(aref names type)
	(format nil "~D" type))))

(defun tiff-type-size (type)
  (case type
    ((#.+BYTE+ #.+ASCII+ #.+SBYTE+ #.+UNDEFINED+) 1)
    ((#.+SHORT+ #.+SSHORT+) 2)
    ((#.+LONG+ #.+SLONG+ #.+FLOAT+) 4)
    ((#.+RATIONAL+ #.+SRATIONAL+ #.+DOUBLE+) 8)
    (t (error "unknown type: ~S" type))))

(declaim (inline known-type-p))
(defun known-type-p (type)
  (<= +BYTE+ type +DOUBLE+))

(declaim (inline ifd-value-inline-p))
(defun ifd-value-inline-p (type count)
  (<= (* count (tiff-type-size type)) 4))


(declaim (ftype (function ((or (unsigned-byte 32) (signed-byte 32))
			   (or (unsigned-byte 32) (signed-byte 32)))
			  (or null rational))
		make-rational))
(defun make-rational (n d)
  (if (zerop d)
      nil
      (/ n d)))


(declaim (ftype (function (binary-buffer array-index array-index) list) get-ascii))

(declaim (ftype (function (binary-buffer (unsigned-byte 16) (unsigned-byte 16) (unsigned-byte 32) (unsigned-byte 32)) t) get-values))
(defun get-values (raw tag type count addr)
  (let ((addr (if (ifd-value-inline-p type count) addr (get-u32 raw addr))))
    (declare (optimize speed))
    ;; Avoid allocating huge arrays for bogus counts.
    (check-range raw addr (* count (tiff-type-size type)))
    (case count
      (0 nil)
      (1 (case type
	   ((#.+BYTE+ #.+UNDEFINED+) (get-u8 raw addr))
	   (#.+SBYTE+ (get-s8 raw addr))
	   (#.+ASCII+ (let ((b (get-u8 raw addr)))
			(if (zerop b)
			    ""
			    (string (code-char b)))))
	   (#.+SHORT+ (get-u16 raw addr))
	   (#.+LONG+ (get-u32 raw addr))
	   (#.+RATIONAL+ (let ((n (get-u32 raw addr))
			       (d (get-u32 raw (+ addr 4))))
			   (if (apex-tag-p tag)
			       (apex-value tag n d)
			       (make-rational n d))))
	   (#.+SSHORT+ (get-s16 raw addr))
	   (#.+SLONG+ (get-s32 raw addr))
	   (#.+SRATIONAL+ (let ((n (get-s32 raw addr))
				(d (get-s32 raw (+ addr 4))))
			    (if (apex-tag-p tag)
				(apex-value tag n d)
				(make-rational n d))))
	   (#.+FLOAT+ (get-float raw addr))
	   (#.+DOUBLE+ (get-double raw addr))
	   (t 'unknown-type)))
      (t (case type
	   ((#.+BYTE+ #.+UNDEFINED+)
	    (get-bytes raw addr count))
	   (#.+ASCII+ (let ((strings (get-ascii raw addr count)))
			(if (null (cdr strings))
			    (car strings)
			    (coerce strings 'vector))))
	   (#.+SBYTE+ (let ((xs (make-array count :element-type '(signed-byte 8))))
			(dotimes (i count xs)
			  (setf (aref xs i) (get-s8 raw (+ addr i))))))
	   (#.+SHORT+ (let ((xs (make-array count :element-type '(unsigned-byte 16))))
			(dotimes (i count xs)
			  (setf (aref xs i) (get-u16 raw (+ addr (* i 2)))))))
	   (#.+LONG+ (let ((xs (make-array count :element-type '(unsigned-byte 32))))
		       (dotimes (i count xs)
			 (setf (aref xs i) (get-u32 raw (+ addr (* i 4)))))))
	   (#.+RATIONAL+ (let ((xs (make-array count :element-type 'rational)))
			   (dotimes (i count xs)
			     (let ((n (get-u32 raw (+ addr (* i 8))))
				   (d (get-u32 raw (+ addr (* i 8) 4))))
			       (setf (aref xs i)
				     (if (apex-tag-p tag)
					 (apex-value tag n d)
					 (make-rational n d)))))))
	   (#.+SRATIONAL+ (let ((xs (make-array count :element-type 'rational)))
			    (dotimes (i count xs)
			      (let ((n (get-s32 raw (+ addr (* i 8))))
				    (d (get-s32 raw (+ addr (* i 8) 4))))
				(setf (aref xs i)
				      (if (apex-tag-p tag)
					  (apex-value tag n d)
					  (make-rational n d)))))))
	   (#.+SSHORT+ (let ((xs (make-array count :element-type '(signed-byte 16))))
			 (dotimes (i count xs)
			   (setf (aref xs i) (get-s16 raw (+ addr (* i 2)))))))
	   (#.+SLONG+ (let ((xs (make-array count :element-type '(signed-byte 32))))
			(dotimes (i count xs)
			  (setf (aref xs i) (get-s32 raw (+ addr (* i 4)))))))
	   (#.+FLOAT+ (let ((xs (make-array count :element-type 'short-float)))
			(dotimes (i count xs)
			  (setf (aref xs i) (get-float raw (+ addr (* i 4)))))))
	   (#.+DOUBLE+ (let ((xs (make-array count :element-type 'double-float)))
			 (dotimes (i count xs)
			   (setf (aref xs i) (get-double raw (+ addr (* i 8)))))))
	   (t 'error-unknown-type))))))


(declaim
 (ftype (function (binary-buffer tiff cons (unsigned-byte 32)) (values ifd (unsigned-byte 32))) parse-ifd)
 (ftype (function (cons) cons) next-ifd-name))

(defvar *visited-ifds* nil
  "Hash table of IFD addresses already read, to detect loops.")

(defun warn-tiff (control &rest args)
  (format *error-output* "warning: ~?~%" control args))

(defun ifd-loop-p (name num addr)
  "Check whether the IFD at ADDR has already been read, and mark it as read.
A loop is an error when reading image data (for writing); otherwise it is
reported as a warning and T is returned, so that the caller skips the IFD."
  (cond ((gethash addr *visited-ifds*)
	 (when *read-images*
	   (error "invalid TIFF: ~A~D at 0x~8,'0X was already read (IFD loop)" name num addr))
	 (warn-tiff "~A~D at 0x~8,'0X was already read (IFD loop), skipping" name num addr)
	 t)
	(t (setf (gethash addr *visited-ifds*) t)
	   nil)))

(defun next-ifd-name (name)
  (cons (car name) (1+ (cdr name))))

(defun parse-tiff (bytes)
  (let ((b0 (get-u8 bytes 0))
	(b1 (get-u8 bytes 1)))
    (cond ((and (= b0 (char-code #\I))
		(= b1 (char-code #\I)))
	   (setf (binary-buffer-big-endian-p bytes) nil))
	  ((and (= b0 (char-code #\M))
		(= b1 (char-code #\M)))
	   (setf (binary-buffer-big-endian-p bytes) t))
	  (t (error "invalid byte order marker: ~2,'0x ~2,'0x" b0 b1)))
    (let* ((info (make-tiff :big-endian-p (binary-buffer-big-endian-p bytes)))
	   (magic (get-u16 bytes 2)))
      (unless (= magic 42)
	(error "invalid magic number: ~a" magic))
      (note-region info 0 2 "BOM")
      (note-region info 2 2 "Magic")
      (note-region info 4 4 "First IFD address")
      (let ((*visited-ifds* (make-hash-table)))
	(setf (tiff-ifds info) (read-ifds bytes info "IFD" (get-u32 bytes 4))))
      (setf (tiff-regions info) (sort (coerce (tiff-regions info) 'vector) #'region-precedes-p))
      info)))


(declaim (ftype (function (binary-buffer tiff string (unsigned-byte 32))
			  (vector ifd))
		read-ifds))

(defun read-ifds (buf tiff ifd-type addr)
  "Read a chain of IFDs starting at ADDR, returning a vector."
  (let ((ifds '()))
    (do ((ifd-num 0 (+ ifd-num 1)))
	((or (zerop addr) (ifd-loop-p ifd-type ifd-num addr)))
      (handler-case
	  (multiple-value-bind (ifd next-addr)
	      (parse-ifd buf tiff (cons ifd-type ifd-num) addr)
	    (push ifd ifds)
	    (setf addr next-addr))
	(end-of-file ()
	  (warn-tiff "EOF while reading ~A~D at 0x~8,'0X" ifd-type ifd-num addr)
	  (return))))
    (coerce (nreverse ifds) 'vector)))

(declaim (ftype (function (binary-buffer (or null vector) (or null vector))
			  (or null (simple-array (unsigned-byte 8) (*))))
		read-image))

(defun read-image (buf strip-offsets strip-byte-counts)
  (when strip-offsets
    (loop for strip across strip-offsets
	  and count across strip-byte-counts
	  do (check-range buf strip count))
    (let* ((len (reduce #'+ strip-byte-counts))
	   (img (make-array len :element-type '(unsigned-byte 8))))
      (loop for strip across strip-offsets
	    and count across strip-byte-counts
	    and offs = 0 then (+ offs count)
	    do
	    (setf (subseq img offs (+ offs count)) (get-bytes buf strip count)))
      img)))

(declaim (ftype (function (binary-buffer tiff string (unsigned-byte 32) (unsigned-byte 32))
			  (vector ifd))
		read-sub-ifds))

(defun read-sub-ifds (buf tiff name voffs count)
  (let ((xoffs (get-u32 buf voffs)))
    (cond ((zerop count) (vector))
	  ((= count 1) (read-ifds buf tiff name xoffs))
	  (t
	   (check-range buf xoffs (* 4 count))
	   (let ((ifds '()))
	     (dotimes (i count)
	       (let ((addr (get-u32 buf (+ xoffs (* 4 i)))))
		 (unless (ifd-loop-p name i addr)
		   (handler-case
		       (multiple-value-bind (ifd next-addr)
			   (parse-ifd buf tiff (cons name i) addr)
			 (unless (zerop next-addr)
			   (when *read-images*
			     (error "~A~D: SubIFD with count ~S chained" name i count))
			   (warn-tiff "~A~D: SubIFD with count ~S chained, ignoring the chain" name i count))
			 (push ifd ifds))
		     (end-of-file ()
		       (warn-tiff "EOF while reading ~A~D at 0x~8,'0X" name i addr))))))
	     (coerce (nreverse ifds) 'vector))))))

(defun u32-vector (values what)
  "Coerce the values of a StripOffsets or StripByteCounts entry to a vector."
  (let ((v (cond ((null values) (vector))
		 ((vectorp values) values)
		 (t (vector values)))))
    (unless (every #'(lambda (x) (typep x '(unsigned-byte 32))) v)
      (error "invalid ~A: ~S" what values))
    (coerce v '(simple-array (unsigned-byte 32) (*)))))

(defun parse-ifd (buf raw name offs)
  "Parse IFD. Returns two values: the IFD and the address of the next IFD."
  (let* ((num-entries (get-u16 buf offs))
	 (entries (progn
		    (check-range buf offs (+ 2 (* num-entries 12) 4))
		    (make-array num-entries :element-type 'ifd-entry)))
	 (strip-offsets nil)
	 (strip-byte-counts nil))
    (note-region raw offs (+ 2 (* num-entries 12) 4)
		 (format nil "~a~a (~D entries, dec. addr: ~D)"
			 (car name) (cdr name) num-entries offs))
    (dotimes (i num-entries)
      (let* ((tag (get-u16 buf (+ offs (* i 12) 2)))
	     (type (get-u16 buf (+ offs (* i 12) 4)))
	     (count (get-u32 buf (+ offs (* i 12) 6)))
	     (voffs (+ offs (* i 12) 10))
	     (values
	       (cond ((not (known-type-p type))
		      (warn-tiff "unknown type ~D in ~a~a entry ~a" type (car name) (cdr name) i)
		      (get-bytes buf voffs 4))
		     (t
		      (unless (ifd-value-inline-p type count)
			(note-region raw (get-u32 buf voffs) (* count (tiff-type-size type))
				     (format nil "~a~a entry ~d: ~d ~A values"
					     (car name) (cdr name) i count (tiff-type-name type))))
		      (handler-case (get-values buf tag type count voffs)
			(end-of-file ()
			  (warn-tiff "EOF while reading values of ~a~a entry ~a" (car name) (cdr name) i)
			  :EOF)))))
	     (entry (make-ifd-entry :tag tag :type type :count count :values values)))
	(when (and (known-type-p type) (not (eq values :EOF)))
	  (case tag
	    (#.+strip-offsets+
	     (setq strip-offsets (u32-vector values "StripOffsets")))
	    (#.+strip-byte-counts+
	     (setq strip-byte-counts (u32-vector values "StripByteCounts")))
	    (#x014A
	     (setf (ifd-entry-ifds entry) (read-sub-ifds buf raw "SubIFD" voffs count)))
	    (#x8769
	     (setf (ifd-entry-ifds entry) (read-sub-ifds buf raw "ExifIFD" voffs count)))
	    (#xA005
	     (setf (ifd-entry-ifds entry) (read-sub-ifds buf raw "InteropIFD" voffs count)))
	    (#x927c
	     (setf (ifd-entry-ifds entry) (read-sub-ifds buf raw "MakerNote" voffs 1)))))
	(setf (aref entries i) entry)))
    (unless (= (length strip-offsets) (length strip-byte-counts))
      ;; Only fatal when the image data is needed (for writing).
      (when *read-images*
	(error "StripOffsets / StripByteCounts mismatch in ~A~A: ~S ~S"
	       (car name) (cdr name) (length strip-offsets) (length strip-byte-counts)))
      (warn-tiff "StripOffsets / StripByteCounts mismatch in ~A~A: ~S ~S, ignoring strips"
		 (car name) (cdr name) (length strip-offsets) (length strip-byte-counts))
      (setf strip-offsets nil
	    strip-byte-counts nil))
    (dotimes (i (length strip-offsets))
      (note-region raw (aref strip-offsets i) (aref strip-byte-counts i)
		   (format nil "~a~a strip ~d/~d" (car name) (cdr name) (1+ i) (length strip-offsets))))
    (let ((next (get-u32 buf (+ offs 2 (* num-entries 12))))
	  (image (if *read-images* (read-image buf strip-offsets strip-byte-counts) nil)))
      (values (make-ifd :name (format nil "~A~A" (car name) (cdr name))
			:address offs
			:entries entries
			:original-image-offset (if (plusp (length strip-offsets)) (aref strip-offsets 0) nil)
			:image image)
	      next))))

(defun get-ascii (buf offs num-bytes)
  "Get strings from ASCII field. Returns a list of strings (usually the list
contains only one element)."
  (let ((strings nil)
	(bytes (get-bytes buf offs num-bytes))
	(offset 0))
    (declare (optimize speed))
    (loop
      (when (>= offset num-bytes)
	(return (nreverse strings)))
      (let ((nul (position 0 bytes :start offset)))
	(cond ((not nul)
	       (push (map 'string #'code-char (subseq bytes offset)) strings)
	       (setq offset num-bytes))
	      (t
	       (push (map 'string #'code-char (subseq bytes offset nul)) strings)
	       (setq offset (1+ nul))))))))
