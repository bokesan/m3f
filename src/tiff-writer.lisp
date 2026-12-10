(in-package :tiff)

(defconstant +BLOCK-SIZE+ 4096)

(defstruct hole
  (addr 0 :type (unsigned-byte 32) :read-only t)
  (label "" :type string :read-only t))

#+sbcl (declaim (sb-ext:freeze-type hole))

(defstruct (writer (:constructor %make-writer))
  (stream nil :type stream :read-only t)
  (big-endian-p nil :type boolean :read-only t)
  (buf nil :type (vector (unsigned-byte 8)) :read-only t)
  (buf-start 0 :type (unsigned-byte 32))
  (holes nil :type list))

#+sbcl (declaim (sb-ext:freeze-type writer))

(defun make-writer (stream &key big-endian)
  (%make-writer
   :stream stream
   :big-endian-p big-endian
   :buf (make-array +BLOCK-SIZE+ :element-type '(unsigned-byte 8) :fill-pointer 0 :adjustable t)))

(declaim (inline writer-current-pos))
(defun writer-current-pos (writer)
  (+ (writer-buf-start writer) (length (writer-buf writer))))

(declaim (ftype (function (writer)) flush-when-possible writer-flush))
(declaim (ftype (function (writer) boolean) writer-flush-fully))

(defun flush-when-possible (writer)
  "Flush the buffer when at least +BLOCK-SIZE+ bytes are available for writing."
  (let* ((buf (writer-buf writer))
	 (len (length buf)))
    (when (and (>= len +BLOCK-SIZE+)
	       (notany #'(lambda (hole) (< (- (hole-addr hole) (writer-buf-start writer)) +BLOCK-SIZE+))
		       (writer-holes writer)))
      (write-sequence buf (writer-stream writer) :end +BLOCK-SIZE+)
      (incf (writer-buf-start writer) +BLOCK-SIZE+)
      (decf len +BLOCK-SIZE+)
      (replace buf buf :end1 len :start2 +BLOCK-SIZE+)
      (setf (fill-pointer buf) len))))


(defun writer-flush-fully (writer)
  (cond ((writer-holes writer) nil)
	(t (write-sequence (writer-buf writer) (writer-stream writer))
	   (setf (fill-pointer (writer-buf writer)) 0)
	   t)))
      
(defun writer-flush (writer)
  (unless (writer-flush-fully writer)
    (error "output still has holes. Size: ~D, start: ~D, holes: ~S"
	   (length (writer-buf writer))
	   (writer-buf-start writer)
	   (writer-holes writer))))

(declaim (ftype (function (writer (unsigned-byte 32) (unsigned-byte 32))) set-u32))

(defun set-u32 (writer pos value)
  (let ((pos (- pos (writer-buf-start writer)))
	(buf (writer-buf writer))
	(b0 (logand value #xFF))
	(b1 (logand (floor value #x100) #xFF))
	(b2 (logand (floor value #x10000) #xFF))
	(b3 (logand (floor value #x1000000))))
    (unless (<= 0 pos (- (length buf) 4))
      (error "index ~S outside buffer of writer ~S" pos writer))
    (cond ((writer-big-endian-p writer)
	   (setf (aref buf pos) b3)
	   (setf (aref buf (+ pos 1)) b2)
	   (setf (aref buf (+ pos 2)) b1)
	   (setf (aref buf (+ pos 3)) b0))
	  (t
	   (setf (aref buf pos) b0)
	   (setf (aref buf (+ pos 1)) b1)
	   (setf (aref buf (+ pos 2)) b2)
	   (setf (aref buf (+ pos 3)) b3)))))


(declaim (ftype (function (writer (unsigned-byte 8))) write-u8))

(declaim (ftype (function (writer (simple-array (unsigned-byte 8) (*))
				  &key (:start array-index) (:end (or null array-length))))
		write-bytes))

(declaim (ftype (function (writer (unsigned-byte 16))) write-u16))
(declaim (ftype (function (writer (unsigned-byte 32))) write-u32))
(declaim (ftype (function (writer (signed-byte 8))) write-s8))
(declaim (ftype (function (writer (signed-byte 16))) write-s16))
(declaim (ftype (function (writer (signed-byte 32))) write-s32))
(declaim (ftype (function (writer float)) write-float))
(declaim (ftype (function (writer float)) write-double))

(declaim (inline write-u8-noflush))
(defun write-u8-noflush (writer byte)
  (vector-push-extend byte (writer-buf writer) +BLOCK-SIZE+))

(defun write-u8 (writer byte)
  (write-u8-noflush writer byte)
  (flush-when-possible writer))

(defun write-zeros (writer n)
  (loop for i from 0 below n do (write-u8 writer 0)))

(defun append-bytes (writer bs &key (start 0) end)
  (declare (type array-index start)
	   (type (or null array-length) end)
	   (type (simple-array (unsigned-byte 8) (*)) bs)
	   (type writer writer)
	   (optimize speed))
  (let* ((buf (writer-buf writer))
	 (i (fill-pointer buf))
	 (size (array-total-size buf))
	 (free (- size i))
	 (len (- (or end (length bs)) start)))
    (when (> len free)
      (adjust-array buf (+ size (- len free))))
    (setf (fill-pointer buf) (+ i len))
    (setf (subseq buf i (+ i len))
	  (if (or (> start 0) end)
	      (subseq bs start (or end (length bs)))
	      bs))))


(defun write-bytes (writer bs &key (start 0) end)
  (if (and (> (length bs) 4) (writer-flush-fully writer))
      (write-sequence bs (writer-stream writer) :start start :end end)
      (append-bytes writer bs :start start :end end)))

(defun write-s8 (writer byte)
  (write-u8 writer (if (minusp byte) (+ 256 byte) byte)))

(defun write-sbytes (writer bs)
  (loop for b across bs do (write-s8 writer b)))

(defun write-u16 (writer word)
  (multiple-value-bind (b1 b0)
      (floor word 256)
    (cond ((writer-big-endian-p writer)
	   (write-u8-noflush writer b1)
	   (write-u8-noflush writer b0))
	  (t
	   (write-u8-noflush writer b0)
	   (write-u8-noflush writer b1)))
    (flush-when-possible writer)))

(defun write-u32 (writer value)
  (let ((b0 (logand value #xFF))
	(b1 (logand (floor value #x100) #xFF))
	(b2 (logand (floor value #x10000) #xFF))
	(b3 (logand (floor value #x1000000))))
    (cond ((writer-big-endian-p writer)
	   (write-u8-noflush writer b3)
	   (write-u8-noflush writer b2)
	   (write-u8-noflush writer b1)
	   (write-u8-noflush writer b0))
	  (t
	   (write-u8-noflush writer b0)
	   (write-u8-noflush writer b1)
	   (write-u8-noflush writer b2)
	   (write-u8-noflush writer b3)))
    (flush-when-possible writer)))

(defun write-s16 (writer n)
  (write-u16 writer (if (minusp n) (+ #x10000 n) n)))

(defun write-s32 (writer n)
  (write-u32 writer (if (minusp n) (+ #x100000000 n) n)))

(defun write-float (writer x)
  (write-u32 writer (ieee-floats:encode-float32 x)))

;; TODO: write-double

(defun writer-align-2 (writer)
  (when (oddp (writer-current-pos writer))
    (write-u8 writer 0)))

(defun writer-align-2^12 (writer)
  (loop while (plusp (logand (writer-current-pos writer) 4095))
	do (write-u8 writer 0)))


(declaim
 (ftype (function (writer &optional string) (unsigned-byte 32)) write-forward-ref)
 (ftype (function (writer (unsigned-byte 32) &optional string) (unsigned-byte 32)) record-forward-ref))
 

(defun write-forward-ref (writer &optional (label ""))
  (let ((ref-addr (writer-current-pos writer)))
    (push (make-hole :addr ref-addr :label label) (writer-holes writer))
    (write-u32 writer 0)
    ref-addr))

(defun record-forward-ref (writer offset &optional (label ""))
  (let ((ref-addr (+ (writer-current-pos writer) offset)))
    (push (make-hole :addr ref-addr :label label) (writer-holes writer))
    ref-addr))


(declaim (ftype (function (writer (unsigned-byte 32))) resolve-forward-ref))

(defun resolve-forward-ref (writer ref)
  "Resolve forward ref and return the current position."
  (unless (member ref (writer-holes writer) :key #'hole-addr)
    (error "hole not found ~S" ref))
  (setf (writer-holes writer) (delete ref (writer-holes writer) :key #'hole-addr))
  (let ((pos (writer-current-pos writer)))
    (set-u32 writer ref pos)
    pos))


(declaim (ftype (function (writer (or null real))) write-rational write-srational))

(defun write-rational (writer r)
  (if r
      (let ((r (rationalize r)))
	(write-u32 writer (numerator r))
	(write-u32 writer (denominator r)))
      (write-zeros writer 8)))

(defun write-srational (writer r)
  (if r
      (let ((r (rationalize r)))
	(write-s32 writer (numerator r))
	(write-s32 writer (denominator r)))
      (write-zeros writer 8)))

(declaim
 (ftype (function (writer tiff)) write-tiff)
 (ftype (function (writer ifd hash-table &key (:link boolean)) (or null (unsigned-byte 32))) write-ifd)
 (ftype (function (writer ifd (unsigned-byte 32))) write-ifd-image)
 (ftype (function (writer (vector ifd) (unsigned-byte 32)) hash-table) write-ifds))

(defun write-ifds (writer ifds ref)
  "Write IFDs, returning a hash table of IFD -> image ref address."
  (let ((image-refs (make-hash-table :test #'eq))
	(num-ifds (length ifds)))
    (dotimes (i (- num-ifds 1))
      (resolve-forward-ref writer ref)
      (setf ref (write-ifd writer (aref ifds i) image-refs :link t)))
    (resolve-forward-ref writer ref)
    (write-ifd writer (aref ifds (- num-ifds 1)) image-refs)
    image-refs))
    

(defun write-tiff (writer tiff)
  "Write TIFF to WRITER."
  (write-u16 writer (if (tiff-big-endian-p tiff) #x4D4D #x4949))
  (write-u16 writer 42)
  (let* ((image-refs (write-ifds writer (tiff-ifds tiff) (write-forward-ref writer "first IFD")))
	 (images (sort (loop for ifd across (collect-ifds tiff)
			     when (ifd-image ifd)
			     collect ifd)
		       #'< :key #'ifd-original-image-offset)))
    (loop for ifd in images do
	  (let ((ref (gethash ifd image-refs)))
	    (unless ref
	      (error "image without ref in ~A" (ifd-name ifd)))
	    (write-ifd-image writer ifd ref)))))


(defun save-tiff (filename tiff &key (if-exists :error))
  (with-open-file (out filename :direction :output :if-exists if-exists :element-type '(unsigned-byte 8))
    (let ((writer (make-writer out :big-endian (tiff-big-endian-p tiff))))
      (write-tiff writer tiff)
      (writer-flush writer))))
      

(declaim
 (ftype (function (writer ifd-entry) (or null (unsigned-byte 32))) write-ifd-entry)
 (ftype (function (writer ifd-entry (unsigned-byte 32))) write-ifd-entry-values))


(defun write-ifd (writer ifd image-refs &key link)
  "Write IFD. Returns ref to the next IFD link."
  (writer-align-2 writer)
  (write-u16 writer (length (ifd-entries ifd)))
  (let (;; write entries, returning a vector of value backrefs
	(value-refs (map 'vector
			 #'(lambda (e)
			     (when (and (= (ifd-entry-tag e) +strip-offsets+) (integerp (ifd-entry-values e)))
			       ;; single strip offset
			       (setf (gethash ifd image-refs)
				     (record-forward-ref writer 8
				       (format nil "strip offsets ~A" (ifd-name ifd)))))
			     (write-ifd-entry writer e))
			 (ifd-entries ifd))))
    (prog1
	;; write next ifd link
	(if link
	    (write-forward-ref writer (format nil "~A next IFD link" (ifd-name ifd)))
	    (progn (write-u32 writer 0) nil))
      ;; write offline values, excludings IFD entries with just one IFD
      (loop for e across (ifd-entries ifd) and i from 0 do
	    (let ((ref (aref value-refs i))
		  (num-ifds (length (ifd-entry-ifds e))))
	      (when (and ref (/= num-ifds 1))
		(when (= (ifd-entry-tag e) +strip-offsets+)
		  (setf (gethash ifd image-refs) (record-forward-ref writer 0 "strip offsets 2")))
		(if (zerop num-ifds)
		    (write-ifd-entry-values writer e ref)
		    (setf (aref value-refs i)
			  (write-ifd-entry-offsets writer e ref))))))
      (map nil
	   #'(lambda (e ref)
	       (when ref
		 (let ((n (length (ifd-entry-ifds e))))
		   (cond ((= n 1)
			  (writer-align-2 writer)
			  (resolve-forward-ref writer ref)
			  (write-ifd-entry-ifd-value writer (elt (ifd-entry-ifds e) 0) image-refs))
			 ((> n 1)
			  (loop for ifd across (ifd-entry-ifds e)
				and offs from 0 by 4
				do
				(writer-align-2 writer)
				(resolve-forward-ref writer (+ ref offs))
				(write-ifd-entry-ifd-value writer ifd image-refs)))))))
	   (ifd-entries ifd)
	   value-refs))))

(defun write-ifd-entry (writer entry)
  "Write IFD entry.
If the value if too long to write it inline, returns the adress of the forward reference to the value.
Otherwise, returns nil."
  (write-u16 writer (ifd-entry-tag entry))
  (write-u16 writer (ifd-entry-type entry))
  ;; TODO: special handling of Hasselblad Makernotes needed: length goes here
  (write-u32 writer (ifd-entry-count entry))
  (cond
    ((and (ifd-value-inline-p (ifd-entry-type entry) (ifd-entry-count entry))
	  (zerop (length (ifd-entry-ifds entry))))
     (write-inline-value writer entry)
     nil)
    (t
     (write-forward-ref writer "IFD entry value address"))))

(defun write-inline-value (writer entry)
  (let ((count (ifd-entry-count entry))
	(val (ifd-entry-values entry)))
    (ecase (ifd-entry-type entry)
      ((#.+BYTE+ #.+UNDEFINED+)
       (if (vectorp val) (write-bytes writer val) (write-u8 writer val))
       (dotimes (i (- 4 count))
	 (write-u8 writer 0)))
      (#.+SBYTE+
       (if (vectorp val) (write-sbytes writer val) (write-s8 writer val))
       (dotimes (i (- 4 count))
	 (write-u8 writer 0)))
      (#.+ASCII+
       (cond ((stringp val)
	      (loop for c across val do
		    (write-u8 writer (char-code c)))
	      (dotimes (i (- 4 (length val)))
		(write-u8 writer 0)))
	     (t
	      (let ((num-written 0))
		(loop for str across val do
		      (loop for c across str do
			    (write-u8 writer (char-code c)))
		      (write-u8 writer 0)
		      (incf num-written (+ (length str) 1)))
		(dotimes (i (- 4 num-written))
		  (write-u8 writer 0))))))
      (#.+SHORT+
       (ecase count
	 (1 (write-u16 writer val)
	    (write-u16 writer 0))
	 (2 (write-u16 writer (aref val 0))
	    (write-u16 writer (aref val 1)))))
      (#.+SSHORT+
       (ecase count
	 (1 (write-s16 writer val)
	    (write-s16 writer 0))
	 (2 (write-s16 writer (aref val 0))
	    (write-s16 writer (aref val 1)))))
      (#.+LONG+ (write-u32 writer val))
      (#.+SLONG+ (write-s32 writer val))
      ;; TODO: +FLOAT+
      )))


(defun write-ifd-entry-ifd-value (writer ifd image-refs)
  "Write an IFD as value of an IFD entry."
  (declare (type writer writer)
	   (type ifd ifd))
  (write-ifd writer ifd image-refs))


(defun write-ifd-entry-values (writer entry ref)
  "Write values. Return the start position."
  (declare (type ifd-entry entry))
  (writer-align-2 writer)
  (prog1
      (resolve-forward-ref writer ref)
    (let ((values (ifd-entry-values entry)))
      (ecase (ifd-entry-type entry)
	((#.+BYTE+ #.+UNDEFINED+)
	 (write-bytes writer values))
	(#.+SBYTE+
	 (write-sbytes writer values))
	(#.+ASCII+
	 (cond ((stringp values)
		(loop for c across values do
		      (write-u8 writer (char-code c)))
		(write-u8 writer 0))
	       (t
		(loop for str across values do
		      (loop for c across str do
			    (write-u8 writer (char-code c)))
		      (write-u8 writer 0)))))
	(#.+SHORT+
	 (map nil #'(lambda (w) (write-u16 writer w)) values))
	(#.+LONG+
	 (if (= (ifd-entry-tag entry) +strip-offsets+)
	     (dotimes (i (ifd-entry-count entry))
	       (write-forward-ref writer "strip offsets 3"))
	     (map nil #'(lambda (w) (write-u32 writer w)) values)))
	(#.+RATIONAL+
	 (if (vectorp values)
	     (map nil #'(lambda (r) (write-rational writer r)) values)
	     (write-rational writer values)))
	(#.+SSHORT+
	 (map nil #'(lambda (w) (write-s16 writer w)) values))
	(#.+SLONG+
	 (map nil #'(lambda (w) (write-s32 writer w)) values))
	(#.+SRATIONAL+
	 (if (vectorp values)
	     (map nil #'(lambda (r) (write-srational writer r)) values)
	     (write-srational writer values)))
	;; TODO: +FLOAT+ +DOUBLE+
	))))

(defun write-ifd-entry-offsets (writer entry ref)
  "Write values. Return the start position."
  (declare (type ifd-entry entry))
  (writer-align-2 writer)
  (prog1
      (resolve-forward-ref writer ref)
    (let ((values (ifd-entry-values entry)))
      (unless (eql (ifd-entry-type entry) +LONG+)
	(error "unexpected entry type ~S" entry))
      (dotimes (i (ifd-entry-count entry))
	(write-forward-ref writer "nested IFD offsets")))))

(defun write-ifd-image (writer ifd ref)
  (when (ifd-image ifd)
    (let* ((entry (find-entry ifd +strip-byte-counts+))
	   (count (ifd-entry-count entry))
	   (strip-byte-counts (ifd-entry-values entry)))
      ;; (format t "Image for entry ~A: ~S~%" (ifd-name ifd) entry)
      (cond ((= count 1)
	     (writer-align-2^12 writer)
	     (resolve-forward-ref writer ref)
	     (write-bytes writer (ifd-image ifd)))
	    (t
	     (loop for len across strip-byte-counts
		   and offs = 0 then (+ offs len)
		   and ref-addr = ref then (+ ref-addr 4)
		   do
		   (writer-align-2 writer)
		   (resolve-forward-ref writer ref-addr)
		   (write-bytes writer (ifd-image ifd) :start offs :end (+ offs len))))))))


(declaim (ftype (function ((vector ifd-entry) ifd-entry) (vector ifd-entry)) insert-entry))
(defun insert-entry (entries entry)
  (let* ((n (length entries))
	 (tag (ifd-entry-tag entry))
	 (i (do ((i 0 (+ i 1)))
		((or (>= i n) (>= (ifd-entry-tag (aref entries i)) tag))
		 i))))
    (cond ((>= i n) (concatenate 'vector entries (list entry)))
	  ((= (ifd-entry-tag (aref entries i)) tag)
	   (setf (aref entries i) entry)
	   entries)
	  (t (concatenate 'vector (subseq entries 0 i) (list entry) (subseq entries i))))))

(defun new-entry (tag type value)
  (cond ((= type +ASCII+)
	 (make-ifd-entry :tag tag :type type :count (+ (length value) 1) :values value))
	((vectorp value)
	 (make-ifd-entry :tag tag :type type :count (length value) :values value))
	(t
	 (make-ifd-entry :tag tag :type type :count 1 :values value))))


(defun set-tag-when-empty (ifd tag type value &key force)
  (let* ((entries (ifd-entries ifd))
	 (i (position tag entries :key #'ifd-entry-tag)))
    (if i
	(when (or force (empty-value-p (aref entries i)))
	  (setf (aref entries i)
		(new-entry tag type value)))
	(let ((entry (new-entry tag type value)))
	  (setf (ifd-entries ifd)
		(insert-entry entries entry))))))
	  

(defun set-tag (ifd tag type value)
  (let* ((entries (ifd-entries ifd))
	 (i (position tag entries :key #'ifd-entry-tag)))
    (if i
	(setf (aref entries i)
	      (new-entry tag type value))
	(let ((entry (new-entry tag type value)))
	  (setf (ifd-entries ifd)
		(insert-entry entries entry))))))


(defun remove-tag (ifd tag)
  (setf (ifd-entries ifd)
	(remove tag (ifd-entries ifd) :key #'ifd-entry-tag)))

(defun current-lens-name (tiff)
  "The lens name (LensModel) in the Exif IFD, or NIL if there is none."
  (let* ((exif (find-ifd "ExifIFD0" tiff))
	 (entry (and exif (find-entry exif #xA434))))
    (and entry
	 (not (empty-value-p entry))
	 (stringp (ifd-entry-values entry))
	 (ifd-entry-values entry))))


(defparameter *supported-cameras*
  '(("Hasselblad CFV II 50C/907X" "1.5.2")
    ("Hasselblad CFV II 50C/Electronic Shutter" "1.5.2")
    ("Hasselblad CFV 100C/907X" "4.0.0" "4.1.1" "4.2.0")
    ("Hasselblad CFV 100C/Electronic Shutter" "4.0.0" "4.1.1" "4.2.0")))


(defun writing-supported-p (tiff)
  "Check if writing this file is supported."
  (let ((model (tag-value tiff #xC614))
	(firmware-version (tag-value tiff #x0131)))
    (some #'(lambda (spec)
	      (destructuring-bind (camera &rest versions) spec
		(and (string= model camera)
		     (member firmware-version versions :test #'string=))))
	  *supported-cameras*)))


(defun native-lens-p (tiff)
  "Was the image taken with a native (electronically connected) lens?
Checks the Hasselblad MakerNote, which is written by the camera and never
modified by us. With a native lens, it contains a lens info block (#x0018)
and a focal length code (byte 14 of #x0017); the CFV 100C also records the
lens serial number (#x0061), the CFV II 50C does not. All are absent with
dumb adapters or on technical cameras. Any one of them counts."
  (let ((makernote (find-ifd "MakerNote0" tiff)))
    (when makernote
      (let ((snr (find-entry makernote #x0061))
	    (lens-info (find-entry makernote #x0018))
	    (info (find-entry makernote #x0017)))
	(or (and snr (not (empty-value-p snr)))
	    (and lens-info (not (empty-value-p lens-info)))
	    (and info
		 (let ((v (ifd-entry-values info)))
		   (and (typep v '(vector (unsigned-byte 8)))
			(= (length v) 17)
			(/= 0 (aref v 14))))))))))

(defun check-writable (file tiff lens force)
  "Signal an error if FILE (already read as TIFF) must not be modified.
Files taken with a native lens are never modified, even with FORCE.
Replacing a different lens requires FORCE."
  (when (native-lens-p tiff)
    (error "taken with a native lens~@[ (~A)~]; such files are never modified"
	   (let ((lens (tag-value tiff #xA434))) (and (stringp lens) lens))))
  (let ((current (current-lens-name tiff)))
    (when (and lens current (not force)
	       (string/= current (lens-name lens)))
      (error "lens is already set to ~S. Use --force to replace it." current)))
  (unless force
    (unless (string-equal (pathname-type file) "3FR")
      (error "Only .3FR files are supported. Use --force to override."))
    (unless (writing-supported-p tiff)
      (error "This camera model and firmware version is not supported. Use --force to override."))))

(defun write-metadata (file &key lens f-number focal-length output-dir force)
  (declare (type (or string pathname) file)
	   (type (or null lens) lens)
	   (type (or null rational) f-number focal-length)
	   (type (or null pathname) output-dir))
  (when (and lens (not focal-length))
    (setf focal-length (default-focal-length lens)))
  ;; Check on a cheap metadata-only read before reading the image data.
  (check-writable file (read-tiff file) lens force)
  (let* ((*read-images* t)
	 (tiff (read-tiff file))
	 (exif (find-ifd "ExifIFD0" tiff))
	 (name (if output-dir
		   (merge-pathnames (file-namestring file) output-dir)
		   file)))
    (unless exif
      (error "Exif IFD not found"))
    (let* ((previous-lens (current-lens-name tiff))
	   ;; check-writable ensured that replacing a different lens is forced
	   (replacing-p (and lens previous-lens
			     (string/= previous-lens (lens-name lens)))))
      (cond (replacing-p
	     ;; The focal length belongs to the replaced lens: set or remove it.
	     (cond (focal-length
		    (set-tag exif #x920A +RATIONAL+ focal-length)
		    (set-tag exif #xA405 +SHORT+ (round (* focal-length 43/55))))
		   (t
		    (remove-tag exif #x920A)
		    (remove-tag exif #xA405))))
	    (focal-length
	     (set-tag-when-empty exif #x920A +RATIONAL+ focal-length :force force)
	     (set-tag-when-empty exif #xA405 +SHORT+ (round (* focal-length 43/55)) :force force))))
    (when f-number
      (set-tag-when-empty exif #x829D +RATIONAL+ f-number :force force))
    (when lens
      ;; The lens fields are written as a unit, so that no field of a
      ;; previous lens remains.
      (set-tag exif #xA434 +ASCII+ (lens-name lens))
      (if (lens-make lens)
	  (set-tag exif #xA433 +ASCII+ (lens-make lens))
	  (remove-tag exif #xA433))
      (if (lens-serial-number lens)
	  (set-tag exif #xA435 +ASCII+ (lens-serial-number lens))
	  (remove-tag exif #xA435))
      (set-tag exif #xA432 +RATIONAL+
	       (vector
		(lens-min-focal-length lens)
		(lens-max-focal-length lens)
		(lens-max-aperture-at-min-focal-length lens)
		(lens-max-aperture-at-max-focal-length lens))))
    (save-tiff name tiff :if-exists :rename)))
