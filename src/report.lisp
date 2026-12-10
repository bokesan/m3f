(defpackage :report
  (:use :cl :tiff :hasselblad)
  (:import-from :alexandria :when-let :array-index)
  (:export :summary :detail :layout :experimental))

(in-package :report)

(defun experimental (tiff tag)
  "Internal custom format."
  (let ((cam (tag-value tiff #x0110 #x0015))
	(lens (tag-value tiff #xA434))
	(val (tag-value tiff tag)))
    (when val
      (format t "#x~4,'0x: ~S ~S ~S~%" tag val lens cam))))

(defun byte-block-p (v &optional (length 17))
  "Is V a byte vector of the given LENGTH whose first byte is 1?
That is the form of Hasselblad's camera and lens info blocks."
  (and (typep v '(vector (unsigned-byte 8)))
       (= (length v) length)
       (= (aref v 0) 1)))

(defun integer-or-nil (v)
  (if (integerp v) v nil))

(defun format-exposure-time (v)
  "Format an exposure time in seconds. Rationals (from ExposureTime) are
shown as they are, e.g. 1/160. Floats (computed from the APEX
ShutterSpeedValue) are rounded to the form 1/N for short exposures."
  (cond ((null v) "")
	((not (realp v)) v)
	((rationalp v) v)
	((< 0 v 1) (format nil "1/~D" (round (/ v))))
	(t (format nil "~,1F" v))))

(defun summary (tiff &key (stream t) privacy)
  "Show metadata summary as in Phocus \"Capture Info\" tab."
  (labels ((label (s) (format stream "~14@A: " s))
	   (tags (s &rest tags)
	     (label s)
	     (format stream "~A~%" (apply #'tag-value tiff :default "" tags)))
	   (val (s v)
	     (label s)
	     (format stream "~A~%" v))
	   (valid-17-byte-p (v) (byte-block-p v)))
    (let ((orientation (integer-or-nil (tag-value tiff #x0112)))
	  (exposure-mode (tag-value tiff #x8822))
	  (tag0017 (tag-value tiff #x0017))
	  (tag0018 (tag-value tiff #x0018)))
      (let ((device (let ((d (tag-value tiff #x0110 #x0015)))
		      (if (stringp d) d "")))
	    (firmware (tag-value tiff #x0131)))
	(val "Device" (if (and firmware (plusp (length device)))
			  (format nil "~A, firmware ~A" device firmware)
			  device)))
      (unless privacy
	(tags "Created" #x9003))
      (label "Dimensions")
      (let ((d (tag-value tiff #xC620))
	    (crop (tag-value tiff #x0059)))
	(when (and (vectorp d) (= (length d) 2) (every #'integerp d))
	  (let ((width (aref d 0))
		(height (aref d 1))
		(tall-p (portrait-orientation-p orientation)))
	    (if tall-p
		(format stream "~Ax~A" height width)
		(format stream "~Ax~A" width height))
	    (when (and (vectorp crop) (= (length crop) 5) (every #'integerp crop)
		       (/= (aref crop 0) 1))
	      (format stream ", crop mode ~A" (decode-crop-mode crop tall-p))))))
      (format stream "~%")
      (label "Lens")
      (when-let ((lens (tag-value tiff #xA434)))
        (format stream "~A" lens)
	(when-let ((snr (and (not privacy) (decode-serial-number (tag-value tiff #xA435 #x0061)))))
          (format stream ", serial number: ")
	  (if (consp snr)
	      (format stream "~A (year: ~A)"
		      (first snr) (second snr))
	      (format stream "~A" snr))))
      (format stream "~%")
      (val "Converter"
	   (if (valid-17-byte-p tag0018)
	       (case (aref tag0018 4)
		 (0 "")
		 (248 "0.8")
		 (t "?"))
	       "n/a"))
      (val "Extension"
	   (if (valid-17-byte-p tag0018)
	       (if (< 0 (aref tag0018 5) 128)
		   (format nil "~D mm" (aref tag0018 5))
		   "")
	       "n/a"))
      (val "HTS" "?") ; TODO
      (tags "ISO" #x8827)
      (label "Shutter")
      (let ((shutter (format-exposure-time (tag-value tiff #x829A #x9201 #x0063)))
	    (mode (tag-value tiff #x004A)))
	(case mode
	  ((nil 0) (format stream "~A~%" shutter))
	  (1 (format stream "~A [E]~%" shutter))
	  (t (format stream "~A [~S]~%" shutter mode))))
      (label "Aperture")
      (let ((fnum (tag-value tiff #x829D #x9202)))
	(when (realp fnum)
	  ;; Phocus displays with trailing zero decimal, i.e. "f/4.0"
	  (format stream "f/~F" fnum)))
      (format stream "~%")
      (let ((mode (tag-value tiff #x9207))
	    (compensation (tag-value tiff #x9204))
	    (manual-exposure-p (equalp 1 exposure-mode)))
	;; Typical display: "Centre W +0.7 EV"
	;; TODO: round compensation to 1/2 stop / 1/3 stop values, except in M
	(label "Light Meter")
	(format stream "~A" (metering-mode-name mode))
	(when (and (realp compensation) (not (zerop compensation)))
	  ;; In M mode, Phocus does not show this field, so put it in parens
	  (if manual-exposure-p
	      (format stream " (exposure: ~,2@F EV)" compensation)
	      (format stream " ~,2@F EV" compensation)))
	(format stream "~%"))
      (let* ((special (tag-value tiff #x005E))
	     (mode (case exposure-mode
		     (1 "Manual")
		     (2 (if (equalp special 2) "Full Auto" "Program"))
		     (3 "Aperture")
		     (4 "Shutter")
		     (t (format nil "Unknown (~S)" exposure-mode)))))
	(val "Exposure Mode" mode))
      (val "Focus Mode"
	     (if (valid-17-byte-p tag0017)
		 (case (aref tag0017 1)
		   (2 "Manual")
		   (#x42 "Single")
		   (#xC2 "True Focus")
		   (t "?"))
		 "n/a"))
      (unless privacy
	(val "Serial Number" (get-serial-number tiff))
	(val "GPS Coordinate" "?")) ; TODO
      ;; Not displayed in Phocus:
      (when-let ((rot (decode-orientation orientation)))
        (val "Orientation" rot))
      (when-let ((q (get-raw-quality tiff)))
        (val "Quality" q))
      (when-let ((wb (decode-white-balance (tag-value tiff #x0005))))
        (val "White Balance" wb))
      (when-let ((mode (tag-value tiff #x005B)))
        (label "Drive Mode")
	(let ((count (and (integerp mode) (/= mode 0) (/= mode 2)
			  (integer-or-nil (tag-value tiff #x005C))))
	      (name (or (decode-drive-mode mode) (format nil "Unknown (~S)" mode))))
	  (if count
	      (format stream "~A, image ~D" name count)
	      (format stream "~A" name)))
	(format stream "~%")))))

(defun get-serial-number (tiff)
  "Extract Hasselblad camera serial number."
  (declare (type tiff tiff))
  (or (tag-value tiff #xA431 #xC62F)
      ;; If the regular snr fields are missing or empty, try extracting from ImageUniqueID:
      (let ((s (tag-value tiff #xA420)))
	(if (hex-string-p s 32)
	    (let ((pc1 (code-char (read-hex s 12 14)))
		  (pc2 (code-char (read-hex s 14 16)))
		  (snr (read-hex s 16 24)))
	      (format nil "~C~C~D" pc1 pc2 snr))
	    ""))))

(defun detail (tiff &key (stream t) (filter :known) max-bytes words)
  "Show TIFF IFDs with entries."
  (let ((tags (make-tag-table (list *standard-tags* hasselblad:*makernote-tags*)))
	(ifds (collect-ifds tiff)))
    (format stream "Number of IFDs: ~D~%" (length ifds))
    (map nil
	 #'(lambda (ifd) (show-ifd ifd tags :stream stream :filter filter :max-bytes max-bytes :words words))
	 ifds)))

(defun layout (tiff &optional (stream t))
  "Show TIFF file layout."
  (format stream "File layout:~%")
  (report-regions tiff stream))

(declaim (ftype (function ((unsigned-byte 32)) (integer 0 32)) ntz))
(defun ntz (x)
  (declare (type (unsigned-byte 32) x))
  (declare (optimize speed))
  (logcount (logand (lognot x) (- x 1) #xffffffff)))

(defun clp2 (x)
  "Return the smallest power-of-two that is greater than or equal to X."
  (declare (type (unsigned-byte 32) x))
  (if (zerop x)
      0
      (ash 1 (integer-length (1- x)))))

(defun padding-p (from to)
  "Might a range from FROM to TO be padding?
If TO could be aligned to a power-of-two, returns the lowest (at least 1) and highest N
such that 2^N is the alignment.
If not, returns NIL."
  (declare (type (unsigned-byte 32) from to))
  (let ((pwr (ntz to))
	(size (- to from)))
    (if (and (> pwr 0) (< 0 size (ash 1 pwr)))
	(values (max 1 (ntz (clp2 size))) pwr)
	nil)))

(defun show-ifd (ifd tags &key (stream t) filter max-bytes words)
  (declare (type ifd ifd))
  (format stream "~A (~D entries):~%" (ifd-name ifd) (length (ifd-entries ifd)))
  (loop for entry across (ifd-entries ifd) do
       (let* ((tag (ifd-entry-tag entry))
	      (info (gethash tag tags)))
	 (when (ecase filter
		 (:sensitive (not (sensitive-tag-p tag)))
		 (:diff (not (volatile-tag-p tag)))
		 (:all t)
		 (:known info)
		 (:known-sensitive (and info (not (sensitive-tag-p tag))))
		 (:known-diff (and info (not (volatile-tag-p tag)))))
	   (show-ifd-entry entry info :stream stream :max-bytes max-bytes :words words)))))

(declaim (ftype (function (tiff (or stream boolean))) report-regions))
(defun report-regions (tiff s)
  (let ((last 0))
    (loop for region across (tiff-regions tiff) do
      (let ((start (region-start region))
	    (end (region-end region)))
	(cond ((> start last)
	       (format s "  ~8,'0X - ~8,'0X ~9D  ~A~%  " last start (- start last)
		       (multiple-value-bind (least most)
			   (padding-p last start)
			 (cond ((not least) "???")
			       ((= least most)
				(format nil "padding to boundary? (2^~D)" least))
			       (t
				(format nil "padding to boundary? (2^~D - 2^~D)" least most))))))
	      ((< start last)
	       (format s "O "))
	      (t (format s "  ")))
	(format s "~8,'0X - ~8,'0X ~9D  ~A~%" start end (- end start) (region-description region))
	(setq last end)))))


(declaim (ftype (function ((simple-array (unsigned-byte 8) 1)
			   array-index
			   (member :little :big))
			  (unsigned-byte 16))
		aref-short))

(declaim (ftype (function ((simple-array (unsigned-byte 8) 1)
			   array-index
			   (member :little :big))
			  (unsigned-byte 32))
		aref-long))

(defun aref-short (bs i endianness)
  (declare (optimize speed))
  (let ((b0 (aref bs i))
	(b1 (aref bs (+ i 1))))
    (if (eq endianness :little)
	(+ b0 (* 256 b1))
	(+ (* 256 b0) b1))))

(defun aref-long (bs i endianness)
  (declare (optimize speed))
  (let ((b0 (aref bs i))
	(b1 (aref bs (+ i 1)))
	(b2 (aref bs (+ i 2)))
	(b3 (aref bs (+ i 3))))
    (if (eq endianness :little)
	(+ b0 (* 256 b1) (* 256 256 b2) (* 256 256 256 b3))
	(+ b3 (* 256 b2) (* 256 256 b1) (* 256 256 256 b0)))))

(defun aref-sshort (bs i endianness)
  (let ((v (aref-short bs i endianness)))
    (if (< v 32768) v (- v 65536))))

(defun aref-slong (bs i endianness)
  (let ((v (aref-long bs i endianness)))
    (if (< v 2147483648) v (- v 4294967296))))

(defun show-bytes (bs &optional max-len words (stream t))
  (declare (type (array (unsigned-byte 8) 1) bs))
  (let ((n (if (and max-len (< max-len (length bs)))
	       max-len
	       (length bs)))
	(bytes-per-row 16))
    (declare (type (unsigned-byte 32) n))
    (when (> (length bs) n)
      (format stream " (truncated)"))
    (do ((i 0 (+ i bytes-per-row)))
	((>= i n))
      (format stream "~%    ")
      (do ((k 0 (+ k 1)))
	  ((>= k bytes-per-row))
	(if (< (+ i k) n)
	    (format stream " ~2,'0X" (aref bs (+ i k)))
	    (format stream "   ")))
      (format stream "  ")
      (do ((k 0 (+ k 1)))
	  ((or (>= k bytes-per-row) (>= (+ i k) n)))
	(let* ((v (aref bs (+ i k)))
	       (c (if (<= 32 v 126) (code-char v) #\.)))
	  (format stream "~C" c)))
      (when words
	(format stream "~%    ")
	(do ((k 0 (+ k 2)))
	    ((or (>= k bytes-per-row)
		 (>= (+ i k 1) n)))
	  (format stream "~6D" (aref-sshort bs (+ i k) words)))
	(format stream "~%    ")
	(do ((k 0 (+ k 4)))
	    ((or (>= k bytes-per-row)
		 (>= (+ i k 3) n)))
	  (format stream "~12D" (aref-slong bs (+ i k) words)))
	(format stream "~%    ")
	(do ((k 0 (+ k 8)))
	    ((or (>= k bytes-per-row)
		 (>= (+ i k 7) n)))
	  (let* ((n (aref-slong bs (+ i k) words))
		 (d (aref-slong bs (+ i k 4) words))
		 (v (if (zerop d) 0 (/ n d))))
	    (format stream "~24F" v)))))))
	  

(defun show-value (v &optional (stream t))
  (if (and (rationalp v) (not (integerp v)))
      (format stream " ~F" v)
      (format stream " ~S" v)))

(defun show-ifd-entry (e info &key (stream t) max-bytes words)
  (declare (type ifd-entry e)
	   (type list info))
  (let* ((type-name (tiff-type-name (ifd-entry-type e)))
	 (tag-name (or (car info) "*unknown*"))
	 (values (ifd-entry-values e))
	 (displayed-p nil))
    (format stream "  ~4,'0X ~28A ~9A ~7D "
	    (ifd-entry-tag e) tag-name type-name
	    (ifd-entry-count e))
    (when (cdr info)
      (when-let ((disp (funcall (cadr info) values)))
        (format stream " ~A" disp)
	(setq displayed-p t)))
    (unless displayed-p
      (typecase values
	(string (format stream " ~S" values))
	((vector (unsigned-byte 8)) (show-bytes values max-bytes (if words :little) stream))
	(vector (loop for v across values do (show-value v stream)))
	(rational (show-value values stream))
	(symbol (if (eq values :EOF)
		    (format stream " (beyond end of file)")
		    (format stream " ~S" values)))
	(t (format stream " ~S" values))))
    (format stream "~%")))


(defun get-raw-quality (raw)
  "Get raw quality from #x0013. Return NIL if not present."
  (declare (type tiff raw))
  (let ((values (tag-value raw #x0013)))
    (if (and (vectorp values) (= (length values) 2) (every #'integerp values))
	(let ((flags (aref values 0))
	      (depth (ash (aref values 1) -9)))
	  (format nil "~A bit~A"
		  depth
		  (if (zerop (logand flags #x1000)) "" ", HNNR")))
	nil)))
