(defpackage :report-tests
  (:use :cl :fiveam))

(in-package :report-tests)

(def-suite report-tests)
(in-suite report-tests)

(test summary
      (let ((tiff (tiff:read-tiff "test/resources/raw1.3FR"))
	    (s (make-string-output-stream)))
	(report:summary tiff :stream s)
	(is (string=
	     "        Device: CFV 100C/907X, firmware 3.2.0
       Created: 2025:01:16 15:46:52
    Dimensions: 8742x11656, crop mode 65:24 (XPan): 4302x11656
          Lens: XCD 28P, serial number: 8QHI15094 (year: 2024)
     Converter: 
     Extension: 
           HTS: ?
           ISO: 400
       Shutter: 1/160
      Aperture: f/4.0
   Light Meter: Centre W
 Exposure Mode: Aperture
    Focus Mode: Single
 Serial Number: JT63001117
GPS Coordinate: ?
   Orientation: Rotate 90 CW
       Quality: 16 bit
 White Balance: Daylight
    Drive Mode: Single Shot
"
	     (get-output-stream-string s)))))

(defun corrupted-copy (bytes pos value)
  (let ((copy (copy-seq bytes)))
    (setf (aref copy pos) value)
    copy))

(test summary-of-corrupted-files
      ;; Overwrite single bytes in the metadata area. Reading may fail with a
      ;; clean EOF or format error, but if it succeeds, the summary must not fail.
      (let ((bytes (with-open-file (in "test/resources/raw1.3FR" :element-type '(unsigned-byte 8))
		     (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
		       (read-sequence buf in)
		       buf)))
	    (path (uiop:tmpize-pathname (merge-pathnames "m3f-report-test.3FR"
							 (uiop:temporary-directory))))
	    (failures '()))
	(unwind-protect
	     (loop for pos from 0 below (min 4000 (length bytes)) by 7
		   for value = (case (mod pos 3) (0 #xFF) (1 0) (t (logand (* pos 37) #xFF)))
		   do (with-open-file (out path :direction :output :if-exists :supersede
						:element-type '(unsigned-byte 8))
			(write-sequence (corrupted-copy bytes pos value) out))
		      (let ((tiff (handler-case (let ((*error-output* (make-broadcast-stream)))
						  (tiff:read-tiff path))
				    (end-of-file () nil)
				    (simple-error () nil))))
			(when tiff
			  (handler-case
			      (report:summary tiff :stream (make-broadcast-stream))
			    (error (e)
			      (push (format nil "byte ~D = ~D: ~A" pos value e) failures))))))
	  (delete-file path))
	(is (null failures) "summary failed for corrupted files:~%~{  ~A~%~}" failures)))

(test format-exposure-time
      (is (eql 1/160 (report::format-exposure-time 1/160)))
      (is (string= "1/160" (report::format-exposure-time 0.00625)))
      (is (string= "1/159" (report::format-exposure-time 0.0063)))
      (is (string= "2.0" (report::format-exposure-time 2.0)))
      (is (string= "" (report::format-exposure-time nil))))
