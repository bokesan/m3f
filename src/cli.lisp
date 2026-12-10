(defpackage :cli
  (:use :cl)
  (:import-from :clingon :option :option-value :option-derive-error)
  (:import-from :utils :parse-as-rational)
  (:export :main))

(in-package :cli)

;; Don't add anything before these defparameter forms, because they are referenced
;; by form number in the ASDF file. And don't change their order.
(defparameter *version* "0.2.9")
(defparameter *author* "Christoph Breitkopf <chbreitkopf@gmail.com>")
(defparameter *description* "Extract metadata from Hasselblad raw images.")


;;; Clingon :rational option

(defun parse-rational-or-lose (s)
  (let ((val (parse-as-rational s)))
    (unless val
      (error 'option-derive-error :reason (format nil "Cannot parse ~A as rational" s)))
    val))

(defclass option-rational (option)
  ()
  (:default-initargs :parameter "RATIONAL")
  (:documentation "An option for rational numbers"))

(defmethod clingon:make-option ((kind (eql :rational)) &rest rest)
  (apply #'make-instance 'option-rational rest))

(defmethod clingon:initialize-option ((option option-rational) &key)
  "Initializes the rational option. In case the option was
  first initialized by other means, such as environment variables,
  we make sure that the provided value is a valid rational number."
  (call-next-method)

  ;; Nothing to initialize further
  (unless (option-value option)
    (return-from clingon:initialize-option))

  (let ((value (option-value option)))
    (setf (option-value option)
          (etypecase value
            (rational value)
            (string (parse-rational-or-lose value))))))

(defmethod clingon:derive-option-value ((option option-rational) arg &key)
  (parse-rational-or-lose arg))

;;; ---

(defun show-config (verbose)
  (format t "m3f version ~A~%" *version*)
  (let ((lisp (lisp-implementation-type))
	(ver (lisp-implementation-version)))
    (cond ((and lisp ver)
	   (format t "Built with ~A ~A~%" lisp ver))
	  ((or lisp ver)
	   (format t "Built with ~A~%" (or lisp ver)))
	  (t
	   (format t "Build information not available.~%"))))
  (format t "Config locations: ~{~A~^ ~}~%"
	  (config:config-pathnames)))



(declaim (ftype (function ((or null string)) (or null pathname)) ensure-directory))

(defun ensure-directory (path)
  "If PATH is not NIL, convert it to a directory pathname.
Signal an error if that directory does not exist."
  (if path
      (let ((dir (uiop:ensure-directory-pathname path)))
	(unless (uiop:directory-exists-p dir)
	  (error "output folder not found: ~S" path))
	dir)
      nil))


(defun next-f-number (f-number &optional (series :full))
  (declare (type rational f-number))
  (find-if
   #'(lambda (x) (> x f-number))
   (ecase series
     (:full #(5/10 7/10 1 14/10 2 28/10 4 56/10 8 11 16 22 32 45 64 90 128 180 256))
     (:half #(7/10 8/10 1 12/10 14/10 17/10 2 24/10 28/10 33/10 4 48/10 56/10 67/10
	      8 95/10 11 13 16 19 22 27 32 38 45 54 64 76 90 107 128))
     (:third #(7/10 8/10 9/10 1 11/10 12/10 14/10 16/10 18/10 2 22/10 25/10
	       28/10 32/10 35/10 4 45/10 5 56/10 63/10 71/10 8 9 10 11 13 14
	       16 18 20 22 25 29 32 36 40 45 51 57 64 72 80 90)))))


(defmacro with-options ((cmd options &optional arguments) &body body)
  (let ((binds (mapcar #'(lambda (sym)
			   `(,sym (clingon:getopt ,cmd ,(intern (symbol-name sym) "KEYWORD"))))
		       options)))
    (when arguments
      (push `(,arguments (clingon:command-arguments ,cmd)) binds))
    `(let ,binds ,@body)))


(defun report-file-error (file message)
  "Report an error processing FILE, after flushing pending normal output."
  (fresh-line *standard-output*)
  (finish-output *standard-output*)
  (let ((*print-pretty* nil)
	(*print-length* 10))
    (format *error-output* "m3f: ~A: ~A~%" file message))
  (finish-output *error-output*))

(defun top-level/handler (cmd)
  (with-options (cmd
		 (map-p detail unknown no-volatile privacy decode-words x-mode
		  f-number focal-length lens output-dir force verbose max-bytes
		  aperture-series config-file show-config)
		 files)
    (when show-config
      (show-config verbose))
    (if (null files)
	(unless show-config
	  (clingon:print-usage cmd t))
	(let ((config (if config-file
			  (config:read-config-file config-file)
			  (config:load-config)))
	      (lensinfo nil)
	      (failed nil)
	      (output-dir (ensure-directory output-dir)))
	  (when (and aperture-series (not f-number))
	    (error "--aperture-series requires --fnumber"))
	  (when lens
	    (setf lensinfo (gethash lens (lenses:from-config config)))
	    (unless lensinfo
	      (error "lens not found: ~S" lens))
	    (unless focal-length
	      (setf focal-length (lenses:default-focal-length lensinfo))))
	  (dolist (f files)
	    (let ((write-p (and (not x-mode) (or f-number focal-length lens))))
	      (when (and (cdr files) (not x-mode) (not write-p))
		(format t "======== ~A~%" f))
	      (handler-case
		  (if write-p
		      (tiff:write-metadata f :f-number f-number :lens lensinfo
					     :focal-length focal-length
					     :output-dir output-dir
					     :force force)
		      (let ((tiff (tiff:read-tiff f)))
			(cond (x-mode
			       (when verbose
				 (format t "~A:~%" f))
			       (report:experimental tiff x-mode))
			      ((not (or detail unknown map-p))
			       (report:summary tiff :privacy privacy))
			      (t
			       (when (or detail unknown)
				 (report:detail tiff
						:filter (cond ((and unknown privacy) :sensitive)
							      ((and unknown no-volatile) :diff)
							      (unknown :all)
							      (privacy :known-sensitive)
							      (no-volatile :known-diff)
							      (t :known))
						:max-bytes max-bytes
						:words decode-words))
			       (when map-p
				 (report:layout tiff))))))
		(end-of-file ()
		  (report-file-error f "unexpected end of file (truncated or malformed file?)")
		  (setf failed t))
		(error (e)
		  (report-file-error f e)
		  (setf failed t))))
	    (when aperture-series
	      (let ((next (next-f-number f-number aperture-series)))
		(unless (or next (null (cdr (member f files))))
		  (error "aperture series exhausted: no stop after f/~F for ~A" f-number
			 (cadr (member f files))))
		(setf f-number next))))
	  (when failed
	    (uiop:quit 1))))))

(defun top-level/options ()
  "Creates and returns the options for the top-level command"
  (list
   (clingon:make-option
    :flag :long-name "show-config" :key :show-config
    :description "show build and configuration info")
   (clingon:make-option
    :string :long-name "config" :key :config-file
    :description "load configuration from this file instead of default locations")
   (clingon:make-option
    :flag
    :short-name #\v :long-name "verbose"
    :key :verbose
    :description "more verbose output")
   (clingon:make-option
    :rational :long-name "fnumber" :description "set the F-number"
    :key :f-number)
   (clingon:make-option
    :enum :long-name "aperture-series" :key :aperture-series
    :description "advance f-number to the next aperture stop after each image"
    :items '(("full" . :full) ("half" . :half) ("third" . :third)))
   (clingon:make-option
    :rational :long-name "focallength" :description "set the focal length"
    :key :focal-length)
   (clingon:make-option
    :string :long-name "lens" :description "set the lens"
    :key :lens)
   (clingon:make-option
    :string :short-name #\o :long-name "output-dir" :key :output-dir
    :description "destination folder when writing metadata")
   (clingon:make-option
    :flag :long-name "force" :key :force
    :description "force writing metadata for non-supported cameras or files,
and allow replacing existing values and a previously set lens.
Files taken with a native lens are never modified.")
   (clingon:make-option
    :integer
    :short-name #\X
    :key :x-mode
    :description "experimental options")
   (clingon:make-option
    :flag
    :short-name #\D :long-name "detail"
    :key :detail
    :description "show IFD entries instead of summary information")
   (clingon:make-option
    :flag
    :long-name "layout"
    :key :map-p
    :description "show file layout map")
   (clingon:make-option
    :flag
    :short-name #\U :long-name "unknown"
    :key :unknown
    :description "display unknown tags. Implies --detail")
   (clingon:make-option
    :flag
    :short-name #\V :long-name "no-volatile"
    :key :no-volatile
    :description "omit tags that change with each image, such as timestamps.
The image count for exposure or focus bracket sequences is not omitted.")
   (clingon:make-option
    :flag
    :long-name "privacy"
    :key :privacy
    :description "omit tags containing possibly sensitive information such as serial numbers, timestamps, or location data")
   (clingon:make-option
    :flag
    :long-name "decode-words"
    :key :decode-words
    :description "display short, long, and rational values for bytes and unknown")
   (clingon:make-option
    :integer
    :long-name "max-bytes"
    :initial-value 32
    :key :max-bytes
    :description "truncate byte or undefined fields to this size in detail output")))

(defun top-level/command ()
  "Creates and returns the top-level command"
  (clingon:make-command
   :name "m3f"
   :description *description*
   :version *version*
   :authors (list *author*)
   :usage "[option...] file..."
   :options (top-level/options)
   :handler #'top-level/handler))

(defun main ()
  (let ((app (top-level/command)))
    (clingon:run app)))
