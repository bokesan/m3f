(defpackage :lenses
  (:use :cl :utils)
  (:export :lens :lens-p
	   :from-config
	   :lens-focal-length
	   :lens-max-aperture
	   :lens-min-focal-length
	   :lens-max-focal-length
	   :lens-max-aperture-at-min-focal-length
	   :lens-max-aperture-at-max-focal-length
	   :lens-name :lens-make
	   :lens-serial-number
	   :default-focal-length))

(in-package :lenses)


(defstruct lens
  (name "" :type string)
  (make nil :type (or null string))
  (serial-number nil :type (or null string))
  (min-focal-length 0 :type rational)
  (max-focal-length 0 :type rational)
  (max-aperture-at-min-focal-length 0 :type rational)
  (max-aperture-at-max-focal-length 0 :type rational))

(defun lens-focal-length (lens)
  (values (lens-min-focal-length lens)
	  (lens-max-focal-length lens)))

(defun lens-max-aperture (lens)
  (values (lens-max-aperture-at-min-focal-length lens)
	  (lens-max-aperture-at-max-focal-length lens)))

(defun default-focal-length (lens)
  "The focal length to use for LENS when none is given explicitly.
Returns NIL if the focal length of LENS is unknown, and signals an error for zoom lenses."
  (multiple-value-bind (min max) (lens-focal-length lens)
    (cond ((/= min max)
	   (error "~A is a zoom lens. Use --focallength to set the focal length." (lens-name lens)))
	  ((plusp min) min)
	  (t nil))))

(defun parse-range (lens-name key value)
  "Parse \"x\" or \"x - y\" for field KEY. Returns two rationals,
both 0 if VALUE is NIL or empty."
  (flet ((bad ()
	   (error "lens ~S: invalid ~A: ~S" lens-name key value)))
    (if (or (null value) (string= value ""))
	(values 0 0)
	(let ((parts (mapcar #'(lambda (p) (or (parse-as-rational p) (bad)))
			     (split-and-trim "-" value))))
	  (case (length parts)
	    (1 (values (first parts) (first parts)))
	    (2 (if (<= (first parts) (second parts))
		   (values (first parts) (second parts))
		   (bad)))
	    (t (bad)))))))

(defun from-config (config)
  "Build a hash table tag -> lens from the [lens] sections of CONFIG.
Signals an error for lenses without name or tag, invalid numbers, or duplicate tags."
  (declare (type hash-table config))
  (let ((lenses (make-hash-table :test #'equalp)))
    (dolist (alist (reverse (gethash "lens" config)) lenses)
      (flet ((get-field (key)
	       (let ((v (cdr (assoc key alist :test #'equalp))))
		 (if (equal v "") nil v))))
	(let ((name (get-field "name"))
	      (tag-field (get-field "tag")))
	  (unless name
	    (error "lens without name (tag ~S) in configuration" tag-field))
	  (let ((tags (remove "" (split-and-trim "," (or tag-field "")) :test #'string=)))
	    (unless tags
	      (error "lens ~S has no tag in configuration" name))
	    (multiple-value-bind (fl-min fl-max)
		(parse-range name "focal length" (get-field "focal length"))
	      (multiple-value-bind (ap-min ap-max)
		  (parse-range name "max aperture" (get-field "max aperture"))
		(let ((lens (make-lens :name name
				       :make (get-field "make")
				       :serial-number (get-field "serial number")
				       :min-focal-length fl-min
				       :max-focal-length fl-max
				       :max-aperture-at-min-focal-length ap-min
				       :max-aperture-at-max-focal-length ap-max)))
		  (dolist (tag tags)
		    (let ((other (gethash tag lenses)))
		      (when (and other (not (eq other lens)))
			(error "lens tag ~S used for both ~S and ~S" tag (lens-name other) name)))
		    (setf (gethash tag lenses) lens)))))))))))
