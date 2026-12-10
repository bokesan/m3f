(defpackage :lens-tests
  (:use :cl :fiveam :lenses))

(in-package :lens-tests)

(def-suite lens-tests)
(in-suite lens-tests)

(defun parse-config (text)
  (with-input-from-string (s text)
    (config::read-config-stream s (make-hash-table :test #'equalp) :source "test")))

(defun lenses (text)
  (from-config (parse-config text)))

(test valid-lenses
      (let ((ls (lenses "[lens]
name = Prime
tag = p, prime
focal length = 400
max aperture = 1.4
serial number = 123

[lens]
name = Zoom
tag = z
make = Tiny Lenses Inc.
focal length = 12 - 800
max aperture = 13 - 22

[lens]
name = Minimal
tag = m
")))
	(is (= 4 (hash-table-count ls)))
	(let ((p (gethash "PRIME" ls)))
	  (is (eq p (gethash "p" ls)))
	  (is (equal '(400 400) (multiple-value-list (lens-focal-length p))))
	  (is (equal '(7/5 7/5) (multiple-value-list (lens-max-aperture p))))
	  (is (equal "123" (lens-serial-number p)))
	  (is (null (lens-make p))))
	(let ((z (gethash "z" ls)))
	  (is (equal '(12 800) (multiple-value-list (lens-focal-length z))))
	  (is (equal '(13 22) (multiple-value-list (lens-max-aperture z)))))
	(let ((m (gethash "m" ls)))
	  (is (equal '(0 0) (multiple-value-list (lens-focal-length m))))
	  (is (equal '(0 0) (multiple-value-list (lens-max-aperture m)))))))

(test invalid-lenses
      (dolist (text '("[lens]
tag = x"
		      "[lens]
name = No Tag"
		      "[lens]
name = Empty Tag
tag = "
		      "[lens]
name = Bad
tag = b
focal length = abc"
		      "[lens]
name = Bad
tag = b
focal length = 1 - 2 - 3"
		      "[lens]
name = Bad
tag = b
focal length = 800 - 12"
		      "[lens]
name = A
tag = dup
[lens]
name = B
tag = DUP"))
	(signals error (lenses text))))

(test config-errors
      (signals config:config-error (parse-config "[lens
name = x"))
      (signals config:config-error (parse-config "[lens]
name x"))
      (signals config:config-error (parse-config "name = x"))
      (handler-case (parse-config "[lens]

nonsense")
	(config:config-error (e)
	  (is (search "test:3:" (princ-to-string e))))))
