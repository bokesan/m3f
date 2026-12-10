(defpackage :utils-tests
  (:use :cl :fiveam :utils))

(in-package :utils-tests)

(def-suite utils-tests)
(in-suite utils-tests)

(test parse-as-rational
      (is (eql 5 (parse-as-rational "5")))
      (is (eql 28/5 (parse-as-rational "5.6")))
      (is (eql 11/10 (parse-as-rational "1.1")))
      (is (eql 3/2 (parse-as-rational "3/2")))
      (is (eql 4 (parse-as-rational "4.0")))
      (dolist (s '("" "." "/" "1." ".5" "5/" "/5" "1/0" "1.2.3" "1/2/3" "1.2/3"
		   "-1" "+1" " 1" "1e3" "abc"))
	(is (null (parse-as-rational s)) "~S should not parse" s)))
