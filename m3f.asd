(defsystem "m3f"
  :version (:read-file-form "src/cli.lisp" :at (2 2))
  :author (:read-file-form "src/cli.lisp" :at (3 2))
  :description (:read-file-form "src/cli.lisp" :at (4 2))
  :license "MIT"
  :depends-on ("alexandria" "ieee-floats")
  :pathname "src"
  :components ((:file "utils")
	       (:file "config")
	       (:file "lenses" :depends-on ("utils"))
	       (:file "binary")
	       (:file "tiff" :depends-on ("binary" "lenses"))
	       (:file "tiff-tags" :depends-on ("tiff"))
	       (:file "tiff-writer" :depends-on ("tiff"))
	       (:file "hasselblad")
	       (:file "report" :depends-on ("tiff" "hasselblad"))))

(defsystem "m3f/executable"
  :build-operation program-op
  :build-pathname "m3f"
  :entry-point "cli:main"
  :depends-on ("m3f" "clingon" #+ECL "asdf")
  :components ((:file "src/cli")))

(defsystem "m3f/tests"
    :depends-on ("fiveam" "m3f")
    :pathname "test"
    :components ((:file "tiff-tests")
		 (:file "config-tests")
		 (:file "report-tests")
		 (:file "utils-tests")
		 (:file "lens-tests")))
