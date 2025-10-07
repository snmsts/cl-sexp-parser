(defsystem "asd-analyzer"
  :description "Tool for analyzing ASDF system definitions"
  :author "SANO Masatoshi"
  :license "MIT"
  :depends-on ("cl-sexp-parser" "uiop")
  :serial t
  :components ((:file "asd-analyzer")
               (:file "defsystem")
               (:file "defsystem-package-inferred-system"))
  :in-order-to ((test-op (test-op "asd-analyzer/tests"))))

(defsystem "asd-analyzer/tests"
  :description "Test system for asd-analyzer"
  :author "SANO Masatoshi"
  :license "MIT"
  :depends-on ("asd-analyzer" "rove" "dexador" "sb-md5" "sexpline")
  :serial t
  :components ((:module "t"
                :components ((:file "package")
                             (:file "dataset")
                             (:file "download")
                             (:file "parser-tests")
                             (:file "package-nicknames-tests")))
               (:module "utils"
                :components ((:file "output-systems-txt")
                             (:file "parse-components")
                             (:file "parser-runner"))))
  :perform (test-op (op c) (symbol-call :rove :run c)))
