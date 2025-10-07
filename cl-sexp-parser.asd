(defsystem "cl-sexp-parser"
  :description "S-expression parser for Common Lisp"
  :long-description "A parser that extracts tokens and non-tokens (comments, whitespace) from Common Lisp source code while preserving complete positional information."
  :author "SANO Masatoshi"
  :license "MIT"
  :version "0.1.0"
  :depends-on ()
  :serial t
  :components ((:module "src"
                :components ((:file "package")
                             (:file "class")
                             (:file "readtable")
                             (:file "readtable-standard")
                             (:file "readtable-pythonic-strings")
                             (:file "parser"))))
  :in-order-to ((test-op (test-op "cl-sexp-parser/tests"))))

(defsystem "cl-sexp-parser/tests"
  :description "Test suite for cl-sexp-parser"
  :depends-on ("cl-sexp-parser"
               "rove")
  :serial t
  :components ((:module "t"
                :components ((:file "package")
                             (:file "basic-tests")
                             (:file "escape-tests")
                             (:file "quote-macro-tests")
                             (:file "package-tests")
                             (:file "character-tests")
                             (:file "vector-tests")
                             (:file "block-comment-tests")
                             (:file "reader-label-tests")
                             (:file "sharpsign-macro-tests")
                             (:file "integration-tests")
                             (:file "radix-tests")
                             (:file "bit-vector-tests")
                             (:file "numeric-literal-tests"))))
  :perform (test-op (o c) (symbol-call :rove :run-suite :cl-sexp-parser.tests)))
