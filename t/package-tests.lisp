(in-package :cl-sexp-parser.tests)

(deftest test-keyword-symbols
  "Test keyword symbol parsing (:symbol)"
  (testing "Basic keyword"
    (let ((tree (parse ":hello")))
      (ok (typep tree 'root-node))
      (let ((keyword-node (find-if (lambda (child) (typep child 'token-node))
                                   (node-children tree))))
        (ok (typep keyword-node 'token-node))
        (ok (eq (node-type keyword-node) :keyword))
        (ok (string= (node-raw-content keyword-node) ":hello")))))
  
  (testing "Keyword with special characters"
    (let ((tree (parse ":my-key")))
      (ok (typep tree 'root-node))
      (let ((keyword-node (find-if (lambda (child) (typep child 'token-node))
                                   (node-children tree))))
        (ok (typep keyword-node 'token-node))
        (ok (eq (node-type keyword-node) :keyword))
        (ok (string= (node-raw-content keyword-node) ":my-key")))))
  
  (testing "Empty keyword (:||) is allowed"
    (let ((tree (parse ":||")))
      (ok (typep tree 'root-node))
      (let ((keyword-node (find-if (lambda (child) (typep child 'token-node))
                                   (node-children tree))))
        (ok (typep keyword-node 'token-node))
        (ok (eq (node-type keyword-node) :keyword))
        (ok (string= (node-raw-content keyword-node) ":||")))))
  
  (testing "Double colons at start (::symbol) are allowed"
    (let ((tree (parse "::valid")))
      (ok (typep tree 'root-node))
      (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep symbol-node 'token-node))
        (ok (eq (node-type symbol-node) :symbol))
        (ok (string= (node-raw-content symbol-node) "::valid"))))))

(deftest test-external-symbols
  "Test external symbol parsing (package:symbol)"
  (testing "Basic external symbol"
    (let ((tree (parse "cl:car")))
      (ok (typep tree 'root-node))
      (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep symbol-node 'token-node))
        (ok (eq (node-type symbol-node) :symbol))
        (ok (string= (node-raw-content symbol-node) "cl:car")))))
  
  (testing "Package with hyphens"
    (let ((tree (parse "my-package:my-function")))
      (ok (typep tree 'root-node))
      (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep symbol-node 'token-node))
        (ok (eq (node-type symbol-node) :symbol))
        (ok (string= (node-raw-content symbol-node) "my-package:my-function")))))
  
  (testing "Invalid: colon at end"
    (ok (signals (parse "package:"))))
  
  (testing "Invalid: multiple single colons"
    (ok (signals (parse "a:b:c")))))

(deftest test-internal-symbols
  "Test internal symbol parsing (package::symbol)"
  (testing "Basic internal symbol"
    (let ((tree (parse "my-pkg::internal-fn")))
      (ok (typep tree 'root-node))
      (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep symbol-node 'token-node))
        (ok (eq (node-type symbol-node) :symbol))
        (ok (string= (node-raw-content symbol-node) "my-pkg::internal-fn")))))
  
  (testing "Internal symbol with special chars"
    (let ((tree (parse "sys::%internal-var")))
      (ok (typep tree 'root-node))
      (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep symbol-node 'token-node))
        (ok (eq (node-type symbol-node) :symbol))
        (ok (string= (node-raw-content symbol-node) "sys::%internal-var"))))))

(deftest test-package-with-escapes
  "Test package notation with escape characters"
  (testing "Escaped colon in symbol name"
    (let ((tree (parse "pkg:a\\:b")))
      (ok (typep tree 'root-node))
      (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep symbol-node 'token-node))
        (ok (eq (node-type symbol-node) :symbol))
        (ok (string= (node-raw-content symbol-node) "pkg:a\\:b")))))
  
  (testing "Multiple escape with colons"
    (let ((tree (parse "pkg:|symbol:with:colons|")))
      (ok (typep tree 'root-node))
      (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep symbol-node 'token-node))
        (ok (eq (node-type symbol-node) :symbol))
        (ok (string= (node-raw-content symbol-node) "pkg:|symbol:with:colons|"))))))

(deftest test-simple-symbols
  "Test symbols without package notation"
  (testing "Simple symbol"
    (let ((tree (parse "hello")))
      (ok (typep tree 'root-node))
      (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep symbol-node 'token-node))
        (ok (eq (node-type symbol-node) :symbol))
        (ok (string= (node-raw-content symbol-node) "hello")))))
  
  (testing "Symbol with numbers"
    (let ((tree (parse "var123")))
      (ok (typep tree 'root-node))
      (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep symbol-node 'token-node))
        (ok (eq (node-type symbol-node) :symbol))
        (ok (string= (node-raw-content symbol-node) "var123")))))
  
  (testing "Number vs symbol"
    (let ((tree (parse "123")))
      (ok (typep tree 'root-node))
      (let ((number-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep number-node 'token-node))
        (ok (eq (node-type number-node) :number))
        (ok (string= (node-raw-content number-node) "123"))))))

(deftest test-package-edge-cases
  "Test edge cases for package notation"
  (testing "Numbers after colons are valid (numeric keywords/symbols)"
    (ok (not (signals (parse ":123"))))
    (ok (not (signals (parse "pkg:123"))))
    (ok (not (signals (parse "pkg::123")))))
  
  (testing "Complex invalid patterns"
    (ok (signals (parse "pkg:::")))
    (ok (signals (parse "a:b:c:d"))))
  
  (testing "Case sensitivity"
    (let ((tree (parse "Package:Symbol")))
      (ok (typep tree 'root-node))
      (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep symbol-node 'token-node))
        (ok (eq (node-type symbol-node) :symbol))
        (ok (string= (node-raw-content symbol-node) "Package:Symbol"))))))