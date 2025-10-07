(in-package :cl-sexp-parser.tests)

;;;; Quote macro tests

(deftest test-quote-basic
  "Test basic quote macro"
  (let ((tree (parse "'symbol")))
    (ok (typep tree 'root-node))
    (let ((quote-node (find-if (lambda (child) (typep child 'token-node))
                               (node-children tree))))
      (ok (typep quote-node 'token-node))
      (ok (eq :quote (node-type quote-node)))
      (ok (string= "'symbol" (node-raw-content quote-node))))))

(deftest test-backquote-basic
  "Test basic backquote macro"
  (let ((tree (parse "`symbol")))
    (ok (typep tree 'root-node))
    (let ((backquote-node (find-if (lambda (child) (typep child 'token-node))
                                   (node-children tree))))
      (ok (typep backquote-node 'token-node))
      (ok (eq :backquote (node-type backquote-node)))
      (ok (string= "`symbol" (node-raw-content backquote-node))))))

(deftest test-unquote-basic
  "Test basic unquote macro"
  (let ((tree (parse ",symbol")))
    (ok (typep tree 'root-node))
    (let ((unquote-node (find-if (lambda (child) (typep child 'token-node))
                                 (node-children tree))))
      (ok (typep unquote-node 'token-node))
      (ok (eq :unquote (node-type unquote-node)))
      (ok (string= ",symbol" (node-raw-content unquote-node))))))

(deftest test-unquote-splicing
  "Test unquote-splicing macro"
  (let ((tree (parse ",@symbol")))
    (ok (typep tree 'root-node))
    (let ((unquote-splicing-node (find-if (lambda (child) (typep child 'token-node))
                                          (node-children tree))))
      (ok (typep unquote-splicing-node 'token-node))
      (ok (eq :unquote-splicing (node-type unquote-splicing-node)))
      (ok (string= ",@symbol" (node-raw-content unquote-splicing-node))))))

(deftest test-quote-with-lists
  "Test quote macros with lists"
  (let ((tree (parse "'(a b c)")))
    (ok (typep tree 'root-node))
    (let ((quote-node (find-if (lambda (child) (typep child 'token-node))
                               (node-children tree))))
      (ok (typep quote-node 'token-node))
      (ok (eq :quote (node-type quote-node)))
      (ok (string= "'(a b c)" (node-raw-content quote-node))))))

(deftest test-nested-quotes
  "Test nested quote macros"
  (let ((tree (parse "''symbol")))
    (ok (typep tree 'root-node))
    (let ((quote-node (find-if (lambda (child) (typep child 'token-node))
                               (node-children tree))))
      (ok (typep quote-node 'token-node))
      (ok (eq :quote (node-type quote-node)))
      (ok (string= "''symbol" (node-raw-content quote-node))))))

(deftest test-backquote-with-unquote
  "Test backquote with unquote"
  (let ((tree (parse "`(a ,b c)")))
    (ok (typep tree 'root-node))
    (let ((backquote-node (find-if (lambda (child) (typep child 'token-node))
                                   (node-children tree))))
      (ok (typep backquote-node 'token-node))
      (ok (eq :backquote (node-type backquote-node)))
      (ok (string= "`(a ,b c)" (node-raw-content backquote-node))))))

(deftest test-quote-with-whitespace
  "Test quote macros handle whitespace correctly"
  (let ((tree (parse "' symbol")))
    (ok (typep tree 'root-node))
    (ok (= (length (node-children tree)) 1))  ; Quote macro includes internal whitespace
    (let ((quote-node (find-if (lambda (child) (typep child 'token-node))
                               (node-children tree))))
      (ok (typep quote-node 'token-node))
      (ok (eq :quote (node-type quote-node)))
      (ok (string= "' symbol" (node-raw-content quote-node))))))

(deftest test-quote-error-conditions
  "Test error conditions for quote macros"
  (testing "EOF after quote should signal error"
    (ok (signals (parse "'") 'parsing-error)))
  
  (testing "EOF after backquote should signal error"
    (ok (signals (parse "`") 'parsing-error)))
  
  (testing "EOF after unquote should signal error"
    (ok (signals (parse ",") 'parsing-error)))
  
  (testing "EOF after unquote-splicing should signal error"
    (ok (signals (parse ",@") 'parsing-error))))

(deftest test-position-tracking-with-quotes
  "Test that position tracking works correctly with quote macros"
  (let ((tree (parse "'a")))
    (ok (typep tree 'root-node))
    (let ((quote-node (find-if (lambda (child) (typep child 'token-node))
                               (node-children tree))))
      (ok (typep quote-node 'token-node))
      (ok (eq :quote (node-type quote-node)))
      (ok (= 1 (source-position-line (node-start-pos quote-node))))
      (ok (= 0 (source-position-column (node-start-pos quote-node))))
      (ok (= 0 (source-position-offset (node-start-pos quote-node))))
      (ok (= 1 (source-position-line (node-end-pos quote-node))))
      (ok (= 2 (source-position-column (node-end-pos quote-node))))
      (ok (= 2 (source-position-offset (node-end-pos quote-node)))))))