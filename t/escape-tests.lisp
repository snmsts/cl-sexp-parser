(in-package :cl-sexp-parser.tests)

;;;; Escape processing tests

(deftest test-single-escape-basic
  "Test basic single escape functionality"
  (let ((tree (parse "\\(")))
    (ok (typep tree 'root-node))
    (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
      (ok (typep symbol-node 'token-node))
      (ok (eq :symbol (node-type symbol-node)))
      (ok (string= "\\(" (node-raw-content symbol-node))))))

(deftest test-single-escape-in-symbol
  "Test single escape within symbol"
  (let ((tree (parse "hello\\\\world")))
    (ok (typep tree 'root-node))
    (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
      (ok (typep symbol-node 'token-node))
      (ok (eq :symbol (node-type symbol-node)))
      (ok (string= "hello\\\\world" (node-raw-content symbol-node))))))

(deftest test-single-escape-special-chars
  "Test single escape with various special characters"
  (testing "Escaped semicolon"
    (let ((tree (parse "\\;")))
      (ok (typep tree 'root-node))
      (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep symbol-node 'token-node))
        (ok (eq :symbol (node-type symbol-node)))
        (ok (string= "\\;" (node-raw-content symbol-node))))))
  
  (testing "Escaped closing paren"
    (let ((tree (parse "\\)")))
      (ok (typep tree 'root-node))
      (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep symbol-node 'token-node))
        (ok (eq :symbol (node-type symbol-node)))
        (ok (string= "\\)" (node-raw-content symbol-node)))))))

(deftest test-multiple-escape-basic
  "Test basic multiple escape functionality"
  (let ((tree (parse "|hello world|")))
    (ok (typep tree 'root-node))
    (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
      (ok (typep symbol-node 'token-node))
      (ok (eq :symbol (node-type symbol-node)))
      (ok (string= "|hello world|" (node-raw-content symbol-node))))))

(deftest test-multiple-escape-special-chars
  "Test multiple escape with special characters"
  (let ((tree (parse "|();|")))
    (ok (typep tree 'root-node))
    (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
      (ok (typep symbol-node 'token-node))
      (ok (eq :symbol (node-type symbol-node)))
      (ok (string= "|();|" (node-raw-content symbol-node))))))

(deftest test-multiple-escape-case-preservation
  "Test multiple escape preserves case"
  (let ((tree (parse "|Hello World|")))
    (ok (typep tree 'root-node))
    (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
      (ok (typep symbol-node 'token-node))
      (ok (eq :symbol (node-type symbol-node)))
      (ok (string= "|Hello World|" (node-raw-content symbol-node))))))

(deftest test-single-escape-in-multiple-escape
  "Test single escape within multiple escape"
  (let ((tree (parse "|hello\\|world|")))
    (ok (typep tree 'root-node))
    (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
      (ok (typep symbol-node 'token-node))
      (ok (eq :symbol (node-type symbol-node)))
      (ok (string= "|hello\\|world|" (node-raw-content symbol-node))))))

(deftest test-escape-vs-normal-tokens
  "Test that escaped and normal tokens are properly distinguished"
  (testing "Normal symbol has no escape metadata"
    (let ((tree (parse "hello")))
      (ok (typep tree 'root-node))
      (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep symbol-node 'token-node))
        (ok (eq :symbol (node-type symbol-node)))
        (ok (string= "hello" (node-raw-content symbol-node))))))
  
  (testing "Number is not affected by escape processing"
    (let ((tree (parse "123")))
      (ok (typep tree 'root-node))
      (let ((number-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep number-node 'token-node))
        (ok (eq :number (node-type number-node)))
        (ok (string= "123" (node-raw-content number-node))))))
  
  (testing "Keyword is not affected by escape processing"
    (let ((tree (parse ":keyword")))
      (ok (typep tree 'root-node))
      (let ((keyword-node (find-if (lambda (child) (typep child 'token-node))
                                   (node-children tree))))
        (ok (typep keyword-node 'token-node))
        (ok (eq :keyword (node-type keyword-node)))
        (ok (string= ":keyword" (node-raw-content keyword-node)))))))

(deftest test-escape-in-lists
  "Test escape processing within lists"
  (let ((tree (parse "(\\( |hello world|)")))
    (ok (typep tree 'root-node))
    (let ((list-node (find-if (lambda (child) (typep child 'list-node))
                              (node-children tree))))
      (ok (typep list-node 'list-node))
      (ok (>= (length (node-children list-node)) 2))
      (let* ((children (node-children list-node))
             (child1 (find-if (lambda (child) 
                               (and (typep child 'token-node)
                                    (string= (node-raw-content child) "\\(")))
                             children))
             (child2 (find-if (lambda (child) 
                               (and (typep child 'token-node)
                                    (string= (node-raw-content child) "|hello world|")))
                             children)))
        ;; First child: escaped left paren
        (ok (typep child1 'token-node))
        (ok (eq :symbol (node-type child1)))
        (ok (string= "\\(" (node-raw-content child1)))
        ;; Second child: multiple escaped symbol
        (ok (typep child2 'token-node))
        (ok (eq :symbol (node-type child2)))
        (ok (string= "|hello world|" (node-raw-content child2)))))))

(deftest test-escape-error-conditions
  "Test error conditions in escape processing"
  (testing "EOF after single escape should signal error"
    (ok (signals (parse "symbol\\") 'parsing-error)))
  
  (testing "Unterminated multiple escape should signal error"
    (ok (signals (parse "|unterminated") 'parsing-error))))

(deftest test-position-tracking-with-escapes
  "Test that position tracking works correctly with escape sequences"
  (let ((tree (parse "\\(")))
    (ok (typep tree 'root-node))
    (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
      (ok (typep symbol-node 'token-node))
      (ok (eq :symbol (node-type symbol-node)))
      (ok (= 1 (source-position-line (node-start-pos symbol-node))))
      (ok (= 0 (source-position-column (node-start-pos symbol-node))))
      (ok (= 0 (source-position-offset (node-start-pos symbol-node))))
      (ok (= 1 (source-position-line (node-end-pos symbol-node))))
      (ok (= 2 (source-position-column (node-end-pos symbol-node))))
      (ok (= 2 (source-position-offset (node-end-pos symbol-node)))))))