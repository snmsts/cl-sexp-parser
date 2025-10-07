(in-package :cl-sexp-parser.tests)

;;;; Vector literal tests (#(...))

(deftest test-basic-vector-literals
  "Test basic vector literals"
  (testing "Empty vector"
    (let ((tree (parse "#()")))
      (ok (typep tree 'root-node))
      (let ((vector-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep vector-node 'token-node))
        (ok (eq (node-type vector-node) :vector))
        (ok (string= (node-raw-content vector-node) "#()")))))
  
  (testing "Vector with single element"
    (let ((tree (parse "#(1)")))
      (ok (typep tree 'root-node))
      (let ((vector-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep vector-node 'token-node))
        (ok (eq (node-type vector-node) :vector))
        (ok (string= (node-raw-content vector-node) "#(1)")))))
  
  (testing "Vector with multiple elements"
    (let ((tree (parse "#(1 2 3)")))
      (ok (typep tree 'root-node))
      (let ((vector-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep vector-node 'token-node))
        (ok (eq (node-type vector-node) :vector))
        (ok (string= (node-raw-content vector-node) "#(1 2 3)")))))

  (testing "Vector with mixed types"
    (let ((tree (parse "#(hello :world \"string\")")))
      (ok (typep tree 'root-node))
      (let ((vector-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep vector-node 'token-node))
        (ok (eq (node-type vector-node) :vector))
        (ok (string= (node-raw-content vector-node) "#(hello :world \"string\")"))))))

(deftest test-nested-vector-literals
  "Test nested vector literals"
  (testing "Vector containing vectors"
    (let ((tree (parse "#(#(1 2) #(3 4))")))
      (ok (typep tree 'root-node))
      (let ((vector-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep vector-node 'token-node))
        (ok (eq (node-type vector-node) :vector))
        (ok (string= (node-raw-content vector-node) "#(#(1 2) #(3 4))")))))
  
  (testing "Vector containing lists"
    (let ((tree (parse "#((a b) (c d))")))
      (ok (typep tree 'root-node))
      (let ((vector-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep vector-node 'token-node))
        (ok (eq (node-type vector-node) :vector))
        (ok (string= (node-raw-content vector-node) "#((a b) (c d))"))))))

(deftest test-vector-with-whitespace
  "Test vector literals with whitespace"
  (testing "Vector with extra whitespace"
    (let ((tree (parse "#(  1   2   3  )")))
      (ok (typep tree 'root-node))
      (ok (> (length (node-children tree)) 0))
      ;; Vector is now a token node, whitespace is preserved within it
      (let ((vector-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep vector-node 'token-node))
        (ok (eq (node-type vector-node) :vector))
        (ok (string= (node-raw-content vector-node) "#(  1   2   3  )"))
        ;; Vector should preserve internal whitespace in its content
        (ok (string= (serialize vector-node) "#(  1   2   3  )")))))
  
  (testing "Vector with newlines"
    (let ((tree (parse (format nil "#(1~%2~%3)"))))
      (ok (typep tree 'root-node))
      (let ((vector-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep vector-node 'token-node))
        (ok (eq (node-type vector-node) :vector))
        (ok (string= (node-raw-content vector-node) (format nil "#(1~%2~%3)")))))))

(deftest test-vector-with-comments
  "Test vector literals with comments"
  (testing "Vector with line comments"
    (let ((tree (parse (format nil "#(1 ; comment~%2)"))))
      (ok (typep tree 'root-node))
      (let ((vector-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep vector-node 'token-node))
        (ok (eq (node-type vector-node) :vector))
        (ok (string= (node-raw-content vector-node) (format nil "#(1 ; comment~%2)"))))))
  
  (testing "Vector with block comments"
    (let ((tree (parse "#(1 #| comment |# 2)")))
      (ok (typep tree 'root-node))
      (let ((vector-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep vector-node 'token-node))
        (ok (eq (node-type vector-node) :vector))
        (ok (string= (node-raw-content vector-node) "#(1 #| comment |# 2)"))))))

(deftest test-vector-error-conditions
  "Test error conditions for vector literals"
  (testing "Unterminated vector should signal error"
    (ok (signals (parse "#(1 2 3") 'parsing-error)))
  
  (testing "Vector with only # should not be recognized as vector"
    (let ((tree (parse "#")))
      (ok (typep tree 'root-node))
      (let ((token-node (find-if (lambda (child) (typep child 'token-node))
                                 (node-children tree))))
        (ok (typep token-node 'token-node))
        (ok (eq (node-type token-node) :symbol))
        (ok (string= (node-raw-content token-node) "#"))))))

(deftest test-position-tracking-vectors
  "Test position tracking for vector literals"
  (testing "Empty vector position"
    (let ((tree (parse "#()")))
      (ok (typep tree 'root-node))
      (let ((vector-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep vector-node 'token-node))
        (ok (eq (node-type vector-node) :vector))
        (ok (= 1 (source-position-line (node-start-pos vector-node))))
        (ok (= 0 (source-position-column (node-start-pos vector-node))))
        (ok (= 0 (source-position-offset (node-start-pos vector-node))))
        (ok (= 1 (source-position-line (node-end-pos vector-node))))
        (ok (= 3 (source-position-column (node-end-pos vector-node))))
        (ok (= 3 (source-position-offset (node-end-pos vector-node)))))))
  
  (testing "Simple vector position"
    (let ((tree (parse "#(1 2)")))
      (ok (typep tree 'root-node))
      (let ((vector-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep vector-node 'token-node))
        (ok (eq (node-type vector-node) :vector))
        (ok (= 1 (source-position-line (node-start-pos vector-node))))
        (ok (= 0 (source-position-column (node-start-pos vector-node))))
        (ok (= 0 (source-position-offset (node-start-pos vector-node))))
        (ok (= 1 (source-position-line (node-end-pos vector-node))))
        (ok (= 6 (source-position-column (node-end-pos vector-node))))
        (ok (= 6 (source-position-offset (node-end-pos vector-node))))))))

(deftest test-vector-in-complex-expressions
  "Test vector literals in complex expressions"
  (testing "Vector in list"
    (let ((tree (parse "(vector #(1 2 3))")))
      (ok (typep tree 'root-node))
      (let ((list-node (find-if (lambda (child) (typep child 'list-node))
                                (node-children tree))))
        (ok (typep list-node 'list-node))
        (ok (>= (length (node-children list-node)) 2))
        (let* ((children (node-children list-node))
               (symbol-node (find-if (lambda (child) 
                                      (and (typep child 'token-node)
                                           (string= (node-raw-content child) "vector")))
                                    children))
               (vector-node (find-if (lambda (child) 
                                      (and (typep child 'token-node)
                                           (eq (node-type child) :vector)))
                                    children)))
          (ok (typep symbol-node 'token-node))
          (ok (eq (node-type symbol-node) :symbol))
          (ok (string= (node-raw-content symbol-node) "vector"))
          (ok (typep vector-node 'token-node))
          (ok (eq (node-type vector-node) :vector))
          (ok (string= (node-raw-content vector-node) "#(1 2 3)"))))))
  
  (testing "List in vector"
    (let ((tree (parse "#((list 1 2))")))
      (ok (typep tree 'root-node))
      (let ((vector-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep vector-node 'token-node))
        (ok (eq (node-type vector-node) :vector))
        (ok (string= (node-raw-content vector-node) "#((list 1 2))"))))))