(in-package :cl-sexp-parser.tests)

;;;; Block comment tests (#|...|#)

(deftest test-basic-block-comments
  "Test basic block comment functionality"
  (testing "Simple block comment"
    (let ((tree (parse "#|test|#")))
      (ok (typep tree 'root-node))
      (let ((comment-node (find-if (lambda (child) (typep child 'comment-node))
                                   (node-children tree))))
        (ok (typep comment-node 'comment-node))
        (ok (string= (node-raw-content comment-node) "#|test|#")))))
  
  (testing "Block comment with spaces"
    (let ((tree (parse "#| hello world |#")))
      (ok (typep tree 'root-node))
      (let ((comment-node (find-if (lambda (child) (typep child 'comment-node))
                                   (node-children tree))))
        (ok (typep comment-node 'comment-node))
        (ok (string= (node-raw-content comment-node) "#| hello world |#")))))
  
  (testing "Block comment with newlines"
    (let ((tree (parse (format nil "#|~%multiline~%comment~%|#"))))
      (ok (typep tree 'root-node))
      (let ((comment-node (find-if (lambda (child) (typep child 'comment-node))
                                   (node-children tree))))
        (ok (typep comment-node 'comment-node))
        (ok (string= (node-raw-content comment-node) (format nil "#|~%multiline~%comment~%|#")))))))

(deftest test-nested-block-comments
  "Test nested block comment functionality"
  (testing "Simple nested comment"
    (let ((tree (parse "#|outer #|inner|# outer|#")))
      (ok (typep tree 'root-node))
      (let ((comment-node (find-if (lambda (child) (typep child 'comment-node))
                                   (node-children tree))))
        (ok (typep comment-node 'comment-node))
        (ok (string= (node-raw-content comment-node) "#|outer #|inner|# outer|#")))))
  
  (testing "Multiple level nesting"
    (let ((tree (parse "#|level1 #|level2 #|level3|# level2|# level1|#")))
      (ok (typep tree 'root-node))
      (let ((comment-node (find-if (lambda (child) (typep child 'comment-node))
                                   (node-children tree))))
        (ok (typep comment-node 'comment-node))
        (ok (string= (node-raw-content comment-node) "#|level1 #|level2 #|level3|# level2|# level1|#")))))
  
  (testing "Nested with unbalanced inner content"
    (let ((tree (parse "#|outer #|inner #| more |# inner|# outer|#")))
      (ok (typep tree 'root-node))
      (let ((comment-node (find-if (lambda (child) (typep child 'comment-node))
                                   (node-children tree))))
        (ok (typep comment-node 'comment-node))
        (ok (string= (node-raw-content comment-node) "#|outer #|inner #| more |# inner|# outer|#"))))))

(deftest test-block-comment-with-code
  "Test block comments mixed with code"
  (testing "Comment before symbol"
    (let ((tree (parse "#|comment|# symbol")))
      (ok (typep tree 'root-node))
      (ok (> (length (node-children tree)) 1))
      (ok (some (lambda (child) (typep child 'comment-node)) (node-children tree)))
      (ok (some (lambda (child) (typep child 'whitespace-node)) (node-children tree)))
      (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep symbol-node 'token-node))
        (ok (eq (node-type symbol-node) :symbol))
        (ok (string= (node-raw-content symbol-node) "symbol")))))
  
  (testing "Comment after symbol"
    (let ((tree (parse "symbol #|comment|#")))
      (ok (typep tree 'root-node))
      (ok (> (length (node-children tree)) 1))
      (ok (some (lambda (child) (typep child 'comment-node)) (node-children tree)))
      (let ((symbol-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep symbol-node 'token-node))
        (ok (eq (node-type symbol-node) :symbol))
        (ok (string= (node-raw-content symbol-node) "symbol")))))
  
  (testing "Comment in list"
    (let ((tree (parse "(a #|comment|# b)")))
      (ok (typep tree 'root-node))
      (let ((list-node (find-if (lambda (child) (typep child 'list-node))
                                (node-children tree))))
        (ok (typep list-node 'list-node))
        (ok (>= (length (node-children list-node)) 2))
        (let* ((children (node-children list-node))
               (a-node (find-if (lambda (child) 
                                 (and (typep child 'token-node)
                                      (string= (node-raw-content child) "a")))
                               children))
               (b-node (find-if (lambda (child) 
                                 (and (typep child 'token-node)
                                      (string= (node-raw-content child) "b")))
                               children)))
          (ok (typep a-node 'token-node))
          (ok (typep b-node 'token-node))
          (ok (string= (node-raw-content a-node) "a"))
          (ok (string= (node-raw-content b-node) "b")))))))

(deftest test-block-comment-error-conditions
  "Test error conditions for block comments"
  (testing "Unterminated block comment"
    (ok (signals (parse "#|unterminated") 'parsing-error)))
  
  (testing "Unterminated nested comment"
    (ok (signals (parse "#|outer #|inner|# unterminated") 'parsing-error)))
  
)

(deftest test-block-comment-position-tracking
  "Test position tracking for block comments"
  (testing "Simple comment position"
    (let ((tree (parse "#|test|#")))
      (ok (typep tree 'root-node))
      (let ((comment-node (find-if (lambda (child) (typep child 'comment-node))
                                   (node-children tree))))
        (ok (typep comment-node 'comment-node))
        (ok (= 1 (source-position-line (node-start-pos comment-node))))
        (ok (= 0 (source-position-column (node-start-pos comment-node))))
        (ok (= 0 (source-position-offset (node-start-pos comment-node))))
        (ok (= 1 (source-position-line (node-end-pos comment-node))))
        (ok (= 8 (source-position-column (node-end-pos comment-node))))
        (ok (= 8 (source-position-offset (node-end-pos comment-node))))))))