(in-package :cl-sexp-parser.tests)

;;;; Character literal tests (#\)

(deftest test-basic-character-literals
  "Test basic character literals"
  (testing "Simple character literal"
    (let ((tree (parse "#\\a")))
      (ok (typep tree 'root-node))
      (let ((char-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
        (ok (typep char-node 'token-node))
        (ok (eq (node-type char-node) :character))
        (ok (string= (node-raw-content char-node) "#\\a")))))
  
  (testing "Uppercase character"
    (let ((tree (parse "#\\A")))
      (ok (typep tree 'root-node))
      (let ((char-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
        (ok (typep char-node 'token-node))
        (ok (eq (node-type char-node) :character))
        (ok (string= (node-raw-content char-node) "#\\A")))))
  
  (testing "Digit character"
    (let ((tree (parse "#\\5")))
      (ok (typep tree 'root-node))
      (let ((char-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
        (ok (typep char-node 'token-node))
        (ok (eq (node-type char-node) :character))
        (ok (string= (node-raw-content char-node) "#\\5"))))))

(deftest test-named-character-literals
  "Test named character literals"
  (testing "Space character"
    (let ((tree (parse "#\\Space")))
      (ok (typep tree 'root-node))
      (let ((char-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
        (ok (typep char-node 'token-node))
        (ok (eq (node-type char-node) :character))
        (ok (string= (node-raw-content char-node) "#\\Space")))))
  
  (testing "Newline character"
    (let ((tree (parse "#\\Newline")))
      (ok (typep tree 'root-node))
      (let ((char-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
        (ok (typep char-node 'token-node))
        (ok (eq (node-type char-node) :character))
        (ok (string= (node-raw-content char-node) "#\\Newline")))))
  
  (testing "Tab character"
    (let ((tree (parse "#\\Tab")))
      (ok (typep tree 'root-node))
      (let ((char-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
        (ok (typep char-node 'token-node))
        (ok (eq (node-type char-node) :character))
        (ok (string= (node-raw-content char-node) "#\\Tab")))))
  
  (testing "Return character"
    (let ((tree (parse "#\\Return")))
      (ok (typep tree 'root-node))
      (let ((char-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
        (ok (typep char-node 'token-node))
        (ok (eq (node-type char-node) :character))
        (ok (string= (node-raw-content char-node) "#\\Return"))))))

(deftest test-special-character-literals
  "Test special character literals"
  (testing "Backslash character"
    (let ((tree (parse "#\\\\")))
      (ok (typep tree 'root-node))
      (let ((char-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
        (ok (typep char-node 'token-node))
        (ok (eq (node-type char-node) :character))
        (ok (string= (node-raw-content char-node) "#\\\\")))))
  
  (testing "Quote character"
    (let ((tree (parse "#\\\"")))
      (ok (typep tree 'root-node))
      (let ((char-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
        (ok (typep char-node 'token-node))
        (ok (eq (node-type char-node) :character))
        (ok (string= (node-raw-content char-node) "#\\\"")))))
  
  (testing "Parenthesis characters"
    (let ((tree (parse "#\\(")))
      (ok (typep tree 'root-node))
      (let ((char-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
        (ok (typep char-node 'token-node))
        (ok (eq (node-type char-node) :character))
        (ok (string= (node-raw-content char-node) "#\\(")))))
  
  (testing "Hash character"
    (let ((tree (parse "#\\#")))
      (ok (typep tree 'root-node))
      (let ((char-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
        (ok (typep char-node 'token-node))
        (ok (eq (node-type char-node) :character))
        (ok (string= (node-raw-content char-node) "#\\#"))))))

(deftest test-character-in-lists
  "Test character literals within lists"
  (testing "Character in list"
    (let ((tree (parse "(#\\a #\\b)")))
      (ok (typep tree 'root-node))
      (let ((list-node (find-if (lambda (child) (typep child 'list-node))
                                (node-children tree))))
        (ok (typep list-node 'list-node))
        (ok (>= (length (node-children list-node)) 2))
        (let* ((children (node-children list-node))
               (char1 (find-if (lambda (child) 
                                (and (typep child 'token-node)
                                     (string= (node-raw-content child) "#\\a")))
                              children))
               (char2 (find-if (lambda (child) 
                                (and (typep child 'token-node)
                                     (string= (node-raw-content child) "#\\b")))
                              children)))
          (ok (typep char1 'token-node))
          (ok (eq (node-type char1) :character))
          (ok (string= (node-raw-content char1) "#\\a"))
          (ok (typep char2 'token-node))
          (ok (eq (node-type char2) :character))
          (ok (string= (node-raw-content char2) "#\\b")))))))

(deftest test-character-error-conditions
  "Test error conditions for character literals"
  (testing "EOF after #\\ should signal error"
    (ok (signals (parse "#\\") 'parsing-error)))
  
  (testing "Invalid character name"
    ;; This might be implementation-dependent
    ;; For now, we'll accept any sequence after #\ as valid
    (let ((tree (parse "#\\InvalidName")))
      (ok (typep tree 'root-node))
      (let ((char-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
        (ok (typep char-node 'token-node))
        (ok (eq (node-type char-node) :character))
        (ok (string= (node-raw-content char-node) "#\\InvalidName"))))))

(deftest test-position-tracking-characters
  "Test position tracking for character literals"
  (testing "Single character position"
    (let ((tree (parse "#\\a")))
      (ok (typep tree 'root-node))
      (let ((char-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
        (ok (typep char-node 'token-node))
        (ok (eq (node-type char-node) :character))
        (ok (= 1 (source-position-line (node-start-pos char-node))))
        (ok (= 0 (source-position-column (node-start-pos char-node))))
        (ok (= 0 (source-position-offset (node-start-pos char-node))))
        (ok (= 1 (source-position-line (node-end-pos char-node))))
        (ok (= 3 (source-position-column (node-end-pos char-node))))
        (ok (= 3 (source-position-offset (node-end-pos char-node)))))))
  
  (testing "Named character position"
    (let ((tree (parse "#\\Space")))
      (ok (typep tree 'root-node))
      (let ((char-node (find-if (lambda (child) (typep child 'token-node))
                                (node-children tree))))
        (ok (typep char-node 'token-node))
        (ok (eq (node-type char-node) :character))
        (ok (= 1 (source-position-line (node-start-pos char-node))))
        (ok (= 0 (source-position-column (node-start-pos char-node))))
        (ok (= 0 (source-position-offset (node-start-pos char-node))))
        (ok (= 1 (source-position-line (node-end-pos char-node))))
        (ok (= 7 (source-position-column (node-end-pos char-node))))
        (ok (= 7 (source-position-offset (node-end-pos char-node))))))))