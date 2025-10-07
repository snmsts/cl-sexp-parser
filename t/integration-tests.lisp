(in-package :cl-sexp-parser.tests)

(deftest test-integration-basic
  "Test basic integration of all parser components"
  (testing "Mixed symbol and list parsing"
    (let ((tree (parse "(hello :world)")))
      (ok (typep tree 'root-node))
      (ok (> (length (node-children tree)) 0))
      ;; Find the list node among the children (ignore whitespace)
      (let ((list-node (find-if (lambda (child) (typep child 'list-node))
                                (node-children tree))))
        (ok (typep list-node 'list-node))
        (ok (= 3 (length (node-children list-node))))  ; hello, whitespace, :world
        (let ((hello-node (aref (node-children list-node) 0))
              (whitespace-node (aref (node-children list-node) 1))
              (world-node (aref (node-children list-node) 2)))
          (ok (typep hello-node 'token-node))
          (ok (string= (node-raw-content hello-node) "hello"))
          (ok (typep whitespace-node 'whitespace-node))
          (ok (string= (node-raw-content whitespace-node) " "))
          (ok (typep world-node 'token-node))
          (ok (string= (node-raw-content world-node) ":world"))))))

  (testing "Comments and whitespace preservation"
    (let ((tree (parse (format nil "; comment~%  hello  ~%"))))
      (ok (typep tree 'root-node))
      (ok (> (length (node-children tree)) 0))
      ;; Should have comment, whitespace, and token nodes
      (ok (some (lambda (child) (typep child 'comment-node)) (node-children tree)))
      (ok (some (lambda (child) (typep child 'whitespace-node)) (node-children tree)))
      (ok (some (lambda (child) (typep child 'token-node)) (node-children tree))))))

(deftest test-reader-conditionals
  "Test reader conditional parsing (#+ and #-)"
  (testing "Basic reader conditionals"
    (let ((tree (parse "#+(or) (some-code)")))
      (ok (typep tree 'root-node))
      (ok (> (length (node-children tree)) 0))
      ;; Should parse without error - #+(or) is a valid conditional that evaluates to false
      ))
  
  (testing "Negative reader conditionals"
    (let ((tree (parse "#-(and) (some-code)")))
      (ok (typep tree 'root-node))
      (ok (> (length (node-children tree)) 0))
      ;; Should parse without error - #-(and) is a valid conditional that evaluates to true
      ))
  
  (testing "Complex feature expressions"
    (let ((tree (parse "#+(or sbcl ccl) (implementation-specific-code)")))
      (ok (typep tree 'root-node))
      (ok (> (length (node-children tree)) 0))))
  
  (testing "Reader conditionals from real ASD files"
    ;; This is the exact case that fails in bknr.modules.asd
    (let ((tree (parse "#+(or)	; uses bknr-datastore-actor, currently not supported
		 (:module \"tamagotchi\" :components ((:file \"tamagotchi\")))")))
      (ok (typep tree 'root-node))
      (ok (> (length (node-children tree)) 0)))
    
    ;; Case from cephes.asd
    (let ((tree (parse "#-(and) (some-conditional-code)")))
      (ok (typep tree 'root-node))
      (ok (> (length (node-children tree)) 0)))))

(deftest test-complex-list-structures
  "Test complex list structures that might cause unterminated list errors"
  (testing "Deeply nested lists with conditionals"
    ;; Pattern similar to what might appear in real ASD files
    (let ((tree (parse "(:components
                          ((:module \"src\"
                            :components ((:file \"package\")
                                       (:file \"main\")))
                           #+(or sbcl ccl)
                           (:module \"impl\"
                            :components ((:file \"impl-specific\")))))")))
      (ok (typep tree 'root-node))
      (ok (> (length (node-children tree)) 0))))
  
  (testing "Mixed conditionals and nested structures"
    ;; Simulate complex ASD file structure
    (let ((tree (parse "(defsystem :test-system
                          :description \"Test system\"
                          :components ((:file \"package\")
                                     #+(or)
                                     (:file \"disabled-file\")
                                     (:module \"subdir\"
                                      :components ((:file \"sub1\")
                                                 (:file \"sub2\")))))")))
      (ok (typep tree 'root-node))
      (ok (> (length (node-children tree)) 0)))))