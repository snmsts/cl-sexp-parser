(in-package :cl-sexp-parser.tests)

;;;; Sharpsign macro tests (#P, #S, #A, #C with both upper and lowercase)

(deftest test-pathname-literals
  "Test pathname literal parsing with both cases"
  (testing "Uppercase #P pathname literal"
    (let ((tree (parse "#P\"path/to/file\"")))
      (ok (typep tree 'root-node))
      (let ((pathname-node (find-if (lambda (child) (typep child 'token-node))
                                    (node-children tree))))
        (ok (typep pathname-node 'token-node))
        (ok (eq (node-type pathname-node) :pathname))
        (ok (string= (node-raw-content pathname-node) "#P\"path/to/file\"")))))
  
  (testing "Lowercase #p pathname literal"
    (let ((tree (parse "#p\"path/to/file\"")))
      (ok (typep tree 'root-node))
      (let ((pathname-node (find-if (lambda (child) (typep child 'token-node))
                                    (node-children tree))))
        (ok (typep pathname-node 'token-node))
        (ok (eq (node-type pathname-node) :pathname))
        (ok (string= (node-raw-content pathname-node) "#p\"path/to/file\"")))))
  
  (testing "Both cases should have same token type"
    (let ((tree-upper (parse "#P\"test\""))
          (tree-lower (parse "#p\"test\"")))
      (let ((upper-node (find-if (lambda (child) (typep child 'token-node))
                                 (node-children tree-upper)))
            (lower-node (find-if (lambda (child) (typep child 'token-node))
                                 (node-children tree-lower))))
        (ok (eq (node-type upper-node) (node-type lower-node)))
        (ok (eq (node-type upper-node) :pathname))))))

(deftest test-structure-literals
  "Test structure literal parsing with both cases"
  (testing "Uppercase #S structure literal"
    (let ((tree (parse "#S(foo :a 1 :b 2)")))
      (ok (typep tree 'root-node))
      (let ((struct-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep struct-node 'token-node))
        (ok (eq (node-type struct-node) :structure))
        (ok (string= (node-raw-content struct-node) "#S(foo :a 1 :b 2)")))))
  
  (testing "Lowercase #s structure literal"
    (let ((tree (parse "#s(foo :a 1 :b 2)")))
      (ok (typep tree 'root-node))
      (let ((struct-node (find-if (lambda (child) (typep child 'token-node))
                                  (node-children tree))))
        (ok (typep struct-node 'token-node))
        (ok (eq (node-type struct-node) :structure))
        (ok (string= (node-raw-content struct-node) "#s(foo :a 1 :b 2)")))))
  
  (testing "Both cases should have same token type"
    (let ((tree-upper (parse "#S(test)"))
          (tree-lower (parse "#s(test)")))
      (let ((upper-node (find-if (lambda (child) (typep child 'token-node))
                                 (node-children tree-upper)))
            (lower-node (find-if (lambda (child) (typep child 'token-node))
                                 (node-children tree-lower))))
        (ok (eq (node-type upper-node) (node-type lower-node)))
        (ok (eq (node-type upper-node) :structure))))))

(deftest test-array-literals
  "Test array literal parsing with both cases"
  (testing "Uppercase #A array literal"
    (let ((tree (parse "#A(1 2 3)")))
      (ok (typep tree 'root-node))
      (let ((array-node (find-if (lambda (child) (typep child 'token-node))
                                 (node-children tree))))
        (ok (typep array-node 'token-node))
        (ok (eq (node-type array-node) :array))
        (ok (string= (node-raw-content array-node) "#A(1 2 3)")))))
  
  (testing "Lowercase #a array literal"
    (let ((tree (parse "#a(1 2 3)")))
      (ok (typep tree 'root-node))
      (let ((array-node (find-if (lambda (child) (typep child 'token-node))
                                 (node-children tree))))
        (ok (typep array-node 'token-node))
        (ok (eq (node-type array-node) :array))
        (ok (string= (node-raw-content array-node) "#a(1 2 3)")))))

  (testing "Multidimensional arrays with uppercase"
    (let ((tree (parse "#2A((1 2) (3 4))")))
      (ok (typep tree 'root-node))
      (let ((array-node (find-if (lambda (child) (typep child 'token-node))
                                 (node-children tree))))
        (ok (typep array-node 'token-node))
        (ok (eq (node-type array-node) :array))
        (ok (string= (node-raw-content array-node) "#2A((1 2) (3 4))")))))

  (testing "Multidimensional arrays with lowercase"
    (let ((tree (parse "#2a((1 2) (3 4))")))
      (ok (typep tree 'root-node))
      (let ((array-node (find-if (lambda (child) (typep child 'token-node))
                                 (node-children tree))))
        (ok (typep array-node 'token-node))
        (ok (eq (node-type array-node) :array))
        (ok (string= (node-raw-content array-node) "#2a((1 2) (3 4))")))))
  
  (testing "Both cases should have same token type"
    (let ((tree-upper (parse "#A(1 2 3)"))
          (tree-lower (parse "#a(1 2 3)")))
      (let ((upper-node (find-if (lambda (child) (typep child 'token-node))
                                 (node-children tree-upper)))
            (lower-node (find-if (lambda (child) (typep child 'token-node))
                                 (node-children tree-lower))))
        (ok (eq (node-type upper-node) (node-type lower-node)))
        (ok (eq (node-type upper-node) :array))))))

(deftest test-complex-literals
  "Test complex number literal parsing with both cases"
  (testing "Uppercase #C complex literal"
    (let ((tree (parse "#C(1.0 2.0)")))
      (ok (typep tree 'root-node))
      (let ((complex-node (find-if (lambda (child) (typep child 'token-node))
                                   (node-children tree))))
        (ok (typep complex-node 'token-node))
        (ok (eq (node-type complex-node) :complex-number))
        (ok (string= (node-raw-content complex-node) "#C(1.0 2.0)")))))
  
  (testing "Lowercase #c complex literal"
    (let ((tree (parse "#c(1.0 2.0)")))
      (ok (typep tree 'root-node))
      (let ((complex-node (find-if (lambda (child) (typep child 'token-node))
                                   (node-children tree))))
        (ok (typep complex-node 'token-node))
        (ok (eq (node-type complex-node) :complex-number))
        (ok (string= (node-raw-content complex-node) "#c(1.0 2.0)")))))
  
  (testing "Both cases should have same token type"
    (let ((tree-upper (parse "#C(3 4)"))
          (tree-lower (parse "#c(3 4)")))
      (let ((upper-node (find-if (lambda (child) (typep child 'token-node))
                                 (node-children tree-upper)))
            (lower-node (find-if (lambda (child) (typep child 'token-node))
                                 (node-children tree-lower))))
        (ok (eq (node-type upper-node) (node-type lower-node)))
        (ok (eq (node-type upper-node) :complex-number))))))

(deftest test-sharpsign-literals-in-lists
  "Test sharpsign literals within lists and structures"
  (testing "Pathname in list"
    (let ((tree (parse "(#p\"file1\" #P\"file2\")")))
      (ok (typep tree 'root-node))
      (let ((list-node (find-if (lambda (child) (typep child 'list-node))
                                (node-children tree))))
        (ok (typep list-node 'list-node))
        (let* ((children (node-children list-node))
               (path1 (find-if (lambda (child) 
                               (and (typep child 'token-node)
                                    (string= (node-raw-content child) "#p\"file1\"")))
                              children))
               (path2 (find-if (lambda (child) 
                               (and (typep child 'token-node)
                                    (string= (node-raw-content child) "#P\"file2\"")))
                              children)))
          (ok (typep path1 'token-node))
          (ok (eq (node-type path1) :pathname))
          (ok (typep path2 'token-node))
          (ok (eq (node-type path2) :pathname))))))
  
  (testing "Mixed case sharpsign literals"
    (let ((tree (parse "(#C(1 2) #s(point :x 3 :y 4) #a(1 2 3))")))
      (ok (typep tree 'root-node))
      (let ((list-node (find-if (lambda (child) (typep child 'list-node))
                                (node-children tree))))
        (ok (typep list-node 'list-node))
        (let* ((children (node-children list-node))
               (complex-node (find-if (lambda (child) 
                                      (and (typep child 'token-node)
                                           (eq (node-type child) :complex-number)))
                                     children))
               (struct-node (find-if (lambda (child) 
                                     (and (typep child 'token-node)
                                          (eq (node-type child) :structure)))
                                    children))
               (array-node (find-if (lambda (child) 
                                    (and (typep child 'token-node)
                                         (eq (node-type child) :array)))
                                   children)))
          (ok (typep complex-node 'token-node))
          (ok (typep struct-node 'token-node))
          (ok (typep array-node 'token-node)))))))

(deftest test-sharpsign-error-conditions
  "Test error conditions for sharpsign macros"
  (testing "EOF after #P should signal error"
    (ok (signals (parse "#P") 'parsing-error)))
  
  (testing "EOF after #p should signal error"
    (ok (signals (parse "#p") 'parsing-error)))
  
  (testing "EOF after #S should signal error"
    (ok (signals (parse "#S") 'parsing-error)))
  
  (testing "EOF after #s should signal error"
    (ok (signals (parse "#s") 'parsing-error)))
  
  (testing "EOF after #A should signal error"
    (ok (signals (parse "#A") 'parsing-error)))
  
  (testing "EOF after #a should signal error"
    (ok (signals (parse "#a") 'parsing-error)))
  
  (testing "EOF after #C should signal error"
    (ok (signals (parse "#C") 'parsing-error)))
  
  (testing "EOF after #c should signal error"
    (ok (signals (parse "#c") 'parsing-error))))

(deftest test-position-tracking-sharpsign
  "Test position tracking for sharpsign literals"
  (testing "Pathname position tracking"
    (let ((tree (parse "#p\"test\"")))
      (ok (typep tree 'root-node))
      (let ((pathname-node (find-if (lambda (child) (typep child 'token-node))
                                    (node-children tree))))
        (ok (typep pathname-node 'token-node))
        (ok (eq (node-type pathname-node) :pathname))
        (ok (= 1 (source-position-line (node-start-pos pathname-node))))
        (ok (= 0 (source-position-column (node-start-pos pathname-node))))
        (ok (= 0 (source-position-offset (node-start-pos pathname-node))))
        (ok (= 1 (source-position-line (node-end-pos pathname-node))))
        (ok (= 8 (source-position-column (node-end-pos pathname-node))))
        (ok (= 8 (source-position-offset (node-end-pos pathname-node)))))))
  
  (testing "Complex number position tracking"
    (let ((tree (parse "#C(1 2)")))
      (ok (typep tree 'root-node))
      (let ((complex-node (find-if (lambda (child) (typep child 'token-node))
                                   (node-children tree))))
        (ok (typep complex-node 'token-node))
        (ok (eq (node-type complex-node) :complex-number))
        (ok (= 1 (source-position-line (node-start-pos complex-node))))
        (ok (= 0 (source-position-column (node-start-pos complex-node))))
        (ok (= 0 (source-position-offset (node-start-pos complex-node))))
        (ok (= 1 (source-position-line (node-end-pos complex-node))))
        (ok (= 7 (source-position-column (node-end-pos complex-node))))
        (ok (= 7 (source-position-offset (node-end-pos complex-node))))))))

(deftest test-regression-lowercase-sharpsign
  "Regression test for lowercase sharpsign macro parsing bug"
  (testing "Real-world ASD file patterns with lowercase pathname literals"
    ;; This test covers the specific issue found in ASD files
    (let ((tree (parse ":pathname #p \"src/rand\"")))
      (ok (typep tree 'root-node))
      (let* ((children (loop for i from 0 below (length (node-children tree))
                            collect (aref (node-children tree) i)))
             (pathname-node (find-if (lambda (child) 
                                     (and (typep child 'token-node)
                                          (eq (node-type child) :pathname)))
                                    children)))
        (ok (typep pathname-node 'token-node))
        (ok (eq (node-type pathname-node) :pathname))
        (ok (string= (node-raw-content pathname-node) "#p \"src/rand\"")))))
  
  (testing "Lowercase sharpsign macros should work in component definitions"
    ;; Pattern from clml.statistics.rand.asd
    (let ((tree (parse "(:module :test :pathname #p\"test/\" :components ((:file \"test\")))")))
      (ok (typep tree 'root-node))
      (let ((list-node (find-if (lambda (child) (typep child 'list-node))
                                (node-children tree))))
        (ok (typep list-node 'list-node))
        (let* ((children (node-children list-node))
               (pathname-node (find-if (lambda (child) 
                                       (and (typep child 'token-node)
                                            (eq (node-type child) :pathname)))
                                      children)))
          (ok (typep pathname-node 'token-node))
          (ok (eq (node-type pathname-node) :pathname)))))))