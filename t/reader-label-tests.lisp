(in-package :cl-sexp-parser.tests)

(deftest test-reader-label-definition
  "Test reader label definition #n="
  (testing "Simple reader label definition"
    (let ((tree (parse "#1=(a b c)")))
      (ok (typep tree 'root-node))
      (ok (> (length (node-children tree)) 0))
      ;; Find the reader label definition node
      (let ((label-def-node (find-if (lambda (child) 
                                        (and (typep child 'token-node)
                                             (eq (node-type child) :reader-label-def)))
                                      (node-children tree))))
        (ok (typep label-def-node 'token-node))
        (ok (eq :reader-label-def (node-type label-def-node)))
        (ok (string= "#1=(a b c)" (node-raw-content label-def-node)))
        ;; Check metadata
        (let ((metadata (node-metadata label-def-node)))
          (ok (member :label metadata))
          (ok (string= "1" (getf metadata :label)))))))

  (testing "Multiple digit reader label"
    (let ((tree (parse "#123=(test)")))
      (ok (typep tree 'root-node))
      (let ((label-def-node (find-if (lambda (child) 
                                        (and (typep child 'token-node)
                                             (eq (node-type child) :reader-label-def)))
                                      (node-children tree))))
        (ok (typep label-def-node 'token-node))
        (ok (string= "#123=(test)" (node-raw-content label-def-node)))
        (let ((metadata (node-metadata label-def-node)))
          (ok (string= "123" (getf metadata :label)))))))

  (testing "Reader label with whitespace"
    (let ((tree (parse "#1= (a b c)")))
      (ok (typep tree 'root-node))
      (let ((label-def-node (find-if (lambda (child) 
                                        (and (typep child 'token-node)
                                             (eq (node-type child) :reader-label-def)))
                                      (node-children tree))))
        (ok (typep label-def-node 'token-node))
        (ok (string= "#1= (a b c)" (node-raw-content label-def-node)))))))

(deftest test-reader-label-reference
  "Test reader label reference #n#"
  (testing "Simple reader label reference"
    (let ((tree (parse "#1#")))
      (ok (typep tree 'root-node))
      (ok (> (length (node-children tree)) 0))
      ;; Find the reader label reference node
      (let ((label-ref-node (find-if (lambda (child) 
                                        (and (typep child 'token-node)
                                             (eq (node-type child) :reader-label-ref)))
                                      (node-children tree))))
        (ok (typep label-ref-node 'token-node))
        (ok (eq :reader-label-ref (node-type label-ref-node)))
        (ok (string= "#1#" (node-raw-content label-ref-node)))
        ;; Check metadata
        (let ((metadata (node-metadata label-ref-node)))
          (ok (member :label metadata))
          (ok (string= "1" (getf metadata :label)))))))

  (testing "Multiple digit reader label reference"
    (let ((tree (parse "#456#")))
      (ok (typep tree 'root-node))
      (let ((label-ref-node (find-if (lambda (child) 
                                        (and (typep child 'token-node)
                                             (eq (node-type child) :reader-label-ref)))
                                      (node-children tree))))
        (ok (typep label-ref-node 'token-node))
        (ok (string= "#456#" (node-raw-content label-ref-node)))
        (let ((metadata (node-metadata label-ref-node)))
          (ok (string= "456" (getf metadata :label))))))))

(deftest test-reader-label-definition-and-reference
  "Test reader label definition and reference together"
  (testing "Definition followed by reference"
    (let ((tree (parse "#1=(a b) #1#")))
      (ok (typep tree 'root-node))
      (ok (>= (length (node-children tree)) 2))
      ;; Find both definition and reference nodes
      (let ((label-def-node (find-if (lambda (child) 
                                        (and (typep child 'token-node)
                                             (eq (node-type child) :reader-label-def)))
                                      (node-children tree)))
            (label-ref-node (find-if (lambda (child) 
                                        (and (typep child 'token-node)
                                             (eq (node-type child) :reader-label-ref)))
                                      (node-children tree))))
        (ok (typep label-def-node 'token-node))
        (ok (typep label-ref-node 'token-node))
        (ok (string= "#1=(a b)" (node-raw-content label-def-node)))
        (ok (string= "#1#" (node-raw-content label-ref-node)))
        ;; Both should have same label
        (let ((def-metadata (node-metadata label-def-node))
              (ref-metadata (node-metadata label-ref-node)))
          (ok (string= (getf def-metadata :label) (getf ref-metadata :label)))))))

  (testing "Complex nested reader labels"
    ;; Test pattern like in cl-dbi.asd: #1=(...) ... #1#
    (let ((tree (parse "#1=(:or :sbcl :ccl) (:feature #1#)")))
      (ok (typep tree 'root-node))
      (labels ((find-reader-label-nodes (node type-to-find)
                 "Recursively find reader label nodes of given type"
                 (cond 
                   ((and (typep node 'token-node)
                         (eq (node-type node) type-to-find))
                    (list node))
                   ((and (typep node 'nesting-node)
                         (not (typep node 'token-node))) ; Don't recurse into token-nodes
                    (loop for child across (node-children node)
                          append (find-reader-label-nodes child type-to-find)))
                   (t nil))))
        (let ((label-def-nodes (find-reader-label-nodes tree :reader-label-def))
              (label-ref-nodes (find-reader-label-nodes tree :reader-label-ref)))
          (ok (typep (first label-def-nodes) 'token-node))
          (ok (typep (first label-ref-nodes) 'token-node))))))

  (testing "Multiple different reader labels"
    (let ((tree (parse "#1=(first) #2=(second) #1# #2#")))
      (ok (typep tree 'root-node))
      ;; Should have 4 reader label nodes
      (let ((reader-nodes (remove-if-not (lambda (child)
                                            (and (typep child 'token-node)
                                                 (member (node-type child) 
                                                         '(:reader-label-def :reader-label-ref))))
                                          (node-children tree))))
        (ok (>= (length reader-nodes) 4))))))

(deftest test-reader-label-error-conditions
  "Test reader label error conditions"
  (testing "EOF after reader label definition"
    (ok (signals (parse "#1=") 'parsing-error)))

  (testing "Invalid reader label sequence"
    ;; #1x should be invalid (neither = nor #)
    (ok (signals (parse "#1x") 'parsing-error)))

  (testing "Reader label with no digits"
    ;; #= should be invalid 
    (ok (signals (parse "#=") 'parsing-error)))

  (testing "Zero as reader label"
    ;; #0= and #0# should be valid
    (ok (not (signals (parse "#0=(test)") 'parsing-error)))
    (ok (not (signals (parse "#0#") 'parsing-error)))))

(deftest test-reader-label-real-world-cases
  "Test reader label cases found in real ASD files"
  (testing "cl-dbi.asd style pattern"
    ;; Simplified version of the pattern in cl-dbi.asd
    (let ((tree (parse "(:feature #1=(:or :sbcl :ccl) \"test\") (:if-feature #1#)")))
      (ok (typep tree 'root-node))
      ;; Should parse without error
      (ok (> (length (node-children tree)) 0))))

  (testing "structure-ext.asd style pattern"
    ;; Pattern with #0=
    (let ((tree (parse "#0=(\"pkg1\" \"pkg2\" \"pkg3\")")))
      (ok (typep tree 'root-node))
      (let ((label-def-node (find-if (lambda (child) 
                                        (and (typep child 'token-node)
                                             (eq (node-type child) :reader-label-def)))
                                      (node-children tree))))
        (ok (typep label-def-node 'token-node))
        (let ((metadata (node-metadata label-def-node)))
          (ok (string= "0" (getf metadata :label)))))))

  (testing "Nested reader labels in lists"
    (let ((tree (parse "(list #1=(inner list) (outer #1#))")))
      (ok (typep tree 'root-node))
      ;; Should parse the entire expression without error
      (ok (> (length (node-children tree)) 0)))))

(deftest test-reader-label-position-tracking
  "Test position tracking with reader labels"
  (testing "Reader label definition position"
    (let ((tree (parse "#1=(test)")))
      (ok (typep tree 'root-node))
      (let ((label-def-node (find-if (lambda (child) 
                                        (and (typep child 'token-node)
                                             (eq (node-type child) :reader-label-def)))
                                      (node-children tree))))
        (ok (typep label-def-node 'token-node))
        (ok (= 1 (source-position-line (node-start-pos label-def-node))))
        (ok (= 0 (source-position-column (node-start-pos label-def-node))))
        (ok (= 0 (source-position-offset (node-start-pos label-def-node))))
        ;; End position should be after the entire expression
        (ok (= 1 (source-position-line (node-end-pos label-def-node))))
        (ok (> (source-position-column (node-end-pos label-def-node)) 0)))))

  (testing "Reader label reference position"
    (let ((tree (parse "  #2#")))
      (ok (typep tree 'root-node))
      (let ((label-ref-node (find-if (lambda (child) 
                                        (and (typep child 'token-node)
                                             (eq (node-type child) :reader-label-ref)))
                                      (node-children tree))))
        (ok (typep label-ref-node 'token-node))
        (ok (= 1 (source-position-line (node-start-pos label-ref-node))))
        (ok (= 2 (source-position-column (node-start-pos label-ref-node))))
        (ok (= 2 (source-position-offset (node-start-pos label-ref-node))))))))