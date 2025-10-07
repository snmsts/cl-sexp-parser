(in-package :cl-sexp-parser.tests)

(deftest test-bit-vector-literals
  "Test parsing of CL standard bit vector literals"

  (testing "Simple bit vectors"
    (let ((tree (parse "#*")))
      (ok (typep tree 'root-node))
      (let ((bit-node (first (coerce (node-children tree) 'list))))
        (ok (typep bit-node 'token-node))
        (ok (eq :bit-vector (node-type bit-node)))
        (ok (string= "#*" (node-raw-content bit-node)))
        (ok (equalp #* (node-value bit-node)))
        (let ((metadata (node-metadata bit-node)))
          (ok (= 0 (getf metadata :length)))))))

  (testing "Bit vector with bits"
    (let ((tree (parse "#*101")))
      (ok (typep tree 'root-node))
      (let ((bit-node (first (coerce (node-children tree) 'list))))
        (ok (typep bit-node 'token-node))
        (ok (eq :bit-vector (node-type bit-node)))
        (ok (string= "#*101" (node-raw-content bit-node)))
        (ok (equalp #*101 (node-value bit-node)))
        (let ((metadata (node-metadata bit-node)))
          (ok (= 3 (getf metadata :length)))))))

  (testing "Long bit vector"
    (let ((tree (parse "#*11010110")))
      (ok (typep tree 'root-node))
      (let ((bit-node (first (coerce (node-children tree) 'list))))
        (ok (typep bit-node 'token-node))
        (ok (eq :bit-vector (node-type bit-node)))
        (ok (string= "#*11010110" (node-raw-content bit-node)))
        (ok (equalp #*11010110 (node-value bit-node)))
        (let ((metadata (node-metadata bit-node)))
          (ok (= 8 (getf metadata :length)))))))

  (testing "Dimensional bit vectors"
    (let ((tree (parse "#1*1")))
      (ok (typep tree 'root-node))
      (let ((bit-node (first (coerce (node-children tree) 'list))))
        (ok (typep bit-node 'token-node))
        (ok (eq :bit-vector (node-type bit-node)))
        (ok (string= "#1*1" (node-raw-content bit-node)))
        (ok (equalp #1*1 (node-value bit-node)))
        (let ((metadata (node-metadata bit-node)))
          (ok (string= "1" (getf metadata :dimensions)))
          (ok (= 1 (getf metadata :length)))))))

  (testing "Multi-dimensional bit vectors"
    (let ((tree (parse "#8*10110011")))
      (ok (typep tree 'root-node))
      (let ((bit-node (first (coerce (node-children tree) 'list))))
        (ok (typep bit-node 'token-node))
        (ok (eq :bit-vector (node-type bit-node)))
        (ok (string= "#8*10110011" (node-raw-content bit-node)))
        (ok (equalp #8*10110011 (node-value bit-node)))
        (let ((metadata (node-metadata bit-node)))
          (ok (string= "8" (getf metadata :dimensions)))
          (ok (= 8 (getf metadata :length)))))))

  (testing "Bit vector in list"
    (let ((tree (parse "(vector #*101 #1*0)")))
      (ok (typep tree 'root-node))
      (let ((list-node (first (coerce (node-children tree) 'list))))
        (ok (typep list-node 'list-node))
        (let ((children (remove-if (lambda (n) (typep n 'whitespace-node))
                                   (coerce (node-children list-node) 'list))))
          (ok (>= (length children) 3))
          (let ((bit1-node (second children))
                (bit2-node (third children)))
            (ok (eq :bit-vector (node-type bit1-node)))
            (ok (eq :bit-vector (node-type bit2-node)))
            (ok (equalp #*101 (node-value bit1-node)))
            (ok (equalp #1*0 (node-value bit2-node))))))))

  (testing "Edge cases"
    ;; Empty dimensional bit vector
    (let ((tree (parse "#0*")))
      (ok (typep tree 'root-node))
      (let ((bit-node (first (coerce (node-children tree) 'list))))
        (ok (typep bit-node 'token-node))
        (ok (eq :bit-vector (node-type bit-node)))
        (ok (string= "#0*" (node-raw-content bit-node)))
        (ok (equalp #0* (node-value bit-node)))
        (let ((metadata (node-metadata bit-node)))
          (ok (string= "0" (getf metadata :dimensions)))
          (ok (= 0 (getf metadata :length))))))

    ;; Bit vector followed by other tokens
    (let ((tree (parse "#*101 foo")))
      (ok (typep tree 'root-node))
      (let ((children (remove-if (lambda (n) (typep n 'whitespace-node))
                                 (coerce (node-children tree) 'list))))
        (ok (= 2 (length children)))
        (let ((bit-node (first children))
              (symbol-node (second children)))
          (ok (eq :bit-vector (node-type bit-node)))
          (ok (eq :symbol (node-type symbol-node)))
          (ok (equalp #*101 (node-value bit-node))))))))
