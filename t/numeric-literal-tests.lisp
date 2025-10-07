(in-package :cl-sexp-parser.tests)

(deftest test-numeric-literals
  "Test parsing of CL standard numeric literals"

  (testing "Hexadecimal literals #x"
    (let ((tree (parse "#xFF")))
      (ok (typep tree 'root-node))
      (let ((number-node (first (coerce (node-children tree) 'list))))
        (ok (typep number-node 'token-node))
        (ok (eq :number (node-type number-node)))
        (ok (string= "#xFF" (node-raw-content number-node)))
        (ok (= 255 (node-value number-node))) ; xFF = 255
        (let ((metadata (node-metadata number-node)))
          (ok (= 16 (getf metadata :radix)))
          (ok (string= "FF" (getf metadata :original-digits)))))))

  (testing "Hexadecimal case insensitive"
    (let ((tree1 (parse "#xABC"))
          (tree2 (parse "#XABC"))
          (tree3 (parse "#xabc")))
      (ok (typep tree1 'root-node))
      (ok (typep tree2 'root-node))
      (ok (typep tree3 'root-node))
      (let ((node1 (first (coerce (node-children tree1) 'list)))
            (node2 (first (coerce (node-children tree2) 'list)))
            (node3 (first (coerce (node-children tree3) 'list))))
        (ok (= (node-value node1) (node-value node2)))
        (ok (= (node-value node1) (node-value node3)))
        (ok (= 2748 (node-value node1)))))) ; ABC in hex = 2748

  (testing "Binary literals #b"
    (let ((tree (parse "#b1010")))
      (ok (typep tree 'root-node))
      (let ((number-node (first (coerce (node-children tree) 'list))))
        (ok (typep number-node 'token-node))
        (ok (eq :number (node-type number-node)))
        (ok (string= "#b1010" (node-raw-content number-node)))
        (ok (= 10 (node-value number-node))) ; 1010 in binary = 10
        (let ((metadata (node-metadata number-node)))
          (ok (= 2 (getf metadata :radix)))
          (ok (string= "1010" (getf metadata :original-digits)))))))

  (testing "Binary case insensitive"
    (let ((tree1 (parse "#b101"))
          (tree2 (parse "#B101")))
      (ok (typep tree1 'root-node))
      (ok (typep tree2 'root-node))
      (let ((node1 (first (coerce (node-children tree1) 'list)))
            (node2 (first (coerce (node-children tree2) 'list))))
        (ok (= (node-value node1) (node-value node2)))
        (ok (= 5 (node-value node1)))))) ; 101 in binary = 5

  (testing "Octal literals #o"
    (let ((tree (parse "#o777")))
      (ok (typep tree 'root-node))
      (let ((number-node (first (coerce (node-children tree) 'list))))
        (ok (typep number-node 'token-node))
        (ok (eq :number (node-type number-node)))
        (ok (string= "#o777" (node-raw-content number-node)))
        (ok (= 511 (node-value number-node))) ; 777 in octal = 511
        (let ((metadata (node-metadata number-node)))
          (ok (= 8 (getf metadata :radix)))
          (ok (string= "777" (getf metadata :original-digits)))))))

  (testing "Octal case insensitive"
    (let ((tree1 (parse "#o123"))
          (tree2 (parse "#O123")))
      (ok (typep tree1 'root-node))
      (ok (typep tree2 'root-node))
      (let ((node1 (first (coerce (node-children tree1) 'list)))
            (node2 (first (coerce (node-children tree2) 'list))))
        (ok (= (node-value node1) (node-value node2)))
        (ok (= 83 (node-value node1)))))) ; 123 in octal = 83

  (testing "Numeric literals in list"
    (let ((tree (parse "(+ #xFF #b1010 #o777)")))
      (ok (typep tree 'root-node))
      (let ((list-node (first (coerce (node-children tree) 'list))))
        (ok (typep list-node 'list-node))
        (let ((children (remove-if (lambda (n) (typep n 'whitespace-node))
                                   (coerce (node-children list-node) 'list))))
          (ok (>= (length children) 4))
          (let ((hex-node (second children))
                (bin-node (third children))
                (oct-node (fourth children)))
            (ok (eq :number (node-type hex-node)))
            (ok (eq :number (node-type bin-node)))
            (ok (eq :number (node-type oct-node)))
            (ok (= 255 (node-value hex-node)))
            (ok (= 10 (node-value bin-node)))
            (ok (= 511 (node-value oct-node))))))))

  (testing "Zero values"
    (let ((hex-tree (parse "#x0"))
          (bin-tree (parse "#b0"))
          (oct-tree (parse "#o0")))
      (ok (typep hex-tree 'root-node))
      (ok (typep bin-tree 'root-node))
      (ok (typep oct-tree 'root-node))
      (let ((hex-node (first (coerce (node-children hex-tree) 'list)))
            (bin-node (first (coerce (node-children bin-tree) 'list)))
            (oct-node (first (coerce (node-children oct-tree) 'list))))
        (ok (= 0 (node-value hex-node)))
        (ok (= 0 (node-value bin-node)))
        (ok (= 0 (node-value oct-node))))))

  (testing "Error conditions"
    ;; No digits after radix indicator
    (ok (signals (parse "#x") 'parsing-error))
    (ok (signals (parse "#b") 'parsing-error))
    (ok (signals (parse "#o") 'parsing-error))

    ;; Invalid digits for radix
    (ok (signals (parse "#b2") 'parsing-error)) ; 2 is not binary
    (ok (signals (parse "#o8") 'parsing-error)) ; 8 is not octal
    (ok (signals (parse "#xG") 'parsing-error))) ; G is not hex

  (testing "Signed numbers"
    ;; Negative numbers
    (let ((hex-tree (parse "#x-A"))
          (bin-tree (parse "#b-101"))
          (oct-tree (parse "#o-7")))
      (ok (typep hex-tree 'root-node))
      (ok (typep bin-tree 'root-node))
      (ok (typep oct-tree 'root-node))
      (let ((hex-node (first (coerce (node-children hex-tree) 'list)))
            (bin-node (first (coerce (node-children bin-tree) 'list)))
            (oct-node (first (coerce (node-children oct-tree) 'list))))
        (ok (= -10 (node-value hex-node))) ; -A in hex = -10
        (ok (= -5 (node-value bin-node)))  ; -101 in binary = -5
        (ok (= -7 (node-value oct-node))))) ; -7 in octal = -7

    ;; Positive numbers with explicit +
    (let ((hex-tree (parse "#x+A"))
          (bin-tree (parse "#b+101"))
          (oct-tree (parse "#o+7")))
      (ok (typep hex-tree 'root-node))
      (ok (typep bin-tree 'root-node))
      (ok (typep oct-tree 'root-node))
      (let ((hex-node (first (coerce (node-children hex-tree) 'list)))
            (bin-node (first (coerce (node-children bin-tree) 'list)))
            (oct-node (first (coerce (node-children oct-tree) 'list))))
        (ok (= 10 (node-value hex-node))) ; +A in hex = 10
        (ok (= 5 (node-value bin-node)))  ; +101 in binary = 5
        (ok (= 7 (node-value oct-node)))))) ; +7 in octal = 7

  (testing "Large numbers"
    (let ((tree (parse "#xFFFFF"))) ; Large hex number
      (ok (typep tree 'root-node))
      (let ((number-node (first (coerce (node-children tree) 'list))))
        (ok (= 1048575 (node-value number-node))))))) ; FFFFF in hex = 1048575

