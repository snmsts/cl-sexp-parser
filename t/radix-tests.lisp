(in-package :cl-sexp-parser.tests)

(deftest test-radix-literals
  "Test parsing of CL standard radix literals"

  (testing "Binary literals"
    (let ((tree (parse "#2r101")))
      (ok (typep tree 'root-node))
      (let ((number-node (first (coerce (node-children tree) 'list))))
        (ok (typep number-node 'token-node))
        (ok (eq :number (node-type number-node)))
        (ok (string= "#2r101" (node-raw-content number-node)))
        (ok (= 5 (node-value number-node))) ; 101 in binary = 5
        (let ((metadata (node-metadata number-node)))
          (ok (= 2 (getf metadata :radix)))
          (ok (string= "101" (getf metadata :original-digits)))))))

  (testing "Octal literals"
    (let ((tree (parse "#8r777")))
      (ok (typep tree 'root-node))
      (let ((number-node (first (coerce (node-children tree) 'list))))
        (ok (typep number-node 'token-node))
        (ok (eq :number (node-type number-node)))
        (ok (string= "#8r777" (node-raw-content number-node)))
        (ok (= 511 (node-value number-node))) ; 777 in octal = 511
        (let ((metadata (node-metadata number-node)))
          (ok (= 8 (getf metadata :radix)))
          (ok (string= "777" (getf metadata :original-digits)))))))

  (testing "Hexadecimal literals"
    (let ((tree (parse "#16rFF")))
      (ok (typep tree 'root-node))
      (let ((number-node (first (coerce (node-children tree) 'list))))
        (ok (typep number-node 'token-node))
        (ok (eq :number (node-type number-node)))
        (ok (string= "#16rFF" (node-raw-content number-node)))
        (ok (= 255 (node-value number-node))) ; FF in hex = 255
        (let ((metadata (node-metadata number-node)))
          (ok (= 16 (getf metadata :radix)))
          (ok (string= "FF" (getf metadata :original-digits)))))))

  (testing "Case insensitive R suffix"
    (let ((tree1 (parse "#2r101"))
          (tree2 (parse "#2R101")))
      (ok (typep tree1 'root-node))
      (ok (typep tree2 'root-node))
      (let ((node1 (first (coerce (node-children tree1) 'list)))
            (node2 (first (coerce (node-children tree2) 'list))))
        (ok (= (node-value node1) (node-value node2)))
        (ok (= 5 (node-value node1))))))

  (testing "Maximum radix (36)"
    (let ((tree (parse "#36rZ")))
      (ok (typep tree 'root-node))
      (let ((number-node (first (coerce (node-children tree) 'list))))
        (ok (typep number-node 'token-node))
        (ok (eq :number (node-type number-node)))
        (ok (= 35 (node-value number-node))) ; Z in base 36 = 35
        (let ((metadata (node-metadata number-node)))
          (ok (= 36 (getf metadata :radix)))
          (ok (string= "Z" (getf metadata :original-digits)))))))

  (testing "Radix literal in list"
    (let ((tree (parse "(+ #2r101 #16rFF)")))
      (ok (typep tree 'root-node))
      (let ((list-node (first (coerce (node-children tree) 'list))))
        (ok (typep list-node 'list-node))
        (let ((children (remove-if (lambda (n) (typep n 'whitespace-node))
                                   (coerce (node-children list-node) 'list))))
          (ok (>= (length children) 3))
          (let ((binary-node (second children))
                (hex-node (third children)))
            (ok (eq :number (node-type binary-node)))
            (ok (eq :number (node-type hex-node)))
            (ok (= 5 (node-value binary-node)))
            (ok (= 255 (node-value hex-node))))))))

  (testing "Error conditions"
    ;; Invalid radix (too small)
    (ok (signals (parse "#1r1") 'parsing-error))

    ;; Invalid radix (too large)
    (ok (signals (parse "#37r1") 'parsing-error))

    ;; No digits after radix
    (ok (signals (parse "#2r") 'parsing-error))

    ;; Invalid digit for radix
    (ok (signals (parse "#2r2") 'parsing-error))
    (ok (signals (parse "#8r8") 'parsing-error))
    (ok (signals (parse "#10rA") 'parsing-error))))
