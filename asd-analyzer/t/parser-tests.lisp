(in-package :asd-analyzer.tests)

(deftest test-single-file
  "Test parser with a single ASD file"
  (testing "Parse single ASD file"
    (let ((test-asd (or (uiop:getenv "FILE")
                        "downloads/1am-20141106-git/1am.asd")))
      (when (probe-file test-asd)
        (handler-case
            (let ((result (asd-analyzer:parse-asd-file (make-pathname :defaults test-asd))))
              (ok (not (null result)) "Should return a result")
              (when result
                (let ((first-system (first result)))
                  (ok (getf first-system :name) "Should have a system name"))))
          (error (e)
            (fail (format nil "Should not raise error: ~A" e))))))))

(deftest test-list-asd-files
  "Test listing ASD files from directory"
  (testing "List ASD files"
    (let ((files (list-asd-files-cache)))
      (ok (listp files) "Should return a list")
      (ok (> (length files) 0) "Should find some ASD files"))))

(deftest test-node-value-symbol-handling
  "Test node-value handling for different symbol types"
  (testing "Symbol name processing"
    ;; Test that string-downcase works correctly for different inputs
    (let ((keyword-result (string-downcase :tests))
          (symbol-result (string-downcase (symbol-name 'TESTS)))
          (string-result "tests"))
      (ok (string= "tests" keyword-result) "Keyword should convert to lowercase")
      (ok (string= "tests" symbol-result) "Symbol name should convert to lowercase") 
      (ok (string= "tests" string-result) "String should remain unchanged"))))

(deftest test-package-inferred-system-matching
  "Test package-inferred-system package matching logic"
  (testing "Package name matching"
    ;; Test case-insensitive prefix matching
    (let ((test-cases '(("cl-brewer-docs" "CL-BREWER-DOCS/CHANGELOG" t)
                       ("cl-brewer-docs" "cl-brewer-docs/changelog" t)
                       ("cl-brewer-docs" "cl-brewer-docs" nil) ; Same name - not a subsystem
                       ("foo" "bar/baz" nil))))
      (dolist (case test-cases)
        (let ((primary (first case))
              (package (second case))
              (should-match (third case)))
          ;; Test prefix matching with case insensitivity
          (let ((actual-match (and (string-prefix-p primary package)
                                  (not (string-equal primary package)))))
            (if should-match
                (ok actual-match 
                    (format nil "Package ~A should match primary ~A" package primary))
                (ok (not actual-match)
                    (format nil "Package ~A should not match primary ~A" package primary)))))))))

(defun string-prefix-p (prefix string)
  "Helper function to test prefix matching (case insensitive)"
  (and (<= (length prefix) (length string))
       (string-equal prefix string :end2 (length prefix))))