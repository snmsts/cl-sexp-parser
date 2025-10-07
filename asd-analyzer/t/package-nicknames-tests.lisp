(in-package :asd-analyzer.tests)

(deftest test-package-nickname-extraction
  "Test extracting nicknames from defpackage forms"
  (testing "Extract nicknames from defpackage"
    (let ((test-form '(defpackage ":lil/core/all" 
                        ((:nicknames ":lil/core" ":lil/all")
                         (:use ":closer-common-lisp")))))
      (ok (equal (asd-analyzer.defsystem.package-inferred-system::extract-package-nicknames test-form)
                 '("lil/core" "lil/all"))
          "Should extract and normalize nicknames"))))

(deftest test-package-belongs-to-primary
  "Test package-belongs-to-primary-p with various patterns"
  (testing "Package prefix matching"
    ;; Test : prefix normalization
    (ok (asd-analyzer.defsystem.package-inferred-system::package-belongs-to-primary-p
         '(defpackage ":lil/core/all" nil) "lil")
        "Should match :lil/core/all to lil primary")
    
    ;; Test #: prefix normalization  
    (ok (asd-analyzer.defsystem.package-inferred-system::package-belongs-to-primary-p
         '(defpackage "#:aws-sdk/session" nil) "aws-sdk")
        "Should match #:aws-sdk/session to aws-sdk primary")
    
    ;; Test main package (should NOT be subsystem)
    (ok (not (asd-analyzer.defsystem.package-inferred-system::package-belongs-to-primary-p
              '(defpackage "#:aws-sdk" nil) "aws-sdk"))
        "Main package should not be considered a subsystem")
    
    ;; Test unrelated package
    (ok (not (asd-analyzer.defsystem.package-inferred-system::package-belongs-to-primary-p
              '(defpackage "unrelated/package" nil) "lil"))
        "Unrelated package should not belong to primary")))

(deftest test-package-nickname-based-detection
  "Test package detection via nicknames"
  (testing "Nickname-based subsystem detection"
    (let ((test-form '(defpackage "#:aws-sdk" 
                        ((:nicknames "#:aws-sdk/main" "#:aws")))))
      ;; Main package with nicknames should still belong to primary
      (ok (asd-analyzer.defsystem.package-inferred-system::package-belongs-to-primary-p
           test-form "aws-sdk")
          "Package with subsystem nicknames should belong to primary")
      
      ;; Extract nicknames properly
      (ok (equal (asd-analyzer.defsystem.package-inferred-system::extract-package-nicknames test-form)
                 '("aws-sdk/main" "aws"))
          "Should extract and normalize nicknames with #: prefix"))))

(deftest test-prefix-normalization
  "Test various prefix normalization cases"
  (testing "Prefix normalization patterns"
    ;; Test : prefix
    (ok (asd-analyzer.defsystem.package-inferred-system::package-belongs-to-primary-p
         '(defpackage ":foo/bar" nil) "foo")
        "Should handle : prefix")
    
    ;; Test #: prefix
    (ok (asd-analyzer.defsystem.package-inferred-system::package-belongs-to-primary-p
         '(defpackage "#:foo/bar" nil) "foo") 
        "Should handle #: prefix")
    
    ;; Test no prefix
    (ok (asd-analyzer.defsystem.package-inferred-system::package-belongs-to-primary-p
         '(defpackage "foo/bar" nil) "foo")
        "Should handle no prefix")
    
    ;; Test exact match (should not be subsystem)
    (ok (not (asd-analyzer.defsystem.package-inferred-system::package-belongs-to-primary-p
              '(defpackage "foo" nil) "foo"))
        "Exact match should not be considered subsystem")))