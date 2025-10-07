(in-package :cl-sexp-parser.tests)

(deftest test-parser-loads
  "Test that parser loads without errors"
  (ok (find-package :cl-sexp-parser)))

(deftest test-classes-exist
  "Test that required classes are defined"
  (ok (find-class 'token-node))
  (ok (find-class 'comment-node))
  (ok (find-class 'whitespace-node))
  (ok (find-class 'list-node))
  (ok (find-class 'root-node))
  (ok (find-class 'content-node))
  (ok (find-class 'source-position)))

(deftest test-constructor-functions
  "Test constructor functions"
  (let ((pos (cl-sexp-parser::make-source-position 1 0 0)))
    (ok (typep pos 'source-position))
    (ok (= 1 (source-position-line pos)))
    (ok (= 0 (source-position-column pos)))
    (ok (= 0 (source-position-offset pos))))

  (let* ((start-pos (cl-sexp-parser::make-source-position 1 0 0))
         (end-pos (cl-sexp-parser::make-source-position 1 5 5))
         (token-node (cl-sexp-parser::make-token-node :symbol "hello" "hello" start-pos end-pos)))
    (ok (typep token-node 'token-node))
    (ok (eq :symbol (node-type token-node)))
    (ok (string= "hello" (node-raw-content token-node)))
    (ok (string-equal "hello" (node-value token-node))))

  (let* ((start-pos (cl-sexp-parser::make-source-position 1 0 0))
         (end-pos (cl-sexp-parser::make-source-position 1 10 10))
         (whitespace-node (cl-sexp-parser::make-whitespace-node "   " start-pos end-pos)))
    (ok (typep whitespace-node 'whitespace-node))
    (ok (string= "   " (node-raw-content whitespace-node)))))

(deftest test-unified-content-api
  "Test that all content nodes support node-raw-content"
  (let* ((start-pos (cl-sexp-parser::make-source-position 1 0 0))
         (end-pos (cl-sexp-parser::make-source-position 1 10 10))
         (token-node (cl-sexp-parser::make-token-node :symbol "hello" "hello" start-pos end-pos))
         (comment-node (cl-sexp-parser::make-comment-node "; comment" :line-comment start-pos end-pos))
         (whitespace-node (cl-sexp-parser::make-whitespace-node "   " start-pos end-pos)))
    ;; Test that all content nodes inherit from content-node
    (ok (typep token-node 'content-node))
    (ok (typep comment-node 'content-node))
    (ok (typep whitespace-node 'content-node))

    ;; Test that node-raw-content works on all content nodes
    (ok (string= "hello" (node-raw-content token-node)))
    (ok (string= "; comment" (node-raw-content comment-node)))
    (ok (string= "   " (node-raw-content whitespace-node)))

    ))

(deftest test-parse-basic
  "Test basic parse functionality"
  (let ((tree (parse "hello world")))
    (ok (typep tree 'root-node))
    (ok (> (length (node-children tree)) 0))
    ;; Should contain token nodes
    (ok (some (lambda (child) (typep child 'token-node))
              (node-children tree)))))

(deftest test-symbol-parsing
  "Test symbol parsing with various cases"
  (let ((test-cases '(("hello" :symbol)
                      ("world123" :symbol)
                      ("+" :symbol)
                      ("-" :symbol)
                      ("*" :symbol)
                      ("/" :symbol)
                      ("*print-base*" :symbol)
                      ("foo-bar" :symbol)
                      ("CamelCase" :symbol))))
    (dolist (test-case test-cases)
      (destructuring-bind (input expected-type) test-case
        (testing (format nil "Symbol parsing test for: ~S" input)
          (let* ((state (cl-sexp-parser:make-initial-parser-state input))
                 (result (cl-sexp-parser:parse-next-token state)))
            (ok result (format nil "Should parse ~S successfully" input))
            (ok (eq expected-type (node-type result))
                (format nil "Type should be ~A for ~S, got ~A"
                        expected-type input (node-type result)))
            (ok (string= input (node-raw-content result))
                (format nil "Raw content should match for ~S" input))))))))

(deftest test-package-notation-symbols
  "Test symbols with package notation"
  (let ((test-cases '(("cl:car" :symbol)
                      ("cl-user::foo" :symbol)
                      (":keyword" :keyword)
                      ("::uninterned" :symbol))))
    (dolist (test-case test-cases)
      (destructuring-bind (input expected-type) test-case
        (testing (format nil "Package notation test for: ~S" input)
          (let* ((state (cl-sexp-parser:make-initial-parser-state input))
                 (result (cl-sexp-parser:parse-next-token state)))
            (ok result (format nil "Should parse ~S successfully" input))
            (ok (eq expected-type (node-type result))
                (format nil "Type should be ~A for ~S, got ~A"
                        expected-type input (node-type result)))
            (ok (string= input (node-raw-content result))
                (format nil "Raw content should match for ~S" input))))))))

(deftest test-escaped-symbols
  "Test symbols with escape characters"
  (let ((test-cases '(("|hello world|" :symbol)
                      ("|CaseSensitive|" :symbol)
                      ("|();|" :symbol)
                      ("\\(" :symbol)
                      ("\\;" :symbol)
                      ("hello\\\\world" :symbol))))
    (dolist (test-case test-cases)
      (destructuring-bind (input expected-type) test-case
        (testing (format nil "Escaped symbol test for: ~S" input)
          (let* ((state (cl-sexp-parser:make-initial-parser-state input))
                 (result (cl-sexp-parser:parse-next-token state)))
            (ok result (format nil "Should parse ~S successfully" input))
            (ok (eq expected-type (node-type result))
                (format nil "Type should be ~A for ~S, got ~A"
                        expected-type input (node-type result)))
            (ok (string= input (node-raw-content result))
                (format nil "Raw content should match for ~S" input))))))))

(deftest test-uninterned-symbols
  "Test uninterned symbols (#: notation)"
  (let ((test-cases '(("#:uninterned" :uninterned-symbol)
                      ("#:test" :uninterned-symbol)
                      ("#:hello-world" :uninterned-symbol))))
    (dolist (test-case test-cases)
      (destructuring-bind (input expected-type) test-case
        (testing (format nil "Uninterned symbol test for: ~S" input)
          (let* ((state (cl-sexp-parser:make-initial-parser-state input))
                 (result (cl-sexp-parser:parse-next-token state)))
            (ok result (format nil "Should parse ~S successfully" input))
            (ok (eq expected-type (node-type result))
                (format nil "Type should be ~A for ~S, got ~A"
                        expected-type input (node-type result)))
            (ok (string= input (node-raw-content result))
                (format nil "Raw content should match for ~S" input))
            ;; Test that node-value returns an uninterned symbol
            (when (eq expected-type :uninterned-symbol)
              (let ((symbol-value (node-value result)))
                (ok (symbolp symbol-value)
                    (format nil "Value should be a symbol for ~S" input))
                (ok (not (symbol-package symbol-value))
                    (format nil "Symbol should be uninterned for ~S" input))))))))))
