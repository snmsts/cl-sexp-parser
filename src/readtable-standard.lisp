(defpackage :cl-sexp-parser.readtables.standard
  (:use :cl :cl-sexp-parser)
  (:export #:standard-readtable))

(in-package :cl-sexp-parser.readtables.standard)

;;;; Standard readtable implementation using generic functions

;; Variable-based switching mechanism for cut-back support
(defvar *parse-next-token* 'parse-next-token
  "Function to call for recursive parsing within readtable system")

(defclass standard-readtable (readtable-base)
  ()
  (:documentation "Standard Common Lisp readtable implementation"))

;;;; Standard macro character methods

;; Opening parenthesis
(defmethod read-macro-character ((rt standard-readtable) (char (eql #\()) state)
  (read-list state))


;; Single quote
(defmethod read-macro-character ((rt standard-readtable) (char (eql #\')) state)
  (let* ((stream (parser-state-stream state))
         (quote-char (peek-char-safe stream))
         (start-pos (current-position state))
         (start-offset (parser-state-offset state))
         (quote-type :quote))
    ;; Consume quote character
    (read-char-safe stream)
    (advance-position state quote-char)
    ;; Read the quoted expression
    (let ((whitespace (collect-whitespace state))
          (quoted-expr (funcall *parse-next-token* state)))
      (when (null quoted-expr)
        (error 'parsing-error
               :message (format nil "EOF after quote character~@[ (readtable: ~A)~]"
                                (parser-state-current-readtable state))
               :position start-pos))
      ;; Create quote token
      (let* ((end-pos (current-position state))
             (end-offset (parser-state-offset state))
             (content (extract-content (parser-state-input-string state)
                                       start-offset end-offset)))
        (make-token-node quote-type content nil start-pos end-pos
                         :children (if whitespace
                                       (list whitespace quoted-expr)
                                       (list quoted-expr)))))))

;; Semicolon - line comment
(defmethod read-macro-character ((rt standard-readtable) (char (eql #\;)) state)
  (let ((stream (parser-state-stream state))
        (start-pos (current-position state))
        (start-offset (parser-state-offset state)))
    ;; Read until newline or EOF
    (loop for char = (read-char-safe stream)
          while char
          do (advance-position state char)
          until (char= char #\Newline))
    ;; Create comment non-token
    (let ((end-pos (current-position state))
          (content (extract-content (parser-state-input-string state)
                                   start-offset
                                   (parser-state-offset state))))
      (make-comment-node content :line-comment start-pos end-pos))))

;; Double quote - string literal
(defmethod read-macro-character ((rt standard-readtable) (char (eql #\")) state)
  (let ((stream (parser-state-stream state))
        (start-pos (current-position state))
        (start-offset (parser-state-offset state)))
    ;; Read opening quote
    (read-char-safe stream)
    (advance-position state #\")
    ;; Read until closing quote
    (loop for char = (read-char-safe stream)
          do (cond
               ((null char)
                (error 'parsing-error
                       :message (format nil "Unterminated string literal~@[ (readtable: ~A)~]"
                                        (parser-state-current-readtable state))
                       :position start-pos))
               ((char= char #\\)
                ;; Escape sequence
                (advance-position state char)
                (let ((escaped (read-char-safe stream)))
                  (when escaped
                    (advance-position state escaped))))
               ((char= char #\")
                ;; End of string
                (advance-position state char)
                (return))
               (t
                (advance-position state char))))
    ;; Create string token
    (let* ((end-pos (current-position state))
           (content (extract-content (parser-state-input-string state)
                                    start-offset
                                    (parser-state-offset state)))
           (value (handler-case
                      (read-from-string content)
                    (error () content))))
      (make-token-node :string content value start-pos end-pos))))

;; Backquote
(defmethod read-macro-character ((rt standard-readtable) (char (eql #\`)) state)
  (let* ((stream (parser-state-stream state))
         (quote-char (peek-char-safe stream))
         (start-pos (current-position state))
         (start-offset (parser-state-offset state))
         (quote-type :backquote))
    ;; Consume quote character
    (read-char-safe stream)
    (advance-position state quote-char)
    ;; Read the quoted expression
    (let ((whitespace (collect-whitespace state))
          (quoted-expr (funcall *parse-next-token* state)))
      (when (null quoted-expr)
        (error 'parsing-error
               :message (format nil "EOF after quote character~@[ (readtable: ~A)~]"
                                (parser-state-current-readtable state))
               :position start-pos))
      ;; Create quote token
      (let* ((end-pos (current-position state))
             (end-offset (parser-state-offset state))
             (content (extract-content (parser-state-input-string state)
                                       start-offset end-offset)))
        (make-token-node quote-type content nil start-pos end-pos
                         :children (if whitespace
                                       (list whitespace quoted-expr)
                                       (list quoted-expr)))))))

;; Comma
(defmethod read-macro-character ((rt standard-readtable) (char (eql #\,)) state)
  (let* ((stream (parser-state-stream state))
         (quote-char (peek-char-safe stream))
         (start-pos (current-position state))
         (start-offset (parser-state-offset state))
         (quote-type :unquote))
    ;; Consume quote character
    (read-char-safe stream)
    (advance-position state quote-char)
    ;; Check for ,@ (unquote-splicing)
    (when (char= quote-char #\,)
      (let ((next-char (peek-char-safe stream)))
        (when (and next-char (char= next-char #\@))
          (read-char-safe stream)
          (advance-position state #\@)
          (setf quote-type :unquote-splicing))))
    ;; Read the quoted expression
    (let ((whitespace (collect-whitespace state))
          (quoted-expr (funcall *parse-next-token* state)))
      (when (null quoted-expr)
        (error 'parsing-error
               :message (format nil "EOF after quote character~@[ (readtable: ~A)~]"
                                (parser-state-current-readtable state))
               :position start-pos))
      ;; Create quote token
      (let* ((end-pos (current-position state))
             (end-offset (parser-state-offset state))
             (content (extract-content (parser-state-input-string state)
                                       start-offset end-offset)))
        (make-token-node quote-type content nil start-pos end-pos
                         :children (if whitespace
                                       (list whitespace quoted-expr)
                                       (list quoted-expr)))))))

;; Sharpsign dispatch macro
(defmethod read-macro-character ((rt standard-readtable) (char (eql #\#)) state)
  (read-char-safe (parser-state-stream state)) ; consume #
  (advance-position state #\#)
  (let* ((stream (parser-state-stream state))
         (digits "")
         (next-char (peek-char-safe stream)))
    ;; Collect any digits
    (loop while (and (peek-char-safe stream)
                     (digit-char-p (peek-char-safe stream)))
          do (let ((digit-char (read-char-safe stream)))
               (advance-position state digit-char)
               (setf digits (concatenate 'string digits (string digit-char))))
          finally (setf next-char (peek-char-safe stream)))
    ;; Dispatch to appropriate handler
    (if next-char
        (read-dispatch-macro rt #\# digits next-char state)
        ;; EOF after # - treat as regular symbol (match old parser behavior)
        (progn
          (unread-char #\# stream)
          ;; Reset parser state to before consuming #
          (setf (parser-state-offset state) (- (parser-state-offset state) 1))
          (setf (parser-state-column state) (- (source-position-column (current-position state)) 1))
          ;; Delegate to symbol parsing
          (read-symbol-or-number state)))))

;; Default for constituents (symbols, numbers)
(defmethod read-macro-character ((rt standard-readtable) char state)
  "Default method for constituent characters"
  (cond
    ((or (symbol-char-p char)
         (single-escape-char-p char)
         (multiple-escape-char-p char)
         (non-terminating-macro-char-p char))
     ;; This calls read-symbol-or-number which should not call parse-next-token
     (read-symbol-or-number state))
    (t
     ;; Consume the character and skip it
     (read-char-safe (parser-state-stream state))
     (advance-position state char)
     nil)))

;;;; Dispatch macro character methods

;; #( - vector
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\()) state)
  (read-char-safe (parser-state-stream state)) ; consume (
  (advance-position state #\()
  (let* ((stream (parser-state-stream state))
         (backtrack-amount (+ 1 (length digits) 1)) ; # + digits + (
         (start-offset (- (parser-state-offset state) backtrack-amount))
         (start-pos (make-source-position
                     (source-position-line (current-position state))
                     (- (source-position-column (current-position state)) backtrack-amount)
                     start-offset))
         (children '()))
    ;; Read vector contents (same logic as old implementation)
    (loop
      (let ((whitespace (collect-whitespace state)))
        (when whitespace
          (push whitespace children)))
      (let ((char (peek-char-safe stream)))
        (cond
          ((null char)
           (error 'parsing-error
                  :message "Unterminated vector"
                  :position start-pos))
          ((char= char #\))
           ;; End of vector
           (read-char-safe stream)
           (advance-position state #\))
           (return))
          (t
           ;; Use funcall *parse-next-token* instead of parse-next-token
           (let ((token (funcall *parse-next-token* state)))
             (when token
               (push token children)))))))
    ;; Create vector token (same as old implementation)
    (let* ((end-pos (current-position state))
           (content (extract-content (parser-state-input-string state)
                                     start-offset
                                     (parser-state-offset state))))
      (make-token-node :vector content nil start-pos end-pos :children (nreverse children)))))

;; #* - bit vector
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\*)) state)
  (read-char-safe (parser-state-stream state))
  (advance-position state #\*)
  (let* ((stream (parser-state-stream state))
         (backtrack-amount (+ 1 (length digits) 1)) ; # + digits + *
         (actual-start-offset (- (parser-state-offset state) backtrack-amount))
         (start-pos (make-source-position
                     (source-position-line (current-position state))
                     (- (source-position-column (current-position state)) backtrack-amount)
                     actual-start-offset))
         (bits-str ""))
    (loop for char = (peek-char-safe stream)
          while (and char (member char '(#\0 #\1)))
          do (progn
               (read-char-safe stream)
               (advance-position state char)
               (setf bits-str (concatenate 'string bits-str (string char)))))
    (let* ((end-pos (current-position state))
           (end-offset (parser-state-offset state))
           (content (extract-content
                     (parser-state-input-string state)
                     actual-start-offset end-offset))
           (bit-vector-value (map 'bit-vector
                                  (lambda (c) (if (char= c #\1) 1 0))
                                  bits-str))
           (digit-count (length digits)))
      (if (> digit-count 0)
          ;; #n* case (dimensional bit vector)
          (make-token-node :bit-vector content bit-vector-value start-pos end-pos
                           :metadata (list :dimensions digits
                                           :length (length bits-str)))
          ;; #* case (simple bit vector)
          (make-token-node :bit-vector content bit-vector-value start-pos end-pos
                           :metadata (list :length (length bits-str)))))))

;; #\ - character literal
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\\)) state)
  (read-char-safe (parser-state-stream state))
  (advance-position state #\\)
  (let* ((stream (parser-state-stream state))
         (backtrack-amount (+ 1 (length digits) 1)) ; # + digits + \
         (actual-start-offset (- (parser-state-offset state) backtrack-amount))
         (start-pos (make-source-position
                     (source-position-line (current-position state))
                     (- (source-position-column (current-position state)) backtrack-amount)
                     actual-start-offset))
         (char-str ""))
    (let ((char (peek-char-safe stream)))
      (if char
          (progn
            ;; Read the character and any following alphabetic characters (for named chars)
            (loop for next-char = (peek-char-safe stream)
                  while (and next-char
                           (or (alphanumericp next-char)
                               (and (zerop (length char-str)) ; first character
                                    (not (whitespace-char-p next-char))
                                    (not (terminating-macro-char-p next-char)))))
                  do (progn
                       (read-char-safe stream)
                       (advance-position state next-char)
                       (setf char-str (concatenate 'string char-str (string next-char)))))
            ;; Handle single character case
            (when (zerop (length char-str))
              (read-char-safe stream)
              (advance-position state char)
              (setf char-str (string char))))
          (error 'parsing-error
                 :message "Unexpected end of input after #\\"
                 :position (current-position state))))
    (let* ((end-pos (current-position state))
           (end-offset (parser-state-offset state))
           (content (extract-content
                     (parser-state-input-string state)
                     actual-start-offset end-offset))
           (character-value (cond
                              ((= 1 (length char-str)) (char char-str 0))
                              ((string-equal char-str "Space") #\Space)
                              ((string-equal char-str "Newline") #\Newline)
                              ((string-equal char-str "Tab") #\Tab)
                              (t (char char-str 0)))))
      (make-token-node :character content character-value start-pos end-pos))))

;; #' - function reference
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\')) state)
  (read-char-safe (parser-state-stream state))
  (advance-position state #\')
  (let* ((backtrack-amount (+ 1 (length digits) 1)) ; # + digits + '
         (start-offset (parser-state-offset state))
         (start-pos (make-source-position
                     (source-position-line (current-position state))
                     (- (source-position-column (current-position state)) backtrack-amount)
                     (- start-offset backtrack-amount)))
         (whitespace (collect-whitespace state))
         (function-expr (funcall *parse-next-token* state)))
    (let* ((end-pos (current-position state))
           (end-offset (parser-state-offset state))
           (content (extract-content
                     (parser-state-input-string state)
                     (- start-offset backtrack-amount) end-offset)))
      (make-token-node :function-reference content nil start-pos end-pos
                       :children (if whitespace
                                     (list whitespace function-expr)
                                     (list function-expr))))))

;; #: - uninterned symbol
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\:)) state)
  (read-char-safe (parser-state-stream state))
  (advance-position state #\:)
  (let* ((stream (parser-state-stream state))
         (backtrack-amount (+ 1 (length digits) 1)) ; # + digits + :
         (actual-start-offset (- (parser-state-offset state) backtrack-amount))
         (start-pos (make-source-position
                     (source-position-line (current-position state))
                     (- (source-position-column (current-position state)) backtrack-amount)
                     actual-start-offset))
         (symbol-str ""))
    (loop for char = (peek-char-safe stream)
          while (and char
                   (not (whitespace-char-p char))
                   (not (terminating-macro-char-p char)))
          do (progn
               (read-char-safe stream)
               (advance-position state char)
               (setf symbol-str (concatenate 'string symbol-str (string char)))))
    (let* ((end-pos (current-position state))
           (end-offset (parser-state-offset state))
           (content (extract-content
                     (parser-state-input-string state)
                     actual-start-offset end-offset))
           (symbol-value (make-symbol symbol-str)))
      (make-token-node :uninterned-symbol content content start-pos end-pos))))

;; #. - read-time eval
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\.)) state)
  (read-char-safe (parser-state-stream state)) ; consume .
  (advance-position state #\.)
  (let* ((current-offset (parser-state-offset state))
         (current-pos (current-position state))
         (backtrack-amount (+ 1 (length digits) 1)) ; # + digits + .
         (start-pos (make-source-position
                     (source-position-line current-pos)
                     (- (source-position-column current-pos) backtrack-amount)
                     (- current-offset backtrack-amount)))
         (whitespace (collect-whitespace state))
         (eval-expr (funcall *parse-next-token* state)))
    (when (null eval-expr)
      (error 'parsing-error
             :message "EOF after #."
             :position start-pos))
    (let* ((end-pos (current-position state))
           (end-offset (parser-state-offset state))
           (content (extract-content
                     (parser-state-input-string state)
                     (- current-offset backtrack-amount) end-offset)))
      (make-token-node :read-time-eval content nil start-pos end-pos
                       :children (if whitespace
                                     (list whitespace eval-expr)
                                     (list eval-expr))))))

;; #| - block comment
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\|)) state)
  (read-char-safe (parser-state-stream state)) ; consume |
  (advance-position state #\|)
  (let* ((stream (parser-state-stream state))
         (backtrack-amount (+ 1 (length digits) 1)) ; # + digits + |
         (original-offset (parser-state-offset state))
         (start-pos (make-source-position
                     (source-position-line (current-position state))
                     (- (source-position-column (current-position state)) backtrack-amount)
                     (- original-offset backtrack-amount)))
         (nesting-level 1))
    (loop while (> nesting-level 0)
          for char = (read-char-safe stream)
          do (cond
               ((null char)
                (error 'parsing-error
                       :message "Unterminated block comment"
                       :position (current-position state)))
               ((char= char #\|)
                (advance-position state char)
                (let ((next-char (peek-char-safe stream)))
                  (when (and next-char (char= next-char #\#))
                    (read-char-safe stream)
                    (advance-position state #\#)
                    (decf nesting-level))))
               ((char= char #\#)
                (advance-position state char)
                (let ((next-char (peek-char-safe stream)))
                  (when (and next-char (char= next-char #\|))
                    (read-char-safe stream)
                    (advance-position state #\|)
                    (incf nesting-level))))
               (t
                (advance-position state char))))
    (let* ((end-pos (current-position state))
           (end-offset (parser-state-offset state))
           (content (extract-content
                     (parser-state-input-string state)
                     (- original-offset backtrack-amount) end-offset)))
      (make-comment-node content :block-comment start-pos end-pos))))

;; #+ - feature conditional (positive)
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\+)) state)
  (read-feature-conditional state :positive))

;; #- - feature conditional (negative)
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\-)) state)
  (read-feature-conditional state :negative))

(defun read-feature-conditional (state feature-type)
  "Read feature conditionals like #+foo or #-bar"
  (read-char-safe (parser-state-stream state)) ; consume +/-
  (advance-position state (if (eq feature-type :positive) #\+ #\-))
  (let* ((stream (parser-state-stream state))
         (current-offset (parser-state-offset state))
         (current-pos (current-position state))
         (backtrack-amount 2) ; # + +/-
         (start-pos (make-source-position
                     (source-position-line current-pos)
                     (- (source-position-column current-pos) backtrack-amount)
                     (- current-offset backtrack-amount)))
         (whitespace1 (collect-whitespace state))
         (feature-expr (funcall *parse-next-token* state)))
    (when (null feature-expr)
      (error 'parsing-error
             :message (format nil "EOF after #~A" (if (eq feature-type :positive) #\+ #\-))
             :position start-pos))
    (let ((whitespace2 (collect-whitespace state))
          (conditional-expr (funcall *parse-next-token* state)))
      (when (null conditional-expr)
        (error 'parsing-error
               :message (format nil "EOF after #~A feature" (if (eq feature-type :positive) #\+ #\-))
               :position start-pos))
      (let* ((end-pos (current-position state))
             (end-offset (parser-state-offset state))
             (content (extract-content (parser-state-input-string state)
                                       (- current-offset backtrack-amount) end-offset))
             (node-type (if (eq feature-type :positive) :feature-positive :feature-negative)))
        (make-token-node node-type content nil start-pos end-pos
                         :children (remove nil (list whitespace1 feature-expr whitespace2 conditional-expr)))))))

;; Numeric dispatch macros
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\x)) state)
  (read-numeric-dispatch-macro state second-char 16 digits))

(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\X)) state)
  (read-numeric-dispatch-macro state second-char 16 digits))

(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\b)) state)
  (read-numeric-dispatch-macro state second-char 2 digits))

(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\B)) state)
  (read-numeric-dispatch-macro state second-char 2 digits))

(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\o)) state)
  (read-numeric-dispatch-macro state second-char 8 digits))

(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\O)) state)
  (read-numeric-dispatch-macro state second-char 8 digits))

;; Radix literals #nR or #nr
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\r)) state)
  (read-radix-literal state digits))
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\R)) state)
  (read-radix-literal state digits))

;; Numeric labels
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\=)) state)
  (read-label-definition state digits))

(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\#)) state)
  (read-label-reference state digits))

;;;; Helper function for numeric dispatch macros
(defun read-numeric-dispatch-macro (state second-char radix digits)
  "Read numeric literals like #xFF, #o777, #b1010"
  (read-char-safe (parser-state-stream state)) ; consume second-char
  (advance-position state second-char)
  (let* ((stream (parser-state-stream state))
         (current-offset (parser-state-offset state))
         (current-pos (current-position state))
         (backtrack-amount (+ 1 (length digits) 1)) ; # + digits + second-char
         (start-pos (make-source-position
                     (source-position-line current-pos)
                     (- (source-position-column current-pos) backtrack-amount)
                     (- current-offset backtrack-amount)))
         (sign 1)
         (digits-str ""))

    ;; Handle optional sign
    (let ((char (peek-char-safe stream)))
      (when (and char (member char '(#\+ #\-)))
        (when (char= char #\-)
          (setf sign -1))
        (read-char-safe stream)
        (advance-position state char)
        (setf char (peek-char-safe stream))))

    ;; Read digits
    (loop for char = (peek-char-safe stream)
          while (and char (digit-char-p char radix))
          do (progn
               (setf digits-str (concatenate 'string digits-str (string char)))
               (read-char-safe stream)
               (advance-position state char)
               (setf char (peek-char-safe stream))))

    ;; Error if no digits found
    (when (string= digits-str "")
      (error 'parsing-error
             :message (format nil "No digits after #~C" second-char)
             :position (current-position state)))

    ;; Create node with proper content and value
    (let* ((end-pos (current-position state))
           (end-offset (min (parser-state-offset state)
                            (length (parser-state-input-string state))))
           (content (extract-content
                     (parser-state-input-string state)
                     (- current-offset backtrack-amount) end-offset))
           (number-value (* sign (parse-integer digits-str :radix radix))))
      (make-token-node :number content number-value start-pos end-pos
                       :metadata (list :radix radix :original-digits digits-str)))))

(defun read-radix-literal (state digits)
  "Read radix literals like #2r101, #16rFF"
  (when (string= digits "")
    (error 'parsing-error
           :message "radix missing in #R"
           :position (current-position state)))
  (let ((consumed-char (read-char-safe (parser-state-stream state)))) ; consume r/R
    (advance-position state consumed-char))
  (let* ((stream (parser-state-stream state))
         (current-offset (parser-state-offset state))
         (current-pos (current-position state))
         (radix (parse-integer digits))
         (backtrack-amount (+ 1 (length digits) 1)) ; # + digits + r/R
         (start-pos (make-source-position
                     (source-position-line current-pos)
                     (- (source-position-column current-pos) backtrack-amount)
                     (- current-offset backtrack-amount)))
         (number-digits '()))
    ;; Validate radix
    (unless (<= 2 radix 36)
      (error 'parsing-error
             :message (format nil "Invalid radix: ~A (must be between 2 and 36)" radix)
             :position (current-position state)))
    ;; Read digits valid for this radix
    (loop for char = (peek-char-safe stream)
          while (and char (digit-char-p char radix))
          do (progn
               (read-char-safe stream)
               (advance-position state char)
               (push char number-digits)))
    (when (null number-digits)
      (error 'parsing-error
             :message "No digits found after radix specifier"
             :position (current-position state)))
    ;; Create node with proper content and value
    (let* ((end-pos (current-position state))
           (end-offset (parser-state-offset state))
           (content (extract-content
                     (parser-state-input-string state)
                     (- current-offset backtrack-amount) end-offset))
           (number-string (coerce (nreverse number-digits) 'string))
           (number-value (parse-integer number-string :radix radix)))
      (make-token-node :number content number-value start-pos end-pos
                       :metadata (list :radix radix :original-digits number-string)))))

;; Default dispatch macro method
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits second-char state)
  "Default method for unknown dispatch macro characters"
  (read-char-safe (parser-state-stream state))
  (advance-position state second-char)
  (let* ((current-offset (parser-state-offset state))
         (current-pos (current-position state))
         (backtrack-amount (+ 1 (length digits) 1)) ; # + digits + second-char
         (start-pos (make-source-position
                     (source-position-line current-pos)
                     (- (source-position-column current-pos) backtrack-amount)
                     (- current-offset backtrack-amount)))
         (content (extract-content
                   (parser-state-input-string state)
                   (- current-offset backtrack-amount) current-offset)))
    (make-token-node :unknown-sharpsign content content start-pos current-pos)))

(defun read-pathname-helper (state pathname-char digits)
  "Common helper for reading #P and #p pathname literals"
  (read-char-safe (parser-state-stream state)) ; consume P or p
  (advance-position state pathname-char)
  (let* ((current-offset (parser-state-offset state))
         (current-pos (current-position state))
         (backtrack-amount (+ 1 (length digits) 1)) ; # + digits + P/p
         (start-pos (make-source-position
                     (source-position-line current-pos)
                     (- (source-position-column current-pos) backtrack-amount)
                     (- current-offset backtrack-amount)))
         (whitespace (collect-whitespace state))
         (string-expr (funcall *parse-next-token* state)))
    (when (null string-expr)
      (error 'parsing-error
             :message (format nil "EOF after #~A" pathname-char)
             :position start-pos))
    (let* ((end-pos (current-position state))
           (end-offset (parser-state-offset state))
           (content (extract-content
                     (parser-state-input-string state)
                     (- current-offset backtrack-amount) end-offset)))
      (make-token-node :pathname content nil start-pos end-pos
                       :children (if whitespace
                                     (list whitespace string-expr)
                                     (list string-expr))))))

;; #P - pathname
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\P)) state)
  (read-pathname-helper state #\P digits))

;; #p - pathname (lowercase)
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\p)) state)
  (read-pathname-helper state #\p digits))

(defun read-sharpsign-with-expression-helper (state char digits token-type)
  "Common helper for reading sharpsign macros that take expressions (#C, #S, #A)"
  (read-char-safe (parser-state-stream state)) ; consume the character
  (advance-position state char)
  (let* ((current-offset (parser-state-offset state))
         (current-pos (current-position state))
         (backtrack-amount (+ 1 (length digits) 1)) ; # + digits + char
         (start-pos (make-source-position
                     (source-position-line current-pos)
                     (- (source-position-column current-pos) backtrack-amount)
                     (- current-offset backtrack-amount)))
         (whitespace (collect-whitespace state))
         (expr (funcall *parse-next-token* state)))
    (when (null expr)
      (error 'parsing-error
             :message (format nil "EOF after #~A" char)
             :position start-pos))
    (let* ((end-pos (current-position state))
           (end-offset (parser-state-offset state))
           (content (extract-content
                     (parser-state-input-string state)
                     (- current-offset backtrack-amount) end-offset)))
      (make-token-node token-type content nil start-pos end-pos
                       :children (if whitespace
                                     (list whitespace expr)
                                     (list expr))))))

;; #C - complex number
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\C)) state)
  (read-sharpsign-with-expression-helper state #\C digits :complex-number))

;; #c - complex number (lowercase)
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\c)) state)
  (read-sharpsign-with-expression-helper state #\c digits :complex-number))

;; #S - structure
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\S)) state)
  (read-sharpsign-with-expression-helper state #\S digits :structure))

;; #s - structure (lowercase)
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\s)) state)
  (read-sharpsign-with-expression-helper state #\s digits :structure))

;; #A - array
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\A)) state)
  (read-sharpsign-with-expression-helper state #\A digits :array))

;; #a - array (lowercase)
(defmethod read-dispatch-macro ((rt standard-readtable) (first-char (eql #\#)) digits (second-char (eql #\a)) state)
  (read-sharpsign-with-expression-helper state #\a digits :array))

;;;; Helper functions

(defun read-list (state)
  "Read list expression (...)"
  (let ((stream (parser-state-stream state))
        (start-pos (current-position state))
        (children '()))
    ;; Read opening paren
    (read-char-safe stream)
    (advance-position state #\()
    ;; Increase nesting level
    (incf (cl-sexp-parser::parser-state-nesting-level state))
    ;; Read list contents
    (loop
      (let ((whitespace (collect-whitespace state)))
        (when whitespace
          (push whitespace children)))
      (let ((char (peek-char-safe stream)))
        (cond
          ((null char)
           (error 'parsing-error
                  :message (format nil "Unterminated list~@[ (readtable: ~A)~]"
                                   (parser-state-current-readtable state))
                  :position start-pos))
          ((char= char #\))
           ;; End of list
           (read-char-safe stream)
           (advance-position state #\))
           ;; Decrease nesting level (don't go below 0)
           (when (plusp (cl-sexp-parser::parser-state-nesting-level state))
             (decf (cl-sexp-parser::parser-state-nesting-level state)))
           (return))
          (t
           ;; Use funcall *parse-next-token* instead of parse-next-token
           (let ((token (funcall *parse-next-token* state)))
             (when token
               (push token children)))))))
    ;; Create list token
    (let ((list-node (cl-sexp-parser::make-list-node start-pos
                                     (current-position state))))
      (dolist (child-node (nreverse children))
        ;; Add child tokens as nodes
        (when child-node
          (cl-sexp-parser::add-child list-node child-node)))
      ;; Check for in-readtable pattern
      (cl-sexp-parser::detect-readtable-change state list-node)
      list-node)))

;;;; Initialize standard readtable
(define-readtable-class ":standard" 'standard-readtable)
(defun read-label-definition (state digits)
  "Read reader label definitions like #1=expr"
  (when (string= digits "")
    (error 'parsing-error
           :message "Reader label definition requires digits: #[digit]="
           :position (current-position state)))
  (read-char-safe (parser-state-stream state)) ; consume =
  (advance-position state #\=)
  (let* ((current-offset (parser-state-offset state))
         (current-pos (current-position state))
         (backtrack-amount (+ 1 (length digits) 1)) ; # + digits + =
         (start-pos (make-source-position
                     (source-position-line current-pos)
                     (- (source-position-column current-pos) backtrack-amount)
                     (- current-offset backtrack-amount)))
         (label-number (parse-integer digits))
         (whitespace (collect-whitespace state))
         (labeled-expr (funcall *parse-next-token* state)))
    (when (null labeled-expr)
      (error 'parsing-error
             :message (format nil "EOF after reader label definition: #~D=" label-number)
             :position start-pos))
    (let* ((end-pos (current-position state))
           (end-offset (parser-state-offset state))
           (content (extract-content (parser-state-input-string state)
                                     (- current-offset backtrack-amount) end-offset)))
      (make-token-node :reader-label-def content label-number start-pos end-pos
                       :metadata (list :label digits)
                       :children (remove nil (list whitespace labeled-expr))))))

(defun read-label-reference (state digits)
  "Read reader label references like #1#"
  (when (string= digits "")
    (error 'parsing-error
           :message "Reader reference requires digits: #[digit]#"
           :position (current-position state)))
  (read-char-safe (parser-state-stream state)) ; consume #
  (advance-position state #\#)
  (let* ((current-offset (parser-state-offset state))
         (current-pos (current-position state))
         (backtrack-amount (+ 1 (length digits) 1)) ; # + digits + #
         (start-pos (make-source-position
                     (source-position-line current-pos)
                     (- (source-position-column current-pos) backtrack-amount)
                     (- current-offset backtrack-amount)))
         (label-number (parse-integer digits))
         (end-pos (current-position state))
         (end-offset (parser-state-offset state))
         (content (extract-content (parser-state-input-string state)
                                   (- current-offset backtrack-amount) end-offset)))
    (make-token-node :reader-label-ref content label-number start-pos end-pos
                     :metadata (list :label digits))))
