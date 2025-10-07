(in-package :cl-sexp-parser)

;;;; Parser implementation

(defstruct parser-state
  stream                   ; input stream
  input-string             ; original input string (for content extraction)
  file                     ; path of file if exist.
  line                     ; current line number (1-based)
  column                   ; current column (0-based)
  offset                   ; current character offset (0-based)
  tokens                   ; accumulated tokens
  current-readtable        ; current readtable name (string or nil)
  nesting-level            ; current nesting level (0 = top-level)
  )

(defun make-initial-parser-state (input &key encodings)
  "Create initial parser state from input string or stream"
  (let* (file
         (input-string (cond ((stringp input) input)
                             ((pathnamep input)
                              (setf file input)
                              (loop for encoding in encodings
                                    for content = (ignore-errors
                                                    (uiop:read-file-string input :external-format encoding))
                                    do (when content
                                         (return content))
                                    finally (error "Failed to read file ~A with both UTF-8 and Latin-1" input)))
                             (t (read-stream-to-string input))))
         (stream (make-string-input-stream input-string)))
    (make-parser-state :stream stream
                       :input-string input-string
                       :file file
                       :line 1
                       :column 0
                       :offset 0
                       :tokens '()
                       :current-readtable nil
                       :nesting-level 0)))

(defun read-stream-to-string (stream)
  "Read entire stream content to string"
  (with-output-to-string (out)
    (loop for char = (read-char stream nil)
          while char
          do (write-char char out))))

(defun current-position (state)
  "Get current position from parser state"
  (make-source-position (parser-state-line state)
                                       (parser-state-column state)
                                       (parser-state-offset state)))

(defun advance-position (state char)
  "Update position after reading character"
  (incf (parser-state-offset state))
  (if (char= char #\Newline)
      (progn
        (incf (parser-state-line state))
        (setf (parser-state-column state) 0))
      (incf (parser-state-column state))))

(defun peek-char-safe (stream)
  "Peek character without error on EOF"
  (peek-char nil stream nil))

(defun read-char-safe (stream)
  "Read character without error on EOF"
  (read-char stream nil))

(defun extract-content (input-string start-offset end-offset)
  "Extract content from input string using offsets"
  (subseq input-string start-offset end-offset))

;;;; Character classification

(defun whitespace-char-p (char)
  "Check if character is whitespace"
  (and char (member char '(#\Space #\Tab #\Newline #\Return))))

(defun symbol-char-p (char)
  "Check if character can be part of a symbol"
  (and char
       (not (member char '(#\Space #\Tab #\Newline #\Return #\( #\) #\; #\" #\' #\` #\, #\# #\| #\\)))))

(defun single-escape-char-p (char)
  "Check if character is single escape (backslash)"
  (and char (char= char #\\)))

(defun multiple-escape-char-p (char)
  "Check if character is multiple escape (vertical bar)"
  (and char (char= char #\|)))

(defun terminating-macro-char-p (char)
  "Check if character is a terminating macro character"
  (and char (member char '(#\( #\) #\; #\" #\' #\` #\,))))

(defun non-terminating-macro-char-p (char)
  "Check if character is a non-terminating macro character"
  (and char (member char '(#\#))))

;;;; Parser utilities

(defun detect-readtable-change (state list-node)
  "Detect if the list represents (in-readtable ...) or (named-readtables:in-readtable ...)"
  ;; Only check for readtable changes at top level (nesting-level 0)
  (when (and (= (parser-state-nesting-level state) 0)
             (> (length (node-children list-node)) 0))
    ;; Skip whitespace to find first token
    (loop for i from 0 below (length (node-children list-node))
          for child = (aref (node-children list-node) i)
          when (and (typep child 'token-node)
                    (eq (node-type child) :symbol))
          do (let* ((metadata (node-metadata child))
                    (symbol-name (or (getf metadata :symbol-name)
                                     (node-raw-content child)))
                    (package-name (getf metadata :package-name))
                    (readtable-name nil))
               (cond
                 ;; (named-readtables:in-readtable ...)
                 ((and (string-equal symbol-name "IN-READTABLE")
                       package-name
                       (string-equal package-name "NAMED-READTABLES"))
                  (setf readtable-name (extract-readtable-name list-node (1+ i))))
                 ;; (in-readtable ...) - unqualified, likely from COMMON-LISP
                 ((and (string-equal symbol-name "IN-READTABLE")
                       (null package-name))
                  (setf readtable-name (extract-readtable-name list-node (1+ i)))))
               (when readtable-name
                 (setf (parser-state-current-readtable state) readtable-name))
               (return)))))

(defun extract-readtable-name (list-node start-index)
  "Extract readtable name from list starting after start-index (skipping whitespace)"
  (loop for i from start-index below (length (node-children list-node))
        for child = (aref (node-children list-node) i)
        when (and (typep child 'token-node)
                  (not (typep child 'whitespace-node)))
        return (let ((content (node-raw-content child)))
                 ;; Return the readtable name as string
                 content)))


;;;; Token reading functions

(defun collect-whitespace (state)
  "Skip whitespace and return collected whitespace node if any"
  (let* ((stream (parser-state-stream state))
         (start-pos (current-position state))
         (start-offset (parser-state-offset state)))

    (loop for char = (peek-char-safe stream)
          while (whitespace-char-p char)
          do (progn
               (read-char-safe stream)
               (advance-position state char)))

    ;; If we consumed any whitespace, create and return a whitespace node
    (when (> (parser-state-offset state) start-offset)
      (let ((end-pos (current-position state))
            (content (extract-content (parser-state-input-string state)
                                     start-offset
                                     (parser-state-offset state))))
        (make-whitespace-node content start-pos end-pos)))))

(defun read-line-comment (state)
  "Read line comment starting with ;"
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

(defun read-block-comment (state)
  "Read block comment #|...|#"
  (let ((stream (parser-state-stream state))
        (start-pos (current-position state))
        (start-offset (parser-state-offset state))
        (depth 1))

    ;; Read the initial #|
    (read-char-safe stream) ; #
    (advance-position state #\#)
    (read-char-safe stream) ; |
    (advance-position state #\|)

    ;; Read until matching |#
    (loop while (> depth 0)
          for char = (read-char-safe stream)
          do (cond
               ((null char)
                (error 'parsing-error
                       :message "Unterminated block comment"
                       :position start-pos))
               ((char= char #\#)
                (advance-position state char)
                (let ((next-char (peek-char-safe stream)))
                  (when (and next-char (char= next-char #\|))
                    (read-char-safe stream)
                    (advance-position state #\|)
                    (incf depth))))
               ((char= char #\|)
                (advance-position state char)
                (let ((next-char (peek-char-safe stream)))
                  (when (and next-char (char= next-char #\#))
                    (read-char-safe stream)
                    (advance-position state #\#)
                    (decf depth))))
               (t
                (advance-position state char))))

    ;; Create comment non-token
    (let ((end-pos (current-position state))
          (content (extract-content (parser-state-input-string state)
                                   start-offset
                                   (parser-state-offset state))))
      (make-comment-node content :block-comment start-pos end-pos))))

(defun read-string-literal (state)
  "Read string literal"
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

(defun read-character-literal (state)
  "Read character literal #\\"
  (let ((stream (parser-state-stream state))
        (start-pos (current-position state))
        (start-offset (parser-state-offset state)))

    ;; Read #\
    (read-char-safe stream) ; #
    (advance-position state #\#)
    (read-char-safe stream) ; \
    (advance-position state #\\)

    ;; Read character name or single character
    (let ((char (peek-char-safe stream)))
      (cond
        ((null char)
         (error 'parsing-error
                :message "EOF after #\\"
                :position start-pos))

        ;; Read character name (letters, digits, +, -, etc.)
        ((or (alpha-char-p char) (digit-char-p char) (member char '(#\+ #\- #\_ #\u #\U)))
         ;; Read until whitespace or terminating character
         (loop for next-char = (peek-char-safe stream)
               while (and next-char
                         (not (whitespace-char-p next-char))
                         (not (terminating-macro-char-p next-char)))
               do (progn
                    (read-char-safe stream)
                    (advance-position state next-char))))

        ;; Single character (including special chars like (, ), etc.)
        (t
         (read-char-safe stream)
         (advance-position state char))))

    ;; Create character token
    (let* ((end-pos (current-position state))
           (content (extract-content (parser-state-input-string state)
                                    start-offset
                                    (parser-state-offset state))))
      (make-token-node :character content content start-pos end-pos))))

(defun read-symbol-or-number (state)
  "Read symbol or number token with escape processing and package processing"
  (let ((stream (parser-state-stream state))
        (start-pos (current-position state))
        (start-offset (parser-state-offset state))
        (has-escape nil)
        (chars '())
        (unescaped-chars '()))  ; Track unescaped chars for package processing

    ;; Read characters with escape processing
    (loop
      (let ((char (peek-char-safe stream)))
        (cond
          ;; End of file or terminating character
          ((or (null char)
               (whitespace-char-p char)
               (terminating-macro-char-p char))
           (return))

          ;; Single escape
          ((single-escape-char-p char)
           (read-char-safe stream) ; consume \
           (advance-position state char)
           (let ((escaped-char (read-char-safe stream)))
             (when (null escaped-char)
               (error 'parsing-error
                      :message "EOF after single escape character"
                      :position (current-position state)))
             (advance-position state escaped-char)
             (push escaped-char chars)
             (push nil unescaped-chars)  ; Mark as escaped
             (setf has-escape t)))

          ;; Multiple escape start
          ((multiple-escape-char-p char)
           (read-char-safe stream) ; consume |
           (advance-position state char)
           (setf has-escape t)
           ;; Read until closing |
           (loop
             (let ((esc-char (read-char-safe stream)))
               (cond
                 ((null esc-char)
                  (error 'parsing-error
                         :message "Unterminated multiple escape"
                         :position start-pos))
                 ((multiple-escape-char-p esc-char)
                  ;; End of multiple escape
                  (advance-position state esc-char)
                  (return))
                 ((single-escape-char-p esc-char)
                  ;; Single escape within multiple escape
                  (advance-position state esc-char)
                  (let ((double-escaped (read-char-safe stream)))
                    (when (null double-escaped)
                      (error 'parsing-error
                             :message "EOF after escape in multiple escape"
                             :position (current-position state)))
                    (advance-position state double-escaped)
                    (push double-escaped chars)
                    (push nil unescaped-chars))) ; Mark as escaped
                 (t
                  ;; Normal character within multiple escape
                  (advance-position state esc-char)
                  (push esc-char chars)
                  (push nil unescaped-chars)))))) ; Mark as escaped

          ;; Non-terminating macro or constituent
          ((or (non-terminating-macro-char-p char)
               (symbol-char-p char))
           (read-char-safe stream)
           (advance-position state char)
           (push char chars)
           (push char unescaped-chars)) ; Mark as unescaped

          ;; Unknown character - stop token
          (t (return)))))

    ;; Analyze package structure
    (let* ((end-pos (current-position state))
           (content (extract-content (parser-state-input-string state)
                                     start-offset
                                     (parser-state-offset state)))
           (final-chars (nreverse chars))
           (final-unescaped-chars (nreverse unescaped-chars))
           (package-info (analyze-package-structure final-unescaped-chars)))

      ;; Create appropriate token based on analysis
      (let ()
        ;; Debug: check lengths match
        (when (/= (length final-chars) (length final-unescaped-chars))
          (error 'parsing-error
                 :message (format nil "Internal error: chars and unescaped-chars length mismatch: ~A vs ~A"
                                  (length final-chars) (length final-unescaped-chars))
                 :position start-pos))
        (multiple-value-bind (value type metadata)
            (create-token-value-and-type content has-escape package-info final-chars final-unescaped-chars state)
          (make-token-node type content value start-pos end-pos :metadata metadata))))))

(defun analyze-package-structure (unescaped-chars)
  "Analyze unescaped characters for package notation. Returns package info or nil."
  (let ((colon-positions '())
        (position 0))

    ;; Find positions of unescaped colons
    (dolist (char unescaped-chars)
      (when (and char (char= char #\:))
        (push position colon-positions))
      (incf position))

    (setf colon-positions (nreverse colon-positions))

    ;; Analyze colon patterns according to HyperSpec rules
    (cond
      ;; No colons - simple symbol
      ((null colon-positions) nil)

      ;; Single colon at beginning (:symbol) - keyword
      ((and (= (length colon-positions) 1)
            (= (first colon-positions) 0))
       (let ((symbol-part (subseq unescaped-chars 1)))
         ;; Empty keyword (:||) is valid in Common Lisp
         ;; No need to check for empty symbol-part
         (list :type :keyword :package-name nil :symbol-name symbol-part :symbol-start 1 :symbol-end (length unescaped-chars))))

      ;; Single colon not at beginning or end (package:symbol) - external symbol
      ((and (= (length colon-positions) 1)
            (> (first colon-positions) 0)
            (< (first colon-positions) (1- (length unescaped-chars))))
       (let ((colon-pos (first colon-positions)))
         (list :type :external-symbol
               :package-name (subseq unescaped-chars 0 colon-pos)
               :symbol-name (subseq unescaped-chars (1+ colon-pos))
               :package-start 0 :package-end colon-pos
               :symbol-start (1+ colon-pos) :symbol-end (length unescaped-chars))))

      ;; Two adjacent colons (::symbol or package::symbol) - any symbol
      ((and (= (length colon-positions) 2)
            (= (1+ (first colon-positions)) (second colon-positions))
            (< (second colon-positions) (1- (length unescaped-chars))))
       (let ((first-colon-pos (first colon-positions)))
         (list :type :internal-symbol
               :package-name (subseq unescaped-chars 0 first-colon-pos)
               :symbol-name (subseq unescaped-chars (+ first-colon-pos 2))
               :package-start 0 :package-end first-colon-pos
               :symbol-start (+ first-colon-pos 2) :symbol-end (length unescaped-chars))))

      ;; Invalid patterns - return error info
      (t (list :type :invalid-package-syntax :colon-positions colon-positions)))))

(defun extract-chars-by-positions (chars start end)
  "Extract characters from chars list between start and end positions"
  (subseq chars start end))

(defun apply-selective-upcase (chars unescaped-chars)
  "Apply uppercase only to characters that are not escaped (unescaped-chars entry is non-nil)"
  (let ((result-chars '()))
    (loop for char in chars
          for unesc in unescaped-chars
          do (push (if unesc (char-upcase char) char) result-chars))
    (coerce (nreverse result-chars) 'string)))

(defun has-escape-in-range-p (chars unescaped-chars start end)
  "Check if there are any escape sequences in the given character range"
  ;; Ensure we don't go out of bounds
  (when (and (<= start (length chars)) (<= end (length chars))
             (<= start (length unescaped-chars)) (<= end (length unescaped-chars)))
    (let ((range-chars (subseq chars start end))
          (range-unescaped (subseq unescaped-chars start end)))
      (some (lambda (char unesc)
              (and char (null unesc)))  ; char exists but unescaped version is nil
            range-chars range-unescaped))))

(defun create-token-value-and-type (content has-escape package-info chars unescaped-chars state)
  "Create token value, type, and metadata based on analysis"
  (cond
    ;; Package syntax error
    ((and package-info (eq (getf package-info :type) :invalid-package-syntax))
     (error 'parsing-error
            :message (format nil "Invalid package syntax~@[ (readtable: ~A)~]: ~A"
                           (parser-state-current-readtable state) content)
            :position nil))

    ;; Keyword symbol
    ((and package-info (eq (getf package-info :type) :keyword))
     (values content :keyword '(:package-type :keyword)))

    ;; External symbol
    ((and package-info (eq (getf package-info :type) :external-symbol))
     (let* ((package-start (getf package-info :package-start))
            (package-end (getf package-info :package-end))
            (symbol-start (getf package-info :symbol-start))
            (symbol-end (getf package-info :symbol-end))
            (package-chars (extract-chars-by-positions chars package-start package-end))
            (symbol-chars (extract-chars-by-positions chars symbol-start symbol-end))
            (symbol-unescaped-chars (extract-chars-by-positions unescaped-chars symbol-start symbol-end))
            (package-name (coerce package-chars 'string))
            (symbol-name (apply-selective-upcase symbol-chars symbol-unescaped-chars)))
       ;; Symbols can start with any character, including digits
       (values content :symbol
               (append (list :package-type :external
                             ;; Package names are always upper-cased unless they contain escapes
                             :package-name (string-upcase package-name)
                             ;; Symbol names: selective upcase based on escape status
                             :symbol-name symbol-name)
                       (when has-escape '(:has-escape t))))))

    ;; Internal symbol
    ((and package-info (eq (getf package-info :type) :internal-symbol))
     (let* ((package-start (getf package-info :package-start))
            (package-end (getf package-info :package-end))
            (symbol-start (getf package-info :symbol-start))
            (symbol-end (getf package-info :symbol-end))
            (package-chars (extract-chars-by-positions chars package-start package-end))
            (symbol-chars (extract-chars-by-positions chars symbol-start symbol-end))
            (symbol-unescaped-chars (extract-chars-by-positions unescaped-chars symbol-start symbol-end))
            (package-name (coerce package-chars 'string))
            (symbol-name (apply-selective-upcase symbol-chars symbol-unescaped-chars)))
       ;; Symbols can start with any character, including digits
       (values content :symbol
               (append (list :package-type :internal
                             ;; Package names are always upper-cased unless they contain escapes
                             :package-name (string-upcase package-name)
                             ;; Symbol names: selective upcase based on escape status
                             :symbol-name symbol-name)
                       (when has-escape '(:has-escape t))))))

    ;; Escaped token - always a symbol, but may still have package info
    (has-escape
     (if package-info
         (let* ((package-chars (getf package-info :package-name))
                (symbol-chars (getf package-info :symbol-name))
                (package-name (when package-chars (coerce (remove nil package-chars) 'string)))
                (symbol-name (when symbol-chars (coerce (remove nil symbol-chars) 'string)))
                (pkg-type (getf package-info :type)))
           (values content :symbol
                   (append '(:has-escape t)
                           (when pkg-type
                             (list :package-type pkg-type
                                   :package-name (when package-name (string-upcase package-name))
                                   :symbol-name (when symbol-name (string-upcase symbol-name)))))))
         (values content :symbol '(:has-escape t))))

    ;; Normal token - try to detect if it's a number
    (t
     (let ((potential-number (handler-case
                                 (read-from-string content)
                               (error () nil))))
       (if (numberp potential-number)
           (values content :number nil)
           (values content :symbol nil))))))

(defun read-quote-macro (state)
  "Read quote macro (', `, ,, ,@)"
  (let* ((stream (parser-state-stream state))
         (quote-char (peek-char-safe stream))
         (start-pos (current-position state))
         (start-offset (parser-state-offset state))
         (quote-type (case quote-char
                       (#\' :quote)
                       (#\` :backquote)
                       (#\, :unquote)
                       (t :unknown-quote))))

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
          (quoted-expr (parse-next-token state)))
      (when (null quoted-expr)
        (error 'parsing-error
               :message (format nil "EOF after quote character~@[ (readtable: ~A)~]"
                               (parser-state-current-readtable state))
               :position start-pos))

      ;; Create quote token
      (let* ((end-pos (current-position state))
             (content (extract-content (parser-state-input-string state)
                                      start-offset
                                      (parser-state-offset state))))
        (make-token-node quote-type content nil start-pos end-pos
                                        :children (if whitespace
                                                    (list whitespace quoted-expr)
                                                    (list quoted-expr)))))))

(defun parse-next-token-old (state)
  "Parse the next token from the stream"
  (let ((char (peek-char-safe (parser-state-stream state))))
    (cond
      ((null char) nil)
      ((char= char #\;)
       (read-line-comment state))
      ((char= char #\#)
       (read-sharpsign-macro state))
      ((char= char #\")
       (read-string-literal state))
      ((char= char #\()
       (read-list state))
      ((member char '(#\' #\` #\,))
       (read-quote-macro state))
      ((or (symbol-char-p char)
           (single-escape-char-p char)
           (multiple-escape-char-p char)
           (non-terminating-macro-char-p char))
       (read-symbol-or-number state))
      (t
       ;; Skip unknown character
       (read-char-safe (parser-state-stream state))
       (advance-position state char)
       nil))))

(defun parse-next-token (state)
  "Parse the next token from the stream using readtable system"
  (let ((char (peek-char-safe (parser-state-stream state))))
    (cond
      ((null char) nil)
      (t
       (let ((readtable (get-current-readtable state)))
         (read-macro-character readtable char state))))))

(defun read-list (state)
  "Read list expression (...)"
  (let ((stream (parser-state-stream state))
        (start-pos (current-position state))
        (children '()))

    ;; Read opening paren
    (read-char-safe stream)
    (advance-position state #\()
    ;; Increase nesting level
    (incf (parser-state-nesting-level state))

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
           (when (plusp (parser-state-nesting-level state))
             (decf (parser-state-nesting-level state)))
           (return))

          (t
           ;; Use parse-next-token for all other cases
           (let ((token (parse-next-token state)))
             (when token
               (push token children)))))))

    ;; Create list token
    (let ((list-node (make-list-node start-pos
                                     (current-position state))))
      (dolist (child-node (nreverse children))
        ;; Add child tokens as nodes
        (when child-node
          (add-child list-node child-node)))
      ;; Check for in-readtable pattern
      (detect-readtable-change state list-node)
      list-node)))

(defun read-vector (state)
  "Read vector expression #(...)"
  (let ((stream (parser-state-stream state))
        (start-pos (current-position state))
        (start-offset (parser-state-offset state))
        (children '()))

    ;; Read #(
    (read-char-safe stream) ; #
    (advance-position state #\#)
    (read-char-safe stream) ; (
    (advance-position state #\()

    ;; Read vector contents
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
           ;; Use parse-next-token for all other cases
           (let ((token (parse-next-token state)))
             (when token
               (push token children)))))))

    ;; Create vector token
    (let* ((end-pos (current-position state))
           (content (extract-content (parser-state-input-string state)
                                     start-offset
                                     (parser-state-offset state))))
      (make-token-node :vector content nil start-pos end-pos :children (nreverse children)))))

(defun read-sharpsign-macro (state)
  "Read sharpsign macro #... - handles various # constructs"
  (let ((stream (parser-state-stream state))
        (start-pos (current-position state))
        (start-offset (parser-state-offset state)))

    ;; Read #
    (read-char-safe stream)
    (advance-position state #\#)

    ;; Look at next character to determine type
    ;; Check for digit sequences first - this handles #n*, #nR, #n=, #n# constructs
    (let* ((next-char (peek-char-safe stream))
           (digits nil)
           (digit-count 0))

      ;; Read any initial digits
      (when (and next-char (digit-char-p next-char))
        (loop while (and (peek-char-safe stream)
                         (digit-char-p (peek-char-safe stream)))
              do (let ((digit-char (read-char-safe stream)))
                   (advance-position state digit-char)
                   (push digit-char digits)
                   (incf digit-count)))
        (setf digits (nreverse digits))
        (setf next-char (peek-char-safe stream)))

      (cond
        ;; EOF after # - treat as regular symbol
        ((null next-char)
         ;; Unread # and delegate to symbol parsing
         (unread-char #\# stream)
         (setf (parser-state-offset state) start-offset)
         (setf (parser-state-column state) (source-position-column start-pos))
         (read-symbol-or-number state))

        ;; Block comment #|
        ((char= next-char #\|)
         (unread-char #\# stream)
         (setf (parser-state-offset state) start-offset)
         (setf (parser-state-column state) (source-position-column start-pos))
         (read-block-comment state))

        ;; Character literal #\
        ((char= next-char #\\)
         (unread-char #\# stream)
         (setf (parser-state-offset state) start-offset)
         (setf (parser-state-column state) (source-position-column start-pos))
         (read-character-literal state))

        ;; Vector #(
        ((char= next-char #\()
         (unread-char #\# stream)
         (setf (parser-state-offset state) start-offset)
         (setf (parser-state-column state) (source-position-column start-pos))
         (read-vector state))

        ;; Bit vectors #* and #n*
        ((char= next-char #\*)
         (read-char-safe stream) ; consume the *
         (advance-position state #\*)
         (let ((bits '())
               (char (peek-char-safe stream)))
           ;; Read 0s and 1s
           (loop while (and char (member char '(#\0 #\1)))
                 do (progn
                      (read-char-safe stream)
                      (advance-position state char)
                      (push char bits)
                      (setf char (peek-char-safe stream))))
           (let* ((end-pos (current-position state))
                  (end-offset (min (parser-state-offset state)
                                   (length (parser-state-input-string state))))
                  (content (extract-content (parser-state-input-string state)
                                            start-offset
                                            end-offset))
                  (bit-string (coerce (nreverse bits) 'string))
                  (bit-vector-value (read-from-string content)))
             (if (> digit-count 0)
                 ;; #n* case (dimensional bit vector)
                 (make-token-node :bit-vector content bit-vector-value start-pos end-pos
                                  :metadata (list :dimensions (coerce digits 'string)
                                                  :length (length bit-string)))
                 ;; #* case (simple bit vector)
                 (make-token-node :bit-vector content bit-vector-value start-pos end-pos
                                  :metadata (list :length (length bit-string)))))))

        ;; Radix literals #nR or #nr
        ((and (member next-char '(#\r #\R)))
         (read-char-safe stream) ; consume the r/R
         (advance-position state next-char)
         (when (= digit-count 0)
           (signal 'parsing-error :message "radix missing in #R"))
         (let ((radix (parse-integer (coerce digits 'string)))
               (number-digits '())
               (char (peek-char-safe stream)))
           ;; Validate radix
           (unless (<= 2 radix 36)
             (signal 'parsing-error :message (format nil "Invalid radix: ~A (must be between 2 and 36)" radix)))
           ;; Read digits valid for this radix
           (loop while (and char (digit-char-p char radix))
                 do (progn
                      (read-char-safe stream)
                      (advance-position state char)
                      (push char number-digits)
                      (setf char (peek-char-safe stream))))
           (when (null number-digits)
             (signal 'parsing-error :message "No digits found after radix specifier"))
           (let* ((end-pos (current-position state))
                  (end-offset (min (parser-state-offset state)
                                   (length (parser-state-input-string state))))
                  (content (extract-content (parser-state-input-string state)
                                            start-offset
                                            end-offset))
                  (number-string (coerce (nreverse number-digits) 'string))
                  (number-value (parse-integer number-string :radix radix)))
             (make-token-node :number content number-value start-pos end-pos
                              :metadata (list :radix radix
                                              :original-digits number-string)))))

        ;; Reader labels #= and #n=
        ((char= next-char #\=)
         (read-char-safe stream) ; consume the =
         (advance-position state #\=)
         (if (> digit-count 0)
             ;; #n= case - need to read the labeled expression
             (let* ((label-number (parse-integer (coerce digits 'string)))
                    (whitespace (collect-whitespace state))
                    (labeled-expr (parse-next-token state)))
               (when (null labeled-expr)
                 (error 'parsing-error
                        :message (format nil "EOF after reader label definition: #~D=" label-number)
                        :position start-pos))
               (let* ((end-pos (current-position state))
                      (end-offset (min (parser-state-offset state)
                                       (length (parser-state-input-string state))))
                      (content (extract-content (parser-state-input-string state)
                                                start-offset
                                                end-offset)))
                 (make-token-node :reader-label-def content label-number start-pos end-pos
                                  :metadata (list :label (coerce digits 'string))
                                  :children (remove nil (list whitespace labeled-expr)))))
             ;; #= case (error - requires digits)
             (error 'parsing-error
                    :message "Reader label definition requires digits: #[digit]="
                    :position start-pos)))

        ;; Reader references ## and #n#
        ((char= next-char #\#)
         (read-char-safe stream) ; consume the #
         (advance-position state #\#)
         (if (> digit-count 0)
             ;; #n# case
             (let* ((label-number (parse-integer (coerce digits 'string)))
                    (end-pos (current-position state))
                    (end-offset (min (parser-state-offset state)
                                     (length (parser-state-input-string state))))
                    (content (extract-content (parser-state-input-string state)
                                              start-offset
                                              end-offset)))
               (make-token-node :reader-label-ref content label-number start-pos end-pos
                                :metadata (list :label (coerce digits 'string))))
             ;; ## case (error - requires digits)
             (error 'parsing-error
                    :message "Reader reference requires digits: #[digit]#"
                    :position start-pos)))

        ;; Function reference #'
        ((char= next-char #\')
         (let ((whitespace (collect-whitespace state))
               (function-expr (parse-next-token state)))
           (when (null function-expr)
             (error 'parsing-error
                    :message "EOF after #'"
                    :position start-pos))
           (let* ((end-pos (current-position state))
                  (content (extract-content (parser-state-input-string state)
                                            start-offset
                                            (parser-state-offset state))))
             (make-token-node :function-reference content nil start-pos end-pos
                              :children (if whitespace
                                            (list whitespace function-expr)
                                            (list function-expr))))))
        ;; Uninterned symbol #:
        ((char= next-char #\:)
         (read-char-safe stream) ; consume :
         (advance-position state #\:)
         (let* ((symbol-str ""))
           (loop for char = (peek-char-safe stream)
                 while (and char
                            (not (whitespace-char-p char))
                            (not (terminating-macro-char-p char)))
                 do (progn
                      (read-char-safe stream)
                      (advance-position state char)
                      (setf symbol-str (concatenate 'string symbol-str (string char)))))
           (let* ((end-pos (current-position state))
                  (content (extract-content (parser-state-input-string state)
                                            start-offset
                                            (parser-state-offset state))))
             (make-token-node :uninterned-symbol content content start-pos end-pos))))
        ;; Read-time eval #.
        ((char= next-char #\.)
         (read-char-safe stream) ; consume the .
         (advance-position state #\.)
         (let ((whitespace (collect-whitespace state))
               (eval-expr (parse-next-token state)))
           (when (null eval-expr)
             (error 'parsing-error
                    :message "EOF after #."
                    :position start-pos))
           (let* ((end-pos (current-position state))
                  (content (extract-content (parser-state-input-string state)
                                            start-offset
                                            (parser-state-offset state))))
             (make-token-node :read-time-eval content nil start-pos end-pos
                              :children (if whitespace
                                            (list whitespace eval-expr)
                                            (list eval-expr))))))
        ;; Feature conditionals #+, #-
        ((or (char= next-char #\+) (char= next-char #\-))
         (let ((feature-type (if (char= next-char #\+) :feature-positive :feature-negative))
               (whitespace1 (collect-whitespace state))
               (feature-expr (parse-next-token state)))
           (when (null feature-expr)
             (error 'parsing-error
                    :message (format nil "EOF after #~A" next-char)
                    :position start-pos))
           (let ((whitespace2 (collect-whitespace state))
                 (conditional-expr (parse-next-token state)))
             (when (null conditional-expr)
               (error 'parsing-error
                      :message (format nil "EOF after #~A feature" next-char)
                      :position start-pos))
             (let* ((end-pos (current-position state))
                    (content (extract-content (parser-state-input-string state)
                                              start-offset
                                              (parser-state-offset state))))
               (make-token-node feature-type content nil start-pos end-pos
                                :children (remove nil (list whitespace1 feature-expr whitespace2 conditional-expr)))))))


        ;; Numeric literals #x, #X (hexadecimal), #b, #B (binary), #o, #O (octal)
        ((member next-char '(#\x #\X #\b #\B #\o #\O))
         (read-char-safe stream) ; consume the character
         (advance-position state next-char)
         (let* ((radix (case next-char
                         ((#\x #\X) 16)
                         ((#\b #\B) 2)
                         ((#\o #\O) 8)))
                (digits-str "")
                (char (peek-char-safe stream)))
           ;; Handle optional sign
           (when (and char (member char '(#\+ #\-)))
             (read-char-safe stream)
             (advance-position state char)
             (setf digits-str (concatenate 'string digits-str (string char)))
             (setf char (peek-char-safe stream)))
           ;; Read valid digits for this radix
           (loop while (and char (digit-char-p char radix))
                 do (progn
                      (read-char-safe stream)
                      (advance-position state char)
                      (setf digits-str (concatenate 'string digits-str (string char)))
                      (setf char (peek-char-safe stream))))
           ;; Check we got at least one digit (not just sign)
           (let ((digit-part (if (and (> (length digits-str) 0)
                                      (member (char digits-str 0) '(#\+ #\-)))
                                 (subseq digits-str 1)
                                 digits-str)))
             (when (zerop (length digit-part))
               (error 'parsing-error
                      :message (format nil "No digits after #~A~A" next-char digits-str)
                      :position start-pos)))
           (let* ((end-pos (current-position state))
                  (end-offset (min (parser-state-offset state)
                                   (length (parser-state-input-string state))))
                  (content (extract-content (parser-state-input-string state)
                                            start-offset
                                            end-offset))
                  (number-value (parse-integer digits-str :radix radix)))
             (make-token-node :number content number-value start-pos end-pos
                              :metadata (list :radix radix
                                              :original-digits digits-str)))))

        ;; Complex sharpsigns with following expressions - #C(...), #S(...), etc.
        ((member next-char '(#\C #\S #\A #\P #\c #\s #\a #\p))
         (read-char-safe stream) ; consume the character
         (advance-position state next-char)
         (let ((whitespace (collect-whitespace state))
               (sharpsign-expr (parse-next-token state)))
           (when (null sharpsign-expr)
             (error 'parsing-error
                    :message (format nil "EOF after #~A" next-char)
                    :position start-pos))
           (let* ((end-pos (current-position state))
                  (content (extract-content (parser-state-input-string state)
                                            start-offset
                                            (parser-state-offset state)))
                  (sharpsign-type (case next-char
                                    ((#\C #\c) :complex-number)
                                    ((#\S #\s) :structure)
                                    ((#\A #\a) :array)
                                    ((#\P #\p) :pathname))))
             (make-token-node sharpsign-type content nil start-pos end-pos
                              :children (if whitespace
                                            (list whitespace sharpsign-expr)
                                            (list sharpsign-expr))))))

        ;; Invalid digit sequence - digits followed by invalid character
        ((> digit-count 0)
         (error 'parsing-error
                :message (format nil "Invalid reader macro sequence: #~A~A" (coerce digits 'string) next-char)
                :position start-pos))

        ;; Unknown sharpsign macro - warn and treat as symbol
        (t
         ;; Silently handle unknown sharpsign macros (processing-specific extensions)
         (read-char-safe stream)  ; consume the character
         (advance-position state next-char)
         (let* ((end-pos (current-position state))
                (content (extract-content (parser-state-input-string state)
                                          start-offset
                                          (parser-state-offset state)))
                (sharpsign-char-string (string next-char)))
           (make-token-node :unknown-sharpsign content content start-pos end-pos
                            :metadata (list :sharpsign-type sharpsign-char-string))))))))

;;;; Main parser implementation

(defvar *parse-encodings* '(:utf-8 :latin1))

(defun parse-sexp-impl (input &key (encodings *parse-encodings*))
  "Main parser implementation. Returns (values tokens final-state)"
  (let ((state (make-initial-parser-state input :encodings encodings)))
    (loop
      (let ((whitespace (collect-whitespace state)))
        (when whitespace
          (push whitespace (parser-state-tokens state))))
      (let ((char (peek-char-safe (parser-state-stream state))))
        (cond
          ((null char) (return))  ; EOF
          (t
           ;; Use parse-next-token for all cases
           (let ((token (parse-next-token state)))
             (when token
               (push token (parser-state-tokens state))))))))
    (values (nreverse (parser-state-tokens state)) state)))

(defun parse (input &key (encodings *parse-encodings*))
  "Parse input string or file path into a unified node tree. Returns (values root final-state)"
  (multiple-value-bind (all-elements final-state)
      (parse-sexp-impl input :encodings encodings)
    (let ((root (make-root-node)))
      (dolist (node all-elements)
        (when node
          (add-child root node)))
      (values root final-state))))
