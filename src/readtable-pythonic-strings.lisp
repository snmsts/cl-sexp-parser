(defpackage :cl-sexp-parser.readtables.pythonic-strings
  (:use :cl :cl-sexp-parser)
  (:import-from :cl-sexp-parser.readtables.standard
                #:standard-readtable)
  (:export #:pythonic-string-readtable))

(in-package :cl-sexp-parser.readtables.pythonic-strings)

;;;; Pythonic string syntax readtable implementation
;;;; Based on pythonic-string-reader by Yury Sulsky
;;;; Supports triple quotes (""") and quadruple quotes ("""") for multiline strings

(defclass pythonic-string-readtable (standard-readtable)
  ()
  (:documentation "Readtable supporting Python-style triple/quadruple quoted strings"))

(defun read-pythonic-multiline-string (state)
  "Read Python-style multiline string with triple or quadruple quotes"
  (let* ((stream (parser-state-stream state))
         (start-pos (current-position state))
         (start-offset (parser-state-offset state)))

    ;; We've already read the first quote, check for second quote
    (unless (char= #\" (peek-char-safe stream))
      ;; Not a multiline string, fall back to standard string parsing
      (return-from read-pythonic-multiline-string
        (cl-sexp-parser::read-string-literal state)))

    ;; Read second quote
    (read-char-safe stream)
    (advance-position state #\")

    ;; Check for third quote
    (unless (char= #\" (peek-char-safe stream))
      ;; Empty string case: ""
      (let* ((end-pos (current-position state))
             (content (extract-content (parser-state-input-string state)
                                       start-offset
                                       (parser-state-offset state))))
        (return-from read-pythonic-multiline-string
          (make-token-node :string content "" start-pos end-pos))))

    ;; Read third quote
    (read-char-safe stream)
    (advance-position state #\")

    ;; Check for optional fourth quote (quadruple quote mode)
    (let ((four-quote-string (when (char= #\" (peek-char-safe stream))
                               (read-char-safe stream)
                               (advance-position state #\")
                               t)))
      
      ;; Now read the string content until we find closing quotes
      (let ((content-chars '())
            (quote-count (if four-quote-string 4 3)))
        
        (loop
          (let ((char (read-char-safe stream)))
            (when (null char)
              (error 'parsing-error
                     :message (format nil "Unterminated pythonic string literal~@[ (readtable: ~A)~]"
                                      (parser-state-current-readtable state))
                     :position start-pos))
            
            (advance-position state char)
            
            ;; Check if we have enough consecutive quotes to close
            (if (char= char #\")
                (let ((consecutive-quotes 1))
                  ;; Count consecutive quotes
                  (loop while (and (char= #\" (peek-char-safe stream))
                                   (< consecutive-quotes quote-count))
                        do (read-char-safe stream)
                           (advance-position state #\")
                           (incf consecutive-quotes))
                  
                  ;; If we found enough quotes, we're done
                  (when (>= consecutive-quotes quote-count)
                    (let* ((end-pos (current-position state))
                           (raw-content (extract-content (parser-state-input-string state)
                                                         start-offset
                                                         (parser-state-offset state)))
                           (string-content (coerce (nreverse content-chars) 'string))
                           (metadata (list :pythonic t :quotes quote-count)))
                      (return-from read-pythonic-multiline-string
                        (make-token-node :pythonic-string raw-content string-content 
                                         start-pos end-pos :metadata metadata))))
                  
                  ;; Not enough quotes, add them to content
                  (dotimes (i consecutive-quotes)
                    (push #\" content-chars)))
                
                ;; Not a quote, add to content
                (push char content-chars))))))))

;; Double quote - enhanced for pythonic strings
(defmethod read-macro-character ((rt pythonic-string-readtable) (char (eql #\")) state)
  (read-pythonic-multiline-string state))

;; Register the pythonic-string readtable
(define-readtable-class ":pythonic-string-syntax" 'pythonic-string-readtable)