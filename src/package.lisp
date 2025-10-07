(defpackage :cl-sexp-parser
  (:use :cl)
  (:export
   ;; Classes
   #:source-position
   #:node
   #:token-node
   #:content-node
   #:nesting-node
   #:comment-node
   #:whitespace-node
   #:list-node
   #:root-node
   #:readtable-base

   ;; Error conditions
   #:parser-error
   #:parsing-error
   #:parsing-error-message
   #:parsing-error-position

   #:parse
   #:serialize

   ;; Node accessors
   #:node-start-pos
   #:node-end-pos
   #:node-children
   #:node-content
   #:node-raw-content
   #:node-type
   #:node-value
   #:node-value-string
   #:node-metadata

   ;; Position accessors
   #:source-position-line
   #:source-position-column
   #:source-position-offset

   ;; Parser state accessors (for testing)
   #:parser-state-current-readtable

   ;; Readtable system (for defining custom readtables)
   #:read-macro-character
   #:read-dispatch-macro
   #:find-readtable
   #:get-current-readtable
   #:define-readtable-class

   ;; Internal functions needed for readtable implementations
   #:make-token-node
   #:make-comment-node
   #:extract-content
   #:current-position
   #:advance-position
   #:read-char-safe
   #:peek-char-safe
   #:parser-state-stream
   #:parser-state-offset
   #:parser-state-column
   #:parser-state-input-string
   
   #:make-source-position
   #:source-position-line
   #:source-position-column
   #:source-position-offset

   ;; Character classification functions
   #:whitespace-char-p
   #:terminating-macro-char-p
   #:symbol-char-p
   #:single-escape-char-p
   #:multiple-escape-char-p
   #:non-terminating-macro-char-p

   ;; Parser functions for readtable implementations
   #:read-symbol-or-number
   #:collect-whitespace
   #:parse-next-token-with-readtable

   ;; For test purposes - keep all functions exported for flexibility
   #:make-initial-parser-state
   #:parse-next-token
   #:parse-next-token-old)
  (:documentation "S-expression parser for Common Lisp"))
