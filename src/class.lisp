(in-package :cl-sexp-parser)

(defclass source-position ()
  ((line :initarg :line :reader source-position-line :type fixnum)
   (column :initarg :column :reader source-position-column :type fixnum)
   (offset :initarg :offset :reader source-position-offset :type fixnum))
  (:documentation "Position information in source code"))

(defclass node ()
  ((start-pos :initarg :start-pos :reader node-start-pos :type source-position)
   (end-pos :initarg :end-pos :reader node-end-pos :type source-position))
  (:documentation "Base class for all parsed elements"))

(defclass content-node (node)
  ((content :initarg :content :reader node-raw-content :type string))
  (:documentation "Base class for nodes that have textual content"))

(defclass nesting-node (node)
  ((children :initform (make-array 0 :fill-pointer 0 :adjustable t) :accessor node-children))
  (:documentation "Node that can contain child nodes"))

(defclass token-node (content-node nesting-node)
  ((type :initarg :type :reader node-type)
   (value :initarg :value :reader node-value)
   (metadata :initarg :metadata :initform nil :accessor node-metadata))
  (:documentation "Actual Lisp tokens (symbols, numbers, strings, etc.)"))

(defclass comment-node (content-node)
  ((comment-type :initarg :comment-type :reader node-type)) ; :line or :block
  (:documentation "Comments (both line and block)"))

(defclass whitespace-node (content-node)
  ()
  (:documentation "Whitespace (spaces, tabs, newlines)"))

;; Method for whitespace-node compatibility
(defmethod node-type ((node whitespace-node))
  :whitespace)

(defclass list-node (nesting-node)
  ()
  (:documentation "Parenthesized expressions containing child elements"))

;; Method for list-node compatibility
(defmethod node-type ((node list-node))
  :list)

(defclass root-node (nesting-node)
  ()
  (:documentation "Root of the parse tree"))

;; Print methods for debugging
(defmethod print-object ((pos source-position) stream)
  (print-unreadable-object (pos stream :type t :identity nil)
    (format stream "line:~A column:~A offset:~A"
            (source-position-line pos)
            (source-position-column pos)
            (source-position-offset pos))))

(defmethod print-object ((node token-node) stream)
  (print-unreadable-object (node stream :type t :identity nil)
    (format stream "~A ~S" (node-type node) (node-raw-content node))))

(defmethod print-object ((node comment-node) stream)
  (print-unreadable-object (node stream :type t :identity nil)
    (format stream "~A ~S" (node-type node) (node-raw-content node))))

(defmethod print-object ((node whitespace-node) stream)
  (print-unreadable-object (node stream :type t :identity nil)
    (format stream "~S" (node-raw-content node))))

(defmethod print-object ((node list-node) stream)
  (print-unreadable-object (node stream :type t :identity nil)
    (format stream "~A children" (length (node-children node)))))

;; Content API - meaningful content extraction
(defgeneric node-content (node)
  (:documentation "Extract the meaningful/semantic content from a node"))

(defmethod node-content ((node token-node))
  "For token nodes, return the parsed value"
  (node-value node))

(defmethod node-content ((node comment-node))
  "For comment nodes, return the raw content as-is"
  (node-raw-content node))

(defmethod node-content ((node whitespace-node))
  "For whitespace nodes, return a symbol that prints as space"
  :|  |)

(defmethod node-content ((node list-node))
  "For list nodes, return a list of child contents"
  (map 'list #'node-content (node-children node)))

(defmethod node-content ((node root-node))
  "For root nodes, return a list of child contents"
  (map 'list #'node-content (node-children node)))

;; Node value API with lazy evaluation
(defgeneric node-value-string (node)
  (:documentation "Get the string representation suitable for read-from-string"))

(defmethod node-value-string ((node token-node))
  "Default implementation: return raw content"
  (node-raw-content node))

(defmethod node-value ((node token-node))
  "Get the Lisp object value by parsing the string representation"
  (let ((current-value (slot-value node 'value))
        (node-type (node-type node))
        (raw-content (node-raw-content node)))
    (if (and (stringp current-value)
             (not (member node-type '(:string :read-time-eval))))
        ;; Value is string but node type is not :string, recompute
        (handler-case
            (read-from-string (node-value-string node))
          (error () (node-raw-content node)))
        ;; Use current value (either nil, non-string, or string for :string type)
        (or current-value
            (if (eq node-type :read-time-eval)
                ;; For read-time-eval, return raw content without evaluation
                (node-raw-content node)
                (handler-case
                    (read-from-string (node-value-string node))
                  (error () (node-raw-content node))))))))

;; Methods for non-token nodes that might be accessed by accident
(defmethod node-value ((node comment-node))
  "Comments don't have semantic values, return raw content"
  (node-raw-content node))

(defmethod node-value ((node whitespace-node))
  "Whitespace doesn't have semantic values, return raw content"
  (node-raw-content node))

;;;; Constructor functions

(defun make-token-node (type content value start-pos end-pos &key children metadata)
  "Create a token node with given type, content, value, and position"
  (let ((node (make-instance 'token-node
                             :type type
                             :content content
                             :value value
                             :start-pos start-pos
                             :end-pos end-pos
                             :metadata metadata)))
    (when children
      (dolist (child children)
        (add-child node child)))
    node))

;;;; Error conditions

(define-condition parser-error (error)
  ()
  (:documentation "Base class for all parser errors"))

(define-condition parsing-error (parser-error)
  ((message :initarg :message :reader parsing-error-message :type string)
   (position :initarg :position :reader parsing-error-position :type source-position))
  (:report (lambda (condition stream)
             (format stream "Parsing error at ~A: ~A"
                     (parsing-error-position condition)
                     (parsing-error-message condition))))
  (:documentation "Error during parsing process"))

;; Helper functions
(defun make-source-position (line column offset)
  "Create a source position object"
  (make-instance 'source-position :line line :column column :offset offset))


(defun make-comment-node (content comment-type start-pos end-pos)
  (make-instance 'comment-node
                 :content content :comment-type comment-type
                 :start-pos start-pos :end-pos end-pos))

(defun make-whitespace-node (content start-pos end-pos)
  (make-instance 'whitespace-node
                 :content content
                 :start-pos start-pos :end-pos end-pos))

(defun make-list-node (start-pos end-pos)
  (make-instance 'list-node
                 :start-pos start-pos :end-pos end-pos))

(defun make-root-node ()
  (make-instance 'root-node
                 :start-pos (make-instance 'source-position :line 1 :column 0 :offset 0)
                 :end-pos (make-instance 'source-position :line 1 :column 0 :offset 0)))

(defun add-child (parent child)
  "Add a child node to a nesting node"
  (vector-push-extend child (node-children parent))
  child)

;; Serialization functions
(defgeneric serialize (node &optional stream)
  (:documentation "Serialize a node back to its original text representation"))

(defmethod serialize ((node content-node) &optional stream)
  "Serialize content nodes by returning their content"
  (if stream
      (write-string (node-raw-content node) stream)
      (node-raw-content node)))

(defmethod serialize ((node nesting-node) &optional stream)
  "Serialize nesting nodes by serializing all children"
  (if stream
      (loop for child across (node-children node)
            do (serialize child stream))
      (with-output-to-string (s)
        (loop for child across (node-children node)
              do (serialize child s)))))

(defmethod serialize ((node list-node) &optional stream)
  "Serialize list nodes with parentheses"
  (if stream
      (progn
        (write-char #\( stream)
        (loop for child across (node-children node)
              do (serialize child stream))
        (write-char #\) stream))
      (with-output-to-string (s)
        (write-char #\( s)
        (loop for child across (node-children node)
              do (serialize child s))
        (write-char #\) s))))
