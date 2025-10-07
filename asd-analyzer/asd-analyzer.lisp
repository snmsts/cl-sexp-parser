(defpackage :asd-analyzer
  (:use :cl)
  (:export
   #:parse-asd-file
   #:register-system-handler))

(in-package :asd-analyzer)

(defvar *system-handlers* (make-hash-table :test 'equal)
  "Map from system names to handler functions")


(defun register-system-handler (class-name handler-function)
  "Register a handler for a specific system class"
  (setf (gethash (string-downcase class-name) *system-handlers*)
        handler-function))

(defun find-system-handler (class-name)
  "Find handler for a system class name"
  (gethash (string-downcase class-name) *system-handlers*))

(defun find-all-system-forms (tokens)
  "Find all defsystem forms in the token array"
  (let ((results '()))
    (labels ((search-tokens (token-array)
               (when token-array
                 (loop for token across token-array
                       do (cond
                            ((typep token 'cl-sexp-parser:list-node)
                             (let ((children (cl-sexp-parser:node-children token))
                                   handler)
                               (when (and (> (length children) 0)
                                          (typep (aref children 0) 'cl-sexp-parser:token-node)
                                          (eq (cl-sexp-parser:node-type (aref children 0)) :symbol)
                                          (setf handler (find-system-handler (cl-sexp-parser:node-value-string (aref children 0)))))
                                 (push (cons handler token) results))
                               (search-tokens children)))
                            ((and (typep token 'cl-sexp-parser:token-node)
                                  (member (cl-sexp-parser:node-type token) '(:feature-positive :feature-negative)))
                             (let ((children (cl-sexp-parser:node-children token)))
                               (loop for i from (1- (length children)) downto 0
                                     for child = (aref children i)
                                     unless (typep child 'cl-sexp-parser:whitespace-node)
                                     do (search-tokens (vector child))))))))))
      (search-tokens tokens)
      (nreverse results))))

(defun parse-defsystem-from-tokens (tokens &optional file-path)
  "Extract defsystem information from parsed tokens"
  (let ((defsystem-forms (find-all-system-forms tokens)))
    (apply #'append
           (mapcar (lambda (form)
                     (handler-case
                         (multiple-value-list (funcall (first form)
                                                       (rest form) file-path))
                       (error (e)
                         (list `(:error ,(let ((*print-readably* nil)
                                               (*print-pretty* nil))
                                           (format nil "~A" e)))))))
                   defsystem-forms))))

(defun parse-asd-file (asd-path)
  "Parse an ASD file and extract system information"
  (let ((parsed (cl-sexp-parser:parse asd-path)))
    (parse-defsystem-from-tokens (cl-sexp-parser:node-children parsed) asd-path)))
