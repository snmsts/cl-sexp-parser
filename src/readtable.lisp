(in-package :cl-sexp-parser)

;;;; Readtable system for cl-sexp-parser using generic functions

(defclass readtable-base ()
  ((name
    :initarg :name
    :reader readtable-name
    :documentation "Name identifier for this readtable")
   (case-mode
    :initarg :case-mode
    :initform :upcase
    :accessor readtable-case-mode
    :documentation "Case conversion mode (:upcase, :downcase, :preserve, :invert)")))

(defvar *readtables* (make-hash-table :test 'equal)
  "Registry of defined readtable instances")

(defun define-readtable-class (name class &key (case-mode :upcase))
  "Define a new readtable instance for the given class"
  (let ((rt (make-instance class :name name :case-mode case-mode)))
    (setf (gethash name *readtables*) rt)
    rt))

(defun find-readtable (name)
  "Find a readtable instance by name"
  (gethash name *readtables*))

(defun get-current-readtable (state)
  "Get the current readtable instance from parser state"
  (let ((name (parser-state-current-readtable state)))
    (or (find-readtable name)
        (find-readtable ":standard"))))

;;;; Generic functions for readtable dispatch

(defgeneric read-macro-character (readtable char state)
  (:documentation "Parse a macro character using the given readtable"))

(defgeneric read-dispatch-macro (readtable first-char digits second-char state)
  (:documentation "Parse a dispatch macro character sequence"))

;;;; Default methods that signal errors for undefined characters

(defmethod read-macro-character (readtable char state)
  "Default method for undefined macro characters"
  (error "Undefined macro character ~C in readtable ~A" char (readtable-name readtable)))

(defmethod read-dispatch-macro (readtable first-char digits second-char state)
  "Default method for undefined dispatch macro characters"
  (error "Undefined dispatch macro character ~C~C in readtable ~A"
         first-char second-char (readtable-name readtable)))
