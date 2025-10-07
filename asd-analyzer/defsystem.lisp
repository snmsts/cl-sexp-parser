(defpackage :asd-analyzer.defsystem
  (:use :cl)
  (:import-from :asd-analyzer
                #:register-system-handler)
  (:export
   #:register-system-class-handler
   #:find-system-class-handler
   #:extract-system-info-default))


(in-package :asd-analyzer.defsystem)

;;; System name normalization utilities
(defun normalize-system-name (name)
  "Normalize system name by removing prefixes and converting to string"
  (when name
    (let ((name-str (cond
                      ((stringp name) name)
                      ((symbolp name) (symbol-name name))
                      (t (format nil "~A" name)))))
      ;; If it starts with quote, use read-from-string
      (when (and (>= (length name-str) 1)
                 (char= (char name-str 0) #\"))
        (handler-case
            (setf name-str (read-from-string name-str))
          (error ()
            ;; If read-from-string fails, keep original
            nil)))
      ;; Convert to string if it became a symbol
      (when (symbolp name-str)
        (setf name-str (symbol-name name-str)))
      ;; Remove #: prefix
      (when (and (>= (length name-str) 2)
                 (string= (subseq name-str 0 2) "#:"))
        (setf name-str (subseq name-str 2)))
      ;; Remove : prefix
      (when (and (>= (length name-str) 1)
                 (char= (char name-str 0) #\:))
        (setf name-str (subseq name-str 1)))
      name-str)))

(defun normalize-dependency-list (depends-on)
  "Recursively normalize system names in dependency list while preserving structure"
  (cond
    ((null depends-on) nil)
    ((stringp depends-on) (normalize-system-name depends-on))
    ((symbolp depends-on) (normalize-system-name depends-on))
    ((listp depends-on)
     (mapcar #'normalize-dependency-list depends-on))
    (t depends-on)))

;;; System class extension registry
(defvar *system-class-handlers* (make-hash-table :test 'equal)
  "Map from system class names to handler functions")

(defun register-system-class-handler (class-name handler-function)
  "Register a handler for a specific system class"
  (setf (gethash (string-downcase class-name) *system-class-handlers*)
        handler-function))

(defun find-system-class-handler (class-name)
  "Find handler for a system class name"
  (when class-name
    (gethash (string-downcase class-name) *system-class-handlers*)))

(defun extract-system-info-default (defsystem-form options file-path basic-info)
  "Default system information extractor with standard ASDF options"
  (declare (ignore defsystem-form file-path))
  ;; extract-system-info-default focuses on component-specific options
  ;; Basic metadata is already in basic-info from extract-system-info
  (let ((components (find-option-value options ":components" :structured t))
        (depends-on (find-option-value options ":depends-on" :structured t))
        (pathname (find-option-value options ":pathname"))
        (default-component-class (find-option-value options ":default-component-class"))
        (if-feature (find-option-value options ":if-feature" :structured t)))
    (append basic-info
            `(,@(when depends-on (list :depends-on depends-on))
              ,@(when pathname (list :pathname pathname))
              ,@(when default-component-class (list :default-component-class default-component-class))
              ,@(when if-feature (list :if-feature if-feature))
              ,@(when components (list :components components))))))

(defun format-node-content (node)
  "Format any node's content recursively"
  (cond
    ((null node)
     "")
    ((listp node)
     ;; Handle case where multiple nodes are passed as a list
     (format nil "~{~A~^ ~}" (mapcar #'format-node-content node)))
    ((typep node 'cl-sexp-parser:list-node)
     (let ((children (cl-sexp-parser:node-children node)))
       (format nil "(~{~A~^ ~})"
               (loop for i from 0 below (length children)
                     for child = (aref children i)
                     unless (or (typep child 'cl-sexp-parser:whitespace-node)
                                (typep child 'cl-sexp-parser:comment-node))
                     collect (format-node-content child)))))
    ((typep node 'cl-sexp-parser:token-node)
     (let ((value (cl-sexp-parser:node-value node)))
       (cond
         ((symbolp value)
          (let ((result (symbol-name value)))
            (if (and (arrayp result) (subtypep (array-element-type result) 'character))
                (concatenate 'string result)
                result)))
         ((stringp value) value)
         ((and (arrayp value) (subtypep (array-element-type value) 'character))
          (concatenate 'string value))
         (t (princ-to-string value)))))
    ((typep node 'cl-sexp-parser:content-node)
     (let ((value (cl-sexp-parser:node-value node)))
       (cond
         ((stringp value) value)
         ((and (arrayp value) (subtypep (array-element-type value) 'character))
          (concatenate 'string value))
         (t (princ-to-string value)))))
    (t
     (format nil "~A" node))))

(defun convert-node-to-feature-expression (node is-positive)
  "Convert a feature expression node to ASDF feature-expression format"
  (let ((content (cond
                   ((typep node 'cl-sexp-parser:token-node)
                    (case (cl-sexp-parser:node-type node)
                      (:symbol (let ((value (cl-sexp-parser:node-value-string node)))
                                 (string-upcase value)))
                      (:keyword (cl-sexp-parser:node-value node)) ; Already a keyword
                      (:pathname (cl-sexp-parser:node-value node))
                      (t (cl-sexp-parser:node-value node))))
                   ((typep node 'cl-sexp-parser:list-node)
                    (funcall 'parse-components-structure node))
                   (t node))))
    (if is-positive
        content
        `(:not ,content))))

(defun convert-feature-conditional-to-dependency (token)
  "Convert #+/- feature conditional to dependency with :if-feature"
  (let ((children (cl-sexp-parser:node-children token))
        (is-positive (eq (cl-sexp-parser:node-type token) :feature-positive)))
    ;; Extract feature-expr and dependency
    (let ((feature-expr nil)
          (dependency nil))
      (loop for i from 0 below (length children)
            for child = (aref children i)
            unless (typep child 'cl-sexp-parser:whitespace-node)
            do (if (null feature-expr)
                   (setf feature-expr child)
                   (setf dependency child)))

      (when (and feature-expr dependency)
        (let ((feature-condition (convert-node-to-feature-expression feature-expr is-positive))
              (dep-value (funcall 'parse-dependency-list dependency)))
          ;; Return as (:if-feature condition dependency)
          (list :if-feature feature-condition dep-value))))))

(defun parse-dependency-list (node)
  "Parse dependency list with feature conditionals into structured format"
  (cond
    ((null node) nil)
    ((typep node 'cl-sexp-parser:list-node)
     (let ((children (cl-sexp-parser:node-children node)))
       (loop for i from 0 below (length children)
             for child = (aref children i)
             unless (or (typep child 'cl-sexp-parser:whitespace-node)
                        (typep child 'cl-sexp-parser:comment-node))
             collect (parse-dependency-list child))))

    ((and (typep node 'cl-sexp-parser:token-node)
          (member (cl-sexp-parser:node-type node) '(:feature-positive :feature-negative)))
     ;; Convert feature conditionals to :if-feature form
     (funcall 'convert-feature-conditional-to-dependency node))

    ((typep node 'cl-sexp-parser:token-node)
     (case (cl-sexp-parser:node-type node)
       (:keyword (cl-sexp-parser:node-value-string node))
       (:string (cl-sexp-parser:node-value node))
       (:symbol (cl-sexp-parser:node-value-string node))
       (:pathname (cl-sexp-parser:node-value node))
       (t (cl-sexp-parser:node-value node))))

    (t (format-node-content node))))


(defun add-if-feature-to-component (component-node feature-condition)
  "Add :if-feature option to a component"
  (cond
    ((typep component-node 'cl-sexp-parser:list-node)
     ;; Process as list and add :if-feature
     (let ((parsed (funcall 'parse-components-structure component-node)))
       (when (and (listp parsed) (keywordp (first parsed)))
         ;; It's a component def, add :if-feature
         (append parsed (list :if-feature feature-condition)))))
    (t
     ;; Return as-is if not a proper component
     (funcall 'parse-components-structure component-node))))

(defun convert-feature-conditional-to-if-feature (token)
  "Convert #+/- feature conditional to :if-feature form"
  (let ((children (cl-sexp-parser:node-children token))
        (is-positive (eq (cl-sexp-parser:node-type token) :feature-positive)))
    ;; children contains: [whitespace1] feature-expr [whitespace2] conditional-expr
    ;; Extract feature-expr and conditional-expr
    (let ((feature-expr nil)
          (conditional-expr nil))
      (loop for i from 0 below (length children)
            for child = (aref children i)
            unless (typep child 'cl-sexp-parser:whitespace-node)
            do (if (null feature-expr)
                   (setf feature-expr child)
                   (setf conditional-expr child)))

      (when (and feature-expr conditional-expr)
        ;; Convert feature-expr to feature-expression
        (let ((feature-condition (convert-node-to-feature-expression feature-expr is-positive)))
          ;; Add :if-feature to the conditional-expr
          (add-if-feature-to-component conditional-expr feature-condition))))))

(defun parse-components-structure (node &optional (base-path ""))
  "Parse components into structured data with pathname objects for :file entries"
  (labels ((resolve-file-path (filename base)
             "Convert filename to pathname with .lisp extension"
             (let ((filename-str (cond
                                   ((and (stringp filename) (char= (char filename 0) #\:))
                                    (string-downcase (subseq filename 1))) ; Remove : prefix
                                   ((stringp filename) (string-downcase filename))
                                   (t filename))))
               (pathname (format nil "~A~A~A.lisp"
                                 base
                                 (if (string= base "") "" "/")
                                 filename-str))))

           (process-component (comp-list path-prefix)
             "Process a single component, preserving structure but converting :file paths"
             (when (and comp-list (listp comp-list) (>= (length comp-list) 2))
               (let ((comp-type (first comp-list))
                     (comp-name (second comp-list))
                     (comp-options (cddr comp-list)))
                 (case comp-type
                   (:FILE
                    ;; Convert :file entry to use pathname
                    ;; Check for :pathname option which overrides the component name
                    (let ((pathname-override (getf comp-options :pathname)))
                      (format t "DEBUG: comp-name=~S pathname-override=~S comp-options=~S~%"
                              comp-name pathname-override comp-options)
                      (list :FILE (resolve-file-path (or pathname-override comp-name) path-prefix))))
                   (:MODULE
                    ;; Process module, updating path prefix for nested components
                    (let* ((comp-name-str (cond
                                            ((and (stringp comp-name) (char= (char comp-name 0) #\:))
                                             (string-downcase (subseq comp-name 1))) ; Remove : prefix
                                            ((stringp comp-name) (string-downcase comp-name))
                                            (t comp-name)))
                           (module-components (getf comp-options :COMPONENTS)))
                      (append (list :MODULE comp-name)
                              (when module-components
                                (list :COMPONENTS
                                      (mapcar (lambda (c)
                                                (if (and (listp c) (eq (first c) :FILE) (pathnamep (second c)))
                                                    (let ((existing-path (second c)))
                                                      (list :FILE
                                                            (make-pathname
                                                             :directory (append (list :relative comp-name-str)
                                                                                (cdr (pathname-directory existing-path)))
                                                             :defaults existing-path)))
                                                    c))
                                              module-components)))
                              ;; Preserve other module options
                              (loop for (key value) on comp-options by #'cddr
                                    unless (eq key :COMPONENTS)
                                    append (list key value)))))
                   (t
                    ;; Other component types - preserve as-is
                    comp-list))))))

    (cond
      ((null node) nil)
      ((typep node 'cl-sexp-parser:list-node)
       (let ((children (cl-sexp-parser:node-children node)))
         (let ((parsed-list (loop for i from 0 below (length children)
                                  for child = (aref children i)
                                  unless (or (typep child 'cl-sexp-parser:whitespace-node)
                                             (typep child 'cl-sexp-parser:comment-node))
                                  collect (parse-components-structure child base-path))))
           ;; If this looks like a component spec, process it
           (if (and parsed-list (keywordp (first parsed-list)))
               (process-component parsed-list base-path)
               parsed-list))))

      ((and (typep node 'cl-sexp-parser:token-node)
            (member (cl-sexp-parser:node-type node) '(:feature-positive :feature-negative)))
       ;; Convert feature conditionals to :if-feature form
       (convert-feature-conditional-to-if-feature node))

      ((typep node 'cl-sexp-parser:token-node)
       (case (cl-sexp-parser:node-type node)
         (:keyword (cl-sexp-parser:node-value-string node))
         (:string (cl-sexp-parser:node-value node))
         (:symbol (cl-sexp-parser:node-value-string node))
         (:pathname (cl-sexp-parser:node-value node))
         (t (cl-sexp-parser:node-value node))))

      (t (format-node-content node)))))


(defun find-option-value (options option-key &key structured)
  "Find the value for a given option key in the options list"
  (loop for i from 0 below (1- (length options))
        when (and (typep (nth i options) 'cl-sexp-parser:token-node)
                  (eq (cl-sexp-parser:node-type (nth i options)) :keyword)
                  (let ((value (cl-sexp-parser:node-value-string (nth i options))))
                    (string-equal (string-trim ":" value) (string-trim ":" option-key))))
        return (if structured
                   (cond
                     ((string-equal option-key ":depends-on")
                      (parse-dependency-list (nth (1+ i) options)))
                     (t
                      (parse-components-structure (nth (1+ i) options))))
                   (cond
                     ((string-equal option-key ":class")
                      ;; Special handling for :class - use node-value and normalize
                      (let ((class-node (nth (1+ i) options)))
                        (when (typep class-node 'cl-sexp-parser:token-node)
                          (normalize-class-name
                           (case (cl-sexp-parser:node-type class-node)
                             ((:symbol :keyword) (cl-sexp-parser:node-value-string class-node))
                             (t (cl-sexp-parser:node-value class-node)))))))
                     (t
                      ;; Default handling - use formatted content
                      (format-node-content (nth (1+ i) options)))))))

(defun normalize-class-name (class-value)
  "Normalize ASDF system class name to canonical form"
  (when class-value
    (cond
      ((stringp class-value)
       (string-downcase (if (char= (char class-value 0) #\:)
                            (subseq class-value 1)  ; Remove : prefix
                            class-value)))
      (t
       (string-downcase (format nil "~A" class-value))))))

(defun validate-system-name (system-name file-path)
  "Validate system name and return normalized name or nil with warning"
  (cond
    ((null system-name)
     (format *error-output* "Warning: No system name found in ~A~%" file-path)
     nil)
    ((string= system-name "")
     (format *error-output* "Warning: Empty system name in ~A~%" file-path)
     nil)
    ((string= system-name "#:")
     (format *error-output* "Warning: Incomplete uninterned symbol '#:' in ~A (likely template file)~%" file-path)
     nil)
    ((< (length system-name) 1)
     (format *error-output* "Warning: Invalid system name '~A' in ~A~%" system-name file-path)
     nil)
    ;; Normalize by removing #: prefix if present
    ((and (>= (length system-name) 2)
          (string= (subseq system-name 0 2) "#:"))
     (subseq system-name 2))
    (t system-name)))

(defun extract-system-info (defsystem-form &optional file-path)
  "Extract key information from defsystem form"
  (let ((children (cl-sexp-parser:node-children defsystem-form)))
    (when (>= (length children) 2)
      (let* ((relevant-children (remove-if (lambda (child)
                                             (or (typep child 'cl-sexp-parser:whitespace-node)
                                                 (typep child 'cl-sexp-parser:comment-node)))
                                           (loop for i from 0 below (length children)
                                                 collect (aref children i))))
             (system-name (when (>= (length relevant-children) 2)
                            (let ((name-node (second relevant-children)))
                              (when (typep name-node 'cl-sexp-parser:token-node)
                                (case (cl-sexp-parser:node-type name-node)
                                  (:keyword
                                   (let ((value (cl-sexp-parser:node-value-string name-node)))
                                     (if (and (char= (char value 0) #\:))
                                         (subseq value 1)  ; Remove : prefix
                                         value))) ; :name → "NAME"
                                  (:string
                                   (let ((value (cl-sexp-parser:node-value name-node)))
                                     (cond
                                       ((stringp value) value)
                                       ((and (arrayp value) (subtypep (array-element-type value) 'character))
                                        (concatenate 'string value))
                                       (t (princ-to-string value)))))
                                  ((:symbol :uninterned-symbol)
                                   (cl-sexp-parser:node-value-string name-node))
                                  (t
                                   (let ((value (cl-sexp-parser:node-value name-node)))
                                     (cond
                                       ((and (arrayp value) (subtypep (array-element-type value) 'character))
                                        (concatenate 'string value))
                                       (t (princ-to-string value))))))))))
             (options (when (>= (length relevant-children) 2)
                        (subseq relevant-children 2))))
        (let ((validated-name (validate-system-name system-name file-path)))
          (when validated-name
            ;; Common processing: extract basic information shared by all systems
            (let* ((class (find-option-value options ":class"))
                   (description (find-option-value options ":description"))
                   (long-description (find-option-value options ":long-description"))
                   (version (find-option-value options ":version"))
                   (author (find-option-value options ":author"))
                   (maintainer (find-option-value options ":maintainer"))
                   (mailto (find-option-value options ":mailto"))
                   (licence (or (find-option-value options ":licence")
                                (find-option-value options ":license")))
                   (around-compile (find-option-value options ":around-compile"))
                   (encoding (find-option-value options ":encoding"))
                   (homepage (find-option-value options ":homepage"))
                   (bug-tracker (find-option-value options ":bug-tracker"))
                   (source-control (find-option-value options ":source-control"))
                   (serial (find-option-value options ":serial"))
                   (weakly-depends-on (find-option-value options ":weakly-depends-on" :structured t))
                   (defsystem-depends-on (find-option-value options ":defsystem-depends-on" :structured t))
                   (in-order-to (find-option-value options ":in-order-to" :structured t))
                   (perform (find-option-value options ":perform" :structured t))
                   (basic-info `(:name ,validated-name
                                 ,@(when class (list :class class))
                                 ,@(when description (list :description description))
                                 ,@(when long-description (list :long-description long-description))
                                 ,@(when version (list :version version))
                                 ,@(when author (list :author author))
                                 ,@(when maintainer (list :maintainer maintainer))
                                 ,@(when mailto (list :mailto mailto))
                                 ,@(when licence (list :licence licence))
                                 ,@(when around-compile (list :around-compile around-compile))
                                 ,@(when encoding (list :encoding encoding))
                                 ,@(when homepage (list :homepage homepage))
                                 ,@(when bug-tracker (list :bug-tracker bug-tracker))
                                 ,@(when source-control (list :source-control source-control))
                                 ,@(when serial (list :serial serial))
                                 ,@(when weakly-depends-on (list :weakly-depends-on weakly-depends-on))
                                 ,@(when defsystem-depends-on (list :defsystem-depends-on defsystem-depends-on))
                                 ,@(when in-order-to (list :in-order-to in-order-to))
                                 ,@(when perform (list :perform perform))))
                   (handler (or (and class (find-system-class-handler class))
                                'extract-system-info-default)))
              ;; Use handler with unified signature, pass through multiple values
              (let ((result (handler-case
                                (funcall handler defsystem-form options file-path basic-info)
                              (error (e)
                                (let ((error-str (format nil "~A" e)))
                                  ;; Replace newlines with spaces to keep message on one line
                                  (setf error-str (substitute #\Space #\Newline error-str))
                                  (format *error-output* "Warning: Handler for class '~A' failed in ~A: ~A~%"
                                          (or class "default") file-path error-str))
                                basic-info))))
                ;; Normalize system names in the result
                (when result
                  (let ((normalized-result (copy-list result)))
                    ;; Normalize the main system name
                    (when (getf normalized-result :name)
                      (setf (getf normalized-result :name)
                            (normalize-system-name (getf normalized-result :name))))
                    ;; Normalize dependency lists
                    (dolist (dep-key '(:depends-on :weakly-depends-on :defsystem-depends-on))
                      (when (getf normalized-result dep-key)
                        (setf (getf normalized-result dep-key)
                              (normalize-dependency-list (getf normalized-result dep-key)))))
                    normalized-result))))))))))

(register-system-handler "defsystem" 'extract-system-info)
(register-system-handler "asdf:defsystem" 'extract-system-info)
(register-system-handler "asdf/defsystem:defsystem" 'extract-system-info)
(register-system-handler "asdf/parse-defsystem:defsystem" 'extract-system-info)
