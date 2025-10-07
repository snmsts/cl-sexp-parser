(defpackage :asd-analyzer.defsystem.package-inferred-system
  (:use :cl)
  (:import-from :asd-analyzer.defsystem
                #:find-option-value
                #:register-system-class-handler)
  (:export
   #:extract-package-inferred-system-info))

(in-package :asd-analyzer.defsystem.package-inferred-system)

(defun extract-package-inferred-system-info (defsystem-form options file-path basic-info)
  "Handler for :package-inferred-system class

  Package-inferred systems discover components by scanning source files
  for defpackage forms rather than explicit :components declarations."
  (declare (ignore defsystem-form))

  ;; Get options specific to package-inferred systems
  (let* ((pathname (or (find-option-value options ":pathname")
                       (getf basic-info :pathname)))
         (default-component-class (find-option-value options ":default-component-class"))
         ;; Return primary system with package-inferred-system specific metadata
         ;; For now, just return the primary system (subsystem discovery will be added later)
         (primary-system (append basic-info
                                 `(:inferred-components t
                                   :component-discovery :package-names
                                   :file-pattern ,(cond
                                                    ((and default-component-class
                                                          (search "cl-source-file.cl" (string-downcase default-component-class)))
                                                     "*.cl")
                                                    (t "*.lisp"))
                                   ,@(when pathname
                                       ;; Remove quotes from pathname string for normalization
                                       (let ((normalized-pathname (if (stringp pathname)
                                                                      (string-trim "\"" pathname)
                                                                      pathname)))
                                         (list :source-directory normalized-pathname))))))
         ;; Discover subsystems by scanning the source directory
         ;; Default to ASD directory if no :pathname specified (ASDF behavior)
         (source-directory (normalize-pathname (or pathname ".") file-path))
         (subsystems (discover-all-subsystems (getf basic-info :name) source-directory)))
    (apply #'values primary-system subsystems)))

(defun normalize-pathname (pathname file-path)
  "Convert pathname string to absolute pathname"
  (let ((clean-pathname (if (stringp pathname)
                            (string-trim "\"" pathname)
                            pathname)))
    (if (uiop:absolute-pathname-p clean-pathname)
        clean-pathname
        ;; Relative to the .asd file directory
        (merge-pathnames clean-pathname (uiop:pathname-directory-pathname file-path)))))


(defun discover-all-subsystems (primary-name source-directory)
  "Discover all subsystems by scanning source directory for .lisp files"
  (when (and source-directory (probe-file source-directory))
    (loop for lisp-file in (directory (merge-pathnames "**/*.lisp" (uiop:ensure-directory-pathname source-directory)))
          for defpackage-form = (extract-first-defpackage lisp-file)
          do (cond
               ((null defpackage-form)
                ;; Log files without defpackage
                (with-open-file (log "defpackage-missing.log" :direction :output :if-exists :append :if-does-not-exist :create)
                  (format log "NO-DEFPACKAGE: ~A~%" lisp-file)))
               ((not (package-belongs-to-primary-p defpackage-form primary-name))
                ;; Log files with defpackage that don't belong to primary
                (with-open-file (log "defpackage-mismatch.log" :direction :output :if-exists :append :if-does-not-exist :create)
                  (format log "MISMATCH: Package ~A in ~A (primary: ~A)~%"
                          (second defpackage-form) lisp-file primary-name))))
          when (and defpackage-form
                    (package-belongs-to-primary-p defpackage-form primary-name))
          collect (create-subsystem-info defpackage-form lisp-file primary-name source-directory))))

(defun extract-first-defpackage (lisp-file)
  "Extract the first defpackage form from a lisp file"
  (handler-case
      (let ((parsed (cl-sexp-parser:parse lisp-file)))
        (find-first-defpackage-in-tokens (cl-sexp-parser:node-children parsed)))
    (error (e)
      (format *error-output* "Warning: Failed to parse ~A: ~A~%" lisp-file e)
      nil)))

(defun find-first-defpackage-in-tokens (tokens)
  "Find the first defpackage form in parsed tokens"
  (loop for token across tokens
        when (and (typep token 'cl-sexp-parser:list-node)
                  (let ((children (cl-sexp-parser:node-children token)))
                    (and (> (length children) 0)
                         (typep (aref children 0) 'cl-sexp-parser:token-node)
                         (eq (cl-sexp-parser:node-type (aref children 0)) :symbol)
                         (let ((symbol-name-str (cl-sexp-parser:node-value-string (aref children 0))))
                           (member symbol-name-str
                                   '("defpackage" "define-package"
                                     "uiop:define-package" "common-lisp:defpackage"
                                     "uiop/package:define-package")
                                   :test 'string-equal)))))
        return (parse-defpackage-form token)))

(defun parse-defpackage-form (defpackage-node)
  "Parse a defpackage node into a structured form with options"
  (let ((children (cl-sexp-parser:node-children defpackage-node)))
    (when (>= (length children) 2)
      ;; Skip whitespace and find the second non-whitespace token (package name)
      (let ((non-whitespace-tokens (remove-if (lambda (child)
                                                (or (typep child 'cl-sexp-parser:whitespace-node)
                                                    (typep child 'cl-sexp-parser:comment-node)))
                                              (coerce children 'list))))
        (when (>= (length non-whitespace-tokens) 2)
          (let* ((package-name-node (second non-whitespace-tokens))  ; Skip 'defpackage', get package name
                 (package-value (when (typep package-name-node 'cl-sexp-parser:token-node)
                                  (cl-sexp-parser:node-value-string package-name-node)))
                 (options-nodes (cddr non-whitespace-tokens)))  ; Get option clauses
            (when package-value
              (let ((parsed-options (loop for option-node in options-nodes
                                          when (typep option-node 'cl-sexp-parser:list-node)
                                          collect (parse-defpackage-option option-node))))
                (list 'defpackage package-value parsed-options)))))))))

(defun parse-defpackage-option (option-node)
  "Parse a single defpackage option clause (:use (:cl :foo) etc.)"
  (let ((children (cl-sexp-parser:node-children option-node)))
    (when (> (length children) 0)
      (let ((non-whitespace-tokens (remove-if (lambda (child)
                                                (or (typep child 'cl-sexp-parser:whitespace-node)
                                                    (typep child 'cl-sexp-parser:comment-node)))
                                              (coerce children 'list))))
        (when (> (length non-whitespace-tokens) 0)
          (let ((option-keyword (first non-whitespace-tokens))
                (option-args (rest non-whitespace-tokens)))
            (when (and (typep option-keyword 'cl-sexp-parser:token-node)
                       (eq (cl-sexp-parser:node-type option-keyword) :keyword))
              (let ((keyword-str (cl-sexp-parser:node-value-string option-keyword)))
                ;; Remove : prefix if present and convert to keyword
                (cons (intern (string-upcase (if (char= (char keyword-str 0) #\:)
                                                 (subseq keyword-str 1)
                                                 keyword-str)) :keyword)
                      (mapcar #'parse-defpackage-argument option-args))))))))))

(defun parse-defpackage-argument (arg-node)
  "Parse a defpackage argument (symbol, string, or list)"
  (cond
    ((typep arg-node 'cl-sexp-parser:token-node)
     (case (cl-sexp-parser:node-type arg-node)
       ((:symbol :keyword) (cl-sexp-parser:node-value-string arg-node))
       (:string (cl-sexp-parser:node-value arg-node))
       (t (cl-sexp-parser:node-value arg-node))))
    ((typep arg-node 'cl-sexp-parser:list-node)
     (let ((children (cl-sexp-parser:node-children arg-node)))
       (loop for child across children
             unless (or (typep child 'cl-sexp-parser:whitespace-node)
                        (typep child 'cl-sexp-parser:comment-node))
             collect (parse-defpackage-argument child))))
    (t arg-node)))

(defun extract-package-dependencies (defpackage-form)
  "Extract package dependencies from defpackage form (based on ASDF implementation)"
  (when (and defpackage-form (eq (first defpackage-form) 'defpackage))
    (let ((dependencies '())
          (options (third defpackage-form)))
      (dolist (option options)
        (when (and (consp option) (keywordp (first option)))
          (case (first option)
            ((:use :mix :reexport :use-reexport :mix-reexport)
             (dolist (package-name (rest option))
               (push (normalize-package-name package-name) dependencies)))
            ((:import-from :shadowing-import-from)
             (when (rest option)
               (push (normalize-package-name (second option)) dependencies)))
            ((:local-nicknames)
             ;; Process (nickname actual-package-name) pairs
             (dolist (pair (rest option))
               (when (and (listp pair) (>= (length pair) 2))
                 (push (normalize-package-name (second pair)) dependencies)))))))
      (remove-duplicates dependencies :test #'string-equal))))

(defun normalize-package-name (package-designator)
  "Normalize a package designator to a string"
  (let ((name-str (cond
                    ((stringp package-designator) package-designator)
                    (t (string package-designator)))))
    ;; Remove : prefix if present
    (if (and (> (length name-str) 0) (char= (char name-str 0) #\:))
        (subseq name-str 1)
        name-str)))

(defun package-name-to-system-name (package-name)
  "Convert package name to ASDF system name (lowercase)"
  (string-downcase package-name))

(defun extract-package-nicknames (defpackage-form)
  "Extract nicknames from defpackage form :nicknames option"
  (when (and defpackage-form (eq (first defpackage-form) 'defpackage))
    (let ((options (third defpackage-form))
          (nicknames '()))
      (dolist (option options)
        (when (and (consp option) (eq (first option) :nicknames))
          (dolist (nickname (rest option))
            (let ((nickname-str (cond
                                  ((stringp nickname) nickname)
                                  ((symbolp nickname) (symbol-name nickname))
                                  (t (string nickname)))))
              ;; Normalize by removing #: or : prefix if present
              (let ((normalized-nickname (cond
                                           ;; Remove #: prefix
                                           ((and (>= (length nickname-str) 2)
                                                 (string= (subseq nickname-str 0 2) "#:"))
                                            (subseq nickname-str 2))
                                           ;; Remove : prefix  
                                           ((and (>= (length nickname-str) 1)
                                                 (char= (char nickname-str 0) #\:))
                                            (subseq nickname-str 1))
                                           (t nickname-str))))
                (push normalized-nickname nicknames))))))
      (nreverse nicknames))))

(defun package-belongs-to-primary-p (defpackage-form primary-name)
  "Check if the defpackage belongs to the primary system
   Checks both the main package name and any nicknames"
  (when (and defpackage-form (eq (first defpackage-form) 'defpackage))
    (let* ((package-name-raw (second defpackage-form))
           (package-name (cond
                           ((stringp package-name-raw) package-name-raw)
                           ((symbolp package-name-raw) (symbol-name package-name-raw))
                           (t (format nil "~A" package-name-raw))))
           ;; Normalize by removing quotes, #: or : prefix
           (normalized-package-name (let ((name package-name))
                                      ;; If it starts with quote, use read-from-string
                                      (when (and (>= (length name) 1)
                                                 (char= (char name 0) #\"))
                                        (handler-case
                                            (setf name (read-from-string name))
                                          (error () 
                                            ;; If read-from-string fails, keep original
                                            (setf name package-name))))
                                      ;; Convert to string if it became a symbol
                                      (when (symbolp name)
                                        (setf name (symbol-name name)))
                                      ;; Remove #: prefix
                                      (when (and (>= (length name) 2)
                                                 (string= (subseq name 0 2) "#:"))
                                        (setf name (subseq name 2)))
                                      ;; Remove : prefix  
                                      (when (and (>= (length name) 1)
                                                 (char= (char name 0) #\:))
                                        (setf name (subseq name 1)))
                                      name))
           ;; Extract nicknames from defpackage options
           (nicknames (extract-package-nicknames defpackage-form))
           ;; Collect all names to check (main name + nicknames)
           (all-names (cons normalized-package-name nicknames)))
      ;; Check if any name (main or nickname) matches the pattern
      (some (lambda (name)
              (and (string-prefix-p primary-name name)
                   (not (string-equal primary-name name))))
            all-names))))

(defun string-prefix-p (prefix string)
  "Check if string starts with prefix"
  (and (<= (length prefix) (length string))
       (string-equal prefix string :end2 (length prefix))))

(defun create-subsystem-info (defpackage-form lisp-file primary-name source-directory)
  "Create subsystem info from defpackage form with dependency extraction"
  (declare (ignore primary-name))  ; primary-name used for filtering but not in result
  (let* ((package-name (second defpackage-form))
         ;; Normalize system name by removing #: prefix if present
         (system-name (if (and (stringp package-name)
                               (>= (length package-name) 2)
                               (string= (subseq package-name 0 2) "#:"))
                          (subseq package-name 2)
                          package-name))
         (relative-path (enough-namestring lisp-file source-directory))
         (dependencies (extract-package-dependencies defpackage-form))
         (system-dependencies (mapcar #'package-name-to-system-name dependencies)))
    `(:name ,system-name
      :class "package-inferred-system"
      :components ((:cl-source-file ,(namestring relative-path)))
      :inferred-from-defpackage t
      :source-file ,(namestring lisp-file)
      ,@(when system-dependencies
          (list :depends-on system-dependencies))
      ,@(when dependencies
          (list :package-dependencies dependencies)))))

;; Register the handler when this file is loaded
(register-system-class-handler "package-inferred-system" 'extract-package-inferred-system-info)
