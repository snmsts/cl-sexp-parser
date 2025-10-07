(defpackage :asd-analyzer.parse-components
  (:use :cl)
  (:import-from :asd-analyzer
                #:parse-asd-file)
  (:import-from :asd-analyzer.tests
                #:list-asd-files-cache)
  (:import-from :cl-sexp-parser
                #:parse)
  (:export #:parse-components-all
           #:debug-component-structures
           #:extract-component-files))

(in-package :asd-analyzer.parse-components)

(defun package-inferred-system-p (system)
  "Check if system uses package-inferred-system class"
  (when (listp system)
    (let ((class (getf system :class)))
      (or (and (stringp class) (string-equal class "package-inferred-system"))
          (and (symbolp class) (string-equal (symbol-name class) "PACKAGE-INFERRED-SYSTEM"))))))

(defun make-file-path (name path-prefix &optional add-extension)
  "Create a file path with optional prefix and .lisp extension"
  (let ((base-path (if path-prefix
                       (concatenate 'string path-prefix "/" name)
                       name)))
    (if add-extension
        (concatenate 'string base-path ".lisp")
        base-path)))

(defun normalize-name (name)
  "Convert name to string, handling both strings and symbols, removing package prefixes"
  (if (stringp name)
      name
      (let ((symbol-name (symbol-name name)))
        (string-downcase
         (if (and (> (length symbol-name) 0)
                  (char= (char symbol-name 0) #\:))
             (subseq symbol-name 1)
             symbol-name)))))

(defun extract-string-file (name rest-comp path-prefix)
  "Handle (:file \"name\") string format with :pathname option support"
  (let* ((pathname-override (second (member ":pathname" rest-comp :test #'string-equal)))
         (base-name (if (and (stringp name) (> (length name) 0) (char= (char name 0) #\:))
                        (subseq name 1)
                        name))
         (filename (or pathname-override base-name)))
    (list (make-file-path filename path-prefix t))))

(defun extract-string-module (name rest-comp path-prefix extract-fn)
  "Handle (:module \"name\" :components ...) string format"
  (let ((children (second (member ":components" rest-comp :test #'string-equal)))
        (module-pathname (second (member ":pathname" rest-comp :test #'string-equal)))
        (module-name (if (and (stringp name) (> (length name) 0) (char= (char name 0) #\:))
                         (subseq name 1)
                         name)))
    (if children
        (let ((actual-path (cond
                             ;; If :pathname is explicitly specified, use it
                             (module-pathname (if (string= module-pathname "")
                                                  path-prefix  ; empty pathname means current directory
                                                  (make-file-path module-pathname path-prefix)))
                             ;; Otherwise use the module name
                             (t (make-file-path module-name path-prefix)))))
          (funcall extract-fn children actual-path))
        '()))) 

(defun extract-symbol-file (name rest-comp path-prefix)
  "Handle (:file name) symbol format with :pathname option support"
  (let* ((pathname-override (getf rest-comp :pathname))
         (filename (normalize-name (or pathname-override name))))
    (list (make-file-path filename path-prefix t))))

(defun extract-symbol-module (name rest-comp path-prefix extract-fn)
  "Handle (:module name :components ...) symbol format"
  (let ((children (getf rest-comp :components))
        (module-pathname (getf rest-comp :pathname))
        (module-name (normalize-name name)))
    (if children
        (let ((actual-path (cond
                             ;; If :pathname is explicitly specified, use it
                             (module-pathname (if (string= module-pathname "")
                                                  path-prefix  ; empty pathname means current directory
                                                  (make-file-path module-pathname path-prefix)))
                             ;; Otherwise use the module name
                             (t (make-file-path module-name path-prefix)))))
          (funcall extract-fn children actual-path))
        '())))

(defun extract-component-files (system)
  "Extract file paths from system components, excluding package-inferred-system files"
  (when (and (listp system) 
             (not (package-inferred-system-p system)))
    (let ((components (getf system :components)))
      (when components
        (labels ((extract-files (comp-list &optional path-prefix)
                   (mapcan (lambda (comp)
                             (cond
                               ;; String component
                               ((stringp comp)
                                (list (make-file-path comp path-prefix)))
                               ;; List component
                               ((listp comp)
                                (let ((type (first comp))
                                      (name (second comp))
                                      (rest-comp (cddr comp)))
                                  (cond
                                    ;; String format
                                    ((and (stringp type) (string-equal type ":file") (stringp name))
                                     (extract-string-file name rest-comp path-prefix))
                                    ((and (stringp type) (string-equal type ":module") (stringp name))
                                     (extract-string-module name rest-comp path-prefix #'extract-files))
                                    ;; Symbol format
                                    ((and (keywordp type) (eq type :file))
                                     (extract-symbol-file name rest-comp path-prefix))
                                    ((and (keywordp type) (eq type :module))
                                     (extract-symbol-module name rest-comp path-prefix #'extract-files))
                                    ;; Legacy fallback
                                    (t
                                     (let ((pathname (getf comp :pathname))
                                           (children (getf comp :components)))
                                       (cond
                                         (pathname (list (make-file-path pathname path-prefix)))
                                         (children (extract-files children path-prefix))
                                         (t '())))))))
                               (t '())))
                           comp-list)))
          (remove-duplicates (extract-files components) :test #'string-equal))))))

(defun parse-component-file (file-path)
  "Parse a component file using cl-sexp-parser"
  (handler-case
      (when (and file-path (probe-file file-path))
        (parse file-path))
    (error (e)
      (format *error-output* "Warning: Failed to parse ~A: ~A~%" file-path e)
      nil)))

(defun parse-components-for-system (asd-file system)
  "Parse all component files for a given system"
  (let ((component-files (extract-component-files system))
        (asd-dir (directory-namestring asd-file))
        (system-pathname (getf system :pathname)))
    (when component-files
      (let ((base-dir (if system-pathname
                          (progn
                            ;; Warn about read-time evaluation patterns
                            (and (stringp system-pathname)
                                 (>= (length system-pathname) 2)
                                 (string= (subseq system-pathname 0 2) "#.")
                                 (format *error-output*
                                         "Warning: Read-time evaluation pathname not supported: ~A in system ~A~%"
                                         system-pathname (getf system :name)))
                            (merge-pathnames (uiop:ensure-directory-pathname system-pathname) asd-dir))
                          asd-dir)))
        (dolist (comp-file component-files)
          (let* ((full-path (merge-pathnames comp-file base-dir))
                 (parsed (parse-component-file full-path)))
            (unless parsed
              (format t "FAILED: ~A -> ~A~%" (getf system :name) comp-file))))))))

(defun parse-components-all ()
  "Parse component files for all systems, similar to output-systems-txt-all"
  (format t "# Parsing component files for all systems~%")
  (loop with files = (list-asd-files-cache)
        with total = (length files)
        with start-time = (get-universal-time)
        with systems-with-components = 0
        with total-component-files = 0
        for count from 1
        for file in files
        do (handler-case
               (let ((systems (parse-asd-file (make-pathname :defaults file))))
                 (when systems
                   (dolist (system systems)
                     (unless (and (listp system) (getf system :error))
                       (let ((component-files (extract-component-files system)))
                         (when component-files
                           (incf systems-with-components)
                           (parse-components-for-system file system)
                           (incf total-component-files (length component-files))))))))
             (error (e)
               ;; Skip files that can't be parsed
               (declare (ignore e))))
           (when (zerop (mod count 500))
             (let* ((elapsed (- (get-universal-time) start-time))
                    (rate (if (> elapsed 0) (/ count elapsed) 0))
                    (eta (if (> rate 0) (round (/ (- total count) rate)) 0)))
               (format *error-output* "Progress: ~D/~D (~,1F%) | Systems with components: ~D | Component files: ~D | ~Ds elapsed | ETA: ~Ds~%"
                       count total (* 100.0 (/ count total)) systems-with-components total-component-files elapsed eta)
               (force-output *error-output*)))
        finally
           (let ((elapsed (- (get-universal-time) start-time)))
             (format *error-output* "Completed: ~D/~D (100.0%) | Systems with components: ~D | Total component files parsed: ~D | Total time: ~Ds~%"
                     total total systems-with-components total-component-files elapsed)
             (force-output *error-output*))))

(defun debug-component-structures ()
  "Debug first 20 systems to see their component structures"
  (loop with count = 0
        with files = (list-asd-files-cache)
        for file in files
        while (< count 20)
        do (handler-case
               (let ((systems (parse-asd-file (make-pathname :defaults file))))
                 (when systems
                   (dolist (system systems)
                     (unless (and (listp system) (getf system :error))
                       (let ((components (getf system :components))
                             (system-name (getf system :name))
                             (system-class (getf system :class)))
                         (when components
                           (incf count)
                           (let ((extracted (extract-component-files system)))
                             (format t "System ~D: ~A -> ~{~A~^, ~}~%"
                                     count system-name extracted))
                           ;; Debug access/test specifically
                           (when (string-equal system-name "access/test")
                             (format t "DEBUG access/test components: ~A~%" components))
                           (when (>= count 20) (return-from debug-component-structures))))))))
             (error (e)
               (format t "Error parsing ~A: ~A~%" file e)))))

;; Usage:
;; (debug-component-structures)
;; (parse-components-all)
