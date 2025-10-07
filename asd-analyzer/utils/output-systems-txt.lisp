(defpackage :asd-analyzer.output-systems
  (:use :cl)
  (:import-from :asd-analyzer
                #:parse-asd-file)
  (:import-from :asd-analyzer.tests
                #:list-asd-files-cache)
  (:export #:output-systems-txt-all
           #:convert-result-to-systems))

(in-package :asd-analyzer.output-systems)

(defun extract-project-name (file-path)
  "Extract project name from ASD file path"
  (let* ((filename (file-namestring file-path))
         (basename (pathname-name filename)))
    ;; Remove version suffixes like "-20141106-git"
    (let ((dash-pos (search "-20" basename)))
      (if dash-pos
          (subseq basename 0 dash-pos)
          basename))))

(defun extract-asd-filename (file-path)
  "Extract ASD filename from path"
  (file-namestring file-path))

(defun normalize-dependencies (depends-on)
  "Normalize dependency list to flat string list"
  (when (and depends-on (listp depends-on))
    (labels ((extract-deps (item)
               (cond
                 ((stringp item) (list item))
                 ((and (listp item) (stringp (first item)))
                  (list (first item)))  ; Take first element of lists like ("test-op" ...)
                 ((listp item)
                  (mapcan #'extract-deps item))
                 (t '()))))
      (remove-duplicates
       (sort (mapcan #'extract-deps depends-on) #'string<)
       :test #'string-equal))))

(defun convert-result-entry (entry)
  "Convert a single result entry to systems.txt format"
  (when (and (getf entry :status)
             (eq (getf entry :status) :success)
             (getf entry :data))
    (let* ((file-path (getf entry :file))
           (data (getf entry :data))
           (project-name (extract-project-name file-path))
           (asd-filename (extract-asd-filename file-path))
           (system-name (getf data :name))
           (depends-on (getf data :depends-on))
           (normalized-deps (normalize-dependencies depends-on)))
      (when system-name
        (format nil "~A ~A ~A~@[ ~{~A~^ ~}~]"
                project-name
                (pathname-name asd-filename)  ; Remove .asd extension
                system-name
                normalized-deps)))))

(defun convert-result-to-systems (result-file output-file)
  "Convert result file to systems.txt format"
  (with-open-file (out output-file
                       :direction :output
                       :if-exists :supersede
                       :if-does-not-exist :create)
    (format out "# project system-file system-name [dependency1..dependencyN]~%")
    (with-open-file (in result-file :direction :input)
      (loop for line = (read-line in nil nil)
            while line
            for entry = (ignore-errors (read-from-string line))
            for converted = (when entry (convert-result-entry entry))
            when converted
            do (format out "~A~%" converted)))))

(defun output-system-to-stdout (file system)
  "Output single system to systems.txt format on stdout"
  (let* ((project-name (extract-project-name file))
         (asd-filename (extract-asd-filename file))
         (system-name (getf system :name))
         (depends-on (getf system :depends-on))
         (normalized-deps (normalize-dependencies depends-on)))
    (when system-name
      (format t "~A ~A ~A~@[ ~{~A~^ ~}~]~%"
              project-name
              (pathname-name asd-filename)  ; Remove .asd extension
              system-name
              normalized-deps))))

(defun output-systems-txt-all ()
  "Generate systems.txt using test-parser-all pattern to stdout"
  (format t "# project system-file system-name [dependency1..dependencyN]~%")
  (loop with files = (list-asd-files-cache)
        with total = (length files)
        with start-time = (get-universal-time)
        with systems-output = 0
        for count from 1
        for file in files
        do (handler-case
               (let ((systems (asd-analyzer:parse-asd-file (make-pathname :defaults file))))
                 (when systems
                   (dolist (system systems)
                     (unless (and (listp system) (getf system :error))
                       (output-system-to-stdout file system)
                       (incf systems-output)))))
             (error (e)
               ;; Skip files that can't be parsed
               (declare (ignore e))))
           (when (zerop (mod count 100))
             (let* ((elapsed (- (get-universal-time) start-time))
                    (rate (if (> elapsed 0) (/ count elapsed) 0))
                    (eta (if (> rate 0) (round (/ (- total count) rate)) 0)))
               (format *error-output* "Progress: ~D/~D (~,1F%) | Systems output: ~D | ~Ds elapsed | ETA: ~Ds~%"
                       count total (* 100.0 (/ count total)) systems-output elapsed eta)
               (force-output *error-output*)))
        finally
           (let ((elapsed (- (get-universal-time) start-time)))
             (format *error-output* "Completed: ~D/~D (100.0%) | Total systems output: ~D | Total time: ~Ds~%"
                     total total systems-output elapsed)
             (force-output *error-output*))))

;; Usage examples:
;; (output-systems-txt-all)
;; (convert-result-to-systems "result" "test-data/systems-new.txt")
