(defpackage :asd-analyzer.parser-runner
  (:use :cl)
  (:import-from :asd-analyzer
                #:parse-asd-file)
  (:import-from :asd-analyzer.tests
                #:list-asd-files-cache)
  (:export #:test-parser
           #:test-parser-all))

(in-package :asd-analyzer.parser-runner)

(defvar *test-asd* "downloads/1am-20141106-git/1am.asd"
  "Default test ASD file path")

(defun test-parser (&optional (file (or (uiop:getenv "FILE") *test-asd*)))
  "Test the parser with the given file"
  (if (not (probe-file file))
      (format t "file ~A not found~%" file)
      (let ((start-time (get-internal-real-time)))
        (handler-case
            (let* ((systems (asd-analyzer:parse-asd-file (make-pathname :defaults file)))
                   (total-parse-time (/ (- (get-internal-real-time) start-time) 
                                        (float internal-time-units-per-second)))
                   (parse-time-per-system (if systems 
                                              (/ total-parse-time (length systems))
                                              total-parse-time)))
              (if systems
                  (dolist (system systems)
                    (if (and (listp system) (getf system :error))
                        (sexpl:out `(:file ,file :status :error :error ,(getf system :error) :parse-time ,parse-time-per-system))
                        (sexpl:out `(:file ,file :status :success :data ,system :parse-time ,parse-time-per-system))))
                  (sexpl:out `(:file ,file :status :error :error "No systems found" :parse-time ,parse-time-per-system)))
              systems)
          (cl-sexp-parser:parsing-error (e)
            (let ((parse-time (/ (- (get-internal-real-time) start-time) 
                                 (float internal-time-units-per-second))))
              (sexpl:out `(:file ,file :status :parse-error :error ,(format nil "~A" e) :parse-time ,parse-time)))
            :parse-error)
          (error (e)
            (let ((parse-time (/ (- (get-internal-real-time) start-time) 
                                 (float internal-time-units-per-second))))
              (format t "~&ERROR DETAILS:~%  Error: ~A~%  Type: ~A~%" e (type-of e))
              (sexpl:out `(:file ,file :status :error :error ,(format nil "~A" e) :parse-time ,parse-time)))
            :error)))))

(defun test-parser-all ()
  "Test parser against all cached ASD files with progress reporting"
  (loop with files = (list-asd-files-cache)
        with total = (length files)
        with start-time = (get-universal-time)
        with systems-success = 0
        with systems-errors = 0
        for count from 1
        for file in files
        for result = (test-parser file)
        do (case result
             (:parse-error (incf systems-errors))
             (:error (incf systems-errors))
             (t 
              ;; Count successful and error systems in the result
              (if (listp result)
                  (if (null result)
                      ;; Empty list means "No systems found" error was output
                      (incf systems-errors)
                      ;; Process each system in the list
                      (dolist (system result)
                        (if (and (listp system) (getf system :error))
                            (incf systems-errors)
                            (incf systems-success))))
                  ;; Unexpected result type
                  (incf systems-errors))))
           (when (zerop (mod count 100))
             (let* ((elapsed (- (get-universal-time) start-time))
                    (rate (if (> elapsed 0) (/ count elapsed) 0))
                    (eta (if (> rate 0) (round (/ (- total count) rate)) 0)))
               (format *error-output* "Progress: ~D/~D (~,1F%) | Systems: S:~D E:~D | ~Ds elapsed | ETA: ~Ds~%" 
                       count total (* 100.0 (/ count total)) systems-success systems-errors elapsed eta)
               (force-output *error-output*)))
        finally
           (let ((elapsed (- (get-universal-time) start-time)))
             (format *error-output* "Completed: ~D/~D (100.0%) | Systems: S:~D E:~D | Total time: ~Ds~%" 
                     total total systems-success systems-errors elapsed)
             (force-output *error-output*))))