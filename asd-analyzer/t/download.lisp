(in-package :asd-analyzer.tests)

(defvar *release-uri* "http://beta.quicklisp.org/dist/quicklisp/2025-06-22/releases.txt")
(defvar *content* nil)

(defun content ()
  (or *content*
      (setf *content* (dex:get *release-uri*)))
  (uiop:split-string *content* :separator '(#\NewLine)))

(defun content-body ()
  (loop for line in (remove "" (content) :test 'equal)
        unless (eql #\# (aref line 0))
        collect (uiop:split-string line)))

(defun extract-uri (&optional (content (content-body)))
  (loop for columns in content
        collect (second columns)))

(defun fetch-list (list &key (download-dir "downloads/"))
  "Download files from list to specified directory"
  (ensure-directories-exist (pathname download-dir))
  (loop for line in list
        for url = (second line)
        for size = (third line)
        for md5 = (fourth line)
        for filename = (file-namestring url)
        for file = (merge-pathnames filename download-dir)
        do (if (probe-file file)
               (format t "skip:~A size:~A md5:~A~%"
                       file
                       (equal size (format nil "~A" (with-open-file (in file) (file-length in))))
                       (equalp md5
                               (format nil "~{~2,'0x~}" (coerce (sb-md5:md5sum-file file) 'list))))
               (progn
                 (format t "download:~A -> ~A~%" url file)
                 (dex:fetch url file)
                 (sleep 5)))))

(defun download ()
  (fetch-list (content-body)))
