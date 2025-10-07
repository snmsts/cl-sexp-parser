(in-package :asd-analyzer.tests)

(defun list-asd-files (&optional (directory *default-pathname-defaults*))
  "List all .asd files in the given directory and its subdirectories"
  (directory (merge-pathnames "**/*.asd" directory)))

(defun list-asd-files-cache (&key (cache-file "asd"))
  "Load ASD file paths from cache file"
  (with-open-file (in cache-file)
    (loop for line = (read-line in nil nil)
          while line
          collect (merge-pathnames line))))
