;;; Copies the game and the sources of all Lisp libraries, it needs, to the directory in the
;;; variable SOURCES of the environment, and their licenses to the one in LICENSES. It runs
;;; on the computer of the developer, where Quicklisp knows, where they are.

(defvar *before* (asdf:already-loaded-systems))
(ql:quickload '(:cl-raylib :cffi :usocket :bordeaux-threads) :silent t)
(let ((*standard-output* (make-broadcast-stream)))
  (asdf:load-system :the-world))

(defun library-directories (here)
  "Return the directories of everything loaded for the game, except the ones in HERE and
the ones, that belong to SBCL."
  (remove-duplicates
   (loop for name in (set-difference (asdf:already-loaded-systems) *before*
                                     :test #'string=)
         for directory = (asdf:system-source-directory name)
         when (and directory
                   (not (uiop:subpathp directory here))
                   (not (uiop:subpathp directory
                                       (truename (sb-int:sbcl-homedir-pathname)))))
           collect directory)
   :test #'equal))

(defun license-files (directory)
  "Return the files with the license in DIRECTORY. If there is none, some libraries tell it in
the README or in the definition of the system."
  (flet ((files (words)
           (remove-if-not (lambda (file)
                            (some (lambda (word)
                                    (search word (file-namestring file) :test #'char-equal))
                                  words))
                          (uiop:directory-files directory))))
    (or (files '("licen" "copying" "copyright"))
        (remove-if-not (lambda (file)
                         (let ((text (uiop:read-file-string file)))
                           (or (search "license" text :test #'char-equal)
                               (search "public domain" text :test #'char-equal))))
                       (files '("readme" ".asd"))))))

(defun copy (from to)
  "Copy the file or directory FROM to TO."
  (uiop:run-program (list "cp" "-rL"
                          (string-right-trim "/" (sb-ext:native-namestring from))
                          (sb-ext:native-namestring to))
                    :error-output t))

(let ((here (uiop:pathname-parent-directory-pathname
             (uiop:pathname-directory-pathname *load-truename*)))
      (sources (uiop:ensure-directory-pathname (uiop:getenvp "SOURCES")))
      (licenses (uiop:ensure-directory-pathname (uiop:getenvp "LICENSES"))))
  (ensure-directories-exist sources)
  (ensure-directories-exist licenses)
  (dolist (directory (library-directories here))
    (let ((name (first (last (pathname-directory directory))))
          (files (license-files directory)))
      (format t "~&~A~:[   HAS NO FILE WITH A LICENSE~;~]~%" name files)
      (copy directory sources)
      (when files
        (copy (first files) (merge-pathnames (format nil "~A.txt" name) licenses)))))
  ;; the game as it is now, but only what is needed
  (let ((game (merge-pathnames "the-world/" sources)))
    (ensure-directories-exist game)
    (dolist (file (append (uiop:directory-files here "*.lisp")
                          (uiop:directory-files here "*.asd")
                          (list (merge-pathnames "file-browser/" here))))
      (copy file game))))
