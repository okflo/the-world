(in-package :cl-user)

(defpackage :net.diesenbacher.file-browser-tests
  (:use :cl)
  (:nicknames :file-browser-tests)
  (:import-from :parachute #:define-test #:true #:false #:is)
  (:import-from :file-browser
                #:+rows+ #:+name-length+
                #:ends-with-p #:directory-name #:parent-directory
                #:directory-entries #:make-browser #:go-to #:scroll #:shown-entries
                #:click-entry #:type-character #:delete-character #:full-name
                #:file-there-p #:problem #:confirm-text #:attempt #:areas
                #:inside-p #:entry-at #:fit-text #:place #:entries #:first-row
                #:file-name #:message #:native-path #:native-name
                #:+windows-p+))

(in-package :file-browser-tests)

;;; Only what doesn't need a window.

(defun call-with-files (function names)
  "Call FUNCTION with the name of a new directory, that contains NAMES. Those with a
slash at the end are directories. It is removed afterwards."
  (let* ((name (format nil "~Afile-browser-~36R/"
                       (native-name (uiop:temporary-directory))
                       (random (expt 36 10) (make-random-state t)))))
    (flet ((path (part) (native-path (format nil "~A~A" name part))))
      (ensure-directories-exist (path ""))
      (unwind-protect
           (progn
             (dolist (part names)
               (ensure-directories-exist (path part))
               (unless (ends-with-p "/" part)
                 (with-open-file (out (path part) :direction :output)
                   (print 1 out))))
             (funcall function (directory-name name)))
        (uiop:delete-directory-tree (path "") :validate t)))))

(defmacro with-files ((directory &rest names) &body body)
  "Evaluate BODY, while DIRECTORY is the name of a new one with NAMES in it."
  `(call-with-files (lambda (,directory) ,@body) (list ,@names)))

(define-test file-browser)

(define-test names
  :parent file-browser
  (true (ends-with-p ".world" "a.WORLD"))
  (false (ends-with-p ".world" "world"))
  (is string= "/home/" (parent-directory "/home/ada/"))
  (is string= "/" (parent-directory "/home/"))
  (let ((+windows-p+ nil))
    (is eq nil (parent-directory "/")))
  (is string= (directory-name (user-homedir-pathname))
      (directory-name "/there/is/no/such/directory")))

(define-test listing
  :parent file-browser
  ;; Windows allows less
  (let* ((strange (if +windows-p+ "od d [1]/" "od*d [1]/"))
         (inner (format nil "~Ainner.world" strange)))
    (with-files (directory "b.world" "A.world" "text.txt" ".hidden.world" "z/" "Games/"
                           ".git/" strange inner)
      (is equal (list "../" "Games/" strange "z/" "A.world" "b.world")
          (directory-entries directory "world"))
      (is equal (list "../" "Games/" strange "z/" "A.world" "b.world" "text.txt")
          (directory-entries directory))
      (is equal '("../" "inner.world")
          (directory-entries (format nil "~A~A" directory strange) "world")
          "Strange names are possible")
      (unless +windows-p+
        (sb-ext:run-program "/bin/ln" (list "-s" (format nil "~Az" directory)
                                            (format nil "~Alink" directory)))
        (true (member "link/" (directory-entries directory "world") :test #'string=)
              "A link to a directory is one, too")
        (delete-file (native-path (format nil "~Alink" directory))))))
  (is equal '("../") (directory-entries "/there/is/nothing/")))

(define-test windows
  :parent file-browser
  (let ((+windows-p+ t))
    (is string= "C:/" (parent-directory "C:/games/"))
    (is string= "" (parent-directory "C:/") "All drives are above one")
    (is eq nil (parent-directory ""))
    (let ((browser (make-browser :save :type "world")))
      (go-to browser "")
      (is string= "Please choose a drive" (problem browser))
      (click-entry browser "C:/")
      (is string= "C:/" (place browser))
      (loop for letter across "a\\b:c*/d"
            do (type-character browser (char-code letter)))
      (is string= "abcd" (file-name browser))
      (is string= "C:/abcd.world" (full-name browser))))
  ;; the real ones
  (when (member :win32 *features*)
    (true (member "C:/" (directory-entries "") :test #'string=))
    (false (find #\\ (directory-name (user-homedir-pathname))))))

(define-test choosing
  :parent file-browser
  (with-files (directory "old.world" "games/" "games/new.world")
    (let ((browser (make-browser :load :type "world" :directory directory)))
      (is string= directory (place browser))
      (true (problem browser) "There is no name yet")
      (click-entry browser "games/")
      (is equal '("../" "new.world") (entries browser))
      (click-entry browser "new.world")
      (is string= (format nil "~Agames/new.world" directory) (full-name browser))
      (false (problem browser))
      (click-entry browser "../")
      (is string= directory (place browser))
      (is string= "There is no such file" (problem browser))
      (is string= "Load" (confirm-text browser)))))

(define-test typing
  :parent file-browser
  (with-files (directory "old.world")
    (let ((browser (make-browser :save :type "world" :directory directory)))
      (flet ((enter (text)
               (loop for letter across text
                     do (type-character browser (char-code letter)))))
        (enter "o/ld")
        (is string= "old" (file-name browser) "No slashes")
        (is string= (format nil "~Aold.world" directory) (full-name browser))
        (is string= "Overwrite" (confirm-text browser))
        (delete-character browser)
        (is string= "Save" (confirm-text browser))
        (enter "d.world")
        (is string= (format nil "~Aold.world" directory) (full-name browser)
            "The type isn't added twice")
        (loop repeat 100 do (delete-character browser))
        (is string= "" (file-name browser))
        (enter "  ")
        (is eq nil (full-name browser) "Only spaces are no name")
        (loop repeat 100 do (enter "x"))
        (is = +name-length+ (length (file-name browser)))))))

(define-test attempting
  :parent file-browser
  (with-files (directory "old.world")
    (let ((browser (make-browser :load :type "world" :directory directory)))
      (false (attempt browser (constantly nil)) "Without a name")
      (click-entry browser "old.world")
      (false (attempt browser (constantly "Too old")))
      (is string= "Too old" (message browser))
      (false (attempt browser (lambda (file) (error "No ~A" (pathname-type file)))))
      (is string= "No world" (message browser) "An error is shown, too")
      (true (attempt browser (constantly nil)))
      (is eq nil (message browser)))))

(define-test scrolling
  :parent file-browser
  (let ((browser (make-browser :load)))
    (setf (entries browser) (loop for i below (+ +rows+ 3) collect (format nil "~D" i)))
    (scroll browser -1)
    (is = 0 (first-row browser))
    (loop repeat 9 do (scroll browser 1))
    (is = 3 (first-row browser))
    (is string= "3" (first (shown-entries browser)))
    (is = +rows+ (length (shown-entries browser)))
    (setf (entries browser) '("a"))
    (scroll browser 1)
    (is = 0 (first-row browser) "A short list doesn't move")))

(define-test layout
  :parent file-browser
  (loop for (width height) in '((1024 1024) (800 700) (1920 1080))
        for ((nil x y w h) . parts) = (areas width height)
        do
           (true (<= 0 y (+ y h) height))
           (loop for ((name px py pw ph) . others) on parts
                 do
                    (true (and (<= x px) (<= (+ px pw) (+ x w))
                               (<= y py) (<= (+ py ph) (+ y h)))
                          "~S is inside" name)
                    (true (loop for (nil ox oy ow oh) in others
                                never (and (< px (+ ox ow)) (< ox (+ px pw))
                                           (< py (+ oy oh)) (< oy (+ py ph))))
                          "~S overlaps nothing" name)))
  (let ((browser (make-browser :load))
        (areas (areas 1024 1024)))
    (setf (entries browser) '("a" "b"))
    (destructuring-bind (x y width height) (rest (assoc :list areas))
      (declare (ignore width))
      (is string= "a" (entry-at browser areas x y))
      (is string= "b" (entry-at browser areas x (+ y file-browser:+row-height+)))
      (is eq nil (entry-at browser areas x (+ y height -1)))
      (is eq nil (entry-at browser areas x (1- y))))))

(define-test shortening
  :parent file-browser
  (is string= "abc" (fit-text "abc" 3 #'length))
  (is string= "ab..." (fit-text "abcdef" 5 #'length))
  (is string= "...ef" (fit-text "abcdef" 5 #'length t))
  (is string= "..." (fit-text "abcdef" 1 #'length)))
