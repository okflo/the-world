(in-package :the-world-tests)

(define-test main)

(define-test finding-the-assets
  :parent main
  (true (probe-file (assets-file "tileset.png")) "In the directory of the project")
  (let ((+root+ (uiop:temporary-directory)))
    (is equal +root+ (root-path) "A delivered game has another one")
    (fail (assets-file "tileset.png") 'error "It is told, that it is missing")
    (dolist (file (library-files +root+))
      (true (or (stringp file)          ; Windows
                (uiop:subpathp file +root+)))))
  (true (uiop:directory-exists-p (program-directory))))

(define-test different-chance
  :parent main
  (let ((*random-state* (sb-ext:seed-random-state 1))
        (+random-state+ (sb-ext:seed-random-state 1)))
    (flet ((numbers ()
             (list (random (expt 2 60)) (random (expt 2 60) +random-state+))))
      (let ((before (progn (renew-chance) (numbers))))
        (setf *random-state* (sb-ext:seed-random-state 1)
              +random-state+ (sb-ext:seed-random-state 1))
        (renew-chance)
        (false (intersection before (numbers)))))))

(define-test log-of-errors
  :parent main
  (uiop:with-temporary-file (:pathname file)
    (let ((condition (make-condition 'simple-error :format-control "Oh dear")))
      (log-error condition file)
      (log-error condition file)
      (flet ((number ()
               (loop with text = (uiop:read-file-string file)
                     for start = 0 then (1+ place)
                     for place = (search "Oh dear" text :start2 start)
                     while place
                     count t)))
        (true (>= (number) 2) "It is continued")
        (let ((+log-size+ 10)
              (before (number)))
          (log-error condition file)
          (true (< (number) before) "A large one is replaced"))))))

(define-test version
  :parent main
  (is string= (format nil "The World ~A~%" +version+)
      (with-output-to-string (*standard-output*)
        (run-program '("--version")))))

(define-test drawing-by-software
  :parent main
  (let ((directory (uiop:ensure-directory-pathname
                    (merge-pathnames (format nil "the-world-~36R/" (random (expt 2 60)
                                                                          (make-random-state t)))
                                     (uiop:temporary-directory)))))
    (false (software-drawing-file directory) "Only the package for Windows has it")
    (fail (open-software-drawing directory) 'error "It is told, that it is missing"))
  (true (search "OpenGL 3.3" (princ-to-string (make-condition 'no-window)))
        "Players are told, what is missing"))

(define-test license
  :parent main
  (true (probe-file (asdf:system-relative-pathname :the-world "LICENSE")))
  (dolist (system '(:the-world :file-browser))
    (is string= "zlib" (asdf:system-license (asdf:find-system system)))))
