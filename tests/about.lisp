(in-package :the-world-tests)

(define-test about)

(defun library-names ()
  "Return the names of all libraries the game needs, except the ones, that belong to SBCL and the
own ones."
  (let ((names nil))
    (labels ((visit (name)
               (let ((system (asdf:find-system name)))
                 (dolist (dependency (asdf:system-depends-on system))
                   (let ((name (when (typep dependency '(or string symbol))
                                 (asdf:primary-system-name
                                  (asdf:coerce-name dependency)))))
                     (when (and name (not (find name names :test #'string=))
                                (not (eql 0 (search "sb-" name)))
                                ;; parts of cffi
                                (not (eql 0 (search "cffi-" name)))
                                (not (member name '("file-browser" "asdf" "uiop")
                                             :test #'string=)))
                       (push name names)
                       (visit name)))))))
      (visit "the-world"))
    names))

(define-test all-components
  :parent about
  (let ((names (loop for (names) in +components+
                     append names)))
    (true (> (length (library-names)) 10))
    (is equal '() (set-difference (library-names) names :test #'string-equal)
        "These are missing"))
  (dolist (tool '("Emacs" "agent-shell"))
    (true (find tool +tools+ :key #'caar :test #'string=)))
  (loop for (names authors license) in (append +components+ +tools+)
        do
           (true (and names authors license) "~A is complete" names)
           (true (every #'the-world::letter-possible-p
                        (format nil "~{~A~}~A~A" names authors license)))))

(define-test about-fits
  :parent about
  (loop for (width height) in '((1024 1024) (1600 1200) (1024 700))
        do
           (multiple-value-bind (x y box-width box-height) (about-area width height)
             (true (and (<= 0 x) (<= (+ x box-width) width)
                        (<= 0 y) (<= (+ y box-height) height))
                   "~D x ~D" width height)
             (multiple-value-bind (button-x button-y button-width button-height)
                 (about-back-area width height)
               (true (and (<= x button-x) (<= (+ button-x button-width) (+ x box-width))
                          (>= button-y (+ y 112 (* (length (about-rows)) 22)))
                          (<= (+ button-y button-height) (+ y box-height))))))))

(define-test about-columns
  :parent about
  ;; without a window texts can't be measured, but a letter is on average narrower than 11 pixels
  (dolist (line (append +confession+ (mapcar #'first (remove 1 (about-rows) :key #'length :test-not #'eql))))
    (true (<= (+ 20 (* 11 (length line))) +about-width+) "~A is not too long" line)
    (true (every #'the-world::letter-possible-p line)))
  (dolist (row (remove 1 (about-rows) :key #'length))
    (loop for text in row
          for (start end) on (append +about-columns+ (list +about-width+))
          do
             (true (<= (+ start (* 11 (length text))) end) "~A is not too long" text))))

(define-test confession
  :parent about
  (flet ((words (text)
           (remove "" (uiop:split-string (substitute-if #\Space (lambda (letter) (find letter "*>"))
                                                          (substitute #\Space #\Newline text)))
                   :test #'string=)))
    (let ((readme (words (uiop:read-file-string
                          (merge-pathnames "README.md"
                                           (asdf:system-source-directory :the-world)))))
          (confession (words (format nil "~{~A~^ ~}" +confession+))))
      (true (> (length confession) 10))
      (true (search confession readme :test #'string=) "It is the same in the README"))))
