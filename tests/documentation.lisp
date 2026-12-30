(in-package :the-world-tests)

;;; Every function has to tell, what it is for.

(defun described-p (form)
  "Return true, if FORM, a definition from a source file, contains a description.
Methods don't need an own one, if their generic function has one."
  (destructuring-bind (operator &optional name . rest) form
    (flet ((docstring-p (body)
             ;; a string alone is the value of the function
             (and (stringp (first body)) (rest body))))
      (case operator
        ((defun defmacro) (docstring-p (rest rest)))
        (defgeneric (assoc :documentation (rest rest)))
        (defmethod
         ;; there may be qualifiers like :AFTER before the arguments
         (or (docstring-p (rest (member-if #'listp rest)))
             (and (fboundp name)
                  (documentation name 'function))))
        (t t)))))

(defun undescribed (file)
  "Return the names of all functions in FILE, that have no description."
  (with-open-file (input file)
    (loop with *package* = *package*
          for form = (read input nil input)
          until (eq form input)
          when (and (consp form) (eq (first form) 'in-package))
            do
               (setf *package* (find-package (second form)))
          when (and (consp form) (not (described-p form)))
            collect (second form))))

(define-test documentation)

(define-test described-functions
  :parent documentation
  (true (described-p '(defun name () "It does something." 1)))
  (false (described-p '(defun name () 1)))
  (false (described-p '(defun name () "result")))
  (true (described-p '(defgeneric name (x) (:documentation "It does something."))))
  (false (described-p '(defgeneric name (x))))
  (false (described-p '(defmethod no-such-function :after ((x list)) x)))
  (true (described-p '(defmethod no-such-function :after ((x list)) "Do it." x)))
  (let ((files
               ;; Emacs marks changed files with links like .#gui.lisp
               (remove-if (lambda (file) (char= (char (file-namestring file) 0) #\.))
                          (loop for pattern in '("*.lisp" "tests/*.lisp"
                                                    "file-browser/*.lisp")
                                  append (directory
                                          (merge-pathnames
                                           pattern
                                           (asdf:system-source-directory :the-world)))))))
    (true (> (length files) 20))
    (dolist (file files)
      (is equal '() (undescribed file) "~A" (file-namestring file)))))
