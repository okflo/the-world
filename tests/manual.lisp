(in-package :the-world-tests)

;;; The file documentation.org has to be complete and up to date.

(defun manual-lines ()
  "Return the lines of documentation.org."
  (with-open-file (input (merge-pathnames "documentation.org"
                                          (asdf:system-source-directory :the-world))
                         :external-format :utf-8)
    (loop for line = (read-line input nil)
          while line
          collect line)))

(defun table-cells (line)
  "Return the trimmed cells of LINE of a table in Org, or nil, if it is none."
  (when (and (plusp (length line)) (char= (char line 0) #\|))
    (loop for start = 1 then (1+ end)
          for end = (position #\| line :start start)
          while end
          collect (string-trim " " (subseq line start end)))))

(defun quoted-text (cell)
  "Return the text of CELL without the = around it, or nil, if there are none."
  (let ((last (1- (length cell))))
    (when (and (plusp last)
               (char= (char cell 0) #\=)
               (char= (char cell last) #\=))
      (subseq cell 1 last))))

(defun section-lines (lines title)
  "Return the ones of LINES after the headline containing TITLE up to the next one."
  (let ((start (position-if (lambda (line)
                              (and (search "* " line) (search title line)
                                   (char= (char line 0) #\*)))
                            lines)))
    (when start
      (loop for line in (nthcdr (1+ start) lines)
            until (and (plusp (length line)) (char= (char line 0) #\*))
            collect line))))

(defun documented-names (lines)
  "Return the texts in = in the first cells of all tables in LINES."
  (loop for line in lines
        for name = (let ((cells (table-cells line)))
                     (when cells
                       (quoted-text (first cells))))
        when name
          collect name))

(defun defined-variables ()
  "Return the symbols of all global variables of the system."
  (loop for component in (append (asdf:component-children (asdf:find-system :the-world))
                                 (asdf:component-children
                                  (asdf:find-system :file-browser)))
        append (with-open-file (input (asdf:component-pathname component)
                                      :external-format :utf-8)
                 (loop with *package* = *package*
                       for form = (read input nil input)
                       until (eq form input)
                       when (and (consp form) (eq (first form) 'in-package))
                         do
                            (setf *package* (find-package (second form)))
                       when (and (consp form)
                                 (member (first form)
                                         '(defparameter defvar defconstant)))
                         collect (second form)))))

(defun read-text (text)
  "Read TEXT like in the source of the game."
  (let ((*package* (find-package :the-world)))
    (read-from-string text)))

(define-test manual)

(define-test reading-the-manual
  :parent manual
  (is equal '("=a=" "" "b c") (table-cells "| =a=  |  | b c |"))
  (is equal '() (table-cells "no table"))
  (is string= "a" (quoted-text "=a="))
  (is eq nil (quoted-text "/list/"))
  (is equal '("1") (section-lines '("* a" "0" "** b" "1" "* c" "2") "b"))
  (is equal '("a") (documented-names '("| Name | |" "| =a= | =b= |" "=c="))))

(define-test documented-variables
  :parent manual
  (let ((names (loop for name in (documented-names (manual-lines))
                     when (find (char name (1- (length name))) "+*")
                       collect (read-text name)))
        (variables (defined-variables)))
    (true (> (length variables) 100))
    (is equal '() (set-difference variables names) "These are missing")
    (is equal '() (set-difference names variables) "These don't exist any more")
    (is = (length names) (length (remove-duplicates names)) "None is there twice")))

(define-test documented-defaults
  :parent manual
  ;; other tests or the user may have switched the features
  (loop with number = 0
        for (variable default) in (mapcar #'table-cells (manual-lines))
        for name = (when variable (quoted-text variable))
        for value = (when default (quoted-text default))
        when (and name value
                  (find (char name (1- (length name))) "+*")
                  (string/= name "+features+"))
          do
             (incf number)
             (is equalp (read-text value) (symbol-value (read-text name))
                 "Default of ~A" name)
        finally
           (true (> number 80))))

(define-test documented-orders
  :parent manual
  (let ((documented (loop for name in (documented-names
                                       (section-lines (manual-lines) "Orders"))
                          collect (first (read-text name))))
        (orders (loop for method in (sb-mop:generic-function-methods
                                     #'the-world::perform-order)
                      for specializer = (third (sb-mop:method-specializers method))
                      when (typep specializer 'sb-mop:eql-specializer)
                        collect (sb-mop:eql-specializer-object specializer))))
    (true (> (length orders) 10))
    (is equal '() (set-exclusive-or orders documented))))

(define-test documented-tasks
  :parent manual
  (is equal '()
      (set-exclusive-or (mapcar #'first +tasks+)
                        (mapcar #'read-text
                                (documented-names
                                 (section-lines (manual-lines) "Tasks"))))))

(define-test documented-properties
  :parent manual
  (loop for (title . definitions) in (list (cons "Tiles: " +tiles+)
                                           (cons "Buildings: " +overlays+)
                                           (cons "Actors: " +actors+)
                                           (cons "Attacks: " +attacks+)
                                           (cons "Tasks: " +tasks+))
        for documented = (mapcar #'read-text
                                 (documented-names
                                  (section-lines (manual-lines) title)))
        for used = (remove-duplicates
                    (loop for (nil . properties) in definitions
                          append (loop for (property) on properties by #'cddr
                                       collect property)))
        do
           (is equal '() (set-exclusive-or used documented) "~A" title)))

(define-test documented-tree
  :parent manual
  ;; the table with the tree of buildings
  (let ((documented (loop for line in (section-lines (manual-lines) "The tree of buildings")
                          for (kind needs) = (table-cells line)
                          for name = (when kind (quoted-text kind))
                          when name
                            collect (cons (read-text name)
                                          (when (quoted-text needs)
                                            (read-text (quoted-text needs)))))))
    (is equal '()
        (set-exclusive-or (loop for (kind . properties) in +overlays+
                                when (getf properties :cost)
                                  collect (cons kind (getf properties :needs)))
                          documented :test #'equal))))

(define-test documented-files
  :parent manual
  (is equal '()
      (set-exclusive-or
       (append (loop for component in (asdf:component-children
                                       (asdf:find-system :the-world))
                     collect (file-namestring (asdf:component-pathname component)))
               '("file-browser/"))
       (documented-names (section-lines (manual-lines) "Files"))
       :test #'string=)))
