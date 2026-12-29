(in-package :cl-user)

(defpackage :net.diesenbacher.file-browser
  (:use :cl)
  (:nicknames :file-browser)
  (:export #:browse
           ;; how it looks like
           #:+width+ #:+rows+ #:+row-height+ #:+margin+ #:+font-size+
           #:+name-length+ #:+accent-color+))

(in-package :file-browser)

;;; A simple file browser for raylib, that has none itself. An open window is all it
;;; needs. The only function to call is BROWSE:
;;;
;;;   (file-browser:browse :save :type "txt"
;;;                              :action (lambda (file) (write-text file) nil))
;;;
;;; Files and directories are strings here, like the operating system calls them.
;;; Directories end with a slash. On Windows they look like C:/games/, and the directory
;;; "" contains the drives.

(defparameter +width+ 640
  "The width of the browser in pixels.")
(defparameter +rows+ 12
  "How many files and directories are shown at once, more are reached with the wheel.")
(defparameter +row-height+ 30
  "The height of a row, of the field for the name and of the buttons in pixels.")
(defparameter +margin+ 20
  "The space between the border of the browser and its content.")
(defparameter +font-size+ 20
  "The size of the font.")
(defparameter +name-length+ 40
  "The highest number of letters of a typed name.")
(defparameter +accent-color+ '(255 190 0)
  "The color of the button to save or load and of the chosen file: red, green and
blue from 0 to 255.")

;;; Files and directories

(defparameter +windows-p+ (and (member :win32 *features*) t)
  "True, if the paths are the ones of Windows.")

(defun native-name (path)
  "Return the name of the pathname PATH. On Windows, it has slashes instead of backslashes."
  (let ((name (sb-ext:native-namestring path)))
    (if +windows-p+
        (substitute #\/ #\\ name)
        name)))

(defun drives ()
  "Return the names of all drives, f.e. (\"C:/\" \"D:/\"). There are only some on Windows."
  #+win32
  (loop with bits = (cffi:foreign-funcall "GetLogicalDrives" :uint32)
        for number below 26
        when (logbitp number bits)
          collect (format nil "~C:/" (code-char (+ number (char-code #\A)))))
  #-win32
  nil)

(defun native-path (name)
  "Return the pathname for NAME, in which characters like * have no special meaning."
  (sb-ext:parse-native-namestring name nil *default-pathname-defaults*
                                  :as-directory (ends-with-p "/" name)))

(defun ends-with-p (end text)
  "Return true, if TEXT ends with END, regardless of the case."
  (let ((start (- (length text) (length end))))
    (and (>= start 0) (string-equal end text :start2 start))))

(defun directory-name (directory)
  "Return the full name of DIRECTORY (a string or a pathname), with a slash at its end.
If it doesn't exist, return the one of the home directory."
  (let ((found (ignore-errors
                (uiop:directory-exists-p
                 (if (stringp directory)
                     (native-path (if (ends-with-p "/" directory)
                                      directory
                                      (format nil "~A/" directory)))
                     directory)))))
    (native-name (or (and found (truename found))
                     (user-homedir-pathname)))))

(defun parent-directory (directory)
  "Return the directory, that contains DIRECTORY, or nil, if there is none."
  (let ((slash (position #\/ directory :from-end t
                                       :end (max 0 (1- (length directory))))))
    (cond
      (slash (subseq directory 0 (1+ slash)))
      ;; above a drive are all drives
      ((and +windows-p+ (string/= directory "")) ""))))

(defun last-part (path)
  "Return the name of the pathname PATH without its directory. A slash at its end stays."
  (let* ((name (native-name path))
         (slash (position #\/ name :from-end t :end (max 0 (1- (length name))))))
    (if slash
        (subseq name (1+ slash))
        name)))

(defun hidden-p (name)
  "Return true, if the file NAME is a hidden one."
  (and (plusp (length name)) (char= (char name 0) #\.)))

(defun directory-entries (directory &optional type)
  "Return the names of everything to show in DIRECTORY: \"../\", the directories and the
files, that end with .TYPE. Hidden ones are left out."
  (when (string= directory "")
    (return-from directory-entries (drives)))
  (flet ((names (paths)
           (sort (remove-if #'hidden-p (mapcar #'last-part paths)) #'string-lessp))
         (find-paths (wild)
           ;; it may be forbidden to look into it
           (ignore-errors
            (directory (merge-pathnames wild (native-path directory))
                       :resolve-symlinks nil))))
    (let* ((all (find-paths (make-pathname :name :wild :type :wild)))
           ;; links to directories look like files at first
           (directories (remove-if-not
                         (lambda (path)
                           (or (null (or (pathname-name path) (pathname-type path)))
                               (ignore-errors
                                (uiop:directory-exists-p
                                 (native-path (format nil "~A/"
                                                      (native-name path)))))))
                         all))
           (files (set-difference all directories)))
      (append (when (parent-directory directory)
                (list "../"))
              (mapcar (lambda (name)
                        (if (ends-with-p "/" name) name (format nil "~A/" name)))
                      (names directories))
              (remove-if-not (lambda (name)
                               (or (null type)
                                   (ends-with-p (format nil ".~A" type) name)))
                             (names files))))))

;;; The state of the browser

(defclass browser ()
  ((mode :initarg :mode :reader mode
         :documentation "Either :SAVE or :LOAD.")
   (title :initarg :title :reader title)
   (file-type :initarg :file-type :initform nil :reader file-type
              :documentation "The end of the names of all files without dot, or nil.")
   (place :initarg :place :accessor place
          :documentation "The name of the shown directory.")
   (entries :initform nil :accessor entries
            :documentation "What is there, see DIRECTORY-ENTRIES.")
   (first-row :initform 0 :accessor first-row
              :documentation "How many entries are scrolled away.")
   (file-name :initarg :file-name :initform "" :accessor file-name
              :documentation "The typed or chosen name.")
   (message :initform nil :accessor message
            :documentation "What went wrong or is going on, or nil."))
  (:documentation "The state of the browser, while it is open."))

(defun make-browser (mode &key title type directory (name ""))
  "Return a new browser, see BROWSE."
  (let ((browser (make-instance 'browser
                                :mode mode
                                :title (or title (if (eq mode :save) "Save" "Load"))
                                :file-type type
                                :file-name name)))
    (go-to browser (directory-name (or directory (user-homedir-pathname))))
    browser))

(defun go-to (browser directory)
  "Let BROWSER show DIRECTORY."
  (setf (place browser) directory
        (entries browser) (directory-entries directory (file-type browser))
        (first-row browser) 0
        (message browser) nil))

(defun scroll (browser rows)
  "Move the entries of BROWSER by ROWS, as far as there are some."
  (setf (first-row browser)
        (max 0 (min (+ (first-row browser) rows)
                    (- (length (entries browser)) +rows+)))))

(defun shown-entries (browser)
  "Return the entries, that are not scrolled away."
  (let ((rest (nthcdr (first-row browser) (entries browser))))
    (subseq rest 0 (min +rows+ (length rest)))))

(defun click-entry (browser entry)
  "Go to the directory ENTRY or choose the file ENTRY."
  (cond
    ((string= entry "../")
     (go-to browser (parent-directory (place browser))))
    ((ends-with-p "/" entry)
     (go-to browser (format nil "~A~A" (place browser) entry)))
    (t
     (setf (file-name browser) entry
           (message browser) nil))))

(defun forbidden-p (character)
  "Return true, if CHARACTER can't be part of the name of a file."
  (find character (if +windows-p+ "/\\<>:\"|?*" "/")))

(defun type-character (browser code)
  "Add the character with CODE to the name, if it is possible there."
  (when (and (< (length (file-name browser)) +name-length+)
             ;; the ones, that the font of raylib contains
             (or (<= 32 code 126) (<= 161 code 255))
             (not (forbidden-p (code-char code))))
    (setf (file-name browser)
          (format nil "~A~C" (file-name browser) (code-char code))
          (message browser) nil)))

(defun delete-character (browser)
  "Remove the last character of the name."
  (let ((name (file-name browser)))
    (setf (file-name browser) (subseq name 0 (max 0 (1- (length name))))
          (message browser) nil)))

(defun full-name (browser)
  "Return the name of the chosen file with its directory and type, or nil, if there is
no name yet."
  (let ((name (string-trim " " (file-name browser)))
        (end (if (file-type browser)
                 (format nil ".~A" (file-type browser))
                 "")))
    (unless (or (string= name "") (string-equal name end))
      (format nil "~A~A~A" (place browser) name
              (if (ends-with-p end name) "" end)))))

(defun file-there-p (browser)
  "Return true, if the chosen file exists."
  (let ((name (full-name browser)))
    (and name
         (ignore-errors (probe-file (native-path name)))
         t)))

(defun problem (browser)
  "Return, why the chosen file can't be saved or loaded, or nil, if nothing is known."
  (cond
    ((string= (place browser) "") "Please choose a drive")
    ((null (full-name browser)) "Please enter a name")
    ((and (eq (mode browser) :load) (not (file-there-p browser)))
     "There is no such file")))

(defun confirm-text (browser)
  "Return the text for the button to save or load."
  (cond
    ((eq (mode browser) :load) "Load")
    ((file-there-p browser) "Overwrite")
    (t "Save")))

(defun attempt (browser action)
  "Call ACTION with the pathname of the chosen file. Return true, if it succeeded.
Otherwise there is a message."
  (let ((problem (or (problem browser)
                     (handler-case (funcall action
                                            (native-path (full-name browser)))
                       (error (condition)
                         (remove #\Newline (princ-to-string condition)))))))
    (setf (message browser) problem)
    (null problem)))

;;; Where everything is

(defun browser-height ()
  "Return the height of the browser."
  (+ (* 2 +margin+) (* (+ +rows+ 5) +row-height+) 50))

(defun areas (width height)
  "Return an alist for a window of WIDTH and HEIGHT: the name of a part of the browser ->
its x, y, width and height."
  (let* ((x (floor (- width +width+) 2))
         (y (max 0 (floor (- height (browser-height)) 2)))
         (left (+ x +margin+))
         (inner (- +width+ (* 2 +margin+)))
         (top (+ y +margin+))
         (list-y (+ top (* 2 +row-height+) 5))
         (name-y (+ list-y (* +rows+ +row-height+) 10))
         (message-y (+ name-y +row-height+ 5))
         (button-y (+ message-y +row-height+ 5))
         (button-width 150))
    `((:panel ,x ,y ,+width+ ,(browser-height))
      (:title ,left ,top ,inner ,+row-height+)
      (:place ,left ,(+ top +row-height+) ,inner ,+row-height+)
      (:list ,left ,list-y ,inner ,(* +rows+ +row-height+))
      (:name ,left ,name-y ,inner ,+row-height+)
      (:message ,left ,message-y ,inner ,+row-height+)
      (:cancel ,left ,button-y ,button-width ,(+ +row-height+ 10))
      (:confirm ,(- (+ left inner) button-width) ,button-y ,button-width
                ,(+ +row-height+ 10)))))

(defun inside-p (area x y)
  "Return true, if X, Y is inside of AREA, a list of x, y, width and height."
  (destructuring-bind (left top width height) area
    (and (< -1 (- x left) width)
         (< -1 (- y top) height))))

(defun entry-at (browser areas x y)
  "Return the entry at X, Y or nil."
  (let ((area (rest (assoc :list areas))))
    (when (inside-p area x y)
      (nth (floor (- y (second area)) +row-height+) (shown-entries browser)))))

(defun fit-text (text width measure &optional from-end-p)
  "Return TEXT, shortened to WIDTH, if it is too long. MEASURE is a function, returning
the width of a text. With FROM-END-P, its end stays."
  (if (<= (funcall measure text) width)
      text
      (loop for length downfrom (1- (length text)) to 0
            for short = (if from-end-p
                            (format nil "...~A" (subseq text (- (length text) length)))
                            (format nil "~A..." (subseq text 0 length)))
            when (or (zerop length) (<= (funcall measure short) width))
              return short)))

;;; Drawing

(defun color (list &optional (alpha 255))
  "Return the color of LIST (red, green and blue), as raylib needs it."
  (destructuring-bind (red green blue) list
    (raylib:make-rgba red green blue alpha)))

(defun text-width (text)
  "Return the width of TEXT in pixels."
  (raylib:measure-text text +font-size+))

(defun draw-text-in (area text &key (color :black) centered-p from-end-p (indent 0))
  "Draw TEXT into AREA, shortened, if it is too long."
  (destructuring-bind (x y width height) area
    (let ((text (fit-text text (- width indent) #'text-width from-end-p)))
      (raylib:draw-text text
                        (if centered-p
                            (+ x (floor (- width (text-width text)) 2))
                            (+ x indent))
                        (+ y (floor (- height +font-size+) 2))
                        +font-size+ color))))

(defun draw-border (area thickness color)
  "Draw a frame around AREA."
  (destructuring-bind (x y width height) area
    (raylib:draw-rectangle-lines-ex
     (raylib:make-rectangle :x x :y y :width width :height height)
     (float thickness 1.0) color)))

(defun fill-area (area color)
  "Fill AREA with COLOR."
  (destructuring-bind (x y width height) area
    (raylib:draw-rectangle x y width height color)))

(defun draw-entries (browser area pointed)
  "Draw the files and directories. POINTED is the one under the mouse-pointer or nil."
  (destructuring-bind (x y width height) area
    (loop for entry in (shown-entries browser)
          for row-y from y by +row-height+
          for row = (list x row-y width +row-height+)
          do
             (cond
               ((string= entry (file-name browser))
                (fill-area row (color +accent-color+ 160)))
               ((equal entry pointed)
                (fill-area row :lightgray)))
             (draw-text-in (list x row-y (- width 14) +row-height+)
                           (if (string= entry "../") "../  (up)" entry)
                           :indent 10
                           :color (if (ends-with-p "/" entry) :darkblue :black)))
    ;; which part is shown
    (let ((number (length (entries browser))))
      (when (> number +rows+)
        (fill-area (list (- (+ x width) 8)
                         (+ y (floor (* height (first-row browser)) number))
                         5 (floor (* height +rows+) number))
                   :gray)))
    (draw-border area 1 :darkgray)))

(defun draw-button (area text mouse-p color)
  "Draw a button with TEXT. MOUSE-P is true, if the mouse-pointer is over it."
  (fill-area area color)
  (draw-border area (if mouse-p 3 1) (if mouse-p :black :darkgray))
  (draw-text-in area text :centered-p t))

(defun draw-browser (browser areas)
  "Draw BROWSER above everything, that is already drawn."
  (let ((x (raylib:get-mouse-x))
        (y (raylib:get-mouse-y)))
    (flet ((area (name) (rest (assoc name areas))))
      (fill-area (area :panel) :white)
      (draw-border (area :panel) 2 :darkgray)
      (draw-text-in (area :title) (title browser) :centered-p t)
      (draw-text-in (area :place) (if (string= (place browser) "")
                                      "All drives"
                                      (place browser))
                    :color :darkgray :from-end-p t)
      (draw-entries browser (area :list) (entry-at browser areas x y))
      ;; the name with a cursor
      (fill-area (area :name) (raylib:make-rgba 255 245 205 255))
      (draw-border (area :name) 1 :black)
      (draw-text-in (area :name)
                    (format nil "~A~:[~;_~]" (file-name browser)
                            (evenp (floor (raylib:get-time) 0.5)))
                    :indent 10 :from-end-p t)
      (when (message browser)
        (draw-text-in (area :message) (message browser) :color :maroon))
      (draw-button (area :cancel) "Cancel" (inside-p (area :cancel) x y) :lightgray)
      (draw-button (area :confirm) (confirm-text browser)
                   (inside-p (area :confirm) x y) (color +accent-color+)))))

(defun draw-frame (browser background)
  "Draw the whole window. BACKGROUND is a function, that draws everything behind."
  (raylib:with-drawing
    (raylib:clear-background :lightgray)
    (when background
      (funcall background))
    (draw-browser browser (areas (raylib:get-screen-width)
                                 (raylib:get-screen-height)))))

;;; Input

(defun clicked-p ()
  "Return true only in the one frame, in which the left mouse-button has been pressed."
  ;; IS-MOUSE-BUTTON-PRESSED is always true, as CL-RAYLIB takes the result for a number
  (cffi:foreign-funcall "IsMouseButtonPressed"
                        raylib::mousebutton :mouse-button-left :bool))

(defun handle-input (browser)
  "Handle the keys and the mouse for this frame. Return :CONFIRM, :CANCEL or nil."
  (let ((areas (areas (raylib:get-screen-width) (raylib:get-screen-height)))
        (wheel (raylib:get-mouse-wheel-move))
        (key (raylib:get-key-pressed))
        (x (raylib:get-mouse-x))
        (y (raylib:get-mouse-y)))
    (loop for code = (raylib:get-char-pressed)
          while (plusp code)
          do
             (type-character browser code))
    (unless (zerop wheel)
      (scroll browser (if (plusp wheel) -1 1)))
    (flet ((over-p (name)
             (inside-p (rest (assoc name areas)) x y)))
      (cond
        ((clicked-p)
         (let ((entry (entry-at browser areas x y)))
           (cond
             (entry (click-entry browser entry) nil)
             ((over-p :cancel) :cancel)
             ((over-p :confirm) :confirm))))
        ((eq key :key-escape) :cancel)
        ((member key '(:key-enter :key-kp-enter)) :confirm)
        ((eq key :key-backspace) (delete-character browser) nil)))))

(defun browse (mode &key action title type directory (name "") background
                      (exit-key :key-escape))
  "Let the user choose a file. MODE is :SAVE or :LOAD. The window has to be open.
ACTION is a function, called with the pathname of the chosen file. It returns nil, if it
succeeded, or a text, what went wrong. Then, or after an error, the user can try again.
TITLE is shown above. TYPE is the end of the names of the files without dot, it is added
by itself. DIRECTORY and NAME are chosen first. BACKGROUND is a function without
arguments, drawing everything behind the browser. EXIT-KEY is the key, that closes the
window otherwise, as long as the browser is open, Escape cancels.
Return the pathname, or nil, if the user has cancelled or closed the window. The second
value is the directory, that was shown last."
  (let ((browser (make-browser mode :title title :type type :directory directory
                                    :name name))
        (result nil))
    (raylib:set-exit-key :key-null)
    (unwind-protect
         (loop until (raylib:window-should-close)
               do
                  (let ((choice (handle-input browser)))
                    (when (eq choice :confirm)
                      (unless (problem browser)
                        ;; it may take some time
                        (setf (message browser) (if (eq mode :save)
                                                    "Saving ..."
                                                    "Loading ..."))
                        (draw-frame browser background))
                      (when (attempt browser (or action (constantly nil)))
                        (setf result (native-path (full-name browser)))))
                    ;; also at the end, so that nobody else gets the same click or key
                    (draw-frame browser background)
                    (when (or result (eq choice :cancel))
                      (return))))
      (raylib:set-exit-key exit-key))
    (values result (place browser))))
