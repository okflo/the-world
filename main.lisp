(in-package :the-world)

;;; The main function of the delivered game, a program of its own without the REPL. How it
;;; is built is described in documentation.org, the scripts for it are in delivery/.
;;;
;;; The directory of the delivered game:
;;;   the-world     the program (the-world.exe)
;;;   assets/       the images
;;;   lib/          raylib and libffi, for Windows they are beside the program
;;;   software/     only for Windows: OpenGL without a graphics card, see below

(defparameter +log-size+ 200000
  "If the file with the errors has more bytes, a new one is started.")

(defun program-file ()
  "Return the file of the running program. SBCL doesn't always know it, the system does."
  #+win32
  (cffi:with-foreign-object (name :uint16 1000)
    (cffi:foreign-funcall "GetModuleFileNameW" :pointer (cffi:null-pointer)
                                               :pointer name :uint32 1000 :uint32)
    (sb-ext:parse-native-namestring
     (cffi:foreign-string-to-lisp name :encoding :utf-16le)))
  #+linux
  (truename "/proc/self/exe")
  #-(or win32 linux)
  (sb-ext:parse-native-namestring sb-ext:*runtime-pathname*))

(defun program-directory ()
  "Return the directory, the running program is in."
  (uiop:pathname-directory-pathname (program-file)))

(defun library-files (directory)
  "Return all libraries delivered in DIRECTORY in the order to load them."
  ;; Windows looks beside the program first, and SBCL doesn't find them there in directories
  ;; like C:/Jörg/, if it gets the whole name
  #+win32 (progn directory
                 (list "libffi-8.dll" "raylib.dll"))
  #-win32 (loop for name in '("lib/libffi.so" "lib/libraylib.so")
                collect (merge-pathnames name directory)))

(defun open-libraries (directory)
  "Load the libraries delivered in DIRECTORY, and not the ones of the system."
  (dolist (file (library-files directory))
    (sb-alien:load-shared-object file :dont-save t)))

(defun enter-directory (directory)
  "Let the program run in DIRECTORY on Windows. Elsewhere, there is no need for it."
  #+win32
  (cffi:with-foreign-string (name (sb-ext:native-namestring directory)
                                  :encoding :utf-16le)
    (cffi:foreign-funcall "SetCurrentDirectoryW" :pointer name :int))
  directory)

(defun renew-chance ()
  "Let RANDOM be different in each session. Otherwise it would be the same as at the time,
when the program was built. Only the GUI uses it, for games see chance.lisp."
  (setf *random-state* (make-random-state t)))

(defun prepare-delivered-game (directory &optional software-p)
  "Do everything, that is different from playing in the REPL. The game is in DIRECTORY.
With SOFTWARE-P, the processor draws instead of the graphics card."
  (setf +root+ (enter-directory directory)
        (feature-p :testing) nil)
  (renew-chance)
  (when software-p
    ;; before raylib looks for the one of the system
    (open-software-drawing directory))
  (open-libraries directory)
  (raylib:set-trace-log-level :log-warning))

;;; Drawing by software. Windows has no OpenGL 3.3 without the driver of a graphics card, as in
;;; virtual machines. Then the game starts itself again with --software and uses the OpenGL of
;;; Mesa, that is delivered with it. A new process is needed, as the libraries of the system
;;; are already loaded. Linux doesn't need this, its OpenGL can do it by itself.

(defun software-drawing-file (directory)
  "Return the library in DIRECTORY to draw without a graphics card, or nil, if there is none."
  (probe-file (merge-pathnames "software/opengl32.dll" directory)))

(defun open-software-drawing (directory)
  "Load the library in DIRECTORY to draw without a graphics card."
  (unless (software-drawing-file directory)
    (error "Drawing by software isn't a part of this package."))
  #+win32
  (cffi:with-foreign-strings ((place (sb-ext:native-namestring
                                      (merge-pathnames "software/" directory))
                                     :encoding :utf-16le)
                              (name "opengl32.dll" :encoding :utf-16le))
    ;; looked at before the directory of the system
    (cffi:foreign-funcall "SetDllDirectoryW" :pointer place :int)
    (when (cffi:null-pointer-p
           (cffi:foreign-funcall "LoadLibraryW" :pointer name :pointer))
      (error "The library to draw by software can't be loaded."))))

(defun restart-with-software (arguments)
  "Run the game again with ARGUMENTS, but without the graphics card. Return its exit code."
  (sb-ext:process-exit-code
   (sb-ext:run-program (sb-ext:native-namestring (program-file))
                       (cons "--software" arguments)
                       :environment (cons "GALLIUM_DRIVER=llvmpipe" (sb-ext:posix-environ))
                       ;; a program with a window may have nowhere to print to
                       :output (and arguments t))))

;;; Errors

(defparameter +log-name+ "the-world/the-world.log"
  "The file for errors in the directory for data of the user.")

(defun log-file ()
  "Return the file for errors, it is in the directory for data of the user."
  (uiop:xdg-data-home +log-name+))

(defun log-error (condition file)
  "Add CONDITION and where it happened to FILE. Return the file."
  (ensure-directories-exist file)
  (let ((large-p (and (probe-file file)
                      (> (with-open-file (in file :element-type '(unsigned-byte 8))
                           (file-length in))
                         +log-size+))))
    (with-open-file (out file :direction :output :external-format :utf-8
                              :if-does-not-exist :create
                              :if-exists (if large-p :supersede :append))
      (multiple-value-bind (second minute hour day month year) (get-decoded-time)
        (format out "~&~D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D  The World ~A, ~A ~A~%"
                year month day hour minute second +version+
                (software-type) (software-version)))
      (format out "~A: ~A~%" (type-of condition) condition)
      (sb-debug:print-backtrace :stream out :count 60)
      (format out "~2%")))
  file)

(defun log-text (text)
  "Add TEXT to the log, something unusual, that isn't the end of the game."
  (ignore-errors
   (log-error (make-condition 'simple-warning :format-control "~A" :format-arguments (list text))
              (log-file))))

(defun show-error (text)
  "Tell the player TEXT. Programs with a window have no other place for it on Windows."
  #+win32
  (cffi:with-foreign-strings ((text text :encoding :utf-16le)
                              (title "The World" :encoding :utf-16le))
    (cffi:foreign-funcall "MessageBoxW" :pointer (cffi:null-pointer) :pointer text
                                        :pointer title :uint #x10 :int))
  #-win32
  (format *error-output* "~&~A~%" text))

(defun report-error (condition window-p)
  "Write CONDITION to the log and tell the player about it. Never fail. Without WINDOW-P,
no window is opened for it, that somebody has to close."
  (let ((file (ignore-errors (log-error condition (log-file)))))
    (ignore-errors
     (let ((text (format nil "The game had to stop, sorry: ~A~@[~%~%Details are in ~A~]"
                         condition
                         (and file (sb-ext:native-namestring file)))))
       (if window-p
           (show-error text)
           (format t "~&~A~%" text))))))

;;; Self-test

(defun self-test (&optional picture)
  "Open the window and use everything, that could be missing in a package: images,
sounds, shaders, saving and loading. Return true, if it was fine, else there is an error. PICTURE is
the name of a file in the current directory for a screenshot or nil."
  (with-game-window (1024 768)
    (load-sheets)
    (load-sounds)
    (let* ((world (start-game (default-participants) 42))
           (view (make-game-view world (first (players world)))))
      (loop repeat 20
            do
               (advance-world world 0.1)
               (handle-drawing view))
      (with-frozen-game (background view)
        (raylib:with-drawing
          (funcall background)))
      (when picture
        (handle-drawing view)
        (raylib:take-screenshot picture))
      (uiop:with-temporary-file (:pathname file)
        (save-game world (player view) file (view-state view))
        (assert (= (hash-table-count (actors world))
                   (hash-table-count (actors (load-game file))))))
      (dolist (table (list +tile-textures+ +actor-textures+ +overlay-textures+
                           +sight-textures+))
        (loop for texture being the hash-values of table
              do
                 (assert (plusp (raylib:texture-width texture)) ()
                         "Images are missing.")))
      ;; maybe there are no loudspeakers
      (when (raylib:is-audio-device-ready)
        (assert (= (hash-table-count +loaded-sounds+) (length +sounds+)) ()
                "Sounds are missing.")))
    (unload-sounds)
    (unload-sheets))
  t)

(defun sample-checksum ()
  "Return the checksum of a game between computers, that is always the same. It has to be the
same number on each system, otherwise they can't play together, see session.lisp."
  (let ((world (start-game (default-participants 3) 42)))
    (loop repeat (round 240 +seconds-per-step+)
          do
             (step-world world))
    (world-checksum world)))

(defun run-program (arguments)
  "Do, what ARGUMENTS of the command line tell: nothing to play, --version or --self-test,
optionally with the name of a picture. With --software before them, the graphics card isn't
used, this also happens by itself, if there is no other way. Return the exit code."
  (let ((software-p (equal (first arguments) "--software")))
    (when software-p
      (pop arguments))
    (if (equal (first arguments) "--version")
        (format t "The World ~A~%" +version+)
        (let ((directory (program-directory)))
          (prepare-delivered-game directory software-p)
          (handler-case
              (cond
                ((equal (first arguments) "--self-test")
                 (self-test (second arguments))
                 (format t "The World ~A works~:[~;, drawn by software~].~%"
                         +version+ software-p)
                 (format t "Checksum of a game: ~D~%" (sample-checksum)))
                (t
                 (the-world)))
            (no-window (condition)
              (if (or software-p (not (software-drawing-file directory)))
                  (error condition)
                  (return-from run-program (restart-with-software arguments)))))))
    0))

(defun main ()
  "Run the delivered game and leave the program. It never returns."
  (let ((code 1))
    (handler-bind ((sb-sys:interactive-interrupt
                     (lambda (condition)
                       (declare (ignore condition))
                       (sb-ext:exit :code 130 :abort t)))
                   (serious-condition
                     (lambda (condition)
                       (report-error condition
                                     ;; nobody is there during a self-test
                                     (not (member "--self-test" sb-ext:*posix-argv*
                                                  :test #'equal)))
                       (sb-ext:exit :code 1 :abort t))))
      ;; graphics drivers calculate with infinite numbers
      (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :inexact)
        (setf code (run-program (rest sb-ext:*posix-argv*)))))
    ;; there may be no terminal
    (ignore-errors (finish-output))
    (sb-ext:exit :code code :abort t)))

(defun save-program (file)
  "Write the running Lisp with the game to the program FILE and leave Lisp."
  ;; they are somewhere else, when the game is started, see OPEN-LIBRARIES
  (dolist (library (cffi:list-foreign-libraries))
    (cffi:close-foreign-library library))
  (sb-ext:save-lisp-and-die file :executable t :toplevel #'main
                                 ;; else SBCL would look at the command line
                                 :save-runtime-options t
                                 ;; no terminal beside the window
                                 #+win32 :application-type #+win32 :gui))
