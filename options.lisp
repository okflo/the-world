(in-package :the-world)

;;; The options: how loud the sounds are, and the window or the full screen. They can be opened at
;;; the start screen and in the menu of the game, and are kept in a file for the next time.

(defparameter +full-screen-p+ nil
  "True, if the game covers the whole screen. The player changes it with F11 or in the options.")

(defparameter +borderless-flag+ #x8000
  "What raylib calls FLAG_BORDERLESS_WINDOWED_MODE.")

(defparameter +options-name+ "the-world/options.txt"
  "The file for the options in the directory for the configuration of the user.")

(defparameter +options-width+ 560
  "The width of the box with the options.")
(defparameter +options-height+ 300
  "Its height.")

;;; The file

(defun options-file ()
  "Return the file for the options."
  (uiop:xdg-config-home +options-name+))

(defun save-options (&optional (file (options-file)))
  "Write the options to FILE. It doesn't matter, if that isn't possible."
  (ignore-errors
   (ensure-directories-exist file)
   (with-open-file (out file :direction :output :if-exists :supersede :external-format :utf-8)
     (with-standard-io-syntax
       (prin1 (list :volume (round (* 100 +volume+)) :full-screen (and +full-screen-p+ t)) out)
       (terpri out)))
   t))

(defun read-options (&optional (file (options-file)))
  "Use the options in FILE. Whatever is missing or nonsense there stays as it is."
  (let ((options (ignore-errors
                  (with-open-file (in file :external-format :utf-8)
                    (with-standard-io-syntax
                      (let ((*read-eval* nil))
                        (read in)))))))
    (when (and (listp options) (ignore-errors (evenp (length options))))
      (let ((volume (getf options :volume)))
        (when (typep volume '(integer 0 100))
          (setf +volume+ (/ volume 100))))
      (setf +full-screen-p+ (and (getf options :full-screen) t)))))

;;; The full screen

(defun adapt-window ()
  "Let the window be as +FULL-SCREEN-P+ tells. It gets as big as the screen without a border, so the
screen doesn't have to change its resolution."
  (let ((full-p (raylib:is-window-state +borderless-flag+)))
    (unless (eq (and full-p t) (and +full-screen-p+ t))
      (raylib:toggle-borderless-windowed))))

(defun switch-full-screen ()
  "Switch between the window and the full screen, and remember it."
  (setf +full-screen-p+ (not +full-screen-p+))
  (adapt-window)
  (save-options))

(defun handle-window-keys ()
  "Do, what the keys are for, that are the same everywhere: F11 switches to the full screen and back."
  (when (raylib:is-key-pressed :key-f11)
    (switch-full-screen)))

;;; The box

(defun options-area (width height)
  "Return x, y, width and height of the box in a window of WIDTH and HEIGHT as values."
  (values (floor (- width +options-width+) 2)
          (max 0 (floor (- height +options-height+) 2))
          +options-width+ +options-height+))

(defun options-buttons (width height)
  "Return the slider for the volume and the buttons as list of lists: the name and its x, y, width and
height."
  (multiple-value-bind (x y box-width box-height) (options-area width height)
    (list (list :volume (+ x 190) (+ y 78) 260 30)
          (list :full-screen (+ x 190) (+ y 140) 260 40)
          (list :back (+ x (floor (- box-width 190) 2)) (+ y (- box-height 60)) 190 40))))

(defun slider-value (pointer-x x width)
  "Return the value from 0 to 1, rounded to percents, for a slider at X with WIDTH, if the pointer is at
POINTER-X."
  (/ (round (* 100 (clamp (/ (- pointer-x x) width) 0 1))) 100))

(defun draw-slider (value x y width height)
  "Draw a slider, that shows VALUE from 0 to 1."
  (let ((middle (+ y (floor height 2)))
        (place (+ x (round (* value width))))
        (over-p (mouse-over-area-p x y width height)))
    (raylib:draw-rectangle x (- middle 3) width 6 :lightgray)
    (raylib:draw-rectangle x (- middle 3) (- place x) 6 (raylib:make-rgba 255 190 0 255))
    (raylib:draw-circle place middle (if over-p 13.0 11.0) :darkgray)
    (raylib:draw-circle place middle (if over-p 10.0 9.0) (raylib:make-rgba 255 190 0 255))))

(defun draw-options ()
  "Draw the box with the options."
  (let ((width (raylib:get-screen-width))
        (height (raylib:get-screen-height)))
    (multiple-value-bind (x y box-width box-height) (options-area width height)
      (draw-box x y box-width box-height)
      (draw-centered-text "Options" (+ y 20) 30 :black)
      (loop for (name button-x button-y button-width button-height) in (options-buttons width height)
            for text-y = (+ button-y (floor (- button-height +menu-font-size+) 2))
            do
               (case name
                 (:volume
                  (raylib:draw-text "Sounds" (+ x 40) text-y +menu-font-size+ :black)
                  (draw-slider +volume+ button-x button-y button-width button-height)
                  (raylib:draw-text (format nil "~D %" (round (* 100 +volume+)))
                                    (+ button-x button-width 24) text-y +menu-font-size+ :darkgray))
                 (t
                  (let ((text (if (eq name :back)
                                  "Back"
                                  (if +full-screen-p+ "Full screen" "Window")))
                        (over-p (mouse-over-area-p button-x button-y button-width button-height)))
                    (when (eq name :full-screen)
                      (raylib:draw-text "Display" (+ x 40) text-y +menu-font-size+ :black)
                      (raylib:draw-text "F11" (+ button-x button-width 24) text-y
                                        +menu-font-size+ :darkgray))
                    (raylib:draw-rectangle button-x button-y button-width button-height :lightgray)
                    (raylib:draw-rectangle-lines-ex
                     (raylib:make-rectangle :x button-x :y button-y
                                            :width button-width :height button-height)
                     (if over-p 4.0 1.0) (if over-p :black :darkgray))
                    (raylib:draw-text text
                                      (+ button-x (floor (- button-width
                                                            (raylib:measure-text text +menu-font-size+))
                                                         2))
                                      text-y +menu-font-size+ :black))))))))

(defun show-options (background)
  "Show the options in front of BACKGROUND, a function, until the player goes back, also with Escape."
  (loop with closed-p = nil
        with sliding-p = nil
        until (or closed-p (raylib:window-should-close))
        do
           (handle-window-keys)
           (let* ((buttons (options-buttons (raylib:get-screen-width) (raylib:get-screen-height)))
                  (clicked (when (mouse-button-pressed-p :mouse-button-left)
                             (first (find-if (lambda (button)
                                               (apply #'mouse-over-area-p (rest button)))
                                             buttons)))))
             (case clicked
               (:volume (setf sliding-p t))
               (:full-screen (switch-full-screen))
               (:back (setf closed-p t)))
             (when sliding-p
               (destructuring-bind (x y width height) (rest (assoc :volume buttons))
                 (declare (ignore y height))
                 (change-volume (slider-value (vx (raylib:get-mouse-position)) x width)))
               (unless (mouse-button-down-p :mouse-button-left)
                 (setf sliding-p nil)
                 ;; so loud is it now
                 (play-sound :message)
                 (save-options)))
             (when (eq (raylib:get-key-pressed) :key-escape)
               (setf closed-p t)))
           ;; also after the click, so that nothing else gets it as well
           (raylib:with-drawing
             (funcall background)
             (draw-options))))
