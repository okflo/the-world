(in-package :the-world)

;;; The menu for the game itself: the button with three lines (a hamburger) in the upper
;;; right corner unfolds it. While the game is paused or being saved, everything behind
;;; is gray and stands still, see WITH-FROZEN-GAME.

(defparameter +game-menu+
  '((:pause "Pause") (:save "Save") (:options "Options") (:about "About")
    (:surrender "Surrender"))
  "The entries of the menu for the game: their names and texts.")
(defparameter +missing-entries+ '(:options)
  "The ones of them, that don't exist yet. They are gray.")
(defparameter +game-menu-width+ 180
  "The width of the unfolded menu.")
(defparameter +save-directory+ nil
  "The directory offered first to save and load games, nil is the home directory. While
the game is running, it is always the one used last.")
(defparameter +save-type+ "world"
  "The end of the names of saved games.")

;;; Where it is

(defun hamburger-area ()
  "Return x, y, width and height of the button to unfold the menu as values."
  (values (- (raylib:get-screen-width) +menu-margin+ +hamburger-size+)
          +menu-margin+ +hamburger-size+ +hamburger-size+))

(defun game-menu-area ()
  "Return x, y, width and height of the unfolded menu as values. It covers the minimap."
  (multiple-value-bind (x y width height) (hamburger-area)
    (values (- (+ x width) +game-menu-width+)
            (+ y height 4)
            +game-menu-width+
            (+ (* (length +game-menu+) +actor-row-height+) (* 2 +menu-padding+)))))

(defun mouse-over-game-menu-p (view)
  "Return true, if the mouse-pointer is over the menu or the button to unfold it."
  (or (multiple-value-call #'mouse-over-area-p (hamburger-area))
      (and (game-menu-open-p view)
           (multiple-value-call #'mouse-over-area-p (game-menu-area)))))

(defun map-game-menu (function)
  "Call FUNCTION with the name, the text, x, y, width and height of each entry."
  (multiple-value-bind (x y width) (game-menu-area)
    (loop for (name text) in +game-menu+
          for row-y from (+ y +menu-padding+) by +actor-row-height+
          do
             (funcall function name text x row-y width +actor-row-height+))))

(defun game-menu-entry-under-pointer (view)
  "Return the name of the entry under the mouse-pointer or nil."
  (when (game-menu-open-p view)
    (map-game-menu (lambda (name text x y width height)
                     (declare (ignore text))
                     (when (mouse-over-area-p x y width height)
                       (return-from game-menu-entry-under-pointer name))))
    nil))

;;; Choosing

(defun choose-in-game-menu (view name)
  "Do, what the entry NAME is for. Pausing and saving begin with the next frame, see
RUN-DIALOG. In a network game, everybody has to pause, see party-view.lisp. Before surrendering,
the player is asked, unless the game is over anyway. A missing entry does nothing."
  (unless (member name +missing-entries+)
    (setf (game-menu-open-p view) nil)
    (ecase name
      (:pause (if (party view)
                  (submit-pause (session (party view)) (player view) t)
                  (setf (dialog view) :pause)))
      ((:save :about) (setf (dialog view) name))
      (:surrender (cond
                    ((others-there-p view) (setf (dialog view) :leave))
                    ((result-text view) (setf (leaving-p view) t))
                    (t (setf (dialog view) :surrender)))))))

(defun toggle-pause (view)
  "Pause the game of VIEW, or let a paused network game go on. Without a network, the dialog
PAUSE-GAME waits for the end of the pause."
  (if (and (party view) (paused-by (session (party view))))
      (submit-pause (session (party view)) (player view) nil)
      (choose-in-game-menu view :pause)))

(defun click-game-menu (view)
  "Handle a click on the menu or on the button to unfold it."
  (let ((name (game-menu-entry-under-pointer view)))
    (cond
      (name
       (choose-in-game-menu view name))
      ((multiple-value-call #'mouse-over-area-p (hamburger-area))
       (setf (game-menu-open-p view) (not (game-menu-open-p view)))))))

(defun draw-game-menu (view)
  "Draw the button with three lines and the menu, if it is unfolded."
  (multiple-value-bind (x y width height) (hamburger-area)
    (draw-box x y width height)
    (when (or (game-menu-open-p view) (mouse-over-area-p x y width height))
      (raylib:draw-rectangle (+ x 3) (+ y 3) (- width 6) (- height 6) :lightgray))
    (loop for line-y in '(0.28 0.5 0.72)
          do
             (raylib:draw-rectangle (+ x (floor width 5))
                                    (- (+ y (round (* line-y height))) 2)
                                    (- width (* 2 (floor width 5))) 4 :black)))
  (when (game-menu-open-p view)
    (multiple-value-call #'draw-box (game-menu-area))
    (map-game-menu
     (lambda (name text x y width height)
       (let ((missing-p (member name +missing-entries+)))
         (when (and (not missing-p) (mouse-over-area-p x y width height))
           (raylib:draw-rectangle (+ x 4) y (- width 8) height :lightgray))
         (raylib:draw-text text (+ x +menu-padding+)
                           (+ y (floor (- height +menu-font-size+) 2))
                           +menu-font-size+ (if missing-p :lightgray :black)))))))

;;; Saving and loading, see saving.lisp

(defun view-state (view)
  "Return a plist with everything of VIEW, that is saved with a game."
  (let ((center (v/ (v- (vec (/ (raylib:get-screen-width) 2)
                             (/ (raylib:get-screen-height) 2))
                        (raylib:camera2d-offset (camera view)))
                    (raylib:camera2d-zoom (camera view)))))
    (list :center (let ((position (v+ (raylib:camera2d-target (camera view))
                                      (apply #'vec (map-place view (vx center) (vy center))))))
                    (list (vx position) (vy position)))
          :zoom (raylib:camera2d-zoom (camera view))
          :rotation (rotation view)
          :legend-folded-p (not (legend-open-p view))
          :groups (groups view)
          :selected-actors (selected-actors view)
          :selected-building (selected-building view))))

(defun restore-view (view state)
  "Let VIEW show the same as in STATE, see VIEW-STATE."
  (destructuring-bind (&key center zoom rotation legend-folded-p groups selected-actors selected-building
                       &allow-other-keys)
      state
    (when zoom
      (setf (raylib:camera2d-zoom (camera view)) zoom))
    (when rotation
      (setf (raylib:camera2d-rotation (camera view)) rotation))
    (when center
      (center-map-at view (first center) (second center)))
    (setf (legend-open-p view) (not legend-folded-p)
          (groups view) groups
          (selected-actors view) selected-actors
          (selected-building view) selected-building)))

(defun browse-games (mode action background)
  "Let the player choose a file to :SAVE or :LOAD a game, see FILE-BROWSER:BROWSE."
  (multiple-value-bind (file directory)
      (file-browser:browse mode
                           :title (if (eq mode :save) "Save the game" "Load a game")
                           :type +save-type+
                           :directory +save-directory+
                           :background background
                           :exit-key :key-null
                           :action action)
    (setf +save-directory+ directory)
    file))

(defun choose-saved-game (background)
  "Let the player choose a saved game. Return a list of its world, its player and the
state of its view, or nil. BACKGROUND is a function drawing everything behind."
  (let ((game nil))
    (browse-games :load
                  (lambda (file)
                    (setf game (multiple-value-list (load-game file)))
                    nil)
                  background)
    game))

;;; The gray picture of a game, that doesn't go on

(defun draw-gray (picture)
  "Draw PICTURE, a texture that was drawn into, without colors over the whole window."
  (raylib:with-shader-mode (+gray-shader+)
    (let ((texture (raylib:render-texture-texture picture))
          (width (raylib:get-screen-width))
          (height (raylib:get-screen-height)))
      (raylib:draw-texture-pro
       texture
       ;; such textures are upside down
       (raylib:make-rectangle :x 0 :y 0
                              :width (raylib:texture-width texture)
                              :height (- (raylib:texture-height texture)))
       (raylib:make-rectangle :x 0 :y 0 :width width :height height)
       (vec 0 0) 0.0 :white))))

(defun call-with-frozen-game (view function)
  "Call FUNCTION with a function, that draws the game of VIEW as a gray picture."
  (let ((picture nil)
        (size nil))
    (flet ((forget-picture ()
             (when picture
               (raylib:unload-render-texture picture)
               (setf picture nil))))
      (unwind-protect
           (funcall function
                    (lambda ()
                      (let ((new-size (list (raylib:get-screen-width)
                                            (raylib:get-screen-height))))
                        ;; at the beginning, and if the window has another size
                        (unless (equal size new-size)
                          (forget-picture)
                          (setf size new-size
                                picture (apply #'raylib:load-render-texture size))
                          (raylib:with-texture-mode (picture)
                            (draw-game view)))
                        (draw-gray picture))))
        (forget-picture)))))

(defmacro with-frozen-game ((background view) &body body)
  "Evaluate BODY, while BACKGROUND is a function drawing the game of VIEW in gray."
  `(call-with-frozen-game ,view (lambda (,background) ,@body)))

(defun centered-area (width height &optional (shift 0))
  "Return x, y, WIDTH and HEIGHT of an area in the middle of the window, SHIFT pixels lower, as
values."
  (values (floor (- (raylib:get-screen-width) width) 2)
          (+ (floor (- (raylib:get-screen-height) height) 2) shift)
          width height))

(defun resume-area ()
  "Return x, y, width and height of the button in the middle of the window as values."
  (centered-area 240 60))

(defun button-areas (number)
  "Return the areas of NUMBER big buttons side by side in the middle of the window as list of lists:
x, y, width and height."
  (destructuring-bind (x y width height) (multiple-value-list (resume-area))
    (loop with step = (+ width 20)
          repeat number
          for button-x from (- x (floor (* step (1- number)) 2)) by step
          collect (list button-x y width height))))

(defun draw-big-button (text area)
  "Draw the button with TEXT in AREA, see BUTTON-AREAS."
  (destructuring-bind (x y width height) area
    (let ((over-p (mouse-over-area-p x y width height)))
      (raylib:draw-rectangle x y width height (raylib:make-rgba 255 190 0 255))
      (raylib:draw-rectangle-lines-ex
       (raylib:make-rectangle :x x :y y :width width :height height)
       (if over-p 4.0 1.0) (if over-p :black :darkgray))
      (raylib:draw-text text (+ x (floor (- width (raylib:measure-text text 40)) 2))
                        (+ y 10) 40 :black))))

(defun wait-for-click (background buttons &key text escape)
  "Show nothing but BACKGROUND, TEXT and BUTTONS, a list of their texts, until one is clicked.
The key Escape does the same as the button with the text ESCAPE, if there is one. Return the text
of the button, or nil, if the window was closed."
  (loop with clicked = nil
        until (or clicked (raylib:window-should-close))
        do
           (let ((areas (button-areas (length buttons))))
             (when (mouse-button-pressed-p :mouse-button-left)
               (setf clicked (loop for area in areas
                                   for button in buttons
                                   when (apply #'mouse-over-area-p area)
                                     return button)))
             (when (eq (raylib:get-key-pressed) :key-escape)
               (setf clicked (or clicked escape)))
             ;; also after the click, so that the game doesn't get it as well
             (raylib:with-drawing
               (funcall background)
               (when text
                 (multiple-value-call #'draw-box (status-area text (length buttons)))
                 (draw-centered-text text (- (nth-value 1 (resume-area)) 60) 30 :black))
               (mapc #'draw-big-button buttons areas)))
        finally
           (return clicked)))

(defun pause-game (background)
  "Show nothing but BACKGROUND and the button to resume, until it is clicked or Escape is
pressed."
  (wait-for-click background (list "Resume") :escape "Resume"))

(defun ask-to-surrender (view background)
  "Ask the player, if the game of VIEW should really end."
  (when (equal "Yes" (wait-for-click background '("Yes" "No") :escape "No"
                                     :text "Are you sure you want to surrender?"))
    (setf (leaving-p view) t)))

(defun save-view (view file)
  "Save the game of VIEW to FILE."
  (save-game (world view) (player view) file (view-state view)))

(defun browse-to-save (view background)
  "Let the player choose a file and save the game of VIEW there."
  (browse-games :save
                (lambda (file)
                  (save-view (current-view view) file)
                  nil)
                background))

(defun run-dialog (view)
  "Do the dialog of VIEW: pause or save the game, tell about it, or ask, before the player leaves.
Meanwhile, no time passes, except in a network game. There, who is asked still sees, what happens."
  (let ((dialog (dialog view))
        ;; the host may send the whole world again
        (shown view))
    (setf (dialog view) nil
          ;; the button may be released somewhere else
          (press view) nil
          (area-start view) nil)
    (with-frozen-game (picture view)
      (flet ((background ()
               ;; the others don't wait
               (when (party view)
                 (advance-party (party view) (raylib:get-frame-time)))
               (cond
                 ((and (party view) (member dialog '(:leave :surrender)))
                  (setf shown (current-view shown))
                  (draw-game shown))
                 (t
                  (funcall picture)))))
        (ecase dialog
          (:pause (pause-game #'background))
          (:save (browse-to-save view #'background))
          (:about (show-about #'background))
          (:surrender (ask-to-surrender view #'background))
          (:leave (leave-as-host view #'background)))))
    (unless (eq shown view)
      (forget-textures shown))))
