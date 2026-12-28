(in-package :the-world)

;;; The screen at the beginning: choose the computer players, their factions and all
;;; colors, then start. What can be chosen is defined in game.lisp.

(defparameter +start-width+ 820
  "The width of the panel in the middle of the start screen.")
(defparameter +start-margin+ 30
  "The space between the border of the panel and its content.")
(defparameter +start-tiles+
  '(:meadow :meadow :light-wood :hills :dense-wood :meadow :water :mountain)
  "The kinds of tiles in the background of the start screen.")
(defparameter +start-tile-size+ 128
  "The size of these tiles in pixels.")

(defun start-row-height (height)
  "Return the height of the row of a participant in a window of HEIGHT."
  (clamp (floor (- height 380) (1+ (max-computers))) 44 84))

(defun start-panel-area (width height)
  "Return x, y, width and height of the panel in a window of WIDTH and HEIGHT."
  (let ((panel-height (+ 340 (* (1+ (max-computers)) (start-row-height height)))))
    (values (floor (- width +start-width+) 2)
            (max 0 (floor (- height panel-height) 2))
            +start-width+
            panel-height)))

(defun start-rows-y (y)
  "Return the y of the first participant in a panel at Y."
  (+ y 200))

(defun start-buttons (participants width height)
  "Return all buttons as list of lists: the choice and its x, y, width and height.
The choices are (:number number), (:color index color), (:faction index), (:start)."
  (multiple-value-bind (x y panel-width panel-height) (start-panel-area width height)
    (let ((row-height (start-row-height height)))
      (append
       (loop for number from 1 to (max-computers)
             collect (list (list :number number)
                           (+ x 310 (* 54 (1- number))) (+ y 130) 44 40))
       (loop for participant in participants
             for index from 0
             for row-y = (+ (start-rows-y y) (* index row-height))
             append (loop for color in +player-colors+
                          for number from 0
                          collect (list (list :color index color)
                                        (+ x 310 (* 46 number))
                                        (+ row-y (floor (- row-height 36) 2))
                                        36 36))
             when (getf participant :computer)
               collect (list (list :faction index)
                             (+ x (- panel-width +start-margin+ 190))
                             (+ row-y (floor (- row-height 40) 2))
                             190 40))
       (list (list (list :start)
                   (+ x (floor (- panel-width 240) 2)) (+ y panel-height -90)
                   240 60))))))

(defun choose (participants choice)
  "Return PARTICIPANTS after CHOICE, see START-BUTTONS."
  (destructuring-bind (name &optional value color) choice
    (ecase name
      (:number (change-number participants value))
      (:color (change-color participants value color))
      (:faction (switch-faction participants value))
      (:start participants))))

(defun chosen-p (participants choice)
  "Return true, if CHOICE is the current one."
  (destructuring-bind (name &optional value color) choice
    (case name
      (:number (= value (1- (length participants))))
      (:color (equal color (getf (nth value participants) :color))))))

(defun faction-text (participant)
  (if (eq (getf participant :faction) :own)
      "Your faction"
      "Other faction"))

;;; Drawing

(defun draw-centered-text (text y size color)
  (raylib:draw-text text
                    (floor (- (raylib:get-screen-width)
                              (raylib:measure-text text size))
                           2)
                    y size color))

(defun draw-start-background ()
  "Cover the window with pale tiles."
  (loop for ix from 0 to (floor (raylib:get-screen-width) +start-tile-size+)
        do
           (loop for iy from 0 to (floor (raylib:get-screen-height)
                                         +start-tile-size+)
                 ;; looks like chance, but is the same in each frame
                 for kind = (nth (mod (+ (* ix ix 7) (* iy iy 3) (* 5 ix iy) iy)
                                      (length +start-tiles+))
                                 +start-tiles+)
                 do
                    (raylib:draw-texture-ex
                     (find-texture kind +tile-textures+)
                     (vec (* ix +start-tile-size+) (* iy +start-tile-size+))
                     0.0 (/ +start-tile-size+ (float +tile-width+ 1.0)) :white)))
  (raylib:draw-rectangle 0 0 (raylib:get-screen-width) (raylib:get-screen-height)
                         (raylib:make-rgba 255 255 255 120)))

(defun draw-participant (participant x y height)
  "Draw the start actors in the color of PARTICIPANT and the name."
  (loop for kind in +start-actors+
        for number from 0
        do
           (raylib:draw-texture-ex
            (find-texture (list kind (getf participant :color)) +actor-textures+)
            (vec (+ x (* number (- height 20))) (+ y 2))
            0.0 (/ (- height 4) (float +actor-size+ 1.0)) :white))
  (raylib:draw-text (getf participant :name)
                    (+ x (* (length +start-actors+) (- height 20)) 4)
                    (+ y (floor (- height +menu-font-size+) 2))
                    +menu-font-size+ :black))

(defun draw-start-button (participants button)
  (destructuring-bind (choice x y width height) button
    (destructuring-bind (name &optional value color) choice
      (let ((chosen-p (chosen-p participants choice))
            (over-p (mouse-over-area-p x y width height)))
        (raylib:draw-rectangle x y width height
                               (cond
                                 (color (apply #'raylib:make-rgba
                                               (append color '(255))))
                                 ((or chosen-p (eq name :start))
                                  (raylib:make-rgba 255 190 0 255))
                                 (t :lightgray)))
        (raylib:draw-rectangle-lines-ex
         (raylib:make-rectangle :x x :y y :width width :height height)
         (if (or over-p (and color chosen-p)) 4.0 1.0)
         (if (or over-p chosen-p) :black :darkgray))
        (when (and color chosen-p)
          (raylib:draw-circle (+ x (floor width 2)) (+ y (floor height 2))
                              6.0 :white))
        (let ((text (case name
                      (:number (princ-to-string value))
                      (:faction (faction-text (nth value participants)))
                      (:start "Start")))
              (size (if (eq name :start) 40 +menu-font-size+)))
          (when text
            (raylib:draw-text text
                              (+ x (floor (- width (raylib:measure-text text size))
                                          2))
                              (+ y (floor (- height size) 2))
                              size :black)))))))

(defun draw-start-screen (participants &optional message)
  "Draw everything to choose for PARTICIPANTS, or only MESSAGE."
  (raylib:with-drawing
    (raylib:clear-background :white)
    (draw-start-background)
    (let ((width (raylib:get-screen-width))
          (height (raylib:get-screen-height)))
      (multiple-value-bind (x y panel-width panel-height)
          (start-panel-area width height)
        (draw-box x y panel-width panel-height)
        (draw-centered-text "The World" (+ y 30) 70 :black)
        (cond
          (message
           (draw-centered-text message (+ y (floor panel-height 2)) 30 :darkgray))
          (t
           (raylib:draw-text "Computer players" (+ x +start-margin+) (+ y 140)
                             +menu-font-size+ :black)
           (loop with row-height = (start-row-height height)
                 for participant in participants
                 for row-y from (start-rows-y y) by row-height
                 do
                    (draw-participant participant (+ x +start-margin+) row-y
                                      row-height)
                 unless (getf participant :computer)
                   do
                      (raylib:draw-text "You"
                                        (+ x (- panel-width +start-margin+ 190))
                                        (+ row-y (floor (- row-height
                                                           +menu-font-size+)
                                                        2))
                                        +menu-font-size+ :darkgray))
           (unless (opponents-p participants)
             (draw-centered-text "Without opponents there is nothing to win"
                                 (+ y panel-height -122) +menu-font-size+ :maroon))
           (dolist (button (start-buttons participants width height))
             (draw-start-button participants button))))))))

;;; Choosing

(defun start-choice (participants)
  "Return, what the player chooses in this frame, or nil."
  (case (raylib:get-key-pressed)
    ((:key-enter :key-kp-enter) (list :start))
    (:key-one (list :number 1))
    (:key-two (list :number 2))
    (:key-three (list :number 3))
    (:key-four (list :number 4))
    (:key-five (list :number 5))
    (t
     (when (mouse-button-pressed-p :mouse-button-left)
       (first (find-if (lambda (button)
                         (apply #'mouse-over-area-p (rest button)))
                       (start-buttons participants (raylib:get-screen-width)
                                      (raylib:get-screen-height))))))))

(defun choose-participants (&optional (participants (default-participants)))
  "Show the start screen with PARTICIPANTS, until the player starts the game.
Return the participants, or nil, if the window was closed."
  (loop until (raylib:window-should-close)
        do
           (let ((choice (start-choice participants)))
             (when choice
               (setf participants (choose participants choice)))
             (when (equal choice '(:start))
               ;; it takes some seconds to create the world
               (draw-start-screen participants "Creating the world ...")
               (return participants))
             (draw-start-screen participants))))
