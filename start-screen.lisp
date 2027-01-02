(in-package :the-world)

;;; The screen at the beginning: choose the computer players, their factions and all
;;; colors, then start. What can be chosen is defined in game.lisp. The lobby of a network
;;; game looks nearly the same, see lobby.lisp.

(defparameter +start-width+ 1000
  "The width of the panel in the middle of the start screen.")
(defparameter +start-margin+ 30
  "The space between the border of the panel and its content.")
(defparameter +start-tiles+
  '(:meadow :meadow :light-wood :hills :dense-wood :meadow :water :mountain)
  "The kinds of tiles in the background of the start screen.")
(defparameter +start-tile-size+ 128
  "The size of these tiles in pixels.")

(defparameter +style-row-height+ 40
  "The height of each line in the list of the styles of computer players.")
(defparameter +style-list-width+ 660
  "The width of this list.")

(defun start-row-height (height)
  "Return the height of the row of a participant in a window of HEIGHT."
  (clamp (floor (- height 440) (1+ (max-computers))) 44 84))

(defun start-panel-area (width height)
  "Return x, y, width and height of the panel in a window of WIDTH and HEIGHT."
  (let ((panel-height (+ 400 (* (1+ (max-computers)) (start-row-height height)))))
    (values (floor (- width +start-width+) 2)
            (max 0 (floor (- height panel-height) 2))
            +start-width+
            panel-height)))

(defun start-rows-y (y)
  "Return the y of the first participant in a panel at Y."
  (+ y 130))

(defun possible-numbers (participants)
  "Return all numbers of computer players, that are possible with the humans in PARTICIPANTS."
  (let ((humans (length (humans participants))))
    (loop for number from (if (> humans 1) 0 1) to (max-computers humans)
          collect number)))

(defun start-buttons (participants width height &key (role :alone) (index 0))
  "Return all buttons as list of lists: the choice and its x, y, width and height.
The choices are (:number number), (:color index color), (:styles index), (:faction index), (:name),
(:islands), (:start), (:load), (:host), (:join), (:about), (:options), (:leave) and (:back). ROLE is :ALONE at the
start screen, and :HOST or :GUEST in the lobby of a network game, see lobby.lisp. There, not
everybody may choose everything. INDEX is the one of the player in front of the screen."
  (multiple-value-bind (x y panel-width panel-height) (start-panel-area width height)
    (let* ((row-height (start-row-height height))
           ;; in a saved game, nothing can be changed any more
           (fixed-p (saved-p participants))
           (left-x (+ x +start-margin+))
           (right-x (+ x (- panel-width +start-margin+ 190)))
           (guest-p (eq role :guest)))
      (flet ((row-y (number button-height)
               (+ (start-rows-y y) (* number row-height)
                  (floor (- row-height button-height) 2))))
        (append
         (unless (or guest-p fixed-p)
           (loop for number in (possible-numbers participants)
                 for button-x from (+ x 310) by 54
                 collect (list (list :number number)
                               button-x (+ y panel-height -245) 44 40)))
         (loop for participant in (unless fixed-p participants)
               for number from 0
               for own-p = (= number index)
               ;; everybody chooses the own color, and the host the ones of the computers
               when (or own-p (and (getf participant :computer) (not guest-p)))
                 append (loop for color in +player-colors+
                              for color-x from (+ x 310) by 46
                              collect (list (list :color number color)
                                            color-x (row-y number 36) 36 36))
               when (and (getf participant :computer) (not guest-p))
                 collect (list (list :styles number) (+ x 598) (row-y number 40) 168 40)
               when (and (not own-p) (not guest-p))
                 collect (list (list :faction number) right-x (row-y number 40) 190 40))
         ;; the name of the player
         (unless fixed-p
           (list (list (list :name) (+ x 162) (row-y index 36) 140 36)))
         (unless (or guest-p fixed-p)
           (list (list (list :islands) right-x (+ y panel-height -245) 190 40)))
         (unless guest-p
           (list (list (list :start)
                       (+ x (floor (- panel-width 240) 2)) (+ y panel-height -90)
                       240 60)
                 (list (list :load) left-x (+ y panel-height -90) 190 60)))
         (if (eq role :alone)
             (list (list (list :about) (+ right-x 90) (+ y 30) 100 40)
                   (list (list :options) left-x (+ y 30) 100 40)
                   (list (list :host) left-x (+ y panel-height -160) 190 50)
                   (list (list :join) right-x (+ y panel-height -160) 190 50)
                   (list (list :leave) right-x (+ y panel-height -90) 190 60))
             (list (list (list :back) right-x (+ y panel-height -90) 190 60))))))))

(defun style-buttons (participants index width height)
  "Return the buttons of the list, that is open to choose the style of the computer player at INDEX of
PARTICIPANTS, like START-BUTTONS. The choices are (:style index style). The list is below the button for
it, but always inside the window."
  (destructuring-bind (x y button-width button-height)
      (rest (assoc (list :styles index) (start-buttons participants width height) :test #'equal))
    (declare (ignore button-width))
    (loop with top = (max 0 (min (+ y button-height)
                                 (- height (* (length +styles+) +style-row-height+) 4)))
          with left = (min x (- width +style-list-width+ 4))
          for (style) in +styles+
          for row-y from top by +style-row-height+
          collect (list (list :style index style) left row-y +style-list-width+ +style-row-height+))))

(defun open-list (participants open choice closed-p)
  "Return the index of the one of PARTICIPANTS, whose list of styles is open after CHOICE, or nil. Until
now it was OPEN. CLOSED-P is true, if the player has clicked or wants to close it."
  (let ((index (cond
                 ((eq (first choice) :styles) (second choice))
                 (closed-p nil)
                 (t open))))
    ;; in the lobby, others come and go meanwhile
    (when (and index (computer-at-p participants index))
      index)))

(defun close-list-p ()
  "Return true, if the player closes an open list in this frame."
  (or (mouse-button-pressed-p :mouse-button-left)
      (raylib:is-key-pressed :key-escape)))

(defun choose (participants choice)
  "Return PARTICIPANTS after CHOICE, see START-BUTTONS."
  (destructuring-bind (name &optional value color) choice
    (ecase name
      (:number (change-number participants value))
      (:color (change-color participants value color))
      (:faction (switch-faction participants value))
      (:style (change-style participants value color))
      (:islands (switch-islands participants))
      ((:name :styles :start :load :about :options :host :join :leave :back) participants))))

(defun type-letter (name code &optional (limit +name-length+))
  "Return NAME with the letter with CODE at the end, if it is possible and if it has less than
LIMIT letters."
  (if (and (< (length name) limit)
           (letter-possible-p (code-char code)))
      (format nil "~A~C" name (code-char code))
      name))

(defun delete-letter (name)
  "Return NAME without its last letter."
  (subseq name 0 (max 0 (1- (length name)))))

(defun change-name (participants name)
  "Return PARTICIPANTS, in which the player in front of the screen has NAME."
  (change-participant participants 0 :name name))

(defun complete-name (participants)
  "Return PARTICIPANTS with a usable name of the player: neither empty nor with spaces
around."
  (let ((name (string-trim " " (getf (first participants) :name))))
    (change-name participants
                 (if (string= name "")
                     (getf (first (default-participants)) :name)
                     name))))

(defun chosen-p (participants choice)
  "Return true, if CHOICE is the current one."
  (destructuring-bind (name &optional value color) choice
    (case name
      (:number (= value (- (length participants) (length (humans participants)))))
      (:color (equal color (getf (nth value participants) :color)))
      (:style (eq color (or (getf (nth value participants) :style) (first (first +styles+))))))))

(defun faction-text (participants number &optional (index 0))
  "Return the text for the faction of the one with NUMBER in PARTICIPANTS, for the player at
INDEX."
  (let ((faction (getf (nth number participants) :faction)))
    (cond
      ((eq faction :neutral) "Neutral")
      ((eq faction (getf (nth index participants) :faction)) "Your faction")
      (t "Other faction"))))

;;; Drawing

(defun draw-centered-text (text y size color)
  "Draw TEXT at Y in the middle of the window."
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

(defun islands-text (participants)
  "Return the text, that tells, where PARTICIPANTS start."
  (if (islands-p participants)
      "Different islands"
      "Same land"))

(defun draw-participant (participant own-p x y height)
  "Draw the start actors in the color of PARTICIPANT and the name. If OWN-P, it is the player in
front of the screen, whose name can be changed and is drawn by DRAW-NAME-FIELD."
  (loop for kind in +start-actors+
        for number from 0
        do
           (raylib:draw-texture-ex
            (find-texture (list kind (getf participant :color)) +actor-textures+)
            (vec (+ x (* number (- height 20))) (+ y 2))
            0.0 (/ (- height 4) (float +actor-size+ 1.0)) :white))
  (unless own-p
    (raylib:draw-text (getf participant :name)
                      (+ x (* (length +start-actors+) (- height 20)) 4)
                      (+ y (floor (- height +menu-font-size+) 2))
                      +menu-font-size+ :black)))

(defun draw-name-field (name typing-p x y width height)
  "Draw the field with the NAME of the player, with a cursor, if TYPING-P."
  (let ((text-y (+ y (floor (- height +menu-font-size+) 2)))
        (over-p (mouse-over-area-p x y width height)))
    (raylib:draw-rectangle x y width height
                           (if typing-p
                               (raylib:make-rgba 255 245 205 255)
                               :white))
    (raylib:draw-rectangle-lines-ex
     (raylib:make-rectangle :x x :y y :width width :height height)
     (if (or over-p typing-p) 3.0 1.0)
     (if (or over-p typing-p) :black :darkgray))
    (raylib:draw-text name (+ x 6) text-y +menu-font-size+ :black)
    (when (and typing-p (evenp (floor (raylib:get-time) 0.5)))
      (raylib:draw-rectangle (+ x 8 (raylib:measure-text name +menu-font-size+))
                             text-y 2 +menu-font-size+ :black))))

(defun draw-start-button (participants button)
  "Draw BUTTON, see START-BUTTONS. The current choices are marked."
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
        (when (eq name :styles)
          (draw-arrow-down (+ x width -14) (+ y (floor height 2))))
        (let ((text (case name
                      (:number (princ-to-string value))
                      (:styles (style-name (getf (nth value participants) :style)))
                      (:faction (faction-text participants value))
                      (:islands (islands-text participants))
                      (:start "Start")
                      (:load "Load game")
                      (:about "About")
                      (:options "Options")
                      (:host "Host game")
                      (:join "Join game")
                      (:back "Back")
                      (:leave "Leave game")))
              (size (case name
                      (:start 40)
                      ((:load :leave :back) 30)
                      (t +menu-font-size+))))
          (when text
            (raylib:draw-text text
                              (if (eq name :styles)
                                  (+ x 8)
                                  (+ x (floor (- width (raylib:measure-text text size))
                                              2)))
                              (+ y (floor (- height size) 2))
                              size :black)))))))

(defun draw-style-button (participants button)
  "Draw BUTTON, one of STYLE-BUTTONS: the name of the style and, how it plays."
  (destructuring-bind (choice x y width height) button
    (let ((style (third choice))
          (text-y (+ y (floor (- height +menu-font-size+) 2))))
      (raylib:draw-rectangle x y width height
                             (cond
                               ((chosen-p participants choice) (raylib:make-rgba 255 190 0 255))
                               ((mouse-over-area-p x y width height) (raylib:make-rgba 255 245 205 255))
                               (t :white)))
      (raylib:draw-rectangle-lines x y width height :darkgray)
      (raylib:draw-text (style-name style) (+ x 10) text-y +menu-font-size+ :black)
      (raylib:draw-text (getf (rest (assoc style +styles+)) :text) (+ x 176) text-y
                        +menu-font-size+ :darkgray))))

(defun draw-arrow-down (x y)
  "Draw a small triangle around X, Y, that points down: here a list can be opened."
  (raylib:draw-triangle (vec (- x 6) (- y 4)) (vec x (+ y 5)) (vec (+ x 6) (- y 4)) :darkgray))

(defun call-with-start-panel (function)
  "Draw the background and the empty panel, then call FUNCTION with x, y, width and height of the
panel."
  (raylib:with-drawing
    (raylib:clear-background :white)
    (draw-start-background)
    (multiple-value-bind (x y width height)
        (start-panel-area (raylib:get-screen-width) (raylib:get-screen-height))
      (draw-box x y width height)
      (draw-centered-text "The World" (+ y 30) 70 :black)
      (funcall function x y width height))))

(defmacro with-start-panel ((x y width height) &body body)
  "Evaluate BODY to draw into the panel at X, Y with WIDTH and HEIGHT."
  `(call-with-start-panel (lambda (,x ,y ,width ,height)
                            (declare (ignorable ,x ,y ,width ,height))
                            ,@body)))

(defun draw-start-screen (participants &key message typed (role :alone) (index 0)
                                         note warning open)
  "Draw everything to choose for PARTICIPANTS, or only MESSAGE.
TYPED is the name, while the player enters it, else nil. NOTE is a text above the lowest buttons,
WARNING one in red. See START-BUTTONS for ROLE and INDEX, and OPEN-LIST for OPEN."
  (with-start-panel (x y panel-width panel-height)
    (if message
        (draw-centered-text message (+ y (floor panel-height 2)) 30 :darkgray)
        (let ((row-height (start-row-height (raylib:get-screen-height)))
              (right-x (+ x (- panel-width +start-margin+ 190)))
              (fixed-p (saved-p participants))
              (warning (or warning
                           (unless (or (eq role :guest) (saved-p participants)
                                       (opponents-p participants))
                             "Without opponents there is nothing to win"))))
          (cond
            (fixed-p
             (draw-centered-text "A saved game. Others need the same name as in it"
                                 (+ y panel-height -235) +menu-font-size+ :darkgray))
            ((eq role :guest)
             (raylib:draw-text (islands-text participants)
                               right-x (+ y panel-height -235) +menu-font-size+ :darkgray))
            (t
             (raylib:draw-text "Computer players"
                               (+ x +start-margin+) (+ y panel-height -235)
                               +menu-font-size+ :black)))
          (loop for participant in participants
                for number from 0
                for own-p = (= number index)
                for row-y from (start-rows-y y) by row-height
                do
                   (draw-participant participant (and own-p (not fixed-p))
                                     (+ x +start-margin+) row-y row-height)
                when (getf participant :absent)
                  do
                     (raylib:draw-text "Not here yet" (+ x 310)
                                       (+ row-y (floor (- row-height +menu-font-size+) 2))
                                       +menu-font-size+ :gray)
                when (and (getf participant :computer) (or fixed-p (eq role :guest)))
                  do
                     (raylib:draw-text (style-name (getf participant :style)) (+ x 608)
                                       (+ row-y (floor (- row-height +menu-font-size+) 2))
                                       +menu-font-size+ :darkgray)
                when (or own-p fixed-p (eq role :guest))
                  do
                     (raylib:draw-text (if own-p
                                           "You"
                                           (faction-text participants number index))
                                       right-x
                                       (+ row-y (floor (- row-height +menu-font-size+) 2))
                                       +menu-font-size+ :darkgray))
          (when warning
            (draw-centered-text warning (+ y panel-height -190) +menu-font-size+ :maroon))
          (draw-centered-text (or note "Play via network")
                              (+ y panel-height -145) +menu-font-size+ :black)
          (dolist (button (start-buttons participants (raylib:get-screen-width)
                                         (raylib:get-screen-height)
                                         :role role :index index))
            (if (equal (first button) '(:name))
                (apply #'draw-name-field
                       (or typed (getf (nth index participants) :name)) typed (rest button))
                (draw-start-button participants button)))
          (when open
            (dolist (button (style-buttons participants open (raylib:get-screen-width)
                                           (raylib:get-screen-height)))
              (draw-style-button participants button)))))))

;;; Choosing

(defun clicked-choice (buttons)
  "Return the choice of the one of BUTTONS, that is clicked in this frame, or nil."
  (when (mouse-button-pressed-p :mouse-button-left)
    (first (find-if (lambda (button)
                      (apply #'mouse-over-area-p (rest button)))
                    buttons))))

(defun key-choice (key)
  "Return the choice for KEY or nil."
  (let ((number (position key +number-keys+)))
    (cond
      ((member key '(:key-enter :key-kp-enter)) (list :start))
      ((and number (<= number (max-computers))) (list :number number)))))

(defun typed-name (name key &optional (limit +name-length+))
  "Return NAME after everything typed in this frame, with at most LIMIT letters. KEY is the
pressed one."
  (loop for code = (raylib:get-char-pressed)
        while (plusp code)
        do
           (setf name (type-letter name code limit)))
  (if (eq key :key-backspace)
      (delete-letter name)
      name))

(defun read-choice (buttons typed text &key (field '(:name)) (limit +name-length+))
  "Return as values: what the player chooses in this frame or nil, the text that is still typed or
nil, the text that is complete now or nil, and true, if it was completed with Enter. BUTTONS are
like the ones of START-BUTTONS. TYPED is the text typed until now or nil. A click at the button
with the choice FIELD lets the player type TEXT again, with at most LIMIT letters, until Enter is
pressed or something else is clicked."
  (handle-window-keys)
  (let* ((key (raylib:get-key-pressed))
         (click (clicked-choice buttons))
         (enter-p (and (member key '(:key-enter :key-kp-enter)) t))
         ;; also without typing, to forget the letters pressed before
         (new-text (typed-name (or typed "") key limit)))
    (cond
      ((and (null typed) (equal click field))
       (values click text nil nil))
      ((null typed)
       (let ((choice (or click (key-choice key))))
         (values (when (assoc choice buttons :test #'equal) choice) nil nil nil)))
      ((or enter-p
           (and (mouse-button-pressed-p :mouse-button-left)
                (not (equal click field))))
       (values click nil new-text enter-p))
      (t
       (values nil new-text nil nil)))))

(defun choose-participants (&optional (participants (default-participants)))
  "Show the start screen with PARTICIPANTS, until the player starts the game.
Return the participants, or nil, if the player wants to leave or has closed the window.
The second value is the loaded game, see CHOOSE-SAVED-GAME, or nil, and the third one the party of
a network game, see network.lisp, or nil."
  (loop with typed = nil
        with warning = nil
        with open = nil
        until (raylib:window-should-close)
        do
           (multiple-value-bind (choice still-typed name)
               (read-choice (if open
                                (style-buttons participants open (raylib:get-screen-width)
                                               (raylib:get-screen-height))
                                (start-buttons participants (raylib:get-screen-width)
                                               (raylib:get-screen-height)))
                            typed (getf (first participants) :name))
             (setf typed still-typed
                   open (open-list participants open choice (close-list-p)))
             (when name
               (setf participants (complete-name (change-name participants name))))
             (when choice
               (setf participants (choose participants choice)
                     warning nil))
             ;; at first a frame, so that the next screen doesn't get the same click
             (when (member (first choice) '(:load :host :join :about :options))
               (draw-start-screen participants))
             (case (first choice)
               (:start
                ;; it takes some seconds to create the world
                (draw-start-screen participants :message "Creating the world ...")
                (return participants))
               (:leave
                (return nil))
               (:about
                (show-about #'draw-start-background))
               (:options
                (show-options #'draw-start-background))
               (:load
                (let ((saved-game (choose-saved-game #'draw-start-background)))
                  (when saved-game
                    (return (values participants saved-game)))))
               (:host
                (multiple-value-bind (host own-participants problem) (host-game participants)
                  (setf participants own-participants
                        warning problem)
                  (when host
                    (return (values participants nil host)))))
               (:join
                (let ((visit (join-game (getf (first participants) :name))))
                  (when visit
                    (return (values (take-name participants visit) nil visit))))))
             (unless (raylib:window-should-close)
               (draw-start-screen participants :typed typed :warning warning :open open)))))

(defun take-name (participants visit)
  "Return PARTICIPANTS with the name, that the player has got at the host of VISIT. With the same
one it is possible to return to the game."
  (let ((index (own-index visit)))
    (if index
        (change-name participants (getf (nth index (participants visit)) :name))
        participants)))
