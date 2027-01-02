(in-package :the-world)

;;; Everything GUI-related: camera, input, drawing and the main window.

(defparameter +menu-width+ 330)
(defparameter +menu-margin+ 30
  "Distance of the menu to the left, upper and lower border of the window.")
(defparameter +menu-padding+ 10
  "Distance of the text to the borders of the menu.")
(defparameter +menu-font-size+ 20)
(defparameter +hamburger-size+ 40
  "Width and height of the button for the menu of the game, see game-menu.lisp.")
(defparameter +player-list-width+ 280
  "The width of the list of all players below the minimap.")
(defparameter +actor-row-height+ 36
  "Height of one actor in the unfolded actors-menu.")
(defparameter +actors-menu-width+ 200)
(defparameter +actor-size+ 160
  "Width and height of an actor's texture.")
(defparameter +actor-stack-step+ 12
  "Shift between the images of several actors of the same kind on a tile.")
(defparameter +actor-stack-max+ 5
  "Maximum number of images drawn for actors of the same kind on a tile.")
(defparameter +selection-box-rows+ 5
  "Maximum number of rows in the box showing the selected actors.")
(defparameter +popup-rows+ 10
  "Maximum number of rows in the popup, more are reached with the wheel.")

;;; How moving actors look like

(defparameter +jump-seconds+ 1.2
  "Time of a jump from one tile to the next. If an actor needs longer for a tile,
it rests between the jumps, if it is faster, the jumps are shorter.")
(defparameter +jump-height+ 0.35
  "Height of a jump in tiles.")
(defparameter +jump-heights+
  '((:dragon . 0.25) (:goose . 0.2) (:colibri . 0.15)
    ;; they stay on the water
    (:swan . 0.05) (:ship . 0.04) (:paper-ship . 0.04)
    ;; short legs
    (:dwarf . 0.2) (:caravan . 0.08))
  "Kind of actor -> height of its jumps, if it isn't +JUMP-HEIGHT+.")

(defparameter +path-color+ nil
  "Color of the line to the target of a moving actor as list of red, green and
blue from 0 to 255, f.e. (240 130 20), or nil for the color of the player.")
(defparameter +path-pattern+ '(0 14)
  "Pattern of this line: the lengths of a dash and of the gap after it in pixels
of the screen, and so on. A dash of the length 0 is a dot. Examples:
(0 14)        dots
(16 12)       dashes
(16 10 0 10)  dashes and dots by turns
nil           a continuous line")
(defparameter +path-width+ 6
  "Width of this line in pixels of the screen, or nil to not show it.")

;;; How attacks look like

(defparameter +attack-looks+
  '((:bow         :shape :arrow :color (60 40 20) :size 60)
    (:crossbow    :shape :arrow :color (20 20 20) :size 44)
    (:long-bolt   :shape :arrow :color (20 20 20) :size 70)
    (:thunder-bolt :shape :arrow :color (230 150 0) :size 90)
    (:cannon      :shape :ball  :color (30 30 30) :size 16)
    (:fire-breath :shape :flame :color (240 110 20) :size 34)
    (:fireball    :shape :flame :color (240 80 20) :size 26)
    (:lightning   :shape :bolt  :color (250 190 0) :size 12)
    (:frost       :shape :snow  :color (90 190 250) :size 24)
    (:catapult    :shape :ball  :color (50 50 50) :size 24)
    (:ballista    :shape :arrow :color (20 20 20) :size 90)
    (:heal        :shape :glow  :color (40 190 90) :size 70))
  "Kind of attack -> how it is drawn, while it is flying, direct attacks don't need it:
:SHAPE  :arrow, :ball, :flame (a ball with a tail of fire), :snow (one with flakes),
        :bolt (from the actor to the target) or :glow (around the target only).
:COLOR  list of red, green and blue from 0 to 255.
:SIZE   length of an arrow, radius of a ball or a glow, width of a bolt. A tile
        is 256 wide.
What is seen after the hit is defined by +IMPACTS+ in effects.lisp.")
(defparameter +word-pixels+ 15
  "The words of fights are at least so many pixels of the window high.")
(defparameter +effect-zoom+ 0.1
  "If the map is smaller than this, the effects of attacks aren't drawn.")
(defparameter +strike-seconds+ 0.35
  "How long an actor dashes forward to strike with a direct attack.")

(defclass view ()
  ((world :initarg :world :accessor world)
   (shown-player :initarg :player :accessor shown-player
                 :documentation "The player, at whom the map was centered last.")
   (player :initarg :player :accessor player
           :documentation "The player in front of the screen.")
   (camera :initform (make-camera) :initarg :camera :accessor camera)
   (pointed-tile :initform nil :accessor pointed-tile
                 :documentation "The tile, that was under the mouse-pointer last.")
   (selected-tile :initform nil :accessor selected-tile
                  :documentation "The tile clicked last or nil. Only its building
gets a frame, see FRAMED-P.")
   (chosen-action :initform nil :accessor chosen-action
                  :documentation "The action, for which a tile has to be selected
now, or nil, see CURRENT-ACTION.")
   (area-start :initform nil :accessor area-start
               :documentation "The tile, where the player has started to select an
area with the mouse, or nil.")
   (popup-tile :initform nil :accessor popup-tile
               :documentation "The tile, whose actors are listed in the popup, or
nil, if it is closed.")
   (popup-actors :initform nil :accessor popup-actors
                 :documentation "The actors selected with the rubber band, that are
listed in the popup, or nil, if it is for the tile.")
   (popup-sides :initform nil :accessor popup-sides
                :documentation "For these actors: list of the places on the map at the right of the
rightmost one and at the left of the leftmost one, where the popup may be.")
   (turning :initform nil :accessor turning
            :documentation "While the compass is dragged: the angle between the rotation of the map
and the direction of the pointer. Otherwise nil.")
   (routes :initform (make-hash-table :test 'equal) :reader routes
           :documentation "List of the coords of a trading partner and an outpost -> the coords on the way
between them, see ROUTE-WAY.")
   (legend-open-p :initform t :accessor legend-open-p
                  :documentation "True, if the legend of the symbols is unfolded.")
   (legend-first :initform 0 :accessor legend-first
                 :documentation "The number of the symbol, the legend is scrolled to.")
   (legend-grip :initform nil :accessor legend-grip
                :documentation "While the scrollbar of the legend is dragged: where the pointer holds
the part to drag, in pixels from its upper end. Otherwise nil.")
   (compass-click :initform nil :accessor compass-click
                  :documentation "The time of the last click at the compass or nil, see DOUBLE-CLICK-P.")
   (press :initform nil :accessor press
          :documentation "While the mouse-button is pressed on the map: list of the
position there, the tile and the moving actor or nil. Otherwise nil.")
   (popup-first :initform 0 :accessor popup-first
                :documentation "Number of rows scrolled away in the popup.")
   (selected-actors :initform nil :accessor selected-actors)
   (groups :initform nil :accessor groups
           :documentation "Alist: number from 1 to 9 -> the remembered actors.")
   (selected-building :initform nil :accessor selected-building
                      :documentation "The selected building or nil. Either a building
or actors are selected, but not both.")
   (actors-menu-open-p :initform nil :accessor actors-menu-open-p
                       :documentation "True, if the actors-menu is unfolded.")
   (minimap-texture :initform nil :accessor minimap-texture
                    :documentation "The painted ground of the minimap or nil.")
   (minimap-time :initform 0 :accessor minimap-time
                 :documentation "Time, when it has to be painted again.")
   (submenu :initform nil :accessor submenu
            :documentation "The menu, that is unfolded beside the selected farmers: :BUILD-MENU,
:GATHER-MENU or nil.")
   (work-choice :initform nil :accessor work-choice
                :documentation "The tile of a building, for which the selected farmers still have to
be told, what to harvest there, or nil.")
   (fog-texture :initform nil :accessor fog-texture
                :documentation "Texture with the fog, a pixel for each tile, or nil.")
   (fog :initform nil :accessor fog
        :documentation "Array: how thick the fog is on each tile, from 0 to 255.")
   (fog-number :initform nil :accessor fog-number
               :documentation "Number of explored tiles, for which FOG is complete.")
   (mist :initform nil :accessor mist
         :documentation "Array like FOG for the explored tiles out of sight.")
   (mist-number :initform nil :accessor mist-number
                :documentation "What the player saw, when MIST was complete.")
   (party :initform nil :accessor party
          :documentation "The others in a network game, see network.lisp, or nil.")
   (leaving-p :initform nil :accessor leaving-p
              :documentation "True, if the player wants to go back to the start screen.")
   (game-menu-open-p :initform nil :accessor game-menu-open-p
                     :documentation "True, if the menu for the game is unfolded, see
game-menu.lisp.")
   (messages :initform nil :accessor messages
             :documentation "The latest messages for the player, the oldest first. Each is a list
of the text, how often it has happened, the time and the color.")
   (shown-news :initform 0 :accessor shown-news
               :documentation "Number of the latest news of the player, that was shown.")
   (dialog :initform nil :accessor dialog
           :documentation "What interrupts the game with the next frame, :PAUSE, :SAVE,
:OPTIONS, :ABOUT, :SURRENDER or :LEAVE, or nil.")
   (chat-text :initform nil :accessor chat-text
              :documentation "While the chat is open: the text typed until now. Otherwise nil, see
chat.lisp.")
   (shown-chat :initform 0 :accessor shown-chat
               :documentation "Number of the latest line of the chat, that was shown.")
   (sighted :initform nil :accessor sighted
            :documentation "Hash-table: id of an enemy -> time in seconds, when it was seen the last
time, or nil at the beginning, see NEW-ENEMIES.")
   (resting :initform (make-hash-table :test 'eq) :accessor resting
            :documentation "Actor -> time, since when it is idle, see SHOWN-GLIMPSE.")
   (poses :initform (make-hash-table :test 'eq) :accessor poses
          :documentation "Actor -> (dx dy scale), how it is currently drawn
relative to its location."))
  (:documentation "What the player in front of the screen sees and has selected."))

(defun give-order (view &rest order)
  "Let the player in front of the screen give ORDER. Return true, if it is possible. A guest in
a network game doesn't know it at once, see SUBMIT-ORDER."
  (if (party view)
      (submit-order (session (party view)) (player view) order)
      (execute-order (world view) (player view) order)))

;;; The map can be turned with the compass, by the rotation of the camera (in degrees, clockwise).
;;; The ground turns with it. Whatever stands there is drawn upright: buildings, actors, symbols.
;;; So there are two kinds of coordinates: the ones on the map, and the ones, whose axes are
;;; parallel to the window.

(defun rotation (view)
  "Return, how far the map is turned, in degrees, clockwise. It is 0, if north is at the top."
  (raylib:camera2d-rotation (camera view)))

(defun upright-place (view x y)
  "Return the place X, Y on the map [x, y], as if the map was turned around its corner, so the axes
are parallel to the window."
  (if (zerop (rotation view))
      (list x y)
      (turned (list x y) '(0 0) (rotation view))))

(defun map-place (view x y)
  "Return the place on the map, that belongs to X, Y of UPRIGHT-PLACE."
  (if (zerop (rotation view))
      (list x y)
      (turned (list x y) '(0 0) (- (rotation view)))))

(defun screen-place (view x y)
  "Return, where the place X, Y on the map is in the window, as list."
  (let ((place (raylib:get-world-to-screen-2d (vec x y) (camera view))))
    (list (vx place) (vy place))))

(defun tile-center (tile)
  "Return the center of TILE on the map as list."
  (destructuring-bind (x y) (coords tile)
    (list (* (+ x 1/2) +tile-width+) (* (+ y 1/2) +tile-height+))))

(defun tile-corner (view tile right down)
  "Return, where in the window a corner of the upright TILE is, as list. RIGHT and DOWN are 0 or 1."
  (apply #'screen-place view
         (mapcar #'+ (tile-center tile)
                 (map-place view (* (- right 1/2) +tile-width+) (* (- down 1/2) +tile-height+)))))

(defun call-upright (function view x y)
  "Call FUNCTION, while everything is drawn upright, turned around the place X, Y on the map."
  (cond
    ((zerop (rotation view))
     (funcall function))
    (t
     (rlgl:push-matrix)
     (unwind-protect
          (progn
            (rlgl:translate-f (float x 1.0) (float y 1.0) 0.0)
            (rlgl:rotate-f (float (- (rotation view)) 1.0) 0.0 0.0 1.0)
            (rlgl:translate-f (float (- x) 1.0) (float (- y) 1.0) 0.0)
            (funcall function))
       (rlgl:pop-matrix)))))

(defmacro upright ((view x y) &body body)
  "Evaluate BODY, while everything is drawn upright, see CALL-UPRIGHT."
  `(call-upright (lambda () ,@body) ,view ,x ,y))

(defmacro upright-at-tile ((view tile) &body body)
  "Evaluate BODY, while everything is drawn upright, turned around the center of TILE."
  `(apply #'call-upright (lambda () ,@body) ,view (tile-center ,tile)))

;;; What the player has explored, see exploring.lisp

(defun seen-p (view coords)
  "Return true, if the player may know, what is at COORDS."
  (known-p (player view) coords))

(defun shown-actors (view tile)
  "Return the actors on TILE, the player may know of: the own ones and all in sight."
  (remove-if-not (lambda (actor) (object-known-p (player view) actor))
                 (get-actors (world view) (coords tile))))

(defun shown-building (view tile)
  "Return the building on TILE, if there is one and the player has seen it, or nil."
  (when (and (overlay tile)
             (object-known-p (player view) (overlay tile)))
    (overlay tile)))

(defparameter +fog-seconds+ 1.0
  "How long it takes, until the fog has cleared at an explored tile.")

(defun clear-fog (view seconds)
  "Let the fog get thinner on all explored tiles. Return true, if it has changed.
At the beginning, they are clear at once."
  (let ((number (explored-number (player view)))
        (explored (explored (player view)))
        (size (size (playfield (world view)))))
    (when (and explored (not (eql number (fog-number view))))
      (let* ((first-time-p (null (fog view)))
             (fog (or (fog view)
                      (setf (fog view)
                            (make-array size :element-type '(unsigned-byte 8)
                                             :initial-element 255))))
             (step (if first-time-p
                       255
                       (max 1 (ceiling (* 255 seconds) +fog-seconds+))))
             (changing-p nil))
        (declare (type (simple-array (unsigned-byte 8) (* *)) fog)
                 (type (simple-array bit (* *)) explored)
                 (type fixnum step))
        (dotimes (i (array-total-size fog))
          (let ((thickness (row-major-aref fog i)))
            (when (and (plusp thickness)
                       (plusp (row-major-aref explored i)))
              (let ((next (max 0 (- thickness step))))
                (setf (row-major-aref fog i) next)
                (when (plusp next)
                  (setf changing-p t))))))
        (unless changing-p
          (setf (fog-number view) number))
        t))))

(defun move-mist (view seconds)
  "Let the mist cover the explored tiles, that are out of sight, and leave the others.
Return true, if it has changed. At the beginning, it is there at once."
  (let* ((player (player view))
         (number (visible-number player))
         (visible (visible player))
         (explored (explored player))
         (signature (list number (explored-number player))))
    (when (and visible explored (not (equal signature (mist-number view))))
      (let* ((first-time-p (null (mist view)))
             (mist (or (mist view)
                       (setf (mist view)
                             (make-array (size (playfield (world view)))
                                         :element-type '(unsigned-byte 8)
                                         :initial-element 0))))
             (step (if first-time-p
                       255
                       (max 1 (ceiling (* 255 seconds) +fog-seconds+))))
             (changing-p nil))
        (declare (type (simple-array (unsigned-byte 8) (* *)) mist)
                 (type (simple-array bit (* *)) visible explored)
                 (type fixnum step))
        (dotimes (i (array-total-size mist))
          (let ((old (row-major-aref mist i))
                (goal (if (and (plusp (row-major-aref explored i))
                               (zerop (row-major-aref visible i)))
                          255
                          0)))
            (unless (= old goal)
              (let ((next (if (< old goal)
                              (min goal (+ old step))
                              (max goal (- old step)))))
                (setf (row-major-aref mist i) next)
                (unless (= next goal)
                  (setf changing-p t))))))
        (unless changing-p
          (setf (mist-number view) signature))
        t))))

(defun draw-fog (view)
  "Cover all tiles, that aren't explored, and thinly the ones out of sight."
  (destructuring-bind (width height) (size (playfield (world view)))
    (unless (fog-texture view)
      (setf (fog-texture view) (make-pixel-texture width height))
      ;; the fog changes smoothly from tile to tile
      (raylib:set-texture-filter (fog-texture view) 1) ; bilinear
      (raylib:set-texture-wrap (fog-texture view) :texture-wrap-clamp))
    (let* ((seconds (raylib:get-frame-time))
           (fog-p (clear-fog view seconds))
           (mist-p (move-mist view seconds)))
      (when (and (or fog-p mist-p) (fog view) (mist view))
        (paint-fog (fog-texture view) (fog view) (mist view))))
    (set-shader-time +fog-shader+ +fog-time+ (raylib:get-time))
    (raylib:with-shader-mode (+fog-shader+)
      (raylib:draw-texture-pro
       (fog-texture view)
       (raylib:make-rectangle :x 0 :y 0 :width width :height height)
       (raylib:make-rectangle :x 0 :y 0 :width (* width +tile-width+)
                              :height (* height +tile-height+))
       (vec 0 0) 0.0 :white))))

(defun menu-area ()
  "Return x, y, width and height of the menu in screen coordinates as values."
  (values +menu-margin+
          +menu-margin+
          +menu-width+
          (max 0 (- (raylib:get-screen-height) (* 2 +menu-margin+)))))

(defun menu-line-height ()
  "Return the height of a line of text in the menu."
  (+ +menu-font-size+ 2))

(defun actors-menu-header-height ()
  "Return the height of the line to unfold the actors-menu, which is for testing."
  (if (feature-p :testing)
      (+ (menu-line-height) 8)
      0))

(defun actors-menu-area ()
  "Return x, y, width and height of the unfolded actors-menu as values.
It is attached to the right side of the menu."
  (multiple-value-bind (x y width) (menu-area)
    (values (+ x width)
            y
            +actors-menu-width+
            (+ (* (length +actors+) +actor-row-height+)
               (* 2 +menu-padding+)))))

(defun make-camera ()
  "Return the initial camera onto the world."
  (cl-raylib:make-camera2d
   :offset (vec 0 0)
   :target (vec 0 0)
   :rotation 0.0
   :zoom 0.5))

(defun building-progress (building)
  "Return, how much of BUILDING is built, from 0 to 1."
  (if (finished-p building)
      1
      (- 1 (/ (seconds-left building)
              (kind-property +overlays+ (kind building) :seconds)))))

(defparameter +exhausted-tint+ '(150 150 150 255)
  "Color (red, green, blue, alpha) to darken buildings with nothing left to harvest.")

(defun seen-exhausted-p (world building player)
  "Return true, if BUILDING is exhausted and PLAYER may know it.
For others it isn't shown, as it would tell, if the owner has found gold."
  (and (eq (owner building) player)
       (exhausted-p world building)))

(defun shown-building-glimpse (view building time)
  "Return the values of CURRENT-GLIMPSE for the finished BUILDING at TIME, if the player sees it
now. In the mist, it stands still."
  (when (and (>= (raylib:camera2d-zoom (camera view)) +glimpse-zoom+)
             (visible-p (player view) (coords building)))
    (current-glimpse (kind building) (building-number building) time 0 +building-glimpses+)))

(defvar *parts-owner* nil
  "While the image of a building is drawn in parts: its owner.")

(defun draw-building-motion (view building x y)
  "Draw at X, Y, what moves all the time at the finished BUILDING, if the player sees it now."
  (when (and (>= (raylib:camera2d-zoom (camera view)) +glimpse-zoom+)
             (visible-p (player view) (coords building)))
    (multiple-value-bind (motion passed)
        (constant-motion (kind building) (building-number building) (raylib:get-time)
                         :table +building-motions+)
      (when motion
        (loop for (kind . properties) in (glimpse-parts motion passed)
              do
                 (apply #'draw-part kind nil x y 1 :white properties))))))

(defparameter +missing-color+ '(215 40 40)
  "Color of the bar of a building, that waits for resources.")

(defun shown-missing (view building)
  "Return a plist of the resources, for which BUILDING (or nil) waits, or nil. Only its owner sees it."
  (when (and building (eq (owner building) (player view)))
    (missing-for-building building)))

(defun missing-texts (missing)
  "Return a text for each resource of the plist MISSING, f.e. \"30 wood missing!\"."
  (loop for (resource amount) on missing by #'cddr
        collect (format nil "~D ~(~A~) missing!" amount (kind-name resource))))

(defun draw-building (view building x y)
  "Draw BUILDING at X, Y, pale and with a bar of progress, if it is unfinished.
The bar is red, if nobody is working on it, and completely red, if resources are missing. An
exhausted building is dark."
  (cond
    ((finished-p building)
     (let ((texture (texture-of building))
           (tint (if (seen-exhausted-p (world view) building (player view))
                     (apply #'raylib:make-rgba +exhausted-tint+)
                     :white)))
       (multiple-value-bind (motion passed)
           (shown-building-glimpse view building (raylib:get-time))
         (if motion
             (let ((*parts-owner* (owner building)))
               (loop for (kind . properties) in (glimpse-parts motion passed)
                     do
                        (apply #'draw-part kind texture x y 1 tint properties)))
             (raylib:draw-texture texture x y tint)))
       (draw-building-motion view building x y)))
    (t
     (raylib:draw-texture (texture-of building) x y
                          (raylib:make-rgba 255 255 255 110))
     (raylib:draw-rectangle (+ x 28) (+ y 226) 200 16
                            (if (shown-missing view building)
                                (part-color +missing-color+)
                                :white))
     (raylib:draw-rectangle (+ x 28) (+ y 226)
                            (round (* 200 (building-progress building))) 16
                            (if (paused-p (world view) building)
                                :maroon
                                :darkgray))
     (raylib:draw-rectangle-lines (+ x 28) (+ y 226) 200 16 :black)))
  (draw-life building (+ x 64) (+ y 4) 128))

(defun rippling-p (tile)
  "Return true, if TILE is water, that is drawn with ripples."
  (member (kind tile) +rippling-kinds+))

(defun ripple-source-area (tile)
  "Return x and y of the part of the endlessly repeated texture to draw at TILE.
So the waves pass from one tile to the next without an edge."
  (destructuring-bind (x y) (coords tile)
    (values (* +tile-width+ (mod x +ripple-tiles+))
            (* +tile-height+ (mod y +ripple-tiles+)))))

;;; Animals, see sights.lisp

(defun visible-sight (view tile time)
  "Return the values of CURRENT-SIGHT for TILE at TIME.
Animals are shy, so there are none near buildings and actors. The player only sees them, where
somebody is looking, not in the mist."
  (when (and (>= (raylib:camera2d-zoom (camera view)) +sight-zoom+)
             (visible-p (player view) (coords tile))
             (null (overlay tile))
             (null (get-actors (world view) (coords tile))))
    (current-sight (kind tile) (coords tile) time)))

(defun draw-sight (view tile)
  "Draw the animals to see at TILE."
  (multiple-value-bind (sight passed seed)
      (visible-sight view tile (raylib:get-time))
    (let ((motion (getf (rest sight) :motion))
          (size (getf (rest sight) :size))
          (left (* (first (coords tile)) +tile-width+))
          (top (* (second (coords tile)) +tile-height+)))
      ;; what surfaces belongs to the water
      (when (and sight (not (eq motion :surface)))
        (loop for (image x y visible mirrored-p part)
                in (sight-poses motion sight passed seed)
              for shown = (or part 1)
              do
                 (flet ((draw ()
                          (raylib:draw-texture-pro
                           (find-texture image +sight-textures+)
                           (raylib:make-rectangle :x 0 :y 0 :width (if mirrored-p -64 64)
                                                  :height (* 64 shown))
                           (raylib:make-rectangle :x (+ left x (/ size -2))
                                                  :y (+ top y (* shown (/ size -2)))
                                                  :width size :height (* shown size))
                           (vec 0 0) 0.0
                           (raylib:make-rgba 255 255 255 (round (* 255 visible))))))
                   ;; the hill, they are behind, isn't upright
                   (if (eq motion :peek)
                       (draw)
                       (call-upright #'draw view (+ left x) (+ top y)))))
        (when (eq motion :peek)
          (raylib:draw-texture (find-texture (kind tile) +front-textures+)
                               left top :white))))))

(defun water-textures (view tile time)
  "Return a list of the textures to draw at TILE, a water, and how visible they are.
Sometimes, something surfaces there."
  (cons (list (texture-of tile) 1)
        (multiple-value-bind (sight passed seed) (visible-sight view tile time)
          (when (eq (getf (rest sight) :motion) :surface)
            (loop for (kind nil nil visible)
                    in (sight-poses :surface sight passed seed)
                  collect (list (find-texture kind +tile-textures+) visible))))))

(defun moving-and-still-water (view tiles)
  "Return two lists of those of TILES, that ripple: the ones in sight of the player, and the others."
  (loop for tile in (remove-if-not #'rippling-p tiles)
        if (visible-p (player view) (coords tile))
          collect tile into moving
        else
          collect tile into still
        finally
           (return (list moving still))))

(defun draw-water (view tiles)
  "Draw those of TILES, that ripple. The water only moves, where the player sees it."
  (destructuring-bind (moving still) (moving-and-still-water view tiles)
    (draw-water-at view still 0)
    (draw-water-at view moving (raylib:get-time))))

(defun draw-water-at (view tiles time)
  "Draw the waters TILES with the ripples, they have at TIME."
  (set-shader-time +ripple-shader+ +ripple-time+ time)
  (raylib:with-shader-mode (+ripple-shader+)
    (loop for tile in tiles
          for (x y) = (coords tile)
          do
             (multiple-value-bind (source-x source-y) (ripple-source-area tile)
               (flet ((area (x y)
                        (raylib:make-rectangle :x x :y y
                                               :width +tile-width+
                                               :height +tile-height+)))
                 (loop for (texture visible)
                         in (water-textures view tile (raylib:get-time))
                       do
                          (raylib:draw-texture-pro
                           texture (area source-x source-y)
                           (area (* x +tile-width+) (* y +tile-height+))
                           (vec 0 0) 0.0
                           (raylib:make-rgba 255 255 255
                                             (round (* 255 visible))))))))))

(defparameter +tile-frame+ '(:gap 4 :width 2 :color (90 80 60) :opacity 60)
  "The frames around the tiles, if the feature :TILE-FRAMES is on: the GAP to the edge of the tile
and the WIDTH of the line in pixels of the tile, its COLOR and its OPACITY from 0 to 255.")
(defparameter +tile-frame-zoom+ 0.25
  "If the map is smaller than this, there are no frames around the tiles. They fade in up to twice of it.")

(defun tile-frame-opacity (zoom)
  "Return the opacity of the frames around the tiles, if the map has the size ZOOM, 0 for none."
  (if (feature-p :tile-frames)
      (round (* (getf +tile-frame+ :opacity)
                (span zoom +tile-frame-zoom+ (* 2 +tile-frame-zoom+))))
      0))

(defun draw-tile-frame (view x y)
  "Draw the light frame of the tile, that is drawn at X, Y, like on a real board."
  (let ((opacity (tile-frame-opacity (raylib:camera2d-zoom (camera view)))))
    (when (plusp opacity)
      (destructuring-bind (&key gap width color &allow-other-keys) +tile-frame+
        (raylib:draw-rectangle-lines-ex
         (raylib:make-rectangle :x (+ x gap) :y (+ y gap)
                                :width (- +tile-width+ (* 2 gap))
                                :height (- +tile-height+ (* 2 gap)))
         (float width 1.0)
         (part-color (append color (list opacity))))))))

(defun repaint-ground (view tile)
  "Draw the ground of TILE, its frame and its animals. Water is already there, see DRAW-WATER."
  (let ((x (* (first (coords tile)) +tile-width+))
        (y (* (second (coords tile)) +tile-height+)))
    (unless (rippling-p tile)
      (raylib:draw-texture (texture-of tile) x y :white)
      (draw-sight view tile))
    (draw-tile-frame view x y)))

(defparameter +gold-curl+
  '((0.39 -0.39 0.11) (0.49 -0.52 0.10) (0.53 -0.67 0.09) (0.51 -0.82 0.08)
    (0.43 -0.94 0.07) (0.31 -1.01 0.07) (0.18 -1.00 0.06) (0.08 -0.92 0.06)
    (0.06 -0.80 0.06) (0.14 -0.76 0.11))
  "The left one of the two curls of the alchemists' symbol for gold, from the ring
to its end: x, y and half of the thickness. The center of the ring is at 0, 0, and
the whole symbol is 2 wide and high.")
(defparameter +gold-spike+ '((0.40 -0.74) (0.74 -0.40) (1.39 -1.42))
  "The corners of the spike of the symbol, counterclockwise.")
(defparameter +gold-ring+ '(0.58 0.41 0.16)
  "Radius of the ring of the symbol, of the gold in it and of the dot.")
(defparameter +gold-mark-size+ 80
  "Width and height of the symbol on the map.")
(defparameter +gold-mark-pixels+ 30
  "The symbol doesn't get smaller than this at the screen.")

(defun gold-found-p (view tile)
  "Return true, if the player has found gold on TILE and there is some left."
  (plusp (or (known-resource (player view) tile :gold) 0)))

(defun mirrored-curl (curl)
  "Return CURL mirrored at the axis of the symbol, that leads to the upper right."
  (loop for (x y radius) in curl
        collect (list (- y) (- x) radius)))

(defun draw-gold-symbol (x y size)
  "Draw the alchemists' symbol for gold in the square at X, Y, being SIZE wide.
It has a white edge, to be visible on every ground."
  (let* ((scale (/ size 2.0))
         (ring (first +gold-ring+))
         (center-x (+ x (* scale ring)))
         (center-y (+ y (* scale (- 2 ring)))))
    (labels ((place (px py)
               (vec (+ center-x (* scale px)) (+ center-y (* scale py))))
             (disc (px py radius color)
               (raylib:draw-circle-v (place px py) (* scale radius) color))
             (curl (points edge color)
               (loop for ((x1 y1 r1) (x2 y2 r2)) on points
                     do
                        (disc x1 y1 (+ r1 edge) color)
                        (when x2
                          (raylib:draw-line-ex (place x1 y1) (place x2 y2)
                                               (* scale (+ r1 r2 (* 2 edge)))
                                               color))))
             (outline (edge color)
               (disc 0 0 (+ ring edge) color)
               (curl +gold-curl+ edge color)
               (curl (mirrored-curl +gold-curl+) edge color)
               ;; the spike and its root between the curls
               (raylib:draw-line-ex (place 0.35 -0.35) (place 0.58 -0.58)
                                    (* scale (+ 0.3 (* 2 edge))) color)
               (destructuring-bind (a b c) +gold-spike+
                 (raylib:draw-triangle (apply #'place a) (apply #'place b)
                                       (apply #'place c) color)
                 (when (plusp edge)
                   (loop for (from to) in (list (list a c) (list b c))
                         do
                            (raylib:draw-line-ex (apply #'place from)
                                                 (apply #'place to)
                                                 (* scale 2 edge) color))))))
      (outline 0.07 :white)
      (outline 0 :black)
      (disc 0 0 (second +gold-ring+) :gold)
      (disc 0 0 (third +gold-ring+) :black))))

(defun draw-known-gold (view tile)
  "Mark TILE at its upper left corner, if the player has found gold there. See UPRIGHT."
  (when (gold-found-p view tile)
    (draw-gold-symbol (+ (* (first (coords tile)) +tile-width+) 6)
                      ;; below the bar with the life of a building
                      (+ (* (second (coords tile)) +tile-height+) 20)
                      (min (* 3/4 +tile-width+)
                           (max +gold-mark-size+
                                (/ +gold-mark-pixels+
                                   (raylib:camera2d-zoom (camera view))))))))

(defun tile-under-pointer (view)
  "Returns the tile-object, that is currently under the mouse-pointer."
  (get-tile (playfield (world view))
            (vec2list-floor
             (v/ (raylib:get-screen-to-world-2d
                  (raylib:get-mouse-position) (camera view))
                 256))) )

(defun near-window-test (view margin width height)
  "Return a function, that tells, if the tile at X, Y or one of the MARGIN tiles around it may be in
the window of WIDTH and HEIGHT. It is called for thousands of tiles, so it doesn't use raylib."
  (let* ((size (* +tile-width+ (raylib:camera2d-zoom (camera view))))
         (angle (* (rotation view) (/ pi 180)))
         (cosine (coerce (cos angle) 'single-float))
         (sine (coerce (sin angle) 'single-float))
         (center (raylib:get-screen-to-world-2d (vec (/ width 2) (/ height 2)) (camera view)))
         (center-x (- (/ (vx center) +tile-width+) 0.5))
         (center-y (- (/ (vy center) +tile-height+) 0.5))
         ;; a turned tile reaches as far as half of its diagonal
         (reach (+ margin 0.71))
         (right (float (+ (/ width 2 size) reach) 1.0))
         (down (float (+ (/ height 2 size) reach) 1.0)))
    (declare (single-float cosine sine center-x center-y right down))
    (lambda (x y)
      (declare (fixnum x y))
      (let ((dx (- x center-x))
            (dy (- y center-y)))
        (and (< (abs (- (* cosine dx) (* sine dy))) right)
             (< (abs (+ (* sine dx) (* cosine dy))) down))))))

(defun from-back-to-front (view objects place)
  "Return OBJECTS sorted for drawing on a turned map: the upper ones in the window come first. PLACE
returns the place of an object on the map as list."
  (if (zerop (rotation view))
      objects
      (sort (copy-list objects) #'<
            :key (lambda (object)
                   (second (apply #'upright-place view (funcall place object)))))))

(defun tiles-currently-visible (view &optional (margin 0) (width (raylib:get-screen-width))
                                       (height (raylib:get-screen-height)))
  "Return the visible tiles and MARGIN more tiles in each direction in a window of WIDTH and HEIGHT."
  (let* ((corners (loop for (x y) in (list '(0 0) (list width 0) (list 0 height)
                                           (list width height))
                        collect (vec2list-floor
                                 (v/ (raylib:get-screen-to-world-2d (vec x y) (camera view))
                                     +tile-width+))))
         (columns (mapcar #'first corners))
         (rows (mapcar #'second corners))
         ;; the corners of a turned map aren't in the window
         (near-p (if (zerop (rotation view))
                     (constantly t)
                     (near-window-test view margin width height)))
         (result nil))
    (loop for ix from (- (reduce #'min columns) margin) to (+ (reduce #'max columns) margin)
          do
             (loop for iy from (- (reduce #'min rows) margin) to (+ (reduce #'max rows) margin)
                   for tile = (when (funcall near-p ix iy)
                                (get-tile (playfield (world view)) (list ix iy)))
                   when tile
                     do
                        (push tile result)))
    result))

(defun actors-currently-visible (view)
  "Return a list with the list of the known actors of each visible, occupied tile.
Moving actors may reach into the window from the tiles around."
  (remove nil
          (mapcar (lambda (tile)
                    (shown-actors view tile))
                  (tiles-currently-visible view 1))))

;; cl-raylib declares the result of its mouse-button functions as :BOOLEAN (an
;; int), but raylib returns a C bool (one byte). The other bytes are garbage, so
;; IS-MOUSE-BUTTON-PRESSED is true as long as the button is held and
;; IS-MOUSE-BUTTON-DOWN is always true. Hence call raylib directly.

(defun mouse-button-pressed-p (button)
  "Return true only in the one frame, in which BUTTON has been pressed."
  (cffi:foreign-funcall "IsMouseButtonPressed" raylib::mousebutton button :bool))

(defun mouse-button-down-p (button)
  "Return true as long as BUTTON is held."
  (cffi:foreign-funcall "IsMouseButtonDown" raylib::mousebutton button :bool))

(defun mouse-over-area-p (x y width height)
  "Return true, if the mouse-pointer is over the given area of the screen."
  (let ((mouse (raylib:get-mouse-position)))
    (and (<= x (vx mouse)) (< (vx mouse) (+ x width))
         (<= y (vy mouse)) (< (vy mouse) (+ y height)))))

(defun actors-menu-shown-p (view)
  "Return true, if the actors-menu is unfolded. It is only for testing."
  (and (feature-p :testing) (actors-menu-open-p view)))

(defun mouse-over-actors-menu-p (view)
  "Return true, if the mouse-pointer is over the unfolded actors-menu."
  (and (actors-menu-shown-p view)
       (multiple-value-call #'mouse-over-area-p (actors-menu-area))))

;;; The minimap: the whole map in the upper right corner, below the button for the menu
;;; of the game

(defparameter +minimap-size+ 200
  "Width of the minimap in pixels, or its height, if the map is higher than wide.")
(defparameter +minimap-dot+ 3
  "Radius of the dots for the actors.")
(defparameter +minimap-seconds+ 2
  "The ground of the minimap is painted again every that many seconds.")
(defparameter +minimap-colors+
  '((:water 190 212 224) (:seamonster 190 212 224) (:mountain 90 90 90)
    (:hills 165 165 160) (:desert 240 226 180) (:light-wood 176 200 160)
    (:dense-wood 120 155 110) (:meadow 226 236 208) (:stony-plain 208 206 200)
    (:swamp 160 170 140) (:village 200 150 120) (:city 170 110 90))
  "Kind of tile -> its color (red, green, blue) on the minimap, white if missing.")

(defun minimap-scale (view)
  "Return the width of a tile on the minimap in pixels."
  (/ +minimap-size+ (reduce #'max (size (playfield (world view))))))

(defun minimap-area (view)
  "Return x, y, width and height of the minimap as values."
  (destructuring-bind (width height)
      (mapcar (lambda (length) (floor (* length (minimap-scale view))))
              (size (playfield (world view))))
    (values (- (raylib:get-screen-width) +menu-margin+ width)
            (+ +menu-margin+ +hamburger-size+ +menu-padding+)
            width height)))

(defun minimap-position (view x y)
  "Return, where the position X, Y in tiles is on the minimap, seen from its corner."
  (flet ((place (value length)
           (* (clamp value 0 length) (minimap-scale view))))
    (destructuring-bind (width height) (size (playfield (world view)))
      (list (place x width) (place y height)))))

(defun minimap-dots (view)
  "Return the positions on the minimap for all actors of the player."
  (loop for actor in (all-actors (world view))
        when (own-p view actor)
          collect (destructuring-bind (x y) (location actor)
                    (minimap-position view (+ x 0.5) (+ y 0.5)))))

(defun mouse-over-minimap-p (view)
  "Return true, if the mouse-pointer is over the minimap."
  (multiple-value-call #'mouse-over-area-p (minimap-area view)))

(defun click-minimap (view x y)
  "Center the map at X, Y on the minimap, seen from its corner."
  (let ((scale (minimap-scale view)))
    (center-map-at view
                   (* (/ x scale) +tile-width+)
                   (* (/ y scale) +tile-height+))))

(defun minimap-color (view x y)
  "Return the color of the tile at X, Y on the minimap as list."
  (if (seen-p view (list x y))
      (or (rest (assoc (kind (aref (field (playfield (world view))) x y))
                       +minimap-colors+))
          '(255 255 255))
      '(0 0 0)))

(defun paint-minimap (view)
  "Paint the ground of the minimap, one pixel for each tile."
  (destructuring-bind (width height) (size (playfield (world view)))
    (unless (minimap-texture view)
      (setf (minimap-texture view) (make-pixel-texture width height)))
    (paint-pixels (minimap-texture view) width height
                  (lambda (x y)
                    (apply #'pixel (minimap-color view x y))))))

(defun draw-minimap (view)
  "Draw the whole map with the player's actors and a frame around the visible part."
  (let ((time (raylib:get-time)))
    (when (>= time (minimap-time view))
      (paint-minimap view)
      (setf (minimap-time view) (+ time +minimap-seconds+))))
  (multiple-value-bind (left top width height) (minimap-area view)
    (raylib:draw-texture-ex (minimap-texture view) (vec left top) 0.0
                            (float (minimap-scale view) 1.0) :white)
    (flet ((corner (x y)
             (let ((position (raylib:get-screen-to-world-2d (vec x y)
                                                            (camera view))))
               (destructuring-bind (x y) (minimap-position view
                                                           (/ (vx position) +tile-width+)
                                                           (/ (vy position) +tile-height+))
                 (vec (+ left x) (+ top y))))))
      ;; the minimap itself doesn't turn, north is always at its top
      (let* ((right (raylib:get-screen-width))
             (bottom (raylib:get-screen-height))
             (corners (list (corner 0 0) (corner right 0) (corner right bottom)
                            (corner 0 bottom))))
        (loop for from in corners
              for to in (append (rest corners) corners)
              do
                 (raylib:draw-line-ex from to 2.0 :red))))
    (loop for (x y) in (minimap-dots view)
          for position = (vec (+ left x) (+ top y))
          do
             (raylib:draw-circle-v position (+ 1.0 +minimap-dot+) :white)
             (raylib:draw-circle-v position (float +minimap-dot+ 1.0)
                                   (player-color (player view))))
    (raylib:draw-rectangle-lines-ex
     (raylib:make-rectangle :x (- left 2) :y (- top 2)
                            :width (+ width 4) :height (+ height 4))
     2.0 :darkgray)))

(defun mouse-over-menu-p (view)
  "Return true, if the mouse-pointer is over a part of the GUI beyond the map."
  (or (multiple-value-call #'mouse-over-area-p (menu-area))
      (mouse-over-game-menu-p view)
      (mouse-over-minimap-p view)
      (mouse-over-compass-p)
      (mouse-over-player-list-p view)
      (mouse-over-legend-p view)
      (mouse-over-result-p view)
      (mouse-over-pause-p view)
      (mouse-over-chat-p view)
      (mouse-over-actors-menu-p view)
      (mouse-over-submenu-p view)
      (mouse-over-work-choice-p view)
      (mouse-over-popup-p view)))

(defun mouse-over-actors-menu-header-p ()
  "Return true, if the mouse-pointer is over the line, that folds the actors-menu."
  (when (feature-p :testing)
    (multiple-value-bind (x y width) (menu-area)
      (mouse-over-area-p x (+ y +menu-padding+) width
                         (actors-menu-header-height)))))

(defun actor-under-pointer (view)
  "Return the kind of the actor under the mouse-pointer in the actors-menu or nil."
  (when (mouse-over-actors-menu-p view)
    (let ((y (- (vy (raylib:get-mouse-position))
                (nth-value 1 (actors-menu-area))
                +menu-padding+)))
      (when (>= y 0)
        (first (nth (floor y +actor-row-height+) +actors+))))))

(defun place-actor-on-selected-tile (view kind)
  "Place a new actor of KIND on the selected tile, if there is one."
  (when (selected-tile view)
    (give-order view :place-actor kind (coords (selected-tile view)))))

(defun tile-box-area ()
  "Return x, y and width of the box describing the pointed tile as values."
  (multiple-value-bind (x y width) (menu-area)
    (values (+ x +menu-padding+)
            (+ y +menu-padding+ (actors-menu-header-height))
            (- width (* 2 +menu-padding+)))))

(defun tile-box-image-size ()
  "The image of the tile is as high as the three lines of text beside it."
  (* 3 (menu-line-height)))

(defun resources-height ()
  "Return the height of the table of resources, which has two columns."
  (* (ceiling (length +resources+) 2) (menu-line-height)))

(defun tile-box-resources-y ()
  "Return y of the resources in the box describing the pointed tile."
  (+ (nth-value 1 (tile-box-area))
     (tile-box-image-size)
     (* 2 +menu-padding+)))

(defun player-box-area ()
  "Return x, y, width and height of the box describing the player as values.
It is at the lower end of the menu."
  (multiple-value-bind (x y width height) (menu-area)
    ;; the name and the number of actors
    (let ((box-height (+ (* 2 (menu-line-height))
                         (resources-height)
                         (* 2 +menu-padding+))))
      (values (+ x +menu-padding+)
              (- (+ y height) +menu-padding+ box-height)
              (- width (* 2 +menu-padding+))
              box-height))))

(defun tile-box-building-y ()
  "Return y of the row for the building in the box of the pointed tile."
  (+ (tile-box-resources-y)
     (resources-height)
     (* 2 +menu-padding+)))

(defun limit-rows (actors rows)
  "Return the ACTORS to show in at most ROWS rows and the number of the others.
If there is not enough space, the last row is left for this number."
  (let ((number (length actors)))
    (if (<= number rows)
        (values actors 0)
        (values (subseq actors 0 (1- rows))
                (- number (1- rows))))))

(defun rows-height (actors hidden)
  "Return the height of the rows for ACTORS and the number of HIDDEN ones."
  (* +actor-row-height+
     (max 1 (+ (length actors) (if (plusp hidden) 1 0)))))

(defun selection-box-actors (view)
  "Return the selected actors to show and the number of the others.
There are fewer rows, if the buttons need the space."
  (let ((space (- (nth-value 1 (player-box-area))
                  (nth-value 1 (tile-box-area)) (tile-box-height)
                  (* 4 +menu-padding+)
                  (buttons-height (actions view)))))
    (limit-rows (reverse (selected-actors view))
                (clamp (floor space +actor-row-height+)
                       2 +selection-box-rows+))))

(defun able-actors (view task &optional attack)
  "Return the selected actors, that are able to do TASK.
For :ATTACK they need to have any attack or the given one."
  (remove-if-not (lambda (actor)
                   (cond
                     ((not (eq task :attack)) (able-p actor task))
                     (attack (member attack (attacks actor)))
                     (t (attacks actor))))
                 (selected-actors view)))

(defun training-building (view)
  "Return the selected building, if actors can be trained there, or nil."
  (let ((building (selected-building view)))
    (when (and building (trains-p building))
      building)))

(defun able-for-action (view action)
  "Return the selected actors, that are able to do ACTION."
  (destructuring-bind (name &optional kind) action
    (if (eq name :build)
        (remove-if-not (lambda (actor) (can-build-p actor kind)) (selected-actors view))
        (able-actors view name (when (eq name :attack) kind)))))

(defun selected-ships (view)
  "Return the selected actors, that can carry others."
  (remove-if-not #'capacity (selected-actors view)))

(defun load-text (ships)
  "Return, how much is used of the capacity of SHIPS, f.e. \"Load 30 / 100\"."
  (format nil "Load ~D / ~D"
          (reduce #'+ ships :key #'carried-weight)
          (reduce #'+ ships :key #'capacity)))

(defun ship-actions (view)
  "Return the actions for the selected ships: the line with the load is no button."
  (let ((ships (selected-ships view)))
    (when ships
      (append '((:load) (:anchor) (:unload))
              ;; one for each kind of the passengers
              (loop for kind in (remove-duplicates
                                 (loop for ship in ships
                                       append (mapcar #'kind (passengers ship)))
                                 :from-end t)
                    collect (list :leave kind))))))

(defun anchored-ships (view)
  "Return all own ships, that are anchored."
  (remove-if-not (lambda (actor) (and (capacity actor) (anchored-p actor)))
                 (player-actors (world view) (player view))))

(defun ship-at (view tile)
  "Return the own ship on TILE to get on board of: the one with the most space."
  (first (sort (copy-list
                (remove-if-not (lambda (actor)
                                 (and (own-p view actor) (capacity actor)))
                               (shown-actors view tile)))
               #'> :key (lambda (ship)
                          (if (anchored-p ship) (free-capacity ship) -1)))))

(defun mounts-at (view tile)
  "Return the own actors on TILE, one of the selected ones may ride on."
  (let ((riders (able-actors view :mount)))
    (remove-if-not (lambda (actor)
                     (some (lambda (rider) (mountable-p actor rider)) riders))
                   (shown-actors view tile))))

(defun free-mounts-p (view)
  "Return true, if there is anybody, the selected actors may ride on."
  (let ((riders (able-actors view :mount)))
    (and riders
         (some (lambda (actor)
                 (some (lambda (rider) (mountable-p actor rider)) riders))
               (player-actors (world view) (player view))))))

(defun choosable-attacks (view)
  "Return the attacks of the selected actors. The ones of farmers are left out, their menu is for work."
  (remove-duplicates (loop for actor in (selected-actors view)
                           unless (farmer-p actor)
                             append (attacks actor))
                     :from-end t))

(defun choosable-products (building)
  "Return the resources to choose from in BUILDING, if there are several."
  (let ((resources (harvestable-kinds building)))
    (when (rest resources)
      resources)))

(defun finished-building-selected-p (view)
  "Return true, if a building is selected, that is finished."
  (and (selected-building view)
       (finished-p (selected-building view))))

(defun actions (view)
  "Return the actions to show as buttons for the selected actors or building.
An action is a list of its name and arguments."
  (append (when (finished-building-selected-p view)
            (loop for kind in (trainable-kinds (selected-building view))
                  collect (list :train kind)))
          (when (and (finished-building-selected-p view)
                     (queue (selected-building view)))
            (list '(:stop-training)))
          (when (training-building view)
            (list '(:send-trained)))
          (when (finished-building-selected-p view)
            (loop for resource in (choosable-products (selected-building view))
                  collect (list :produce resource)))
          ;; the work of farmers
          (when (able-actors view :build)
            (list '(:build-menu)))
          (when (able-actors view :harvest)
            (list '(:harvest)))
          (when (able-actors view :gather)
            (list '(:gather-menu)))
          (when (able-actors view :search)
            (list '(:search)))
          (when (able-actors view :repair)
            (list '(:repair)))
          (when (able-actors view :clear)
            (list '(:clear)))
          (when (able-actors view :trade)
            (list '(:trade)))
          (when (able-actors view :attack)
            (list '(:attack)))
          (loop for attack in (choosable-attacks view)
                collect (list :attack attack))
          (when (and (able-actors view :board) (anchored-ships view))
            (list '(:board)))
          (when (free-mounts-p view)
            (list '(:mount)))
          (when (some #'rider (selected-actors view))
            (list '(:dismount)))
          (ship-actions view)))

(defparameter +build-order+
  '(:farm :sawmill :mine :barracks :defence-tower :wizards-tower :honey-tree :eyrie :harbour
    :trading-outpost)
  "The order of the buildings in the build-menu: what is needed comes before what needs it. Others
follow at the end.")

(defun build-actions (view)
  "Return the actions to build something, that are listed in the build-menu. These are all
buildings, that the selected actors can build, also the ones, that aren't possible yet, see
MISSING-NEEDS. Their order is +BUILD-ORDER+."
  (loop for kind in (stable-sort (buildable-kinds) #'<
                                 :key (lambda (kind)
                                        (or (position kind +build-order+)
                                            (length +build-order+))))
        when (able-for-action view (list :build kind))
          collect (list :build kind)))

(defun submenu-actions (view)
  "Return the actions, that are listed in the unfolded submenu, nil, if there is none."
  (ecase (submenu view)
    ((nil) nil)
    (:build-menu (build-actions view))
    (:gather-menu (when (able-actors view :gather)
                    (loop for resource in (gatherable-kinds)
                          collect (list :gather resource))))))

(defparameter +message-seconds+ 5
  "How long a message is shown, f.e. why a click had no effect.")
(defparameter +message-rows+ 5
  "How many messages are shown at once, the latest ones.")

(defun current-messages (view)
  "Return the ones of the messages in VIEW, that aren't too old."
  (remove-if (lambda (message)
               (> (- (get-internal-real-time) (third message))
                  (* +message-seconds+ internal-time-units-per-second)))
             (messages view)))

(defun show-message (view text &key count-p (color :maroon) (sound :message))
  "Show TEXT in COLOR to the player for some seconds. If it is already there, it is replaced, with
COUNT-P it tells then, how often it has happened. There is a SOUND as well, or the usual one, if it was played only just before."
  (or (play-sound sound) (play-sound :message))
  (let* ((messages (current-messages view))
         (before (find text messages :key #'first :test #'string=))
         (number (if (and before count-p) (1+ (second before)) 1)))
    (setf (messages view)
          (last (append (remove before messages)
                        (list (list text number (get-internal-real-time) color)))
                +message-rows+))))

(defun message-texts (view)
  "Return the texts to show now, the oldest first, f.e. \"Orc lost (3)\"."
  (loop for (text number) in (current-messages view)
        collect (format nil "~A~[~;~:;~:* (~D)~]" text number)))

(defparameter +sighting-seconds+ 30
  "If an enemy wasn't seen for so many seconds, it counts as a new one again.")

(defun new-enemies (view &optional (time (/ (get-internal-real-time) internal-time-units-per-second)))
  "Return the actors of enemies, that are in sight since now, TIME in seconds. At the beginning of a game,
nobody is new."
  (let* ((player (player view))
         (first-p (null (sighted view)))
         (sighted (or (sighted view)
                      (setf (sighted view) (make-hash-table)))))
    (loop for actor in (all-actors (world view))
          for before = (gethash (id actor) sighted)
          when (and (enemy-p player actor) (in-sight-p player (coords actor)))
            do
               (setf (gethash (id actor) sighted) time)
            and when (and (not first-p)
                          (or (null before) (> (- time before) +sighting-seconds+)))
                  collect actor)))

(defun outside (view actors width height)
  "Return the ones of ACTORS, that are outside of a window of WIDTH and HEIGHT."
  (remove-if (lambda (actor)
               (multiple-value-bind (x y) (actor-center view actor)
                 (in-view-p view (list x y) width height)))
             actors))

(defun direction-name (dx dy)
  "Return the name of the direction DX to the right and DY down on the map, f.e. \"north-east\"."
  (nth (mod (round (atan dy dx) (/ pi 4)) 8)
       '("east" "south-east" "south" "south-west" "west" "north-west" "north" "north-east")))

(defun enemies-text (view actors width height)
  "Return the message for the enemies ACTORS, f.e. \"Enemies in the north-east: Orc (2), Elf\". The
direction is seen from the middle of the window of WIDTH and HEIGHT to the first of them."
  (let ((middle (raylib:get-screen-to-world-2d (vec (/ width 2) (/ height 2)) (camera view)))
        (kinds (mapcar #'kind actors)))
    (multiple-value-bind (x y) (actor-center view (first actors))
      (format nil "Enem~:[y~;ies~] in the ~A: ~{~A~^, ~}"
              (rest actors)
              (direction-name (- x (vx middle)) (- y (vy middle)))
              (loop for kind in (remove-duplicates kinds :from-end t)
                    for number = (count kind kinds)
                    collect (format nil "~A~[~;~:;~:* (~D)~]" (kind-name kind) number))))))

(defun watch-out (view &optional (width (raylib:get-screen-width)) (height (raylib:get-screen-height)))
  "Blow the horn and show a message, if enemies come in sight somewhere outside of the window of WIDTH
and HEIGHT."
  (let ((new (outside view (new-enemies view) width height)))
    (when new
      (show-message view (enemies-text view new width height) :sound :horn))))

(defun show-news (view)
  "Show, what has happened to the player since the last time: who was found, who is an enemy now,
and who is lost."
  (let ((player (player view)))
    (loop for (nil name argument) in (news-since player (shown-news view))
          do
             (ecase name
               (:found
                (let ((other (find argument (players (world view)) :key #'id)))
                  (show-message view
                                (format nil "Player \"~A\" found (~A)" (name other)
                                        (relation-text view other))
                                :color :black)))
               (:provoked
                (let ((other (find argument (players (world view)) :key #'id)))
                  (show-message view (format nil "Player \"~A\" isn't neutral any more"
                                             (name other)))))
               (:lost
                (show-message view (format nil "~A lost" (kind-name argument)) :count-p t))))
    (setf (shown-news view) (news-number player))))

(defun needs-text (view kind)
  "Return, what the player needs, before a building of KIND is possible, f.e. \"Needs farm,
mine\", or nil, if there is everything."
  (let ((needs (missing-needs (world view) (player view) kind)))
    (when needs
      (format nil "Needs ~{~(~A~)~^, ~}" (mapcar #'kind-name needs)))))

(defun training-text (problem kind)
  "Return the message for PROBLEM, the result of TRAIN-PROBLEM for an actor of KIND."
  (ecase problem
    (:farms "You need more farms to train further units")
    (:full "The queue of this building is full")
    (:hungry "There isn't enough grain for more warriors")
    (:cost (format nil "Too expensive: ~A"
                   (cost-text (kind-property +actors+ kind :cost))))
    (:impossible "Not possible")))

(defparameter +described-actions+ 8
  "If more actions than that are in a menu, the buttons of the attacks are small, without a line, what
they are good for.")

(defun button-height (action &optional (number 1))
  "Return the height of the button for ACTION, if there are NUMBER actions in the menu."
  (ecase (first action)
    (:attack (if (and (second action) (<= number +described-actions+)) 50 30))
    ((:search :harvest :gather :produce :repair :clear :build-menu :gather-menu :work-on
      :board :mount :dismount :load :anchor :trade
      :unload :leave :stop-training :send-trained)
     30)
    ;; with an image and the cost
    ((:build :train) 52)))

(defun button-rows (actions)
  "Return ACTIONS as list of rows. Anchoring and unloading are beside each other, and so is, what
to work on."
  (loop with rows = nil
        for action in actions
        do
           (if (and rows
                    (member (list (first (first (first rows))) (first action))
                            '((:anchor :unload) (:work-on :work-on))
                            :test #'equal))
               (push action (first rows))
               (push (list action) rows))
        finally
           (return (nreverse (mapcar #'reverse rows)))))

(defun buttons-height (actions)
  "Return the height of the buttons for ACTIONS and the gaps above them."
  (loop with number = (length actions)
        for (action) in (button-rows actions)
        sum (+ (button-height action number) 6)))

(defun selection-box-height (view)
  "Return the height of the box showing the selected actors or building or 0."
  (if (or (selected-actors view) (selected-building view))
      (+ (if (selected-building view)
             ;; the building, its health and what it is doing
             (* 3 +actor-row-height+)
             (multiple-value-call #'rows-height (selection-box-actors view)))
         (buttons-height (actions view))
         (* 2 +menu-padding+))
      0))

(defun tile-box-height ()
  "Return the height of the box describing the pointed tile.
It is always the same, so nothing jumps, while the mouse is moving."
  (+ (- (tile-box-building-y) (nth-value 1 (tile-box-area)))
     ;; the building, the actors and the owners
     (* 2 +actor-row-height+)
     (menu-line-height)
     +menu-padding+))

(defun selection-box-area (view)
  "Return x, y, width and height of the box showing the selection as values."
  (multiple-value-bind (x y width) (tile-box-area)
    (values x
            (+ y (tile-box-height) +menu-padding+)
            width
            (selection-box-height view))))

(defun row-under-pointer (actors x y width)
  "Return the one of ACTORS, whose row is under the mouse-pointer or nil.
The first row is at X, Y."
  (loop for actor in actors
        for row-y from y by +actor-row-height+
        when (mouse-over-area-p x row-y width +actor-row-height+)
          return actor))

(defun selection-box-actor-under-pointer (view)
  "Return the actor under the mouse-pointer in the box of the selection or nil."
  (multiple-value-bind (x y width) (selection-box-area view)
    (row-under-pointer (values (selection-box-actors view))
                       x (+ y +menu-padding+) width)))

(defun place-buttons (function actions x y width)
  "Call FUNCTION with action, x, y, width and height of the button for each of
ACTIONS. They start at X, Y with a gap. Return a list of the results."
  (loop for row in (button-rows actions)
        for row-height = (button-height (first row) (length actions))
        ;; with gaps between the ones beside each other
        for step = (/ (+ width 6) (length row))
        do
           (incf y 6)
        append (loop for action in row
                     for button-x from x by step
                     collect (funcall function action
                                      (floor button-x) y
                                      (- (floor step) 6) row-height))
        do
           (incf y row-height)))

(defun map-buttons (function view)
  "Call FUNCTION like PLACE-BUTTONS for the buttons of the selection."
  (when (or (selected-actors view) (selected-building view))
    (multiple-value-bind (x y width height) (selection-box-area view)
      (let ((actions (actions view)))
        (place-buttons function actions
                       (+ x +menu-padding+)
                       (- (+ y height) +menu-padding+ (buttons-height actions))
                       (- width (* 2 +menu-padding+)))))))

;;; The menus to build and to gather unfold to the right of the menu, beside their buttons

(defun submenu-area (view)
  "Return x, y, width and height of the unfolded submenu as values."
  (multiple-value-bind (x y width height) (menu-area)
    (let ((own-height (+ (buttons-height (submenu-actions view)) -6
                         (* 2 +menu-padding+)))
          (button-y (third (find (list (submenu view)) (map-buttons #'list view)
                                 :key #'first :test #'equal))))
      (values (+ x width)
              ;; completely inside of the window, if possible
              (max y (min (- (or button-y y) +menu-padding+)
                          (- (+ y height) own-height)))
              width own-height))))

(defun map-submenu-buttons (function view)
  "Call FUNCTION like PLACE-BUTTONS for the buttons of the unfolded submenu."
  (when (submenu-actions view)
    (multiple-value-bind (x y width) (submenu-area view)
      (place-buttons function (submenu-actions view)
                     (+ x +menu-padding+) (+ y +menu-padding+ -6)
                     (- width (* 2 +menu-padding+))))))

(defun mouse-over-submenu-p (view)
  "Return true, if the mouse-pointer is over the unfolded submenu."
  (and (submenu-actions view)
       (multiple-value-call #'mouse-over-area-p (submenu-area view))))

;;; Below a building with several resources: which one the farmers shall harvest

(defun work-options (view tile)
  "Return the resources, among which the player can choose for work in the building on TILE, or
nil, if there is no choice."
  (let ((possible (when (and tile (overlay tile))
                    (remove-if (lambda (resource)
                                 (product-problem (player view) tile resource))
                               (choosable-products (overlay tile))))))
    (when (rest possible)
      possible)))

(defun work-choice-area (view)
  "Return x, y, width and height of the box with the choice as values."
  (let ((width 240)
        (height (+ (menu-line-height) 36 (* 2 +menu-padding+)))
        (corner (tile-corner view (work-choice view) 0 1)))
    (values (max 0 (min (floor (first corner)) (- (raylib:get-screen-width) width)))
            (max 0 (min (+ (floor (second corner)) 8) (- (raylib:get-screen-height) height)))
            width height)))

(defun map-work-buttons (function view)
  "Call FUNCTION like PLACE-BUTTONS for the buttons of the choice."
  (when (work-choice view)
    (multiple-value-bind (x y width) (work-choice-area view)
      (place-buttons function
                     (loop for resource in (work-options view (work-choice view))
                           collect (list :work-on resource))
                     (+ x +menu-padding+) (+ y +menu-padding+ (menu-line-height))
                     (- width (* 2 +menu-padding+))))))

(defun mouse-over-work-choice-p (view)
  "Return true, if the mouse-pointer is over the choice."
  (and (work-choice view)
       (multiple-value-call #'mouse-over-area-p (work-choice-area view))))

(defun action-under-pointer (view)
  "Return the action of the button under the mouse-pointer or nil."
  (flet ((pointed-action (action &rest area)
           (when (apply #'mouse-over-area-p area)
             action)))
    (find-if #'identity
             (append (map-work-buttons #'pointed-action view)
                     (map-submenu-buttons #'pointed-action view)
                     (map-buttons #'pointed-action view)))))

(defun jump (location seconds)
  "Return, where an actor at LOCATION appears, if it jumps from tile to tile.
SECONDS is the time it needs for one tile. The second value is the height of the
jump from 0 (at the ground) to 1. The actor rests around the center of a tile and
is the highest at the border between two tiles."
  (let* ((offsets (mapcar (lambda (x) (- x (round x))) location))
         (offset (reduce #'max offsets :key #'abs))
         ;; how much of the way from the center to the border it jumps
         (part (* 0.5 (min 1 (/ +jump-seconds+ seconds))))
         ;; from 0, when jumping off, to 1 at the border
         (progress (max 0 (/ (- offset (- 0.5 part)) part))))
    (values (if (zerop offset)
                location
                (mapcar (lambda (x own-offset)
                          (+ (round x) (* own-offset (/ (* 0.5 progress) offset))))
                        location offsets))
            (- 1 (expt (- 1 progress) 2)))))

(defun jump-height (kind)
  "Return, how high an actor of KIND jumps, in tiles."
  (or (cdr (assoc kind +jump-heights+)) +jump-height+))

(defun drawn-location (view actor)
  "Return, where ACTOR appears between the previous and the current step of time.
The second value is, how high it is above the ground, in tiles."
  (let* ((ratio (/ (pending-seconds (world view)) +seconds-per-step+))
         (location (mapcar (lambda (from to) (+ from (* ratio (- to from))))
                           (previous-location actor) (location actor))))
    (multiple-value-bind (appearance height)
        (jump location
              (seconds-to-cross actor (get-tile (playfield (world view))
                                                (coords actor))))
      (values appearance (* height (jump-height (kind actor)))))))

(defun strike-offset (actor)
  "Return, how far ACTOR dashes towards its target now, as x and y in tiles."
  (let ((attack (last-attack actor)))
    (if (or (null attack)
            (attack-property attack :speed)
            (> (attack-property attack :range 0) 1)
            (<= (busy-seconds actor) 0))
        (list 0 0)
        (let* ((passed (- (attack-property attack :seconds) (busy-seconds actor)))
               (part (if (<= 0 passed +strike-seconds+)
                         (sin (* pi (/ passed +strike-seconds+)))
                         0))
               (distance (max 1 (distance (location actor) (last-place actor)))))
          (mapcar (lambda (from to) (* 0.3 part (/ (- to from) distance)))
                  (location actor) (last-place actor))))))

(defun actor-center (view actor)
  "Return x and y of the center of ACTOR, as it is drawn on the map, as values.
The third value is, how high it is above the ground."
  (destructuring-bind (dx dy scale) (gethash actor (poses view) '(0 0 1.0))
    (declare (ignore scale))
    (multiple-value-bind (location height) (drawn-location view actor)
      (destructuring-bind (x y) (mapcar #'+ location (strike-offset actor))
        (let ((height (* height +tile-height+)))
          ;; the place on its tile and the height are seen from the window
          (destructuring-bind (right down) (map-place view dx (- dy height))
            (values (+ (* (+ x 0.5) +tile-width+) right)
                    (+ (* (+ y 0.5) +tile-height+) down)
                    height)))))))

(defun moving-actor-under-pointer (view)
  "Return the own moving actor under the mouse-pointer or nil.
If there are several, it is the one, whose center is the closest."
  (let* ((pointer (raylib:get-screen-to-world-2d (raylib:get-mouse-position)
                                                 (camera view)))
         (closest nil)
         (closest-distance nil))
    (loop for actor in (moving-actors (world view))
          for pose = (gethash actor (poses view))
          when (and pose (way actor) (own-p view actor))
            do
               (multiple-value-bind (x y) (actor-center view actor)
                 (destructuring-bind (dx dy)
                     (mapcar #'abs (upright-place view (- (vx pointer) x) (- (vy pointer) y)))
                   (let (;; the images have an empty border
                         (reach (* 0.4 +actor-size+ (third pose))))
                     (when (and (<= dx reach)
                                (<= dy reach)
                                (or (null closest)
                                    (< (+ dx dy) closest-distance)))
                       (setf closest actor
                             closest-distance (+ dx dy)))))))
    closest))

(defun center-map-at (view x y)
  "Move the map, so that X, Y on the map is in the center of the window."
  (setf (raylib:camera2d-offset (camera view))
        (vec (/ (raylib:get-screen-width) 2)
             (/ (raylib:get-screen-height) 2)))
  (setf (raylib:camera2d-target (camera view))
        (vec x y)))

(defun center-map (view actor)
  "Move the map, so that ACTOR is in the center of the window."
  (multiple-value-bind (x y) (actor-center view actor)
    (center-map-at view x y)))

(defun best-center (places width height)
  "Return the place [x, y] to be in the center of a part of the map with WIDTH and HEIGHT to see
PLACES: their middle, or, if none of them can be seen from there, the one closest to it."
  (flet ((middle (position)
           (let ((numbers (mapcar position places)))
             (/ (+ (reduce #'min numbers) (reduce #'max numbers)) 2))))
    (let ((x (middle #'first))
          (y (middle #'second)))
      (if (some (lambda (place)
                  (and (< (abs (- (first place) x)) (/ width 2))
                       (< (abs (- (second place) y)) (/ height 2))))
                places)
          (list x y)
          (first (sort (copy-list places) #'<
                       :key (lambda (place) (distance place (list x y)))))))))

(defun in-view-p (view place width height)
  "Return true, if PLACE [x, y] on the map can be seen in a window of WIDTH and HEIGHT, beside the
menu and not only at the border."
  (let ((border (* (raylib:camera2d-zoom (camera view)) 0.4 +tile-width+)))
    (destructuring-bind (x y) (apply #'screen-place view place)
      (and (<= (+ +menu-margin+ +menu-width+ border) x (- width border))
           (<= border y (- height border))))))

(defun show-actors (view actors &optional (width (raylib:get-screen-width))
                                  (height (raylib:get-screen-height)))
  "Move the map, so that ACTORS are in view in the window of WIDTH and HEIGHT. If all of them
already are, it stays. Instead of somebody on board, the ship is shown, instead of a rider the mount."
  (let ((places (loop for actor in actors
                      collect (multiple-value-bind (x y)
                                  (actor-center view (outermost-carrier actor))
                                (list x y))))
        (zoom (raylib:camera2d-zoom (camera view))))
    (unless (every (lambda (place) (in-view-p view place width height)) places)
      ;; in the middle of what the menu on the left doesn't cover
      (let ((covered (+ +menu-margin+ +menu-width+)))
        (destructuring-bind (x y)
            (best-center (loop for (x y) in places
                               collect (upright-place view x y))
                         (/ (- width covered) zoom) (/ height zoom))
          (apply #'center-map-at view (map-place view (- x (/ covered 2 zoom)) y)))))))

(defun home-building (view)
  "Return the oldest building of the player, that still stands, or nil, see OLDEST-BUILDING."
  (oldest-building (world view) (player view)))

(defun show-home (view)
  "Center the map at the home of the player: the oldest building, or, without any, the first actor."
  (let ((building (home-building view))
        (actor (first (player-actors (world view) (player view)))))
    (cond
      (building
       (destructuring-bind (x y) (coords building)
         (center-map-at view (* (+ x 0.5) +tile-width+) (* (+ y 0.5) +tile-height+))))
      (actor
       (center-map view actor)))))

(defun show-next-player (view)
  "Center the map at the first actor of the player. For testing also at the ones of
the next player each time, f.e. to watch a computer."
  (let* ((players (if (feature-p :testing)
                      (players (world view))
                      (list (player view))))
         (next (or (second (member (shown-player view) players))
                   (first players)))
         (actor (first (player-actors (world view) next))))
    (setf (shown-player view) next)
    (when actor
      (center-map view actor))))

(defun own-p (view actor)
  "Return true, if ACTOR belongs to the player in front of the screen."
  (eq (owner actor) (player view)))

;;; Selecting. A click at a tile selects, what is there. If there is more than
;;; one thing, a popup lists all of them. Shift extends the selection.

(defun select-actors (view actors extend-p)
  "Select the own ones of ACTORS, additionally to the others, if EXTEND-P.
In this case, they are deselected, if all of them already were selected."
  (let* ((own (remove-if-not (lambda (actor) (own-p view actor)) actors))
         (selected (when extend-p (selected-actors view)))
         (others (set-difference selected own)))
    (setf (selected-building view) nil
          (selected-actors view)
          (if (subsetp own selected)
              others
              (append (reverse own) others)))))

(defun select-building (view building)
  "Select BUILDING instead of any actors."
  (setf (selected-actors view) nil
        (selected-building view) building))

(defun tile-entries (view tile)
  "Return a list of everything on TILE to list in the popup.
These are its standing actors, the oldest first, and an own building. The first one is :ALL, if there are several own actors."
  (let* ((seen-p (seen-p view (coords tile)))
         (actors (when seen-p
                   (reverse (remove-if #'way (shown-actors view tile)))))
         (building (when seen-p
                     (shown-building view tile))))
    (append (when (> (count-if (lambda (actor) (own-p view actor)) actors) 1)
              '(:all))
            (when (and building
                       (own-p view building))
              (list building))
            actors)))

(defun listed-entries (view)
  "Return everything, that is listed in the popup: what is on its tile or the actors,
that were selected with the rubber band, as long as they are there."
  (cond
    ((popup-actors view)
     (let ((actors (remove-if (lambda (actor)
                                (or (not (alive-p actor)) (carrier actor)))
                              (popup-actors view))))
       (if (rest actors)
           (cons :all actors)
           actors)))
    ((popup-tile view)
     (tile-entries view (popup-tile view)))))

(defun listed-own-actors (view)
  "Return the own actors, that are listed in the popup."
  (remove-if-not (lambda (entry) (and (typep entry 'actor) (own-p view entry)))
                 (listed-entries view)))

(defun select-entry (view entry extend-p)
  "Select ENTRY of the popup or of a tile, see TILE-ENTRIES."
  (etypecase entry
    ((eql :all)
     (select-actors view (listed-own-actors view) extend-p))
    (actor
     (select-actors view (list entry) extend-p))
    (building
     (select-building view entry))))

(defun entry-selected-p (view entry)
  "Return true, if ENTRY of the popup is selected, for :ALL if all own actors are."
  (cond
    ((eq entry :all)
     (subsetp (listed-own-actors view) (selected-actors view)))
    ((typep entry 'building) (eq entry (selected-building view)))
    (t (member entry (selected-actors view)))))

;;; Groups: Ctrl and a number remember the selected actors, the number alone selects
;;; them again and brings them into view.

(defun group (view number)
  "Return the actors remembered as group NUMBER."
  (rest (assoc number (groups view))))

(defun remember-group (view number)
  "Remember the selected actors as group NUMBER instead of the ones before."
  (when (selected-actors view)
    (setf (groups view)
          (acons number (copy-list (selected-actors view))
                 (remove number (groups view) :key #'first)))))

(defun with-mounts (actors)
  "Return ACTORS, but the mounts instead of their riders."
  (remove-duplicates (mapcar (lambda (actor)
                               (if (and (carrier actor) (mount-p (carrier actor)))
                                   (carrier actor)
                                   actor))
                             actors)
                     :from-end t))

(defun select-group (view number)
  "Select the actors of the group NUMBER, if there are any."
  (when (group view number)
    (close-popup view)
    (setf (selected-building view) nil
          ;; the ones on board of a ship can't do anything
          (selected-actors view) (remove-if #'carrier (with-mounts (group view number))))))

(defun group-numbers (view actor)
  "Return the sorted numbers of all groups, ACTOR belongs to."
  (sort (loop for (number . actors) in (groups view)
              when (member actor actors)
                collect number)
        #'<))

(defun handle-number (view number &key control-p alt-p)
  "Do, what the key with NUMBER is for: groups, or changing the tile with Alt."
  (cond
    (alt-p
     (let ((kind (nth number '(:water :mountain :hills :desert :light-wood
                               :dense-wood :meadow))))
       (when (and kind (feature-p :testing))
         (change-selected-tile view kind))))
    ((zerop number) nil)
    (control-p (remember-group view number))
    ((group view number)
     (select-group view number)
     (show-actors view (group view number)))))

(defun forget-dead (view)
  "Deselect everything, that isn't alive any more, and remove it from the groups."
  (when (some (lambda (group) (notevery #'alive-p (rest group))) (groups view))
    (setf (groups view)
          (loop for (number . actors) in (groups view)
                for alive = (remove-if-not #'alive-p actors)
                when alive
                  collect (cons number alive))))
  (flet ((gone-p (actor)
           (or (not (alive-p actor)) (carrier actor))))
    (when (some #'gone-p (selected-actors view))
      (setf (selected-actors view)
            (remove-if #'gone-p (with-mounts (selected-actors view))))))
  (when (and (selected-building view)
             (not (alive-p (selected-building view))))
    (setf (selected-building view) nil))
  (unless (submenu-actions view)
    (setf (submenu view) nil))
  (unless (and (able-actors view :harvest)
               (work-options view (work-choice view)))
    (setf (work-choice view) nil))
  (loop for actor being the hash-keys of (poses view)
        unless (alive-p actor)
          do
             ;; removing the current key is allowed
             (remhash actor (poses view))
             (remhash actor (resting view))))

(defun close-popup (view)
  "Close the popup and forget, what it has listed."
  (setf (popup-tile view) nil
        (popup-actors view) nil
        (popup-sides view) nil
        (popup-first view) 0))

(defun click-tile (view tile extend-p)
  "Select, what is on TILE. A building is selected at once, a single own actor as
well. Everybody else there is listed in the popup. If there is nothing, or TILE is
nil outside of the map, nothing is selected any more, unless EXTEND-P."
  (let* ((entries (when tile (tile-entries view tile)))
         (building (find-if (lambda (entry) (typep entry 'building)) entries)))
    (close-popup view)
    (unless extend-p
      (setf (selected-actors view) nil
            (selected-building view) nil))
    ;; for testing, tiles without anything are needed as well
    (cond
      ((and tile (or entries (feature-p :testing)))
       (setf (selected-tile view) tile))
      ((not extend-p)
       (setf (selected-tile view) nil)))
    (when entries
      ;; a building can't be added to the selected actors
      (when (and building (not extend-p))
        (select-building view building))
      (if (or (rest entries)
              (and (null building) (not (own-p view (first entries)))))
          (setf (popup-tile view) tile)
          (unless building
            (select-entry view (first entries) extend-p))))))

;;; The rubber band: dragging the mouse selects all own actors in a rectangle

(defparameter +drag-pixels+ 8
  "How far the mouse has to be moved to draw a rubber band. Less is a click.")
(defparameter +band-color+ '(255 150 0)
  "The color of the rubber band as red, green and blue.")

(defun actors-in-area (view x1 y1 x2 y2)
  "Return the own actors between two corners on the map, the oldest first. The sides of the area are
parallel to the window."
  (destructuring-bind ((x1 y1) (x2 y2))
      (list (upright-place view x1 y1) (upright-place view x2 y2))
    (sort (remove-if-not (lambda (actor)
                           (destructuring-bind (x y)
                               (multiple-value-call #'upright-place view
                                 (actor-place view actor))
                             (and (<= (min x1 x2) x (max x1 x2))
                                  (<= (min y1 y2) y (max y1 y2)))))
                         (player-actors (world view) (player view)))
          #'< :key #'id)))

(defun actor-place (view actor)
  "Return x and y of ACTOR-CENTER as values, without the height."
  (multiple-value-bind (x y) (actor-center view actor)
    (values x y)))

(defun sides-of-actors (view actors)
  "Return a list of two places on the map: the upper right corner of the rightmost one of ACTORS, and the
upper left corner of the leftmost one, as they are seen in the window."
  (let ((places (loop for actor in actors
                      for reach = (* 0.5 +actor-size+
                                     (third (gethash actor (poses view) '(0 0 1.0))))
                      collect (append (multiple-value-call #'upright-place view
                                        (actor-place view actor))
                                      (list reach)))))
    (flet ((corner (side better)
             (destructuring-bind (x y reach)
                 (first (sort (copy-list places) better
                              :key (lambda (place)
                                     (+ (first place) (* side (third place))))))
               (map-place view (+ x (* side reach)) (- y reach)))))
      (list (corner 1 #'>) (corner -1 #'<)))))

(defun select-area (view x1 y1 x2 y2 extend-p)
  "Select all own actors between two corners on the map, additionally to the others, if
EXTEND-P. If there are several, the popup lists them beside the rightmost one."
  (let ((actors (actors-in-area view x1 y1 x2 y2)))
    (close-popup view)
    (setf (selected-tile view) nil
          (selected-building view) nil)
    (unless extend-p
      (setf (selected-actors view) nil))
    (setf (selected-actors view)
          (append (reverse (set-difference actors (selected-actors view)))
                  (selected-actors view)))
    (when (rest actors)
      (setf (popup-actors view) actors
            (popup-sides view) (sides-of-actors view actors)
            ;; it is open
            (popup-tile view) (get-tile (playfield (world view)) (coords (first actors)))))))

(defun band-area (view)
  "Return x and y of the start of the rubber band and of the mouse-pointer on the map
as list, or nil, if the mouse was hardly moved."
  (when (press view)
    (let* ((start (first (press view)))
           (from (raylib:get-world-to-screen-2d start (camera view)))
           (mouse (raylib:get-mouse-position))
           (pointer (raylib:get-screen-to-world-2d mouse (camera view))))
      (when (>= (max (abs (- (vx from) (vx mouse)))
                     (abs (- (vy from) (vy mouse))))
                +drag-pixels+)
        (list (vx start) (vy start) (vx pointer) (vy pointer))))))

(defun finish-press (view)
  "Do, what the pressed mouse-button was for, as soon as it is released: select the
actors in the rubber band or what was clicked."
  (when (and (press view)
             (not (mouse-button-down-p :mouse-button-left)))
    (let ((area (band-area view)))
      (destructuring-bind (start tile actor) (press view)
        (declare (ignore start))
        (setf (press view) nil)
        (cond
          (area
           (destructuring-bind (x1 y1 x2 y2) area
             (select-area view x1 y1 x2 y2 (shift-down-p))))
          (actor
           (close-popup view)
           (select-actors view (list actor) (shift-down-p)))
          (t
           (click-tile view tile (shift-down-p))))))))

(defun draw-band (view)
  "Draw the rubber band."
  (let ((area (band-area view)))
    (when area
      (destructuring-bind (x1 y1 x2 y2) area
        (destructuring-bind (width height) (upright-place view (- x2 x1) (- y2 y1))
          (let ((rectangle (raylib:make-rectangle :x (+ x1 (min 0 width)) :y (+ y1 (min 0 height))
                                                  :width (abs width) :height (abs height))))
            (upright (view x1 y1)
              (raylib:draw-rectangle-rec
               rectangle (apply #'raylib:make-rgba (append +band-color+ '(70))))
              (raylib:draw-rectangle-lines-ex
               rectangle (/ 2.0 (raylib:camera2d-zoom (camera view)))
               (apply #'raylib:make-rgba (append +band-color+ '(255)))))))))))

(defun click-popup (view entry extend-p)
  "Select ENTRY of the popup. With EXTEND-P it stays open to select more."
  (let ((selectable-p (or (eq entry :all) (own-p view entry))))
    (when selectable-p
      (select-entry view entry extend-p)
      (unless (and extend-p (not (typep entry 'building)))
        (close-popup view)))))

(defun shift-down-p ()
  "Return true, as long as one of the shift keys is held."
  (or (raylib:is-key-down :key-left-shift)
      (raylib:is-key-down :key-right-shift)))

(defun finish-area (view)
  "Search in the selected area, as soon as the mouse-button is released."
  (when (and (area-start view)
             (not (mouse-button-down-p :mouse-button-left)))
    (when (equal (current-action view) '(:search))
      (order-search view (area-start view) (pointed-tile view)))
    (setf (area-start view) nil)))

(defun handle-map-click (view)
  "Remember, where the mouse-button was pressed, see FINISH-PRESS. The moving actor
there counts, or, if it is already selected, the tile below.
If an action has been chosen, the click selects its target instead."
  (cond
    ;; an area begins here, it is finished by FINISH-AREA
    ((equal (current-action view) '(:search))
     (setf (area-start view) (tile-under-pointer view)))
    ((current-action view)
     (click-target view (tile-under-pointer view)))
    (t
     (let ((actor (moving-actor-under-pointer view)))
       (setf (press view)
             (list (raylib:get-screen-to-world-2d (raylib:get-mouse-position)
                                                  (camera view))
                   (tile-under-pointer view)
                   (when (and actor
                              (or (shift-down-p)
                                  (not (equal (selected-actors view)
                                              (list actor)))))
                     actor)))))))

;;; The popup

(defun popup-entries (view)
  "Return the entries to show in the popup and the number of all as values."
  (let* ((entries (listed-entries view))
         (number (length entries))
         (first (clamp (popup-first view) 0 (max 0 (- number +popup-rows+)))))
    (values (subseq entries first (min number (+ first +popup-rows+)))
            number)))

(defun popup-area (view)
  "Return x, y, width and height of the popup as values.
It is beside its tile, or, for actors selected with the rubber band, at the right of the rightmost
one. If there is no space left, it is at the left of the leftmost one. It is always completely inside of
the window."
  (multiple-value-bind (menu-x menu-y menu-width) (menu-area)
    (declare (ignore menu-y))
    (let* ((entries (popup-entries view))
           (corner (if (popup-sides view)
                       (apply #'screen-place view (first (popup-sides view)))
                       (tile-corner view (popup-tile view) 1 0)))
           (width (+ +actor-row-height+ 10 (* 3 +menu-padding+)
                     (loop for text in (cons "Shift: select several"
                                             (mapcar (lambda (entry)
                                                       (entry-text view entry))
                                                     entries))
                           maximize (raylib:measure-text text
                                                         +menu-font-size+))))
           (height (+ (* (length entries) +actor-row-height+)
                      (menu-line-height)
                      (* 2 +menu-padding+)))
           (left (+ menu-x menu-width +menu-padding+))
           (right (- (raylib:get-screen-width) width +menu-padding+)))
      (when (and (popup-sides view)
                 (> (+ (first corner) +menu-padding+) right))
        (destructuring-bind (x y) (apply #'screen-place view (second (popup-sides view)))
          (when (>= (- x width +menu-padding+) left)
            (setf corner (list (- x width (* 2 +menu-padding+)) y)))))
      (values (max left
                   (min (+ (floor (first corner)) +menu-padding+) right))
              (max +menu-padding+
                   (min (floor (second corner))
                        (- (raylib:get-screen-height) height +menu-padding+)))
              width
              height))))

(defun mouse-over-popup-p (view)
  "Return true, if the popup is open and the mouse-pointer is over it."
  (and (popup-tile view)
       (multiple-value-call #'mouse-over-area-p (popup-area view))))

(defun popup-entry-under-pointer (view)
  "Return the entry under the mouse-pointer in the popup or nil."
  (when (popup-tile view)
    (multiple-value-bind (x y width) (popup-area view)
      (row-under-pointer (values (popup-entries view))
                         x (+ y +menu-padding+) width))))

(defun scroll-popup (view rows)
  "Scroll the popup by ROWS."
  (let ((number (nth-value 1 (popup-entries view))))
    (setf (popup-first view)
          (clamp (+ (popup-first view) rows)
                 0 (max 0 (- number +popup-rows+))))))

(defun attack-target (view tile &optional attack)
  "Return the actor or building at TILE to use ATTACK for, or nil.
Enemies come first, then the ones of neutral players, among them warriors first and buildings last. A
healing spell is for the one hurt most."
  (let* ((actors (shown-actors view tile))
         (objects (append (remove-if-not #'warrior-p actors)
                          (remove-if #'warrior-p actors)
                          (when (shown-building view tile)
                            (list (shown-building view tile)))))
         (possible (remove-if-not (lambda (object)
                                    (possible-target-p (player view) object attack))
                                  objects)))
    (cond
      ((not (seen-p view (coords tile))) nil)
      ((and attack (healing-p attack))
       (first (sort (copy-list possible) #'<
                    :key (lambda (actor) (/ (life actor) (max-life actor))))))
      (t
       (or (find-if (lambda (object) (enemy-p (player view) object)) possible)
           (first possible))))))

(defun order-attack (view tile &optional attack)
  "Let the selected actors attack, what is on TILE. Return true, if they do."
  (let ((object (attack-target view tile attack))
        (actors (able-actors view :attack attack)))
    (when (and object actors)
      (apply #'give-order view :attack (mapcar #'id actors)
             (if (typep object 'actor) (id object) (coords object))
             (when attack (list attack))))))

(defun order-boarding (view tile)
  "Let the selected actors get on board of the ship on TILE. Return true, if they do."
  (let ((ship (ship-at view tile))
        (actors (able-actors view :board)))
    (when (and ship actors)
      (give-order view :board (mapcar #'id actors) (id ship)))))

(defun order-mounting (view tile)
  "Let the selected actors ride on the own mounts on TILE. Return true, if they do."
  (let ((mounts (mounts-at view tile))
        (riders (able-actors view :mount)))
    (when (and mounts riders)
      (give-order view :mount (mapcar #'id riders) (mapcar #'id mounts)))))

(defun order-trading (view tile)
  "Let the selected caravans trade with TILE. Return true, if they do."
  (let ((caravans (able-actors view :trade)))
    (when (and caravans (seen-p view (coords tile)))
      (give-order view :trade (mapcar #'id caravans) (coords tile)))))

(defun send-to-tile (view tile)
  "Send the selected actors to TILE or let them attack, if an enemy is there. Somebody neutral is only
attacked with the button or the key for it. If it is
an own anchored ship, they get on board, unless ships are selected as well. If all of them can
ride on somebody there, they do so, and caravans trade with villages and cities."
  (setf (chosen-action view) nil)
  (or (let ((object (attack-target view tile)))
        (and object
             (enemy-p (player view) object)
             (order-attack view tile)))
      (and (null (selected-ships view))
           (order-boarding view tile))
      (and (every (lambda (actor) (able-p actor :mount)) (selected-actors view))
           (order-mounting view tile))
      (and (every (lambda (actor) (able-p actor :trade)) (selected-actors view))
           (order-trading view tile))
      (give-order view :move (mapcar #'id (selected-actors view)) (coords tile))))

(defun send-on (view tile)
  "Let the selected actors go to TILE, after they have finished their way."
  (setf (chosen-action view) nil)
  (give-order view :move-on (mapcar #'id (selected-actors view)) (coords tile)))

(defun send-selected-actors (view &optional on-p)
  "Send the selected actors to the tile under the mouse-pointer, with ON-P after the places, they
are already sent to. If a building is selected, it is for the ones, who will be trained there."
  (let ((tile (tile-under-pointer view)))
    (when (and tile (not (mouse-over-menu-p view)))
      (cond
        ((training-building view) (order-trained view tile))
        (on-p (send-on view tile))
        (t (send-to-tile view tile))))))

(defun order-trained (view tile)
  "Let everybody, who is trained in the selected building, go to TILE afterwards. At the building
itself, they stay there."
  (let ((building (training-building view)))
    (when building
      (setf (chosen-action view) nil)
      (give-order view :send-trained (coords building) (coords tile)))))

(defun order-action (view action tile)
  "Let the selected actors, that are able to, do ACTION at TILE."
  (destructuring-bind (name &rest arguments) action
    (let ((ids (mapcar #'id (able-for-action view action))))
      (case name
        (:attack (order-attack view tile (first arguments)))
        (:board (order-boarding view tile))
        (:mount (order-mounting view tile))
        (:send-trained (order-trained view tile))
        (:harvest
         (if (and (null arguments) (work-options view tile))
             ;; the player has to tell first, what
             (setf (work-choice view) tile)
             (apply #'give-order view :harvest ids (coords tile) arguments)))
        (t (apply #'give-order view name ids
                  (append arguments (list (coords tile)))))))))

(defun action-at-pointer (view action)
  "Let the selected actors do ACTION at the tile under the mouse-pointer."
  (let ((tile (tile-under-pointer view)))
    (when (and tile (not (mouse-over-menu-p view)))
      (setf (chosen-action view) nil)
      (when (and (eq (first action) :build) (able-actors view :build))
        (let ((problem (action-problem view action tile)))
          (when problem
            (show-message view problem))))
      (order-action view action tile))))

;;; Actions of actors need a target: a click at the button chooses the action,
;;; then a frame follows the mouse-pointer until a tile is clicked.

(defun current-action (view)
  "Return the action, for which a tile has to be selected now, or nil."
  (let ((action (chosen-action view)))
    (when (and action
               (if (eq (first action) :send-trained)
                   (training-building view)
                   (able-for-action view action)))
      action)))

(defun click-action (view action)
  "Choose ACTION, a second click cancels it. Orders for buildings are given immediately."
  (cond
    ((eq (first action) :work-on)
     (order-action view (list :harvest (second action)) (work-choice view))
     (setf (work-choice view) nil))
    ((eq (first action) :produce)
     (give-order view :produce (coords (selected-building view)) (second action)))
    ((eq (first action) :train)
     (let ((problem (train-problem (world view) (player view) (selected-building view)
                                   (second action))))
       (if problem
           (show-message view (training-text problem (second action)))
           (give-order view :train (coords (selected-building view)) (second action)))))
    ((eq (first action) :stop-training)
     (give-order view :stop-training (coords (selected-building view))))
    ;; the menu stays open, so that something else can be chosen
    ((and (eq (first action) :build) (needs-text view (second action)))
     (show-message view (format nil "~A: ~A" (kind-name (second action))
                                (needs-text view (second action)))))
    ((eq (first action) :load) nil)
    ((member (first action) '(:unload :leave))
     (apply #'give-order view :unload (mapcar #'id (selected-ships view))
            (rest action)))
    ((eq (first action) :dismount)
     (unless (give-order view :dismount (mapcar #'id (remove-if-not #'rider
                                                                    (selected-actors view))))
       (show-message view "Nobody can get off here")))
    ((member (first action) '(:build-menu :gather-menu))
     (close-popup view)
     (setf (submenu view) (unless (eq (submenu view) (first action))
                            (first action))
           (actors-menu-open-p view) nil))
    (t
     (close-popup view)
     (setf (submenu view) nil)
     (setf (chosen-action view)
           (if (equal action (current-action view)) nil action)))))

(defun boarding-problem (view tile)
  "Return, why the selected actors can't get on board of a ship on TILE, or nil."
  (let ((ship (ship-at view tile))
        (weights (mapcar #'weight (able-actors view :board))))
    (cond
      ((null ship) "No own ship")
      ((not (anchored-p ship)) "It isn't anchored")
      ((every (lambda (weight) (> weight (capacity ship))) weights) "Too heavy")
      ((every (lambda (weight) (> weight (free-capacity ship))) weights)
       "No space left"))))

(defun trading-problem (view tile)
  "Return, why none of the selected caravans can trade with TILE, or nil."
  (let ((problems (loop for actor in (able-actors view :trade)
                        collect (trade-problem (world view) (player view) actor (coords tile)))))
    (unless (member nil problems)
      (ecase (first problems)
        (:impossible "Only with villages, cities and allies")
        (:outpost "No trading outpost can be reached")))))

(defun action-problem (view action tile)
  "Return, why the selected actors can't do ACTION on TILE, as text or nil."
  (destructuring-bind (name &optional kind) action
    (cond
      ;; actors can be sent everywhere, too
      ((eq name :send-trained) nil)
      ((not (seen-p view (coords tile)))
       ;; searching there is a way to explore it
       (unless (eq name :search)
         "Not explored yet"))
      ((eq name :attack)
       (cond
         ((attack-target view tile kind) nil)
         ((and kind (healing-p kind)) "Nobody is hurt")
         (t "Nobody to attack")))
      ((eq name :board)
       (boarding-problem view tile))
      ((eq name :mount)
       (unless (mounts-at view tile)
         "Nobody to ride on"))
      ((eq name :trade)
       (trading-problem view tile))
      ((and (eq name :harvest) (unfinished-building (player view) tile))
       (unless (able-for-action view (list :build (kind (overlay tile))))
         "Dwarfs only build mines"))
      ((and (eq name :harvest) (overlay tile) (harvestable-kinds (overlay tile))
            (notany (lambda (actor) (useful-in-p actor (overlay tile)))
                    (able-actors view :harvest)))
       "Dwarfs only dig in mines")
      ((and (eq name :build) (null (able-for-action view action)))
       "Dwarfs only build mines")
      ((notany (lambda (actor) (can-enter-p actor tile)) (able-actors view name))
       "Can't go there")
      ((eq name :anchor)
       (ecase (anchor-problem (world view) (player view) (coords tile))
         ((nil) nil)
         (:impossible "Can't go there")
         (:coast "Only where harbours are possible")))
      ((eq name :build)
       (ecase (build-problem (world view) (player view) kind (coords tile))
         ((nil) nil)
         (:occupied (if (garbage-p (overlay tile))
                        "There is garbage"
                        "There is a building"))
         (:ground "Not on this ground")
         (:beside "Only at the coast or a river")
         (:far (format nil "Only up to ~D tiles from your oldest building"
                       (kind-property +overlays+ kind :near-home)))
         (:needs (needs-text view kind))
         (:cost "Too expensive")
         (:impossible "Not possible")))
      ((and (eq name :harvest) kind)
       (ecase (product-problem (player view) tile kind)
         ((nil) nil)
         (:unknown "Not found yet")
         (:empty "Nothing left")
         (:impossible "Nothing to harvest")))
      ((eq name :gather)
       (ecase (gather-problem tile kind)
         ((nil) nil)
         (:occupied (if (garbage-p (overlay tile))
                        "There is garbage"
                        "There is a building"))
         (:empty (format nil "No ~(~A~) here" (kind-name kind)))
         (:impossible "Not possible")))
      ((eq name :repair)
       (ecase (repair-problem (player view) tile)
         ((nil) nil)
         (:impossible "No own building")
         (:undamaged "Not damaged")
         (:cost "Too expensive")))
      ((eq name :clear)
       (ecase (clearing-problem (player view) tile)
         ((nil) nil)
         (:impossible "No garbage")
         (:cost (format nil "Needs ~A"
                        (cost-text (kind-property +overlays+ :garbage
                                                  :clearing-cost))))))
      ((task-possible-p (world view) (player view) name (coords tile)) nil)
      ((eq name :search) "Already searched")
      (t "Nothing to harvest"))))

(defun gather-text (resource)
  "Return, how to call gathering RESOURCE by hand, f.e. \"Gather wood\"."
  (format nil "Gather ~(~A~)" (kind-name resource)))

(defun trade-bonus-percent (view tile)
  "Return, how many percent more gold the first selected caravan gets for trading with TILE, as it is
farther away, or nil, if it can't trade there."
  (let* ((caravan (first (able-actors view :trade)))
         (player (player view))
         (coords (coords tile))
         (home (when (and caravan (trading-partner-p player tile))
                 (home-outpost (world view) player caravan coords))))
    (when home
      (round (* 100 (1- (trade-factor coords (coords home))))))))

(defun action-text (view action tile)
  "Return, what clicking TILE would do, f.e. \"Build sawmill\"."
  (destructuring-bind (name &optional kind) action
    (ecase name
      (:search "Search for gold")
      (:send-trained (if (framed-p view tile) "New units stay here" "New units go here"))
      (:repair "Repair")
      (:anchor "Anchor")
      (:board (let ((ship (ship-at view tile)))
                (format nil "Go on board~@[  ~A~]"
                        (when ship (load-text (list ship))))))
      (:mount "Ride")
      (:trade (format nil "Trade~@[ with this ~(~A~)~]~@[  +~D % gold~]"
                      (when (trading-partner-p (player view) tile)
                        (kind-name (if (trading-outpost-p (overlay tile))
                                       :trading-outpost
                                       (kind tile))))
                      (trade-bonus-percent view tile)))
      (:clear (format nil "Clear up~@[  ~A~]"
                      ;; the first one pays
                      (when (and (garbage-p (overlay tile))
                                 (finished-p (overlay tile)))
                        (cost-text (kind-property +overlays+ :garbage
                                                  :clearing-cost)))))
      (:harvest (if (unfinished-building (player view) tile)
                    (format nil "Finish ~(~A~)" (kind-name (kind (overlay tile))))
                    (format nil "~:[Work here~;Harvest ~:*~(~A~)~]" (and kind (kind-name kind)))))
      (:gather (gather-text kind))
      (:attack (let ((object (unless (and kind (healing-p kind))
                               (attack-target view tile kind))))
                 (format nil "~A~:[~; a neutral player~]" (if kind (kind-name kind) "Attack")
                         (and object (not (enemy-p (player view) object))))))
      (:build
       ;; if it is possible, although there is a building, it is unfinished
       (format nil "~:[Build~;Continue~] ~(~A~)"
               (and (overlay tile) (not (action-problem view action tile)))
               (kind-name kind))))))

(defun order-search (view from to)
  "Let the selected actors search the area between the tiles FROM and TO.
If there is nothing to search, the action stays chosen."
  (when (give-order view :search
                    (mapcar #'id (able-actors view :search))
                    (coords from) (coords to))
    (setf (chosen-action view) nil)))

(defun target-area (view tile)
  "Return the two corners of the area to select, if the mouse is over TILE."
  (list (coords (or (area-start view) tile)) (coords tile)))

(defun area-text (view area)
  "Return, what would be done in AREA, and as second value, why it isn't possible."
  (let ((number (length (searchable-coords (world view) (player view)
                                           (able-actors view :search) area))))
    (values (format nil "Search ~D tile~:P for gold" number)
            (when (zerop number) "Nothing left to search"))))

(defun click-target (view tile)
  "Let the selected actors do the chosen action on TILE, if it is possible.
Otherwise it stays chosen, so another tile can be clicked."
  (let ((action (current-action view)))
    (when (and tile (not (action-problem view action tile)))
      (order-action view action tile)
      (setf (chosen-action view) nil))))

(defun handle-menu-click (view)
  "Use the menu for the game, fold or unfold the actors-menu, place an actor, select one in the popup, center
the map on a selected one or the clicked place of the minimap, or let the selected
ones do something."
  (let ((kind (actor-under-pointer view))
        (entry (popup-entry-under-pointer view))
        (selected-actor (selection-box-actor-under-pointer view))
        (action (action-under-pointer view)))
    (cond
      ;; it is above everything else
      ((mouse-over-game-menu-p view)
       (click-game-menu view))
      ((mouse-over-pause-p view)
       (click-pause view))
      ((mouse-over-chat-p view))
      ;; and the popup above the rest
      ((mouse-over-popup-p view)
       (when entry
         (click-popup view entry (shift-down-p))))
      ((mouse-over-result-p view)
       (when (multiple-value-call #'mouse-over-area-p (new-game-area view))
         (choose-in-game-menu view :surrender)))
      ((mouse-over-player-list-p view))
      ((mouse-over-legend-p view)
       (click-legend view))
      ((mouse-over-minimap-p view)
       (multiple-value-bind (x y) (minimap-area view)
         (let ((mouse (raylib:get-mouse-position)))
           (click-minimap view (- (vx mouse) x) (- (vy mouse) y)))))
      ((mouse-over-compass-p)
       (click-compass view (raylib:get-time) (raylib:get-mouse-position)))
      (kind
       (place-actor-on-selected-tile view kind))
      ((mouse-over-actors-menu-header-p)
       (setf (actors-menu-open-p view) (not (actors-menu-open-p view))
             (submenu view) nil))
      (selected-actor
       (center-map view selected-actor))
      (action
       (click-action view action)))))

(defun change-selected-tile (view kind)
  "Change the selected tile to KIND, if there is one. It is only for testing."
  (when (selected-tile view)
    (give-order view :change-tile kind (coords (selected-tile view)))))

(defparameter +number-keys+
  '(:key-zero :key-one :key-two :key-three :key-four :key-five :key-six :key-seven
    :key-eight :key-nine)
  "The keys for the numbers from 0 to 9.")

(defun handle-input (view)
  "Handle the keys and the mouse for this frame."
  (let ((wheel (raylib:get-mouse-wheel-move))
        (key (raylib:get-key-pressed))
        scale)
    (handle-window-keys)
    (setf key (handle-chat-key view key))
    ;; the tile to describe, it stays the same, while the mouse is over the menu
    (unless (mouse-over-menu-p view)
      (let ((tile (tile-under-pointer view)))
        (when tile
          (setf (pointed-tile view) tile))))
    (forget-dead view)
    ;; everybody has left
    (when (and (popup-tile view)
               (null (listed-entries view)))
      (close-popup view))
    ;; keys
    (let ((number (position key +number-keys+)))
      (when number
        (handle-number view number
                       :control-p (or (raylib:is-key-down :key-left-control)
                                      (raylib:is-key-down :key-right-control))
                       :alt-p (or (raylib:is-key-down :key-left-alt)
                                  (raylib:is-key-down :key-right-alt)))))
    (case key
      (:key-escape
       (toggle-pause view))
      (:key-m
       (send-selected-actors view (shift-down-p)))
      (:key-g
       (action-at-pointer view '(:search)))
      (:key-b
       (action-at-pointer view '(:build :barracks)))
      (:key-w
       (action-at-pointer view '(:build :sawmill)))
      (:key-n
       (action-at-pointer view '(:build :mine)))
      (:key-f
       (action-at-pointer view '(:build :farm)))
      (:key-h
       (show-home view))
      (:key-v
       (action-at-pointer view '(:harvest)))
      (:key-r
       (action-at-pointer view '(:repair)))
      (:key-x
       (action-at-pointer view '(:clear)))
      (:key-e
       (action-at-pointer view '(:board)))
      (:key-j
       (action-at-pointer view '(:mount)))
      (:key-k
       (action-at-pointer view '(:anchor)))
      (:key-u
       (when (selected-ships view)
         (click-action view '(:unload))))
      (:key-a
       (action-at-pointer view '(:attack)))
      (:key-c
       (show-next-player view))
      (:key-t
       (when (feature-p :testing)
         (print (mapcar #'coords (tiles-currently-visible view))))))
    ;; wheel
    (when (and (/= wheel 0) (mouse-over-popup-p view))
      (scroll-popup view (if (plusp wheel) -1 1))
      (setf wheel 0))
    (when (and (/= wheel 0) (mouse-over-legend-p view))
      (let ((rows (nth-value 4 (legend-area view))))
        (when rows
          (scroll-legend view rows (+ (legend-start view rows) (if (plusp wheel) -1 1)))))
      (setf wheel 0))
    (when (/= wheel 0 )
      (let ((mouse-world-pos
              (raylib:get-screen-to-world-2d (raylib:get-mouse-position)
                                             (camera view))))
        (setf (raylib:camera2d-offset (camera view))
              (raylib:get-mouse-position))
        (setf (raylib:camera2d-target (camera view))
              mouse-world-pos)
        (setf scale (* wheel 0.05))
        (setf (raylib:camera2d-zoom (camera view))
              (clamp (+ (raylib:camera2d-zoom (camera view)) scale) 0.1 3.0))))
    ;; mouse-button-middle
    (when (or (and (mouse-button-down-p :mouse-button-middle)
                   (not (mouse-over-menu-p view)))
              (and (raylib:is-key-down :key-space)
                   ;; else it is a letter
                   (not (chat-text view))))
      (let ((delta (raylib:get-mouse-delta)))
        (setf delta (v* (apply #'vec (map-place view (vx delta) (vy delta)))
                        (/ -1 (raylib:camera2d-zoom (camera view)))))
        (setf (raylib:camera2d-target (camera view))
              (v+ (raylib:camera2d-target (camera view))
                  delta))))
    (scroll-at-edge view)
    ;; mouse-button-right
    (when (mouse-button-pressed-p :mouse-button-right)
      (cond
        ((work-choice view)
         (setf (work-choice view) nil))
        ((current-action view)
         (setf (chosen-action view) nil
               (area-start view) nil))
        (t
         (unless (mouse-over-menu-p view)
           (close-popup view))
         (send-selected-actors view (shift-down-p)))))
    ;; mouse-botton-left
    (when (turning view)
      (if (mouse-button-down-p :mouse-button-left)
          (turn-map view (+ (turning view) (compass-direction (raylib:get-mouse-position))))
          (setf (turning view) nil)))
    (drag-legend view)
    (finish-area view)
    (finish-press view)
    (when (and (mouse-button-pressed-p :mouse-button-left)
               (not (mouse-over-game-menu-p view)))
      (setf (game-menu-open-p view) nil))
    (cond
      ;; clicks on the menu don't reach the map
      ((mouse-over-menu-p view)
       (when (mouse-button-pressed-p :mouse-button-left)
         (handle-menu-click view)))
      ((mouse-button-pressed-p :mouse-button-left)
       (if (work-choice view)
           (setf (work-choice view) nil)
           (handle-map-click view))))))

;;; The compass: its ground has the color of the player, dragging it turns the map

(defparameter +compass-radius+ 75
  "Radius of the compass in pixels.")
(defparameter +compass-distance+ 100
  "Distance of the center of the compass to the right and the lower edge of the window in pixels.")
(defparameter +compass-snap+ 5
  "If north, east, south or west are closer to the top than that many degrees, they are exactly there.")

(defun compass-center (&optional (width (raylib:get-screen-width))
                         (height (raylib:get-screen-height)))
  "Return the center of the compass in a window of WIDTH and HEIGHT as list."
  (list (- width +compass-distance+) (- height +compass-distance+)))

(defun mouse-over-compass-p ()
  "Return true, if the mouse-pointer is over the compass."
  (let ((mouse (raylib:get-mouse-position)))
    (<= (distance (list (vx mouse) (vy mouse)) (compass-center)) +compass-radius+)))

(defun compass-direction (mouse &optional (center (compass-center)))
  "Return the direction from CENTER to the position MOUSE in degrees, clockwise."
  (* (/ 180 pi) (atan (- (vy mouse) (second center)) (- (vx mouse) (first center)))))

(defun snapped-rotation (angle)
  "Return ANGLE as rotation of the map, from 0 to 360. See +COMPASS-SNAP+."
  (let* ((angle (mod angle 360))
         (quarter (* 90 (round angle 90))))
    (mod (if (< (abs (- angle quarter)) +compass-snap+) quarter angle)
         360)))

(defun turn-map (view angle &optional (width (raylib:get-screen-width))
                              (height (raylib:get-screen-height)))
  "Turn the map around the center of the window of WIDTH and HEIGHT, until it is turned by ANGLE."
  (let* ((camera (camera view))
         (center (vec (/ width 2) (/ height 2)))
         (place (raylib:get-screen-to-world-2d center camera)))
    (setf (raylib:camera2d-offset camera) center
          (raylib:camera2d-target camera) place
          (raylib:camera2d-rotation camera) (float (snapped-rotation angle) 1.0))))

(defparameter +double-click-seconds+ 0.4
  "Two clicks within that many seconds are a double click.")

(defun double-click-p (last now)
  "Return true, if a click at the time NOW is the second one of a double click. LAST is the time of the
one before or nil."
  (and last (<= (- now last) +double-click-seconds+)))

(defun click-compass (view now mouse &optional (width (raylib:get-screen-width))
                                       (height (raylib:get-screen-height)))
  "Begin to turn the map with the pointer at MOUSE. A double click turns it back to north. NOW is the
time, WIDTH and HEIGHT are the ones of the window."
  (cond
    ((double-click-p (compass-click view) now)
     (setf (compass-click view) nil
           (turning view) nil)
     (turn-map view 0 width height))
    (t
     (setf (compass-click view) now
           (turning view) (- (rotation view)
                             (compass-direction mouse (compass-center width height)))))))

(defparameter +compass-tint+ 0.45
  "How strong the color of the player is on the ground of the compass, from 0 (white) to 1.")

(defun compass-ground (player)
  "Return the color of the ground of the compass for PLAYER, partly transparent. See +COMPASS-TINT+."
  (append (mapcar (lambda (part)
                    (round (+ (* +compass-tint+ part) (* (- 1 +compass-tint+) 255))))
                  (color player))
          '(225)))

(defun draw-compass (view)
  "Draw the compass in the lower right corner of the window, black on the color of the player. It shows,
how the map is turned."
  (destructuring-bind (x y) (compass-center)
    (let ((width (raylib:texture-width +compass+))
          (height (raylib:texture-height +compass+)))
      (raylib:draw-circle x y (float +compass-radius+ 1.0)
                          (part-color (compass-ground (player view))))
      (when (or (turning view) (mouse-over-compass-p))
        (raylib:draw-circle-lines x y (float +compass-radius+ 1.0) (player-color (player view))))
      ;; with white, the texture keeps its own color: black
      (raylib:draw-texture-pro
       +compass+
       (raylib:make-rectangle :x 0 :y 0 :width width :height height)
       (raylib:make-rectangle :x x :y y :width width :height height)
       (vec (/ width 2) (/ height 2))
       (float (rotation view) 1.0) :white))))

;;; The pointer at the edge of the window moves the map

(defparameter +edge-width+ 6
  "If the pointer is closer to the edge of the window than that many pixels, the map moves.")
(defparameter +edge-speed+ 300
  "How many pixels per second the map moves then. With 0, it doesn't.")

(defun edge-direction (mouse width height)
  "Return, which edges of a window of WIDTH and HEIGHT the position MOUSE touches, as list: -1 for the
left one, 1 for the right one, else 0, and the same for the upper and the lower one."
  (flet ((side (place size)
           (cond
             ((< place +edge-width+) -1)
             ((>= place (- size +edge-width+)) 1)
             (t 0))))
    (list (side (vx mouse) width) (side (vy mouse) height))))

(defun scroll-map (view direction seconds &optional (width (raylib:get-screen-width))
                                            (height (raylib:get-screen-height)))
  "Move the map for SECONDS to DIRECTION, see EDGE-DIRECTION. The center of the window of WIDTH and
HEIGHT doesn't leave the map."
  (let* ((camera (camera view))
         (center (raylib:get-screen-to-world-2d (vec (/ width 2) (/ height 2)) camera))
         (way (/ (* +edge-speed+ seconds) (raylib:camera2d-zoom camera))))
    (flet ((shift (place step size)
             ;; somebody may have dragged it beyond the edge: then it only comes back
             (- (clamp (+ place step) (min place 0) (max place size)) place)))
      (destructuring-bind ((right down) (columns rows))
          (list (map-place view (* way (first direction)) (* way (second direction)))
                (size (playfield (world view))))
        (setf (raylib:camera2d-target camera)
              (v+ (raylib:camera2d-target camera)
                  (vec (shift (vx center) right (* +tile-width+ columns))
                       (shift (vy center) down (* +tile-height+ rows)))))))))

(defun scroll-at-edge (view)
  "Move the map, if the pointer touches the edge of the window. It doesn't, while the map is dragged or
turned, the pointer is somewhere else, or above a list."
  (when (and (raylib:is-cursor-on-screen)
             (raylib:is-window-focused)
             (not (turning view))
             (not (legend-grip view))
             (not (mouse-button-down-p :mouse-button-middle))
             (not (raylib:is-key-down :key-space))
             (not (mouse-over-menu-p view)))
    (let ((direction (edge-direction (raylib:get-mouse-position) (raylib:get-screen-width)
                                     (raylib:get-screen-height))))
      (unless (equal direction '(0 0))
        ;; a long pause between two pictures isn't a jump
        (scroll-map view direction (min 0.1 (raylib:get-frame-time)))))))

(defun group-by (key actors)
  "Return a list of lists of the ACTORS, for which KEY returns EQUAL values."
  (let ((groups nil))
    (loop for actor in actors
          for value = (funcall key actor)
          for group = (assoc value groups :test #'equal)
          do
             (if group
                 (push actor (rest group))
                 (push (list value actor) groups)))
    (mapcar (lambda (group) (reverse (rest group)))
            (reverse groups))))

(defun stack-shift (count)
  "Return, how far the topmost image of a stack of COUNT actors is shifted."
  (* +actor-stack-step+ (1- (min count +actor-stack-max+))))

(defun draw-actor-count (count x y scale)
  "Draw COUNT as small badge with its upper left corner at X, Y."
  (let* ((font-size (max 20 (round (* 36 scale))))
         (text (format nil "~D" count))
         (text-width (raylib:measure-text text font-size))
         (radius (/ (+ (max text-width font-size) 8) 2.0))
         (center-x (round (+ x radius)))
         (center-y (round (+ y radius))))
    (raylib:draw-circle center-x center-y radius :black)
    (raylib:draw-circle center-x center-y (- radius 2.0) :white)
    (raylib:draw-text text
                      (- center-x (floor text-width 2))
                      (- center-y (floor font-size 2))
                      font-size :black)))

(defun update-pose (view actor dx dy scale)
  "Let the pose of ACTOR glide towards DX, DY and SCALE.
So nothing jumps, if actors come to a tile or leave it."
  (let ((pose (gethash actor (poses view)))
        (ratio (- 1 (exp (* -8 (raylib:get-frame-time))))))
    (setf (gethash actor (poses view))
          (if pose
              (mapcar (lambda (from to) (+ from (* ratio (- to from))))
                      pose (list dx dy scale))
              (list dx dy scale)))))

(defun player-color (player)
  "Return the color of PLAYER, as raylib needs it."
  (apply #'raylib:make-rgba (append (color player) '(255))))

(defun draw-life (object x y width)
  "Draw a bar with the life of OBJECT at X, Y, if it is hurt."
  (when (and (hurt-p object) (alive-p object))
    (let ((part (/ (life object) (max-life object)))
          (height (max 4 (round width 9))))
      (raylib:draw-rectangle (round x) (round y) (round width) height :black)
      (raylib:draw-rectangle (+ (round x) 1) (+ (round y) 1)
                             (round (* part (- width 2))) (- height 2)
                             (cond
                               ((> part 0.6) (raylib:make-rgba 40 180 70 255))
                               ((> part 0.3) (raylib:make-rgba 240 170 0 255))
                               (t (raylib:make-rgba 220 40 40 255)))))))

(defun draw-group-numbers (view actor x y size)
  "Draw the numbers of the groups of ACTOR in a box at X, Y, as high as half of SIZE."
  (let ((numbers (group-numbers view actor)))
    (when numbers
      (let* ((text (format nil "~{~D~^ ~}" numbers))
             (font-size (max 1 (round (* 0.4 size))))
             (width (raylib:measure-text text font-size))
             (border (max 1 (round (* 0.06 size))))
             (x (round x))
             (y (round y)))
        (raylib:draw-rectangle x y (+ width (* 4 border)) (+ font-size (* 2 border))
                               (player-color (owner actor)))
        (raylib:draw-text text (+ x (* 2 border)) (+ y border) font-size :white)))))

;;; Short moves of idle actors, see glimpses.lisp

(defun shown-glimpse (view actor time)
  "Return the values of CURRENT-GLIMPSE for ACTOR at TIME, nil, if it is busy."
  (cond
    ((or (not (member (status actor) '(:idle :waiting))) (way actor) (plusp (busy-seconds actor))
         ;; with a rider, it behaves
         (rider actor))
     (remhash actor (resting view))
     nil)
    (t
     (let ((since (or (gethash actor (resting view))
                      (setf (gethash actor (resting view)) time))))
       (when (>= (raylib:camera2d-zoom (camera view)) +glimpse-zoom+)
         (current-glimpse (kind actor) (id actor) time since))))))

(defgeneric draw-part (kind texture left top scale tint &rest properties)
  (:documentation "Draw a part of GLIMPSE-PARTS with PROPERTIES. The image TEXTURE of the
actor has its upper left corner at LEFT, TOP, its size is SCALE and its color TINT."))

(defmethod draw-part ((kind (eql :piece)) texture left top scale tint &rest properties)
  (destructuring-bind ((x y width height)
                       &key (dx 0) (dy 0) (angle 0) (pivot '(0 0)) (stretch '(1 1)) opacity)
      properties
    (destructuring-bind (pivot-x pivot-y) pivot
      (destructuring-bind (x-scale y-scale) (mapcar (lambda (n) (* (abs n) scale)) stretch)
        (raylib:draw-texture-pro
         texture
         ;; it is mirrored by a negative width
         (raylib:make-rectangle :x x :y y :height height
                                :width (if (minusp (first stretch)) (- width) width))
         (raylib:make-rectangle :x (+ left (* scale (+ pivot-x dx)))
                                :y (+ top (* scale (+ pivot-y dy)))
                                :width (* width x-scale) :height (* height y-scale))
         (vec (* x-scale (if (minusp (first stretch))
                             (- (+ x width) pivot-x)
                             (- pivot-x x)))
              (* y-scale (- pivot-y y)))
         (float angle 1.0)
         (if opacity
             (raylib:make-rgba 255 255 255 (round opacity))
             tint))))))

(defun part-color (color)
  "Return COLOR, a list of three or four numbers, as raylib needs it."
  (destructuring-bind (red green blue &optional (opacity 255)) color
    (raylib:make-rgba red green blue opacity)))

(defmethod draw-part ((kind (eql :line)) texture left top scale tint &rest properties)
  (declare (ignore texture tint))
  (destructuring-bind (x1 y1 x2 y2 width color) properties
    (raylib:draw-line-ex (vec (+ left (* scale x1)) (+ top (* scale y1)))
                         (vec (+ left (* scale x2)) (+ top (* scale y2)))
                         (float (* scale width) 1.0)
                         (part-color color))))

(defmethod draw-part ((kind (eql :circle)) texture left top scale tint &rest properties)
  (declare (ignore texture tint))
  (destructuring-bind (x y radius color) properties
    (raylib:draw-circle-v (vec (+ left (* scale x)) (+ top (* scale y)))
                          (float (* scale radius) 1.0)
                          (part-color color))))

(defmethod draw-part ((kind (eql :person)) texture left top scale tint &rest properties)
  (declare (ignore texture))
  (destructuring-bind (actor-kind x y size parts) properties
    (destructuring-bind (feet-x feet-y) +feet+
      (loop with texture = (actor-texture actor-kind *parts-owner*)
            for (kind . properties) in parts
            do
               (apply #'draw-part kind texture
                      (+ left (* scale (- x (* size feet-x))))
                      (+ top (* scale (- y (* size feet-y))))
                      (* scale size) tint properties)))))

(defmethod draw-part ((kind (eql :bubble)) texture left top scale tint &rest properties)
  (declare (ignore texture tint))
  (destructuring-bind (x y text) properties
    (let* ((size (round (* 20 scale)))
           (half (/ (raylib:measure-text text size) 2))
           (x (+ left (* scale x)))
           (y (+ top (* scale y))))
      (loop for (radius ink) in '((15 :black) (13 :white))
            do
               (raylib:draw-rectangle-rounded
                (raylib:make-rectangle :x (- x half (* scale radius)) :y (- y (* scale radius))
                                       :width (* 2 (+ half (* scale radius)))
                                       :height (* 2 scale radius))
                1.0 8 ink))
      (raylib:draw-text text (round (- x half)) (round (- y (/ size 2))) size :black))))

(defparameter +seats+
  '((:dragon  :x 82 :y 76 :size 0.62)
    (:colibri :x 66 :y 88 :size 0.55))
  "Kind of mount -> where its rider sits in the image, being 160 wide and high, and how large it is
compared with its usual size.")
(defparameter +sitting-height+ 118
  "How much of the image of a rider is drawn, the legs below are hidden.")

(defun draw-rider (mount left top scale)
  "Draw the rider of MOUNT, whose image has its upper left corner at LEFT, TOP and the size SCALE."
  (let ((rider (rider mount))
        (seat (rest (assoc (kind mount) +seats+))))
    (when (and rider seat)
      (destructuring-bind (&key x y size) seat
        (draw-part :piece (texture-of rider)
                   (+ left (* scale (- x (* 0.5 +actor-size+ size))))
                   (+ top (* scale (- y (* +sitting-height+ size))))
                   (* scale size) :white
                   (list 0 0 +actor-size+ +sitting-height+))))))

(defun shown-motion (view actor time)
  "Return the motion, that ACTOR makes at TIME, or nil, and how much of it has passed: a constant
one or a short move."
  (if (and (assoc (kind actor) +constant-motions+)
           (>= (raylib:camera2d-zoom (camera view)) +glimpse-zoom+))
      (constant-motion (kind actor) (id actor) time :moving-p (way actor))
      (shown-glimpse view actor time)))

(defun fights-visibly-p (view actor)
  "Return true, if ACTOR is attacking now, and there is a motion for it, see +FIGHT-MOTIONS+."
  (and (last-attack actor)
       (not (way actor))
       ;; with a rider, both would have to move
       (not (rider actor))
       (or (plusp (busy-seconds actor)) (eq (status actor) :fighting))
       (>= (raylib:camera2d-zoom (camera view)) +glimpse-zoom+)
       (fight-motion (kind actor) (last-attack actor))
       t))

(defun shown-fight-motion (view actor)
  "Return the motion, that ACTOR makes with its current attack, how much of it has passed, and as third
value, if it has to be mirrored, as the target is at the other side."
  (multiple-value-bind (motion side) (fight-motion (kind actor) (last-attack actor))
    (let* ((seconds (attack-property (last-attack actor) :seconds 1))
           (left (- (busy-seconds actor) (pending-seconds (world view))))
           (to-the-right (first (apply #'upright-place view
                                       (mapcar #'- (last-place actor) (location actor))))))
      (values motion
              (clamp (- 1 (/ left seconds)) 0 1)
              (if (eq side :right) (< to-the-right -0.1) (> to-the-right 0.1))))))

(defun draw-battle-cry (view actor)
  "Draw a bubble with the words, that ACTOR says with its attack just now, if there are any."
  (when (and (last-attack actor) (not (way actor)) (plusp (busy-seconds actor)))
    (let ((words (battle-cry (kind actor) (last-attack actor) (id actor) (attacks-made actor))))
      (when words
        (multiple-value-bind (x y) (actor-center view actor)
          (let* ((scale (third (gethash actor (poses view) '(0 0 1.0))))
                 (size (max (* 1.2 scale)
                            (/ +word-pixels+ 20.0 (raylib:camera2d-zoom (camera view)))))
                 ;; above the head
                 (bubble-y (- y (* scale (if (eq (kind actor) :wizard) 90 58)))))
            (upright (view x y)
              (draw-part :bubble nil x bubble-y size :white 0 0 words))))))))

(defun draw-battle-cries (view)
  "Draw, what the visible actors say, while they fight."
  (when (>= (raylib:camera2d-zoom (camera view)) +glimpse-zoom+)
    (dolist (actors (actors-currently-visible view))
      (dolist (actor actors)
        (draw-battle-cry view actor)))))

(defun draw-actor-image (view actor left top scale)
  "Draw the image of ACTOR and its rider with its upper left corner at LEFT, TOP."
  (let ((texture (texture-of actor))
        ;; bluish, if it is slowed down
        (tint (if (> (slowness actor) 1)
                  (raylib:make-rgba 150 200 255 255)
                  :white)))
    (multiple-value-bind (motion passed mirrored-p)
        (if (fights-visibly-p view actor)
            (shown-fight-motion view actor)
            (shown-motion view actor (raylib:get-time)))
      (if motion
          (loop for part in (glimpse-parts motion passed)
                for (kind . properties) = (if mirrored-p (mirrored-part part) part)
                do
                   (apply #'draw-part kind texture left top scale tint properties))
          (raylib:draw-texture-ex texture (vec left top) 0.0 (float scale 1.0) tint)))
    (draw-rider actor left top scale)))

(defparameter +spot-opacity+ 200
  "How visible the spot below a selected actor is, from 0 to 255.")

(defun spot-color (actor)
  "Return the color of the spot below ACTOR, if it is selected: the one of its owner."
  (append (color (owner actor)) (list +spot-opacity+)))

(defun draw-actor (view actor selected-p)
  "Draw ACTOR in its pose and return x and y of its upper left corner as values."
  (multiple-value-bind (center-x center-y height) (actor-center view actor)
    (let* ((half (* (third (gethash actor (poses view))) +actor-size+ 0.5))
           (scale (/ half (* +actor-size+ 0.5)))
           (feet-x (round center-x))
           ;; the feet, if it stood on the ground
           (feet-y (round (+ center-y height (* 0.85 half))))
           (left (- center-x half))
           (top (- center-y half)))
      (upright (view center-x center-y)
        (when selected-p
          (raylib:draw-ellipse feet-x feet-y (* 0.9 half) (* 0.35 half)
                               (part-color (spot-color actor))))
        (when (plusp height)
          (raylib:draw-ellipse feet-x feet-y (* 0.4 half) (* 0.12 half)
                               (raylib:make-rgba 0 0 0 90)))
        (draw-actor-image view actor left top scale)
        (draw-group-numbers view actor left (- feet-y (* 0.5 half)) half)
        (draw-life actor (+ left (* 0.5 half)) (- top (* 0.1 half)) half))
      (values left top))))

(defun draw-actor-stack (view actors center-dx center-dy scale)
  "Draw ACTORS of the same kind and location as stack of shifted images.
If there is more than one, their number is shown on the topmost image."
  (let* ((count (length actors))
         (middle (/ (stack-shift count) 2)))
    (loop for (actor . more) on actors
          for i from 0
          for shift = (* scale (- (* +actor-stack-step+
                                     (min i (1- +actor-stack-max+)))
                                  middle))
          do
             (update-pose view actor (+ center-dx shift) (+ center-dy shift) scale)
             (cond
               ((null more)
                (multiple-value-bind (x y)
                    (draw-actor view actor
                                ;; the topmost stands for all not drawn ones
                                (intersection
                                 (nthcdr (1- (min count +actor-stack-max+))
                                         actors)
                                 (selected-actors view)))
                  (when (> count 1)
                    (multiple-value-bind (center-x center-y) (actor-center view actor)
                      (upright (view center-x center-y)
                        (draw-actor-count count x y scale))))))
               ((< i (1- +actor-stack-max+))
                (draw-actor view actor
                            (member actor (selected-actors view))))))))

(defun draw-actors-at-location (view actors)
  "Draw ACTORS, which are all at the same location.
Different kinds are spread in a grid over a tile, the same kinds of the same
player are stacked, the ones with riders separately."
  (let* ((stacks (group-by (lambda (actor)
                             (list (kind actor) (owner actor) (and (rider actor) t)))
                           actors))
         (number (length stacks))
         (columns (ceiling (sqrt number)))
         (rows (ceiling number columns))
         (cell-width (/ +tile-width+ columns))
         (cell-height (/ +tile-height+ rows))
         (largest (+ +actor-size+
                     (loop for stack in stacks
                           maximize (stack-shift (length stack)))))
         (scale (float (min 1 (/ (min cell-width cell-height) largest)) 1.0)))
    (loop for stack in stacks
          for i from 0
          for (row column) = (multiple-value-list (floor i columns))
          ;; the last row may be shorter, so center it
          for in-row = (min columns (- number (* row columns)))
          do
             (draw-actor-stack view stack
                               (* (+ column 1/2 (/ in-row -2)) cell-width)
                               (* (+ row 1/2 (/ rows -2)) cell-height)
                               scale))))

(defun draw-actors (view)
  "Draw all visible actors."
  (loop for actors in (from-back-to-front view (actors-currently-visible view)
                                          (lambda (actors)
                                            (multiple-value-list (actor-place view (first actors)))))
        do
           ;; the latest actor comes first, so draw it last
           (loop for group in (group-by #'location (reverse actors))
                 do
                    (draw-actors-at-location view group))))

;;; The line from a moving actor to its target

(defun dashes (length shown pattern)
  "Return a list of the starts and ends of the dashes of a line.
PATTERN (see +PATH-PATTERN+) is adjusted, so that it fits into LENGTH without a
rest. Only the dashes on the first part of the line, SHOWN long, are returned."
  (let ((period (reduce #'+ pattern)))
    (if (zerop period)
        (list (list 0 shown))
        (let ((factor (/ length period (max 1 (round length period)))))
          (loop for index from 0
                for part = (* factor (nth (mod index (length pattern)) pattern))
                for start = 0 then end
                for end = (+ start part)
                ;; the last dot would be the first one of the next line
                while (< start (- shown 0.001))
                when (evenp index)
                  collect (list start (min end shown)))))))

(defun path-points (view actor)
  "Return the positions, ACTOR passes on its way, in tiles, the current one first."
  (cons (values (drawn-location view actor)) (way actor)))

(defun draw-path-part (view from to factor color)
  "Draw the line from the center of the tile FROM to the position TO beside it.
It is FACTOR times as wide as +PATH-WIDTH+.
It starts at the tile and not at the actor, so the dashes don't move with it."
  (let* ((zoom (raylib:camera2d-zoom (camera view)))
         (size (* +tile-width+ zoom))
         (shown (* size (distance from to)))
         ;; to the center of the next tile
         (length (if (some (lambda (a b) (< (abs (- a b)) 0.001)) from to)
                     size
                     (* size (sqrt 2.0))))
         (width (/ (* factor +path-width+) zoom 1.0)))
    (when (plusp shown)
      (flet ((place (position)
               (apply #'vec
                      (mapcar (lambda (a b)
                                (* +tile-width+
                                   (+ a 0.5 (* (/ position shown) (- b a)))))
                              from to))))
        (loop for (start end) in (dashes length (min shown length) +path-pattern+)
              for from = (place start)
              for to = (place end)
              do
                 (raylib:draw-line-ex from to width color)
                 (raylib:draw-circle-v from (/ width 2) color)
                 (raylib:draw-circle-v to (/ width 2) color))))))

(defun draw-path-target (view coords color)
  "Mark the tile at COORDS as target of an actor."
  (let ((center (apply #'vec (mapcar (lambda (x) (* +tile-width+ (+ x 0.5)))
                                     coords)))
        (width (/ +path-width+ (raylib:camera2d-zoom (camera view)))))
    (loop for radius in '(2.4 2.0 1.2 0.7)
          for ink in (list :white color :white color)
          do
             (raylib:draw-circle-v center (* radius width) ink))))

(defun path-parts (view tiles)
  "Return a list of the parts of the ways of all own moving actors on TILES, but for the ones, who
trade, see ROUTE-PARTS. Each is a list of its end and its start. Actors on the same way share them."
  (let ((visible (make-hash-table :test 'equal))
        (known (make-hash-table :test 'equal))
        (parts nil))
    (dolist (tile tiles)
      (setf (gethash (coords tile) visible) t))
    (loop for actor in (moving-actors (world view))
          when (and (way actor) (own-p view actor) (not (trade-route actor)))
            do
               (loop for (from to) on (path-points view actor)
                     while to
                     for part = (list to from)
                     when (and (gethash to visible) (not (gethash part known)))
                       do
                          (setf (gethash part known) t)
                          (push part parts)))
    parts))

(defun path-targets (view)
  "Return the coords of the targets of all own moving actors."
  (remove-duplicates (loop for actor in (moving-actors (world view))
                           when (and (way actor) (own-p view actor) (not (trade-route actor)))
                             collect (first (last (way actor))))
                     :test #'equal))

;;; The routes of the own caravans: smaller dots in another tint

(defparameter +route-tint+ '((215 140 0) 0.85)
  "The dots of trading routes: a color, red, green and blue, and how much of it is mixed with the one
of the other ways, from 0 to 1.")
(defparameter +route-width+ 0.8
  "How many times as wide as the ones of other ways the dots of trading routes are.")

(defun route-way (view partner outpost &optional (kind :caravan))
  "Return the coords on the way of an actor of KIND from OUTPOST to PARTNER, including both. They are
only searched once."
  (let ((key (list partner outpost kind)))
    (or (gethash key (routes view))
        (setf (gethash key (routes view))
              (cons outpost
                    (find-way (world view)
                              (make-instance 'actor :kind kind :coords outpost
                                                    :owner (player view))
                              partner))))))

(defun trade-routes (view)
  "Return the routes of all own caravans, each a list of the coords of the partner and the outpost."
  (remove-duplicates (loop for actor in (all-actors (world view))
                           for route = (when (own-p view actor)
                                         (trade-route actor))
                           when route
                             collect route)
                     :test #'equal))

(defun route-parts (view tiles)
  "Return a list of the parts of all TRADE-ROUTES on TILES, like PATH-PARTS."
  (let ((visible (make-hash-table :test 'equal)))
    (dolist (tile tiles)
      (setf (gethash (coords tile) visible) t))
    (remove-duplicates (loop for route in (trade-routes view)
                             append (loop for (from to) on (apply #'route-way view route)
                                          when (and to (gethash to visible))
                                            collect (list to from)))
                       :test #'equal)))

(defun mixed-color (color other part)
  "Return COLOR, a list of numbers, with PART (0 to 1) of OTHER mixed into it."
  (mapcar (lambda (a b) (round (+ (* (- 1 part) a) (* part b)))) color other))

(defun draw-routes (view)
  "Draw the routes of all own caravans."
  (let ((parts (route-parts view (tiles-currently-visible view 1)))
        (color (part-color (mixed-color (or +path-color+ (color (player view)))
                                        (first +route-tint+) (second +route-tint+)))))
    (loop for (factor ink) in (list (list 1.8 :white) (list 1 color))
          do
             (loop for (from to) in parts
                   do
                      (draw-path-part view from to (* factor +route-width+) ink)))))

(defparameter +trained-tint+ '((255 255 255) 0.45)
  "Like +ROUTE-TINT+, but for the way of new units from the selected building.")

(defun trained-way (view)
  "Return the coords on the way, that new units of the selected building are going to take, or nil. They
don't move all in the same way, so it is the one of who is trained now or is offered first."
  (let ((building (training-building view)))
    (when (and building (target-coords building))
      (route-way view (target-coords building) (coords building)
                 (or (first (queue building)) (first (trainable-kinds building)))))))

(defun draw-trained-way (view)
  "Draw the way for new units of the selected building and its target."
  (let ((way (trained-way view))
        (color (part-color (mixed-color (or +path-color+ (color (player view)))
                                        (first +trained-tint+) (second +trained-tint+)))))
    (when way
      (loop for (factor ink) in (list (list 1.8 :white) (list 1 color))
            do
               (loop for (from to) on way
                     while to
                     do
                        (draw-path-part view to from (* factor +route-width+) ink)))
      (draw-path-target view (target-coords (training-building view)) color))))

(defun draw-paths (view)
  "Draw the ways of all own moving actors, and the one for new units of the selected building."
  (when +path-width+
    (draw-routes view)
    (draw-trained-way view)
    (let ((parts (path-parts view (tiles-currently-visible view 1)))
          (color (if +path-color+
                     (apply #'raylib:make-rgba (append +path-color+ '(255)))
                     (player-color (player view)))))
      ;; with a white border it is visible on every ground
      (loop for (from to) in parts
            do
               (draw-path-part view from to 1.6 :white))
      (loop for (from to) in parts
            do
               (draw-path-part view from to 1 color))
      (dolist (target (path-targets view))
        (draw-path-target view target color)))))

;;; Symbols at the tiles, where actors are working or trained

(defparameter +symbol-style+ :tools
  "How the symbols of the tasks look. One of +SYMBOL-SHEETS+, :TOOLS: tools like in an old
woodcut, :HANDS: the same in armoured hands, :FOLK: dwarfs, knights, and wizards at work, or
:LINES: the simple ones of +TASK-SYMBOLS+.")
(defparameter +symbol-pictures+
  '((:build) (:train) (:stone) (:gold) (:fight) (:gather) (:harvest) (:search) (:repair) (:clear)
    (:anchor) (:board) (:mount :pick-up) (:exhausted) (:trade))
  "The rows in the sheets of the symbols in their order, each with the names of the symbols, it is
used for.")
(defparameter +symbol-frames+ '(:number 12 :seconds 1.1)
  "The NUMBER of pictures in a row of the sheets, and how many SECONDS they take together.")
(defparameter +harvest-pictures+ '(:wood :gather :stone :stone :gold :stone)
  "Resource a building is made for -> the picture for :HARVEST there, instead of the sickle. A
mine looks the same with stone and gold, as others mustn't know, what is found.")

(defparameter +task-symbols+
  '((:search
     (0.2 (-0.15 -0.6) (0.17 -0.47) (0.3 -0.15) (0.17 0.17) (-0.15 0.3)
      (-0.47 0.17) (-0.6 -0.15) (-0.47 -0.47) (-0.15 -0.6))
     (0.28 (0.2 0.2) (0.6 0.6)))
    (:build
     (0.2 (0.0 0.7) (0.0 -0.3))
     (0.42 (-0.45 -0.35) (0.45 -0.35)))
    (:repair
     (0.24 (-0.5 0.55) (0.15 -0.1))
     (0.2 (0.05 -0.62) (-0.05 -0.2) (0.2 0.05) (0.62 -0.05)))
    (:clear
     (0.18 (0.0 -0.7) (0.0 0.1))
     (0.16 (-0.2 -0.7) (0.2 -0.7))
     (0.3 (-0.2 0.2) (0.2 0.2) (0.2 0.45) (0.0 0.65) (-0.2 0.45) (-0.2 0.2)
      (0.0 0.4)))
    (:anchor
     (0.14 (0.0 -0.35) (0.0 0.62))
     (0.14 (0.0 -0.35) (0.15 -0.5) (0.0 -0.65) (-0.15 -0.5) (0.0 -0.35))
     (0.14 (-0.32 -0.12) (0.32 -0.12))
     (0.15 (-0.58 0.12) (-0.45 0.45) (0.0 0.65) (0.45 0.45) (0.58 0.12)))
    (:board
     (0.16 (-0.6 0.15) (-0.35 0.6) (0.35 0.6) (0.6 0.15) (-0.6 0.15))
     (0.16 (0.0 -0.65) (0.0 -0.1))
     (0.16 (-0.25 -0.35) (0.0 -0.1) (0.25 -0.35)))
    (:harvest
     (0.18 (0.0 0.75) (0.0 -0.7))
     (0.16 (-0.42 -0.65) (-0.42 -0.1) (0.42 -0.1) (0.42 -0.65)))
    (:gather
     (0.18 (-0.45 0.65) (0.2 -0.55))
     (0.3 (0.22 -0.42) (0.5 -0.22))
     (0.16 (0.12 -0.6) (0.62 -0.5) (0.52 0.02) (0.12 -0.24)))
    (:stone
     (0.16 (-0.6 0.45) (-0.55 -0.05) (-0.2 -0.45) (0.25 -0.4) (0.6 0.05)
      (0.55 0.45) (-0.6 0.45))
     (0.1 (-0.2 -0.45) (0.0 0.0) (0.6 0.05))
     (0.1 (0.0 0.0) (-0.05 0.45)))
    (:gold
     (0.17 (-0.15 -0.3) (0.16 -0.17) (0.3 0.15) (0.16 0.46) (-0.15 0.6)
      (-0.46 0.46) (-0.6 0.15) (-0.46 -0.17) (-0.15 -0.3))
     (0.24 (-0.15 0.09) (-0.09 0.15) (-0.15 0.21) (-0.21 0.15) (-0.15 0.09))
     (0.2 (0.18 -0.18) (0.62 -0.62))
     (0.12 (0.16 -0.2) (0.1 -0.5) (-0.12 -0.55))
     (0.12 (0.2 -0.16) (0.5 -0.1) (0.55 0.12)))
    (:mount
     (0.18 (0.0 0.2) (0.0 -0.7))
     (0.18 (-0.32 -0.38) (0.0 -0.7) (0.32 -0.38))
     (0.18 (-0.65 0.2) (-0.4 0.45) (0.0 0.55) (0.4 0.45) (0.65 0.2)))
    ;; it is over at once
    (:pick-up
     (0.18 (0.0 0.2) (0.0 -0.7))
     (0.18 (-0.65 0.2) (-0.4 0.45) (0.0 0.55) (0.4 0.45) (0.65 0.2)))
    (:trade
     (0.17 (-0.6 -0.25) (0.6 -0.25))
     (0.17 (0.3 -0.55) (0.6 -0.25) (0.3 0.05))
     (0.17 (0.6 0.35) (-0.6 0.35))
     (0.17 (-0.3 0.05) (-0.6 0.35) (-0.3 0.65)))
    (:train
     (0.3 (0.0 -0.52) (0.08 -0.44) (0.0 -0.36) (-0.08 -0.44) (0.0 -0.52))
     (0.18 (-0.5 -0.5) (-0.3 -0.12) (0.3 -0.12) (0.5 -0.5))
     (0.26 (0.0 -0.12) (0.0 0.25))
     (0.18 (-0.3 0.72) (0.0 0.2) (0.3 0.72)))
    (:fight
     (0.17 (-0.6 -0.6) (0.45 0.45))
     (0.17 (0.6 -0.6) (-0.45 0.45))
     (0.17 (0.15 0.6) (0.6 0.15))
     (0.17 (-0.15 0.6) (-0.6 0.15)))
    (:exhausted
     (0.17 (0.0 -0.5) (0.35 -0.35) (0.5 0.0) (0.35 0.35) (0.0 0.5)
      (-0.35 0.35) (-0.5 0.0) (-0.35 -0.35) (0.0 -0.5))
     (0.17 (-0.6 0.6) (0.6 -0.6))))
  "Kind of task -> the lines of its symbol in the style :LINES: magnifier, hammer, wrench, shovel,
anchor, an arrow into a boat, pitchfork and axe, an arrow up from a back, arrows to and fro, and
:TRAIN for buildings: somebody doing exercises, :FIGHT: crossed swords, and
:EXHAUSTED for buildings with nothing left to harvest: the sign for empty.
There may be symbols for resources as well, :STONE: a rock, and :GOLD: the sign of
the alchemists. They are shown instead of the pitchfork or the axe, while harvesting or gathering them.
A line is a list of its thickness and its points. The symbol reaches from -1 to 1
in both directions.")
(defparameter +symbol-grounds+ '((:gold 255 203 0) (:stone 200 200 200))
  "Name of a symbol -> its background color (red, green, blue), white if missing.")
(defparameter +still-symbols+ '(:exhausted)
  "The symbols, that don't move, as nobody is working.")
(defparameter +symbol-radius+ 38
  "Size of the symbols on the map.")
(defparameter +symbol-pixels+ 19
  "The symbols don't get smaller than this at the screen.")

(defun symbol-row (name &optional building)
  "Return the number of the row with the pictures for the symbol NAME at BUILDING, or nil."
  (let ((picture (or (when (and building (eq name :harvest))
                       (getf +harvest-pictures+
                             (first (kind-property +overlays+ (kind building) :harvests))))
                     name)))
    (position-if (lambda (names) (member picture names)) +symbol-pictures+)))

(defun symbol-frame (name time)
  "Return the number of the picture of the symbol NAME at TIME. The still ones only have one."
  (destructuring-bind (&key number seconds) +symbol-frames+
    (if (member name +still-symbols+)
        0
        (mod (floor (* number time) seconds) number))))

(defun draw-task-symbol (name x y radius color &optional building)
  "Draw the symbol of the task NAME at BUILDING with its center at X, Y in a ring of COLOR.
It is a moving picture, or, if +SYMBOL-STYLE+ has none, it is drawn with lines."
  (let ((texture (symbol-texture +symbol-style+))
        (row (symbol-row name building)))
    (cond
      ((and texture row)
       (raylib:draw-circle-v (vec x y) (float radius 1.0) color)
       (raylib:draw-texture-pro
        texture
        (raylib:make-rectangle :x (* +symbol-width+ (symbol-frame name (raylib:get-time)))
                               :y (* +symbol-width+ row)
                               :width +symbol-width+ :height +symbol-width+)
        (raylib:make-rectangle :x (- x radius) :y (- y radius)
                               :width (* 2 radius) :height (* 2 radius))
        (vec 0 0) 0.0 :white))
      (t (draw-symbol-lines name x y radius color)))))

(defun draw-symbol-lines (name x y radius color)
  "Draw the lines of the symbol NAME with its center at X, Y in a ring of COLOR.
It swings, as somebody is working, unless it is one of +STILL-SYMBOLS+."
  (raylib:draw-circle-v (vec x y) (float radius 1.0) color)
  (raylib:draw-circle-v (vec x y) (* radius 0.86)
                        (let ((ground (rest (assoc name +symbol-grounds+))))
                          (if ground
                              (apply #'raylib:make-rgba (append ground '(255)))
                              :white)))
  (let* ((angle (if (member name +still-symbols+)
                    0
                    (* 0.35 (sin (* 6 (raylib:get-time))))))
         (size radius))
    (flet ((place (point)
             (destructuring-bind (px py) point
               (vec (+ x (* size (- (* px (cos angle)) (* py (sin angle)))))
                    (+ y (* size (+ (* px (sin angle)) (* py (cos angle)))))))))
      (loop for (thickness . points) in (rest (assoc name +task-symbols+))
            for thick = (float (* size thickness) 1.0)
            do
               (loop for (from to) on (mapcar #'place points)
                     while to
                     do
                        (raylib:draw-line-ex from to thick :black)
                        ;; close the gap between two lines
                        (when (> (length points) 2)
                          (raylib:draw-circle-v to (/ thick 2) :black)))))))

(defun task-symbol (view actor)
  "Return the name of the symbol for the task of ACTOR.
What others harvest isn't shown, as it would tell, if they have found gold."
  (let* ((name (first (task actor)))
         (product (when (own-p view actor)
                    (actor-product (world view) actor))))
    (cond
      ((assoc product +task-symbols+) product)
      ;; nobody needs an axe for that
      ((and (eq name :gather) (eq product :grain)) :harvest)
      (t name))))

(defun tile-symbols (view tile)
  "Return a list of the symbols to show at TILE: the name, the player and how many
actors belong to it. There is one for each task and player and one, if its building
is training or exhausted."
  (let ((building (shown-building view tile))
        (symbols nil))
    (loop for actor in (shown-actors view tile)
          for name = (case (status actor)
                       (:working (task-symbol view actor))
                       (:fighting :fight)
                       (t (when (anchored-p actor) :anchor)))
          for symbol = (find-if (lambda (symbol)
                                  (and (eq (first symbol) name)
                                       (eq (second symbol) (owner actor))))
                                symbols)
          do
             (cond
               (symbol (incf (third symbol)))
               (name (push (list name (owner actor) 1) symbols))))
    (append (when (and building
                       (seen-exhausted-p (world view) building (player view)))
              (list (list :exhausted (owner building) 1)))
            (when (and building (queue building)
                       (not (training-waits-p (world view) building))
                       (visible-p (player view) (coords tile)))
              (list (list :train (owner building) 1)))
            ;; always in the same order, whoever has come first
            (sort symbols #'<
                  :key (lambda (symbol)
                         (+ (* 100 (id (second symbol)))
                            (position (first symbol) +task-symbols+
                                      :key #'first)))))))

(defparameter +missing-pixels+ 15
  "The text at buildings, that wait for resources, is at least so many pixels of the window high.")

(defun draw-missing-resources (view)
  "Draw a small box beside each own building, that waits for resources, telling, which ones."
  (dolist (tile (tiles-currently-visible view))
    (let ((texts (missing-texts (shown-missing view (shown-building view tile)))))
      (when texts
        (let* ((size (round (max 26 (/ +missing-pixels+ (raylib:camera2d-zoom (camera view))))))
               (gap (round size 3))
               (width (+ (* 2 gap) (loop for text in texts
                                         maximize (raylib:measure-text text size))))
               (height (+ gap (* (length texts) (+ size gap))))
               (x (+ (* (first (coords tile)) +tile-width+) 232))
               (y (- (+ (* (second (coords tile)) +tile-height+) 244) height)))
          (upright-at-tile (view tile)
            (raylib:draw-rectangle x y width height :white)
            (raylib:draw-rectangle-lines-ex
             (raylib:make-rectangle :x x :y y :width width :height height)
             3.0 (part-color +missing-color+))
            (loop for text in texts
                  for text-y from (+ y gap) by (+ size gap)
                  do
                     (raylib:draw-text text (+ x gap) text-y size
                                       (part-color +missing-color+)))))))))

(defparameter +symbol-distance+ 1.3
  "Distance of several symbols at a tile, as a factor of their radius. If it is less
than 2, they cover each other partly.")

(defun draw-symbol-count (count x y radius)
  "Draw COUNT at the lower right edge of the symbol with its center at X, Y.
The left side is needed to see, what is hit there."
  (let* ((text (format nil "~D" count))
         (font-size (round radius))
         (badge (* radius 0.6))
         (badge-x (+ x (* 0.5 radius)))
         (badge-y (+ y (* 0.75 radius))))
    (raylib:draw-circle-v (vec badge-x badge-y) (float badge 1.0) :black)
    (raylib:draw-circle-v (vec badge-x badge-y) (* badge 0.86) :white)
    (raylib:draw-text text
                      (round (- badge-x
                                (/ (raylib:measure-text text font-size) 2)))
                      (round (- badge-y (/ font-size 2)))
                      font-size :black)))

(defun draw-tasks (view)
  "Draw symbols in the upper right corner of the tiles, where somebody is working
or trained or where a building is exhausted. If there are several, each covers a
part of the next one."
  (let ((radius (min (/ +tile-width+ 4)
                     (max +symbol-radius+
                          (/ +symbol-pixels+
                             (raylib:camera2d-zoom (camera view)))))))
    (loop for tile in (tiles-currently-visible view)
          for (x y) = (coords tile)
          for symbols = (tile-symbols view tile)
          do
             ;; the first one is drawn last, so it is in front
             (when symbols
               (upright-at-tile (view tile)
                 (loop for (name player count) in (reverse symbols)
                       for i downfrom (1- (length symbols))
                       for center-x = (- (* (1+ x) +tile-width+) 6
                                         (* radius (1+ (* +symbol-distance+ i))))
                       for center-y = (+ (* y +tile-height+) 6 radius)
                       do
                          (draw-task-symbol name center-x center-y radius
                                            (player-color player)
                                            (shown-building view tile))
                          (when (> count 1)
                            (draw-symbol-count count center-x center-y radius))))))))

;;; The frame to select the target of an action

(defun draw-frame (view area possible-p)
  "Draw a frame around the tiles of AREA, green, if it is POSSIBLE-P, or red."
  (destructuring-bind ((x1 y1) (x2 y2)) area
    (let* ((x (* (min x1 x2) +tile-width+))
           (y (* (min y1 y2) +tile-height+))
           (width (* (1+ (abs (- x1 x2))) +tile-width+))
           (height (* (1+ (abs (- y1 y2))) +tile-height+))
           (rgb (if possible-p '(20 160 70) '(200 40 40)))
           (color (apply #'raylib:make-rgba (append rgb '(255))))
           ;; at the screen it is always as thick
           (thick (/ 5.0 (raylib:camera2d-zoom (camera view))))
           (length (* +tile-width+ 0.28)))
      (raylib:draw-rectangle x y width height
                             (apply #'raylib:make-rgba (append rgb '(45))))
      ;; only the corners
      (loop for (corner-x corner-y dx dy) in `((,x ,y 1 1)
                                               (,(+ x width) ,y -1 1)
                                               (,x ,(+ y height) 1 -1)
                                               (,(+ x width) ,(+ y height) -1 -1))
            for corner = (vec corner-x corner-y)
            do
               (raylib:draw-line-ex corner
                                    (vec (+ corner-x (* dx length)) corner-y)
                                    thick color)
               (raylib:draw-line-ex corner
                                    (vec corner-x (+ corner-y (* dy length)))
                                    thick color)
               (raylib:draw-circle-v corner (/ thick 2) color)))))

(defun draw-target-frame (view action tile)
  "Draw a frame around TILE or the area to select, where ACTION would be done.
A building to build is already shown palely."
  (let ((possible-p (not (nth-value 1 (target-texts view action tile)))))
    (when (and (eq (first action) :build) possible-p (null (overlay tile)))
      (upright-at-tile (view tile)
        (raylib:draw-texture (overlay-texture (second action) (player view))
                             (* (first (coords tile)) +tile-width+)
                             (* (second (coords tile)) +tile-height+)
                             (raylib:make-rgba 255 255 255 150))))
    (draw-frame view (target-area view tile) possible-p)))

(defun target-texts (view action tile)
  "Return the text for doing ACTION, if the mouse is over TILE, and the problem."
  (if (and (equal action '(:search)) (area-start view)
           (not (eq (area-start view) tile)))
      (area-text view (target-area view tile))
      (values (action-text view action tile)
              (action-problem view action tile))))

(defun draw-target-label (view action tile)
  "Draw below TILE, what a click would do or why it isn't possible."
  (multiple-value-bind (text problem) (target-texts view action tile)
    (draw-label view tile text problem
                (or problem
                    (if (and (equal action '(:search)) (null (area-start view)))
                        "Drag: select an area"
                        "Right click: cancel")))))

(defun draw-label (view tile text problem hint)
  "Draw a box with TEXT and HINT below TILE. If there is a PROBLEM, HINT is red."
  (let* (
         (width (+ (max (raylib:measure-text text +menu-font-size+)
                        (raylib:measure-text hint +menu-font-size+))
                   (* 2 +menu-padding+)))
         (height (+ (* 2 (menu-line-height)) (* 2 +menu-padding+)))
         (corner (tile-corner view tile 0 1))
         (x (min (floor (first corner)) (- (raylib:get-screen-width) width)))
         (y (min (+ (floor (second corner)) 8)
                 (- (raylib:get-screen-height) height))))
    (draw-box x y width height)
    (raylib:draw-text text (+ x +menu-padding+) (+ y +menu-padding+)
                      +menu-font-size+ (if problem :gray :black))
    (raylib:draw-text hint (+ x +menu-padding+)
                      (+ y +menu-padding+ (menu-line-height))
                      +menu-font-size+ (if problem :maroon :gray))))

;;; Attacks

(defun shot-seconds (view shot)
  "Return the time, until SHOT hits, negative afterwards, as it has to be shown in between two steps of
the world."
  (- (seconds-left shot) (pending-seconds (world view))))

(defun shot-position (shot &optional (seconds-left (seconds-left shot)))
  "Return the position of SHOT in tiles, if it hits in SECONDS-LEFT."
  (let ((part (if (plusp (seconds shot))
                  (- 1 (/ (max 0 seconds-left) (seconds shot)))
                  1)))
    (mapcar (lambda (from to) (+ from (* part (- to from))))
            (from shot) (to shot))))

(defun map-position (location)
  "Return the center of LOCATION, a position in tiles, on the map."
  (apply #'vec (mapcar (lambda (x) (* +tile-width+ (+ x 0.5))) location)))

(defun draw-bolt (from to width color)
  "Draw a flash between two positions on the map. It looks different each time."
  (let* ((parts 7)
         (direction (v- to from))
         (points (loop for i from 0 to parts
                       for wobble = (if (< 0 i parts) (- (random 60.0) 30) 0)
                       for point = (v+ from (v* direction (/ i parts 1.0)))
                       collect (vec (+ (vx point) wobble) (- (vy point) wobble)))))
    (loop for (thick ink) in (list (list (* 2.0 width) :black) (list width color))
          do
             (loop for (a b) on points
                   while b
                   do
                      (raylib:draw-line-ex a b (float thick 1.0) ink)))))

(defun draw-tail (position way color size)
  "Draw the tail of something, that flies to POSITION on the map on the way WAY (a vector)."
  (loop with direction = (vunit way)
        for i downfrom 5 to 1
        for place = (v- position (v* direction (* i 0.75 size)))
        for wobble = (* 0.25 size (sin (+ (* 25 (raylib:get-time)) i)))
        do
           (raylib:draw-circle-v (vec (+ (vx place) (* wobble (- (vy direction))))
                                      (+ (vy place) (* wobble (vx direction))))
                                 (float (* size (- 1.1 (* 0.16 i))) 1.0)
                                 (part-color (append color (list (- 200 (* 30 i))))))))

(defun draw-flying (shot seconds-left)
  "Draw SHOT, that hits in SECONDS-LEFT."
  (let ((look (rest (assoc (attack shot) +attack-looks+))))
    (when look
      (destructuring-bind (&key shape color size) look
        (let ((position (map-position (shot-position shot seconds-left)))
              (way (v- (map-position (to shot)) (map-position (from shot))))
              (ink (part-color color)))
          (flet ((ball (radius color)
                   (raylib:draw-circle-v position (float radius 1.0) color)))
            (ecase shape
              (:arrow
               (let ((tail (v- position (v* (vunit way) size))))
                 (raylib:draw-line-ex tail position 12.0 :white)
                 (raylib:draw-line-ex tail position 6.0 ink)
                 (raylib:draw-circle-v position 9.0 ink)))
              (:ball
               (ball (* 1.3 size) (part-color (append color '(110))))
               (ball size ink))
              (:flame
               (draw-tail position way color size)
               (ball size ink)
               (ball (* 0.7 size) (raylib:make-rgba 255 190 40 255))
               (ball (* 0.35 size) (raylib:make-rgba 255 250 200 255)))
              (:snow
               (draw-tail position way '(205 235 255) size)
               (ball size ink)
               (loop for (nil . properties) in (snowflake 0 0 (* 1.1 size) 1)
                     do
                        (apply #'draw-part :line nil (vx position) (vy position) 1 :white
                               properties)))
              ((:bolt :glow)))))))))

(defun draw-parts-at (view position parts)
  "Draw PARTS upright around POSITION, a vector on the map."
  (let ((x (vx position))
        (y (vy position)))
    (upright (view x y)
      (loop for (kind . properties) in parts
            do
               (apply #'draw-part kind nil x y 1 :white properties)))))

(defun draw-impact (view shot passed)
  "Draw the effect of SHOT, if PASSED (from 0 to 1) of it is over."
  (draw-parts-at view (map-position (to shot))
                 (impact-parts (impact (attack shot)) passed
                               (* +tile-width+ (attack-property (attack shot) :radius 0)))))

(defun shot-word (shot)
  "Return the word, that appears, where SHOT hits, or nil."
  (impact-word (attack shot)
               (if (typep (attacker shot) 'actor)
                   (id (attacker shot))
                   (building-number (attacker shot)))
               (shot-number shot)))

(defun draw-word (view position word color size)
  "Draw WORD in COLOR in a bubble with spikes above POSITION on the map, SIZE times as large as usual."
  (let* ((font-size (round (* size (max 34 (/ +word-pixels+ (raylib:camera2d-zoom (camera view)))))))
         (width (raylib:measure-text word (max 1 font-size)))
         (x (vx position))
         (y (- (vy position) 90 font-size)))
    (when (> font-size 4)
      (upright (view (vx position) (vy position))
        (loop for (border ink) in '((6 (0 0 0)) (0 (255 250 205)))
              for points = (loop for (dx dy) in (burst-points (+ (* 0.62 width) border)
                                                              (+ (* 0.95 font-size) border))
                                 collect (vec (+ x dx) (+ y dy)))
              do
                 (loop for (a b) on (append points (list (first points)))
                       while b
                       do
                          ;; the corners have to be counter-clockwise
                          (raylib:draw-triangle (vec x y) b a (part-color ink))))
        (raylib:draw-text word (round (- x (/ width 2))) (round (- y (/ font-size 2)))
                          font-size (part-color color))))))

(defun draw-words (view)
  "Draw the words of all attacks, that have hit just now, at most one at each tile."
  (let ((places nil))
    ;; the oldest first, so it stays there
    (dolist (shot (reverse (shots (world view))))
      (let ((passed (shot-passed view shot))
            (place (mapcar #'round (to shot))))
        (when (and passed
                   (not (member place places :test #'equal))
                   (visible-p (player view) place))
          (let ((word (shot-word shot)))
            (when word
              (push place places)
              (draw-word view (map-position (to shot)) word
                         (rest (assoc (impact (attack shot)) +effect-colors+))
                         (word-size passed)))))))))

(defun shot-passed (view shot)
  "Return, how much of the effect of SHOT has passed, from 0 to 1, or nil, if there is none."
  (let ((seconds (- (shot-seconds view shot))))
    (multiple-value-bind (effect duration) (impact (attack shot))
      (when (and effect (<= 0 seconds duration)
                 ;; the world has to know it, too
                 (<= (seconds-left shot) 0))
        (/ seconds duration)))))

(defun draw-shot (view shot)
  "Draw SHOT, while it is flying, and its effect after it has hit."
  (let ((left (shot-seconds view shot))
        (passed (shot-passed view shot)))
    (cond
      ((plusp (seconds-left shot))
       (draw-flying shot left)
       ;; where the cannon is
       (let ((fired (- (seconds shot) left)))
         (when (and (eq (attack shot) :cannon) (< 0 fired 0.7))
           (draw-parts-at view (map-position (from shot)) (muzzle-parts (/ fired 0.7))))))
      (passed
       (let ((look (rest (assoc (attack shot) +attack-looks+))))
         (when (and (eq (getf look :shape) :bolt) (< (- left) 0.5))
           (draw-bolt (map-position (from shot)) (map-position (to shot)) (getf look :size)
                      (part-color (faded (getf look :color) (- 1 (/ (- left) 0.5)))))))
       (when (>= (raylib:camera2d-zoom (camera view)) +effect-zoom+)
         (draw-impact view shot passed))))))

(defun draw-shots (view)
  "Draw all shots, that come from or fly to a place in sight."
  (dolist (shot (shots (world view)))
    (when (some (lambda (location)
                  (visible-p (player view) (mapcar #'round location)))
                (list (from shot) (to shot)))
      (draw-shot view shot))))

(defun result-text (view)
  "Return \"You have lost\" or \"You have won\" or nil, if it isn't decided. Neutral players, who were never
attacked, don't matter."
  (let ((others (remove-if-not (lambda (player) (at-war-p (player view) player))
                               (players (world view)))))
    (cond
      ((defeated-p (world view) (player view)) "You have lost")
      ((and others
            (every (lambda (player) (defeated-p (world view) player)) others))
       "You have won"))))

(defun result-area (view)
  "Return x, y, width and height of the box with the result as values."
  (let ((width (+ (raylib:measure-text (result-text view) 60) 60)))
    (values (floor (- (raylib:get-screen-width) width) 2) 60 width 170)))

(defun new-game-area (view)
  "Return x, y, width and height of the button to start a new game as values."
  (multiple-value-bind (x y width height) (result-area view)
    (values (+ x (floor (- width 180) 2)) (+ y (- height 60)) 180 40)))

(defun mouse-over-result-p (view)
  "Return true, if the result is shown and the mouse-pointer is over it."
  (and (result-text view)
       (multiple-value-call #'mouse-over-area-p (result-area view))))

(defun draw-result (view)
  "Draw, who has won, if it is decided, and the button to start a new game."
  (let ((text (result-text view)))
    (when text
      (multiple-value-bind (x y width height) (result-area view)
        (draw-box x y width height)
        (raylib:draw-text text (+ x 30) (+ y 20) 60 (player-color (player view))))
      (multiple-value-bind (x y width height) (new-game-area view)
        (raylib:draw-rectangle x y width height (raylib:make-rgba 255 190 0 255))
        (raylib:draw-rectangle-lines x y width height :darkgray)
        (raylib:draw-text "New game"
                          (+ x (floor (- width (raylib:measure-text
                                                "New game" +menu-font-size+))
                                      2))
                          (+ y 10) +menu-font-size+ :black)))))

;;; The list of all players below the minimap

(defun relation-text (view player)
  "Return, what PLAYER is for the one in front of the screen."
  (cond
    ((eq player (player view)) "you")
    ((allied-p (player view) player) "ally")
    ((not (at-war-p (player view) player)) "neutral")
    (t "enemy")))

(defun owner-text (view player)
  "Return the name of PLAYER and what it is, f.e. \"Computer 1 (enemy)\"."
  (format nil "~A (~A)" (name player) (relation-text view player)))

(defun player-list-text (view player)
  "Return the text for PLAYER in the list of all players."
  (if (defeated-p (world view) player)
      (format nil "~A (defeated)" (name player))
      (owner-text view player)))

(defun player-list-area (view)
  "Return x, y, width and height of the list of all players as values."
  (multiple-value-bind (x y width height) (minimap-area view)
    (let ((list-width (max +player-list-width+ width)))
      (values (- (+ x width) list-width)
              (+ y height +menu-padding+)
              list-width
              (+ (* (length (players (world view))) (menu-line-height))
                 (* 2 +menu-padding+))))))

(defun mouse-over-player-list-p (view)
  "Return true, if the mouse-pointer is over the list of all players."
  (multiple-value-call #'mouse-over-area-p (player-list-area view)))

(defun draw-player-list (view)
  "Draw the names of all players in their colors and whether they are allied."
  (multiple-value-bind (x y width height) (player-list-area view)
    (draw-box x y width height)
    (loop for player in (players (world view))
          for text-y from (+ y +menu-padding+) by (menu-line-height)
          do
             (raylib:draw-rectangle (+ x +menu-padding+) (+ text-y 3) 14 14
                                    (player-color player))
             (raylib:draw-text (player-list-text view player)
                               (+ x +menu-padding+ 22) text-y +menu-font-size+
                               (if (defeated-p (world view) player)
                                   :gray
                                   :black)))))

;;; The legend: what the symbols at the tiles mean, below the list of the players

(defparameter +legend+
  '((:build "Building") (:repair "Repairing") (:gather "Logging") (:harvest "Harvesting")
    (:stone "Mining") (:gold "Gold") (:search "Searching") (:clear "Clearing up")
    (:train "Training") (:fight "Fighting") (:mount "Mounting") (:board "Boarding")
    (:anchor "Anchored") (:trade "Trading") (:exhausted "Exhausted"))
  "The symbols in the legend, one of +TASK-SYMBOLS+, and what they mean.")
(defparameter +legend-row-height+ 41
  "Height of a symbol in the legend with the gap below it.")
(defparameter +legend-least-rows+ 2
  "If there isn't even space for that many rows, the legend stays folded.")
(defparameter +legend-width+ 200
  "Width of the legend.")
(defparameter +scrollbar-width+ 14
  "Width of its scrollbar.")

(defun legend-header-height ()
  "Return the height of the line to fold the legend."
  (+ (menu-line-height) 8))

(defun legend-rows (top bottom)
  "Return, how many rows of the legend fit between TOP and BOTTOM, or nil, if it has to be folded."
  (let ((rows (min (length +legend+)
                   (floor (- bottom top (legend-header-height) +menu-padding+)
                          +legend-row-height+))))
    (when (>= rows +legend-least-rows+)
      rows)))

(defun legend-area (view)
  "Return x, y, width and height of the legend and the number of its rows as values. The last one is
nil, if it is folded. It is between the list of the players and the compass."
  (multiple-value-bind (x y width height) (player-list-area view)
    (let* ((top (+ y height +menu-padding+))
           (rows (when (legend-open-p view)
                   (legend-rows top (- (second (compass-center)) +compass-radius+ +menu-padding+)))))
      (values (- (+ x width) +legend-width+) top +legend-width+
              (+ (legend-header-height)
                 (if rows
                     (+ +menu-padding+ (* rows +legend-row-height+))
                     0))
              rows))))

(defun mouse-over-legend-p (view)
  "Return true, if the mouse-pointer is over the legend."
  (multiple-value-bind (x y width height) (legend-area view)
    (mouse-over-area-p x y width height)))

(defun mouse-over-legend-header-p (view)
  "Return true, if the mouse-pointer is over the line, that folds the legend."
  (multiple-value-bind (x y width) (legend-area view)
    (mouse-over-area-p x y width (legend-header-height))))

;;; Scrolling: with the wheel, or by dragging the scrollbar

(defun legend-start (view rows)
  "Return the number of the first symbol shown in the legend with ROWS. At its end, it stays full."
  (clamp (legend-first view) 0 (- (length +legend+) rows)))

(defun scroll-legend (view rows number)
  "Scroll the legend with ROWS, so that the symbol with NUMBER is the first one, if possible."
  (setf (legend-first view) (clamp number 0 (- (length +legend+) rows))))

(defun scrollbar-thumb (track-height rows first)
  "Return the place of the part to drag in a scrollbar of TRACK-HEIGHT and its height as values, if ROWS
of the legend are shown from the one with the number FIRST."
  (let ((height (floor (* track-height rows) (length +legend+)))
        (hidden (- (length +legend+) rows)))
    (values (if (plusp hidden)
                (floor (* first (- track-height height)) hidden)
                0)
            height)))

(defun scrollbar-first (track-height rows place)
  "Return the number of the first symbol to show, if the part to drag is moved to PLACE, the reverse of
SCROLLBAR-THUMB."
  (let ((way (- track-height (nth-value 1 (scrollbar-thumb track-height rows 0)))))
    (if (plusp way)
        (clamp (round (* place (- (length +legend+) rows)) way)
               0 (- (length +legend+) rows))
        0)))

(defun legend-scrollbar (view)
  "Return x, y and height of the scrollbar and the number of rows as values, or nil, if there is none."
  (multiple-value-bind (x y width height rows) (legend-area view)
    (declare (ignore height))
    (when (and rows (< rows (length +legend+)))
      (values (- (+ x width) +scrollbar-width+ 6)
              (+ y (legend-header-height))
              (- (* rows +legend-row-height+) 2)
              rows))))

(defun click-legend (view)
  "Fold or unfold the legend, or begin to drag its scrollbar. A click beside the part to drag moves it
there."
  (if (mouse-over-legend-header-p view)
      (setf (legend-open-p view) (not (legend-open-p view)))
      (multiple-value-bind (x y height rows) (legend-scrollbar view)
        (when (and x (mouse-over-area-p (- x 3) y (+ +scrollbar-width+ 6) height))
          (multiple-value-bind (thumb thumb-height)
              (scrollbar-thumb height rows (legend-start view rows))
            (let ((place (- (vy (raylib:get-mouse-position)) y thumb)))
              (setf (legend-grip view) (if (<= 0 place thumb-height)
                                           place
                                           (/ thumb-height 2)))
              (drag-legend view)))))))

(defun drag-legend (view)
  "Scroll the legend, while its scrollbar is dragged."
  (when (legend-grip view)
    (multiple-value-bind (x y height rows) (legend-scrollbar view)
      (if (and x (mouse-button-down-p :mouse-button-left))
          (scroll-legend view rows
                         (scrollbar-first height rows (- (vy (raylib:get-mouse-position))
                                                         y (legend-grip view))))
          (setf (legend-grip view) nil)))))

(defun legend-places (x y width rows first)
  "Return a list of lists for the ROWS of the legend at X, Y from the symbol with the number FIRST: the
symbol, its text, and x, y, width and height of its white box."
  (loop for (name text) in (nthcdr first +legend+)
        repeat rows
        for box-y from (+ y (legend-header-height)) by +legend-row-height+
        collect (list name text (+ x +menu-padding+) box-y
                      (- width +menu-padding+ +scrollbar-width+ 12)
                      (- +legend-row-height+ 2))))

(defun draw-legend (view)
  "Draw the legend of the symbols, or only the line to unfold it."
  (multiple-value-bind (x y width height rows) (legend-area view)
    (draw-menu-background x y width height)
    (raylib:draw-text (if rows "Symbols -" "Symbols +")
                      (+ x +menu-padding+) (+ y 5) +menu-font-size+ :black)
    (when rows
      (loop for (name text box-x box-y box-width box-height)
              in (legend-places x y width rows (legend-start view rows))
            for radius = (/ box-height 2)
            for text-x = (+ box-x box-height 6)
            for size = (fitting-font-size text (- (+ box-x box-width) text-x 4))
            do
               (draw-box box-x box-y box-width box-height)
               (draw-task-symbol name (+ box-x radius) (+ box-y radius) radius
                                 (player-color (player view)))
               (raylib:draw-text text text-x (+ box-y (floor (- box-height size) 2)) size :black))
      (draw-legend-scrollbar view))))

(defun draw-legend-scrollbar (view)
  "Draw the scrollbar of the legend, if there is one."
  (multiple-value-bind (x y height rows) (legend-scrollbar view)
    (when x
      (multiple-value-bind (thumb thumb-height)
          (scrollbar-thumb height rows (legend-start view rows))
        (draw-box x y +scrollbar-width+ height)
        (raylib:draw-rectangle (+ x 3) (+ y thumb 3) (- +scrollbar-width+ 6) (- thumb-height 6)
                               (if (legend-grip view) :black :darkgray))))))

(defun draw-menu-background (x y width height)
  "Draw the transparent gray background of a menu."
  (raylib:draw-rectangle x y width height
                         (raylib:make-rgba 220 220 220 240)))

(defun kind-name (kind)
  "Return the name of KIND to display, f.e. \"Dense wood\" for :dense-wood."
  (let ((name (substitute #\Space #\- (string-downcase kind))))
    (string-upcase name :end 1)))

(defun draw-row (texture size text x y &optional (color :black))
  "Draw TEXTURE, being SIZE wide, as small image and TEXT beside it."
  (raylib:draw-texture-ex texture (vec x y) 0.0
                          (/ +actor-row-height+ size 1.0)
                          :white)
  (raylib:draw-text text
                    (+ x +actor-row-height+ 10)
                    (+ y (floor (- +actor-row-height+ +menu-font-size+) 2))
                    +menu-font-size+ color))

(defparameter +activities+
  '((:search . "searching") (:build . "building") (:harvest . "harvesting") (:gather . "gathering")
    (:repair . "repairing") (:clear . "clearing up")
    (:anchor . "anchoring") (:board . "boarding")
    (:mount . "waiting") (:pick-up . "mounting") (:trade . "trading"))
  "Kind of task -> how to call it, while an actor is doing it.")

(defun harvest-text (world actor)
  "Return, what ACTOR is harvesting or gathering, f.e. \"harvesting stone\"."
  (format nil "~A~@[ ~(~A~)~]"
          (cdr (assoc (first (task actor)) +activities+))
          (actor-product world actor)))

(defun activity-text (world actor)
  "Return, what ACTOR is doing, f.e. \"building 6 s\"."
  (cond
    ((eq (status actor) :fighting) "fighting")
    ((eq (status actor) :waiting) "waiting")
    ((and (way actor) (target actor)) "attacking")
    ((trade-route actor) (cdr (assoc :trade +activities+)))
    ((way actor) "moving")
    ((eq (first (task actor)) :mount) (cdr (assoc :mount +activities+)))
    ((member (first (task actor)) '(:harvest :gather))
     (harvest-text world actor))
    ((task actor)
     (format nil "~A~[~:; ~:*~D s~]"
             (cdr (assoc (first (task actor)) +activities+))
             (ceiling (task-seconds actor))))
    ((anchored-p actor) "anchored")
    (t "idle")))

(defun actor-text (world actor)
  "Return the kind of ACTOR and what it is doing, f.e. \"Farmer (idle)\" or, with a rider,
\"Amazon on dragon (idle)\"."
  (format nil "~A (~A)"
          (if (rider actor)
              (format nil "~A on ~(~A~)" (kind-name (kind (rider actor)))
                      (kind-name (kind actor)))
              (kind-name (kind actor)))
          (activity-text world actor)))

(defun fitting-actor-text (world actor width)
  "Return the text for ACTOR, without its kind, if it is wider than WIDTH.
Its image shows the kind anyway."
  (let ((text (actor-text world actor)))
    (if (<= (raylib:measure-text text +menu-font-size+) width)
        text
        (string-upcase (activity-text world actor) :end 1))))

(defun building-text (world building &optional (player (owner building)))
  "Return the kind of BUILDING and its state, as PLAYER may know it.
F.e. \"Sawmill 65% paused\", \"Sawmill 0% on hold\" or \"Sawmill exhausted\"."
  (format nil "~A~:[ ~D%~@[ ~A~]~;~*~*~:[~; exhausted~]~]"
          (kind-name (kind building))
          (finished-p building)
          (floor (* 100 (building-progress building)))
          (cond
            ((and (eq player (owner building)) (missing-for-building building)) "on hold")
            ((paused-p world building) "paused"))
          (seen-exhausted-p world building player)))

(defun draw-actors-menu (view)
  "Draw the unfolded actors-menu to the right of the menu."
  (multiple-value-bind (x y width height) (actors-menu-area)
    (draw-menu-background x y width height)
    (loop for (kind) in +actors+
          for row-y from (+ y +menu-padding+) by +actor-row-height+
          do
             (draw-row (actor-texture kind (player view)) +actor-size+
                       (kind-name kind) (+ x +menu-padding+) row-y))))

(defun draw-box (x y width height)
  "Draw an empty white box with a border."
  (raylib:draw-rectangle x y width height :white)
  (raylib:draw-rectangle-lines-ex
   (raylib:make-rectangle :x x :y y :width width :height height)
   2.0 :darkgray))

(defun draw-row-selection (x y width)
  "Mark the row at Y in a box at X, being WIDTH wide, as selected."
  (raylib:draw-rectangle (+ x 4) y (- width 8) +actor-row-height+
                         (raylib:make-rgba 255 190 0 200)))

(defun draw-row-info (text x y)
  "Draw TEXT in the row for an actor at X, Y."
  (raylib:draw-text text x
                    (+ y (floor (- +actor-row-height+ +menu-font-size+) 2))
                    +menu-font-size+ :gray))

(defun draw-hidden-number (actors hidden x y)
  "Draw the number of HIDDEN actors in the row below ACTORS, starting at X, Y."
  (when (plusp hidden)
    (draw-row-info (format nil "+~D more" hidden)
                   x (+ y (* (length actors) +actor-row-height+)))))

(defun height-text (tile)
  "Return the height of TILE to display, f.e. \"250 ft above sea\"."
  (let ((feet (height-in-feet tile)))
    (cond
      ((null feet) "Height unknown")
      ((zerop feet) "At sea level")
      (t (format nil "~D ft ~:[below~;above~] sea" (abs feet) (plusp feet))))))

(defun draw-resources (x y width amount)
  "Draw a table of all resources at X, Y.
The function AMOUNT returns the amount of a resource or nil, if it is unknown."
  (loop for resource in +resources+
        for i from 0
        for (row column) = (multiple-value-list (floor i 2))
        for value = (funcall amount resource)
        do
           (raylib:draw-text (format nil "~A ~:[?~;~:*~D~]" (kind-name resource)
                                     (and value (floor value)))
                             (+ x (* column (floor width 2)))
                             (+ y (* row (menu-line-height)))
                             +menu-font-size+
                             (if (eql value 0) :lightgray :darkgray))))

(defun units-text (world player)
  "Return, how many actors PLAYER has, in parentheses, how many of them are still in training, and how
many there may be, f.e. \"Units 9 (2) / 15\"."
  (let ((number (actors-number world player)))
    (format nil "Units ~D~[~:; (~:*~D)~]~@[ / ~D~]"
            number
            (- number (living-actors-number world player))
            (actors-fed world player))))

(defun draw-player-box (view)
  "Draw a box with the name of the player, the resources owned, and how many actors there are
and may be."
  (multiple-value-bind (x y width height) (player-box-area)
    (let ((player (player view))
          (inner-x (+ x +menu-padding+))
          (inner-y (+ y +menu-padding+)))
      (draw-box x y width height)
      (raylib:draw-text (name player) inner-x inner-y +menu-font-size+
                        (player-color player))
      (when (hungry-p player)
        (raylib:draw-text "Hungry!" (+ x (floor width 2)) inner-y
                          +menu-font-size+ :maroon))
      (draw-resources inner-x (+ inner-y (menu-line-height))
                      (- width (* 2 +menu-padding+))
                      (lambda (resource) (resource player resource)))
      (raylib:draw-text (units-text (world view) player)
                          inner-x (+ inner-y (menu-line-height) (resources-height))
                          +menu-font-size+
                          (actors-number-color (world view) player (raylib:get-time))))))

(defparameter +blink-seconds+ 0.5
  "How long the number of actors is shown in each of its colors, if there are too many of them.")

(defun actors-number-color (world player time)
  "Return the color for the number of actors of PLAYER at TIME: it is red, if there isn't any place left,
and blinks, if farms are missing for some of them."
  (cond
    ((enough-farms-p world player) :darkgray)
    ((and (too-many-actors-p world player)
          (oddp (floor time +blink-seconds+)))
     (raylib:make-rgba 255 255 255 0))
    (t :maroon)))

(defun draw-messages (view)
  "Draw the messages at the upper border. In a small window, they are beside the menu instead of
in the middle."
  (loop for text in (message-texts view)
        for (nil nil nil color) in (current-messages view)
        for y from 20 by 36
        do
           (let* ((width (+ (raylib:measure-text text +menu-font-size+) 20))
                  (middle (floor (- (raylib:get-screen-width) width) 2))
                  (x (multiple-value-bind (left top menu-width) (menu-area)
                       (declare (ignore top))
                       (max middle (+ left menu-width 10)))))
             (draw-box x y width 32)
             (raylib:draw-text text (+ x 10) (+ y 6) +menu-font-size+ color))))

(defun draw-actor-groups (actors x y)
  "Draw one small image for each kind and owner of ACTORS and their number."
  (loop for group in (group-by (lambda (actor) (list (kind actor) (owner actor)))
                               actors)
        for count = (length group)
        do
           (raylib:draw-texture-ex (texture-of (first group)) (vec x y) 0.0
                                   (/ +actor-row-height+ +actor-size+ 1.0)
                                   :white)
           (incf x +actor-row-height+)
           (when (> count 1)
             (let ((text (format nil "~D" count)))
               (raylib:draw-text text x (+ y 8) +menu-font-size+ :black)
               (incf x (+ (raylib:measure-text text +menu-font-size+) 6))))))

(defun draw-unexplored-box (view)
  "Draw the box for the pointed tile, if nothing is known about it."
  (multiple-value-bind (x y width) (tile-box-area)
    (let ((inner-x (+ x +menu-padding+))
          (inner-y (+ y +menu-padding+))
          (image-size (tile-box-image-size)))
      (draw-box x y width (tile-box-height))
      (raylib:draw-rectangle inner-x inner-y image-size image-size :black)
      (loop for text in (list "Unexplored"
                              (format nil "At ~{~D, ~D~}"
                                      (coords (pointed-tile view))))
            for text-y from inner-y by (menu-line-height)
            for color in '(:black :darkgray)
            do
               (raylib:draw-text text (+ inner-x image-size +menu-padding+)
                                 text-y +menu-font-size+ color)))))

(defun tile-owners (view tile)
  "Return the players, who have something on TILE, that is known."
  (remove nil
          (remove-duplicates
           (mapcar #'owner
                   (append (when (shown-building view tile)
                             (list (shown-building view tile)))
                           (reverse (shown-actors view tile))))
           :from-end t)))

(defun draw-tile-box (view)
  "Draw a box with the properties of the pointed tile and what is on it."
  (multiple-value-bind (x y width) (tile-box-area)
    (let* ((tile (pointed-tile view))
           (building (shown-building view tile))
           (actors (reverse (shown-actors view tile)))
           (inner-x (+ x +menu-padding+))
           (inner-y (+ y +menu-padding+))
           (image-size (tile-box-image-size))
           (building-y (tile-box-building-y))
           (actors-y (+ building-y +actor-row-height+)))
      (draw-box x y width (tile-box-height))
      ;; the tile
      (raylib:draw-texture-ex (texture-of tile) (vec inner-x inner-y) 0.0
                              (/ image-size +tile-width+ 1.0) :white)
      (raylib:draw-rectangle-lines inner-x inner-y image-size image-size
                                   :darkgray)
      (loop for text in (list (kind-name (kind tile))
                              (height-text tile)
                              (format nil "At ~{~D, ~D~}" (coords tile)))
            for text-y from inner-y by (menu-line-height)
            for color in '(:black :darkgray :darkgray)
            do
               (raylib:draw-text text (+ inner-x image-size +menu-padding+)
                                 text-y +menu-font-size+ color))
      (draw-resources inner-x (tile-box-resources-y)
                      (- width (* 2 +menu-padding+))
                      (lambda (resource)
                        (known-resource (player view) tile resource)))
      (raylib:draw-rectangle inner-x (- building-y +menu-padding+)
                             (- width (* 2 +menu-padding+)) 1 :darkgray)
      (if building
          (draw-row (texture-of building) +tile-width+
                    (building-text (world view) building (player view))
                    inner-x building-y)
          (draw-row-info "No building" inner-x building-y))
      (if actors
          (draw-actor-groups actors inner-x actors-y)
          (draw-row-info "No actors" inner-x actors-y))
      ;; whom they belong to
      (loop with text-x = inner-x
            with owners = (tile-owners view tile)
            for owner in owners
            for text = (if (rest owners) (name owner) (owner-text view owner))
            do
               (raylib:draw-text text text-x (+ actors-y +actor-row-height+)
                                 +menu-font-size+ (player-color owner))
               (incf text-x (+ (raylib:measure-text text +menu-font-size+) 12))))))

(defun cost-text (cost)
  "Return the plist COST to display, f.e. \"Wood 200  Stone 100\"."
  (format nil "~{~A ~D~^  ~}"
          (loop for (resource amount) on cost by #'cddr
                collect (kind-name resource)
                collect amount)))

(defun fitting-font-size (text width)
  "Return the size of the font for TEXT, so that it isn't wider than WIDTH: the usual one of the
menu, if possible."
  (loop for size downfrom +menu-font-size+ to 10
        when (<= (raylib:measure-text text size) width)
          return size
        finally
           (return 10)))

(defun draw-image-button (texture size label info problem x y width &optional (opacity 255))
  "Draw the contents of a button, WIDTH wide: TEXTURE, being SIZE wide, LABEL and below INFO.
If there is a PROBLEM, it is shown as not possible. OPACITY is the one of the image."
  (raylib:draw-texture-ex texture (vec (+ x 6) (+ y 4)) 0.0 (/ 44.0 size)
                          (raylib:make-rgba 255 255 255 opacity))
  (raylib:draw-text label (+ x 58) (+ y 5) +menu-font-size+
                    (if problem :gray :black))
  (raylib:draw-text info (+ x 58) (+ y 28) (fitting-font-size info (- width 64))
                    (if problem :maroon :darkgray)))

(defun active-action-p (view action)
  "Return true, if the target of ACTION is selected now, or if it is the resource,
that is harvested in the selected building, or harvested or gathered by all selected farmers."
  (destructuring-bind (name &optional kind) action
    (cond
      ((eq name :build-menu)
       (eq (first (current-action view)) :build))
      ((eq name :gather-menu)
       (eq (first (current-action view)) :gather))
      ((eq name :produce)
       (getf (products-in-work (world view) (selected-building view)) kind))
      ((equal action (current-action view)))
      ((member name '(:work-on :gather))
       (every (lambda (farmer)
                (and (eq (first (task farmer)) (if (eq name :gather) :gather :harvest))
                     (eq (actor-product (world view) farmer) kind)))
              (able-actors view (if (eq name :gather) :gather :harvest)))))))

(defun product-text (view resource)
  "Return the text to choose RESOURCE in the selected building and as second value,
if there is a problem, f.e. \"Gold: not found yet\"."
  (let ((problem (product-problem (player view)
                                  (building-tile (world view)
                                                 (selected-building view))
                                  resource)))
    (values (if problem
                (format nil "~A: ~A" (kind-name resource)
                        (ecase problem
                          (:unknown "not found yet")
                          (:empty "nothing left")
                          (:impossible "not possible")))
                (format nil "Harvest ~(~A~)" (kind-name resource)))
            problem)))

(defun can-unload-p (view)
  "Return true, if somebody can leave one of the selected ships."
  (some (lambda (ship) (and (anchored-p ship) (passengers ship)))
        (selected-ships view)))

(defun leave-text (view kind)
  "Return the text for the button to let one of KIND go ashore, f.e. \"Elf: 2\"."
  (format nil "~A: ~D" (kind-name kind)
          (loop for ship in (selected-ships view)
                sum (count kind (passengers ship) :key #'kind))))

;;; What attacks are good for

(defparameter +attack-hints+
  '((:sword        . "Quick and strong, for the first line")
    (:axe          . "Slow, but hard, also against buildings")
    (:dagger       . "Only if an enemy comes too close")
    (:pitchfork    . "Only for an emergency")
    (:staff        . "Only if an enemy comes too close")
    (:claws        . "Tears everything apart, that is near")
    (:pickaxe      . "Hard, also against buildings")
    (:beak         . "Only a nuisance")
    (:bow          . "Keep others in front of the archer")
    (:crossbow     . "Hits harder than a bow, but not as far")
    (:cannon       . "Destroys buildings and crowds at the coast")
    (:fire-breath  . "Burns crowds and buildings")
    (:long-bolt    . "From the back of a dragon, against strong ones")
    (:thunder-bolt . "From the back of a colibri, shatters buildings")
    (:fireball     . "Burns crowds and buildings")
    (:lightning    . "Never misses, against a single strong enemy")
    (:frost        . "Hardly hurts, but helps to catch or to escape")
    (:heal         . "For hurt companions, also without an order")
    (:catapult     . "Against crowds")
    (:ballista     . "Against single enemies"))
  "Kind of attack -> what it is good for.")

(defun power-text (attack)
  "Return, what ATTACK does to one target, f.e. \"25 damage\" or \"heals 25\"."
  (if (healing-p attack)
      (format nil "heals ~D" (healing-p attack))
      (format nil "~D damage" (attack-property attack :damage 0))))

(defun reach-text (attack)
  "Return shortly, how ATTACK reaches its target, f.e. \"Distance 2-4, whole area\"."
  (let ((range (attack-property attack :range 0)))
    (format nil "~A~:[~;, whole area~]~:[~;, slows down~]"
            (if (<= range 1)
                "Close combat"
                (format nil "Distance ~D-~D" (max 1 (attack-property attack :closest 0)) range))
            (attack-property attack :radius)
            (attack-property attack :slows))))

(defun attack-texts (attack)
  "Return the lines, that explain ATTACK."
  (let ((range (attack-property attack :range 0))
        (closest (max 1 (attack-property attack :closest 0)))
        (damage (attack-property attack :damage 0))
        (buildings (attack-property attack :buildings 1))
        (seconds (max (attack-property attack :seconds 0) (attack-property attack :recharge 0))))
    (remove nil
            (list (format nil "~A: ~A" (kind-name attack) (cdr (assoc attack +attack-hints+)))
                  (cond
                    ((<= range 1) "Close combat: only against neighbours")
                    ((= closest 1) (format nil "Distance attack: up to ~D tiles away" range))
                    (t (format nil "Distance attack: ~D to ~D tiles away, not closer" closest range)))
                  (if (healing-p attack)
                      (format nil "Gives back ~D life" (healing-p attack))
                      (format nil "Damage: ~D, buildings: ~D" damage (round (* damage buildings))))
                  (when (attack-property attack :radius)
                    "Hits all enemies around the target, too")
                  (when (attack-property attack :slows)
                    (format nil "They move and fight ~D times slower for ~D s"
                            (attack-property attack :slows) (attack-property attack :lasts 0)))
                  (format nil "Possible every ~D s" seconds)))))

(defun draw-weight (actor right y)
  "Draw a small weight and how heavy ACTOR is in its row at Y, up to RIGHT."
  (when (weight actor)
    (let* ((text (format nil "~D" (weight actor)))
           (x (- right (raylib:measure-text text +menu-font-size+)))
           (left (- x 20)))
      (raylib:draw-circle-lines (+ left 8) (+ y 12) 4.0 :darkgray)
      (raylib:draw-rectangle (+ left 3) (+ y 16) 11 4 :darkgray)
      (raylib:draw-rectangle (+ left 1) (+ y 20) 15 7 :darkgray)
      (raylib:draw-text text x (+ y 8) +menu-font-size+ :darkgray))))

(defun draw-button (view action x y width height)
  "Draw the button for ACTION. It is yellow, if it is active. :LOAD is only a text."
  (unless (eq (first action) :load)
    (raylib:draw-rectangle x y width height
                           (if (active-action-p view action)
                               (raylib:make-rgba 255 190 0 200)
                               :lightgray))
    (raylib:draw-rectangle-lines x y width height :darkgray))
  (destructuring-bind (name &optional kind) action
    (ecase name
      ((:search :harvest :gather :repair :clear :build-menu :gather-menu :work-on)
       (raylib:draw-text (ecase name
                           (:harvest "Work")
                           (:gather (gather-text kind))
                           (:work-on (kind-name kind))
                           (:search "Search for gold")
                           (:repair "Repair building")
                           (:clear "Clear garbage")
                           ((:build-menu :gather-menu)
                            (format nil "~A ~:[>~;<~]"
                                    (if (eq name :build-menu) "Build" "Gather")
                                    (eq (submenu view) name))))
                         (+ x 8) (+ y 5) +menu-font-size+ :black))
      (:load
       (raylib:draw-text (load-text (selected-ships view)) x (+ y 5)
                         +menu-font-size+ :black))
      (:stop-training
       (raylib:draw-text "Stop training" (+ x 8) (+ y 5) +menu-font-size+ :black))
      (:send-trained
       (raylib:draw-text "Send new units to" (+ x 8) (+ y 5) +menu-font-size+ :black))
      ((:anchor :board :mount :dismount :trade)
       (raylib:draw-text (ecase name
                           (:trade "Trade")
                           (:anchor "Anchor")
                           (:board "Go on board")
                           (:mount "Ride")
                           (:dismount "Get off"))
                         (+ x 8) (+ y 5) +menu-font-size+ :black))
      (:unload
       (raylib:draw-text "Unload" (+ x 8) (+ y 5) +menu-font-size+
                         (if (can-unload-p view) :black :gray)))
      (:leave
       (raylib:draw-texture-ex (actor-texture kind (player view)) (vec (+ x 4) y) 0.0
                               (/ height +actor-size+ 1.0) :white)
       (raylib:draw-text (leave-text view kind) (+ x 42) (+ y 5) +menu-font-size+
                         (if (can-unload-p view) :black :gray)))
      (:produce
       (multiple-value-bind (text problem) (product-text view kind)
         (raylib:draw-text text (+ x 8) (+ y 5) +menu-font-size+
                           (if problem :gray :black))))
      (:attack
       ;; single attacks belong to the button above
       (raylib:draw-text (if kind (kind-name kind) "Attack")
                         (+ x (if kind 20 8)) (+ y 5) +menu-font-size+ :black)
       (when kind
         (let ((power (power-text kind)))
           (raylib:draw-text power (- (+ x width) 8 (raylib:measure-text power +menu-font-size+))
                             (+ y 5) +menu-font-size+ (if (healing-p kind) :darkgreen :maroon)))
         (when (> height 30)
           (let ((text (reach-text kind)))
             (raylib:draw-text text (+ x 20) (+ y 28) (min 17 (fitting-font-size text (- width 28)))
                               :darkgray)))))
      (:build
       (let ((cost (kind-property +overlays+ kind :cost))
             (needs (needs-text view kind)))
         (draw-image-button (overlay-texture kind (player view)) +tile-width+
                            (format nil "Build ~(~A~)" (kind-name kind))
                            (or needs (cost-text cost))
                            (or needs (not (affordable-p (player view) cost)))
                            x y width (if needs 90 255))))
      (:train
       (let ((problem (train-problem (world view) (player view) (selected-building view)
                                     kind)))
         (draw-image-button (actor-texture kind (player view)) +actor-size+
                            (format nil "Train ~(~A~)" (kind-name kind))
                            (case problem
                              (:farms "Needs more farms")
                              (:full "Queue is full")
                              (:hungry "Not enough grain")
                              (t (cost-text (kind-property +actors+ kind
                                                           :cost))))
                            problem x y width))))))

(defun health-text (object)
  "Return the current and the full life of OBJECT, f.e. \"Health 450 / 600\"."
  (format nil "Health ~D / ~D" (ceiling (life object)) (max-life object)))

(defun building-activity (world building)
  "Return, what is going on in BUILDING, if nobody is trained there."
  (cond
    ((missing-for-building building)
     (format nil "Missing: ~(~A~)" (cost-text (missing-for-building building))))
    ((not (finished-p building))
     (format nil "Builders: ~D" (length (workers world building))))
    ((kind-property +overlays+ (kind building) :harvests)
     (let ((products (products-in-work world building)))
       (if (cddr products)
           ;; they harvest different resources
           (format nil "Workers: ~{~(~A~) ~D~^, ~}" products)
           (format nil "Workers: ~D" (length (workers world building))))))
    ((kind-property +overlays+ (kind building) :attacks)
     (cond
       ((some (lambda (shot) (eq (attacker shot) building)) (shots world)) "Firing")
       ((and (plusp (alertness building)) (plusp (alert-seconds-left building)))
        (format nil "Ready in ~D s" (ceiling (alert-seconds-left building))))
       (t "On guard")))
    ((trading-outpost-p building)
     (format nil "Caravans: ~D" (length (caravans-of world building))))
    (t "Nothing to do")))

(defun draw-selected-building (view x y)
  "Draw the rows for the selected building, its health and what it is doing at X, Y."
  (let* ((building (selected-building view))
         (queue (queue building))
         (next-y (+ y (* 2 +actor-row-height+))))
    (draw-row (texture-of building) +tile-width+
              (building-text (world view) building) x y)
    (raylib:draw-text (health-text building) x (+ y +actor-row-height+ 8)
                      +menu-font-size+ :black)
    (draw-life building (+ x 210) (+ y +actor-row-height+ 13) 80)
    (if queue
        (draw-row (actor-texture (first queue) (owner building)) +actor-size+
                  (if (training-waits-p (world view) building)
                      "Waits for farms"
                      (format nil "~A ~D s~[~:;  +~:*~D~]"
                              (kind-name (first queue))
                              (ceiling (training-seconds building))
                              (length (rest queue))))
                  x next-y)
        (draw-row-info (building-activity (world view) building) x next-y))))

(defun draw-submenu (view)
  "Draw the unfolded submenu to the right of the menu."
  (multiple-value-call #'draw-menu-background (submenu-area view))
  (map-submenu-buttons (lambda (action x y width height)
                         (draw-button view action x y width height))
                       view))

(defun draw-work-choice (view)
  "Draw below the chosen building, what can be harvested there."
  (multiple-value-bind (x y width height) (work-choice-area view)
    (draw-box x y width height)
    (raylib:draw-text "What to harvest?" (+ x +menu-padding+) (+ y +menu-padding+)
                      +menu-font-size+ :black)
    (map-work-buttons (lambda (action x y width height)
                        (draw-button view action x y width height))
                      view)))

(defun draw-attack-help (view)
  "While the pointer is over the button of an attack, draw a box beside the menu, that explains it."
  (let ((button (when (and (selected-actors view) (mouse-over-menu-p view))
                  (find-if (lambda (button)
                             (and (eq (first (first button)) :attack)
                                  (second (first button))
                                  (apply #'mouse-over-area-p (rest button))))
                           (map-buttons #'list view)))))
    (when button
      (destructuring-bind ((name attack) x y width height) button
        (declare (ignore name x width height))
        (let ((texts (attack-texts attack)))
          (multiple-value-bind (menu-x menu-y menu-width) (menu-area)
            (declare (ignore menu-y))
            (let ((left (+ menu-x menu-width 6))
                  (height (+ (* (length texts) (+ (menu-line-height) 4)) (* 2 +menu-padding+))))
              (draw-box left y
                        (+ (* 2 +menu-padding+)
                           (loop for text in texts
                                 maximize (raylib:measure-text text +menu-font-size+)))
                        height)
              (loop for text in texts
                    for text-y from (+ y +menu-padding+) by (+ (menu-line-height) 4)
                    for color = :black then :darkgray
                    do
                       (raylib:draw-text text (+ left +menu-padding+) text-y +menu-font-size+
                                         color)))))))))

(defun draw-selection-box (view)
  "Draw a box with the selected actors or building and their actions."
  (multiple-value-bind (x y width height) (selection-box-area view)
    (multiple-value-bind (actors hidden) (selection-box-actors view)
      (let ((inner-x (+ x +menu-padding+))
            (inner-y (+ y +menu-padding+)))
        (draw-box x y width height)
        (loop for actor in actors
              for row-y from inner-y by +actor-row-height+
              do
                 (draw-row (texture-of actor) +actor-size+
                           (fitting-actor-text (world view) actor
                                               (- width +actor-row-height+ 10 70
                                                  (* 2 +menu-padding+)))
                           inner-x row-y)
                 (draw-weight actor (- (+ x width) +menu-padding+) row-y)
                 (draw-life actor inner-x row-y +actor-row-height+))
        (draw-hidden-number actors hidden inner-x inner-y)
        (when (selected-building view)
          (draw-selected-building view inner-x inner-y))
        (map-buttons (lambda (action x y width height)
                       (draw-button view action x y width height))
                     view)))))

(defun entry-text (view entry)
  "Return the text for ENTRY in the popup, see TILE-ENTRIES."
  (etypecase entry
    ((eql :all)
     (format nil "All (~D)" (length (listed-own-actors view))))
    (actor
     (if (or (own-p view entry) (null (owner entry)))
         (actor-text (world view) entry)
         (format nil "~A - ~A" (actor-text (world view) entry)
                 (owner-text view (owner entry)))))
    (building
     (format nil "~A (~A)" (kind-name (kind entry))
             (cond
               ((not (finished-p entry))
                (format nil "~D%" (floor (* 100 (building-progress entry)))))
               ((queue entry) "training")
               ((exhausted-p (world view) entry) "exhausted")
               ((kind-property +overlays+ (kind entry) :attacks) "on guard")
               ((harvestable-kinds entry)
                (format nil "~{~(~A~)~*~^, ~}"
                        (products-in-work (world view) entry)))
               (t "idle"))))))

(defun draw-popup (view)
  "Draw the popup with everything on its tile. Foreign actors are gray."
  (multiple-value-bind (x y width height) (popup-area view)
    (multiple-value-bind (entries number) (popup-entries view)
      (let ((pointed (popup-entry-under-pointer view))
            (inner-x (+ x +menu-padding+))
            (rows-y (+ y +menu-padding+)))
        (draw-box x y width height)
        (loop for entry in entries
              for row-y from rows-y by +actor-row-height+
              for own-p = (or (eq entry :all) (own-p view entry))
              for text = (entry-text view entry)
              do
                 (cond
                   ((entry-selected-p view entry)
                    (draw-row-selection x row-y width))
                   ((and own-p (eq entry pointed))
                    (raylib:draw-rectangle (+ x 4) row-y (- width 8)
                                           +actor-row-height+ :lightgray)))
                 (if (eq entry :all)
                     (raylib:draw-text text (+ inner-x +actor-row-height+ 10)
                                       (+ row-y 8) +menu-font-size+ :black)
                     (draw-row (texture-of entry)
                               (if (typep entry 'actor) +actor-size+ +tile-width+)
                               text inner-x row-y
                               (if own-p :black :gray)))
                 (unless (eq entry :all)
                   (draw-life entry inner-x row-y +actor-row-height+)))
        ;; which part of the rows is shown
        (when (> number +popup-rows+)
          (let ((row (/ (* +popup-rows+ +actor-row-height+) number)))
            (raylib:draw-rectangle (- (+ x width) 8)
                                   (+ rows-y (floor (* row (popup-first view))))
                                   4 (floor (* row +popup-rows+)) :gray)))
        (raylib:draw-text "Shift: select several" inner-x
                          (- (+ y height) +menu-padding+ +menu-font-size+)
                          +menu-font-size+ :gray)))))

(defun draw-menu (view)
  "Draw the menu on the left side: the line to unfold the actors-menu and below it
a box describing the tile under the mouse-pointer and one with the selection."
  (multiple-value-bind (x y width height) (menu-area)
    (draw-menu-background x y width height)
    ;; clip everything, that is too long for the menu
    (raylib:begin-scissor-mode x y width height)
    (when (feature-p :testing)
      (raylib:draw-text (if (actors-menu-open-p view) "Actors <" "Actors >")
                        (+ x +menu-padding+) (+ y +menu-padding+)
                        +menu-font-size+ :black))
    (when (pointed-tile view)
      (if (seen-p view (coords (pointed-tile view)))
          (draw-tile-box view)
          (draw-unexplored-box view)))
    (when (or (selected-actors view) (selected-building view))
      (draw-selection-box view))
    (draw-player-box view)
    (raylib:end-scissor-mode)
    (when (actors-menu-shown-p view)
      (draw-actors-menu view))
    (when (submenu-actions view)
      (draw-submenu view))
    (when (work-choice view)
      (draw-work-choice view))
    (when (popup-tile view)
      (draw-popup view))
    (draw-attack-help view)))

(defun target-tile (view)
  "Return the tile under the mouse-pointer, if it is the target to select, or nil."
  (when (and (current-action view) (not (mouse-over-menu-p view)))
    (tile-under-pointer view)))

(defun framed-p (view tile)
  "Return true, if there is a frame around TILE, as its building is selected."
  (and (selected-building view)
       (equal (coords (selected-building view)) (coords tile))))

(defun draw-things-at-tile (view tile)
  "Draw the building at TILE and the sign for its gold, both upright, and the frame around it, if the
building is selected."
  (let ((left (* (first (coords tile)) +tile-width+))
        (top (* (second (coords tile)) +tile-height+)))
    (upright-at-tile (view tile)
      (when (shown-building view tile)
        (draw-building view (overlay tile) left top))
      (draw-known-gold view tile))
    (when (framed-p view tile)
      (raylib:draw-rectangle-lines-ex
       (raylib:make-rectangle :x left :y top :width +tile-width+ :height +tile-height+)
       5.0 (apply #'raylib:make-rgba (append +band-color+ '(255)))))))

(defun draw-game (view)
  "Draw the whole window: the map and everything above it."
  (raylib:clear-background :lightgray)
  (raylib:with-mode-2d ((camera view))
    (let ((tiles (tiles-currently-visible view)))
      (draw-water view tiles)
      (dolist (tile tiles)
        (repaint-ground view tile))
      ;; on a turned map, buildings reach over the edges of their tiles
      (dolist (tile (from-back-to-front view (remove-if-not (lambda (tile)
                                                              (or (overlay tile)
                                                                  (gold-found-p view tile)))
                                                            tiles)
                                        #'tile-center))
        (draw-things-at-tile view tile)))
    (draw-paths view)
    (draw-actors view)
    (draw-shots view)
    (draw-tasks view)
    (draw-battle-cries view)
    (when (>= (raylib:camera2d-zoom (camera view)) +glimpse-zoom+)
      (draw-words view))
    (draw-missing-resources view)
    (when (feature-p :fog-of-war)
      (draw-fog view))
    (when (target-tile view)
      (draw-target-frame view (current-action view) (target-tile view)))
    (draw-band view))
  (draw-compass view)
  (draw-minimap view)
  (draw-player-list view)
  (draw-legend view)
  (when (target-tile view)
    (draw-target-label view (current-action view) (target-tile view)))
  (draw-menu view)
  (draw-messages view)
  (draw-chat view)
  (draw-result view)
  (when (party view)
    (draw-party view))
  (draw-game-menu view))

(defun handle-drawing (view)
  "Draw the whole window for this frame."
  (raylib:with-drawing
    (draw-game view)))

(defun make-game-view (world player &optional state)
  "Return the view for PLAYER in front of the screen, who plays in WORLD. STATE is what a
saved game has remembered, see VIEW-STATE. Without, it starts at the first actor."
  (let ((view (make-instance 'view :world world :player player))
        (actor (first (player-actors world player))))
    (when actor
      (center-map view actor))
    (restore-view view state)
    ;; the ones of a saved game are old
    (setf (shown-news view) (news-number player))
    view))

(defun forget-textures (view)
  "Unload the textures, that belong to VIEW."
  (dolist (texture (list (minimap-texture view) (fog-texture view)))
    (when texture
      (raylib:unload-texture texture)))
  (setf (minimap-texture view) nil
        (fog-texture view) nil))

(defun first-view (participants saved-game party)
  "Return the view at the beginning of a game, see PLAY."
  (cond
    (party
     (when (typep party 'host)
       (start-party party))
     (make-party-view party))
    (saved-game
     (destructuring-bind (world player &optional state) saved-game
       ;; there may have been others, who aren't there now
       (make-game-view (let-computers-play world player) player state)))
    (t
     (let ((world (start-game participants)))
       (make-game-view world (first (players world)))))))

(defun play (participants &optional saved-game party)
  "Play a new game with PARTICIPANTS, or go on with SAVED-GAME (see CHOOSE-SAVED-GAME), or play
via network with PARTY, until the window is closed. Return true, if the player wants to go back
to the start screen."
  ;; there is no testing in a network game, all copies have to stay the same
  (let ((+features+ (if party
                        (list* :testing nil +features+)
                        +features+)))
    (unwind-protect
         (let ((view (first-view participants saved-game party)))
           (setf +last-world+ (world view))
           (loop until (or (leaving-p view) (raylib:window-should-close))
                 do
                    (cond
                      ((dialog view)
                       (run-dialog view))
                      ((and party (problem party))
                       (show-problem view))
                      (t
                       (handle-input view)
                       (show-news view)
                       (watch-out view)
                       (show-chat view)
                       (cond
                         (party
                          (advance-party party (raylib:get-frame-time))
                          (setf view (current-view view)))
                         (t
                          (advance-world (world view) (raylib:get-frame-time))))
                       (handle-drawing view))))
           (forget-textures view)
           (leaving-p view))
      (when party
        (say-goodbye party)))))

(define-condition no-window (error)
  ()
  (:documentation "The window can't be opened, usually because there is no OpenGL 3.3.")
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (format stream "The window can't be opened.~2%The game needs OpenGL 3.3. ~
                             Please install the current driver of the graphics card. ~
                             In virtual machines and remote desktops, it may be missing."))))

(defun open-window (width height)
  "Open the window of the game, or signal the error NO-WINDOW."
  (raylib:init-window width height "The World")
  ;; raylib itself only prints a warning, and crashes at the first image
  (unless (raylib:is-window-ready)
    (error 'no-window))
  ;; else Escape would close the window, here it pauses the game
  (raylib:set-exit-key :key-null))

(defmacro with-game-window ((width height) &body body)
  "Run BODY with an open window of WIDTH and HEIGHT and close it afterwards."
  `(progn
     ;; a window, that wasn't opened, must not be closed
     (open-window ,width ,height)
     (unwind-protect (progn ,@body)
       (raylib:close-window))))

(defun the-world (&optional participants)
  "Open the window and play. Without PARTICIPANTS (see game.lisp), the player can
choose them at the start screen, or load a saved game."
  (read-options)
  (raylib:set-config-flags 4)
  (raylib:set-target-fps 50)
  (with-game-window (1024 1024)
    (load-sheets)
    (load-sounds)
    (adapt-window)
    (loop with saved-game = nil
          with party = nil
          for chosen = (or participants
                           (multiple-value-setq (participants saved-game party)
                             (choose-participants)))
            then (multiple-value-setq (participants saved-game party)
                   (choose-participants chosen))
          while (and chosen (play chosen saved-game party)))
    (unload-sounds)
    (unload-sheets)))
