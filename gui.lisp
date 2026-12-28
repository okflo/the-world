(in-package :the-world)

;;; Everything GUI-related: camera, input, drawing and the main window.

(defparameter +menu-width+ 300)
(defparameter +menu-margin+ 30
  "Distance of the menu to the left, upper and lower border of the window.")
(defparameter +menu-padding+ 10
  "Distance of the text to the borders of the menu.")
(defparameter +menu-font-size+ 20)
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

(defclass view ()
  ((world :initarg :world :accessor world)
   (shown-player :initarg :player :accessor shown-player
                 :documentation "The player, at whom the map was centered last.")
   (player :initarg :player :accessor player
           :documentation "The player in front of the screen.")
   (camera :initform (make-camera) :initarg :camera :accessor camera)
   (selected-tile :initform nil :accessor selected-tile
                  :documentation "The selected tile or nil.")
   (selected-actors :initform nil :accessor selected-actors)
   (selected-building :initform nil :accessor selected-building
                      :documentation "The selected building or nil. Either a building
or actors are selected, but not both.")
   (actors-menu-open-p :initform nil :accessor actors-menu-open-p
                       :documentation "True, if the actors-menu is unfolded.")
   (poses :initform (make-hash-table :test 'eq) :accessor poses
          :documentation "Actor -> (dx dy scale), how it is currently drawn
relative to its location."))
  (:documentation "What the player in front of the screen sees and has selected."))

(defun give-order (view &rest order)
  "Let the player in front of the screen give ORDER."
  (execute-order (world view) (player view) order))

(defun menu-area ()
  "Return x, y, width and height of the menu in screen coordinates as values."
  (values +menu-margin+
          +menu-margin+
          +menu-width+
          (max 0 (- (raylib:get-screen-height) (* 2 +menu-margin+)))))

(defun menu-line-height ()
  (+ +menu-font-size+ 2))

(defun actors-menu-header-height ()
  (+ (menu-line-height) 8))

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

(defun draw-building (view building x y)
  "Draw BUILDING at X, Y, pale and with a bar of progress, if it is unfinished.
The bar is red, if nobody is working on it."
  (cond
    ((finished-p building)
     (raylib:draw-texture (texture-of building) x y :white))
    (t
     (raylib:draw-texture (texture-of building) x y
                          (raylib:make-rgba 255 255 255 110))
     (raylib:draw-rectangle (+ x 28) (+ y 226) 200 16 :white)
     (raylib:draw-rectangle (+ x 28) (+ y 226)
                            (round (* 200 (building-progress building))) 16
                            (if (paused-p (world view) building)
                                :maroon
                                :darkgray))
     (raylib:draw-rectangle-lines (+ x 28) (+ y 226) 200 16 :black))))

(defun repaint-tile (view tile)
  (let ((x (* (first (coords tile)) +tile-width+))
        (y (* (second (coords tile)) +tile-height+)))
    (raylib:draw-texture (texture-of tile) x y :white)
    (when (overlay tile)
      (draw-building view (overlay tile) x y))))

(defun draw-known-gold (view tile)
  "Mark TILE, if the player has found gold there."
  (when (and (searched-p (player view) (coords tile))
             (plusp (resource tile :gold)))
    (let ((x (+ (* (first (coords tile)) +tile-width+) 26))
          (y (+ (* (second (coords tile)) +tile-height+) 26)))
      (raylib:draw-circle x y 18.0 :black)
      (raylib:draw-circle x y 15.0 :gold))))

(defun tile-under-pointer (view)
  "Returns the tile-object, that is currently under the mouse-pointer."
  (get-tile (playfield (world view))
            (vec2list-floor
             (v/ (raylib:get-screen-to-world-2d
                  (raylib:get-mouse-position) (camera view))
                 256))) )

(defun tiles-currently-visible (view &optional (margin 0))
  "Return the visible tiles and MARGIN more tiles in each direction."
  (let ((left-upper
          (vec2list-floor
           (v/ (raylib:get-screen-to-world-2d
                (vec 0 0)
                (camera view))
               +tile-width+)))
        (right-bottom
          (vec2list-floor
           (v/ (raylib:get-screen-to-world-2d
                (vec (raylib:get-screen-width)
                     (raylib:get-screen-height))
                (camera view))
               +tile-width+)))
        (result))
    (loop for ix from (- (first left-upper) margin)
            to (+ (first right-bottom) margin)
          do
             (loop for iy from (- (second left-upper) margin)
                     to (+ (second right-bottom) margin)
                   do
                      (push (get-tile (playfield (world view)) (list ix iy))
                            result)))
    (remove nil result)))

(defun actors-currently-visible (view)
  "Return a list with the list of actors of each visible, occupied tile.
Moving actors may reach into the window from the tiles around."
  (remove nil
          (mapcar (lambda (tile)
                    (get-actors (world view) (coords tile)))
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

(defun mouse-over-actors-menu-p (view)
  "Return true, if the mouse-pointer is over the unfolded actors-menu."
  (and (actors-menu-open-p view)
       (multiple-value-call #'mouse-over-area-p (actors-menu-area))))

(defun mouse-over-menu-p (view)
  "Return true, if the mouse-pointer is over the menu or the unfolded actors-menu."
  (or (multiple-value-call #'mouse-over-area-p (menu-area))
      (mouse-over-actors-menu-p view)))

(defun mouse-over-actors-menu-header-p ()
  "Return true, if the mouse-pointer is over the line, that folds the actors-menu."
  (multiple-value-bind (x y width) (menu-area)
    (mouse-over-area-p x (+ y +menu-padding+) width (actors-menu-header-height))))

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
  "Return x, y and width of the box describing the selected tile as values."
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
  "Return y of the resources in the box describing the selected tile."
  (+ (nth-value 1 (tile-box-area))
     (tile-box-image-size)
     (* 2 +menu-padding+)))

(defun player-box-area ()
  "Return x, y, width and height of the box describing the player as values.
It is at the lower end of the menu."
  (multiple-value-bind (x y width height) (menu-area)
    (let ((box-height (+ (menu-line-height)
                         (resources-height)
                         (* 2 +menu-padding+))))
      (values (+ x +menu-padding+)
              (- (+ y height) +menu-padding+ box-height)
              (- width (* 2 +menu-padding+))
              box-height))))

(defun tile-box-building-y ()
  "Return y of the row for the building in the box of the selected tile."
  (+ (tile-box-resources-y)
     (resources-height)
     (* 2 +menu-padding+)))

(defun tile-box-actors-y (view)
  "Return y of the first actor in the box describing the selected tile."
  (+ (tile-box-building-y)
     (if (overlay (selected-tile view)) +actor-row-height+ 0)))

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
  "Return the selected actors to show and the number of the others."
  (limit-rows (reverse (selected-actors view)) +selection-box-rows+))

(defun able-actors (view task)
  "Return the selected actors, that are able to do TASK."
  (remove-if-not (lambda (actor) (able-p actor task)) (selected-actors view)))

(defun actions (view)
  "Return the actions to show as buttons for the selected actors or building.
An action is a list of its name and arguments."
  (append (when (selected-building view)
            (loop for kind in (trainable-kinds (selected-building view))
                  collect (list :train kind)))
          (when (able-actors view :search)
            (list '(:search)))
          (when (able-actors view :harvest)
            (list '(:harvest)))
          (when (able-actors view :build)
            (loop for kind in (buildable-kinds)
                  collect (list :build kind)))))

(defun button-height (action)
  (ecase (first action)
    ((:search :harvest) 30)
    ;; with an image and the cost below
    ((:build :train) 74)))

(defun buttons-height (view)
  "Return the height of all buttons and the gaps above them."
  (loop for action in (actions view)
        sum (+ (button-height action) 6)))

(defun selection-box-height (view)
  "Return the height of the box showing the selected actors or building or 0."
  (if (or (selected-actors view) (selected-building view))
      (+ (if (selected-building view)
             ;; the building and what it is doing
             (* 2 +actor-row-height+)
             (multiple-value-call #'rows-height (selection-box-actors view)))
         (buttons-height view)
         (* 2 +menu-padding+))
      0))

(defun tile-box-actors (view)
  "Return the standing actors to list for the selected tile, the oldest first.
The second value is the number of actors, there is no space for."
  (multiple-value-bind (player-box-x player-box-y) (player-box-area)
    (declare (ignore player-box-x))
    (let ((space (- player-box-y
                    (tile-box-actors-y view)
                    (selection-box-height view)
                    (* 3 +menu-padding+))))
      (limit-rows (reverse (standing-actors (world view)
                                            (coords (selected-tile view))))
                  (max 1 (floor space +actor-row-height+))))))

(defun tile-box-height (view)
  "Return the height of the box describing the selected tile."
  (+ (- (tile-box-actors-y view) (nth-value 1 (tile-box-area)))
     (multiple-value-call #'rows-height (tile-box-actors view))
     +menu-padding+))

(defun selection-box-area (view)
  "Return x, y, width and height of the box showing the selection as values.
It is below the box of the selected tile, if there is one."
  (multiple-value-bind (x y width) (tile-box-area)
    (values x
            (if (selected-tile view)
                (+ y (tile-box-height view) +menu-padding+)
                y)
            width
            (selection-box-height view))))

(defun row-under-pointer (actors x y width)
  "Return the one of ACTORS, whose row is under the mouse-pointer or nil.
The first row is at X, Y."
  (loop for actor in actors
        for row-y from y by +actor-row-height+
        when (mouse-over-area-p x row-y width +actor-row-height+)
          return actor))

(defun tile-box-actor-under-pointer (view)
  "Return the actor under the mouse-pointer in the box of the selected tile or nil."
  (when (selected-tile view)
    (multiple-value-bind (x y width) (tile-box-area)
      (declare (ignore y))
      (row-under-pointer (values (tile-box-actors view))
                         x (tile-box-actors-y view) width))))

(defun selection-box-actor-under-pointer (view)
  "Return the actor under the mouse-pointer in the box of the selection or nil."
  (multiple-value-bind (x y width) (selection-box-area view)
    (row-under-pointer (values (selection-box-actors view))
                       x (+ y +menu-padding+) width)))

(defun map-buttons (function view)
  "Call FUNCTION with action, x, y, width and height of each button.
Return a list of the results."
  (when (or (selected-actors view) (selected-building view))
    (multiple-value-bind (x y width height) (selection-box-area view)
      (loop with button-y = (- (+ y height) +menu-padding+ (buttons-height view))
            for action in (actions view)
            do
               (incf button-y 6)
            collect (funcall function action
                             (+ x +menu-padding+) button-y
                             (- width (* 2 +menu-padding+)) (button-height action))
            do
               (incf button-y (button-height action))))))

(defun action-under-pointer (view)
  "Return the action of the button under the mouse-pointer or nil."
  (find-if #'identity
           (map-buttons (lambda (action &rest area)
                          (when (apply #'mouse-over-area-p area)
                            action))
                        view)))

(defun drawn-location (view actor)
  "Return, where ACTOR is between the previous and the current step of time."
  (let ((ratio (/ (pending-seconds (world view)) +seconds-per-step+)))
    (mapcar (lambda (from to) (+ from (* ratio (- to from))))
            (previous-location actor) (location actor))))

(defun actor-center (view actor)
  "Return x and y of the center of ACTOR, as it is drawn on the map, as values."
  (destructuring-bind (dx dy scale) (gethash actor (poses view) '(0 0 1.0))
    (declare (ignore scale))
    (destructuring-bind (x y) (drawn-location view actor)
      (values (+ (* (+ x 0.5) +tile-width+) dx)
              (+ (* (+ y 0.5) +tile-height+) dy)))))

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
                 (let ((dx (abs (- (vx pointer) x)))
                       (dy (abs (- (vy pointer) y)))
                       ;; the images have an empty border
                       (reach (* 0.4 +actor-size+ (third pose))))
                   (when (and (<= dx reach)
                              (<= dy reach)
                              (or (null closest)
                                  (< (+ dx dy) closest-distance)))
                     (setf closest actor
                           closest-distance (+ dx dy))))))
    closest))

(defun center-map (view actor)
  "Move the map, so that ACTOR is in the center of the window."
  (setf (raylib:camera2d-offset (camera view))
        (vec (/ (raylib:get-screen-width) 2)
             (/ (raylib:get-screen-height) 2)))
  (setf (raylib:camera2d-target (camera view))
        (multiple-value-call #'vec (actor-center view actor))))

(defun show-next-player (view)
  "Center the map at the first actor of the next player, f.e. to watch a computer."
  (let* ((players (players (world view)))
         (next (or (second (member (shown-player view) players))
                   (first players)))
         (actor (first (player-actors (world view) next))))
    (setf (shown-player view) next)
    (when actor
      (center-map view actor))))

(defun own-p (view actor)
  "Return true, if ACTOR belongs to the player in front of the screen."
  (eq (owner actor) (player view)))

(defun toggle-actor-selection (view actor)
  (when (own-p view actor)
    (setf (selected-building view) nil)
    (setf (selected-actors view)
          (if (member actor (selected-actors view))
              (remove actor (selected-actors view))
              (cons actor (selected-actors view))))))

(defun mouse-over-building-row-p (view)
  "Return true, if the mouse-pointer is over the building of the selected tile."
  (when (and (selected-tile view) (overlay (selected-tile view)))
    (multiple-value-bind (x y width) (tile-box-area)
      (declare (ignore y))
      (mouse-over-area-p x (tile-box-building-y) width +actor-row-height+))))

(defun toggle-building-selection (view)
  "Select or deselect the building of the selected tile, if it is an own one."
  (let ((building (overlay (selected-tile view))))
    (when (and (own-p view building) (finished-p building))
      (setf (selected-actors view) nil)
      (setf (selected-building view)
            (if (eq building (selected-building view)) nil building)))))

(defun select-tile (view tile)
  "Select TILE (or nothing, if it is nil). Another tile deselects everything else."
  (unless (eq tile (selected-tile view))
    (setf (selected-actors view) nil
          (selected-building view) nil))
  (setf (selected-tile view) tile))

(defun handle-map-click (view)
  "Select the moving actor under the mouse-pointer or else the tile.
If this actor is already selected, a second click selects the tile below."
  (let ((actor (moving-actor-under-pointer view)))
    (cond
      ((null actor)
       ;; a click outside of the map clears the selection
       (select-tile view (tile-under-pointer view)))
      ((equal (selected-actors view) (list actor))
       (setf (selected-actors view) nil)
       (select-tile view (tile-under-pointer view)))
      (t
       (setf (selected-building view) nil
             (selected-actors view) (list actor))))))

(defun send-selected-actors (view)
  "Send the selected actors to the tile under the mouse-pointer."
  (let ((tile (tile-under-pointer view)))
    (when (and tile (not (mouse-over-menu-p view)))
      (give-order view :move (mapcar #'id (selected-actors view)) (coords tile)))))

(defun order-action (view action actors coords)
  "Let ACTORS do ACTION at COORDS."
  (destructuring-bind (task &rest arguments) action
    (apply #'give-order view task (mapcar #'id actors)
           (append arguments (list coords)))))

(defun action-at-pointer (view action)
  "Let the selected actors do ACTION at the tile under the mouse-pointer."
  (let ((tile (tile-under-pointer view)))
    (when (and tile (not (mouse-over-menu-p view)))
      (order-action view action (able-actors view (first action))
                    (coords tile)))))

(defun action-here (view action)
  "Let the selected actors or building do ACTION, where they are."
  (let ((actors (able-actors view (first action))))
    (ecase (first action)
      (:train
       (give-order view :train (coords (selected-building view))
                   (second action)))
      ;; each one on its own tile
      ((:search :harvest)
       (loop for actor in actors
             do
                (order-action view action (list actor) (coords actor))))
      ;; all together
      (:build
       (order-action view action actors (build-coords view))))))

(defun build-coords (view)
  "Return the coords, where the selected actors build, if a button is clicked."
  (coords (first (last (able-actors view :build)))))

(defun handle-menu-click (view)
  "Fold or unfold the actors-menu, place an actor, select one of the tile or
center the map on a selected one."
  (let ((kind (actor-under-pointer view))
        (actor (tile-box-actor-under-pointer view))
        (selected-actor (selection-box-actor-under-pointer view))
        (action (action-under-pointer view)))
    (cond
      (kind
       (place-actor-on-selected-tile view kind))
      ((mouse-over-actors-menu-header-p)
       (setf (actors-menu-open-p view)
             (not (actors-menu-open-p view))))
      (actor
       (toggle-actor-selection view actor))
      (selected-actor
       (center-map view selected-actor))
      (action
       (action-here view action))
      ((mouse-over-building-row-p view)
       (toggle-building-selection view)))))

(defun change-selected-tile (view kind)
  (when (selected-tile view)
    (give-order view :change-tile kind (coords (selected-tile view)))))

(defun handle-input (view)
  (let ((wheel (raylib:get-mouse-wheel-move))
        scale)
    ;; keys
    (case (raylib:get-key-pressed)
      (:key-s
       (save-map (field (playfield (world view)))
                 "/home/okflo/the-world.map"))
      (:key-zero
       (change-selected-tile view :water))
      (:key-one
       (change-selected-tile view :mountain))
      (:key-two
       (change-selected-tile view :hills))
      (:key-three
       (change-selected-tile view :desert))
      (:key-four
       (change-selected-tile view :light-wood))
      (:key-five
       (change-selected-tile view :dense-wood))
      (:key-six
       (change-selected-tile view :meadow))
      (:key-m
       (send-selected-actors view))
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
       (action-at-pointer view '(:harvest)))
      (:key-c
       (show-next-player view))
      (:key-t
       (print
        (mapcar (lambda (x)
                  (coords x)) (tiles-currently-visible view)))))
    ;; wheel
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
              (raylib:is-key-down :key-space))
      (let ((delta (raylib:get-mouse-delta)))
        (setf delta (v* delta (/ -1 (raylib:camera2d-zoom (camera view)))))
        (setf (raylib:camera2d-target (camera view))
              (v+ (raylib:camera2d-target (camera view))
                  delta))))
    ;; mouse-button-right
    (when (mouse-button-pressed-p :mouse-button-right)
      (send-selected-actors view))
    ;; mouse-botton-left
    (cond
      ;; clicks on the menu don't reach the map
      ((mouse-over-menu-p view)
       (when (mouse-button-pressed-p :mouse-button-left)
         (handle-menu-click view)))
      ((mouse-button-pressed-p :mouse-button-left)
       (handle-map-click view)))))

(defun draw-compass ()
  (raylib:draw-circle (- (raylib:get-screen-width) 100)
                      (- (raylib:get-screen-height) 100)
                      75.0
                      (raylib:make-rgba 250 230 230 200))
  (raylib:draw-texture +compass+
                       (- (raylib:get-screen-width) 169)
                       (- (raylib:get-screen-height) 169)
                       :white)
  (raylib:draw-texture +compass+
                       (- (raylib:get-screen-width) 170)
                       (- (raylib:get-screen-height) 170) :black))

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
  "Let the pose of ACTOR glide towards DX, DY and SCALE and return it.
So nothing jumps, if actors come to a tile or leave it."
  (let ((pose (gethash actor (poses view)))
        (ratio (- 1 (exp (* -8 (raylib:get-frame-time))))))
    (setf (gethash actor (poses view))
          (if pose
              (mapcar (lambda (from to) (+ from (* ratio (- to from))))
                      pose (list dx dy scale))
              (list dx dy scale)))))

(defun player-color (player)
  (apply #'raylib:make-rgba (append (color player) '(255))))

(defun draw-actor (view actor selected-p pose)
  "Draw ACTOR and return x and y of its upper left corner as values."
  (destructuring-bind (dx dy scale) pose
    (destructuring-bind (x y) (drawn-location view actor)
      (let* ((center-x (+ (* (+ x 0.5) +tile-width+) dx))
             (center-y (+ (* (+ y 0.5) +tile-height+) dy))
             (half (* scale +actor-size+ 0.5))
             (feet-x (round center-x))
             (feet-y (round (+ center-y (* 0.85 half)))))
        (when selected-p
          (raylib:draw-ellipse feet-x feet-y (* 0.9 half) (* 0.35 half)
                               (raylib:make-rgba 255 190 0 200)))
        (raylib:draw-texture-ex (texture-of actor)
                                (vec (- center-x half) (- center-y half))
                                0.0 (float scale 1.0) :white)
        (values (- center-x half) (- center-y half))))))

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
          for pose = (update-pose view actor
                                  (+ center-dx shift) (+ center-dy shift)
                                  scale)
          do
             (cond
               ((null more)
                (multiple-value-bind (x y)
                    (draw-actor view actor
                                ;; the topmost stands for all not drawn ones
                                (intersection
                                 (nthcdr (1- (min count +actor-stack-max+))
                                         actors)
                                 (selected-actors view))
                                pose)
                  (when (> count 1)
                    (draw-actor-count count x y scale))))
               ((< i (1- +actor-stack-max+))
                (draw-actor view actor (member actor (selected-actors view))
                            pose))))))

(defun draw-actors-at-location (view actors)
  "Draw ACTORS, which are all at the same location.
Different kinds are spread in a grid over a tile, the same kinds of the same
player are stacked."
  (let* ((stacks (group-by (lambda (actor)
                             (list (kind actor) (owner actor)))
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
  (loop for actors in (actors-currently-visible view)
        do
           ;; the latest actor comes first, so draw it last
           (loop for group in (group-by #'location (reverse actors))
                 do
                    (draw-actors-at-location view group))))

;;; Symbols at the tiles, where actors are working

(defparameter +task-symbols+
  '((:search
     (0.2 (-0.15 -0.6) (0.17 -0.47) (0.3 -0.15) (0.17 0.17) (-0.15 0.3)
      (-0.47 0.17) (-0.6 -0.15) (-0.47 -0.47) (-0.15 -0.6))
     (0.28 (0.2 0.2) (0.6 0.6)))
    (:build
     (0.2 (0.0 0.7) (0.0 -0.3))
     (0.42 (-0.45 -0.35) (0.45 -0.35)))
    (:harvest
     (0.18 (0.0 0.75) (0.0 -0.7))
     (0.16 (-0.42 -0.65) (-0.42 -0.1) (0.42 -0.1) (0.42 -0.65))))
  "Kind of task -> the lines of its symbol: magnifier, hammer and pitchfork.
A line is a list of its thickness and its points. The symbol reaches from -1 to 1
in both directions.")
(defparameter +symbol-radius+ 38
  "Size of the symbols on the map.")
(defparameter +symbol-pixels+ 19
  "The symbols don't get smaller than this at the screen.")

(defun draw-task-symbol (name x y radius color)
  "Draw the symbol of the task NAME with its center at X, Y in a ring of COLOR.
It swings, as somebody is working."
  (raylib:draw-circle-v (vec x y) (float radius 1.0) color)
  (raylib:draw-circle-v (vec x y) (* radius 0.86) :white)
  (let* ((angle (* 0.35 (sin (* 6 (raylib:get-time)))))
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

(defun draw-tasks (view)
  "Draw symbols in the upper right corner of the tiles, where actors are working.
There is one for each task and player."
  (let ((radius (min (/ +tile-width+ 4)
                     (max +symbol-radius+
                          (/ +symbol-pixels+
                             (raylib:camera2d-zoom (camera view)))))))
    (loop for actors in (actors-currently-visible view)
          for working = (remove :working actors :key #'status :test-not #'eq)
          do
             (loop for (actor) in (group-by (lambda (actor)
                                              (list (first (task actor))
                                                    (owner actor)))
                                            working)
                   for (x y) = (coords actor)
                   for i from 0
                   do
                      (draw-task-symbol (first (task actor))
                                        (- (* (1+ x) +tile-width+) 6
                                           (* radius (1+ (* 2 i))))
                                        (+ (* y +tile-height+) 6 radius)
                                        radius
                                        (player-color (owner actor)))))))

(defun draw-menu-background (x y width height)
  (raylib:draw-rectangle x y width height
                         (raylib:make-rgba 220 220 220 240)))

(defun kind-name (kind)
  "Return the name of KIND to display, f.e. \"Dense wood\" for :dense-wood."
  (let ((name (substitute #\Space #\- (string-downcase kind))))
    (string-upcase name :end 1)))

(defun draw-row (texture size text x y)
  "Draw TEXTURE, being SIZE wide, as small image and TEXT beside it."
  (raylib:draw-texture-ex texture (vec x y) 0.0
                          (/ +actor-row-height+ size 1.0)
                          :white)
  (raylib:draw-text text
                    (+ x +actor-row-height+ 10)
                    (+ y (floor (- +actor-row-height+ +menu-font-size+) 2))
                    +menu-font-size+ :black))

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

(defun draw-player-box (view)
  "Draw a box with the name of the player and the resources owned."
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
                      (lambda (resource) (resource player resource))))))

(defun draw-tile-box (view)
  "Draw a box with the properties of the selected tile and its standing actors."
  (multiple-value-bind (x y width) (tile-box-area)
    (multiple-value-bind (actors hidden) (tile-box-actors view)
      (let ((tile (selected-tile view))
            (inner-x (+ x +menu-padding+))
            (inner-y (+ y +menu-padding+))
            (image-size (tile-box-image-size))
            (actors-y (tile-box-actors-y view)))
        (draw-box x y width (tile-box-height view))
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
        (raylib:draw-rectangle inner-x (- (tile-box-building-y) +menu-padding+)
                               (- width (* 2 +menu-padding+)) 1 :darkgray)
        (when (overlay tile)
          (let ((building (overlay tile)))
            (when (eq building (selected-building view))
              (draw-row-selection x (tile-box-building-y) width))
            (draw-row (texture-of building) +tile-width+
                      (format nil "~A~:[ ~D%~:[~; paused~]~;~]"
                              (kind-name (kind building))
                              (finished-p building)
                              (floor (* 100 (building-progress building)))
                              (paused-p (world view) building))
                      inner-x (tile-box-building-y))))
        ;; the actors
        (loop for actor in actors
              for row-y from actors-y by +actor-row-height+
              do
                 (when (member actor (selected-actors view))
                   (draw-row-selection x row-y width))
                 (draw-row (texture-of actor) +actor-size+
                           (kind-name (kind actor)) inner-x row-y))
        (draw-hidden-number actors hidden inner-x actors-y)
        (when (and (null actors) (zerop hidden))
          (draw-row-info "No actors" inner-x actors-y))))))

(defun cost-text (cost)
  "Return the plist COST to display, f.e. \"Wood 200  Stone 100\"."
  (format nil "~{~A ~D~^  ~}"
          (loop for (resource amount) on cost by #'cddr
                collect (kind-name resource)
                collect amount)))

(defun draw-image-button (texture size label info problem x y)
  "Draw the contents of a button: TEXTURE, being SIZE wide, LABEL and INFO below.
If there is a PROBLEM, it is shown as not possible."
  (raylib:draw-texture-ex texture (vec (+ x 6) (+ y 4)) 0.0 (/ 44.0 size) :white)
  (raylib:draw-text label (+ x 58) (+ y 16) +menu-font-size+
                    (if problem :gray :black))
  (raylib:draw-text info (+ x 8) (+ y 50) +menu-font-size+
                    (if problem :maroon :darkgray)))

(defun draw-button (view action x y width height)
  "Draw the button for ACTION."
  (raylib:draw-rectangle x y width height :lightgray)
  (raylib:draw-rectangle-lines x y width height :darkgray)
  (destructuring-bind (name &optional kind) action
    (ecase name
      ((:search :harvest)
       (raylib:draw-text (if (eq name :search) "Search for gold" "Harvest")
                         (+ x 8) (+ y 5) +menu-font-size+
                         (if (some (lambda (actor)
                                     (task-possible-p (world view) (player view)
                                                      name (coords actor)))
                                   (able-actors view name))
                             :black
                             :gray)))
      (:build
       (let* ((coords (build-coords view))
              (problem (build-problem (world view) (player view) kind coords))
              ;; it is possible, although there is a building
              (continue-p (and (not problem)
                               (overlay (get-tile (playfield (world view))
                                                  coords)))))
         (draw-image-button (overlay-texture kind (player view)) +tile-width+
                            (format nil "~:[Build~;Continue~] ~(~A~)"
                                    continue-p (kind-name kind))
                            (case (if continue-p :continue problem)
                              (:continue "Already paid")
                              (:occupied "There is a building")
                              (:ground "Not on this ground")
                              (t (cost-text (kind-property +overlays+ kind
                                                           :cost))))
                            problem x y)))
      (:train
       (let ((problem (train-problem (player view) (selected-building view)
                                     kind)))
         (draw-image-button (actor-texture kind (player view)) +actor-size+
                            (format nil "Train ~(~A~)" (kind-name kind))
                            (case problem
                              (:full "Queue is full")
                              (:hungry "Not enough grain")
                              (t (cost-text (kind-property +actors+ kind
                                                           :cost))))
                            problem x y))))))

(defun draw-selected-building (view x y)
  "Draw the rows for the selected building and what it is doing at X, Y."
  (let* ((building (selected-building view))
         (queue (queue building))
         (next-y (+ y +actor-row-height+)))
    (draw-row (texture-of building) +tile-width+ (kind-name (kind building)) x y)
    (if queue
        (draw-row (actor-texture (first queue) (owner building)) +actor-size+
                  (format nil "~A ~D s~[~:;  +~:*~D~]"
                          (kind-name (first queue))
                          (ceiling (training-seconds building))
                          (length (rest queue)))
                  x next-y)
        (draw-row-info
         (if (kind-property +overlays+ (kind building) :harvests)
             (format nil "Farmers working: ~D"
                     (length (workers (world view) building)))
             "Nothing to do")
         x next-y))))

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
                           (if (eq (status actor) :working)
                               (format nil "~A: ~(~A~)~[~:; ~:*~D s~]"
                                       (kind-name (kind actor))
                                       (first (task actor))
                                       (ceiling (task-seconds actor)))
                               (format nil "~A at ~{~D, ~D~}"
                                       (kind-name (kind actor))
                                       (coords actor)))
                           inner-x row-y))
        (draw-hidden-number actors hidden inner-x inner-y)
        (when (selected-building view)
          (draw-selected-building view inner-x inner-y))
        (map-buttons (lambda (action x y width height)
                       (draw-button view action x y width height))
                     view)))))

(defun draw-menu (view)
  "Draw the menu on the left side: the line to unfold the actors-menu and below it
a box describing the selected tile and one with the selected actors."
  (multiple-value-bind (x y width height) (menu-area)
    (draw-menu-background x y width height)
    ;; clip everything, that is too long for the menu
    (raylib:begin-scissor-mode x y width height)
    (raylib:draw-text (if (actors-menu-open-p view) "Actors <" "Actors >")
                      (+ x +menu-padding+) (+ y +menu-padding+)
                      +menu-font-size+ :black)
    (when (selected-tile view)
      (draw-tile-box view))
    (when (or (selected-actors view) (selected-building view))
      (draw-selection-box view))
    (draw-player-box view)
    (raylib:end-scissor-mode)
    (when (actors-menu-open-p view)
      (draw-actors-menu view))))

(defun handle-drawing (view)
  (raylib:with-drawing
    (raylib:clear-background :lightgray)
    (raylib:with-mode-2d ((camera view))
      (loop for i in (tiles-currently-visible view)
            do
               (repaint-tile view i)
               (draw-known-gold view i)
               (when (eq i (selected-tile view))
                 (raylib:draw-rectangle-lines-ex
                  (raylib:make-rectangle
                   :x (* (first (coords i)) +tile-width+)
                   :y (* (second (coords i)) +tile-height+)
                   :width +tile-width+
                   :height +tile-height+)
                  5.0 :red)))
      (draw-actors view)
      (draw-tasks view))
    (draw-compass)
    (draw-menu view)))

(defun the-world ()
  (raylib:set-config-flags 4)
  (raylib:set-target-fps 50)
  (raylib:with-window (1024 1024 "The World")
    (load-sheets)
    (let* ((world (make-world))
           (view (make-instance 'view :world world
                                      :player (first (players world)))))
      (setf +last-world+ world)
      ;; all others are controlled by the computer
      (loop for player in (rest (players world))
            do
               (add-computer world player))
      ;; start at the first actor of the player
      (center-map view (loop for actor being the hash-values of (actors world)
                             when (own-p view actor)
                               return actor))
      (loop while (not (raylib:window-should-close))
            do
               (handle-input view)
               (advance-world world (raylib:get-frame-time))
               (handle-drawing view))
      (unload-sheets))))
