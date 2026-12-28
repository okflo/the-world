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
   (player :initarg :player :accessor player
           :documentation "The player in front of the screen.")
   (camera :initform (make-camera) :initarg :camera :accessor camera)
   (selected-tile :initform nil :accessor selected-tile
                  :documentation "The selected tile or nil.")
   (selected-actors :initform nil :accessor selected-actors)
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

(defun repaint-tile (tile)
  (let ((x (* (first (coords tile)) +tile-width+))
        (y (* (second (coords tile)) +tile-height+)))
    (raylib:draw-texture (texture-of tile) x y :white)
    (when (overlay tile)
      (raylib:draw-texture (overlay-texture (overlay tile)) x y :white))))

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

(defun tile-box-actors-y ()
  "Return y of the first actor in the box describing the selected tile."
  (+ (nth-value 1 (tile-box-area))
     (tile-box-image-size)
     (* 3 +menu-padding+)))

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

(defun selection-box-height (view)
  "Return the height of the box showing the selected actors, 0 without any."
  (if (selected-actors view)
      (+ (multiple-value-call #'rows-height (selection-box-actors view))
         (* 2 +menu-padding+))
      0))

(defun tile-box-actors (view)
  "Return the standing actors to list for the selected tile, the oldest first.
The second value is the number of actors, there is no space for."
  (multiple-value-bind (x y width height) (menu-area)
    (declare (ignore x width))
    (let ((space (- (+ y height)
                    (tile-box-actors-y)
                    (selection-box-height view)
                    (* 3 +menu-padding+))))
      (limit-rows (reverse (standing-actors (world view)
                                            (coords (selected-tile view))))
                  (max 1 (floor space +actor-row-height+))))))

(defun tile-box-height (view)
  "Return the height of the box describing the selected tile."
  (+ (- (tile-box-actors-y) (nth-value 1 (tile-box-area)))
     (multiple-value-call #'rows-height (tile-box-actors view))
     +menu-padding+))

(defun selection-box-area (view)
  "Return x, y, width and height of the box showing the selected actors as values.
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
                         x (tile-box-actors-y) width))))

(defun selection-box-actor-under-pointer (view)
  "Return the actor under the mouse-pointer in the box of selected actors or nil."
  (multiple-value-bind (x y width) (selection-box-area view)
    (row-under-pointer (values (selection-box-actors view))
                       x (+ y +menu-padding+) width)))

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

(defun own-p (view actor)
  "Return true, if ACTOR belongs to the player in front of the screen."
  (eq (owner actor) (player view)))

(defun toggle-actor-selection (view actor)
  (when (own-p view actor)
    (setf (selected-actors view)
          (if (member actor (selected-actors view))
              (remove actor (selected-actors view))
              (cons actor (selected-actors view))))))

(defun select-tile (view tile)
  "Select TILE (or nothing, if it is nil). Another tile deselects all actors."
  (unless (eq tile (selected-tile view))
    (setf (selected-actors view) nil))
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
       (setf (selected-actors view) (list actor))))))

(defun send-selected-actors (view)
  "Send the selected actors to the tile under the mouse-pointer."
  (let ((tile (tile-under-pointer view)))
    (when (and tile (not (mouse-over-menu-p view)))
      (give-order view :move (mapcar #'id (selected-actors view)) (coords tile)))))

(defun handle-menu-click (view)
  "Fold or unfold the actors-menu, place an actor, select one of the tile or
center the map on a selected one."
  (let ((kind (actor-under-pointer view))
        (actor (tile-box-actor-under-pointer view))
        (selected-actor (selection-box-actor-under-pointer view)))
    (cond
      (kind
       (place-actor-on-selected-tile view kind))
      ((mouse-over-actors-menu-header-p)
       (setf (actors-menu-open-p view)
             (not (actors-menu-open-p view))))
      (actor
       (toggle-actor-selection view actor))
      (selected-actor
       (center-map view selected-actor)))))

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
  "Draw ACTOR standing on the color of its owner. Return its upper left corner."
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
        (when (owner actor)
          (raylib:draw-ellipse feet-x feet-y (* 0.5 half) (* 0.18 half)
                               (player-color (owner actor))))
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

(defun draw-menu-background (x y width height)
  (raylib:draw-rectangle x y width height
                         (raylib:make-rgba 220 220 220 240)))

(defun kind-name (kind)
  "Return the name of KIND to display, f.e. \"Dense wood\" for :dense-wood."
  (let ((name (substitute #\Space #\- (string-downcase kind))))
    (string-upcase name :end 1)))

(defun draw-actor-row (kind text x y)
  "Draw the small image of the actor KIND and TEXT beside it."
  (raylib:draw-texture-ex (actor-texture kind) (vec x y) 0.0
                          (/ +actor-row-height+ +actor-size+ 1.0)
                          :white)
  (raylib:draw-text text
                    (+ x +actor-row-height+ 10)
                    (+ y (floor (- +actor-row-height+ +menu-font-size+) 2))
                    +menu-font-size+ :black))

(defun draw-actors-menu ()
  "Draw the unfolded actors-menu to the right of the menu."
  (multiple-value-bind (x y width height) (actors-menu-area)
    (draw-menu-background x y width height)
    (loop for (kind) in +actors+
          for row-y from (+ y +menu-padding+) by +actor-row-height+
          do
             (draw-actor-row kind (kind-name kind) (+ x +menu-padding+) row-y))))

(defun draw-box (x y width height)
  (raylib:draw-rectangle x y width height :white)
  (raylib:draw-rectangle-lines-ex
   (raylib:make-rectangle :x x :y y :width width :height height)
   2.0 :darkgray))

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

(defun draw-tile-box (view)
  "Draw a box with the properties of the selected tile and its standing actors."
  (multiple-value-bind (x y width) (tile-box-area)
    (multiple-value-bind (actors hidden) (tile-box-actors view)
      (let ((tile (selected-tile view))
            (inner-x (+ x +menu-padding+))
            (inner-y (+ y +menu-padding+))
            (image-size (tile-box-image-size))
            (actors-y (tile-box-actors-y)))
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
        (raylib:draw-rectangle inner-x (- actors-y +menu-padding+)
                               (- width (* 2 +menu-padding+)) 1 :darkgray)
        ;; the actors
        (loop for actor in actors
              for row-y from actors-y by +actor-row-height+
              do
                 (when (member actor (selected-actors view))
                   (raylib:draw-rectangle (+ x 4) row-y
                                          (- width 8) +actor-row-height+
                                          (raylib:make-rgba 255 190 0 200)))
                 (draw-actor-row (kind actor) (kind-name (kind actor))
                                 inner-x row-y)
                 (when (owner actor)
                   (raylib:draw-circle (- (+ x width) 24)
                                       (+ row-y (floor +actor-row-height+ 2))
                                       7.0 (player-color (owner actor)))))
        (draw-hidden-number actors hidden inner-x actors-y)
        (when (and (null actors) (zerop hidden))
          (draw-row-info "No actors" inner-x actors-y))))))

(defun draw-selection-box (view)
  "Draw a box with the selected actors and where they currently are."
  (multiple-value-bind (x y width height) (selection-box-area view)
    (multiple-value-bind (actors hidden) (selection-box-actors view)
      (let ((inner-x (+ x +menu-padding+))
            (inner-y (+ y +menu-padding+)))
        (draw-box x y width height)
        (loop for actor in actors
              for row-y from inner-y by +actor-row-height+
              do
                 (draw-actor-row (kind actor)
                                 (format nil "~A at ~{~D, ~D~}"
                                         (kind-name (kind actor))
                                         (coords actor))
                                 inner-x row-y))
        (draw-hidden-number actors hidden inner-x inner-y)))))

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
    (when (selected-actors view)
      (draw-selection-box view))
    (raylib:end-scissor-mode)
    (when (actors-menu-open-p view)
      (draw-actors-menu))))

(defun handle-drawing (view)
  (raylib:with-drawing
    (raylib:clear-background :lightgray)
    (raylib:with-mode-2d ((camera view))
      (loop for i in (tiles-currently-visible view)
            do
               (repaint-tile i)
               (when (eq i (selected-tile view))
                 (raylib:draw-rectangle-lines-ex
                  (raylib:make-rectangle
                   :x (* (first (coords i)) +tile-width+)
                   :y (* (second (coords i)) +tile-height+)
                   :width +tile-width+
                   :height +tile-height+)
                  5.0 :red)))
      (draw-actors view))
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
