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

(defvar +views+ (make-hash-table :test 'eq)
  "Actor -> (dx dy scale), how it is currently drawn relative to its location.")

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

(defun tile-under-pointer (world)
  "Returns the tile-object, that is currently under the mouse-pointer."
  (get-tile (playfield world)
            (vec2list-floor
             (v/ (raylib:get-screen-to-world-2d
                  (raylib:get-mouse-position) (camera world))
                 256))) )

(defun tiles-currently-visible (world &optional (margin 0))
  "Return the visible tiles and MARGIN more tiles in each direction."
  (let ((left-upper
          (vec2list-floor
           (v/ (raylib:get-screen-to-world-2d
                (vec 0 0)
                (camera world))
               +tile-width+)))
        (right-bottom
          (vec2list-floor
           (v/ (raylib:get-screen-to-world-2d
                (vec (raylib:get-screen-width)
                     (raylib:get-screen-height))
                (camera world))
               +tile-width+)))
        (result))
    (loop for ix from (- (first left-upper) margin)
            to (+ (first right-bottom) margin)
          do
             (loop for iy from (- (second left-upper) margin)
                     to (+ (second right-bottom) margin)
                   do
                      (push (get-tile (playfield world) (list ix iy))
                            result)))
    (remove nil result)))

(defun actors-currently-visible (world)
  "Return a list with the list of actors of each visible, occupied tile.
Moving actors may reach into the window from the tiles around."
  (remove nil
          (mapcar (lambda (tile)
                    (get-actors world (coords tile)))
                  (tiles-currently-visible world 1))))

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

(defun mouse-over-actors-menu-p (world)
  "Return true, if the mouse-pointer is over the unfolded actors-menu."
  (and (actors-menu-open-p world)
       (multiple-value-call #'mouse-over-area-p (actors-menu-area))))

(defun mouse-over-menu-p (world)
  "Return true, if the mouse-pointer is over the menu or the unfolded actors-menu."
  (or (multiple-value-call #'mouse-over-area-p (menu-area))
      (mouse-over-actors-menu-p world)))

(defun mouse-over-actors-menu-header-p ()
  "Return true, if the mouse-pointer is over the line, that folds the actors-menu."
  (multiple-value-bind (x y width) (menu-area)
    (mouse-over-area-p x (+ y +menu-padding+) width (actors-menu-header-height))))

(defun actor-under-pointer (world)
  "Return the kind of the actor under the mouse-pointer in the actors-menu or nil."
  (when (mouse-over-actors-menu-p world)
    (let ((y (- (vy (raylib:get-mouse-position))
                (nth-value 1 (actors-menu-area))
                +menu-padding+)))
      (when (>= y 0)
        (first (nth (floor y +actor-row-height+) +actors+))))))

(defun place-actor-on-selected-tile (world kind)
  "Place a new actor of KIND on the selected tile, if there is one."
  (when (selected-tile world)
    (place-actor world kind (coords (selected-tile world)))))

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

(defun selection-box-actors (world)
  "Return the selected actors to show and the number of the others."
  (limit-rows (reverse (selected-actors world)) +selection-box-rows+))

(defun selection-box-height (world)
  "Return the height of the box showing the selected actors, 0 without any."
  (if (selected-actors world)
      (+ (multiple-value-call #'rows-height (selection-box-actors world))
         (* 2 +menu-padding+))
      0))

(defun tile-box-actors (world)
  "Return the standing actors to list for the selected tile, the oldest first.
The second value is the number of actors, there is no space for."
  (multiple-value-bind (x y width height) (menu-area)
    (declare (ignore x width))
    (let ((space (- (+ y height)
                    (tile-box-actors-y)
                    (selection-box-height world)
                    (* 3 +menu-padding+))))
      (limit-rows (reverse (standing-actors world
                                            (coords (selected-tile world))))
                  (max 1 (floor space +actor-row-height+))))))

(defun tile-box-height (world)
  "Return the height of the box describing the selected tile."
  (+ (- (tile-box-actors-y) (nth-value 1 (tile-box-area)))
     (multiple-value-call #'rows-height (tile-box-actors world))
     +menu-padding+))

(defun selection-box-area (world)
  "Return x, y, width and height of the box showing the selected actors as values.
It is below the box of the selected tile, if there is one."
  (multiple-value-bind (x y width) (tile-box-area)
    (values x
            (if (selected-tile world)
                (+ y (tile-box-height world) +menu-padding+)
                y)
            width
            (selection-box-height world))))

(defun row-under-pointer (actors x y width)
  "Return the one of ACTORS, whose row is under the mouse-pointer or nil.
The first row is at X, Y."
  (loop for actor in actors
        for row-y from y by +actor-row-height+
        when (mouse-over-area-p x row-y width +actor-row-height+)
          return actor))

(defun tile-box-actor-under-pointer (world)
  "Return the actor under the mouse-pointer in the box of the selected tile or nil."
  (when (selected-tile world)
    (multiple-value-bind (x y width) (tile-box-area)
      (declare (ignore y))
      (row-under-pointer (values (tile-box-actors world))
                         x (tile-box-actors-y) width))))

(defun selection-box-actor-under-pointer (world)
  "Return the actor under the mouse-pointer in the box of selected actors or nil."
  (multiple-value-bind (x y width) (selection-box-area world)
    (row-under-pointer (values (selection-box-actors world))
                       x (+ y +menu-padding+) width)))

(defun actor-center (actor)
  "Return x and y of the center of ACTOR, as it is drawn on the map, as values."
  (destructuring-bind (dx dy scale) (gethash actor +views+ '(0 0 1.0))
    (declare (ignore scale))
    (values (+ (* (+ (first (location actor)) 0.5) +tile-width+) dx)
            (+ (* (+ (second (location actor)) 0.5) +tile-height+) dy))))

(defun moving-actor-under-pointer (world)
  "Return the moving actor under the mouse-pointer or nil.
If there are several, it is the one, whose center is the closest."
  (let* ((pointer (raylib:get-screen-to-world-2d (raylib:get-mouse-position)
                                                 (camera world)))
         (closest nil)
         (closest-distance nil))
    (loop for actor in (moving-actors world)
          for view = (gethash actor +views+)
          when view
            do
               (multiple-value-bind (x y) (actor-center actor)
                 (let ((dx (abs (- (vx pointer) x)))
                       (dy (abs (- (vy pointer) y)))
                       ;; the images have an empty border
                       (reach (* 0.4 +actor-size+ (third view))))
                   (when (and (<= dx reach)
                              (<= dy reach)
                              (or (null closest)
                                  (< (+ dx dy) closest-distance)))
                     (setf closest actor
                           closest-distance (+ dx dy))))))
    closest))

(defun center-map (world actor)
  "Move the map, so that ACTOR is in the center of the window."
  (setf (raylib:camera2d-offset (camera world))
        (vec (/ (raylib:get-screen-width) 2)
             (/ (raylib:get-screen-height) 2)))
  (setf (raylib:camera2d-target (camera world))
        (multiple-value-call #'vec (actor-center actor))))

(defun toggle-actor-selection (world actor)
  (setf (selected-actors world)
        (if (member actor (selected-actors world))
            (remove actor (selected-actors world))
            (cons actor (selected-actors world)))))

(defun select-tile (world tile)
  "Select TILE (or nothing, if it is nil). Another tile deselects all actors."
  (unless (eq tile (selected-tile world))
    (setf (selected-actors world) nil))
  (setf (selected-tile world) tile))

(defun handle-map-click (world)
  "Select the moving actor under the mouse-pointer or else the tile.
If this actor is already selected, a second click selects the tile below."
  (let ((actor (moving-actor-under-pointer world)))
    (cond
      ((null actor)
       ;; a click outside of the map clears the selection
       (select-tile world (tile-under-pointer world)))
      ((equal (selected-actors world) (list actor))
       (setf (selected-actors world) nil)
       (select-tile world (tile-under-pointer world)))
      (t
       (setf (selected-actors world) (list actor))))))

(defun send-selected-actors (world)
  "Send the selected actors to the tile under the mouse-pointer."
  (let ((tile (tile-under-pointer world)))
    (when (and tile (not (mouse-over-menu-p world)))
      (send-actors world (selected-actors world) (coords tile)))))

(defun handle-menu-click (world)
  "Fold or unfold the actors-menu, place an actor, select one of the tile or
center the map on a selected one."
  (let ((kind (actor-under-pointer world))
        (actor (tile-box-actor-under-pointer world))
        (selected-actor (selection-box-actor-under-pointer world)))
    (cond
      (kind
       (place-actor-on-selected-tile world kind))
      ((mouse-over-actors-menu-header-p)
       (setf (actors-menu-open-p world)
             (not (actors-menu-open-p world))))
      (actor
       (toggle-actor-selection world actor))
      (selected-actor
       (center-map world selected-actor)))))

(defun handle-input (world)
  (let ((wheel (raylib:get-mouse-wheel-move))
        scale)
    ;; keys
    (case (raylib:get-key-pressed)
      (:key-s
       (save-map (field (playfield world))
                 "/home/okflo/the-world.map"))
      (:key-zero
       (change-selected-tile world :water))
      (:key-one
       (change-selected-tile world :mountain))
      (:key-two
       (change-selected-tile world :hills))
      (:key-three
       (change-selected-tile world :desert))
      (:key-four
       (change-selected-tile world :light-wood))
      (:key-five
       (change-selected-tile world :dense-wood))
      (:key-six
       (change-selected-tile world :meadow))
      (:key-m
       (send-selected-actors world))
      (:key-t
       (print
        (mapcar (lambda (x)
                  (coords x)) (tiles-currently-visible world)))))
    ;; wheel
    (when (/= wheel 0 )
      (let ((mouse-world-pos
              (raylib:get-screen-to-world-2d (raylib:get-mouse-position)
                                             (camera world))))
        (setf (raylib:camera2d-offset (camera world))
              (raylib:get-mouse-position))
        (setf (raylib:camera2d-target (camera world))
              mouse-world-pos)
        (setf scale (* wheel 0.05))
        (setf (raylib:camera2d-zoom (camera world))
              (clamp (+ (raylib:camera2d-zoom (camera world)) scale) 0.1 3.0))))
    ;; mouse-button-middle
    (when (or (and (mouse-button-down-p :mouse-button-middle)
                   (not (mouse-over-menu-p world)))
              (raylib:is-key-down :key-space))
      (let ((delta (raylib:get-mouse-delta)))
        (setf delta (v* delta (/ -1 (raylib:camera2d-zoom (camera world)))))
        (setf (raylib:camera2d-target (camera world))
              (v+ (raylib:camera2d-target (camera world))
                  delta))))
    ;; mouse-button-right
    (when (mouse-button-pressed-p :mouse-button-right)
      (send-selected-actors world))
    ;; mouse-botton-left
    (cond
      ;; clicks on the menu don't reach the map
      ((mouse-over-menu-p world)
       (when (mouse-button-pressed-p :mouse-button-left)
         (handle-menu-click world)))
      ((mouse-button-pressed-p :mouse-button-left)
       (handle-map-click world)))))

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

(defun update-view (actor dx dy scale)
  "Let the view of ACTOR glide towards DX, DY and SCALE and return it.
So nothing jumps, if actors come to a tile or leave it."
  (let ((view (gethash actor +views+))
        (ratio (- 1 (exp (* -8 (raylib:get-frame-time))))))
    (setf (gethash actor +views+)
          (if view
              (mapcar (lambda (from to) (+ from (* ratio (- to from))))
                      view (list dx dy scale))
              (list dx dy scale)))))

(defun draw-actor (actor selected-p view)
  (destructuring-bind (dx dy scale) view
    (let* ((center-x (+ (* (+ (first (location actor)) 0.5) +tile-width+) dx))
           (center-y (+ (* (+ (second (location actor)) 0.5) +tile-height+) dy))
           (half (* scale +actor-size+ 0.5)))
      (when selected-p
        (raylib:draw-ellipse (round center-x) (round (+ center-y (* 0.85 half)))
                             (* 0.9 half) (* 0.35 half)
                             (raylib:make-rgba 255 190 0 200)))
      (raylib:draw-texture-ex (texture-of actor)
                              (vec (- center-x half) (- center-y half))
                              0.0 (float scale 1.0) :white)
      ;; the upper left corner
      (values (- center-x half) (- center-y half)))))

(defun draw-actor-stack (world actors center-dx center-dy scale)
  "Draw ACTORS of the same kind and location as stack of shifted images.
If there is more than one, their number is shown on the topmost image."
  (let* ((count (length actors))
         (middle (/ (stack-shift count) 2)))
    (loop for (actor . more) on actors
          for i from 0
          for shift = (* scale (- (* +actor-stack-step+
                                     (min i (1- +actor-stack-max+)))
                                  middle))
          for view = (update-view actor (+ center-dx shift) (+ center-dy shift)
                                  scale)
          do
             (cond
               ((null more)
                (multiple-value-bind (x y)
                    (draw-actor actor
                                ;; the topmost stands for all not drawn ones
                                (intersection
                                 (nthcdr (1- (min count +actor-stack-max+))
                                         actors)
                                 (selected-actors world))
                                view)
                  (when (> count 1)
                    (draw-actor-count count x y scale))))
               ((< i (1- +actor-stack-max+))
                (draw-actor actor (member actor (selected-actors world))
                            view))))))

(defun draw-actors-at-location (world actors)
  "Draw ACTORS, which are all at the same location.
Different kinds are spread in a grid over a tile, the same kinds are stacked."
  (let* ((stacks (group-by #'kind actors))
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
             (draw-actor-stack world stack
                               (* (+ column 1/2 (/ in-row -2)) cell-width)
                               (* (+ row 1/2 (/ rows -2)) cell-height)
                               scale))))

(defun draw-actors (world)
  "Draw all visible actors."
  (loop for actors in (actors-currently-visible world)
        do
           ;; the latest actor comes first, so draw it last
           (loop for group in (group-by #'location (reverse actors))
                 do
                    (draw-actors-at-location world group))))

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

(defun draw-tile-box (world)
  "Draw a box with the properties of the selected tile and its standing actors."
  (multiple-value-bind (x y width) (tile-box-area)
    (multiple-value-bind (actors hidden) (tile-box-actors world)
      (let ((tile (selected-tile world))
            (inner-x (+ x +menu-padding+))
            (inner-y (+ y +menu-padding+))
            (image-size (tile-box-image-size))
            (actors-y (tile-box-actors-y)))
        (draw-box x y width (tile-box-height world))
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
                 (when (member actor (selected-actors world))
                   (raylib:draw-rectangle (+ x 4) row-y
                                          (- width 8) +actor-row-height+
                                          (raylib:make-rgba 255 190 0 200)))
                 (draw-actor-row (kind actor) (kind-name (kind actor))
                                 inner-x row-y))
        (draw-hidden-number actors hidden inner-x actors-y)
        (when (and (null actors) (zerop hidden))
          (draw-row-info "No actors" inner-x actors-y))))))

(defun draw-selection-box (world)
  "Draw a box with the selected actors and where they currently are."
  (multiple-value-bind (x y width height) (selection-box-area world)
    (multiple-value-bind (actors hidden) (selection-box-actors world)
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

(defun draw-menu (world)
  "Draw the menu on the left side: the line to unfold the actors-menu and below it
a box describing the selected tile and one with the selected actors."
  (multiple-value-bind (x y width height) (menu-area)
    (draw-menu-background x y width height)
    ;; clip everything, that is too long for the menu
    (raylib:begin-scissor-mode x y width height)
    (raylib:draw-text (if (actors-menu-open-p world) "Actors <" "Actors >")
                      (+ x +menu-padding+) (+ y +menu-padding+)
                      +menu-font-size+ :black)
    (when (selected-tile world)
      (draw-tile-box world))
    (when (selected-actors world)
      (draw-selection-box world))
    (raylib:end-scissor-mode)
    (when (actors-menu-open-p world)
      (draw-actors-menu))))

(defun handle-drawing (world)
  (raylib:with-drawing
    (raylib:clear-background :lightgray)
    (raylib:with-mode-2d ((camera world))
      (loop for i in (tiles-currently-visible world)
            do
               (repaint-tile i)
               (when (eq i (selected-tile world))
                 (raylib:draw-rectangle-lines-ex
                  (raylib:make-rectangle
                   :x (* (first (coords i)) +tile-width+)
                   :y (* (second (coords i)) +tile-height+)
                   :width +tile-width+
                   :height +tile-height+)
                  5.0 :red)))
      (draw-actors world))
    (draw-compass)
    (draw-menu world)))

(defun the-world ()
  (clrhash +views+)
  (raylib:set-config-flags 4)
  (raylib:set-target-fps 50)
  (raylib:with-window (1024 1024 "The World")
    (load-sheets)
    (let ((world (make-world (make-camera))))
      (place-actor world :wizard '(2 2))
      (setf +last-world+ world)
      (loop while (not (raylib:window-should-close))
            do
               (handle-input world)
               (handle-calcs world (raylib:get-frame-time))
               (handle-drawing world))
      (unload-sheets))))
