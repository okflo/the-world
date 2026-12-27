
(in-package :the-world)

(defparameter +tiles+
  '((:mountain) (:hills) (:desert) (:light-wood) (:dense-wood)
    (:meadow) (:water) (:stoney-plain) (:swamp) (:village) (:city) (:seamonster)
    (:unknown)))

(defconstant +tile-width+ 256)
(defconstant +tile-height+ 256)

(defparameter +overlays+
  '((mine) (factory) (barracks) (sawmill) (wizards-tower) (farm) (harbour)))

(defclass world-object ()
  ((kind :initarg :kind :accessor kind
         :documentation "Kind of world-object as symbol: , f.e. water, woods, etc.")
   (coords :initarg :coords :accessor coords :initform (list 0 0)
           :documentation "Coordinates x,y as list and in integers.")
   (texture :initarg :texture :accessor texture
            :documentation "Binding to the image as texture of the world-object.")))

(defclass tile (world-object)
  ((overlay :initform nil :initarg :overlay :accessor overlay
            :documentation "Points to a overlay, like a harbour, mine, etc or is nil.")))

(defclass playfield ()
  ((size :initarg :size :accessor size
         :initform (list 100 100))
   (field :initarg :field :accessor field
          :initform (make-array '(100 100)))
   (arena :initarg :arena :accessor arena
          :initform (make-array '(100 100) :initial-element nil))))

(defun make-tile (kind coords &optional overlay)
  (make-instance 'tile
                 :kind kind
                 :coords coords
                 :texture (second (assoc kind +tiles+))
                 :overlay overlay))

(defun change-tile (tile new-kind)
  (setf (kind tile) new-kind)
  (setf (texture tile)
        (second (assoc new-kind +tiles+))))

(defun change-selected-tiles (world new-kind)
  (loop for i in (selected-tiles world)
        do
           (change-tile i new-kind)))

(defparameter +unknown-tile+
  nil)

(defmethod get-tile ((pf playfield) coords)
  (if (and (>= (first coords) 0)
           (>= (second coords) 0)
           (< (first coords) (first (size pf)))
           (< (second coords) (second (size pf))))
      (aref (field pf) (first coords) (second coords))
      +unknown-tile+))

(defun repaint-tile (tile)
  (raylib:draw-texture
   (texture tile)
   (* (first (coords tile)) +tile-width+)
   (* (second (coords tile)) +tile-height+)
   :white)
  (when (overlay tile)
    (raylib:draw-texture
     (second (assoc (overlay tile) +overlays+))
     (* (first (coords tile)) +tile-width+)
     (* (second (coords tile)) +tile-height+) :white)))

(defun tile-under-pointer (world)
  "Returns the tile-object, that is currently under the mouse-pointer."
  (get-tile (playfield world)
            (vec2list-floor
             (v/ (raylib:get-screen-to-world-2d
                  (raylib:get-mouse-position) (camera world))
                 256))) )

(defun tiles-currently-visible (world)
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
    (loop for ix from (first left-upper) to (first right-bottom)
          do
             (loop for iy from (second left-upper) to (second right-bottom)
                   do
                      (push (get-tile (playfield world) (list ix iy))
                            result)))
    (remove nil result)))

(defun generate-random-map (size)
  (let ((playfield (make-array size)))
    (loop for ix from 0 to (1- (first size))
          do
             (loop for iy from 0 to (1- (second size))
                   do
                      (setf
                       (aref playfield ix iy)
                       (make-tile (first (nth (random (length +tiles+))
                                              +tiles+))
                                  (list ix iy)))))
    playfield))

(defun generate-map (size &key (cities 3) (villages 10))
  "Generates a playfield of SIZE (width height).
CITIES and VILLAGES are the maximum numbers per continent."
  (let ((playfield (make-array size))
        (genmap (map-generation:generate-map (first size) (second size)
                                             :islands 20
                                             :cities cities
                                             :villages villages)))
    (loop for ix from 0 to (1- (first size))
          do
             (loop for iy from 0 to (1- (second size))
                   do
                      (setf
                       (aref playfield ix iy)
                       (make-tile (map-generation:tile-kind (aref genmap ix iy))
                                  (list ix iy)))))
    playfield))

(defun load-map (filename size)
  (let ((field (make-array size))
        (input (with-open-file (f filename :direction :input)
                 (read f))))
    (loop for i in input
          do
             (setf (aref field (second i) (third i))
                   (make-tile (first i) (list (second i) (third i))
                              (fourth i))))
    field))

(defun save-map (map filename)
  (let ((output nil))
    (loop for ix from 0 to (1- (first (array-dimensions map)))
          do
             (loop for iy from 0 to (1- (second (array-dimensions map)))
                   for tile = (aref map ix iy)
                   do
                      (push (list (kind tile)
                                  (first (coords tile))
                                  (second (coords tile))
                                  (overlay tile))
                            output)))
    (with-open-file (f filename :direction :output :if-exists :supersede)
      (print output f))))

(defparameter +actors+
  '((wizard) (elf) (orc) (swordsman) (farmer) (paper-ship) (swan)
    (goose) (colibri) (dragon) (amazon) (ship)))

(defclass actor (world-object)
  ((id :initarg :id :accessor id
       :documentation "Distinct id of an actor.")
   (status :initarg :status :accessor status
           :documentation "The status of an actor: idle, moving, fighting.")))

(defun place-actor (world kind coords)
  (push
   (make-instance 'actor
                  :kind kind
                  :coords coords
                  :texture (second (assoc kind +actors+))) 
   (aref (arena (playfield world)) (first coords) (second coords))))

(defun get-actors (world coords)
  "Returns a list of actors at coords."
  (aref (arena (playfield world)) (first coords) (second coords)))

(defun actors-currently-visible (world)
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
    (loop for ix from (first left-upper) to (first right-bottom)
          do
             (loop for iy from (second left-upper) to (second right-bottom)
                   do
                      (push (get-actors world (list ix iy))
                            result)))
    (remove nil result)))
