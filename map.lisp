
(in-package :the-world)

;;; The definitions of all kinds. The order has to be the same as in the
;;; according sheet. The textures are not part of the model, see TEXTURE-OF.

(defparameter +tiles+
  '((:mountain :cost 4)
    (:hills :cost 2)
    (:desert :cost 1.5)
    (:light-wood :cost 1.5)
    (:dense-wood :cost 2.5)
    (:meadow :cost 1)
    (:water :cost 1)
    (:stoney-plain :cost 1.5)
    (:swamp :cost 3)
    (:village :cost 1)
    (:city :cost 1)
    (:seamonster :cost 1)
    (:unknown :cost 1))
  "All kinds of tiles with their properties:
:COST  factor for the time needed to move through the tile, 1 is normal.")

(defun kind-property (definitions kind property &optional default)
  "Return PROPERTY of KIND in DEFINITIONS (f.e. +TILES+) or DEFAULT."
  (getf (rest (assoc kind definitions)) property default))

(defun tile-cost (tile)
  "Return the factor for the time needed to move through TILE."
  (kind-property +tiles+ (kind tile) :cost 1))

(defconstant +tile-width+ 256)
(defconstant +tile-height+ 256)

(defparameter +overlays+
  '((:mine) (:factory) (:barracks) (:sawmill) (:wizards-tower) (:farm) (:harbour)))

(defclass world-object ()
  ((kind :initarg :kind :accessor kind
         :documentation "Kind of world-object as keyword, f.e. :water, :hills, etc.")
   (coords :initarg :coords :accessor coords :initform (list 0 0)
           :documentation "Coordinates x,y as list and in integers.")))

(defclass tile (world-object)
  ((overlay :initform nil :initarg :overlay :accessor overlay
            :documentation "Kind of the overlay as keyword, f.e. :harbour, :mine, etc. or nil.")
   (height :initform nil :initarg :height :accessor height
           :documentation "Height from 0 (lowest) to 1 or nil, if unknown.")))

(defclass playfield ()
  ((size :initarg :size :accessor size
         :initform (list 100 100))
   (field :initarg :field :accessor field
          :initform (make-array '(100 100)))
   (arena :initarg :arena :accessor arena
          :initform (make-array '(100 100) :initial-element nil))))

(defun make-tile (kind coords height &optional overlay)
  (make-instance 'tile
                 :kind kind
                 :coords coords
                 :height height
                 :overlay overlay))

(defparameter +highest-feet+ 10000
  "Feet above the sea of the height 1.")
(defparameter +deepest-feet+ 10000
  "Feet below the sea of the height 0.")

(defun height-in-feet (tile)
  "Return the height of TILE in feet, rounded to tens, or nil, if unknown.
It is negative below the level of the sea."
  (when (height tile)
    (let* ((sea-level map-generation:*sea-level*)
           (difference (- (height tile) sea-level)))
      (* 10 (round (if (plusp difference)
                       (* +highest-feet+ (/ difference (- 1 sea-level)))
                       (* +deepest-feet+ (/ difference sea-level)))
                   10)))))

(defun change-tile (tile new-kind)
  (setf (kind tile) new-kind))

(defun change-selected-tile (world new-kind)
  (when (selected-tile world)
    (change-tile (selected-tile world) new-kind)))

(defparameter +unknown-tile+
  nil)

(defmethod get-tile ((pf playfield) coords)
  (if (and (>= (first coords) 0)
           (>= (second coords) 0)
           (< (first coords) (first (size pf)))
           (< (second coords) (second (size pf))))
      (aref (field pf) (first coords) (second coords))
      +unknown-tile+))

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
                                  (list ix iy)
                                  (map-generation:tile-height (aref genmap ix iy))))))
    playfield))

(defun load-map (filename size)
  (let ((field (make-array size))
        (input (with-open-file (f filename :direction :input)
                 (read f))))
    (loop for i in input
          do
             (setf (aref field (second i) (third i))
                   ;; maps saved by older versions don't contain the height
                   (make-tile (first i) (list (second i) (third i))
                              (fifth i) (fourth i))))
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
                                  (overlay tile)
                                  (height tile))
                            output)))
    (with-open-file (f filename :direction :output :if-exists :supersede)
      (print output f))))
