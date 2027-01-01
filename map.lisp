
(in-package :the-world)

;;; The definitions of all kinds. The order has to be the same as in the
;;; according sheet. The textures are not part of the model, see TEXTURE-OF.

(defparameter +tiles+
  '((:mountain     :cost 4   :resources (:stone 1000 :gold 900)
                             :chances (:gold 0.3))
    (:hills        :cost 2   :resources (:stone 400 :wood 250 :gold 450)
                             :chances (:gold 0.15))
    (:desert       :cost 1.5 :resources (:stone 100 :gold 300)
                             :chances (:gold 0.05))
    (:light-wood   :cost 1.5 :resources (:wood 2000))
    (:dense-wood   :cost 2.5 :resources (:wood 4500))
    (:meadow       :cost 1   :resources (:grain 200 :wood 100))
    (:water        :cost 1)
    (:stony-plain  :cost 1.5 :resources (:stone 500 :gold 300)
                             :chances (:gold 0.1))
    (:swamp        :cost 3   :resources (:wood 500))
    (:village      :cost 1)
    (:city         :cost 1)
    (:seamonster   :cost 1)
    (:unknown      :cost 1))
  "All kinds of tiles with their properties:
:COST       factor for the time needed to move through the tile, 1 is normal.
:RESOURCES  average initial amounts, see +RESOURCE-VARIATION+.
:CHANCES    probability of resources, that are not on every tile of this kind.")

(defun kind-property (definitions kind property &optional default)
  "Return PROPERTY of KIND in DEFINITIONS (f.e. +TILES+) or DEFAULT."
  (getf (rest (assoc kind definitions)) property default))

(defun tile-cost (tile)
  "Return the factor for the time needed to move through TILE."
  (kind-property +tiles+ (kind tile) :cost 1))

(defconstant +tile-width+ 256)
(defconstant +tile-height+ 256)

;; The order has to be the same as in the sheet of the overlays.
(defparameter +overlays+
  '((:mine :cost (:wood 100) :seconds 20 :life 800
           :needs (:farm)
           :ground (:mountain :hills :desert :stony-plain)
           :harvests (:stone 40 :gold 10)
           :trains (:dwarf))
    (:factory)
    (:barracks :cost (:wood 200 :stone 100) :seconds 30 :life 1500
               :needs (:farm :mine :sawmill)
               :ground (:meadow :hills :desert :stony-plain)
               :trains (:elf :amazon :orc :swordsman))
    (:sawmill :cost (:wood 50 :stone 20) :seconds 15 :life 600
              :needs (:farm)
              :ground (:light-wood :dense-wood)
              :harvests (:wood 60))
    (:wizards-tower :cost (:stone 150 :gold 50) :seconds 40 :life 1000
                    :ground (:meadow :hills :desert :stony-plain)
                    :needs (:barracks)
                    :trains (:wizard))
    (:farm :cost (:wood 60) :seconds 15 :life 600
           :ground (:meadow)
           :harvests (:grain 60)
           :grows (:grain 40)
           :trains (:farmer))
    (:harbour :cost (:wood 150 :stone 50) :seconds 25 :life 1000
              :ground (:meadow :desert :light-wood :dense-wood :stony-plain
                       :swamp :village :city)
              :beside (:sea)
              :admits (:sea)
              :trains (:ship :paper-ship))
    (:defence-tower :cost (:wood 100 :stone 150) :seconds 35 :life 1200
                    :ground (:meadow :hills :desert :stony-plain)
                    :needs (:barracks)
                    :sight 7
                    :attacks (:catapult :ballista)
                    :alert-seconds 15)
    ;; it is left over by exhausted buildings and belongs to nobody
    (:garbage :seconds 180 :clearing-cost (:wood 150 :stone 100))
    (:eyrie :cost (:wood 400 :stone 500 :gold 150) :seconds 60 :life 1800
            :ground (:mountain)
            :needs (:wizards-tower)
            :trains (:dragon))
    (:honey-tree :cost (:wood 200 :stone 50 :grain 150) :seconds 45 :life 900
                 :ground (:dense-wood)
                 :needs (:barracks :wizards-tower)
                 :trains (:colibri))
    (:trading-outpost :cost (:wood 150 :stone 50 :gold 50) :seconds 30 :life 800
                      :ground (:meadow :hills :desert :light-wood :dense-wood :stony-plain
                               :swamp :village :city)
                      :near-home 10
                      :trains (:caravan)))
  "All kinds of buildings with their properties:
:COST     resources needed to build it. Without, it can't be built.
:SECONDS  time one actor needs to build it, or to clear it up.
:CLEARING-COST  resources needed to clear it up, see CLEAR-UP.
:GROUND   list of the kinds of tiles, it can be built on.
:BESIDE   list of names of +TERRAINS+ and/or kinds of tiles: one of the four
          neighbours has to be one of them.
:NEAR-HOME  how many tiles it may be away from the oldest building of the player.
:NEEDS    what the player must have, before it can be built: finished buildings
          and resources, that have been harvested at least once.
:ADMITS   list like :BESIDE: the owner's actors, that can move there, can enter
          the tile of the finished building as well.
:SIGHT    how far it sees in tiles, +SIGHT-DISTANCE+ if missing.
:ATTACKS  list of names of +ATTACKS+, the finished building uses all of them by
          itself against hostile actors in reach.
:ALERT-SECONDS  how long an enemy has to be in reach, before the first shot.
:TRAINS   list of the kinds of actors, that can be trained there.
:HARVESTS what each actor working there harvests per minute. If there are several
          resources, it is one at a time: the chosen one, else the first one left.
:GROWS    how much the resources of the tile grow per minute.
:LIFE     damage, it endures, until it is destroyed.")

(defclass world-object ()
  ((kind :initarg :kind :accessor kind
         :documentation "Kind of world-object as keyword, f.e. :water, :hills, etc.")
   (coords :initarg :coords :accessor coords :initform (list 0 0)
           :documentation "Coordinates x,y as list and in integers.")))

(defclass mortal (world-object)
  ((life :accessor life
         :documentation "How much it still endures, see attacks.lisp.")
   (attacks-made :initform 0 :accessor attacks-made
                 :documentation "How often it has attacked.")
   (seen-from :initform nil :accessor seen-from
              :documentation "Coords, where it has looked around last."))
  (:documentation "Something, that can be attacked."))

(defclass building (mortal)
  ((owner :initform nil :initarg :owner :accessor owner
          :documentation "The player, who owns the building, or nil.")
   (seconds-left :initform 0 :initarg :seconds-left :accessor seconds-left
                 :documentation "Time still needed to build it, 0 if finished.")
   (unpaid-p :initform nil :accessor unpaid-p
             :documentation "True, if its owner couldn't pay for it yet, so that nobody can go on.")
   (queue :initform nil :accessor queue
          :documentation "List of the kinds of actors to train, the current one first.")
   (training-seconds :initform 0 :accessor training-seconds
                     :documentation "Time still needed for the first of QUEUE.")
   (target-coords :initform nil :accessor target-coords
                  :documentation "The coords, where newly trained actors go to, or nil.")
   (recharging :initform nil :accessor recharging
               :documentation "Plist: attack -> seconds until it is possible again.")
   (alertness :initform 0 :accessor alertness
              :documentation "For how many seconds enemies have been in reach, up to :ALERT-SECONDS.
It falls again, when they are gone.")
   (product :initform nil :accessor product
            :documentation "The resource, the owner has chosen to harvest here, or
nil, see CURRENT-PRODUCT.")
   (seen-by :initform nil :accessor seen-by
            :documentation "List of the other players, who have seen it."))
  (:documentation "Something built on a tile, its kind is one of +OVERLAYS+."))

(defun finished-p (building)
  "Return true, if BUILDING is completely built."
  (<= (seconds-left building) 0))

(defclass tile (world-object)
  ((overlay :initform nil :initarg :overlay :accessor overlay
            :documentation "The building on the tile or nil.")
   (height :initform nil :initarg :height :accessor height
           :documentation "Height from 0 (lowest) to 1 or nil, if unknown.")
   (resources :initform nil :initarg :resources :accessor resources
              :documentation "Plist of the amounts of resources.")))

(defclass playfield ()
  ((size :initarg :size :accessor size
         :initform (list 100 100))
   (field :initarg :field :accessor field
          :initform (make-array '(100 100)))
   (arena :initarg :arena :accessor arena
          :initform (make-array '(100 100) :initial-element nil))))

(defun initial-resources (kind chance)
  "Return random resources for a tile of KIND, CHANCE is the source of them."
  (vary-resources (kind-property +tiles+ kind :resources)
                  (kind-property +tiles+ kind :chances)
                  chance))

(defun make-tile (kind coords height &optional overlay resources)
  "Return a new tile. OVERLAY is the kind of a finished building on it or nil."
  (make-instance 'tile
                 :kind kind
                 :coords coords
                 :height height
                 :overlay (when overlay
                            (make-instance 'building :kind overlay
                                                      :coords coords))
                 :resources resources))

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

(defun change-tile (tile new-kind chance)
  "Change TILE to NEW-KIND with new random resources from CHANCE."
  (setf (kind tile) new-kind
        (resources tile) (initial-resources new-kind chance)))

(defparameter +unknown-tile+
  nil)

(defmethod get-tile ((pf playfield) coords)
  "Return the tile at COORDS or nil, if they are outside of the map."
  (if (and (>= (first coords) 0)
           (>= (second coords) 0)
           (< (first coords) (first (size pf)))
           (< (second coords) (second (size pf))))
      (aref (field pf) (first coords) (second coords))
      +unknown-tile+))

(defun generate-map (size &key (cities 3) (villages 10) (seed (random-seed)))
  "Generates a playfield of SIZE (width height).
CITIES and VILLAGES are the maximum numbers per continent. The same SEED (an
integer) results in the same map with the same resources, without it is a random one."
  (let ((playfield (make-array size))
        (chance (make-chance seed))
        (genmap (map-generation:generate-map (first size) (second size)
                       :islands 20
                       :cities cities
                       :villages villages
                       :seed seed)))
    (loop for ix from 0 to (1- (first size))
          do
             (loop for iy from 0 to (1- (second size))
                   do
                      (setf
                       (aref playfield ix iy)
                       (let ((kind (map-generation:tile-kind (aref genmap ix iy))))
                         (make-tile kind
                                    (list ix iy)
                                    (map-generation:tile-height (aref genmap ix iy))
                                    nil
                                    (initial-resources kind chance))))))
    playfield))
