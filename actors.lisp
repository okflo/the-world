(in-package :the-world)

;;; The actors: their kinds, where and how fast they move.

(defparameter +terrains+
  '((:land :meadow :hills :desert :light-wood :dense-wood :stony-plain :swamp
     :village :city)
    (:sea :water :seamonster))
  "Named sets of kinds of tiles, to be used as :TERRAIN in +ACTORS+.")

;; The order has to be the same as in the sheet of the actors.
(defparameter +actors+
  '((:wizard     :weight 8 :seconds-per-tile 2.5 :terrain (:land :mountain) :life 50
                 :attacks (:lightning :frost :fireball :heal :staff)
                 :cost (:grain 40 :gold 30) :training-seconds 30 :eats 2)
    (:elf        :weight 7 :seconds-per-tile 1.5 :sight 6 :terrain (:land) :life 60
                 :attacks (:bow :dagger)
                 :cost (:grain 40 :gold 20) :training-seconds 25 :eats 2)
    (:orc        :weight 14 :seconds-per-tile 2.0 :terrain (:land :mountain) :life 140
                 :attacks (:axe)
                 :cost (:grain 50) :training-seconds 20 :eats 2)
    (:swordsman  :weight 10 :seconds-per-tile 2.0 :terrain (:land) :life 100
                 :attacks (:sword)
                 :cost (:grain 40) :training-seconds 15 :eats 2)
    (:farmer     :weight 8 :seconds-per-tile 2.5 :terrain (:land :mountain) :life 40
                 :attacks (:pitchfork)
                 :tasks (:search :build :harvest :gather :repair :clear)
                 :cost (:grain 50) :training-seconds 20)
    (:paper-ship :weight 5 :capacity 15 :tasks (:anchor)
                 :seconds-per-tile 2.0 :terrain (:sea)
                 :cost (:wood 20) :training-seconds 8)
    (:swan       :weight 2 :seconds-per-tile 1.5 :sight 7 :terrain (:sea :meadow))
    (:goose      :weight 1 :seconds-per-tile 0.8 :sight 8 :terrain :any)
    (:colibri    :weight 1 :seconds-per-tile 0.6 :sight 7 :terrain :any)
    (:dragon     :weight 500 :seconds-per-tile 0.5 :sight 8 :terrain :any :life 400
                 :attacks (:fire-breath :claws)
                 :cost (:grain 200 :gold 300) :training-seconds 120 :eats 8)
    (:amazon     :weight 7 :seconds-per-tile 1.5 :terrain (:land) :life 70
                 :attacks (:crossbow :dagger)
                 :cost (:grain 40 :gold 10) :training-seconds 20 :eats 2)
    (:ship       :weight 2000 :capacity 100 :tasks (:anchor)
                 :seconds-per-tile 1.0 :sight 7 :terrain (:sea) :life 250
                 :attacks (:cannon)
                 :cost (:wood 150 :stone 50) :training-seconds 30))
  "All kinds of actors with their properties:
:SECONDS-PER-TILE  time needed to move through a normal tile (:COST 1).
:TERRAIN           list of names of +TERRAINS+ and/or kinds of tiles, the actor
                   is allowed to enter. :ANY is for flying actors: they may
                   enter every tile and aren't slowed down by its :COST.
:TASKS             list of names of +TASKS+, the actor is able to do.
:SIGHT             how far it sees in tiles, +SIGHT-DISTANCE+ if missing.
:WEIGHT            how heavy it is. Without, it can't be carried by ships.
:CAPACITY          the weight, it can carry. Only ships have it, see ships.lisp.
:COST              resources needed to train the actor in a building.
:TRAINING-SECONDS  time needed for it.
:EATS              grain needed per minute. Without, the actor needs none.
:LIFE              damage, the actor endures, 10 if missing.
:ATTACKS           list of names of +ATTACKS+, the preferred one first.")

(defclass actor (mortal)
  ((id :initarg :id :accessor id
       :documentation "Distinct id of an actor.")
   (owner :initform nil :initarg :owner :accessor owner
          :documentation "The player, who owns the actor, or nil.")
   (status :initform :idle :initarg :status :accessor status
           :documentation "The status of an actor: :idle, :moving, :working, :fighting.")
   (location :initarg :location :accessor location
             :documentation "Exact position x,y in tiles, see movement.lisp.")
   (previous-location :initarg :location :accessor previous-location
                      :documentation "LOCATION one step of time before.")
   (way :initform nil :accessor way
        :documentation "List of the coords, the actor still has to pass.")
   ;; ships, see ships.lisp
   (passengers :initform nil :accessor passengers
               :documentation "The actors on board. They aren't in the world.")
   (anchored-p :initform nil :accessor anchored-p
               :documentation "True, if the ship can be entered and left.")
   (carrier :initform nil :accessor carrier
            :documentation "The ship, the actor is on board of, or nil.")
   (group-pace :initform nil :accessor group-pace
               :documentation "While it is on the way together with others: list of the
seconds per tile and true, if flying ones are slowed down by the ground like the
others. Otherwise nil, see MOVE-TOGETHER.")
   (task :initform nil :accessor task
         :documentation "List of name, coords and arguments, see tasks.lisp, or nil.")
   (task-seconds :initform 0 :accessor task-seconds
                 :documentation "Time still needed for the task.")
   ;; fighting, see attacks.lisp
   (target :initform nil :accessor target
           :documentation "The actor or building to attack or nil.")
   (next-target :initform nil :accessor next-target
                :documentation "The building to attack after TARGET or nil.")
   (ordered-p :initform nil :accessor ordered-p
              :documentation "True, if the player has ordered to attack TARGET.")
   (post :initform nil :accessor post
         :documentation "Coords, where the actor began to fight without an order and where it
goes back to, or nil.")
   (given-up :initform nil :accessor given-up
             :documentation "List of the WHEREABOUTS of enemies, it couldn't get at. As long
as they stay there, it doesn't try again by itself.")
   (chosen-attack :initform nil :accessor chosen-attack
                  :documentation "The attack to use, if possible, or nil.")
   (chased-to :initform nil :accessor chased-to
              :documentation "Coords of TARGET, when its way was found, or POST on the way back.")
   (busy-seconds :initform 0 :accessor busy-seconds
                 :documentation "Time until the next attack is possible.")
   (recharging :initform nil :accessor recharging
               :documentation "Plist: attack, time until it is possible again.")
   (last-attack :initform nil :accessor last-attack
                :documentation "The attack used most recently.")
   (last-place :initform nil :accessor last-place
               :documentation "The position in tiles, it was used for.")
   (slowness :initform 1 :accessor slowness
             :documentation "Factor for the time to move and to attack.")
   (slow-seconds :initform 0 :accessor slow-seconds
                 :documentation "Time until SLOWNESS is 1 again.")))

(defun actor-seconds-per-tile (actor)
  "Return the seconds ACTOR needs to move through a normal tile."
  (or (first (group-pace actor))
      (kind-property +actors+ (kind actor) :seconds-per-tile)))

(defun actor-terrain (actor)
  "Return the terrain, ACTOR is allowed to enter, see +TERRAINS+."
  (kind-property +actors+ (kind actor) :terrain))

(defun flying-p (actor)
  "Return true, if ACTOR can fly, so that it may enter every tile."
  (eq (actor-terrain actor) :any))

(defun terrain-includes-p (terrain kind)
  "Return true, if TERRAIN, a list of names of +TERRAINS+ and/or kinds of tiles,
includes KIND."
  (loop for name in terrain
          thereis (or (eq name kind)
                      (member kind (rest (assoc name +terrains+))))))

(defun admitted-p (actor building)
  "Return true, if BUILDING lets ACTOR in, that couldn't enter the tile otherwise."
  (and building
       (finished-p building)
       (eq (owner building) (owner actor))
       (intersection (kind-property +overlays+ (kind building) :admits)
                     (actor-terrain actor))))

(defun can-enter-p (actor tile)
  "Return true, if ACTOR is allowed to move to TILE."
  (or (flying-p actor)
      (terrain-includes-p (actor-terrain actor) (kind tile))
      (admitted-p actor (overlay tile))))

(defun appetite (actor)
  "Return, how much grain ACTOR eats per minute."
  (kind-property +actors+ (kind actor) :eats 0))

(defun starving-p (actor)
  "Return true, if ACTOR has to eat, but its owner has no grain left."
  (and (owner actor)
       (hungry-p (owner actor))
       (plusp (appetite actor))))

(defun seconds-to-cross (actor tile)
  "Return the seconds ACTOR needs to move through TILE.
Starving actors need twice as long, a spell may slow them down as well."
  (* (actor-seconds-per-tile actor)
     (if (starving-p actor) 2 1)
     (slowness actor)
     (if (and (flying-p actor) (not (second (group-pace actor))))
         1
         (tile-cost tile))))

(defun move-together (actors)
  "Let ACTORS move at the same pace, the one of the slowest, until they arrive, start
to fight or get another order."
  (dolist (actor actors)
    (setf (group-pace actor) nil))
  (when (rest actors)
    (let ((pace (list (reduce #'max actors :key #'actor-seconds-per-tile)
                      (notevery #'flying-p actors))))
      (dolist (actor actors)
        (setf (group-pace actor) pace)))))

(defun get-actors (world coords)
  "Returns a list of actors at coords."
  (aref (arena (playfield world)) (first coords) (second coords)))

(defun standing-actors (world coords)
  "Return a list of the actors at COORDS, that are not moving."
  (remove-if #'way (get-actors world coords)))

(defun (setf get-actors) (actors world coords)
  "Set the list of the actors at COORDS. To move one, use MOVE-ACTOR."
  (setf (aref (arena (playfield world)) (first coords) (second coords))
        actors))

(defun all-actors (world)
  "Return a list of all actors of WORLD, in the order of their ids. Don't change it.
The sequence in the table isn't the same in a copy of the world, so don't rely on it."
  (or (actor-list world)
      (setf (actor-list world)
            (sort (loop for actor being the hash-values of (actors world)
                        collect actor)
                  #'< :key #'id))))

(defun enter-actor (world actor)
  "Let ACTOR be one of the actors of WORLD. Its tile has to be told separately."
  (setf (actor-list world) nil
        (gethash (id actor) (actors world)) actor))

(defun remove-actor (world actor)
  "Let ACTOR be no actor of WORLD any more. Its tile has to be told separately."
  (setf (actor-list world) nil)
  (remhash (id actor) (actors world)))

(defun find-actor (world id)
  "Return the actor with ID or nil."
  (gethash id (actors world)))

(defun place-actor (world owner kind coords)
  "Place a new actor of KIND at COORDS, belonging to the player OWNER. Return it."
  (let ((actor (make-instance 'actor :id (incf (last-id world))
                                     :owner owner
                                     :kind kind
                                     :coords coords
                                     :location (mapcar #'float coords))))
    (enter-actor world actor)
    (push actor (get-actors world coords))
    actor))

(defun move-actor (world actor coords)
  "Change the tile of ACTOR to COORDS and return true, or nil, if it can't enter it.
COORDS is kept in the actor and in the arena, so only change it here. To let an
actor go somewhere, use SEND-ACTORS."
  (let ((tile (get-tile (playfield world) coords)))
    (when (and tile (can-enter-p actor tile))
      (setf (get-actors world (coords actor))
            (remove actor (get-actors world (coords actor))))
      (setf (coords actor) coords)
      (push actor (get-actors world coords))
      t)))
