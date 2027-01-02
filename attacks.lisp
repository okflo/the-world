(in-package :the-world)

;;; Fighting: attacks, their impact and healing. Nothing GUI-related in here.
;;; Which attacks an actor has, is defined by :ATTACKS in +ACTORS+, how much it
;;; endures by :LIFE in +ACTORS+ and +OVERLAYS+.

(defparameter +attacks+
  '(;; direct attacks
    (:sword       :damage 10 :seconds 1.2 :range 1 :buildings 0.5)
    (:axe         :damage 14 :seconds 2.0 :range 1)
    (:dagger      :damage 6  :seconds 1.0 :range 1 :buildings 0.2)
    (:pitchfork   :damage 3  :seconds 1.5 :range 1 :buildings 0.2)
    (:staff       :damage 3  :seconds 1.5 :range 1 :buildings 0.2)
    (:claws       :damage 20 :seconds 1.5 :range 1)
    (:pickaxe     :damage 12 :seconds 1.9 :range 1)
    (:beak        :damage 4  :seconds 0.8 :range 1 :buildings 0.1)
    ;; distance attacks
    (:bow         :damage 12 :seconds 1.5 :range 4 :closest 2 :speed 8
                  :buildings 0.1)
    (:crossbow    :damage 16 :seconds 2.4 :range 3 :closest 2 :speed 10
                  :buildings 0.2)
    (:cannon      :damage 30 :seconds 4.0 :range 5 :closest 2 :speed 6 :radius 1
                  :buildings 2)
    (:fire-breath :damage 25 :seconds 2.5 :range 2 :speed 6 :radius 1
                  :buildings 1.5)
    ;; the ones of riders: they wait for :RECHARGE, so the mount can attack meanwhile
    (:long-bolt   :damage 32 :seconds 0.8 :recharge 2.4 :range 5 :closest 2 :speed 14
                  :buildings 0.4)
    (:thunder-bolt :damage 45 :seconds 0.8 :recharge 2.8 :range 7 :closest 2 :speed 16
                  :radius 1 :buildings 2)
    ;; spells
    (:fireball    :damage 25 :seconds 1.5 :recharge 6 :range 4 :closest 2
                  :speed 5 :radius 1 :buildings 1.5)
    (:lightning   :damage 40 :seconds 1.5 :recharge 9 :range 5 :buildings 0.5)
    (:frost       :damage 5  :seconds 1.0 :recharge 10 :range 4 :speed 6
                  :radius 1 :slows 2.5 :lasts 6 :buildings 0)
    (:heal        :heals 25  :seconds 1.0 :recharge 5 :range 3)
    ;; attacks of buildings, only :RECHARGE counts for them
    (:catapult    :damage 35 :seconds 1.0 :recharge 7 :range 6 :closest 2
                  :speed 4 :radius 1)
    (:ballista    :damage 22 :seconds 1.0 :recharge 7 :range 5 :speed 12))
  "All kinds of attacks with their properties:
:DAMAGE    how much life the target loses.
:SECONDS   time needed, before the actor can do anything else in the fight.
:RECHARGE  time, until the same attack is possible again, usually for spells.
:RANGE     distance in tiles, up to which it is possible: 1 are the 8 neighbours,
           0 would be the same tile only.
:CLOSEST   distance, from which on it is possible, f.e. no bows, if they are too
           close. Without, it is always possible.
:SPEED     tiles per second of what is flying to the target. Without, it hits
           immediately.
:RADIUS    distance around the target, where all other enemies are hit as well.
:BUILDINGS factor for the damage of buildings, 1 if missing.
:SLOWS     factor for the time, the ones hit need to move and to attack.
:LASTS     how many seconds they are slowed down.
:HEALS     how much life an own actor gets back. Such a spell isn't used against
           enemies.")

(defparameter +alert-distance+ 5
  "Idle warriors attack enemies up to this distance in tiles by themselves.")
(defparameter +chase-distance+ 4
  "Without an order, warriors follow an enemy up to this distance in tiles from the place,
where they were. Then they go back.")
(defparameter +healing-rate+ 1
  "Life, an actor gets back per second on the tile of an own building.")
(defparameter +spell-need+ 0.7
  "Healing spells are used by themselves, if less than this part of life is left.")

(defun attack-property (attack property &optional default)
  "Return PROPERTY of ATTACK from +ATTACKS+, or DEFAULT, if it has none."
  (kind-property +attacks+ attack property default))

(defun attacks (actor)
  "Return the attacks of ACTOR, the preferred one first. The ones of a rider come before."
  (let ((attacks (kind-property +actors+ (kind actor) :attacks)))
    (if (rider actor)
        (append (kind-property +actors+ (kind actor) :rider-attacks) attacks)
        attacks)))

(defun healing-p (attack)
  "Return true, if ATTACK heals instead of doing damage."
  (attack-property attack :heals))

(defun warrior-p (actor)
  "Return true, if ACTOR is made for fighting: it has attacks, but can't work, unless it is a
:WARRIOR-P nevertheless."
  (and (attacks actor)
       (or (kind-property +actors+ (kind actor) :warrior-p)
           (null (kind-property +actors+ (kind actor) :tasks)))))

;;; Life

(defgeneric max-life (object)
  (:documentation "Return the life of OBJECT, if it is unhurt.")
  (:method ((actor actor))
    (kind-property +actors+ (kind actor) :life 10))
  (:method ((building building))
    (kind-property +overlays+ (kind building) :life 500)))

(defmethod initialize-instance :after ((object mortal) &key)
  "Let everything, that can be attacked, start with its full life."
  (setf (life object) (max-life object)))

(defun alive-p (object)
  "Return true, if OBJECT hasn't been killed or destroyed."
  (plusp (life object)))

(defun hurt-p (object)
  "Return true, if OBJECT doesn't have its full life."
  (< (life object) (max-life object)))

(defun enemy-p (player object)
  "Return true, if OBJECT belongs to a player, who is at war with PLAYER, so it is attacked without an
order."
  (and (owner object) (at-war-p player (owner object))))

(defun attackable-p (player object)
  "Return true, if PLAYER may order to attack OBJECT: an enemy, or somebody neutral."
  (and (owner object) (not (allied-p player (owner object)))))

(defun remove-dead (world object)
  "Remove the actor or building OBJECT from WORLD."
  (etypecase object
    (actor
     (when (owner object)
       (add-news (owner object) :lost (kind object)))
     ;; a rider gets off, if the ground allows it
     (dismount world object)
     ;; everybody on board is lost, too
     (dolist (passenger (rest (party-of object)))
       (setf (life passenger) 0)
       (add-news (owner passenger) :lost (kind passenger)))
     (setf (passengers object) nil
           (way object) nil
           (task object) nil
           (target object) nil
           (moving-actors world) (remove object (moving-actors world)))
     (setf (get-actors world (coords object))
           (remove object (get-actors world (coords object))))
     (remove-actor world object))
    (building
     (setf (queue object) nil
           (buildings world) (remove object (buildings world))
           (overlay (get-tile (playfield world) (coords object))) nil))))

(defun defeated-p (world player)
  "Return true, if PLAYER has neither actors nor buildings left."
  (and (notany (lambda (building) (eq (owner building) player)) (buildings world))
       (loop for actor in (all-actors world)
             never (eq (owner actor) player))))

;;; Targets

(defun find-target (world target)
  "Return the actor or building for TARGET, an id or the coords of a building."
  (if (listp target)
      (let ((tile (get-tile (playfield world) target)))
        (and tile (overlay tile)))
      (find-actor world target)))

(defun possible-target-p (player object attack)
  "Return true, if PLAYER may use ATTACK (nil for any one) for OBJECT. Whoever is on board of a ship
can only be healed."
  (and (alive-p object)
       (or (not (typep object 'actor))
           (null (carrier object))
           (and attack (healing-p attack) (capacity (carrier object)) t))
       (if (and attack (healing-p attack))
           (and (typep object 'actor)
                (eq (owner object) player)
                (hurt-p object))
           (attackable-p player object))))

(defun valid-target-p (actor)
  "Return true, if ACTOR may still attack its target."
  (possible-target-p (owner actor) (target actor) (chosen-attack actor)))

(defun attack-reaches-p (attack from to)
  "Return true, if ATTACK is possible from the coords FROM to TO."
  (let ((distance (distance from to)))
    ;; the diagonal neighbours belong to the distance 1
    (and (< distance (+ (attack-property attack :range 0) 0.5))
         (>= distance (attack-property attack :closest 0)))))

(defun in-reach-p (actor object)
  "Return true, if ACTOR has an attack, that reaches OBJECT from its tile.
If one was chosen by an order, only this one counts."
  (some (lambda (attack)
          (and (or (chosen-attack actor) (not (healing-p attack)))
               (attack-reaches-p attack (coords actor) (coords object))))
        (if (chosen-attack actor)
            (list (chosen-attack actor))
            (attacks actor))))

(defun recharged-p (actor attack)
  "Return true, if ACTOR is able to use ATTACK again."
  (<= (getf (recharging actor) attack 0) 0))

(defun ready-attack (actor object)
  "Return the attack ACTOR uses now for OBJECT or nil, if it has to wait."
  (let ((chosen (chosen-attack actor)))
    (find-if (lambda (attack)
               (and (recharged-p actor attack)
                    (possible-target-p (owner actor) object attack)
                    (attack-reaches-p attack (coords actor) (coords object))))
             (if chosen
                 (cons chosen (remove chosen (attacks actor)))
                 (attacks actor)))))

(defun set-target (actor object &key ordered-p attack)
  "Let ACTOR attack OBJECT, preferably with ATTACK.
If the player hasn't ordered it, the actor remembers, where to go back to."
  (cond
    (ordered-p (setf (post actor) nil))
    ((and object (null (post actor))) (setf (post actor) (coords actor))))
  (setf (target actor) object
        (ordered-p actor) ordered-p
        (chosen-attack actor) attack
        (chased-to actor) nil))

(defun clear-target (actor)
  "Let ACTOR stop attacking. If it was only distracted, it continues before."
  (let ((next (next-target actor)))
    (setf (next-target actor) nil)
    (cond
      ((and next (alive-p next) (attackable-p (owner actor) next))
       (set-target actor next :ordered-p t))
      (t
       (set-target actor nil)
       (setf (group-pace actor) nil)
       (when (eq (status actor) :fighting)
         (setf (status actor) :idle))))))

(defun forget-target (actor)
  "Let ACTOR stop attacking, because it has got another order."
  (setf (next-target actor) nil
        (post actor) nil
        (given-up actor) nil)
  (when (target actor)
    (clear-target actor)))

(defun closest-object-if (test objects coords)
  "Return the one of OBJECTS closest to COORDS, for which TEST returns true, or nil."
  (loop with best = nil
        for object in objects
        when (and (funcall test object)
                  (or (null best)
                      (< (distance (coords object) coords)
                         (distance (coords best) coords))))
          do
             (setf best object)
        finally
           (return best)))

(defun closest-enemy (world actor distance)
  "Return the enemy of ACTOR closest to it, up to DISTANCE, that is worth it, or nil.
Actors are more important than buildings."
  (flet ((closest (objects)
           (loop with best = nil
                 with best-distance = distance
                 for object in objects
                 for its-distance = (distance (coords actor) (coords object))
                 ;; the cheapest question comes first, as there are many objects
                 when (and (<= its-distance best-distance)
                           (or (null best) (< its-distance best-distance))
                           (enemy-p (owner actor) object)
                           (worth-fighting-p actor object))
                   do
                      (setf best object
                            best-distance its-distance)
                 finally
                    (return best))))
    (or (closest (all-actors world))
        (closest (buildings world)))))

;;; Hitting

(defclass shot ()
  ((attack :initarg :attack :accessor attack)
   (attacker :initarg :attacker :accessor attacker)
   (target :initarg :target :accessor target)
   (from :initarg :from :accessor from
         :documentation "Position in tiles, where it started.")
   (to :initarg :to :accessor to
       :documentation "Position in tiles, where it hits. It follows the target.")
   (seconds :initarg :seconds :accessor seconds
            :documentation "Time of the whole flight.")
   (number :initarg :number :initform 0 :accessor shot-number
           :documentation "How many attacks the actor had made before, so each one can look different.")
   (seconds-left :initarg :seconds :accessor seconds-left
                 :documentation "Time left until it hits, negative afterwards."))
  (:documentation "Something flying to a target or having hit it just now."))

(defparameter +shot-rest+ 1.6
  "How many seconds a shot is kept after its hit, just to be shown.")

(defun position-of (object)
  "Return the exact position of the actor or building OBJECT in tiles."
  (if (typep object 'actor) (location object) (coords object)))

(defun outermost-carrier (actor)
  "Return the ship or the mount, that carries ACTOR, or ACTOR itself, if it is on its own feet."
  (if (carrier actor)
      (outermost-carrier (carrier actor))
      actor))

(defun react (actor attacker)
  "Let ACTOR defend itself, if it has nothing more important to do. Who shoots from a ship, can't be
hit, but the ship can."
  (when (typep attacker 'actor)
    (setf attacker (outermost-carrier attacker)))
  (when (and (attacks actor)
             (alive-p attacker)
             (enemy-p (owner actor) attacker))
    (let ((target (target actor)))
      (cond
        ;; on the way back it defends itself, too
        ((and (null target) (or (null (way actor)) (post actor)))
         (when (worth-fighting-p actor attacker)
           (set-target actor attacker)))
        ;; the building can wait
        ((and (typep target 'building)
              (<= (distance (coords actor) (coords attacker)) +alert-distance+))
         (let ((next (when (ordered-p actor) target)))
           (set-target actor attacker)
           (setf (next-target actor) next)))))))

(defun hit (world attacker attack object)
  "Let ATTACK of ATTACKER have its impact on OBJECT."
  (let ((heals (healing-p attack)))
    (when (and (not heals) (owner attacker) (owner object))
      (provoke (owner object) (owner attacker)))
    (if heals
        (setf (life object) (min (max-life object) (+ (life object) heals)))
        (decf (life object)
              (* (attack-property attack :damage 0)
                 (if (typep object 'building)
                     (attack-property attack :buildings 1)
                     1))))
    (when (and (typep object 'actor) (attack-property attack :slows))
      (setf (slowness object) (attack-property attack :slows)
            (slow-seconds object) (attack-property attack :lasts 0)))
    (cond
      ((not (alive-p object)) (remove-dead world object))
      ((and (typep object 'actor) (not heals)) (react object attacker)))))

(defun hit-objects (world shot)
  "Return everything, that is hit by SHOT."
  (with-accessors ((attack attack) (attacker attacker) (target target)) shot
    (let ((radius (attack-property attack :radius)))
      (union (when (possible-target-p (owner attacker) target attack)
               (list target))
             (when radius
               (remove-if-not
                (lambda (object)
                  (and (possible-target-p (owner attacker) object attack)
                       ;; somebody neutral is only hit on purpose
                       (enemy-p (owner attacker) object)
                       (< (distance (position-of object) (to shot))
                          (+ radius 0.5))))
                (append (all-actors world)
                        (buildings world))))))))

(defun land-shot (world shot)
  "Let SHOT hit everybody at the place, where it arrives."
  (dolist (object (hit-objects world shot))
    (hit world (attacker shot) (attack shot) object)))

(defun shoot (world attacker from attack object)
  "Let the actor or building ATTACKER use ATTACK for OBJECT from the position FROM."
  (let* ((speed (attack-property attack :speed))
         (to (position-of object))
         (shot (make-instance 'shot :attack attack
                                    :attacker attacker
                                    :target object
                                    :from from
                                    :to to
                                    :seconds (if speed
                                                 (/ (distance from to) speed)
                                                 0)
                                    :number (attacks-made attacker))))
    (incf (attacks-made attacker))
    (setf (getf (recharging attacker) attack)
          (attack-property attack :recharge 0))
    (push shot (shots world))
    (unless speed
      (land-shot world shot))))

(defun use-attack (world actor attack object)
  "Let ACTOR use ATTACK for OBJECT."
  (setf (busy-seconds actor) (attack-property attack :seconds 1)
        (last-attack actor) attack
        (last-place actor) (position-of object))
  (shoot world actor (location actor) attack object))

(defun advance-shots (world seconds)
  "Let everything fly for SECONDS."
  (dolist (shot (shots world))
    (let ((flying-p (plusp (seconds-left shot))))
      (decf (seconds-left shot) seconds)
      (when flying-p
        (when (alive-p (target shot))
          (setf (to shot) (position-of (target shot))))
        (when (<= (seconds-left shot) 0)
          (land-shot world shot)))))
  (setf (shots world)
        (remove-if (lambda (shot) (< (seconds-left shot) (- +shot-rest+)))
                   (shots world))))

;;; Buildings with weapons

(defparameter +building-top+ 0.35
  "How far above the center of its tile the shots of a building start, in tiles.")

(defun recharge (attacker seconds)
  "Let SECONDS pass for the attacks ATTACKER, an actor or a building, waits for."
  (loop for place on (recharging attacker) by #'cddr
        when (plusp (second place))
          do
             (decf (second place) seconds)))

(defun enemy-in-reach (world building attack)
  "Return the hostile actor closest to BUILDING, that its ATTACK reaches, or nil."
  (closest-object-if (lambda (actor)
                       (and (enemy-p (owner building) actor)
                            (attack-reaches-p attack (coords building) (coords actor))))
                     (all-actors world)
                     (coords building)))

(defun alert-seconds-left (building)
  "Return the time, until BUILDING is ready to fire, if enemies stay in its reach."
  (- (kind-property +overlays+ (kind building) :alert-seconds 0) (alertness building)))

(defun defend (world building seconds)
  "Let all weapons of BUILDING, that are ready, fire at the closest hostile actors. Before, enemies have
to be in reach for a while, see :ALERT-SECONDS."
  (recharge building seconds)
  (let ((aims (loop for attack in (kind-property +overlays+ (kind building) :attacks)
                    for enemy = (enemy-in-reach world building attack)
                    when enemy
                      collect (list attack enemy))))
    (setf (alertness building)
          (clamp (+ (alertness building) (if aims seconds (- seconds)))
                 0 (kind-property +overlays+ (kind building) :alert-seconds 0)))
    (when (<= (alert-seconds-left building) 0)
      (loop with (x y) = (coords building)
            for (attack enemy) in aims
            when (and (recharged-p building attack)
                      ;; the other weapon may have killed it
                      (alive-p enemy))
              do
                 (shoot world building (list x (- y +building-top+)) attack enemy)))))

(defun advance-defences (world seconds)
  "Let all finished buildings with weapons defend themselves for SECONDS."
  (dolist (building (buildings world))
    (when (and (finished-p building)
               (kind-property +overlays+ (kind building) :attacks))
      (defend world building seconds))))

;;; Fighting

(defparameter +ways-per-step+ 2
  "How many ways to targets are searched at most in one step of time.")

(defun whereabouts (object)
  "Return the id of the actor OBJECT and its coords, or only the coords of a building."
  (if (typep object 'actor)
      (list (id object) (coords object))
      (coords object)))

(defun worth-fighting-p (actor object)
  "Return true, if ACTOR should attack OBJECT by itself: it can do it from here, or it may
get closer and hasn't tried in vain before."
  (or (in-reach-p actor object)
      (and (may-chase-p actor object)
           (not (member (whereabouts object) (given-up actor) :test #'equal)))))

(defun give-up (world actor)
  "Let ACTOR stop attacking, because it can't or mustn't get closer to its target."
  (let ((known (mapcar #'whereabouts (append (all-actors world) (buildings world)))))
    (setf (given-up actor)
          (adjoin (whereabouts (target actor))
                  ;; forget the ones, that have moved or are dead
                  (intersection (given-up actor) known :test #'equal)
                  :test #'equal)))
  (clear-target actor))

(defun chase (world actor object)
  "Return the coords, if ACTOR needs a new way to OBJECT, or nil.
If it can't get any closer, it gives up."
  (let ((goal (coords object)))
    (cond
      ((and (null (way actor)) (equal goal (chased-to actor)))
       (give-up world actor)
       nil)
      ;; go on, unless the target has moved far compared to the rest of the way
      ((or (null (way actor))
           (null (chased-to actor))
           (> (distance goal (chased-to actor))
              (* 0.25 (distance goal (coords actor)))))
       (setf (chased-to actor) goal)))))

(defun may-chase-p (actor object)
  "Return true, if ACTOR may follow OBJECT. Without an order, a warrior only follows actors
near its post, and only goes to buildings, that are close."
  (or (ordered-p actor)
      (and (warrior-p actor)
           (not (anchored-p actor))
           (if (and (post actor) (typep object 'actor))
               (< (distance (location actor) (post actor)) +chase-distance+)
               (<= (distance (coords actor) (coords object))
                   (+ +alert-distance+ 1))))))

(defun stop-moving (world actor)
  "Let ACTOR stop in the center of its tile."
  (unless (equal (way actor) (list (coords actor)))
    (follow-way world actor nil)))

(defun fight (world actor)
  "Let ACTOR do the next thing to attack its target.
Return the coords, if it needs a new way to it, or nil."
  (let ((object (target actor)))
    (cond
      ((not (valid-target-p actor))
       (clear-target actor)
       nil)
      ((in-reach-p actor object)
       (setf (chased-to actor) nil)
       (cond
         ((way actor)
          (stop-moving world actor))
         (t
          (setf (status actor) :fighting
                (group-pace actor) nil)
          (when (<= (busy-seconds actor) 0)
            (let ((attack (ready-attack actor object)))
              (when attack
                (use-attack world actor attack object))))))
       nil)
      ((may-chase-p actor object)
       (chase world actor object))
      (t
       (give-up world actor)
       nil))))

(defun returning-p (actor)
  "Return true, if ACTOR is on its way back to its post."
  (and (post actor) (null (target actor)) (equal (chased-to actor) (post actor))))

(defun go-back (actor)
  "Return the coords of the post of ACTOR, if it needs a way back to it after a fight, or
nil."
  (cond
    ((null (post actor)) nil)
    ((and (null (way actor))
          ;; it is there, or as close as possible
          (or (returning-p actor) (equal (coords actor) (post actor))))
     (setf (post actor) nil
           (chased-to actor) nil))
    ((not (returning-p actor))
     (setf (chased-to actor) (post actor)))))

(defun heal-somebody (world actor)
  "Let ACTOR use a healing spell, if somebody near needs it. Return true, if so."
  (when (<= (busy-seconds actor) 0)
    (dolist (attack (attacks actor))
      (when (and (healing-p attack) (recharged-p actor attack))
        (let ((patient
                (loop for other in (append (when (carrier actor) (passengers (carrier actor)))
                                           (all-actors world))
                      when (and (eq (owner other) (owner actor))
                                (< (life other) (* +spell-need+ (max-life other)))
                                (attack-reaches-p attack (coords actor)
                                                  (coords other)))
                        return other)))
          (when patient
            (use-attack world actor attack patient)
            (return t)))))))

(defun recover (world actor seconds)
  "Let the time heal ACTOR, if it is on the tile of an own building."
  (when (and (hurt-p actor) (null (target actor)))
    (let ((building (overlay (get-tile (playfield world) (coords actor)))))
      (when (and building
                 (finished-p building)
                 (eq (owner building) (owner actor)))
        (setf (life actor) (min (max-life actor)
                                (+ (life actor) (* +healing-rate+ seconds))))))))

(defun count-down (actor seconds)
  "Let everything pass, ACTOR has to wait for."
  ;; who is slowed down, also attacks slower
  (decf (busy-seconds actor) (/ seconds (slowness actor)))
  (recharge actor seconds)
  (when (plusp (slow-seconds actor))
    (when (<= (decf (slow-seconds actor) seconds) 0)
      (setf (slowness actor) 1))))

(defun idle-p (actor)
  "Return true, if ACTOR has nothing to do: no task, no way and no target."
  (and (null (task actor)) (null (way actor)) (null (target actor))))

(defun send-chasing (world chasing)
  "Find the ways for CHASING, a list of lists: the coords to go to and the actors.
The same kind on the same tile shares a way. As this takes time, there are only
+WAYS-PER-STEP+ different ones at once, the others have to wait for the next step."
  (let ((ways nil))
    (loop for (goal . actors) in chasing
          do
             (send-actors world
                          (remove-if-not
                           (lambda (actor)
                             (let ((key (list goal (kind actor) (coords actor))))
                               (cond
                                 ((not (alive-p actor)) nil)
                                 ((member key ways :test #'equal) t)
                                 ((< (length ways) +ways-per-step+)
                                  (push key ways))
                                 (t
                                  (setf (chased-to actor) nil)
                                  nil))))
                           actors)
                          goal t))))

(defun look-around (world actor)
  "Let ACTOR attack an enemy near, if it is a warrior without anything to do.
After a fight it does so, before it goes back."
  (when (and (owner actor)
             (warrior-p actor)
             (or (idle-p actor)
                 (and (post actor) (null (target actor)) (not (returning-p actor)))))
    (let ((enemy (closest-enemy world actor +alert-distance+)))
      (when enemy
        (set-target actor enemy)))))

;;; The crews of ships: the ones on board with distance attacks or spells fight from there, as many
;;; as the ship has :DECKS. They aren't in the world, and the ship doesn't move for them.

(defun distance-attacks (actor)
  "Return the attacks of ACTOR against enemies, that aren't beside it."
  (remove-if (lambda (attack)
               (or (healing-p attack) (<= (attack-property attack :range 0) 1)))
             (attacks actor)))

(defun fighting-crew (ship)
  "Return the ones on board of SHIP, who can fight from there, the first ones on board first."
  (loop with places = (kind-property +actors+ (kind ship) :decks 0)
        for actor in (passengers ship)
        while (plusp places)
        when (or (distance-attacks actor) (some #'healing-p (attacks actor)))
          collect actor
          and do
            (decf places)))

(defun shoot-from-board (world actor ship)
  "Let ACTOR on board of SHIP attack the target of the ship, or else the closest enemy in its reach,
actors first. Return true, if it did."
  (let ((ready (remove-if-not (lambda (attack) (recharged-p actor attack))
                              (distance-attacks actor))))
    (flet ((attack-for (object)
             (find-if (lambda (attack)
                        (and (possible-target-p (owner actor) object attack)
                             (attack-reaches-p attack (coords actor) (coords object))))
                      ready)))
      (when ready
        (let ((object (if (and (target ship) (attack-for (target ship)))
                          (target ship)
                          (flet ((enemy-in-reach-p (object)
                                   (and (enemy-p (owner actor) object) (attack-for object))))
                            (or (closest-object-if #'enemy-in-reach-p (all-actors world)
                                                   (coords actor))
                                (closest-object-if #'enemy-in-reach-p (buildings world)
                                                   (coords actor)))))))
          (when object
            (use-attack world actor (attack-for object) object)
            t))))))

(defun advance-crew (world ship seconds)
  "Let everybody on board of SHIP fight for SECONDS, who can do it from there."
  (dolist (actor (passengers ship))
    ;; they are, where the ship is
    (setf (coords actor) (coords ship)
          (location actor) (location ship))
    (count-down actor seconds))
  (when (owner ship)
    (dolist (actor (fighting-crew ship))
      (when (<= (busy-seconds actor) 0)
        (or (heal-somebody world actor)
            (shoot-from-board world actor ship))))))

(defun advance-fights (world seconds)
  "Let everybody fight for SECONDS."
  (advance-shots world seconds)
  (advance-defences world seconds)
  (let ((chasing nil))
    (dolist (actor (all-actors world))
      ;; it may have died meanwhile
      (when (alive-p actor)
        (count-down actor seconds)
        (recover world actor seconds)
        (when (capacity actor)
          (advance-crew world actor seconds))
        (when (attacks actor)
          (look-around world actor)
          (unless (and (owner actor)
                       (null (way actor))
                       (heal-somebody world actor))
            (let ((goal (when (target actor) (fight world actor))))
              ;; after a fight
              (when (and (post actor) (null (target actor)))
                (look-around world actor)
                (unless (target actor)
                  (setf goal (go-back actor))))
              (when goal
                (let ((group (assoc goal chasing :test #'equal)))
                  (if group
                      (push actor (rest group))
                      (push (list goal actor) chasing)))))))))
    (send-chasing world chasing)))
