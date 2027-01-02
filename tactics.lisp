(in-package :the-world)

;;; How the better computer players fight, settle and sail, see :TACTICS, :COLONIES and :WARSHIPS in
;;; +STYLES+. Other than THINK, this needs a memory: an attack takes some minutes and has stages. So
;;; COMMAND changes the computer and returns orders. They are the same as the ones of everybody else,
;;; and it only uses, what the player knows.

(defparameter +assault-distance+ 10
  "How many tiles away from its target an army gathers.")
(defparameter +assault-rally+ 24
  "How many steps before a target far away the whole army meets, before it splits up.")
(defparameter +assault-seconds+ 150
  "So long an army waits for its stragglers, before it attacks, and some more for a long way.")
(defparameter +assault-courage+ 1.3
  "An army retreats, if the enemies around it are that many times as strong.")
(defparameter +assault-caution+ 6
  "How many warriors more the next army needs after a defeat.")
(defparameter +assault-way+ 5
  "For a target that many tiles further away, an army needs one warrior more. The enemies there get new ones
meanwhile.")
(defparameter +assault-squad+ 5
  "How many warriors go together. So many also hunt a single actor, if no buildings of enemies are
known.")
(defparameter +assault-sides+ 3
  "From how many sides an army attacks at once.")
(defparameter +assault-waves+ 2
  "How many armies are on their way at once, without the ones going home.")

(defparameter +target-values+ '(:barracks 4 :farm 4 :wizards-tower 4 :eyrie 5 :mine 3 :sawmill 3
                                :trading-outpost 3 :harbour 3 :defence-tower 1)
  "How much a computer player would like to destroy the kinds of buildings, others count 2.")

(defparameter +colony-plan+ '(:farm :sawmill :defence-tower :mine :farm :barracks)
  "The buildings of a colony, each is built, if there is a place for it.")
(defparameter +colony-distance+ 15
  "How far away a colony is from all other buildings.")
(defparameter +colony-size+ 5
  "How far its buildings are away from its center.")

;;; How strong somebody is

(defun attack-power (attack)
  "Return the damage of ATTACK per second. Hitting several at once counts more."
  (/ (* (attack-property attack :damage 0) (+ 1 (* 3/2 (attack-property attack :radius 0))))
     (max (attack-property attack :seconds 1) (attack-property attack :recharge 0))))

(defun power (object)
  "Return a number for, how strong the actor or the building OBJECT is in a fight. The ones of several
can be added."
  (let ((attacks (cond
                   ((typep object 'actor) (attacks object))
                   ((finished-p object) (kind-property +overlays+ (kind object) :attacks)))))
    (if attacks
        (* (sqrt (float (* (max 0 (life object))
                           ;; who has to wait for an attack, uses the others meanwhile
                           (loop for attack in attacks
                                 if (attack-property attack :recharge)
                                   sum (attack-power attack) into all
                                 else
                                   maximize (attack-power attack) into best
                                 finally
                                    (return (+ all (or best 0)))))
                        1.0))
           (if (some (lambda (attack) (> (attack-property attack :range 1) 1)) attacks)
               1.25 1.0))
        0.0)))

(defun power-near (objects coords distance)
  "Return, how strong the ones of OBJECTS are, that are up to DISTANCE away from COORDS."
  (loop for object in objects
        when (<= (distance (coords object) coords) distance)
          sum (power object)))

(defun total-power (objects)
  "Return, how strong all OBJECTS are together."
  (reduce #'+ objects :key #'power))

;;; Attacks. An assault is a plist of plain data: the :STAGE (:RALLY, :MARCH, :SKIRMISH, :STRIKE or :RETREAT),
;;; the :IDS of the army, the coords of the :TARGET, and the number of the step, :SINCE when it is in this stage.

(defun assault-members (world assault)
  "Return the actors of ASSAULT, that are still alive and not on board of a ship."
  (loop for id in (getf assault :ids)
        for actor = (find-actor world id)
        when actor
          collect actor))

(defun assault-seconds (world assault)
  "Return, how long ASSAULT is in its stage."
  (* +seconds-per-step+ (- (step-number world) (getf assault :since))))

(defun center-of (actors)
  "Return the coords in the middle of ACTORS."
  (list (round (reduce #'+ actors :key (lambda (actor) (first (coords actor)))) (length actors))
        (round (reduce #'+ actors :key (lambda (actor) (second (coords actor)))) (length actors))))

(defun free-army (world computer actors)
  "Return the warriors in ACTORS, who may leave for an attack: neither the scouts, nor the guards, nor
the ones already in an assault or hurt badly."
  (let ((taken (loop for assault in (assaults computer) append (getf assault :ids)))
        (scouts (scouts computer actors)))
    (nthcdr (style-value (player computer) :guards)
            (sort (remove-if-not (lambda (actor)
                                   (and (idle-p actor)
                                        (not (member (id actor) taken))
                                        (not (member actor scouts))
                                        (> (life actor) (* 0.5 (max-life actor)))
                                        ;; not the ones abroad
                                        (gethash (coords actor) (warrior-steps computer))))
                                 (remove-if (lambda (actor)
                                              (eql (land-at world (coords actor)) nil))
                                            (warriors actors)))
                  #'< :key #'id))))

(defun choose-target (computer enemies)
  "Return the one of ENEMIES, that is worth most compared to, how well it is defended and how far it is.
Buildings come first."
  (let ((home (home computer))
        (best nil)
        (best-score 0))
    (dolist (enemy (or (remove-if-not (lambda (enemy) (typep enemy 'building)) enemies) enemies) best)
      (let ((score (/ (getf +target-values+ (kind enemy) 2)
                      (+ 40 (power-near enemies (coords enemy) 8))
                      (+ 30 (distance (coords enemy) home)))))
        (when (> score best-score)
          (setf best enemy
                best-score score))))))

(defun sides (target distance)
  "Return the eight coords around the coords TARGET, DISTANCE away."
  (loop for (dx dy) in '((1 0) (0.7 0.7) (0 1) (-0.7 0.7) (-1 0) (-0.7 -0.7) (0 -1) (0.7 -0.7))
        collect (list (round (+ (first target) (* dx distance)))
                      (round (+ (second target) (* dy distance))))))

(defun find-sides (computer target enemies)
  "Return the places around the coords TARGET, where an army can gather: explored, on the own land, and
away from the buildings of ENEMIES."
  (remove-if-not (lambda (place)
                   (and (gethash place (warrior-steps computer))
                        (known-p (player computer) place)
                        (notany (lambda (enemy)
                                  (and (typep enemy 'building)
                                       (< (distance (coords enemy) place) 7)))
                                enemies)))
                 (sides target (if (style-value (player computer) :stealthy)
                                   (+ +assault-distance+ 2)
                                   +assault-distance+))))

(defun near-line-p (place from to distance)
  "Return true, if PLACE is less than DISTANCE away from the straight line between FROM and TO."
  (loop with steps = (max 1 (ceiling (distance from to) 3))
        for step from 0 to steps
          thereis (< (distance place
                               (mapcar (lambda (a b) (+ a (* (/ step steps) (- b a)))) from to))
                     distance)))

(defun best-sides (world computer from target enemies)
  "Return the places of FIND-SIDES, the ones with the weakest defence first. The ones used last are
avoided, chance decides between the rest. FROM is, where the army is."
  (let ((scores (loop for side in (find-sides computer target enemies)
                      collect (cons (+ (power-near enemies side 9)
                                       (if (member side (last-sides computer) :test #'equal) 60 0)
                                       (* 0.3 (distance from side))
                                       (chance-below (chance world) 40))
                                    side))))
    (mapcar #'rest (stable-sort scores #'< :key #'first))))

(defun way-to-side (from side target sides)
  "Return the places, over which an army goes from FROM to SIDE, one of SIDES around TARGET. If the target
is on the way, it goes around it."
  (let ((detour (when (near-line-p target from side 7)
                  (closest-to (remove-if (lambda (other)
                                           (or (equal other side)
                                               (near-line-p target from other 7)
                                               (near-line-p target other side 5)))
                                         sides)
                              side))))
    (if detour
        (list detour side)
        (list side))))

(defun squads (army)
  "Return ARMY as list of squads with at most +ASSAULT-SQUAD+ members. Everybody on one tile would be an
invitation for wizards."
  (loop for rest = army then (nthcdr +assault-squad+ rest)
        while rest
        collect (subseq rest 0 (min (length rest) +assault-squad+))))

(defun march-orders (world computer army target enemies)
  "Return the orders for ARMY to gather around the coords TARGET, or nil, if there is no place for it. The
squads come from up to +ASSAULT-SIDES+ sides at once."
  (let* ((from (center-of army))
         (sides (best-sides world computer from target enemies))
         (chosen (subseq sides 0 (min (length sides) +assault-sides+))))
    (when chosen
      (setf (last-sides computer) chosen)
      (loop for squad in (squads army)
            for number from 0
            for side = (nth (mod number (length chosen)) chosen)
            for ids = (mapcar #'id squad)
            for (first second) = (way-to-side from side target sides)
            ;; the next squad at the same side stays a bit behind
            for (dx dy) = (nth (mod (floor number (length chosen)) 5) '((0 0) (2 0) (0 2) (-2 0) (0 -2)))
            for last = (let ((place (list (+ (first (or second first)) dx)
                                          (+ (second (or second first)) dy))))
                         (if (gethash place (warrior-steps computer)) place (or second first)))
            collect (list :move ids (if second first last))
            when second
              collect (list :move-on ids last)))))

(defun rally-place (world computer army target)
  "Return the coords on the way from ARMY to the coords TARGET, where it meets, or nil, if it is close
already or doesn't know the way."
  (let ((center (center-of army)))
    (when (> (distance center target) (* 1.5 +assault-rally+))
      (let ((leader (closest-object (or (remove-if #'flying-p army) army) center)))
        (find-if (lambda (place)
                   (and (known-p (player computer) place) (gethash place (warrior-steps computer))))
                 (nthcdr +assault-rally+ (reverse (find-way world leader target))))))))

(defun approach-orders (world computer army target enemies &optional rallied-p)
  "Return the next stage for ARMY on its way to the coords TARGET, and its orders as second value. Far
away from it, all go together at the same pace, otherwise the fast ones would arrive and fall first.
RALLIED-P is true, if they have done so already."
  (let* ((rally (unless rallied-p (rally-place world computer army target)))
         (march (unless rally (march-orders world computer army target enemies))))
    (cond
      (rally (values :rally (list (list :move (mapcar #'id army) rally))))
      (march (values :march march))
      (t (values :strike nil)))))

(defun closest-to (places coords)
  "Return the one of PLACES, a list of coords, that is closest to COORDS, or nil."
  (loop with best = nil
        for place in places
        when (or (null best) (< (distance place coords) (distance best coords)))
          do
             (setf best place)
        finally
           (return best)))

(defun begin-assault (world computer army enemies)
  "Return a new assault of ARMY, or nil, if it isn't a good idea, and its first orders as second value. If
there are no buildings to attack, only some of the army go."
  (let ((target (choose-target computer enemies)))
    (when (typep target 'actor)
      (setf army (subseq army 0 (min (length army) +assault-squad+))))
    (when (and target
               ;; who is unseen, may be there, too
               (> (total-power army)
                  (* 1.2 (power-near enemies (coords target) 8))))
      (multiple-value-bind (stage orders) (approach-orders world computer army (coords target) enemies)
        (values (list :stage stage :ids (mapcar #'id army) :target (coords target)
                      :since (step-number world))
                (or orders (list (attack-order army target))))))))

(defun go-home (world computer assault members)
  "Return ASSAULT, whose MEMBERS go home now, and the order for it as second value."
  (values (list :stage :retreat :ids (mapcar #'id members) :target (getf assault :target)
                :since (step-number world))
          ;; not all to the same tile
          (loop for squad in (squads members)
                for number from 0
                for place = (mapcar #'+ (home computer) (nth (mod number 25) (circle 3)))
                collect (list :move (mapcar #'id squad)
                              (if (gethash place (warrior-steps computer)) place (home computer))))))

(defun new-stage (world assault stage members)
  "Return ASSAULT with MEMBERS, as it is at the beginning of STAGE."
  (list :stage stage :ids (mapcar #'id members) :target (getf assault :target)
        :since (step-number world)))

(defun enemies-beside (members enemies)
  "Return the actors of ENEMIES, who can fight and are close to one of MEMBERS."
  (remove-if-not (lambda (enemy)
                   (and (typep enemy 'actor) (warrior-p enemy)
                        (some (lambda (member) (<= (distance (coords enemy) (coords member)) 5))
                              members)))
                 enemies))

(defun worth-stopping-p (found members)
  "Return true, if MEMBERS of an army should fight all together against FOUND. Single enemies are left to
the ones, who meet them."
  (and found (> (total-power found) (* 0.1 (total-power members)))))

(defun continue-assault (world computer assault enemies)
  "Return ASSAULT, as it goes on, or nil, if it is over, and the orders for it as second value."
  (let ((members (assault-members world assault)))
    (if (null members)
        ;; they weren't enough
        (progn (incf (caution computer) +assault-caution+) nil)
        (let* ((center (center-of members))
               (local (remove-if-not (lambda (enemy)
                                       (or (<= (distance (coords enemy) center) 9)
                                           (<= (distance (coords enemy) (getf assault :target)) 9)))
                                     enemies))
               (idle (remove-if-not #'idle-p members)))
          (ecase (getf assault :stage)
            (:rally
             (let ((found (enemies-beside members enemies)))
               (cond
                 ((worth-stopping-p found members)
                  (values (new-stage world assault :skirmish members)
                          (strike-orders members found (getf assault :target) enemies)))
                 ((or (= (length idle) (length members))
                      (> (assault-seconds world assault)
                         (+ +assault-seconds+ (* 5 (distance (home computer) (getf assault :target))))))
                  (multiple-value-bind (stage orders)
                      (approach-orders world computer members (getf assault :target) enemies t)
                    (values (new-stage world assault stage members) orders)))
                 (t assault))))
            (:march
             (let ((found (enemies-beside members enemies)))
               (cond
                 ((or (= (length idle) (length members))
                      (> (assault-seconds world assault)
                         (+ +assault-seconds+ (* 3 (distance (home computer) (getf assault :target)))))
                      (and found (<= (distance center (getf assault :target)) (+ +assault-distance+ 4))))
                  (values (new-stage world assault :strike members)
                          (strike-orders members local (getf assault :target) enemies)))
                 ((worth-stopping-p found members)
                  (values (new-stage world assault :skirmish members)
                          (strike-orders members found (getf assault :target) enemies)))
                 (t assault))))
            (:skirmish
             (let ((found (enemies-beside members enemies)))
               (cond
                 ((> (total-power found) (* +assault-courage+ (total-power members)))
                  (go-home world computer assault members))
                 (found
                  (values assault (strike-orders idle found (getf assault :target) enemies)))
                 (t
                  (multiple-value-bind (stage orders)
                      (approach-orders world computer members (getf assault :target) enemies)
                    (values (new-stage world assault stage members) orders))))))
            (:strike
             (cond
               ((> (total-power local) (* +assault-courage+ (total-power members)))
                (incf (caution computer) +assault-caution+)
                (go-home world computer assault members))
               ((and (null local)
                     (or (>= (length idle) (* 0.6 (length members)))
                         (> (assault-seconds world assault) +assault-seconds+)))
                ;; this place is done, on to the next one
                (let ((next (choose-target computer enemies)))
                  (if (and next (> (total-power members)
                                   (* 1.2 (power-near enemies (coords next) 8))))
                      (values (list :stage :strike :ids (mapcar #'id members)
                                    :target (coords next) :since (step-number world))
                              (list (attack-order members next)))
                      (go-home world computer assault members))))
               (t
                (values assault
                        (strike-orders idle local (getf assault :target) enemies)))))
            (:retreat
             (unless (or (= (length idle) (length members))
                         (> (assault-seconds world assault) (* 2 +assault-seconds+)))
               assault)))))))

(defun danger-distance (from enemy)
  "Return the distance from the coords FROM to ENEMY, but less for the ones, that do much damage and don't
endure much, like wizards: they have to be attacked first."
  (- (distance from (coords enemy))
     (if (and (typep enemy 'actor) (some (lambda (attack) (attack-property attack :radius)) (attacks enemy))
              (< (life enemy) 100))
         3 0)))

(defun strike-orders (actors local target enemies)
  "Return the orders for ACTORS to attack LOCAL, the enemies there, or else the closest one of ENEMIES to
the coords TARGET. Each takes the closest one to itself, warriors first."
  (when actors
    (let ((warriors (remove-if-not (lambda (enemy)
                                     (and (typep enemy 'actor) (warrior-p enemy)))
                                   local))
          (groups nil))
      (flet ((best (objects from)
               (loop with best = nil
                     with best-distance = nil
                     for object in objects
                     for distance = (danger-distance from object)
                     when (or (null best) (< distance best-distance))
                       do
                          (setf best object
                                best-distance distance)
                     finally
                        (return best))))
        (dolist (actor actors)
          (let ((object (or (best warriors (coords actor))
                            (best local (coords actor))
                            (best enemies target))))
            (when object
              (let ((group (assoc object groups)))
                (if group
                    (push actor (rest group))
                    (push (list object actor) groups)))))))
      (loop for (object . group) in (reverse groups)
            collect (attack-order (reverse group) object)))))

(defun intruders (computer buildings enemies)
  "Return the actors of ENEMIES, that are near the home of COMPUTER or one of its BUILDINGS."
  (remove-if-not (lambda (enemy)
                   (and (typep enemy 'actor)
                        (or (<= (distance (coords enemy) (home computer)) +computer-home+)
                            (some (lambda (building)
                                    (<= (distance (coords enemy) (coords building)) 8))
                                  buildings))))
                 enemies))

(defun enough-defenders (defenders intruders)
  "Return as many of DEFENDERS, the closest ones first, as it takes to beat INTRUDERS for sure. The others
can do something else."
  (let ((coords (coords (first intruders)))
        (wanted (* 2 (total-power intruders)))
        (power 0))
    (loop for defender in (stable-sort (copy-list defenders) #'<
                                       :key (lambda (defender) (distance (coords defender) coords)))
          collect defender
          do
             (incf power (power defender))
          until (> power wanted))))

(defun wanted-army (world computer enemies)
  "Return, how many warriors COMPUTER wants to have for an attack on one of ENEMIES. More than
half of the actors, that its farms feed, can't leave at once, but the army of its style always has to."
  (let* ((player (player computer))
         (target (choose-target computer enemies))
         (least (style-value player :army))
         (fed (actors-fed world player))
         (wanted (+ least (caution computer)
                    (if target
                        (floor (distance (home computer) (coords target)) +assault-way+)
                        0))))
    (if fed
        (max least (min wanted (floor fed 2)))
        wanted)))

(defun lead-army (world computer actors)
  "Return the orders for the warriors in ACTORS: defend the buildings, go on with the assaults and begin
new ones."
  (let* ((player (player computer))
         (enemies (reachable-enemies world computer))
         (intruders (intruders computer (player-buildings world player) enemies))
         (chosen nil)
         (orders nil))
    (let* ((taken (loop for assault in (assaults computer) append (getf assault :ids)))
           (defenders (remove-if-not (lambda (actor)
                                       (and (not (member (id actor) taken))
                                            (idle-p actor)
                                            (gethash (coords actor) (warrior-steps computer))))
                                     (warriors actors)))
           (closest (closest-object intruders (home computer))))
      (when (and intruders defenders)
        (setf chosen (enough-defenders defenders intruders))
        (push (attack-order chosen (closest-object intruders (coords (first chosen)))) orders))
      ;; everybody has to help, who has only just left
      (when (and closest (> (total-power intruders) (total-power defenders)))
        (setf (assaults computer)
              (loop for assault in (assaults computer)
                    for members = (assault-members world assault)
                    if (and (member (getf assault :stage) '(:rally :march)) members
                            (<= (distance (center-of members) (home computer)) +computer-home+))
                      collect (multiple-value-bind (changed more) (go-home world computer assault members)
                                (setf orders (append more orders))
                                changed)
                    else
                      collect assault))))
    (setf (assaults computer)
          (loop for assault in (assaults computer)
                for (changed more) = (multiple-value-list
                                      (continue-assault world computer assault enemies))
                do
                   (setf orders (append more orders))
                when changed
                  collect changed))
    (setf (seeking-p computer)
          (notany (lambda (enemy) (typep enemy 'building)) enemies))
    (let ((army (remove-if (lambda (actor) (member actor chosen)) (free-army world computer actors))))
      (when (and enemies
                 ;; only one squad hunts single actors
                 (or (not (seeking-p computer)) (null (assaults computer)))
                 (< (* 3 (total-power intruders)) (total-power army))
                 (< (count :retreat (assaults computer) :key (lambda (assault) (getf assault :stage))
                                    :test-not #'eq)
                             +assault-waves+)
                 (>= (length army) (wanted-army world computer enemies)))
        (multiple-value-bind (assault more) (begin-assault world computer army enemies)
          (when assault
            ;; each victory gives back some courage
            (setf (caution computer) (max 0 (1- (caution computer)))
                  orders (append more orders))
            (push assault (assaults computer))))))
    orders))

;;; Scouts of stealthy players turn round, before they are seen

(defun hide-scouts (world computer actors)
  "Return an order for the scouts in ACTORS, who are close to enemies, to go home, or nil."
  (let* ((enemies (remove-if-not (lambda (actor)
                                   (and (enemy-p (player computer) actor)
                                        (object-known-p (player computer) actor)))
                                 (all-actors world)))
         (seen (remove-if-not (lambda (scout)
                                (and (> (distance (coords scout) (home computer)) +computer-home+)
                                     (or (null (way scout))
                                         (not (equal (first (last (way scout))) (home computer))))
                                     (some (lambda (enemy)
                                             (<= (distance (coords enemy) (coords scout)) 6))
                                           enemies)))
                              (scouts computer actors))))
    (when seen
      (list (list :move (mapcar #'id seen) (home computer))))))

;;; Colonies

(defun near-buildings (buildings coords distance)
  "Return the ones of BUILDINGS, that are up to DISTANCE away from COORDS."
  (remove-if-not (lambda (building) (<= (distance (coords building) coords) distance)) buildings))

(defun colony-site (world computer kind center)
  "Return the tile for a building of KIND in the colony around the coords CENTER, or nil."
  (loop with player = (player computer)
        with (x y) = center
        with resource = (when (member kind '(:farm :sawmill :mine))
                          (first (kind-property +overlays+ kind :harvests)))
        with best = nil
        with best-score = 0
        for (dx dy) in (circle +colony-size+)
        for place = (list (+ x dx) (+ y dy))
        for tile = (get-tile (playfield world) place)
        when (and tile
                  (known-p player place)
                  (gethash place (warrior-steps computer))
                  (null (overlay tile))
                  (not (member (kind tile) +trading-places+))
                  (member (kind tile) (kind-property +overlays+ kind :ground)))
          do
             (let ((score (/ (if resource (or (known-resource player tile resource) 0) 1)
                             (+ 3 (distance place center)))))
               (when (> score best-score)
                 (setf best tile
                       best-score score)))
        finally
           (return best)))

(defun find-colony (world computer)
  "Return the coords for the center of a new colony or nil: a meadow far from all buildings, the closer to
home, the better."
  (let* ((player (player computer))
         (known (remove-if-not (lambda (building) (object-known-p player building))
                               (buildings world))))
    (loop for (tile) in (land computer)
          when (and (eq (kind tile) :meadow)
                    (known-p player (coords tile))
                    (null (overlay tile))
                    (notany (lambda (building)
                              (<= (distance (coords building) (coords tile)) +colony-distance+))
                            known)
                    (notany (lambda (colony) (<= (distance colony (coords tile)) +colony-distance+))
                            (colonies computer))
                    (colony-site world computer :defence-tower (coords tile))
                    (or (colony-site world computer :sawmill (coords tile))
                        (colony-site world computer :mine (coords tile))))
            return (coords tile))))

(defun colony-gaps (world computer center)
  "Return the kinds of +COLONY-PLAN+, that are missing in the colony around CENTER."
  (let ((kinds (mapcar #'kind (near-buildings (player-buildings world (player computer)) center
                                              (1+ +colony-size+)))))
    (loop for kind in +colony-plan+
          if (member kind kinds)
            do
               (setf kinds (remove kind kinds :count 1))
          else
            collect kind)))

(defun lead-colonies (world computer actors)
  "Return an order to build something in a colony or nil. If all of them are complete, a new one is
founded, as soon as the home has the first buildings of its plan."
  (let* ((player (player computer))
         (farmers (remove-if-not #'farmer-p actors))
         (free (remove-if (lambda (farmer) (eq (first (task farmer)) :build)) farmers))
         (builders (- (length farmers) (length free))))
    (when (and free
               (< builders (style-value player :builders 1))
               (null (building-on-hold world player))
               (find-if (lambda (building) (and (eq (kind building) :barracks) (finished-p building)))
                        (player-buildings world player)))
      (dolist (colony (colonies computer))
        (dolist (kind (colony-gaps world computer colony))
          (let ((site (unless (missing-needs world player kind)
                        (colony-site world computer kind colony))))
            (when site
              (return-from lead-colonies
                (when (worth-it-p player kind)
                  (list (list :build (list (id (closest-farmer free (coords site))))
                              kind (coords site)))))))))
      (when (< (length (colonies computer)) (style-value player :colonies 0))
        (let ((place (find-colony world computer)))
          (when place
            (setf (colonies computer) (append (colonies computer) (list place)))
            nil))))))

;;; Warships. The first ship carries the army, see computer-ships.lisp, the others fight.

(defun lead-fleet (world computer actors)
  "Return the orders for the warships in ACTORS, and for another one to be built."
  (let* ((player (player computer))
         (ships (own-ships actors))
         (fleet (remove-if-not #'idle-p (rest ships)))
         (harbour (find-if #'finished-p (harbours world player)))
         (wanted (1+ (style-value player :warships 0)))
         (orders nil))
    (when harbour
      (when (and (< (length ships) wanted)
                 (null (queue harbour))
                 (not (train-problem world player harbour :ship))
                 (worth-it-p player :sawmill))
        (push (list :train (coords harbour) :ship) orders))
      (let ((enemies (remove-if-not (lambda (object)
                                      (and (enemy-p player object) (object-known-p player object)))
                                    (append (all-actors world) (buildings world)))))
        (dolist (ship fleet)
          (let ((order (ship-order world computer ship fleet harbour actors enemies)))
            (when order
              (push order orders))))))
    orders))

(defun boarding-p (actors ship)
  "Return true, if one of ACTORS is on its way to SHIP."
  (some (lambda (actor)
          (and (eq (first (task actor)) :board) (eql (third (task actor)) (id ship))))
        actors))

(defun shooters (computer actors)
  "Return the idle ones of ACTORS at home, who can fight from board, except the guards."
  (remove-if-not (lambda (actor)
                   (and (idle-p actor) (distance-attacks actor)
                        (<= (weight actor) 10)
                        (<= (distance (coords actor) (home computer)) +computer-surroundings+)
                        (notany (lambda (assault) (member (id actor) (getf assault :ids)))
                                (assaults computer))))
                 (warriors actors)))

(defun target-at-sea (world ship enemies)
  "Return the one of ENEMIES closest to SHIP, that it can hit from its sea, or nil."
  (let* ((seas (seas (world-geography world)))
         (sea (sea-at world (coords ship)))
         (range (attack-property (first (attacks ship)) :range)))
    (closest-object-if
     (lambda (enemy)
       (destructuring-bind (x y) (coords enemy)
         (loop for (dx dy) in (circle (1- range))
                 thereis (and (array-in-bounds-p seas (+ x dx) (+ y dy))
                              (eql sea (aref seas (+ x dx) (+ y dy)))
                              (known-p (owner ship) (list (+ x dx) (+ y dy)))))))
     enemies (coords ship))))

(defun ship-order (world computer ship fleet harbour actors enemies)
  "Return the order for SHIP, one of FLEET, that has nothing to do, or nil: get repaired in HARBOUR, take
shooters on board there, attack, or explore the sea."
  (let* ((at-harbour-p (equal (coords ship) (coords harbour)))
         (shooters (unless (passengers ship) (shooters computer actors)))
         (target (target-at-sea world ship enemies))
         (power (* (length fleet) (power ship))))
    (cond
      ((< (life ship) (* (if at-harbour-p 0.9 0.4) (max-life ship)))
       (unless at-harbour-p
         (list :anchor (list (id ship)) (coords harbour))))
      ((boarding-p actors ship) nil)
      ((and (>= (length shooters) 3) (anchored-p ship) at-harbour-p)
       (list :board (mapcar #'id (subseq shooters 0 (min (length shooters) 4))) (id ship)))
      ((and (>= (length shooters) 3) (not at-harbour-p)
            (<= (distance (coords ship) (coords harbour)) 12))
       (list :anchor (list (id ship)) (coords harbour)))
      ((and target (> power (power-near enemies (coords target) 7)))
       (attack-order (list ship) target))
      (t
       (let ((unknown (closest-unknown world (player computer) :sea (sea-at world (coords ship))
                                       (coords ship))))
         (when unknown
           (list :move (list (id ship)) unknown)))))))

;;; All together

(defun command (world computer)
  "Return the orders, that COMPUTER gives in addition to the ones of THINK, if its style has tactics. It
remembers, what it plans."
  (let* ((player (player computer))
         (actors (player-actors world player)))
    (append (when (style-value player :tactics)
              (lead-army world computer actors))
            (when (style-value player :stealthy)
              (hide-scouts world computer actors))
            (when (plusp (style-value player :colonies 0))
              (lead-colonies world computer actors))
            (when (plusp (style-value player :warships 0))
              (lead-fleet world computer actors)))))
