(in-package :the-world)

;;; Computer players. They look at the world from time to time and give the same
;;; orders as everybody else, so they have to pay and to wait like the others.
;;; They only use, what their player knows: gold has to be found before, tiles have to
;;; be explored and enemies have to be in sight.

(defparameter +thinking-seconds+ 1
  "A computer player thinks about its next orders every that many seconds.")

(defparameter +computer-plan+
  '((:farm :grain) (:sawmill :wood) (:mine :stone) (:barracks) (:mine :gold)
    (:farm :grain) (:wizards-tower) (:trading-outpost) (:defence-tower) (:honey-tree)
    (:eyrie))
  "The buildings, a computer player wants to have, the most important one first.
Each is a list of the kind and the resource, it is built for. As soon as there is
nothing left of the resource, the building has to be replaced by a new one. If there are more
actors, more farms are built, see WANTED-BUILDINGS.")

(defparameter +computer-farms+ 8
  "How many farms a computer player wants to have at most, see +ACTORS-PER-FARM+.")
(defparameter +computer-dragons+ 2
  "For how many dragons a computer player saves gold, as soon as it has an eyrie.")

(defparameter +computer-limits+ '(:dwarf 5 :colibri 3 :caravan 2)
  "Kinds of actors and how many of them a computer player trains at most.")
(defparameter +computer-miners+ 3
  "How many dwarfs dig in one mine, the others fight.")

(defparameter +computer-stock+ '(:wood 200 :stone 150 :grain 100 :gold 60)
  "The amounts of resources, a computer player wants to have in stock.")

(defparameter +computer-savings+ '(:wood 50 :stone 20)
  "What has to be left after building anything but a sawmill. Without wood for a new
sawmill, there would never be wood again.")

(defparameter +computer-wealth+ '(:wood 450 :stone 300 :grain 500)
  "With more than that, the better computer players want further barracks.")
(defparameter +computer-barracks+ 5
  "How many barracks they want at most then.")

(defparameter +computer-farmers+ 7
  "How many farmers a computer player wants to have.")
(defparameter +computer-searchers+ 2
  "How many farmers search for gold at once.")
(defparameter +computer-workers+ 3
  "How many farmers harvest in one building. If its resource grows, it is one.")
(defparameter +computer-reserve+ 5
  "For how many minutes there has to be grain, before warriors are trained.")
(defparameter +computer-guards+ 4
  "How many warriors stay at home.")
(defparameter +computer-army+ 10
  "How many warriors besides the guards are needed to start an attack.")
(defparameter +computer-home+ 12
  "Up to this distance in tiles the neighbourhood is defended.")
(defparameter +computer-scouts+ 2
  "How many of the guards explore the land.")
(defparameter +computer-surroundings+ 24
  "Up to this number of steps from home, the scouts explore everything, the closest
first. After that they walk to any unknown place.")
(defparameter +computer-tiles+ 5000
  "Number of the tiles around its home, a computer player takes into account.")

(defclass computer ()
  ((player :initarg :player :accessor player
           :documentation "The player, who is controlled.")
   (home :initarg :home :accessor home
         :documentation "Coords, where the player has started.")
   (land :initform nil :accessor land
         :documentation "List of lists: a tile, that farmers can reach, and the
number of steps to it from HOME, the closest first. (The straight distance would
be misleading, there may be a river between.)")
   (warrior-steps :initform nil :accessor warrior-steps
                  :documentation "Hash-table: all coords, that warriors can reach ->
number of steps to them from HOME.")
   ;; what it plans, see tactics.lisp
   (assaults :initform nil :accessor assaults
             :documentation "The attacks going on, a list of plists.")
   (last-sides :initform nil :accessor last-sides
               :documentation "The coords, where its last armies have gathered.")
   (caution :initform 0 :accessor caution
            :documentation "How many more warriors than usual it needs for the next attack.")
   (seeking-p :initform t :accessor seeking-p
              :documentation "True, if it doesn't know any building of an enemy, that it can get at.")
   (colonies :initform nil :accessor colonies
             :documentation "The coords of the centers of its colonies.")
   ;; see SURVEY
   (surveys :initform nil :accessor surveys
            :documentation "What is known about the sizes of lands and seas, or nil.")
   (seconds-left :initform 0 :accessor seconds-left
                 :documentation "Time until it thinks the next time."))
  (:documentation "Controls a player by giving orders."))

;;; What it knows

(defun player-actors (world player)
  "Return all actors of PLAYER, but not the ones on board of ships."
  (loop for actor in (all-actors world)
        when (eq (owner actor) player)
          collect actor))

(defun player-buildings (world player)
  "Return all buildings of PLAYER, also the unfinished ones."
  (remove player (buildings world) :key #'owner :test-not #'eq))

(defun building-tile (world building)
  "Return the tile, BUILDING stands on."
  (get-tile (playfield world) (coords building)))

(defun explore-land (world computer actor)
  "Remember the tiles around ACTOR, that it can reach. It has to be at home."
  (setf (warrior-steps computer)
        (warrior-land world (coords actor)))
  (let ((land (loop for coords being the hash-keys
                      of (reachable-coords world actor)
                        using (hash-value steps)
                    collect (list (get-tile (playfield world) coords) steps))))
    (setf land (sort land #'< :key #'second)
          (land computer) (subseq land 0 (min (length land) +computer-tiles+)))))

(defun best-tile (computer value)
  "Return the explored tile with the highest VALUE, that is close to the home of COMPUTER.
VALUE is a function of a tile, returning a positive number or nil."
  (let ((best nil)
        (best-score 0))
    (loop for (tile steps) in (land computer)
          for number = (when (known-p (player computer) (coords tile))
                         (funcall value tile))
          for score = (if number (/ number (+ 3 steps)) 0)
          when (> score best-score)
            do
               (setf best tile
                     best-score score))
    best))

(defun farmers-with-task (farmers name &optional coords)
  "Return the FARMERS doing the task NAME (at COORDS), also if still on the way."
  (remove-if-not (lambda (farmer)
                   (and (eq (first (task farmer)) name)
                        (or (null coords)
                            (equal (second (task farmer)) coords))))
                 farmers))

(defun without-order-p (actor)
  "Return true, if ACTOR is free to get an order, as it has nothing to do or only waits for resources."
  (or (idle-p actor) (eq (status actor) :waiting)))

(defun closest-farmer (farmers coords)
  "Return the one of FARMERS closest to COORDS, preferably one without order."
  ;; a copy, as the result of REMOVE-IF-NOT may share its end with FARMERS
  (first (sort (copy-list (or (remove-if-not #'without-order-p farmers) farmers))
               #'<
               :key (lambda (farmer) (distance (coords farmer) coords)))))

(defun warriors (actors)
  "Return the ones of ACTORS, that are warriors. Ships are none of them."
  (remove-if-not (lambda (actor)
                   (and (warrior-p actor) (null (capacity actor))))
                 actors))

;;; Building and searching

(defun grows-p (building resource)
  "Return true, if RESOURCE grows at BUILDING."
  (getf (kind-property +overlays+ (kind building) :grows) resource))

(defun useful-p (world building resource)
  "Return true, if there is still something left of RESOURCE at BUILDING."
  (or (null resource)
      (not (finished-p building))
      (grows-p building resource)
      ;; hidden resources have to be found before
      (>= (or (known-resource (owner building) (building-tile world building)
                              resource)
              0)
          1)))

(defun wanted-buildings (world player)
  "Return the :PLAN of the style of PLAYER, see +COMPUTER-PLAN+, but first of all, there have to be
enough farms for the actors of PLAYER and one more. Players, who build several buildings at once, think
further ahead, and train at more places, if they are rich."
  (let* ((several-p (> (style-value player :builders 1) 1))
         (farms (if +actors-per-farm+
                    (min (style-value player :farms)
                         (ceiling (+ (if several-p +actors-per-farm+ 1)
                                     (actors-number world player))
                                  +actors-per-farm+))
                    0)))
    (append (make-list farms :initial-element '(:farm :grain))
            (when (and several-p
                       (loop for (resource amount) on +computer-wealth+ by #'cddr
                             always (>= (resource player resource) amount)))
              (make-list (min +computer-barracks+
                              (1+ (count :barracks (player-buildings world player) :key #'kind)))
                         :initial-element '(:barracks)))
            (remove '(:farm :grain) (style-value player :plan) :test #'equal :count farms))))

(defun planned-buildings (world player)
  "Return the WANTED-BUILDINGS with the building of PLAYER or nil added to each entry.
Hidden resources get their buildings first: there is stone at many places, so a mine with gold
is for the gold."
  (let ((buildings (player-buildings world player))
        (plan (loop for (kind resource) in (wanted-buildings world player)
                    collect (list kind resource nil))))
    (labels ((other-uses (building)
               (count-if (lambda (resource) (useful-p world building resource))
                         (harvestable-kinds building)))
             (hidden-p (entry)
               (member (second entry) +hidden-resources+))
             (assign (entry)
               (destructuring-bind (kind resource building) entry
                 (declare (ignore building))
                 ;; keep the ones with several resources for the others
                 (let ((found (first
                               (sort (remove-if-not
                                      (lambda (building)
                                        (and (eq (kind building) kind)
                                             (useful-p world building resource)))
                                      (copy-list buildings))
                                     #'< :key #'other-uses))))
                   (setf (third entry) found
                         buildings (remove found buildings))))))
      (mapc #'assign (remove-if-not #'hidden-p plan))
      (mapc #'assign (remove-if #'hidden-p plan))
      plan)))

(defun missing-buildings (world player)
  "Return the part of WANTED-BUILDINGS, that PLAYER doesn't have."
  (loop for (kind resource building) in (planned-buildings world player)
        unless building
          collect (list kind resource)))

(defun think-of-producing (world computer)
  "Return the orders for buildings to harvest the resource, they are planned for."
  (let ((player (player computer)))
    (loop for (nil resource building) in (planned-buildings world player)
          for tile = (when (and building resource)
                       (building-tile world building))
          when (and tile
                    (not (eq resource (current-product player tile)))
                    (not (product-problem player tile resource)))
            collect (list :produce (coords building) resource))))

(defun find-site (world computer kind resource)
  "Return the best tile to build a building of KIND for RESOURCE or nil. A trading outpost is useless
without anybody to trade with."
  (when (eq kind :harbour)
    (return-from find-site (find-harbour-site world computer)))
  (let ((ground (kind-property +overlays+ kind :ground))
        (partner (when (eq kind :trading-outpost)
                   (find-partner world computer (home computer)))))
    (best-tile computer
               (lambda (tile)
                 (when (and (member (kind tile) ground)
                            (not (member (kind tile) +trading-places+))
                            (null (overlay tile))
                            (near-home-p world (player computer) kind (coords tile))
                            (or (not (eq kind :trading-outpost)) partner))
                   (if resource
                       (known-resource (player computer) tile resource)
                       1))))))

(defun worth-it-p (player kind &optional others)
  "Return true, if PLAYER can pay for a building of KIND and has enough left. OTHERS are the kinds of
buildings, farmers are on the way to, without having paid yet."
  (let ((cost (loop with sum = (copy-list (kind-property +overlays+ kind :cost))
                    for other in others
                    do
                       (loop for (resource amount) on (kind-property +overlays+ other :cost) by #'cddr
                             do
                                (incf (getf sum resource 0) amount))
                    finally
                       (return sum))))
    (and (affordable-p player cost)
         (or (eq kind :sawmill)
             (loop for (resource amount) on +computer-savings+ by #'cddr
                   always (>= (- (resource player resource)
                                 (getf cost resource 0))
                              amount))))))

(defun building-on-hold (world player)
  "Return the building of PLAYER, that waits for its resources, or nil."
  (find-if #'missing-for-building (player-buildings world player)))

(defun short-resources (world player)
  "Return the resources, of which PLAYER doesn't have enough for the next building, see WORTH-IT-P."
  (let* ((waiting (building-on-hold world player))
         (kind (if waiting
                   (kind waiting)
                   (loop for (kind) in (missing-buildings world player)
                         unless (missing-needs world player kind)
                           return kind))))
    (when kind
      (remove-if (lambda (resource)
                   (>= (resource player resource)
                       (+ (getf (kind-property +overlays+ kind :cost) resource 0)
                          (if (eq kind :sawmill) 0 (getf +computer-savings+ resource 0)))))
                 +resources+))))

(defun missing-by-hand (world player)
  "Return the resource, that PLAYER needs for the next building, but can only gather by hand, as no
own building is for it. If there is none, return nil."
  (find-if (lambda (resource)
             (and (member resource (gatherable-kinds))
                  (notany (lambda (building)
                            (and (member resource (harvestable-kinds building))
                                 (useful-p world building resource)))
                          (player-buildings world player))))
           (short-resources world player)))

(defun gathering-p (farmer resource)
  "Return true, if FARMER is gathering RESOURCE by hand or going to do so."
  (and (eq (first (task farmer)) :gather)
       (eq (third (task farmer)) resource)))

(defun think-of-gathering (world computer farmers free)
  "Return an order for one of the FREE farmers to gather by hand, what is missing for the next
building, or nil."
  (let* ((player (player computer))
         (resource (missing-by-hand world player))
         (number (count-if (lambda (farmer) (gathering-p farmer resource)) farmers)))
    (when (and resource (< number +computer-workers+))
      (let* ((short (short-resources world player))
             (candidates
               (remove-if-not
                (lambda (farmer)
                  (cond
                    ((gathering-p farmer resource) nil)
                    ((or (without-order-p farmer) (eq (first (task farmer)) :gather)) t)
                    ;; only the first one leaves other work for it, but nothing as urgent
                    ((zerop number)
                     (null (intersection short (harvested-resources world farmer))))))
                free))
             (tile (when candidates
                     (best-tile computer (lambda (tile)
                                           (unless (gather-problem tile resource)
                                             (resource tile resource)))))))
        (when tile
          (list :gather (list (id (closest-farmer candidates (coords tile))))
                resource (coords tile)))))))

(defun farmer-p (actor)
  "Return true, if ACTOR does all the work: it is able to build and no warrior."
  (and (able-p actor :build) (not (warrior-p actor))))

(defun miner-p (actor)
  "Return true, if ACTOR is a warrior, that can dig in mines."
  (and (able-p actor :harvest) (warrior-p actor)))

(defun think-of-building (world computer free)
  "Return an order for one of the FREE farmers to build something or nil. Dwarfs without anything to
do build mines, too."
  (let* ((player (player computer))
         (dwarfs (remove-if-not (lambda (actor)
                                  (and (miner-p actor) (idle-p actor)))
                                (player-actors world player)))
         (builders (farmers-with-task (player-actors world player) :build))
         ;; what they are going to build, but haven't begun yet
         (begun (remove-duplicates (loop for (nil coords kind) in (mapcar #'task builders)
                                         unless (overlay (get-tile (playfield world) coords))
                                           collect (list kind coords))
                                   :test #'equal))
         (abandoned (find-if (lambda (building)
                               (and (not (finished-p building))
                                    (not (missing-for-building building))
                                    (null (farmers-with-task
                                           builders :build (coords building)))))
                             (player-buildings world player))))
    (flet ((order (kind coords)
             (let ((able (remove-if-not (lambda (actor) (can-build-p actor kind))
                                        (append dwarfs free))))
               (when able
                 (list :build (list (id (closest-farmer able coords)))
                       kind coords)))))
      (cond
        ((and (null free) (null dwarfs)) nil)
        (abandoned
         (order (kind abandoned) (coords abandoned)))
        ((>= (length (remove-duplicates (mapcar (lambda (builder) (second (task builder))) builders)
                                        :test #'equal))
             (style-value player :builders 1))
         nil)
        (t
         (loop with others = (mapcar #'first begun)
               ;; save the resources for it, but a mine with gold has to be possible, if gold is missing
               with waiting = (building-on-hold world player)
               with saved = (when waiting (missing-for-building waiting))
               for (kind resource) in (missing-buildings world player)
               for site = (cond
                            ((member kind others)
                             (setf others (remove kind others :count 1))
                             nil)
                            ((loop for (needed) on (kind-property +overlays+ kind :cost) by #'cddr
                                     thereis (getf saved needed))
                             nil)
                            ((not (missing-needs world player kind))
                             (find-site world computer kind resource)))
               when (and site (not (find (coords site) begun :key #'second :test #'equal)))
                 ;; if it is too expensive, save the resources for it
                 return (when (worth-it-p player kind (mapcar #'first begun))
                          (order kind (coords site)))))))))

(defparameter +computer-repair+ 0.7
  "Buildings with less than this part of their life are repaired.")

(defun think-of-repairing (world computer farmers free)
  "Return an order for one of the FREE farmers to repair a building or nil.
It waits, until there are no enemies around."
  (let* ((player (player computer))
         (enemies (loop for actor in (all-actors world)
                        when (and (enemy-p player actor)
                                  (object-known-p player actor))
                          collect (coords actor)))
         (damaged
           (find-if (lambda (building)
                      (and (< (life building)
                              (* +computer-repair+ (max-life building)))
                           (not (repair-problem player
                                                (building-tile world building)))
                           (null (farmers-with-task farmers :repair
                                                    (coords building)))
                           (notany (lambda (coords)
                                     (<= (distance coords (coords building))
                                         +alert-distance+))
                                   enemies)))
                    (player-buildings world player))))
    (when (and damaged free)
      (list :repair (list (id (closest-farmer free (coords damaged))))
            (coords damaged)))))

(defun think-of-clearing (world computer farmers free)
  "Return an order for one of the FREE farmers to clear up garbage or nil.
As it is expensive, it is only done, if there is no other place for a building."
  (let ((player (player computer)))
    (when (and free (null (farmers-with-task farmers :clear)))
      (loop for (kind resource) in (missing-buildings world player)
            for ground = (kind-property +overlays+ kind :ground)
            unless (missing-needs world player kind)
              return
              (unless (find-site world computer kind resource)
                (let ((tile (best-tile
                             computer
                             (lambda (tile)
                               (when (and (garbage-p (overlay tile))
                                          (object-known-p player (overlay tile))
                                          (member (kind tile) ground)
                                          (not (clearing-problem player tile)))
                                 1)))))
                  (when tile
                    (list :clear (list (id (closest-farmer free (coords tile))))
                          (coords tile)))))))))

(defun think-of-searching (world computer farmers free)
  "Return an order for one of the FREE farmers to search or nil.
That's only needed, if the next building can't be built without."
  (destructuring-bind (&optional kind resource)
      (find-if-not (lambda (missing)
                     (and (eq (first missing) :harbour) (not (find-site world computer :harbour nil))))
                   (missing-buildings world (player computer)))
    (let ((searching (farmers-with-task farmers :search)))
      (when (and free
                 (member resource +hidden-resources+)
                 (< (length searching) +computer-searchers+)
                 (not (find-site world computer kind resource)))
        (let ((tile (best-tile
                     computer
                     (lambda (tile)
                       (and (null (overlay tile))
                            (member (kind tile)
                                    (kind-property +overlays+ kind :ground))
                            (not (searched-p (player computer) (coords tile)))
                            (not (farmers-with-task searching :search
                                                    (coords tile)))
                            (getf (kind-property +tiles+ (kind tile) :chances)
                                  resource))))))
          (when tile
            (list :search (list (id (closest-farmer free (coords tile))))
                  (coords tile))))))))

;;; Harvesting

(defun wanted-stock (player resource actors &optional savings)
  "Return, how much of RESOURCE the computer player PLAYER with ACTORS wants to have. It is at least
enough for SAVINGS, a plist of what it saves for."
  (+ (max (getf +computer-stock+ resource 0)
          (let ((saved (getf savings resource 0)))
            (if (plusp saved)
                (+ saved (getf +computer-savings+ resource 0))
                0)))
     (if (eq resource :grain)
         (* 2 (style-value player :reserve) (reduce #'+ actors :key #'appetite))
         0)))

(defun harvested-resources (world farmer)
  "Return the resources, FARMER is harvesting or going to harvest."
  (let ((resource (actor-product world farmer)))
    (when resource
      (list resource))))

(defun find-harvest (world computer farmers resource from &optional (limit +computer-workers+))
  "Return the tile of the building closest to the coords FROM to harvest RESOURCE.
There has to be space for one more of FARMERS, otherwise return nil. LIMIT is, how many of them
harvest together."
  (let ((building
          (closest-object
           (remove-if-not
            (lambda (building)
              (and (finished-p building)
                   (eq resource (current-product (player computer)
                                                 (building-tile world building)))
                   (useful-p world building resource)
                   (< (length (farmers-with-task farmers :harvest
                                                 (coords building)))
                      (if (grows-p building resource) 1 limit))))
            (player-buildings world (player computer)))
           from)))
    (when building
      (building-tile world building))))

(defun think-of-harvesting (world computer actors farmers free)
  "Return an order for one of the FREE farmers to harvest or nil.
What is missing most and is harvested by the fewest farmers comes first. If all
farmers are busy, one changes from something, there is plenty of."
  (let* ((player (player computer))
         (by-hand (missing-by-hand world player))
         ;; expensive things need more than the usual stock
         (savings (append (saved-for-dragons world player actors)
                          (saved-for-building world computer)))
         (stock (loop for resource in +resources+
                      collect resource
                      collect (wanted-stock player resource actors savings))))
    (labels ((ratio (resource)
               (/ (resource player resource) (getf stock resource)))
             (urgency (resource)
               (/ (- 1 (min 0.99 (ratio resource)))
                  (1+ (count-if (lambda (farmer)
                                  (member resource
                                          (harvested-resources world farmer)))
                                farmers))))
             (spare-p (farmer)
               ;; by hand is only better than nothing
               (if (eq (first (task farmer)) :gather)
                   (not (gathering-p farmer by-hand))
                   (every (lambda (resource) (> (ratio resource) 1.5))
                          (harvested-resources world farmer)))))
      (let* ((idle (find-if #'without-order-p free))
             (farmer (or idle (find-if #'spare-p free))))
        (when farmer
          (loop for resource in (sort (copy-list +resources+) #'> :key #'urgency)
                for tile = (when (or idle (< (ratio resource) 1))
                             (find-harvest world computer farmers resource
                                           (coords farmer)))
                when tile
                  return (list :harvest (list (id farmer)) (coords tile))))))))

;;; Dwarfs and riders

(defun think-of-mining (world computer actors)
  "Return an order for one of the dwarfs in ACTORS without anything to do to dig in a mine or nil."
  (let* ((dwarfs (remove-if-not #'miner-p actors))
         (dwarf (find-if #'idle-p dwarfs)))
    (when dwarf
      (loop for (resource) on (kind-property +actors+ (kind dwarf) :harvests) by #'cddr
            for tile = (find-harvest world computer dwarfs resource (coords dwarf)
                                    +computer-miners+)
            when tile
              return (list :harvest (list (id dwarf)) (coords tile))))))

(defun think-of-riding (actors busy)
  "Return an order for one of ACTORS to ride on another one, if both have nothing to do, or nil.
BUSY are the ids of the ones, who have just got an order."
  (let ((free (remove-if-not (lambda (actor)
                               (and (idle-p actor) (not (member (id actor) busy))))
                             actors)))
    (loop for mount in (remove-if-not #'mount-p free)
          for rider = (closest-object-if (lambda (actor) (mountable-p mount actor))
                                         free (coords mount))
          when rider
            return (list :mount (list (id rider)) (list (id mount))))))

;;; Trading

(defun find-partner (world computer coords)
  "Return the tile, COMPUTER knows, to trade with from COORDS or nil. It takes the closest one, as it is
safer, unless its style prefers far ones. Then it only avoids the buildings of enemies."
  (let* ((player (player computer))
         (land (land-at world coords))
         (far-p (style-value player :far-trade))
         (enemies (when far-p
                    (remove-if-not (lambda (building)
                                     (and (enemy-p player building) (object-known-p player building)))
                                   (buildings world)))))
    (best-tile computer
               (lambda (tile)
                 (when (and (trading-partner-p player tile)
                            (eql land (land-at world (coords tile)))
                            (notany (lambda (enemy) (<= (distance (coords enemy) (coords tile)) 10))
                                    enemies))
                   (if far-p (expt (distance coords (coords tile)) 2) 1))))))

(defun think-of-trading (world computer actors)
  "Return an order for one of the caravans in ACTORS, that has nothing to do, or nil."
  (let* ((caravan (find-if (lambda (actor)
                             (and (able-p actor :trade) (idle-p actor)))
                           actors))
         (partner (when caravan
                    (find-partner world computer (coords caravan)))))
    (when (and partner
               (not (trade-problem world (player computer) caravan (coords partner))))
      (list :trade (list (id caravan)) (coords partner)))))

;;; Training

(defun saved-for-building (world computer)
  "Return the cost of the next building, COMPUTER needs and may build, as plist. Eyries, honey
trees, harbours and trading outposts only count, if there is a place for them."
  (let* ((player (player computer))
         (waiting (building-on-hold world player)))
    (if waiting
        (kind-property +overlays+ (kind waiting) :cost)
        (loop for (kind resource) in (missing-buildings world player)
              unless (or (missing-needs world player kind)
                         (and (member kind '(:eyrie :honey-tree :trading-outpost :harbour))
                              (not (find-site world computer kind resource))))
                return (kind-property +overlays+ kind :cost)))))

(defun saved-for-dragons (world player actors)
  "Return the gold, PLAYER with ACTORS saves for the next dragon, as plist."
  (when (and (< (count :dragon actors :key #'kind) (style-value player :dragons))
             (find-if (lambda (building)
                        (and (eq (kind building) :eyrie)
                             (finished-p building)
                             (null (queue building))))
                      (player-buildings world player)))
    (list :gold (getf (kind-property +actors+ :dragon :cost) :gold 0))))

(defun leaves-place-p (world player kind actors)
  "Return true, if training KIND leaves enough places for the dragons, PLAYER with ACTORS still
wants to have. That only matters, if it has all of its farms, see +COMPUTER-FARMS+."
  (let ((fed (actors-fed world player)))
    (or (member kind '(:farmer :dragon))
        (null fed)
        (< fed (* (style-value player :farms) +actors-per-farm+))
        (< (+ (actors-number world player)
              (max 0 (- (style-value player :dragons) (count :dragon actors :key #'kind))))
           fed))))

(defun leaves-savings-p (player kind savings)
  "Return true, if training KIND doesn't use anything, that is needed for SAVINGS."
  (loop for (resource amount) on (kind-property +actors+ kind :cost) by #'cddr
        for saved = (getf savings resource 0)
        always (or (zerop saved)
                   (>= (- (resource player resource) amount) saved))))

(defun think-of-training (world computer actors farmers)
  "Return an order to train somebody in a building, that does nothing, or nil.
It is only one, as each of them has to be paid."
  (let* ((player (player computer))
         (buildings (player-buildings world player))
         (savings (saved-for-building world computer))
         (dragon-savings (saved-for-dragons world player actors))
         (waiting (loop for building in buildings
                        append (queue building)))
         (more-farmers-p (< (+ (length farmers) (count :farmer waiting))
                            (style-value player :farmers))))
    (labels ((number (kind)
               (+ (count kind actors :key #'kind) (count kind waiting)))
             (wanted-p (kind)
               (let ((appetite (kind-property +actors+ kind :eats))
                     (limit (getf (style-value player :limits) kind)))
                 (if (or appetite limit)
                     (and (or (null limit) (< (number kind) limit))
                          (>= (resource player :grain)
                              (+ (getf (kind-property +actors+ kind :cost) :grain 0)
                                 (* (style-value player :reserve)
                                    (+ (or appetite 0) (reduce #'+ actors :key #'appetite)))
                                 ;; farmers are more important
                                 (if more-farmers-p
                                     (getf (kind-property +actors+ :farmer :cost)
                                           :grain 0)
                                     0))))
                     more-farmers-p))))
      (loop for building in buildings
            for kinds = (unless (queue building)
                          (remove-if-not
                           (lambda (kind)
                             (and (wanted-p kind)
                                  ;; see THINK-OF-SHIP
                                  (null (kind-property +actors+ kind :capacity))
                                  (leaves-place-p world player kind actors)
                                  (leaves-savings-p player kind savings)
                                  (or (eq kind :dragon)
                                      (leaves-savings-p player kind dragon-savings))
                                  (not (train-problem world player building kind))))
                           (trainable-kinds building)))
            when kinds
              ;; a mixture of all kinds
              return (list :train (coords building)
                           (first (sort (copy-list kinds) #'< :key #'number)))))))

;;; Exploring

(defparameter +computer-seekers+ 8
  "How many warriors at most look for the enemies, as long as a better computer player hasn't found any.")
(defparameter +computer-spread+ 15
  "How far apart the goals of its scouts are then, in steps.")

(defun scouts-number (computer warriors)
  "Return, how many of WARRIORS, a number, explore the land for COMPUTER. Players with tactics need to know,
where somebody is, so up to half of the warriors look for it, but at most +COMPUTER-SEEKERS+."
  (let ((number (style-value (player computer) :scouts)))
    (if (and (style-value (player computer) :tactics)
             (not (style-value (player computer) :stealthy))
             (seeking-p computer))
        (max number (min +computer-seekers+ (floor warriors 2)))
        number)))

(defun scouts (computer actors)
  "Return the ones of ACTORS, who explore the land: the warriors without any task, who are
there for the longest time."
  (let ((warriors (sort (copy-list
                         (remove-if-not
                          (lambda (actor)
                            (and (null (task actor))
                                 (gethash (coords actor) (warrior-steps computer))))
                          (warriors actors)))
                        #'< :key #'id)))
    (subseq warriors 0 (min (length warriors) (scouts-number computer (length warriors))))))

(defun steps-between (from to)
  "Return the number of steps between two coords without any obstacles."
  (+ (abs (- (first from) (first to)))
     (abs (- (second from) (second to)))))

(defun frontier-p (player coords)
  "Return true, if PLAYER knows the tile at COORDS, but not all of its four neighbours."
  (let ((explored (explored player)))
    (destructuring-bind (x y) coords
      (and explored
           (plusp (aref explored x y))
           (loop for (dx dy) in '((1 0) (-1 0) (0 1) (0 -1))
                   thereis (and (array-in-bounds-p explored (+ x dx) (+ y dy))
                                (zerop (aref explored (+ x dx) (+ y dy)))))))))

(defun unknown-place (computer scout others chance)
  "Return the coords, where SCOUT should go to explore, or nil, if there is nothing left. They are known
already, but something beside them isn't: what is behind, nobody can know.
The places, where the OTHERS are going to, are left out. If there are several, CHANCE
decides."
  (let ((goals (loop for other in others
                     when (way other)
                       collect (first (last (way other)))))
        (closest nil)
        (closest-steps nil)
        (far nil)
        (number 0)
        (outwards-p (style-value (player computer) :tactics)))
    (loop for coords being the hash-keys of (warrior-steps computer)
            using (hash-value steps)
          when (and (frontier-p (player computer) coords)
                    (notany (lambda (goal)
                              (<= (steps-between goal coords)
                                  (if outwards-p +computer-spread+ +sight-distance+)))
                            goals))
            do
               (cond
                 ;; the better ones look far away soon, as nobody else is at home
                 ((or outwards-p (<= steps +computer-surroundings+))
                  (let ((way (- (steps-between coords (coords scout))
                                (if outwards-p (* 1/2 (steps-between coords (home computer))) 0))))
                    (when (or (null closest) (< way closest-steps))
                      (setf closest coords
                            closest-steps way))))
                 ;; any of them, all with the same probability
                 ((zerop (chance-below chance (incf number)))
                  (setf far coords))))
    (or closest far)))

(defun random-place (computer chance)
  "Return the coords of any explored tile, that warriors can reach, or nil. CHANCE decides."
  (let ((places (loop for coords being the hash-keys of (warrior-steps computer)
                      when (explored-p (player computer) coords)
                        collect coords)))
    (when places
      (nth (chance-below chance (length places)) places))))

(defun site-missing-p (world computer)
  "Return true, if no known place is suitable for the next building."
  (loop with player = (player computer)
        for (kind resource) in (missing-buildings world player)
        unless (missing-needs world player kind)
          return (not (find-site world computer kind resource))))

(defun think-of-exploring (world computer actors farmers)
  "Return an order for somebody without anything to do to explore the land or nil.
These are the scouts, as long as no enemies are known, or one of FARMERS, if there
are no warriors, but a place for a building is needed."
  (when (feature-p :fog-of-war)
    (let* ((scouts (scouts computer actors))
           (scout (find-if #'idle-p (or scouts farmers))))
      (when (and scout
                 (if scouts
                     (or (null (reachable-enemies world computer))
                         (site-missing-p world computer))
                     (and (notany (lambda (farmer)
                                    (and (way farmer) (null (task farmer))))
                                  farmers)
                          (site-missing-p world computer))))
        (let ((place (or (unknown-place computer scout (remove scout scouts)
                                        (chance world))
                         ;; everything is explored, but somebody may be hiding
                         (when scouts
                           (random-place computer (chance world))))))
          (when place
            (list :move (list (id scout)) place)))))))

;;; Attacking

(defun reachable-enemies (world computer)
  "Return all known actors and buildings of enemies, that all warriors can get at.
It is enough to reach a tile beside them."
  (remove-if-not (lambda (object)
                   (destructuring-bind (x y) (coords object)
                     (and (enemy-p (player computer) object)
                          (object-known-p (player computer) object)
                          (loop for (dx dy) in (cons '(0 0) +directions+)
                                  thereis (gethash (list (+ x dx) (+ y dy))
                                                   (warrior-steps computer))))))
                 (append (all-actors world)
                         (buildings world))))

(defun closest-object (objects coords)
  "Return the one of OBJECTS closest to COORDS or nil, if there are none."
  (closest-object-if (constantly t) objects coords))

(defun attack-order (attackers object)
  "Return the order for ATTACKERS to attack OBJECT, an actor or a building."
  (list :attack (mapcar #'id attackers)
        (if (typep object 'actor) (id object) (coords object))))

(defun think-of-attacking (world computer actors)
  "Return an order for the warriors, that have nothing to do, or nil.
Enemies near home are attacked by all, otherwise only a whole army leaves. The
ones, that are already out, go on to the next enemy. Players with tactics do it in another way, see
LEAD-ARMY."
  (let* ((home (home computer))
         ;; for the ones abroad see THINK-OF-EXPEDITION
         (idle (remove-if-not (lambda (warrior)
                                (and (idle-p warrior)
                                     (gethash (coords warrior)
                                              (warrior-steps computer))))
                              (warriors actors)))
         (enemies (when (and idle (not (style-value (player computer) :tactics)))
                    (reachable-enemies world computer))))
    (flet ((close-p (object)
             (<= (distance (coords object) home) +computer-home+)))
      (let ((intruders (remove-if-not #'close-p enemies))
            (at-home (remove-if-not #'close-p idle))
            ;; the scouts are on their own
            (outside (set-difference (remove-if #'close-p idle)
                                     (scouts computer actors))))
        (cond
          ((null enemies) nil)
          ((and intruders at-home)
           (attack-order at-home (closest-object intruders home)))
          (outside
           (attack-order outside
                         (closest-object enemies (coords (first outside)))))
          ((>= (length at-home) (+ (style-value (player computer) :guards)
                                    (style-value (player computer) :army)))
           (attack-order (nthcdr (style-value (player computer) :guards) at-home)
                         (closest-object enemies home))))))))

;;; Thinking

(defun think (world computer)
  "Return a list of the orders, COMPUTER wants to give now.
It doesn't change anything. There is only one new order of each sort for the
farmers, the next one follows, when it thinks again."
  (let* ((actors (player-actors world (player computer)))
         (farmers (remove-if-not #'farmer-p actors))
         (free (remove-if (lambda (farmer)
                            (and (not (eq (status farmer) :waiting))
                                 (member (first (task farmer))
                                         '(:build :search :repair :clear))))
                          farmers))
         (orders nil))
    (flet ((add (order)
             (when order
               (push order orders)
               (setf free (remove-if (lambda (farmer)
                                       (member (id farmer) (second order)))
                                     free)))))
      (add (think-of-repairing world computer farmers free))
      (add (think-of-building world computer free))
      (add (think-of-harbour world computer actors farmers free))
      (add (think-of-clearing world computer farmers free))
      (add (think-of-searching world computer farmers free))
      (add (think-of-harvesting world computer actors farmers free))
      (add (think-of-gathering world computer farmers free)))
    (let* ((attack (think-of-attacking world computer actors))
           (busy (append (second attack) (reduce #'append orders :key #'second)))
           (exploring (think-of-exploring world computer actors farmers))
           (mining (think-of-mining world computer actors)))
      (when (intersection busy (second mining))
        (setf mining nil))
      (setf busy (append (second mining) busy))
      (append (reverse orders)
              (think-of-producing world computer)
              (remove nil (list attack
                                (unless (intersection busy (second exploring))
                                  exploring)
                                mining
                                (think-of-riding actors (append (second exploring) busy))
                                (think-of-trading world computer actors)
                                (think-of-sailing world computer actors)
                                (think-of-expedition world computer actors)
                                (think-of-ship world computer actors)
                                (think-of-training world computer actors
                                                   farmers)))))))

(defun add-computer (world player)
  "Let PLAYER be controlled by the computer from now on."
  (let ((actor (first (player-actors world player))))
    (when actor
      (let ((computer (make-instance 'computer :player player
                                               :home (coords actor))))
        ;; they shouldn't all think in the same step, as the game would jerk then
        (setf (seconds-left computer)
              (mod (* (length (computers world)) +seconds-per-step+) +thinking-seconds+))
        (explore-land world computer actor)
        (push computer (computers world))
        computer))))

(defun advance-computers (world seconds)
  "Let the computer players give their orders, if it is time to think."
  (loop for computer in (computers world)
        when (<= (decf (seconds-left computer) seconds) 0)
          do
             (setf (seconds-left computer) +thinking-seconds+)
             (dolist (order (think world computer))
               (execute-order world (player computer) order))
             ;; the second one knows, what the first one has ordered
             (dolist (order (command world computer))
               (execute-order world (player computer) order))))
