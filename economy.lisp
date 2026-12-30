(in-package :the-world)

;;; Harvesting, growing and eating. All rates are amounts per minute.

(defun per-minute (rate seconds)
  "Return the amount for SECONDS at RATE per minute."
  (/ (* rate seconds) 60.0))

;;; :harvest - move resources from the tile to the player, until there is nothing
;;; left. It is only possible in a suitable building. Its argument is optional: the
;;; resource, the actor has to harvest there.

(defun harvestable-kinds (building)
  "Return the kinds of resources, that can be harvested in BUILDING."
  (loop for (resource) on (kind-property +overlays+ (kind building) :harvests)
          by #'cddr
        collect resource))

(defun product-problem (player tile resource)
  "Return, why PLAYER can't harvest RESOURCE in the building on TILE, or nil.
It is one of :impossible, :unknown (hidden resources have to be found before) and
:empty."
  (let ((building (overlay tile)))
    (if (and building
             (eq (owner building) player)
             (finished-p building)
             (member resource (harvestable-kinds building)))
        (let ((amount (known-resource player tile resource)))
          (cond
            ((null amount) :unknown)
            ((plusp amount) nil)
            ((getf (kind-property +overlays+ (kind building) :grows) resource)
             nil)
            (t :empty)))
        :impossible)))

(defun current-product (player tile)
  "Return the resource, PLAYER harvests in the building on TILE, or nil.
It is the chosen one. If there is nothing left of it, it is the first other one."
  (let ((building (overlay tile)))
    (when building
      (find-if-not (lambda (resource) (product-problem player tile resource))
                   (cons (product building) (harvestable-kinds building))))))

(defun diligence (actor resource)
  "Return, how many times as much of RESOURCE as others ACTOR harvests in buildings. It is 0, if it
can't do it, see :HARVESTS in +ACTORS+."
  (let ((harvests (kind-property +actors+ (kind actor) :harvests)))
    (if harvests
        (getf harvests resource 0)
        1)))

(defun useful-in-p (actor building)
  "Return true, if ACTOR is able to harvest anything in BUILDING (or nil)."
  (and building
       (able-p actor :harvest)
       (some (lambda (resource) (plusp (diligence actor resource)))
             (harvestable-kinds building))))

(defun harvest-rates (player tile &optional choice)
  "Return a plist of the resources, PLAYER harvests at TILE.
It is only one: the CHOICE of the actor, or, without any or if it isn't possible any
more, the one of the building, see CURRENT-PRODUCT."
  (let ((resource (if (and choice (not (product-problem player tile choice)))
                      choice
                      (current-product player tile))))
    (when resource
      (list resource
            (getf (kind-property +overlays+ (kind (overlay tile)) :harvests)
                  resource)))))

(defmethod task-possible-p (world player (name (eql :harvest)) coords
                            &rest arguments)
  (declare (ignore arguments))
  (let ((tile (get-tile (playfield world) coords)))
    (and tile (harvest-rates player tile) t)))

(defmethod work-on-task (world actor seconds (name (eql :harvest)) coords
                         &rest arguments)
  (let ((tile (get-tile (playfield world) coords))
        (player (owner actor)))
    (loop for (resource rate) on (harvest-rates player tile (first arguments))
            by #'cddr
          for amount = (min (per-minute (* rate (diligence actor resource)) seconds)
                            (resource tile resource))
          do
             (decf (resource tile resource) amount)
             (incf (resource player resource) amount)
             (pushnew resource (harvested player)))
    ;; it ends, when it isn't possible any more
    nil))

(defun actor-product (world actor)
  "Return the resource, ACTOR is harvesting or gathering or going to do so, or nil."
  (destructuring-bind (&optional name coords choice &rest rest) (task actor)
    (declare (ignore rest))
    (case name
      (:harvest (first (harvest-rates (owner actor)
                                      (get-tile (playfield world) coords)
                                      choice)))
      (:gather choice))))

;;; :gather - collect a resource by hand, where there is no building. It is very slow, but
;;; costs nothing, so nobody is stuck without the resources for a sawmill. Its argument is the
;;; resource.

(defparameter +gathering+ '(:wood 10 :stone 5 :grain 10)
  "The resources, that can be gathered by hand, and how much of it each actor gets per minute.")

(defun gatherable-kinds ()
  "Return the kinds of resources, that can be gathered by hand."
  (loop for (resource) on +gathering+ by #'cddr
        collect resource))

(defun gather-problem (tile resource)
  "Return, why RESOURCE can't be gathered on TILE, or nil. It is one of :impossible, :occupied and
:empty."
  (cond
    ((not (and tile (getf +gathering+ resource))) :impossible)
    ((overlay tile) :occupied)
    ((not (plusp (resource tile resource))) :empty)))

(defmethod task-possible-p (world player (name (eql :gather)) coords
                            &rest arguments)
  (declare (ignore player))
  (not (gather-problem (get-tile (playfield world) coords) (first arguments))))

(defmethod work-on-task (world actor seconds (name (eql :gather)) coords
                         &rest arguments)
  (let* ((tile (get-tile (playfield world) coords))
         (resource (first arguments))
         (amount (min (per-minute (getf +gathering+ resource) seconds)
                      (resource tile resource))))
    (decf (resource tile resource) amount)
    (incf (resource (owner actor) resource) amount)
    (pushnew resource (harvested (owner actor)))
    ;; it ends, when nothing is left
    nil))

(defun choose-product (world building resource)
  "Let everybody in BUILDING harvest RESOURCE, whatever they have chosen before."
  (setf (product building) resource)
  (loop for actor in (all-actors world)
        when (and (eq (owner actor) (owner building))
                  (eq (first (task actor)) :harvest)
                  (equal (second (task actor)) (coords building)))
          do
             (setf (task actor) (list :harvest (coords building)))))

(defun workers (world building)
  "Return the actors working on BUILDING: finishing it, harvesting in it or, if it is
garbage, clearing it up."
  (let ((name (cond
                ((garbage-p building) :clear)
                ((finished-p building) :harvest)
                (t :build))))
    (remove-if-not (lambda (actor)
                     (and (eq (status actor) :working)
                          (eq (first (task actor)) name)
                          (or (garbage-p building)
                              (eq (owner actor) (owner building)))))
                   (get-actors world (coords building)))))

(defun products-in-work (world building)
  "Return a plist: the resources harvested in BUILDING and by how many actors.
If nobody is there, it is the one, they would harvest, and 0."
  (let ((products nil))
    (when (finished-p building)
      (dolist (actor (workers world building))
        (incf (getf products (actor-product world actor) 0)))
      (or (loop for resource in (harvestable-kinds building)
                for number = (getf products resource)
                when number
                  collect resource
                  and collect number)
          (let ((product (current-product (owner building)
                                          (get-tile (playfield world)
                                                    (coords building)))))
            (when product
              (list product 0)))))))

(defun paused-p (world building)
  "Return true, if BUILDING is unfinished and nobody is working on it."
  (and (not (finished-p building))
       (null (workers world building))))

(defun exhausted-p (world building)
  "Return true, if BUILDING is for harvesting, but there is nothing left to do so.
Only what its owner knows counts: an exhausted mine is useful again, after gold has
been found there. Where resources grow, a building never is exhausted."
  (and (finished-p building)
       (kind-property +overlays+ (kind building) :harvests)
       (null (harvest-rates (owner building)
                            (get-tile (playfield world) (coords building))))))

(defun empty-p (world building)
  "Return true, if there is nothing left at all to harvest in BUILDING.
Other than EXHAUSTED-P, this takes into account, what its owner hasn't found yet."
  (let ((tile (get-tile (playfield world) (coords building))))
    (and (finished-p building)
         (harvestable-kinds building)
         (null (kind-property +overlays+ (kind building) :grows))
         (notany (lambda (resource) (plusp (resource tile resource)))
                 (harvestable-kinds building)))))

(defun leave-empty-buildings (world)
  "Replace all buildings, that are empty, by garbage. Who is still trained there, gets ready
before."
  (dolist (building (remove-if-not (lambda (building)
                                     (and (null (queue building)) (empty-p world building)))
                                   (buildings world)))
    (leave-garbage world building)))

;;; Growing

(defun resource-limit (tile resource)
  "Return, up to which amount RESOURCE grows on TILE."
  (* (getf (kind-property +tiles+ (kind tile) :resources) resource 0)
     (+ 1 +resource-variation+)))

(defun grow-resources (world building seconds)
  "Let the resources of the tile of BUILDING grow for SECONDS."
  (when (finished-p building)
    (let ((tile (get-tile (playfield world) (coords building))))
      (loop for (resource rate) on (kind-property +overlays+ (kind building)
                                                  :grows)
              by #'cddr
            for amount = (resource tile resource)
            for limit = (resource-limit tile resource)
            when (< amount limit)
              do
                 (setf (resource tile resource)
                       (min limit (+ amount (per-minute rate seconds))))))))

;;; Eating

(defun feed-actors (world seconds)
  "Let the actors of all players eat grain of their stock for SECONDS."
  (loop for player in (players world)
        for need = (loop for actor in (all-actors world)
                         when (eq (owner actor) player)
                           sum (per-minute (reduce #'+ (party-of actor) :key #'appetite)
                                           seconds))
        for hungry-p = (> need (resource player :grain))
        do
           (decf (resource player :grain) (min need (resource player :grain)))
           (setf (hungry-p player) hungry-p)))

(defun advance-economy (world seconds)
  "Let resources grow, empty buildings become garbage and everybody eat for SECONDS."
  (loop for building in (buildings world)
        do
           (grow-resources world building seconds))
  (leave-empty-buildings world)
  (feed-actors world seconds))
