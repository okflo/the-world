(in-package :the-world)

;;; Harvesting, growing and eating. All rates are amounts per minute.

(defun per-minute (rate seconds)
  "Return the amount for SECONDS at RATE per minute."
  (/ (* rate seconds) 60.0))

;;; :harvest - move resources from the tile to the player, until there is nothing
;;; left. It is only possible in a suitable building.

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

(defun harvest-rates (player tile)
  "Return a plist of the resources, PLAYER harvests at TILE.
It is only one, see CURRENT-PRODUCT."
  (let ((resource (current-product player tile)))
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
  (declare (ignore arguments))
  (let ((tile (get-tile (playfield world) coords))
        (player (owner actor)))
    (loop for (resource rate) on (harvest-rates player tile) by #'cddr
          for amount = (min (per-minute rate seconds) (resource tile resource))
          do
             (decf (resource tile resource) amount)
             (incf (resource player resource) amount)
             (pushnew resource (harvested player)))
    ;; it ends, when it isn't possible any more
    nil))

(defun workers (world building)
  "Return the actors working on BUILDING: finishing it or harvesting in it."
  (let ((name (if (finished-p building) :harvest :build)))
    (remove-if-not (lambda (actor)
                     (and (eq (status actor) :working)
                          (eq (first (task actor)) name)
                          (eq (owner actor) (owner building))))
                   (get-actors world (coords building)))))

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
        for need = (loop for actor being the hash-values of (actors world)
                         when (eq (owner actor) player)
                           sum (per-minute (appetite actor) seconds))
        for hungry-p = (> need (resource player :grain))
        do
           (decf (resource player :grain) (min need (resource player :grain)))
           (setf (hungry-p player) hungry-p)))

(defun advance-economy (world seconds)
  (loop for building in (buildings world)
        do
           (grow-resources world building seconds))
  (feed-actors world seconds))
