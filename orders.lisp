(in-package :the-world)

;;; Orders are the only way for players to change the world. An order is a list
;;; of its name and arguments, consisting of plain data only (ids, coords and
;;; keywords, no objects). So it doesn't matter, if it comes from the GUI, from a
;;; computer player or via network.

(defgeneric perform-order (world player name &rest arguments)
  (:documentation "Perform the order NAME of PLAYER, if it is allowed.
Return true, if it has been performed.")
  (:method (world player name &rest arguments)
    (declare (ignore world player name arguments))
    nil))

(defun execute-order (world player order)
  "Perform ORDER, f.e. (:move (17 23) (12 40)), given by PLAYER.
Return true, if it has been performed."
  (apply #'perform-order world player order))

(defun own-actors (world player ids)
  "Return the actors with IDS, that belong to PLAYER."
  (loop for id in ids
        for actor = (find-actor world id)
        when (and actor (eq (owner actor) player))
          collect actor))

(defmethod perform-order (world player (name (eql :move)) &rest arguments)
  "(:move ids coords) Send the own actors with IDS to COORDS. They move together."
  (destructuring-bind (ids coords) arguments
    (let ((actors (own-actors world player ids)))
      (when (and actors (get-tile (playfield world) coords))
        (mapc #'stop-task actors)
        (move-together actors)
        (send-actors world actors coords)
        t))))

(defmethod perform-order (world player (name (eql :move-on)) &rest arguments)
  "(:move-on ids coords) Send the own actors with IDS to COORDS, after they have finished the way
they are on. Who isn't just walking goes there at once."
  (destructuring-bind (ids coords) arguments
    (let ((actors (own-actors world player ids)))
      (when (and actors (get-tile (playfield world) coords))
        (let ((walking (remove-if-not #'just-walking-p actors))
              (others (remove-if #'just-walking-p actors)))
          (mapc #'stop-task others)
          (move-together actors)
          (send-actors world others coords)
          (lengthen-ways world walking coords))
        t))))

(defun order-task (world player ids name coords &rest arguments)
  "Give the task NAME to the actors of PLAYER with IDS, that are able to do it."
  (let ((actors (remove-if-not (lambda (actor) (able-p actor name))
                               (own-actors world player ids))))
    (when (and actors
               (get-tile (playfield world) coords)
               (apply #'task-possible-p world player name coords arguments))
      (apply #'give-task world actors name coords arguments)
      t)))

(defmethod perform-order (world player (name (eql :search)) &rest arguments)
  "(:search ids coords &optional corner) Let the own actors with IDS search for gold
at COORDS or in the whole area between COORDS and the opposite CORNER."
  (destructuring-bind (ids coords &optional corner) arguments
    (if (or (null corner) (equal coords corner))
        (order-task world player ids :search coords)
        (let ((actors (remove-if-not (lambda (actor) (able-p actor :search))
                                     (own-actors world player ids)))
              (area (list coords corner)))
          (when (searchable-coords world player actors area)
            (search-area world actors area))))))

(defmethod perform-order (world player (name (eql :harvest)) &rest arguments)
  "(:harvest ids coords &optional resource) Let the own actors with IDS harvest at
COORDS: RESOURCE or, without it, what is chosen for the building. If it is unfinished, they
build it first."
  (destructuring-bind (ids coords &optional resource) arguments
    (let* ((tile (get-tile (playfield world) coords))
           (unfinished (and tile (unfinished-building player tile)))
           ;; dwarfs only dig
           (ids (when tile
                  (loop for actor in (own-actors world player ids)
                        when (or unfinished (useful-in-p actor (overlay tile)))
                          collect (id actor)))))
      (cond
        (unfinished
         (perform-order world player :build ids (kind unfinished) coords))
        ((null resource)
         (order-task world player ids :harvest coords))
        ((and tile (not (product-problem player tile resource)))
         (order-task world player ids :harvest coords resource))))))

(defmethod perform-order (world player (name (eql :gather)) &rest arguments)
  "(:gather ids resource coords) Let the own actors with IDS gather RESOURCE by hand at COORDS."
  (destructuring-bind (ids resource coords) arguments
    (order-task world player ids :gather coords resource)))

(defmethod perform-order (world player (name (eql :repair)) &rest arguments)
  "(:repair ids coords) Let the own actors with IDS repair the building at COORDS."
  (destructuring-bind (ids coords) arguments
    (order-task world player ids :repair coords)))

(defmethod perform-order (world player (name (eql :clear)) &rest arguments)
  "(:clear ids coords) Let the own actors with IDS clear up the garbage at COORDS."
  (destructuring-bind (ids coords) arguments
    (order-task world player ids :clear coords)))

(defmethod perform-order (world player (name (eql :anchor)) &rest arguments)
  "(:anchor ids coords) Let the own ships with IDS anchor at COORDS."
  (destructuring-bind (ids coords) arguments
    (order-task world player ids :anchor coords)))

(defmethod perform-order (world player (name (eql :board)) &rest arguments)
  "(:board ids ship-id) Let the own actors with IDS get on board of an anchored ship.
Only as many go there as there is space for."
  (destructuring-bind (ids ship-id) arguments
    (let ((ship (first (own-actors world player (list ship-id)))))
      (when (and ship (capacity ship) (anchored-p ship))
        (send-aboard world (own-actors world player ids) ship)))))

(defmethod perform-order (world player (name (eql :unload)) &rest arguments)
  "(:unload ids &optional kind) Let everybody on board of the own anchored ships with
IDS go ashore, or only one actor of KIND."
  (destructuring-bind (ids &optional kind) arguments
    (unload world (own-actors world player ids) kind)))

(defmethod perform-order (world player (name (eql :mount)) &rest arguments)
  "(:mount ids mount-ids) Let the own actors with IDS ride: the closest ones of the own mounts with
MOUNT-IDS come and pick them up."
  (destructuring-bind (ids mount-ids) arguments
    (send-mounts world (own-actors world player mount-ids)
                 (remove-if-not (lambda (actor) (able-p actor :mount))
                                (own-actors world player ids)))))

(defmethod perform-order (world player (name (eql :dismount)) &rest arguments)
  "(:dismount ids) Let the riders of the own mounts with IDS get off."
  (destructuring-bind (ids) arguments
    ;; all of them, not only the first one
    (some #'identity (mapcar (lambda (mount) (dismount world mount))
                             (own-actors world player ids)))))

(defmethod perform-order (world player (name (eql :trade)) &rest arguments)
  "(:trade ids coords) Let the own caravans with IDS go to and fro between the closest own trading outpost
and COORDS, where there is a village, a city or the trading outpost of an ally."
  (destructuring-bind (ids coords) arguments
    (send-caravans world player
                   (remove-if-not (lambda (actor) (able-p actor :trade))
                                  (own-actors world player ids))
                   coords)))

(defmethod perform-order (world player (name (eql :build)) &rest arguments)
  "(:build ids kind coords) Let the own actors with IDS, that are able to, build a building of KIND.
It has to be affordable now, unless it is already there, but unfinished."
  (destructuring-bind (ids kind coords) arguments
    (unless (build-problem world player kind coords)
      (order-task world player
                  ;; dwarfs only build mines
                  (loop for actor in (own-actors world player ids)
                        when (can-build-p actor kind)
                          collect (id actor))
                  :build coords kind))))

(defmethod perform-order (world player (name (eql :attack)) &rest arguments)
  "(:attack ids target &optional attack) Let the own actors with IDS attack TARGET.
It is the id of an actor or the coords of a building. ATTACK is the preferred one
of their attacks. For a healing spell, TARGET is an own actor."
  (destructuring-bind (ids target &optional attack) arguments
    (let ((object (find-target world target))
          (actors (remove-if-not (lambda (actor)
                                   (if attack
                                       (member attack (attacks actor))
                                       (attacks actor)))
                                 (own-actors world player ids))))
      (when (and object actors (possible-target-p player object attack))
        (dolist (actor actors)
          (stop-task actor)
          (set-target actor object :ordered-p t :attack attack))
        (move-together actors)
        t))))

(defmethod perform-order (world player (name (eql :train)) &rest arguments)
  "(:train coords kind) Train an actor of KIND in the own building at COORDS."
  (destructuring-bind (coords kind) arguments
    (let* ((tile (get-tile (playfield world) coords))
           (building (and tile (overlay tile))))
      (unless (train-problem world player building kind)
        (train-actor building kind)
        t))))

(defmethod perform-order (world player (name (eql :send-trained)) &rest arguments)
  "(:send-trained coords target) Let everybody, who is trained in the own building at COORDS from now on,
go to the coords TARGET. If it is the building itself, they stay there."
  (destructuring-bind (coords target) arguments
    (let* ((tile (get-tile (playfield world) coords))
           (building (and tile (overlay tile))))
      (when (and building
                 (eq (owner building) player)
                 (trains-p building)
                 (get-tile (playfield world) target))
        (setf (target-coords building) (unless (equal target coords) target))
        t))))

(defmethod perform-order (world player (name (eql :stop-training)) &rest arguments)
  "(:stop-training coords) Let nobody be trained any more in the own building at COORDS."
  (destructuring-bind (coords) arguments
    (let* ((tile (get-tile (playfield world) coords))
           (building (and tile (overlay tile))))
      (when (and building (eq (owner building) player) (queue building))
        (stop-training building)
        t))))

(defmethod perform-order (world player (name (eql :produce)) &rest arguments)
  "(:produce coords resource) Let all harvest RESOURCE in the own building at COORDS."
  (destructuring-bind (coords resource) arguments
    (let ((tile (get-tile (playfield world) coords)))
      (when (and tile (not (product-problem player tile resource)))
        (choose-product world (overlay tile) resource)
        t))))

;;; The following orders are for trying things out. They are only possible, if the
;;; feature :TESTING is on.

(defmethod perform-order (world player (name (eql :place-actor)) &rest arguments)
  "(:place-actor kind coords) Create an actor of KIND at COORDS."
  (destructuring-bind (kind coords) arguments
    (when (and (feature-p :testing)
               (assoc kind +actors+)
               (get-tile (playfield world) coords))
      (place-actor world player kind coords)
      t)))

(defmethod perform-order (world player (name (eql :change-tile)) &rest arguments)
  "(:change-tile kind coords) Change the tile at COORDS to KIND."
  (destructuring-bind (kind coords) arguments
    (let ((tile (get-tile (playfield world) coords)))
      (when (and (feature-p :testing) tile (assoc kind +tiles+))
        (change-tile tile kind (chance world))
        t))))
