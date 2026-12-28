(in-package :the-world)

;;; Harvesting, growing and eating. All rates are amounts per minute.

(defparameter +harvest-by-hand+ '(:wood 15 :stone 8 :grain 15)
  "What an actor harvests without a building.")

(defun per-minute (rate seconds)
  "Return the amount for SECONDS at RATE per minute."
  (/ (* rate seconds) 60.0))

;;; :harvest - move resources from the tile to the player, until there is nothing
;;; left. It is faster in a suitable building.

(defun harvest-rates (player tile)
  "Return a plist of the resources, PLAYER can harvest at TILE."
  (let* ((building (overlay tile))
         (rates (cond
                  ((null building) +harvest-by-hand+)
                  ((not (and (eq (owner building) player)
                             (finished-p building)))
                   nil)
                  (t (or (kind-property +overlays+ (kind building) :harvests)
                         +harvest-by-hand+))))
         (growing (and building
                       (kind-property +overlays+ (kind building) :grows))))
    (loop for (resource rate) on rates by #'cddr
          for amount = (known-resource player tile resource)
          ;; hidden resources have to be found before
          when (and amount
                    (or (plusp amount) (getf growing resource)))
            collect resource
            and collect rate)))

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
             (incf (resource player resource) amount))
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
