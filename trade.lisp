(in-package :the-world)

;;; Trade: caravans go to and fro between a trading outpost and a partner, a village, a city or the
;;; trading outpost of an ally. Each time they come back, their owner gets gold for the time, they
;;; were away. So the way may be long or short, only its safety matters.

(defparameter +trading-places+ '(:village :city)
  "The kinds of tiles, everybody can trade with.")
(defparameter +trade-rate+ 5
  "How much gold a caravan brings for each minute, it was away. A farmer in a mine gets twice as much,
see :HARVESTS of :MINE in +OVERLAYS+.")
(defparameter +trade-bonus+ 1/50
  "How much more gold a caravan brings for each tile between the outpost and the partner: with 1/50, it is
twice as much for 50 tiles.")

(defun trading-outpost-p (building)
  "Return true, if BUILDING (or nil) is a finished trading outpost."
  (and building
       (eq (kind building) :trading-outpost)
       (finished-p building)))

(defun trading-partner-p (player tile)
  "Return true, if caravans of PLAYER can trade at TILE: a village, a city or the trading outpost of an
ally."
  (let ((building (overlay tile)))
    (or (and (member (kind tile) +trading-places+) t)
        (and (trading-outpost-p building)
             (not (eq (owner building) player))
             (allied-p player (owner building))))))

(defun home-outpost (world player actor coords)
  "Return the trading outpost of PLAYER, from where ACTOR can trade with COORDS, the closest one to
ACTOR, or nil. There has to be a way without mountains and water."
  (let ((land (land-at world coords)))
    (when (and land (eql land (land-at world (coords actor))))
      (closest-object-if (lambda (building)
                           (and (trading-outpost-p building)
                                (eq (owner building) player)
                                (not (equal (coords building) coords))
                                (eql land (land-at world (coords building)))))
                         (buildings world) (coords actor)))))

(defun trade-problem (world player actor coords)
  "Return, why ACTOR of PLAYER can't trade with COORDS, or nil. It is :impossible, if there is nobody to
trade with, or :outpost, if there is no trading outpost, or no way from there."
  (let ((tile (get-tile (playfield world) coords)))
    (cond
      ((not (and tile (trading-partner-p player tile))) :impossible)
      ((not (home-outpost world player actor coords)) :outpost))))

;;; :trade - go to and fro. The arguments are the coords of the partner and of the outpost, and the
;;; number of the step of time, when the caravan has left the outpost. The place of the task is the one
;;; of both, where it goes to.

(defmethod task-possible-p (world player (name (eql :trade)) coords &rest arguments)
  (destructuring-bind (partner home left-at) arguments
    (declare (ignore left-at))
    (let ((outpost (overlay (get-tile (playfield world) home))))
      (and (member coords arguments :test #'equal)
           (trading-partner-p player (get-tile (playfield world) partner))
           (trading-outpost-p outpost)
           (eq (owner outpost) player)))))

(defun trade-factor (partner home)
  "Return, how many times as much gold per minute the trade between the coords PARTNER and HOME brings as
one beside the outpost. Detours don't count."
  (+ 1 (* +trade-bonus+ (distance partner home))))

(defun trade-profit (world partner home left-at)
  "Return the gold for a caravan, that has left its outpost at HOME for PARTNER at the step LEFT-AT."
  (* (trade-factor partner home)
     (per-minute +trade-rate+ (* +seconds-per-step+ (- (step-number world) left-at)))))

(defmethod work-on-task (world actor seconds (name (eql :trade)) coords &rest arguments)
  (destructuring-bind (partner home left-at) arguments
    ;; loading and unloading takes some time
    (when (<= (decf (task-seconds actor) seconds) 0)
      (when (equal coords home)
        (incf (resource (owner actor) :gold) (trade-profit world partner home left-at)))
      t)))

(defun next-trade (world actor coords arguments)
  "Return the task for ACTOR, whose task to trade at COORDS is over: the way back, or nil, if it couldn't
get there or the trade isn't possible any more."
  (destructuring-bind (partner home left-at) arguments
    (when (and (equal (coords actor) coords)
               (apply #'task-possible-p world (owner actor) :trade coords arguments))
      (if (equal coords home)
          (list :trade partner partner home (step-number world))
          (list :trade home partner home left-at)))))

(defun send-caravans (world player actors coords)
  "Let ACTORS of PLAYER trade with COORDS, each from the closest trading outpost. Return true, if at
least one of them can do it."
  (loop with sent-p = nil
        for actor in actors
        unless (trade-problem world player actor coords)
          do
             (give-task world (list actor) :trade coords coords
                        (coords (home-outpost world player actor coords))
                        (step-number world))
             (setf sent-p t)
        finally
           (return sent-p)))

(defun trade-route (actor)
  "Return the coords of the partner and the outpost of ACTOR as list, or nil, if it doesn't trade."
  (destructuring-bind (&optional name coords partner home &rest rest) (task actor)
    (declare (ignore coords rest))
    (when (eq name :trade)
      (list partner home))))

(defun caravans-of (world outpost)
  "Return the actors, that trade from the building OUTPOST."
  (remove-if-not (lambda (actor)
                   (and (eq (owner actor) (owner outpost))
                        (equal (second (trade-route actor)) (coords outpost))))
                 (all-actors world)))
