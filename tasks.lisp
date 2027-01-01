(in-package :the-world)

;;; Tasks: work, actors do at a certain place. They go there first.

(defparameter +tasks+
  '((:search :seconds 10)
    (:build)
    (:harvest)
    (:gather)
    (:repair)
    (:clear)
    (:anchor)
    (:board)
    (:mount)
    (:pick-up)
    (:trade :seconds 4))
  "All kinds of tasks with their properties:
:SECONDS  time needed, when having arrived, if it is always the same.
Which actors are able to do them is defined by :TASKS in +ACTORS+, only :BOARD is for
all, that ships can carry, :MOUNT for the ones, that can ride, and :PICK-UP for their mounts.")

(defun able-p (actor name)
  "Return true, if ACTOR is able to do the task NAME."
  (case name
    (:board (boardable-p actor))
    (:mount (rides-p (kind actor)))
    (:pick-up (mount-p actor))
    (t (member name (kind-property +actors+ (kind actor) :tasks)))))

;; Both have to be defined for each task. ARGUMENTS are those of GIVE-TASK.
(defgeneric task-possible-p (world player name coords &rest arguments)
  (:documentation "Return true, if PLAYER can have the task NAME done at COORDS."))

(defgeneric work-on-task (world actor seconds name coords &rest arguments)
  (:documentation "Let ACTOR work on the task NAME at COORDS for SECONDS.
Return true, if it is finished."))

(defun give-task (world actors name coords &rest arguments)
  "Send ACTORS to COORDS to do the task NAME there."
  (mapc #'forget-target actors)
  (send-actors world actors coords)
  (loop for actor in actors
        do
           (setf (group-pace actor) nil
                 (task actor) (list* name coords arguments)
                 (task-seconds actor) (kind-property +tasks+ name :seconds 0))))

(defun stop-task (actor)
  "Let ACTOR forget its task and its target. It still finishes its way."
  (forget-target actor)
  (setf (task actor) nil
        (group-pace actor) nil)
  (unless (way actor)
    (setf (status actor) :idle)))

(defun next-task (world actor name coords arguments)
  "Return the task to do for ACTOR after the task NAME at COORDS or nil.
If it is searching in an area, it is the next tile there, if it is trading, the way back. Otherwise, after building,
searching, repairing or gathering it goes on with the own building there: finish it or harvest in it."
  (or (when (eq name :trade)
        (next-trade world actor coords arguments))
      (when (and (eq name :search) arguments)
        (next-search world actor (first arguments)
                     ;; it may be, that the tile wasn't reachable
                     (cons coords (second arguments))))
      (task-in-building world actor name coords)))

(defun task-in-building (world actor name coords)
  "Return the task for ACTOR, having done NAME, in the own building at COORDS or nil."
  (let ((building (overlay (get-tile (playfield world) coords))))
    (when (and (member name '(:build :search :repair :gather))
               building
               (eq (owner building) (owner actor)))
      (cond
        ((and (not (finished-p building))
              (can-build-p actor (kind building)))
         (list :build coords (kind building)))
        ((and (kind-property +overlays+ (kind building) :harvests)
              (able-p actor :harvest)
              (task-possible-p world (owner actor) :harvest coords))
         (list :harvest coords))))))

(defun advance-task (world actor seconds)
  "Let ACTOR work on its task for SECONDS."
  (destructuring-bind (name coords &rest arguments) (task actor)
    ;; go on, unless the place is not reachable, somebody else was faster or it is
    ;; finished
    (when (or (not (equal (coords actor) coords))
              (not (apply #'task-possible-p world (owner actor) name coords
                          arguments))
              (progn
                (setf (status actor) :working)
                (apply #'work-on-task world actor seconds name coords arguments)))
      (stop-task actor)
      (let ((next (next-task world actor name coords arguments)))
        (when next
          (apply #'give-task world (list actor) next))))))

(defun advance-tasks (world seconds)
  "Let all actors, that have arrived, work on their tasks for SECONDS."
  (loop for actor in (all-actors world)
        ;; who is attacked, has to defend itself first
        when (and (task actor) (not (way actor)) (not (target actor)))
          do
             (advance-task world actor seconds)))

;;; :search - find out, if there are hidden resources. Its arguments are optional:
;;; an area, that is a list of the coords of two opposite corners, where it searches
;;; one tile after another, and a list of the coords to leave out.

(defun searched-p (player coords)
  "Return true, if PLAYER has already searched the tile at COORDS."
  (gethash coords (searched player)))

(defmethod task-possible-p (world player (name (eql :search)) coords
                            &rest arguments)
  (declare (ignore arguments))
  (not (searched-p player coords)))

(defmethod work-on-task (world actor seconds (name (eql :search)) coords
                         &rest arguments)
  (declare (ignore arguments))
  (when (<= (decf (task-seconds actor) seconds) 0)
    (setf (gethash coords (searched (owner actor))) t)))

(defun area-coords (area)
  "Return a list of all coords in AREA, a list of two opposite corners."
  (destructuring-bind ((x1 y1) (x2 y2)) area
    (loop for y from (min y1 y2) to (max y1 y2)
          append (loop for x from (min x1 x2) to (max x1 x2)
                       collect (list x y)))))

(defun searchable-coords (world player actors area)
  "Return the coords in AREA, that PLAYER hasn't searched and ACTORS can enter."
  (remove-if-not (lambda (coords)
                   (let ((tile (get-tile (playfield world) coords)))
                     (and tile
                          (not (searched-p player coords))
                          (some (lambda (actor) (can-enter-p actor tile))
                                actors))))
                 (area-coords area)))

(defun next-search (world actor area left-out)
  "Return the task for ACTOR to search the closest tile left in AREA or nil.
Tiles, where another one of the same player is going to search, don't count."
  (let ((taken (append left-out
                       (loop for other in (all-actors world)
                             when (and (not (eq other actor))
                                       (eq (owner other) (owner actor))
                                       (eq (first (task other)) :search))
                               collect (second (task other)))))
        (best nil))
    (dolist (coords (searchable-coords world (owner actor) (list actor) area))
      (when (and (not (member coords taken :test #'equal))
                 (or (null best)
                     (< (distance coords (coords actor))
                        (distance best (coords actor)))))
        (setf best coords)))
    (when best
      (list :search best area left-out))))

(defun search-area (world actors area)
  "Let ACTORS search the tiles of AREA. Return true, if there is something to do."
  ;; everybody gets another tile, so forget the old ones first
  (mapc #'stop-task actors)
  (loop with possible-p = nil
        for actor in actors
        for task = (next-search world actor area nil)
        when task
          do
             (apply #'give-task world (list actor) task)
             (setf possible-p t)
        finally
           (return possible-p)))

(defun known-resource (player tile resource)
  "Return the amount of RESOURCE of TILE or nil, if PLAYER doesn't know it."
  (when (or (not (member resource +hidden-resources+))
            (searched-p player (coords tile)))
    (resource tile resource)))

;;; :build - build a building. The first actor, who arrives, pays for it. If the resources
;;; aren't there any more, the building is on hold, until they are. If it is left unfinished, it
;;; can be continued. Several actors are faster.

(defun buildable-kinds ()
  "Return the kinds of buildings, that can be built."
  (loop for (kind) in +overlays+
        when (kind-property +overlays+ kind :cost)
          collect kind))

(defun building-pace (actor kind)
  "Return, how many times as fast as others ACTOR builds a building of KIND. It is 0, if it can't do
it, see :BUILDS in +ACTORS+."
  (let ((builds (kind-property +actors+ (kind actor) :builds)))
    (cond
      ((not (able-p actor :build)) 0)
      (builds (getf builds kind 0))
      (t 1))))

(defun can-build-p (actor kind)
  "Return true, if ACTOR is able to build a building of KIND."
  (plusp (building-pace actor kind)))

(defun missing-needs (world player kind)
  "Return the part of :NEEDS of the building KIND, that PLAYER doesn't have."
  (remove-if (lambda (need)
               (if (member need +resources+)
                   (member need (harvested player))
                   (find-if (lambda (building)
                              (and (eq (kind building) need)
                                   (eq (owner building) player)
                                   (finished-p building)))
                            (buildings world))))
             (kind-property +overlays+ kind :needs)))

(defun beside-p (world coords terrain)
  "Return true, if one of the four neighbours of COORDS belongs to TERRAIN."
  (destructuring-bind (x y) coords
    (loop for (dx dy) in '((1 0) (-1 0) (0 1) (0 -1))
          for tile = (get-tile (playfield world) (list (+ x dx) (+ y dy)))
            thereis (and tile (terrain-includes-p terrain (kind tile))))))

(defun build-problem (world player kind coords)
  "Return, why PLAYER can't build a building of KIND at COORDS, or nil.
It is one of :impossible, :occupied, :needs, :ground, :beside, :far and :cost."
  (let ((tile (get-tile (playfield world) coords)))
    (cond
      ((not (and tile (member kind (buildable-kinds)))) :impossible)
      ((overlay tile)
       (let ((building (overlay tile)))
         ;; an own unfinished one can be continued
         (unless (and (eq (kind building) kind)
                      (eq (owner building) player)
                      (not (finished-p building)))
           :occupied)))
      ((missing-needs world player kind) :needs)
      ((not (member (kind tile) (kind-property +overlays+ kind :ground)))
       :ground)
      ((let ((terrain (kind-property +overlays+ kind :beside)))
         (and terrain (not (beside-p world coords terrain))))
       :beside)
      ((not (near-home-p world player kind coords)) :far)
      ((not (affordable-p player (kind-property +overlays+ kind :cost)))
       :cost))))

(defun unfinished-building (player tile)
  "Return the building of PLAYER on TILE, if it is still unfinished, or nil."
  (let ((building (overlay tile)))
    (when (and building
               (eq (owner building) player)
               (not (finished-p building)))
      building)))

(defun missing-for-building (building)
  "Return a plist of the resources, that are still missing to pay for BUILDING, nil, if it is paid."
  (when (unpaid-p building)
    (loop for (resource amount) on (kind-property +overlays+ (kind building) :cost) by #'cddr
          for missing = (- amount (resource (owner building) resource))
          when (plusp missing)
            collect resource
            and collect (ceiling missing))))

(defun start-building (building)
  "Let the owner of BUILDING pay for it, if it isn't paid yet. Return true, if the work can go on."
  (let ((cost (kind-property +overlays+ (kind building) :cost)))
    (when (and (unpaid-p building) (affordable-p (owner building) cost))
      (pay (owner building) cost)
      (setf (unpaid-p building) nil))
    (not (unpaid-p building))))

(defmethod task-possible-p (world player (name (eql :build)) coords
                            &rest arguments)
  ;; if it is too expensive meanwhile, the building has to wait
  (member (build-problem world player (first arguments) coords) '(nil :cost)))

(defmethod work-on-task (world actor seconds (name (eql :build)) coords
                         &rest arguments)
  (let ((kind (first arguments))
        (tile (get-tile (playfield world) coords)))
    (unless (overlay tile)
      (setf (unpaid-p (place-building world (owner actor) kind tile)) t))
    (let ((building (overlay tile))
          (pace (building-pace actor kind)))
      (cond
        ((start-building building)
         (setf (seconds-left building) (max 0 (- (seconds-left building) (* pace seconds)))
               (task-seconds actor) (/ (seconds-left building) pace))
         (finished-p building))
        (t
         (setf (status actor) :waiting)
         nil)))))

;;; :repair - repair a finished building. It is paid bit by bit. Several actors are
;;; faster.

(defparameter +repair-rate+ 10
  "Life, a building gets back per second by each actor.")
(defparameter +repair-cost+ 0.5
  "What it costs to repair a building completely, as part of its :COST.")

(defun repair-cost (building life)
  "Return the cost to give LIFE back to BUILDING as plist."
  (loop with part = (/ (* +repair-cost+ life) (max-life building))
        for (resource amount) on (kind-property +overlays+ (kind building) :cost)
          by #'cddr
        collect resource
        collect (* part amount)))

(defun repair-problem (player tile)
  "Return, why PLAYER can't repair the building on TILE, or nil.
It is one of :impossible, :undamaged and :cost."
  (let ((building (overlay tile)))
    (cond
      ((not (and building
                 (eq (owner building) player)
                 (finished-p building)))
       :impossible)
      ((not (hurt-p building)) :undamaged)
      ((not (affordable-p player (repair-cost building 1))) :cost))))

(defmethod task-possible-p (world player (name (eql :repair)) coords
                            &rest arguments)
  (declare (ignore arguments))
  (let ((tile (get-tile (playfield world) coords)))
    (and tile (not (repair-problem player tile)))))

(defmethod work-on-task (world actor seconds (name (eql :repair)) coords
                         &rest arguments)
  (declare (ignore arguments))
  (let* ((building (overlay (get-tile (playfield world) coords)))
         (life (min (* +repair-rate+ seconds)
                    (- (max-life building) (life building)))))
    (pay (owner actor) (repair-cost building life))
    (incf (life building) life)
    (not (hurt-p building))))

;;; :clear - clear up garbage, so that the tile can be used again. The first actor,
;;; who arrives, pays for it. If it is left unfinished, everybody can continue it.
;;; Several actors are faster.

(defun garbage-p (building)
  "Return true, if BUILDING (or nil) is garbage."
  (and building (eq (kind building) :garbage)))

(defun clearing-problem (player tile)
  "Return, why PLAYER can't clear up TILE, or nil. It is :impossible or :cost."
  (let ((garbage (overlay tile)))
    (cond
      ((not (garbage-p garbage)) :impossible)
      ;; somebody has already paid
      ((not (finished-p garbage)) nil)
      ((not (affordable-p player (kind-property +overlays+ :garbage :clearing-cost)))
       :cost))))

(defun leave-garbage (world building)
  "Replace BUILDING by garbage. Whoever knew the building, knows the garbage."
  (let ((tile (get-tile (playfield world) (coords building))))
    (setf (life building) 0)
    (remove-dead world building)
    (let ((garbage (place-building world nil :garbage tile)))
      (setf (seconds-left garbage) 0
            (seen-by garbage) (adjoin (owner building) (seen-by building)))
      garbage)))

(defun clear-up (world tile)
  "Remove the garbage from TILE. It has new random resources, nobody has searched."
  (remove-dead world (overlay tile))
  (setf (resources tile) (initial-resources (kind tile) (chance world)))
  (dolist (player (players world))
    (remhash (coords tile) (searched player))))

(defmethod task-possible-p (world player (name (eql :clear)) coords
                            &rest arguments)
  (declare (ignore arguments))
  (let ((tile (get-tile (playfield world) coords)))
    (and tile (not (clearing-problem player tile)))))

(defmethod work-on-task (world actor seconds (name (eql :clear)) coords
                         &rest arguments)
  (declare (ignore arguments))
  (let* ((tile (get-tile (playfield world) coords))
         (garbage (overlay tile)))
    (when (finished-p garbage)
      (pay (owner actor) (kind-property +overlays+ :garbage :clearing-cost))
      (setf (seconds-left garbage) (kind-property +overlays+ :garbage :seconds)))
    (setf (seconds-left garbage) (max 0 (- (seconds-left garbage) seconds))
          (task-seconds actor) (seconds-left garbage))
    (when (finished-p garbage)
      (clear-up world tile)
      t)))
