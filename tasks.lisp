(in-package :the-world)

;;; Tasks: work, actors do at a certain place. They go there first.

(defparameter +tasks+
  '((:search :seconds 10)
    (:build)
    (:harvest))
  "All kinds of tasks with their properties:
:SECONDS  time needed, when having arrived, if it is always the same.
Which actors are able to do them is defined by :TASKS in +ACTORS+.")

(defun able-p (actor name)
  "Return true, if ACTOR is able to do the task NAME."
  (member name (kind-property +actors+ (kind actor) :tasks)))

;; Both have to be defined for each task. ARGUMENTS are those of GIVE-TASK.
(defgeneric task-possible-p (world player name coords &rest arguments)
  (:documentation "Return true, if PLAYER can have the task NAME done at COORDS."))

(defgeneric work-on-task (world actor seconds name coords &rest arguments)
  (:documentation "Let ACTOR work on the task NAME at COORDS for SECONDS.
Return true, if it is finished."))

(defun give-task (world actors name coords &rest arguments)
  "Send ACTORS to COORDS to do the task NAME there."
  (send-actors world actors coords)
  (loop for actor in actors
        do
           (setf (task actor) (list* name coords arguments)
                 (task-seconds actor) (kind-property +tasks+ name :seconds 0))))

(defun stop-task (actor)
  (setf (task actor) nil)
  (unless (way actor)
    (setf (status actor) :idle)))

(defun next-task (world actor name coords)
  "Return the task to do for ACTOR after the task NAME at COORDS or nil.
After building or searching it goes on with the own building there: finish it or
harvest in it."
  (let ((building (overlay (get-tile (playfield world) coords))))
    (when (and (member name '(:build :search))
               building
               (eq (owner building) (owner actor)))
      (cond
        ((and (not (finished-p building))
              (able-p actor :build))
         (list :build coords (kind building)))
        ((and (kind-property +overlays+ (kind building) :harvests)
              (able-p actor :harvest)
              (task-possible-p world (owner actor) :harvest coords))
         (list :harvest coords))))))

(defun advance-task (world actor seconds)
  "Let ACTOR work on its task for SECONDS."
  (destructuring-bind (name coords &rest arguments) (task actor)
    (cond
      ;; the place is not reachable
      ((not (equal (coords actor) coords))
       (stop-task actor))
      ;; it is finished or somebody else was faster
      ((or (not (apply #'task-possible-p world (owner actor) name coords
                       arguments))
           (progn
             (setf (status actor) :working)
             (apply #'work-on-task world actor seconds name coords arguments)))
       (stop-task actor)
       (setf (task actor) (next-task world actor name coords)
             (task-seconds actor) 0)))))

(defun advance-tasks (world seconds)
  "Let all actors, that have arrived, work on their tasks for SECONDS."
  (loop for actor being the hash-values of (actors world)
        when (and (task actor) (not (way actor)))
          do
             (advance-task world actor seconds)))

;;; :search - find out, if there are hidden resources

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

(defun known-resource (player tile resource)
  "Return the amount of RESOURCE of TILE or nil, if PLAYER doesn't know it."
  (when (or (not (member resource +hidden-resources+))
            (searched-p player (coords tile)))
    (resource tile resource)))

;;; :build - build a building. The first actor, who arrives, pays for it. If it
;;; is left unfinished, it can be continued. Several actors are faster.

(defun buildable-kinds ()
  "Return the kinds of buildings, that can be built."
  (loop for (kind) in +overlays+
        when (kind-property +overlays+ kind :cost)
          collect kind))

(defun build-problem (world player kind coords)
  "Return, why PLAYER can't build a building of KIND at COORDS, or nil.
It is one of :impossible, :occupied, :ground and :cost."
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
      ((not (member (kind tile) (kind-property +overlays+ kind :ground)))
       :ground)
      ((not (affordable-p player (kind-property +overlays+ kind :cost)))
       :cost))))

(defmethod task-possible-p (world player (name (eql :build)) coords
                            &rest arguments)
  (not (build-problem world player (first arguments) coords)))

(defmethod work-on-task (world actor seconds (name (eql :build)) coords
                         &rest arguments)
  (let ((kind (first arguments))
        (tile (get-tile (playfield world) coords)))
    (unless (overlay tile)
      (pay (owner actor) (kind-property +overlays+ kind :cost))
      (place-building world (owner actor) kind tile))
    (let ((building (overlay tile)))
      (setf (seconds-left building) (max 0 (- (seconds-left building) seconds))
            (task-seconds actor) (seconds-left building))
      (finished-p building))))
