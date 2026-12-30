(in-package :the-world)

;;; Riding: some actors carry a rider, see :RIDERS in +ACTORS+. The rider is in PASSENGERS of
;;; the mount, like somebody on board of a ship, so it isn't on the map meanwhile. It uses the
;;; attacks in :RIDER-ATTACKS of the mount, that are better than its own ones.

(defun mount-p (actor)
  "Return true, if ACTOR can carry a rider."
  (and (kind-property +actors+ (kind actor) :riders) t))

(defun rider (actor)
  "Return the one, who rides on ACTOR, or nil."
  (when (mount-p actor)
    (first (passengers actor))))

(defun rides-p (kind)
  "Return true, if there is anything, that actors of KIND can ride on."
  (loop for (nil . properties) in +actors+
          thereis (and (member kind (getf properties :riders)) t)))

(defun mountable-p (mount actor)
  "Return true, if ACTOR may ride on MOUNT, and nobody else does so."
  (and (member (kind actor) (kind-property +actors+ (kind mount) :riders))
       (eq (owner actor) (owner mount))
       (null (passengers mount))
       (null (carrier actor))))

(defun party-of (actor)
  "Return a list of ACTOR and everybody it carries: the riders and, on a ship, also the ones, who
ride on its passengers."
  (cons actor (mapcan #'party-of (copy-list (passengers actor)))))

;;; Mounting: the mount goes to its rider, as it is faster and gets nearly everywhere. Meanwhile
;;; both have a task. The arguments of :MOUNT are the ids of the mount and of the rider, the one
;;; of :PICK-UP is the id of the rider.

(defmethod task-possible-p (world player (name (eql :mount)) coords &rest arguments)
  (declare (ignore coords))
  (destructuring-bind (mount-id rider-id) arguments
    (let ((mount (find-actor world mount-id)))
      (and mount
           (eq (owner mount) player)
           (eq (first (task mount)) :pick-up)
           (eql (third (task mount)) rider-id)))))

(defmethod work-on-task (world actor seconds (name (eql :mount)) coords &rest arguments)
  (declare (ignore arguments))
  ;; wait
  nil)

(defmethod task-possible-p (world player (name (eql :pick-up)) coords &rest arguments)
  (let ((rider (find-actor world (first arguments))))
    (and rider
         (eq (owner rider) player)
         (equal (coords rider) coords))))

(defmethod work-on-task (world actor seconds (name (eql :pick-up)) coords &rest arguments)
  (let ((rider (find-actor world (first arguments))))
    (when (mountable-p actor rider)
      (board world actor rider))
    t))

(defun send-mount (world mount rider)
  "Let MOUNT go to RIDER, who waits for it, and pick it up."
  (stop-task rider)
  (when (way rider)
    (stop-moving world rider))
  (give-task world (list mount) :pick-up (coords rider) (id rider))
  (setf (task rider) (list :mount (coords rider) (id mount) (id rider))
        (task-seconds rider) 0))

(defun send-mounts (world mounts riders)
  "Send to each of RIDERS the closest one of MOUNTS, that is left. Return true, if there is one."
  (loop with sent-p = nil
        for rider in riders
        for mount = (closest-object-if (lambda (mount) (mountable-p mount rider))
                                       mounts (coords rider))
        when mount
          do
             (send-mount world mount rider)
             (setf mounts (remove mount mounts)
                   sent-p t)
        finally
           (return sent-p)))

(defun dismount (world mount)
  "Let the rider of MOUNT get off, beside it, if it can't be on the same tile. Return true, if so."
  (let* ((rider (rider mount))
         (place (when rider
                  (loop for (dx dy) in (cons '(0 0) +directions+)
                        for place = (list (+ (first (coords mount)) dx)
                                          (+ (second (coords mount)) dy))
                        when (accessible-p world rider place)
                          return place))))
    (when place
      ;; the attack of the rider may be chosen
      (when (chosen-attack mount)
        (forget-target mount))
      (leave-carrier world mount rider place)
      t)))
