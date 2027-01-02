(in-package :the-world)

;;; What finished buildings do. How they are built is part of tasks.lisp.

(defparameter +queue-max+ 5
  "Maximum number of actors waiting for their training in a building.")

(defparameter +actors-per-farm+ 5
  "Each finished farm feeds that many actors of a player. More can't be trained. With nil, there
is no limit.")

(defun place-building (world owner kind tile)
  "Place an unfinished building of KIND on TILE, belonging to OWNER. Return it."
  (let ((building (make-instance 'building
                                 :kind kind
                                 :coords (coords tile)
                                 :owner owner
                                 :seconds-left (kind-property +overlays+ kind
                                                              :seconds))))
    (push building (buildings world))
    (setf (overlay tile) building)))

(defun oldest-building (world player)
  "Return the oldest building of PLAYER, that still stands, or nil. Unfinished ones only count, if there
is no other."
  (let ((buildings (reverse (player-buildings world player))))
    (or (find-if #'finished-p buildings)
        (first buildings))))

(defun near-home-p (world player kind coords)
  "Return true, if COORDS are close enough to the oldest building of PLAYER for a building of KIND, see
:NEAR-HOME in +OVERLAYS+."
  (let ((limit (kind-property +overlays+ kind :near-home)))
    (or (null limit)
        (let ((oldest (oldest-building world player)))
          (and oldest
               (<= (distance coords (coords oldest)) limit))))))

(defun trainable-kinds (building)
  "Return the kinds of actors, that can be trained in BUILDING."
  (kind-property +overlays+ (kind building) :trains))

(defun actors-fed (world player)
  "Return, how many actors PLAYER may have, see +ACTORS-PER-FARM+, or nil without a limit."
  (when +actors-per-farm+
    (* +actors-per-farm+
       (count-if (lambda (building)
                   (and (eq (kind building) :farm)
                        (eq (owner building) player)
                        (finished-p building)))
                 (buildings world)))))

(defun living-actors-number (world player)
  "Return the number of actors of PLAYER, also the ones on board and riding."
  (loop for actor in (all-actors world)
        when (eq (owner actor) player)
          sum (length (party-of actor))))

(defun actors-number (world player)
  "Return the number of actors of PLAYER, also the ones on board, riding and still in training."
  (+ (living-actors-number world player)
     (loop for building in (buildings world)
           when (eq (owner building) player)
             sum (length (queue building)))))

(defun enough-farms-p (world player)
  "Return true, if PLAYER has enough farms for one more actor."
  (let ((fed (actors-fed world player)))
    (or (null fed)
        (< (actors-number world player) fed))))

(defun too-many-actors-p (world player)
  "Return true, if PLAYER has more actors than its farms feed, because some of them were lost."
  (let ((fed (actors-fed world player)))
    (and fed (> (actors-number world player) fed))))

(defun training-waits-p (world building)
  "Return true, if the training in BUILDING has to wait, until there are enough farms for one more actor."
  (let ((fed (actors-fed world (owner building))))
    (and fed
         (queue building)
         (>= (living-actors-number world (owner building)) fed))))

(defun train-problem (world player building kind)
  "Return, why PLAYER can't train an actor of KIND in BUILDING, or nil.
It is one of :impossible, :farms, :full, :hungry and :cost."
  (cond
    ((not (and building
               (eq (owner building) player)
               (finished-p building)
               (member kind (trainable-kinds building))))
     :impossible)
    ((not (enough-farms-p world player)) :farms)
    ((>= (length (queue building)) +queue-max+) :full)
    ((and (hungry-p player) (kind-property +actors+ kind :eats)) :hungry)
    ((not (affordable-p player (kind-property +actors+ kind :cost))) :cost)))

(defun train-actor (building kind)
  "Let the owner of BUILDING pay for an actor of KIND and add it to the queue."
  (pay (owner building) (kind-property +actors+ kind :cost))
  (unless (queue building)
    (setf (training-seconds building)
          (kind-property +actors+ kind :training-seconds)))
  (setf (queue building) (append (queue building) (list kind))))

(defun stop-training (building)
  "Let nobody be trained in BUILDING any more. What was paid is lost."
  (setf (queue building) nil
        (training-seconds building) 0))

(defun trains-p (building)
  "Return true, if BUILDING is finished and somebody can be trained there."
  (and (finished-p building) (trainable-kinds building) t))

(defun send-trained (world building actor)
  "Send ACTOR, just trained in BUILDING, to the target of the building, if there is one."
  (when (target-coords building)
    (send-actors world (list actor) (target-coords building))))

(defun advance-building (world building seconds)
  "Continue the training in BUILDING for SECONDS, unless it has to wait for farms."
  (when (and (queue building)
             (not (training-waits-p world building))
             (<= (decf (training-seconds building) seconds) 0))
    (send-trained world building
                  (place-actor world (owner building) (pop (queue building)) (coords building)))
    (when (queue building)
      (setf (training-seconds building)
            (kind-property +actors+ (first (queue building))
                           :training-seconds)))))

(defun advance-buildings (world seconds)
  "Continue the training in all buildings for SECONDS."
  (loop for building in (buildings world)
        do
           (advance-building world building seconds)))
