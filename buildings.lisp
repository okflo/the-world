(in-package :the-world)

;;; What finished buildings do. How they are built is part of tasks.lisp.

(defparameter +queue-max+ 5
  "Maximum number of actors waiting for their training in a building.")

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

(defun trainable-kinds (building)
  "Return the kinds of actors, that can be trained in BUILDING."
  (kind-property +overlays+ (kind building) :trains))

(defun train-problem (player building kind)
  "Return, why PLAYER can't train an actor of KIND in BUILDING, or nil.
It is one of :impossible, :full, :hungry and :cost."
  (cond
    ((not (and building
               (eq (owner building) player)
               (finished-p building)
               (member kind (trainable-kinds building))))
     :impossible)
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

(defun advance-building (world building seconds)
  "Continue the training in BUILDING for SECONDS."
  (when (and (queue building)
             (<= (decf (training-seconds building) seconds) 0))
    (place-actor world (owner building) (pop (queue building)) (coords building))
    (when (queue building)
      (setf (training-seconds building)
            (kind-property +actors+ (first (queue building))
                           :training-seconds)))))

(defun advance-buildings (world seconds)
  "Continue the training in all buildings for SECONDS."
  (loop for building in (buildings world)
        do
           (advance-building world building seconds)))
