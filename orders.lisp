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
  "(:move ids coords) Send the own actors with IDS to COORDS."
  (destructuring-bind (ids coords) arguments
    (let ((actors (own-actors world player ids)))
      (when (and actors (get-tile (playfield world) coords))
        (send-actors world actors coords)
        t))))

;;; The following orders are for trying things out. They have to be restricted,
;;; as soon as there are real opponents.

(defmethod perform-order (world player (name (eql :place-actor)) &rest arguments)
  "(:place-actor kind coords) Create an actor of KIND at COORDS."
  (destructuring-bind (kind coords) arguments
    (when (and (assoc kind +actors+)
               (get-tile (playfield world) coords))
      (place-actor world player kind coords)
      t)))

(defmethod perform-order (world player (name (eql :change-tile)) &rest arguments)
  "(:change-tile kind coords) Change the tile at COORDS to KIND."
  (destructuring-bind (kind coords) arguments
    (let ((tile (get-tile (playfield world) coords)))
      (when (and tile (assoc kind +tiles+))
        (change-tile tile kind)
        t))))
