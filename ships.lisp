(in-package :the-world)

;;; Ships carry other actors. How much they can carry (:CAPACITY) and how heavy
;;; everybody is (:WEIGHT) is defined in +ACTORS+. To get on board or ashore, the ship
;;; has to be anchored beside a tile, where a harbour could be built, or in a harbour.
;;; Whoever is on board isn't on the map meanwhile, only in PASSENGERS of the ship.

(defun weight (actor)
  "Return the weight of ACTOR with its rider or nil, if it can't be carried at all."
  (let ((weight (kind-property +actors+ (kind actor) :weight)))
    (if (and weight (rider actor))
        (+ weight (weight (rider actor)))
        weight)))

(defun capacity (actor)
  "Return, which weight ACTOR can carry, or nil, if it isn't a ship."
  (kind-property +actors+ (kind actor) :capacity))

(defun carried-weight (ship)
  "Return the weight of everybody on board of SHIP."
  (reduce #'+ (passengers ship) :key #'weight))

(defun free-capacity (ship)
  "Return, which weight SHIP can still take on board."
  (- (capacity ship) (carried-weight ship)))

(defun boardable-p (actor)
  "Return true, if ACTOR can be carried, provided that the ship is large enough."
  (and (weight actor) (not (capacity actor))))

;;; Anchoring

(defun landing-ground-p (tile)
  "Return true, if a harbour could be built on this kind of TILE."
  (member (kind tile) (kind-property +overlays+ :harbour :ground)))

(defun landing-places (world coords)
  "Return the coords, from where a ship anchored at COORDS can be entered."
  (destructuring-bind (x y) coords
    (loop for (dx dy) in '((1 0) (-1 0) (0 1) (0 -1) (0 0))
          for place = (list (+ x dx) (+ y dy))
          for tile = (get-tile (playfield world) place)
          when (and tile (landing-ground-p tile))
            collect place)))

(defun anchor-problem (world player coords)
  "Return, why ships of PLAYER can't anchor at COORDS, or nil.
It is :impossible, if it is no water, or :coast, if it isn't beside suitable land."
  (let ((tile (get-tile (playfield world) coords)))
    (cond
      ((not (and tile
                 (or (terrain-includes-p '(:sea) (kind tile))
                     ;; in the own harbour
                     (and (overlay tile)
                          (finished-p (overlay tile))
                          (eq (owner (overlay tile)) player)
                          (member :sea (kind-property +overlays+ (kind (overlay tile))
                                                      :admits))))))
       :impossible)
      ((null (landing-places world coords)) :coast))))

(defmethod task-possible-p (world player (name (eql :anchor)) coords
                            &rest arguments)
  (declare (ignore arguments))
  (not (anchor-problem world player coords)))

(defmethod work-on-task (world actor seconds (name (eql :anchor)) coords
                         &rest arguments)
  (declare (ignore arguments))
  ;; as soon as the ship moves, it isn't anchored any more, see FOLLOW-WAY
  (setf (anchored-p actor) t))

;;; Getting on board. The argument of the task is the id of the ship.

(defun board (world ship actor)
  "Take ACTOR from the map on board of SHIP, or on the back of a mount."
  (forget-target actor)
  (setf (way actor) nil
        (task actor) nil
        (status actor) :idle
        (group-pace actor) nil
        (moving-actors world) (remove actor (moving-actors world))
        (get-actors world (coords actor)) (remove actor
                                                  (get-actors world (coords actor)))
        (carrier actor) ship
        (passengers ship) (append (passengers ship) (list actor)))
  (remove-actor world actor))

(defun find-landing-place (world actor ship)
  "Return the closest coords, where ACTOR can get on board of SHIP, or nil."
  (find-if (lambda (place)
             (or (equal (coords actor) place)
                 (equal (first (last (find-way world actor place))) place)))
           (sort (remove-if-not (lambda (place)
                                  (can-enter-p actor
                                               (get-tile (playfield world) place)))
                                (landing-places world (coords ship)))
                 #'< :key (lambda (place) (distance place (coords actor))))))

(defun fitting-actors (actors ship)
  "Return as many of ACTORS as fit in SHIP, the first ones first."
  (loop with free = (free-capacity ship)
        for actor in actors
        when (and (boardable-p actor) (<= (weight actor) free))
          collect actor
          and do
            (decf free (weight actor))))

(defmethod task-possible-p (world player (name (eql :board)) coords
                            &rest arguments)
  (let ((ship (find-actor world (first arguments))))
    (and ship
         (eq (owner ship) player)
         (capacity ship)
         (anchored-p ship)
         (member coords (landing-places world (coords ship)) :test #'equal)
         t)))

(defmethod work-on-task (world actor seconds (name (eql :board)) coords
                         &rest arguments)
  (let ((ship (find-actor world (first arguments))))
    ;; others may have been faster
    (when (fitting-actors (list actor) ship)
      (board world ship actor))
    t))

(defun send-aboard (world actors ship)
  "Let ACTORS walk to SHIP and get on board. Return true, if at least one can."
  (let ((places nil))
    (dolist (actor (fitting-actors actors ship))
      ;; the same kind on the same tile has the same way
      (let* ((key (list (kind actor) (coords actor)))
             (known (assoc key places :test #'equal)))
        (unless known
          (setf known (cons key (find-landing-place world actor ship)))
          (push known places))
        (when (rest known)
          (give-task world (list actor) :board (rest known) (id ship)))))
    (some #'rest places)))

;;; Going ashore

(defun leave-carrier (world carrier actor place)
  "Put ACTOR, who is carried by CARRIER, on the tile at the coords PLACE."
  (let ((location (mapcar #'float place)))
    (setf (passengers carrier) (remove actor (passengers carrier))
          (carrier actor) nil
          (coords actor) place
          (location actor) location
          (previous-location actor) location
          (seen-from actor) nil))
  (enter-actor world actor)
  (push actor (get-actors world place)))

(defun go-ashore (world ship actor)
  "Put ACTOR from SHIP on a tile beside it. Return true, if there is one."
  (let ((place (find-if (lambda (place)
                          (can-enter-p actor (get-tile (playfield world) place)))
                        (landing-places world (coords ship)))))
    (when place
      (leave-carrier world ship actor place)
      t)))

(defun unload (world ships &optional kind)
  "Let everybody on board of the anchored ones of SHIPS go ashore, or only one of KIND.
Return true, if somebody has."
  (let ((leaving (loop for ship in ships
                       when (anchored-p ship)
                         append (loop for actor in (passengers ship)
                                      when (or (null kind) (eq (kind actor) kind))
                                        collect (list ship actor)))))
    (loop with left-p = nil
          for (ship actor) in (if kind
                                  (subseq leaving 0 (min 1 (length leaving)))
                                  leaving)
          when (go-ashore world ship actor)
            do
               (setf left-p t)
          finally
             (return left-p))))
