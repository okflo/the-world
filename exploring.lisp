(in-package :the-world)

;;; What the players have explored: every tile, that was in sight of one of their
;;; actors or buildings, and what they see at the moment. It is always recorded, but
;;; only matters, if the feature :FOG-OF-WAR is on. The GUI and the computer players
;;; ask KNOWN-P, VISIBLE-P and OBJECT-KNOWN-P.

(defparameter +sight-distance+ 5
  "How far actors and buildings see in tiles, if they have no :SIGHT.")

(defgeneric sight (object)
  (:documentation "Return, how far OBJECT sees in tiles.")
  (:method ((actor actor))
    (kind-property +actors+ (kind actor) :sight +sight-distance+))
  (:method ((building building))
    (kind-property +overlays+ (kind building) :sight +sight-distance+)))

(defun explored-p (player coords)
  "Return true, if PLAYER has ever seen the tile at COORDS."
  (let ((explored (explored player)))
    (and explored
         (array-in-bounds-p explored (first coords) (second coords))
         (plusp (aref explored (first coords) (second coords))))))

(defparameter +circles+ (make-hash-table)
  "Distance -> list of all (dx dy) up to it, see CIRCLE.")

(defun circle (distance)
  "Return a list of all (dx dy), that are seen from (0 0) up to DISTANCE."
  (or (gethash distance +circles+)
      (setf (gethash distance +circles+)
            (loop with reach = (floor distance)
                  for dx from (- reach) to reach
                  append (loop for dy from (- reach) to reach
                               ;; rather a circle than a square
                               when (< (distance '(0 0) (list dx dy))
                                       (+ distance 0.5))
                                 collect (list dx dy))))))

(defun make-bits (world)
  "Return an array with a 0 for each tile."
  (make-array (size (playfield world)) :element-type 'bit :initial-element 0))

(defun explore (world player coords distance)
  "Let PLAYER see everything around COORDS up to DISTANCE."
  (unless (explored player)
    (setf (explored player) (make-bits world)))
  (loop with explored = (explored player)
        with (x y) = coords
        for (dx dy) in (circle distance)
        for ix = (+ x dx)
        for iy = (+ y dy)
        when (and (array-in-bounds-p explored ix iy)
                  (zerop (aref explored ix iy)))
          do
             (setf (aref explored ix iy) 1)
             (incf (explored-number player))))

(defun look (world object)
  "Let the owner of OBJECT see, what is around it, if it is at a new place."
  (when (and (owner object)
             (not (equal (seen-from object) (coords object))))
    (setf (seen-from object) (coords object))
    (explore world (owner object) (coords object) (sight object))))

;;; What is in sight now

(defparameter +watch-seconds+ 0.25
  "How often is found out, what the players see at the moment.")

(defun find-visible (world player viewpoints)
  "Remember, what PLAYER sees from VIEWPOINTS, lists of the distance and coords."
  (let ((visible (make-bits world)))
    (declare (type (simple-array bit (* *)) visible))
    (loop for (distance x y) in viewpoints
          do
             (loop for (dx dy) in (circle distance)
                   for ix = (+ x dx)
                   for iy = (+ y dy)
                   when (array-in-bounds-p visible ix iy)
                     do
                        (setf (aref visible ix iy) 1)))
    (setf (visible player) visible
          (viewpoints player) viewpoints)
    (incf (visible-number player))))

(defun find-players (world)
  "Tell all players, whom of the others they see for the first time."
  (dolist (player (players world))
    (when (< (length (met player)) (1- (length (players world))))
      (flet ((look-at (object)
               (let ((owner (owner object)))
                 (when (and owner
                            (not (eq owner player))
                            (not (member (id owner) (met player)))
                            (in-sight-p player (coords object)))
                   (push (id owner) (met player))
                   (add-news player :found (id owner))))))
        (mapc #'look-at (all-actors world))
        (mapc #'look-at (buildings world))))))

(defun watch (world)
  "Find out, what all players see at the moment."
  (let ((all (make-hash-table :test 'eq)))
    (flet ((add (object)
             (when (owner object)
               (push (cons (sight object) (coords object))
                     (gethash (owner object) all)))))
      (loop for actor in (all-actors world)
            do
               (add actor))
      (mapc #'add (buildings world)))
    (dolist (player (players world))
      (let ((viewpoints (gethash player all)))
        ;; mostly, nobody has moved to another tile
        (unless (and (visible player)
                     (equal viewpoints (viewpoints player)))
          (find-visible world player viewpoints)))
      (dolist (building (buildings world))
        (when (and (not (eq (owner building) player))
                   (not (member player (seen-by building)))
                   (in-sight-p player (coords building)))
          (push player (seen-by building)))))
    (find-players world)))

(defun in-sight-p (player coords)
  "Return true, if PLAYER sees the tile at COORDS now, regardless of the features."
  (let ((visible (visible player)))
    (and visible
         (array-in-bounds-p visible (first coords) (second coords))
         (plusp (aref visible (first coords) (second coords))))))

(defun advance-exploring (world seconds)
  "Let everybody look around. After some of these SECONDS, find out, who sees what."
  (loop for actor in (all-actors world)
        do
           (look world actor))
  (dolist (building (buildings world))
    (look world building))
  (when (<= (decf (watch-seconds world) seconds) 0)
    (setf (watch-seconds world) +watch-seconds+)
    (watch world)))

;;; What a player may know

(defun known-p (player coords)
  "Return true, if PLAYER may know the ground at COORDS."
  (or (not (feature-p :fog-of-war))
      (explored-p player coords)))

(defun visible-p (player coords)
  "Return true, if PLAYER may know, who is at COORDS now."
  (or (not (feature-p :fog-of-war))
      (in-sight-p player coords)))

(defgeneric object-known-p (player object)
  (:documentation "Return true, if PLAYER may know, that OBJECT is there.
Actors have to be in sight, buildings are remembered.")
  (:method (player (actor actor))
    (or (eq (owner actor) player)
        (visible-p player (coords actor))))
  (:method (player (building building))
    (or (eq (owner building) player)
        (not (feature-p :fog-of-war))
        (and (member player (seen-by building)) t))))
