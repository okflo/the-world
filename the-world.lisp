(in-package :the-world)

(defclass world ()
  ((playfield :initarg :playfield :accessor playfield
              :documentation "Playfield.")
   (players :initform nil :initarg :players :accessor players)
   (actors :initform (make-hash-table) :accessor actors
           :documentation "Id -> actor, all actors of the world.")
   (buildings :initform nil :accessor buildings
              :documentation "All buildings of the players.")
   (computers :initform nil :accessor computers
              :documentation "The computer players, see computer.lisp.")
   (last-id :initform 0 :accessor last-id
            :documentation "The id given to an actor most recently.")
   (shots :initform nil :accessor shots
          :documentation "Everything flying to a target, see attacks.lisp.")
   (moving-actors :initform nil :accessor moving-actors
                  :documentation "All actors, that are on their way.")
   (pending-seconds :initform 0 :accessor pending-seconds
                    :documentation "Time passed, but too short for a whole step."))
  (:documentation "The state of the game. What a player sees of it and has selected,
is not part of it, see the class view."))

(defun reachable-coords (world actor &optional limit)
  "Return a hash-table: coords, ACTOR is able to reach -> number of steps to them.
Stop, if there are at least LIMIT."
  (let ((steps (make-hash-table :test 'equal))
        (border (list (coords actor))))
    (setf (gethash (coords actor) steps) 0)
    ;; BORDER are all coords with the same number of steps
    (loop for number from 1
          while (and border
                     (or (null limit) (< (hash-table-count steps) limit)))
          do
             (setf border
                   (loop for (x y) in border
                         append
                         (loop for (dx dy) in '((1 0) (-1 0) (0 1) (0 -1))
                               for next = (list (+ x dx) (+ y dy))
                               when (and (not (gethash next steps))
                                         (accessible-p world actor next))
                                 do
                                    (setf (gethash next steps) number)
                                 and collect next))))
    steps))

(defun spacious-p (world actor size)
  "Return true, if ACTOR is able to reach at least SIZE tiles."
  (>= (hash-table-count (reachable-coords world actor size)) size))

(defun warrior-land (world coords)
  "Return the coords, all warriors can reach from COORDS, see REACHABLE-COORDS.
Most of them can't cross mountains."
  (reachable-coords world (make-instance 'actor :kind :swordsman :coords coords)))

(defun find-start (world kind)
  "Return coords, where a player can start with an actor of KIND.
There is space around. The first player gets a large land, the others start on the
same one, so that their warriors can meet, but far away from each other."
  (let* ((others (loop for actor being the hash-values of (actors world)
                       collect actor))
         (land (when others
                 (warrior-land world (coords (first others)))))
         (best nil)
         (best-score nil))
    (loop with found = 0
          repeat 4000
          while (< found (if land 30 8))
          for coords = (mapcar #'random (size (playfield world)))
          for actor = (make-instance 'actor :kind kind :coords coords)
          when (and (accessible-p world actor coords)
                    ;; not in the mountains or swamps
                    (< (tile-cost (get-tile (playfield world) coords)) 2)
                    (if land
                        (gethash coords land)
                        (spacious-p world actor 300)))
            do
               (incf found)
               (let ((score (if land
                                (loop for other in others
                                      minimize (distance coords (coords other)))
                                (hash-table-count (warrior-land world coords)))))
                 (when (or (null best) (> score best-score))
                   (setf best coords
                         best-score score))))
    (or best (error "There is no place to start for ~S." kind))))

(defun make-world (&optional (player-names '("Player" "Computer")) seed)
  "Return a new world with a generated map. Each player starts with one farmer.
The same SEED (an integer) results in the same map, see GENERATE-MAP."
  (let ((world (make-instance 'world
                              :players (make-players player-names)
                              :playfield
                              (make-instance 'playfield
                                             :size '(200 200)
                                             :field  (generate-map '(200 200) :seed seed)
                                             ;;(load-map "~/the-world.map" '(100 100))
                                             :arena (make-array '(200 200)
                                                                :initial-element nil)))))
    (loop for player in (players world)
          do
             (place-actor world player :farmer (find-start world :farmer)))
    world))

(defun clamp (v min max)
  "Return V limited to the inclusive range [MIN, MAX].
MIN is expected to be less than or equal to MAX."
  (if (> v max)
      max (if (< v min)
              min v)))

(defun vec2list-floor (vec)
  (list (floor (vx vec))
        (floor (vy vec))))

(defun vec2list-ceiling (vec)
  (list (ceiling (vx vec))
        (ceiling (vy vec))))

(defparameter +seconds-per-step+ 0.05
  "The world advances in steps of this time, regardless of the frame rate.")
(defparameter +max-steps+ 20
  "Maximum number of steps at once, more are skipped (f.e. after a long pause).")

(defun step-world (world)
  "Advance WORLD for one step of time."
  (advance-computers world +seconds-per-step+)
  (advance-actors world +seconds-per-step+)
  (advance-exploring world)
  (advance-fights world +seconds-per-step+)
  (advance-tasks world +seconds-per-step+)
  (advance-buildings world +seconds-per-step+)
  (advance-economy world +seconds-per-step+))

(defun advance-world (world seconds)
  "Advance WORLD, SECONDS have passed since the last time."
  (multiple-value-bind (steps rest)
      (floor (+ (pending-seconds world) seconds) +seconds-per-step+)
    (setf (pending-seconds world) rest)
    (loop repeat (min steps +max-steps+)
          do
             (step-world world))))

(defparameter +last-world+ nil)
