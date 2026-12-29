(in-package :the-world)

(defclass world ()
  ((playfield :initarg :playfield :accessor playfield
              :documentation "Playfield.")
   (players :initform nil :initarg :players :accessor players)
   (actors :initform (make-hash-table) :accessor actors
           :documentation "Id -> actor, all actors of the world.")
   (actor-list :initform nil :accessor actor-list
               :documentation "The same as a list, or nil, see ALL-ACTORS.")
   (buildings :initform nil :accessor buildings
              :documentation "All buildings of the players.")
   (computers :initform nil :accessor computers
              :documentation "The computer players, see computer.lisp.")
   (geography :initform nil :accessor geography
              :documentation "The lands and seas, see WORLD-GEOGRAPHY.")
   (chance :initform (make-chance) :initarg :chance :accessor chance
           :documentation "The source of everything, that happens by chance.")
   (last-id :initform 0 :accessor last-id
            :documentation "The id given to an actor most recently.")
   (shots :initform nil :accessor shots
          :documentation "Everything flying to a target, see attacks.lisp.")
   (moving-actors :initform nil :accessor moving-actors
                  :documentation "All actors, that are on their way.")
   (watch-seconds :initform 0 :accessor watch-seconds
                  :documentation "Time until all players look again, what they see.")
   (step-number :initform 0 :accessor step-number
                :documentation "How many steps of time have passed.")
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

(defparameter +start-actors+ '(:farmer :swordsman)
  "The actors, each player starts with. The first one has to be a farmer.")

(defparameter +start-needs+ '(:wood 2000 :stone 400 :grain 400)
  "The resources, that have to be close to the place, where a player starts.")

(defparameter +start-distance+ 8
  "Up to how many tiles away they count.")

(defun good-start-p (world coords land)
  "Return true, if all of +START-NEEDS+ is around COORDS on LAND (coords -> true)."
  (let ((found nil))
    (loop with (x y) = coords
          for ix from (- x +start-distance+) to (+ x +start-distance+)
          do
             (loop for iy from (- y +start-distance+) to (+ y +start-distance+)
                   for near = (list ix iy)
                   when (and (gethash near land)
                             (<= (distance coords near) +start-distance+))
                     do
                        (loop for (resource amount)
                                on (resources (get-tile (playfield world) near))
                              by #'cddr
                              do
                                 (incf (getf found resource 0) amount))))
    (loop for (resource amount) on +start-needs+ by #'cddr
          always (>= (getf found resource 0) amount))))

(defun random-coords (world)
  "Return the coords of any tile."
  (loop for length in (size (playfield world))
        collect (chance-below (chance world) length)))

(defun find-start-if (world kind good-p)
  "Return coords for FIND-START or nil. If GOOD-P, everything needed has to be near."
  (let* ((others (all-actors world))
         (land (when others
                 (warrior-land world (coords (first others)))))
         (best nil)
         (best-score nil))
    (loop with found = 0
          repeat 4000
          while (< found (if land 30 8))
          for coords = (random-coords world)
          for actor = (make-instance 'actor :kind kind :coords coords)
          when (and (accessible-p world actor coords)
                    ;; not in the mountains or swamps
                    (< (tile-cost (get-tile (playfield world) coords)) 2)
                    (if land
                        (gethash coords land)
                        (spacious-p world actor 300)))
            do
               (let ((its-land (or land (warrior-land world coords))))
                 (when (or (not good-p) (good-start-p world coords its-land))
                   (incf found)
                   (let ((score (if land
                                    (loop for other in others
                                          minimize (distance coords (coords other)))
                                    (hash-table-count its-land))))
                     (when (or (null best) (> score best-score))
                       (setf best coords
                             best-score score))))))
    best))

(defparameter +island-size+ 1000
  "How many tiles an island needs at least, if players start on different ones.")

(defun find-island-start (world kind)
  "Return coords for FIND-START on a large land, where nobody else is, or nil.
Ships have to be able to land there."
  (let ((taken (loop for actor in (all-actors world)
                     collect (land-at world (coords actor))))
        (others (loop for actor in (all-actors world)
                      collect (coords actor)))
        (best nil)
        (best-score nil))
    (loop with found = 0
          repeat 4000
          while (< found 10)
          for coords = (random-coords world)
          for land = (land-at world coords)
          when (and land
                    (not (member land taken))
                    (>= (land-size world land) +island-size+)
                    (< (tile-cost (get-tile (playfield world) coords)) 2)
                    (accessible-p world
                                  (make-instance 'actor :kind kind :coords coords)
                                  coords)
                    (find land (coasts (world-geography world)) :key #'third)
                    (good-start-p world coords (warrior-land world coords)))
            do
               (incf found)
               (let ((score (loop for other in others
                                  minimize (distance coords other))))
                 (when (or (null best) (> score best-score))
                   (setf best coords
                         best-score score))))
    best))

(defun find-start (world kind &optional islands-p)
  "Return coords, where a player can start with an actor of KIND.
There is space around, and all resources to begin with are near, if possible. The
first player gets a large land, the others start on the same one, so that their
warriors can meet, but far away from each other. With ISLANDS-P, everybody gets a land
for itself, as long as there are enough large ones."
  (or (when (and islands-p (plusp (hash-table-count (actors world))))
        (find-island-start world kind))
      (find-start-if world kind t)
      (find-start-if world kind nil)
      (error "There is no place to start for ~S." kind)))

(defun find-place-beside (world kind coords)
  "Return the coords next to COORDS, that an actor of KIND can enter, or COORDS."
  (let ((actor (make-instance 'actor :kind kind :coords coords)))
    (or (loop for (dx dy) in '((1 0) (-1 0) (0 1) (0 -1))
              for beside = (list (+ (first coords) dx) (+ (second coords) dy))
              when (and (accessible-p world actor beside)
                        (null (get-actors world beside)))
                return beside)
        coords)))

(defun place-start-actors (world player &optional islands-p)
  "Place +START-ACTORS+ of PLAYER at a good place, side by side. See FIND-START."
  (let ((start (find-start world (first +start-actors+) islands-p)))
    (place-actor world player (first +start-actors+) start)
    (dolist (kind (rest +start-actors+))
      (place-actor world player kind (find-place-beside world kind start)))))

(defun make-world (&optional (players '("Player" "Computer"))
                     (seed (random-seed)) islands-p)
  "Return a new world with a generated map. Each player starts with +START-ACTORS+.
PLAYERS are names or descriptions, see MAKE-PLAYERS. The same SEED (an integer)
results in the same world: the map, its resources, the starting places, and everything, that
happens by chance later. With ISLANDS-P, the players start on
different islands."
  (let ((world (make-instance 'world
                              ;; not the numbers of the map again
                              :chance (make-chance (1+ seed))
                              :players (make-players players)
                              :playfield
                              (make-instance 'playfield
                                             :size '(200 200)
                                             :field  (generate-map '(200 200) :seed seed)
                                             :arena (make-array '(200 200)
                                                                :initial-element nil)))))
    ;; it takes some time, so better now than while playing
    (world-geography world)
    (dolist (player (players world))
      (place-start-actors world player islands-p))
    world))

(defun clamp (v min max)
  "Return V limited to the inclusive range [MIN, MAX].
MIN is expected to be less than or equal to MAX."
  (if (> v max)
      max (if (< v min)
              min v)))

(defun vec2list-floor (vec)
  "Return the coordinates of VEC as list, rounded down."
  (list (floor (vx vec))
        (floor (vy vec))))

(defun vec2list-ceiling (vec)
  "Return the coordinates of VEC as list, rounded up."
  (list (ceiling (vx vec))
        (ceiling (vy vec))))

(defparameter +seconds-per-step+ 0.05
  "The world advances in steps of this time, regardless of the frame rate.")
(defparameter +max-steps+ 20
  "Maximum number of steps at once, more are skipped (f.e. after a long pause).")

(defun step-world (world)
  "Advance WORLD for one step of time."
  (incf (step-number world))
  (advance-computers world +seconds-per-step+)
  (advance-actors world +seconds-per-step+)
  (advance-exploring world +seconds-per-step+)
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
