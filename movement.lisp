(in-package :the-world)

;;; Moving actors: find a way and follow it. Nothing GUI-related in here.
;;;
;;; An actor moves on straight lines from the center of a tile to the center of
;;; one of its 8 neighbours. LOCATION is its exact position in tiles, being
;;; equal to COORDS in the center of a tile. COORDS changes, when the actor
;;; crosses the border between two tiles.

(defparameter +directions+
  '((1 0) (-1 0) (0 1) (0 -1) (1 1) (1 -1) (-1 1) (-1 -1)))

(defun distance (a b)
  "Return the distance of the positions A and B in tiles."
  (let ((dx (- (first a) (first b)))
        (dy (- (second a) (second b))))
    (sqrt (float (+ (* dx dx) (* dy dy)) 1.0))))

(defun accessible-p (world actor coords)
  "Return true, if there is a tile at COORDS and ACTOR is allowed to enter it."
  (let ((tile (get-tile (playfield world) coords)))
    (and tile (can-enter-p actor tile))))

(defun legal-step-p (from to accessible-p)
  "Return true, if one can go from FROM to its neighbour TO.
Both tiles beside a diagonal step have to be accessible as well, so nobody
squeezes through between two obstacles or cuts the corner of one."
  (and (funcall accessible-p to)
       (or (= (first from) (first to))
           (= (second from) (second to))
           (and (funcall accessible-p (list (first from) (second to)))
                (funcall accessible-p (list (first to) (second from)))))))

(defparameter +search-area+ 6
  "If a target can't be entered, that many times the square of the distance to it are examined at most to
chase it, and 300 tiles more.")

(defun search-limit (world actor target)
  "Return, how many tiles to examine at most for the way of ACTOR to the coords TARGET, or nil. Nobody can
reach a ship on foot, and to find that out otherwise takes the whole land."
  (unless (accessible-p world actor target)
    (+ 300 (ceiling (* +search-area+ (expt (distance (coords actor) target) 2))))))

(defun find-way (world actor target &optional (start (coords actor)) limit)
  "Return the fastest way for ACTOR from START to TARGET as list of coords.
If TARGET is not reachable, the way ends at the reachable tile closest to it.
START, normally the tile the actor is on, is not part of the way, so it is nil, if the actor
can't get any closer. LIMIT is, how many tiles are examined at most, or nil. (This is the A*-algorithm.)"
  (let* ((field (field (playfield world)))
         (width (array-dimension field 0))
         ;; the least time for one tile, to never overestimate the rest
         (least (* (actor-seconds-per-tile actor)
                   (if (flying-p actor)
                       1
                       (loop for (kind) in +tiles+
                             minimize (kind-property +tiles+ kind :cost 1)))))
         (size (array-total-size field))
         (access (make-array size :initial-element :unknown))
         (times (make-array size :initial-element nil))
         (previous (make-array size :initial-element nil))
         (done (make-array size :element-type 'bit :initial-element 0))
         (queue (map-generation:make-heap))
         (closest start))
    (labels ((index (coords)
               (+ (first coords) (* width (second coords))))
             (index-coords (index)
               (multiple-value-bind (y x) (floor index width)
                 (list x y)))
             (known-accessible-p (coords)
               (when (get-tile (playfield world) coords)
                 (let ((index (index coords)))
                   (when (eq (aref access index) :unknown)
                     (setf (aref access index)
                           (accessible-p world actor coords)))
                   (aref access index))))
             (seconds (coords)
               (seconds-to-cross actor (get-tile (playfield world) coords)))
             (closer-p (a b)
               ;; if both are equally close, prefer the one reached earlier
               (let ((distance-a (distance a target))
                     (distance-b (distance b target)))
                 (or (< distance-a distance-b)
                     (and (= distance-a distance-b)
                          (< (aref times (index a)) (aref times (index b)))))))
             (rest-time (coords)
               ;; as if there were no obstacles
               (let ((dx (abs (- (first coords) (first target))))
                     (dy (abs (- (second coords) (second target)))))
                 (* least (+ (max dx dy) (* (- (sqrt 2.0) 1) (min dx dy)))))))
      (setf (aref times (index start)) 0)
      (map-generation:heap-push queue 0 (index start))
      (loop while (plusp (length queue))
            for index = (rest (map-generation:heap-pop queue))
            for coords = (index-coords index)
            when (zerop (aref done index))
              do
                 (setf (aref done index) 1)
                 (when limit
                   (decf limit))
                 (when (closer-p coords closest)
                   (setf closest coords))
            until (or (equal coords target) (and limit (minusp limit)))
            do
               (loop for (dx dy) in +directions+
                     for next = (list (+ (first coords) dx)
                                      (+ (second coords) dy))
                     when (legal-step-p coords next #'known-accessible-p)
                       do
                          ;; half of the step is on each of both tiles
                          (let ((time (+ (aref times index)
                                         (* (distance coords next)
                                            (/ (+ (seconds coords)
                                                  (seconds next))
                                               2))))
                                (next-index (index next)))
                            (when (or (null (aref times next-index))
                                      (< time (aref times next-index)))
                              (setf (aref times next-index) time
                                    (aref previous next-index) index)
                              (map-generation:heap-push
                               queue (+ time (rest-time next)) next-index)))))
      (let ((way nil))
        (loop for index = (index closest) then (aref previous index)
              while (aref previous index)
              do
                 (push (index-coords index) way))
        way))))

(defun on-the-way-p (actor goal)
  "Return true, if ACTOR is on the line between the center of its tile and GOAL."
  (destructuring-bind ((x y) (location-x location-y) (goal-x goal-y))
      (list (coords actor) (location actor) goal)
    (let ((dx (- location-x x)) (dy (- location-y y))
          (goal-dx (- goal-x x)) (goal-dy (- goal-y y)))
      (and (< (abs (- (* dx goal-dy) (* dy goal-dx))) 0.001)
           (>= (+ (* dx goal-dx) (* dy goal-dy)) 0)))))

(defun follow-way (world actor way)
  "Let ACTOR move along WAY, a list of coords starting beside its tile."
  (when way
    ;; ships raise their anchor
    (setf (anchored-p actor) nil))
  ;; if it is already moving, it may have to return to the center first
  (unless (and way (on-the-way-p actor (first way)))
    (push (coords actor) way))
  (setf (way actor) way
        (status actor) :moving)
  (pushnew actor (moving-actors world)))

(defun send-actors (world actors target &optional chasing-p)
  "Let ACTORS move to the coords TARGET.
If it is not reachable, they go as close to it as possible. CHASING-P is true, if the target
moves, so the way is searched often: then see SEARCH-LIMIT."
  (let ((ways nil))
    (loop for actor in actors
          ;; the way is the same for the same kind on the same tile
          for key = (list (kind actor) (coords actor))
          for known = (assoc key ways :test #'equal)
          do
             (unless known
               (setf known (cons key (find-way world actor target (coords actor)
                                                     (when chasing-p
                                                       (search-limit world actor target)))))
               (push known ways))
             (follow-way world actor (rest known)))))

(defun just-walking-p (actor)
  "Return true, if ACTOR is on a way, that it was only sent to walk."
  (and (way actor) (null (task actor)) (null (target actor)) (null (post actor))))

(defun lengthen-ways (world actors target)
  "Let ACTORS, that are moving, go on to the coords TARGET from the end of their ways."
  (let ((ways nil))
    (loop for actor in actors
          for end = (first (last (way actor)))
          ;; like in SEND-ACTORS
          for key = (list (kind actor) end)
          for known = (assoc key ways :test #'equal)
          do
             (unless known
               (setf known (cons key (find-way world actor target end)))
               (push known ways))
             (setf (way actor) (append (way actor) (rest known))))))

(defun advance-actor (world actor seconds)
  "Move ACTOR along its way for SECONDS."
  (loop while (and (way actor) (plusp seconds))
        do
           (let* ((goal (first (way actor)))
                  (from (coords actor))
                  (same-tile-p (equal goal from))
                  (distance (distance (location actor) goal))
                  ;; go to the center of this tile or to the border of the next
                  (part (if same-tile-p
                            distance
                            (max 0 (- distance (/ (distance from goal) 2)))))
                  (pace (seconds-to-cross actor
                                          (get-tile (playfield world) from)))
                  (needed (* part pace)))
             (cond
               ((< seconds needed)
                (let ((ratio (/ seconds pace distance)))
                  (setf (location actor)
                        (mapcar (lambda (a b) (+ a (* ratio (- b a))))
                                (location actor) goal)
                        seconds 0)))
               (t
                (decf seconds needed)
                (cond
                  (same-tile-p
                   (setf (location actor) (mapcar #'float goal))
                   (pop (way actor)))
                  (t
                   (setf (location actor)
                         (mapcar (lambda (a b) (/ (+ a b) 2.0)) from goal))
                   ;; the tile may have changed meanwhile: go back and stop
                   (unless (move-actor world actor goal)
                     (setf (way actor) (list from))))))))))

(defun advance-actors (world seconds)
  "Move all actors, that are on their way, for SECONDS."
  (loop for actor in (moving-actors world)
        do
           (setf (previous-location actor) (location actor)))
  ;; keep the ones, that arrive now, for one more step, so that their previous
  ;; location becomes the final one as well
  (setf (moving-actors world)
        (remove nil (moving-actors world) :key #'way))
  (loop for actor in (moving-actors world)
        do
           (advance-actor world actor seconds)
           (unless (way actor)
             (setf (status actor) :idle
                   (group-pace actor) nil))))
