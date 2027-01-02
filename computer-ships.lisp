(in-package :the-world)

;;; Computer players cross the sea, if they don't know any enemy on their own land:
;;; they build a harbour and a ship, which explores the sea. As soon as there is a
;;; place to go to, it brings warriors there. They explore the land, attack, whom they
;;; find, and are picked up again, when nothing is left to do.
;;; Nothing of this is remembered as a plan: what to do next follows from where the
;;; ship and the warriors are.

(defparameter +computer-crew+ 6
  "How many warriors besides the guards are needed to cross the sea.")
(defparameter +computer-sea+ 500
  "How many tiles a sea needs at least to be worth a harbour.")
(defparameter +computer-island+ 150
  "How many tiles a foreign land needs at least to be worth a visit.")
(defparameter +computer-explored+ 0.7
  "A land is left, if this part of it is explored without finding anybody.")
(defparameter +computer-expedition-scouts+ 2
  "How many of the warriors explore a foreign land at once, the others wait.")

(defun own-ships (actors)
  "Return the ones of ACTORS, that can carry an army."
  (remove-if-not (lambda (actor)
                   (>= (or (capacity actor) 0)
                       (kind-property +actors+ :ship :capacity)))
                 actors))

(defun home-land (world computer)
  "Return the number of the land, where COMPUTER is at home."
  (land-at world (home computer)))

(defun known-enemies (world computer &optional land)
  "Return all known actors and buildings of enemies on LAND, or on any land."
  (remove-if-not (lambda (object)
                   (and (enemy-p (player computer) object)
                        (object-known-p (player computer) object)
                        (let ((its-land (land-at world (coords object))))
                          (and its-land
                               (or (null land) (eql its-land land))))))
                 (append (all-actors world)
                         (buildings world))))

(defparameter +computer-horizon+ 4
  "How many tiles of a land or a sea a computer player expects behind each explored one at the edge of the
unknown.")

(defun numbers-of (world part)
  "Return the array with the numbers of the lands or the seas, if PART is :LAND or :SEA."
  (ecase part
    (:land (lands (world-geography world)))
    (:sea (seas (world-geography world)))))

(defun count-known (world player part)
  "Return a hash-table for the lands or seas, see NUMBERS-OF: number -> list of how many of its tiles
PLAYER knows, and how many of them are at the edge of the unknown."
  (let ((numbers (numbers-of world part))
        (counts (make-hash-table)))
    (dotimes (x (array-dimension numbers 0) counts)
      (dotimes (y (array-dimension numbers 1))
        (let ((number (aref numbers x y)))
          (when number
            (let ((place (list x y)))
              (when (known-p player place)
                (let ((count (or (gethash number counts)
                                 (setf (gethash number counts) (list 0 0)))))
                  (incf (first count))
                  (when (and (feature-p :fog-of-war) (frontier-p player place))
                    (incf (second count))))))))))))

(defun survey (world computer part number)
  "Return, how many tiles of the land or sea with NUMBER (PART is :LAND or :SEA) COMPUTER knows, and as
second value, how large it seems to be. Nobody can know its real size before."
  (let* ((player (player computer))
         (key (list (explored-number player) (and (feature-p :fog-of-war) t)
                    (world-geography world))))
    ;; only count again, when something new was explored
    (unless (equal key (first (surveys computer)))
      (setf (surveys computer) (list key (count-known world player :land)
                                     (count-known world player :sea))))
    (destructuring-bind (lands seas) (rest (surveys computer))
      (destructuring-bind (known edge) (gethash number (if (eq part :land) lands seas) '(0 0))
        (values known (+ known (* +computer-horizon+ edge)))))))

(defun explored-part (world computer land)
  "Return, which part of LAND seems to be explored by COMPUTER, from 0 to 1."
  (multiple-value-bind (known size) (survey world computer :land land)
    (if (zerop size) 0 (/ known size))))

(defun closest-unknown (world player part number from)
  "Return the coords closest to FROM, where PLAYER can look at something unexplored, or nil. They are in
the land or sea with NUMBER, see NUMBERS-OF."
  (let ((numbers (numbers-of world part))
        (best nil)
        (best-steps nil))
    (when (feature-p :fog-of-war)
      (dotimes (x (array-dimension numbers 0) best)
        (dotimes (y (array-dimension numbers 1))
          (when (eql number (aref numbers x y))
            (let ((steps (max (abs (- x (first from))) (abs (- y (second from))))))
              (when (and (or (null best) (< steps best-steps))
                         (frontier-p player (list x y)))
                (setf best (list x y)
                      best-steps steps)))))))))

;;; Harbour and ship

(defun harbours (world player)
  "Return the harbours of PLAYER, also unfinished ones."
  (remove :harbour (player-buildings world player) :key #'kind :test-not #'eq))

(defun sea-needed-p (world computer actors)
  "Return true, if COMPUTER has to look for enemies on the other side of the sea."
  (and (null (reachable-enemies world computer))
       (>= (length (warriors actors)) (style-value (player computer) :guards))
       (or (null (missing-buildings world (player computer)))
           (>= (length (warriors actors)) (+ (style-value (player computer) :guards) +computer-crew+)))))

(defun find-harbour-site (world computer)
  "Return the best tile for a harbour at a large sea or nil."
  (best-tile computer
             (lambda (tile)
               (when (and (null (overlay tile))
                          (landing-ground-p tile)
                          (beside-p world (coords tile) '(:sea))
                          (>= (nth-value 1 (survey world computer :sea
                                                   (sea-at world (coords tile))))
                              +computer-sea+))
                 1))))

(defun think-of-harbour (world computer actors farmers free)
  "Return an order for one of the FREE farmers to build a harbour or nil."
  (when (and free
             (null (harbours world (player computer)))
             (null (farmers-with-task farmers :build))
             (worth-it-p (player computer) :harbour)
             (sea-needed-p world computer actors))
    (let ((site (find-harbour-site world computer)))
      (when site
        (list :build (list (id (closest-farmer free (coords site))))
              :harbour (coords site))))))

(defun think-of-ship (world computer actors)
  "Return an order to build a ship or nil. One at a time is enough."
  (let ((harbour (find-if #'finished-p (harbours world (player computer)))))
    (when (and harbour
               (null (own-ships actors))
               (null (queue harbour))
               (not (train-problem world (player computer) harbour :ship))
               (sea-needed-p world computer actors))
      (list :train (coords harbour) :ship))))

;;; Where to go

(defun find-coast (world computer sea land near)
  "Return the known coords closest to NEAR, where ships on SEA can land at LAND, or nil."
  (loop with best = nil
        for (coords its-sea its-land) in (coasts (world-geography world))
        when (and (eql its-sea sea)
                  (eql its-land land)
                  (or (null best)
                      (< (distance coords near) (distance best near)))
                  (known-p (player computer) coords))
          do
             (setf best coords)
        finally
           (return best)))

(defun find-destination (world computer ship &optional left-land)
  "Return the number of the land, where SHIP should bring warriors, and the coords,
where it can anchor there, or nil. LEFT-LAND is the one, they come from.
A land with known enemies is the best, otherwise the closest unknown one."
  (let ((sea (sea-at world (coords ship)))
        (home (home-land world computer)))
    (dolist (enemy (sort (copy-list (known-enemies world computer)) #'<
                         :key (lambda (enemy) (distance (coords enemy) (coords ship)))))
      (let* ((land (land-at world (coords enemy)))
             (coast (unless (eql land left-land)
                      (find-coast world computer sea land (coords enemy)))))
        (when coast
          (return-from find-destination (values land coast)))))
    (loop with best-land = nil
          with best-coast = nil
          for land from 0 below (length (land-sizes (world-geography world)))
          for coast = (unless (or (eql land home) (eql land left-land)
                                  (< (nth-value 1 (survey world computer :land land))
                                     +computer-island+))
                        (find-coast world computer sea land (coords ship)))
          when (and coast
                    (or (null best-coast)
                        (< (distance coast (coords ship))
                           (distance best-coast (coords ship))))
                    (< (explored-part world computer land)
                       +computer-explored+))
            do
               (setf best-land land
                     best-coast coast)
          finally
             (return (values best-land best-coast)))))

(defun find-crew (world computer actors)
  "Return the warriors, who have nothing left to do on their land, or nil.
At home, the guards stay, among them the scouts."
  (let* ((home (home-land world computer))
         (idle (remove-if-not (lambda (warrior)
                                (and (idle-p warrior)
                                     ;; dragons are too heavy
                                     (<= (weight warrior)
                                         (kind-property +actors+ :ship :capacity))))
                              (warriors actors)))
         (abroad (find-if (lambda (warrior)
                            (let ((land (land-at world (coords warrior))))
                              (and land
                                   (not (eql land home))
                                   (null (known-enemies world computer land))
                                   (>= (explored-part world computer land)
                                       +computer-explored+))))
                          idle)))
    (flet ((on-land (land)
             (remove-if-not (lambda (warrior)
                              (eql land (land-at world (coords warrior))))
                            idle)))
      (if abroad
          (on-land (land-at world (coords abroad)))
          ;; the scouts are guards, who walk around all the time
          (let* ((scouts (scouts computer actors))
                 (at-home (set-difference (on-land home) scouts))
                 (guards (max 0 (- (style-value (player computer) :guards) (length scouts)))))
            (when (and (>= (length at-home) (+ guards +computer-crew+))
                       (null (reachable-enemies world computer)))
              (nthcdr guards (sort (copy-list at-home) #'< :key #'id))))))))

;;; Sailing

(defun landed-p (world ship land)
  "Return true, if SHIP is anchored beside LAND."
  (and (anchored-p ship)
       (every (lambda (place)
                (eql land (land-at world place)))
              (landing-places world (coords ship)))))

(defun think-of-landing (world computer ship)
  "Return the next order for SHIP with warriors on board."
  (multiple-value-bind (land coast) (find-destination world computer ship)
    (cond
      ((null land)
       ;; there is nothing to find any more, so bring them home
       (let ((home (home-land world computer)))
         (if (landed-p world ship home)
             (list :unload (list (id ship)))
             (let ((coast (find-coast world computer (sea-at world (coords ship))
                                      home (home computer))))
               (when coast
                 (list :anchor (list (id ship)) coast))))))
      ((landed-p world ship land)
       (list :unload (list (id ship))))
      (t
       (list :anchor (list (id ship)) coast)))))

(defun think-of-sailing (world computer actors)
  "Return an order for the ship, if it has nothing to do, or for its crew, or nil."
  (let ((ship (first (own-ships actors))))
    (when (and ship
               (idle-p ship)
               ;; wait for everybody
               (notany (lambda (actor)
                         (equal (list (first (task actor)) (third (task actor)))
                                (list :board (id ship))))
                       actors))
      (if (passengers ship)
          (think-of-landing world computer ship)
          (let* ((crew (find-crew world computer actors))
                 (land (when crew
                         (land-at world (coords (first crew)))))
                 (coast (when (and crew
                                   (find-destination world computer ship land))
                          (find-coast world computer (sea-at world (coords ship))
                                      land (coords (first crew))))))
            (cond
              ((and coast (landed-p world ship land))
               (list :board (mapcar #'id crew) (id ship)))
              (coast
               (list :anchor (list (id ship)) coast))
              (t
               (let ((unknown (closest-unknown world (player computer) :sea
                                               (sea-at world (coords ship))
                                               (coords ship))))
                 (when unknown
                   (list :move (list (id ship)) unknown))))))))))

;;; Abroad

(defun think-of-expedition (world computer actors)
  "Return an order for the warriors on a foreign land or nil.
They attack the closest enemy there. If they don't know any, some explore the land."
  (let* ((home (home-land world computer))
         (abroad (remove-if (lambda (warrior)
                              (member (land-at world (coords warrior))
                                      (list nil home)))
                            (warriors actors)))
         (first (find-if #'idle-p abroad)))
    (when first
      (let* ((land (land-at world (coords first)))
             (group (remove-if-not (lambda (warrior)
                                     (eql land (land-at world (coords warrior))))
                                   abroad))
             (enemies (known-enemies world computer land)))
        (cond
          (enemies
           (attack-order (remove-if-not #'idle-p group)
                         (closest-object enemies (coords first))))
          ((and (< (count-if #'way group) +computer-expedition-scouts+)
                (< (explored-part world computer land) +computer-explored+))
           (let ((unknown (closest-unknown world (player computer) :land
                                           land (coords first))))
             (when unknown
               (list :move (list (id first)) unknown)))))))))
