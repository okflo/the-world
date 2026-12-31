(in-package :the-world-tests)

(define-test game)

(defun colors (participants)
  "Return the colors of PARTICIPANTS."
  (mapcar (lambda (participant) (getf participant :color)) participants))

(defun factions (participants)
  "Return the factions of PARTICIPANTS."
  (mapcar (lambda (participant) (getf participant :faction)) participants))

(define-test participants
  :parent game
  (let ((two (default-participants 1)))
    (is equal '(:own :other) (factions two))
    (is equal '(nil t) (mapcar (lambda (participant) (getf participant :computer))
                               two))
    (is = 4 (length (change-number two 3)))
    (is equal two (change-number (change-number two 3) 1))
    (is = 2 (length (change-number two 0)) "At least one computer player")
    (let ((all (change-number two 100)))
      (is = (1+ (max-computers)) (length all))
      (is = (length all)
          (length (remove-duplicates (colors all) :test #'equal))))))

(define-test choose-colors
  :parent game
  (destructuring-bind (blue red green &rest others) +player-colors+
    (declare (ignore others))
    (let ((two (default-participants 1)))
      (is equal (list green red) (colors (change-color two 0 green)))
      (is equal (list red blue) (colors (change-color two 0 red)) "They swap")
      (is equal (list blue red) (colors (change-color two 0 blue)))
      (is equal (list green red blue)
          (colors (change-number (change-color two 0 green) 2))
          "A new one gets a free color")
      (is equal (list blue red) (colors two) "The old list is unchanged"))))

(define-test distinct-colors
  :parent game
  ;; nobody looks like the frame of what is selected, or like somebody else
  (loop for (color . others) on (cons +band-color+ +player-colors+)
        do
           (dolist (other others)
             (true (< 100 (reduce #'+ (mapcar (lambda (a b) (abs (- a b))) color other)))
                   "~A and ~A" color other))))

(define-test choose-factions
  :parent game
  (let ((two (default-participants 1)))
    (true (opponents-p two))
    (is equal '(:own :own) (factions (switch-faction two 1)))
    (false (opponents-p (switch-faction two 1)))
    (is equal '(:own :other) (factions (switch-faction (switch-faction two 1) 1)))
    (is equal two (switch-faction two 0) "The player always stays")))

(define-test allies
  :parent game
  (let* ((world (draw-world "...."))
         (anna (anna world))
         (bert (bert world))
         (orc (place-actor world anna :orc '(0 0)))
         (other (place-actor world bert :orc '(1 0)))
         (view (make-view world)))
    (false (allied-p anna bert) "Without factions everybody is on its own")
    (true (enemy-p anna other))
    (setf (faction anna) :own
          (faction bert) :own)
    (true (allied-p anna bert))
    (false (enemy-p anna other))
    (false (order world anna :attack (list (id orc)) (id other)))
    (advance world 20)
    (is = (max-life orc) (life orc) "They don't fight")
    (is = (max-life other) (life other))
    (is eq nil (result-text view) "Nobody to win against")
    (setf (faction bert) :other)
    (advance world 20)
    (true (or (< (life orc) (max-life orc)) (< (life other) (max-life other))))))

(define-test win-with-allies
  :parent game
  (let* ((world (draw-world "...."))
         (view (make-view world)))
    (setf (players world)
          (append (players world) (make-players '((:name "Cleo" :faction :own))))
          (faction (anna world)) :own
          (faction (bert world)) :other)
    (place-actor world (anna world) :farmer '(0 0))
    (place-actor world (third (players world)) :farmer '(1 0))
    (is string= "You have won" (result-text view)
        "Only the other faction has to be defeated")
    (place-actor world (bert world) :farmer '(3 0))
    (is eq nil (result-text view))))

(define-test start-full-game
  :parent game
  (let* ((participants (switch-faction (default-participants 5) 2))
         (world (start-game participants 3))
         (starts (loop for player in (players world)
                       for actors = (player-actors world player)
                       do
                          (is equal '(:farmer :swordsman) (mapcar #'kind actors))
                       collect (coords (first actors)))))
    (is = 6 (length (players world)))
    (is = 5 (length (computers world)))
    (is equal (colors participants) (mapcar #'color (players world)))
    (is equal '(:own :other :own :other :other :other)
        (mapcar #'faction (players world)))
    (loop for (start . others) on starts
          do
             (dolist (other others)
               (true (> (distance start other) 15) "They are spread")))
    (advance world 15)
    (true (buildings world) "The computer players have started to build")))

(define-test who-is-who
  :parent game
  (let* ((world (draw-world "...."))
         (view (make-view world))
         (orc (place-actor world (bert world) :orc '(1 0))))
    (place-actor world (anna world) :farmer '(0 0))
    (watch world)
    (is string= "Anna (you)" (owner-text view (anna world)))
    (is string= "Bert (enemy)" (owner-text view (bert world)))
    (is string= "Orc (idle) - Bert (enemy)" (entry-text view orc))
    (is equal (list (bert world)) (tile-owners view (tile-at world 1 0)))
    (setf (faction (anna world)) :own
          (faction (bert world)) :own)
    (is string= "Bert (ally)" (player-list-text view (bert world)))
    (remove-actor world orc)
    (is string= "Bert (defeated)" (player-list-text view (bert world)))))
