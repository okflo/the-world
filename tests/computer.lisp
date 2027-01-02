(in-package :the-world-tests)

(define-test computer)

(defun draw-computer-world ()
  "Return a world with everything a player needs, and the computer in it.
There is gold at one of the hills only. The land in the east isn't reachable.
Wood and gold are enough for a long game."
  (let ((world (draw-world "wwww......~www"
                           "wwww......~www"
                           "ww........~..."
                           "..........~..."
                           "......hhh.~hhh"
                           "......hhh.~hhh"
                           "......hhh.~hhh")))
    (setf (resource (tile-at world 8 6) :gold) 3000)
    (loop for x from 0 below 4
          do
             (setf (resource (tile-at world x 0) :wood) 5000
                   (resource (tile-at world x 1) :wood) 5000))
    (place-actor world (bert world) :farmer '(4 2))
    (values world (add-computer world (bert world)))))

(defun building-kinds (world)
  "Return the sorted kinds of all finished buildings, that aren't exhausted."
  (sort (mapcar #'kind (remove-if (lambda (building)
                                    (or (not (finished-p building))
                                        (exhausted-p world building)))
                                  (buildings world)))
        #'string<))

(define-test computer-with-building-on-hold
  :parent computer
  (without-needs
    (let* ((world (draw-world "......." "......." "...w..."))
           (player (anna world))
           (farmer (place-actor world player :farmer '(1 1)))
           (computer (add-computer world player))
           (site (place-building world player :farm (tile-at world 1 1))))
      (setf (the-world::unpaid-p site) t)
      (set-stock player :wood 0 :stone 0 :grain 0 :gold 0)
      (order world player :build (list (id farmer)) :farm '(1 1))
      (step-world world)
      (is eq :waiting (status farmer))
      (is eq site (building-on-hold world player))
      (let ((orders (think world computer)))
        (false (assoc :build orders) "It doesn't start anything else")
        (is eq :wood (third (assoc :gather orders)) "The farmer doesn't wait forever")
        (apply #'order world player (assoc :gather orders)))
      (set-stock player :wood 100 :stone 100)
      (is equal '(1 1) (fourth (assoc :build (think world computer))) "Then it goes on"))))

(define-test mine-for-a-building-on-hold
  :parent computer
  (without-needs
    (let* ((world (draw-world "......." "......." "...h..."))
           (player (anna world))
           (farmers (loop repeat 2 collect (place-actor world player :farmer '(1 1))))
           (computer (add-computer world player))
           (site (place-building world player :trading-outpost (tile-at world 1 1))))
      (setf (the-world::unpaid-p site) t
            (resource (tile-at world 3 2) :gold) 500)
      (the-world::explore world player '(1 1) 5)
      (order world player :search (list (id (first farmers))) '(3 2))
      (advance world 60)
      (true (known-resource player (tile-at world 3 2) :gold))
      (set-stock player :wood 500 :stone 500 :grain 0 :gold 0)
      (let ((+computer-plan+ '((:eyrie) (:mine :gold))))
        (is equal '(:mine (3 2)) (cddr (assoc :build (think world computer)))
            "Otherwise it would wait for the gold forever"))
      (let ((+computer-plan+ '((:trading-outpost) (:trading-outpost))))
        (false (assoc :build (think world computer)) "That needs gold, too")))))

(define-test first-order
  :parent computer
  (without-fog
    (multiple-value-bind (world computer) (draw-computer-world)
      (destructuring-bind (((name ids kind coords)) (farmer))
          (list (think world computer) (player-actors world (bert world)))
        (is eq :build name)
        (is equal (list (id farmer)) ids)
        (is eq :farm kind "Everything else needs it")
        (is eq :meadow (kind (get-tile (playfield world) coords))))
      (false (buildings world) "Thinking doesn't change anything")
      (is = 200 (resource (bert world) :wood))
      (true (notany (lambda (tile) (>= (first (coords tile)) 10))
                    (mapcar #'first (land computer)))
            "It doesn't care for land, that it can't reach"))))

(define-test river
  :parent computer
  (with-plan '((:sawmill :wood))
    (without-fog
      (let ((world (draw-world ".......~w"
                               ".......~."
                               ".......~."
                               ".......~."
                               "w......~."
                               ".......~."
                               ".......~."
                               ".......~."
                               "........."))
            (computer nil))
        (place-actor world (bert world) :farmer '(6 0))
        (setf computer (add-computer world (bert world)))
        (is equal '(0 4) (fourth (first (think world computer)))
            "The other wood looks closer, but it's a long way around")))))

(define-test whole-game
  :parent computer
  (multiple-value-bind (world computer) (draw-computer-world)
    (let ((player (bert world))
          (refused nil)
          (most-searching 0))
      ;; give the orders here instead of by ADVANCE-COMPUTERS to see the refused
      (setf (the-world::computers world) nil)
      (loop repeat 1200
            do
               (dolist (order (think world computer))
                 (unless (execute-order world player order)
                   (push order refused)))
               (setf most-searching
                     (max most-searching
                          (count :search (player-actors world player)
                                 :key (lambda (actor) (first (task actor))))))
               (advance world 1))
      (is equal '() refused)
      (is equal '(:barracks :defence-tower :farm :mine :sawmill :wizards-tower)
          (remove :garbage (remove-duplicates (building-kinds world))))
      (is equal '((:trading-outpost nil) (:honey-tree nil) (:eyrie nil))
          (missing-buildings world player)
          "There is no village, no dense wood and no mountain")
      (true (> (count :farm (building-kinds world)) 2) "There are more than two farms")
      (true (<= (count :farm (building-kinds world)) +computer-farms+))
      (true (<= (actors-number world player) (actors-fed world player)))
      (is = +computer-farmers+
          (count :farmer (player-actors world player) :key #'kind))
      (true (>= (length (warriors (player-actors world player))) 5))
      (is eq :mine (kind (overlay (tile-at world 8 6))) "It has found the gold")
      (true (<= 1 most-searching +computer-searchers+))
      (false (hungry-p player))
      (true (loop for resource in +resources+
                  always (>= (resource player resource) 0))))))

(define-test plays-by-itself
  :parent computer
  (let ((world (draw-computer-world)))
    (advance world 60)
    (true (member :sawmill (building-kinds world)))
    (false (player-buildings world (anna world)) "The human has to do it alone")))

(define-test abandoned-building
  :parent computer
  (multiple-value-bind (world computer) (draw-computer-world)
    (place-building world (bert world) :farm (tile-at world 5 3))
    (destructuring-bind (name ids kind coords) (first (think world computer))
      (declare (ignore ids))
      (is equal '(:build :farm (5 3)) (list name kind coords)))))

(define-test exhausted-building
  :parent computer
  (let* ((world (draw-computer-world))
         (player (bert world)))
    (finished-building world player :sawmill 0 0)
    (false (member :sawmill (missing-buildings world player) :key #'first))
    (setf (resource (tile-at world 0 0) :wood) 0)
    (true (member :sawmill (missing-buildings world player) :key #'first))))

(define-test saving-for-the-next-building
  :parent computer
  (without-fog
    (multiple-value-bind (world computer) (draw-computer-world)
      (let ((player (bert world)))
        (finished-building world player :sawmill 0 0)
        ;; the farm costs 60 wood, and there has to be enough left for a sawmill
        (set-stock player :wood 109 :stone 100)
        (false (find :build (think world computer) :key #'first))
        (true (find :harvest (think world computer) :key #'first))
        (set-stock player :wood 110 :stone 100)
        (is eq :farm (third (find :build (think world computer) :key #'first)))))))

(define-test nobody-left
  :parent computer
  (let* ((world (draw-world "."))
         (player (bert world))
         (farmer (place-actor world player :farmer '(0 0)))
         (computer (add-computer world player)))
    (remove-actor world farmer)
    (is equal '() (think world computer))))

(define-test on-a-generated-map
  :parent computer
  (let* ((world (make-world '("Anna" "Bert") 1))
         (player (bert world)))
    (add-computer world player)
    (advance world 720)
    (true (subsetp '(:sawmill :farm :barracks) (building-kinds world)))
    (true (warriors (player-actors world player)))))

(define-test army
  :parent computer
  (without-fog
    (let* ((world (draw-world "................................"))
           (bert (bert world))
           (farmer (place-actor world bert :farmer '(0 0)))
           (computer (add-computer world bert))
           (enemy (place-actor world (anna world) :farmer '(31 0))))
      (flet ((attack ()
               (think-of-attacking world computer (player-actors world bert))))
        (loop repeat (+ +computer-guards+ +computer-army+ -1)
              do
                 (place-actor world bert :orc '(0 0)))
        (false (attack) "They are too few")
        (place-actor world bert :orc '(0 0))
        (destructuring-bind (name ids target) (attack)
          (is eq :attack name)
          (is = +computer-army+ (length ids) "The guards stay at home")
          (is = (id enemy) target)
          (false (member (id farmer) ids)))
        ;; somebody comes too close
        (let ((intruder (place-actor world (anna world) :farmer '(9 0))))
          (is = (+ +computer-guards+ +computer-army+) (length (second (attack))))
          (is = (id intruder) (third (attack))))))))

(define-test conquest
  :parent computer
  (let* ((world (draw-world "......................"))
         (bert (bert world)))
    (place-actor world bert :farmer '(0 0))
    (add-computer world bert)
    (loop repeat (+ +computer-guards+ +computer-army+)
          do
             (place-actor world bert :orc '(0 0)))
    (set-stock bert :grain 1000)
    (place-actor world (anna world) :farmer '(20 0))
    (setf (life (finished-building world (anna world) :farm 21 0)) 100)
    (advance world 120)
    (true (defeated-p world (anna world)))))

(define-test enemies-behind-mountains
  :parent computer
  (without-fog
    ;; swordsmen can't cross them, so the army would only stand around
    (let* ((world (draw-world ".......................mm......."))
           (bert (bert world)))
      (place-actor world bert :farmer '(0 0))
      (let ((computer (add-computer world bert)))
        (loop repeat (+ +computer-guards+ +computer-army+)
              do
                 (place-actor world bert :swordsman '(0 0)))
        (place-actor world (anna world) :farmer '(30 0))
        (false (think-of-attacking world computer (player-actors world bert)))
        (let ((miner (place-actor world (anna world) :farmer '(23 0))))
          (is = (id miner)
              (third (think-of-attacking world computer (player-actors world bert)))
              "It is enough to stand beside him"))))))

(define-test computer-mines
  :parent computer
  (multiple-value-bind (world computer) (draw-computer-world)
    (let ((player (bert world)))
      (finished-building world player :mine 6 4)
      ;; there is stone and gold, and it is the newer one
      (finished-building world player :mine 8 6)
      (false (think-of-producing world computer) "It doesn't know about the gold")
      (setf (gethash '(8 6) (searched player)) t)
      (is equal '((:produce (8 6) :gold)) (think-of-producing world computer))
      (order world player :produce '(8 6) :gold)
      (false (think-of-producing world computer))
      (is eq :stone (current-product player (tile-at world 6 4))))))

(define-test saving-gold
  :parent computer
  (multiple-value-bind (world computer) (draw-computer-world)
    (let ((player (bert world)))
      (flet ((saved () (saved-for-building world computer)))
        (loop for (kind x y) in '((:sawmill 0 0) (:farm 5 1) (:farm 6 1)
                                  (:mine 6 4) (:mine 8 6))
              do
                 (finished-building world player kind x y))
        (setf (gethash '(8 6) (searched player)) t)
        (is = 0 (getf (saved) :gold 0) "First of all, it needs barracks")
        (finished-building world player :barracks 7 1)
        (is = 50 (getf (saved) :gold))
        (set-stock player :gold 59)
        (false (leaves-savings-p player :amazon (saved)))
        (true (leaves-savings-p player :orc (saved)))
        (set-stock player :gold 60)
        (true (leaves-savings-p player :amazon (saved)))
        (finished-building world player :wizards-tower 7 2)
        (finished-building world player :defence-tower 7 3)
        (is equal '() (saved) "There is no mountain for an eyrie")))))

(define-test computer-farms
  :parent computer
  (let* ((world (draw-world "........" "........"))
         (player (bert world)))
    (flet ((farms () (count :farm (wanted-buildings world player) :key #'first)))
      (is = 2 (farms) "The ones of the plan")
      (is eq :farm (first (first (wanted-buildings world player))))
      (loop repeat (* 2 +actors-per-farm+)
            do
               (place-actor world player :orc '(0 0)))
      (is = 3 (farms) "One more actor needs another one")
      (is equal '(:farm :farm :farm :sawmill)
          (mapcar #'first (subseq (wanted-buildings world player) 0 4)))
      (loop repeat (* +computer-farms+ +actors-per-farm+)
            do
               (place-actor world player :orc '(0 0)))
      (is = +computer-farms+ (farms))
      (let ((+actors-per-farm+ nil))
        (is equal +computer-plan+ (wanted-buildings world player))))))

(define-test mine-for-gold
  :parent computer
  (without-fog
    (multiple-value-bind (world computer) (draw-computer-world)
      (declare (ignore computer))
      (let ((player (bert world)))
        (finished-building world player :mine 8 6)
        (setf (gethash '(8 6) (searched player)) t)
        (false (member '(:mine :gold) (missing-buildings world player) :test #'equal)
               "The mine has stone, too, but gold is rare")
        (true (member '(:mine :stone) (missing-buildings world player) :test #'equal))))))

(define-test computer-with-dragons
  :parent computer
  (without-fog
    (let* ((world (draw-world "wwhhhm" "......" "......"))
           (player (bert world))
           (computer nil))
      (place-actor world player :farmer '(2 1))
      (setf computer (add-computer world player)
            (resource (tile-at world 4 0) :gold) 3000
            (gethash '(4 0) (searched player)) t)
      (loop for (kind x y) in '((:sawmill 0 0) (:mine 2 0) (:mine 4 0) (:barracks 0 1)
                                (:wizards-tower 1 1) (:defence-tower 3 1)
                                (:farm 0 2) (:farm 1 2) (:farm 2 2))
            do
               (finished-building world player kind x y))
      (loop repeat 6
            do
               (place-actor world player :farmer '(2 1)))
      (set-stock player :wood 100 :stone 300 :grain 1000 :gold 100)
      (is = 500 (getf (saved-for-building world computer) :stone))
      (let ((actors (player-actors world player)))
        (flet ((stock (resource &rest savings) (wanted-stock player resource actors savings)))
          (is = 520 (stock :stone :stone 500) "Something is left for a new sawmill")
          (is = 150 (stock :stone) "The usual stock")
          (is = 150 (stock :stone :stone 20))))
      (set-stock player :wood 1000 :stone 1000 :grain 1000 :gold 1000)
      (is equal '(:eyrie (5 0)) (cddr (find :build (think world computer) :key #'first)))
      (advance world 100)
      (true (find :eyrie (building-kinds world)))
      (set-stock player :wood 500 :stone 500 :grain 2000 :gold 1000)
      (advance world 200)
      (true (find :dragon (player-actors world player) :key #'kind)))))

(define-test places-for-dragons
  :parent computer
  (let* ((+computer-farms+ 2)
         (+actors-per-farm+ 5)
         (+computer-dragons+ 2)
         (world (draw-world "...."))
         (player (bert world)))
    (flet ((place-p (kind)
             (leaves-place-p world player kind (player-actors world player))))
      (finished-building world player :farm 0 0)
      (loop repeat 4 do (place-actor world player :orc '(2 0)))
      (true (place-p :orc) "It will have another farm")
      (finished-building world player :farm 1 0)
      (loop repeat 3 do (place-actor world player :orc '(2 0)))
      (true (place-p :orc))
      (place-actor world player :orc '(2 0))
      (false (place-p :orc) "Two places are for the dragons")
      (true (place-p :dragon))
      (true (place-p :farmer))
      (place-actor world player :dragon '(2 0))
      (false (place-p :orc) "One place is left for one more dragon"))))

(define-test computer-repairs
  :parent computer
  (without-fog
    (multiple-value-bind (world computer) (draw-computer-world)
      (let* ((player (bert world))
             (farmers (player-actors world player))
             (sawmill (finished-building world player :sawmill 0 0)))
        (flet ((orders () (think-of-repairing world computer farmers farmers)))
          (false (orders))
          (setf (life sawmill) 100)
          (is equal (list :repair (list (id (first farmers))) '(0 0)) (orders))
          (let ((enemy (place-actor world (anna world) :orc '(2 0))))
            (false (orders) "It's too dangerous")
            (move-actor world enemy '(9 6)))
          (true (orders)))))))

(define-test computer-in-the-fog
  :parent computer
  (with-plan '((:sawmill :wood))
    (let* ((world (draw-world "ssssssssssssssssssssw"))
           (bert (bert world))
           (+features+ (list :testing t :fog-of-war t)))
      (place-actor world bert :farmer '(0 0))
      (let ((computer (add-computer world bert))
            (enemy (place-actor world (anna world) :farmer '(15 0))))
        (setf (computers world) nil)
        (advance world 0.1)
        (flet ((orders () (think world computer)))
          ;; there is no wood in sight, so somebody has to look for it
          (is equal '(:move) (mapcar #'first (orders)))
          (is equal (list (list :move (list 1) '(5 0))) (orders)
              "To the edge of the unknown, by the farmer, as there is nobody else")
          (let ((scout (place-actor world bert :swordsman '(1 0))))
            (is equal (list (list :move (list (id scout)) '(5 0))) (orders))
            (is equal (list scout)
                (scouts computer (player-actors world bert)))
            (loop repeat +computer-guards+
                  do
                     (place-actor world bert :orc '(0 0)))
            (is = the-world::+computer-scouts+
                (length (scouts computer (player-actors world bert))))
            (loop repeat (+ 2 +computer-army+)
                  do
                     (place-actor world bert :orc '(0 0)))
            (flet ((attack ()
                     (think-of-attacking world computer (player-actors world bert))))
              (false (attack) "It doesn't know the enemy")
              (move-actor world scout '(12 0))
              (advance world 0.3)
              (is = (id enemy) (third (attack))))
            ;; now the wood is close, but not explored
            (false (find :build (orders) :key #'first))
            (explore world bert '(20 0) 1)
            (is equal '(:sawmill (20 0))
                (cddr (find :build (orders) :key #'first)))))))))

(define-test nothing-left-to-explore
  :parent computer
  (let* ((world (draw-world "............"))
         (bert (bert world))
         (+features+ (list :testing t :fog-of-war t)))
    (place-actor world bert :farmer '(0 0))
    (let ((computer (add-computer world bert))
          (scout (place-actor world bert :swordsman '(0 0))))
      (explore world bert '(0 0) 100)
      (is eq nil (unknown-place computer scout '() (make-chance 1)))
      (is eq :move (first (think-of-exploring
                           world computer (player-actors world bert) '()))
          "Somebody may be hiding")
      (is = 12 (length (remove-duplicates
                        (loop repeat 1000
                              for place = (the-world::random-place computer (chance world))
                              when place
                                collect place)
                        :test #'equal))
          "Every place is possible")
      (true (loop repeat 1000 always (the-world::random-place computer (chance world))))
      (setf (feature-p :fog-of-war) nil)
      (false (think-of-exploring world computer (player-actors world bert) '())))))

(define-test computer-clears-up
  :parent computer
  (with-plan '((:sawmill :wood))
    (without-fog
      (let* ((world (draw-world "w....."))
             (bert (bert world))
             (farmer (place-actor world bert :farmer '(3 0)))
             (computer (add-computer world bert)))
        (setf (computers world) nil)
        (leave-garbage world (finished-building world bert :sawmill 0 0))
        (flet ((clearing () (think-of-clearing world computer (list farmer) (list farmer))))
          (is equal (list :clear (list (id farmer)) '(0 0)) (clearing)
              "There is no other wood")
          (true (order world bert :clear (list (id farmer)) '(0 0)))
          (false (clearing) "Somebody is already doing it")
          (order world bert :move (list (id farmer)) '(3 0))
          (set-stock bert :wood 10)
          (false (clearing) "Too expensive")
          (set-stock bert :wood 500 :stone 500)
          (change-tile (tile-at world 5 0) :light-wood (chance world))
          (setf (resource (tile-at world 5 0) :wood) 100)
          (false (clearing) "There is another place"))))))

(define-test computer-without-anything
  :parent computer
  (without-fog
    (multiple-value-bind (world computer) (draw-computer-world)
      (let ((player (bert world)))
        (is eq nil (missing-by-hand world player) "It has enough")
        (set-stock player :grain 500)
        (is eq :wood (missing-by-hand world player))
        (let ((order (find :gather (think world computer) :key #'first)))
          (is eq :wood (third order))
          (true (apply #'order world player order)))
        ;; not all of them, and it doesn't last forever
        (loop repeat 120
              until (find :farm (player-buildings world player) :key #'kind)
              do
                 (advance world 10))
        (true (find :farm (player-buildings world player) :key #'kind))
        ;; its only farmer must not change between wood and stone all the time
        (loop repeat 90
              until (find :sawmill (player-buildings world player) :key #'kind)
              do
                 (advance world 10))
        (true (find :sawmill (player-buildings world player) :key #'kind) "It goes on")
        (advance world 60)
        (false (eq :wood (missing-by-hand world player)) "Now the sawmill is for it")))))
