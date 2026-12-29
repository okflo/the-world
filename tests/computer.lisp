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

(define-test first-order
  :parent computer
  (without-fog
    (multiple-value-bind (world computer) (draw-computer-world)
      (destructuring-bind (((name ids kind coords)) (farmer))
          (list (think world computer) (player-actors world (bert world)))
        (is eq :build name)
        (is equal (list (id farmer)) ids)
        (is eq :sawmill kind)
        (is eq :light-wood (kind (get-tile (playfield world) coords))))
      (false (buildings world) "Thinking doesn't change anything")
      (is = 200 (resource (bert world) :wood))
      (true (notany (lambda (tile) (>= (first (coords tile)) 10))
                    (mapcar #'first (land computer)))
            "It doesn't care for land, that it can't reach"))))

(define-test river
  :parent computer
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
          "The other wood looks closer, but it's a long way around"))))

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
      (is equal '(:barracks :defence-tower :farm :farm :mine :mine :sawmill
                  :wizards-tower)
          (building-kinds world))
      (is equal '() (missing-buildings world player))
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
    (declare (ignore computer))
    (let ((player (bert world)))
      (loop for (kind x y) in '((:sawmill 0 0) (:farm 5 1) (:farm 6 1)
                                (:barracks 7 1) (:mine 6 4) (:mine 8 6))
            do
               (finished-building world player kind x y))
      (setf (gethash '(8 6) (searched player)) t)
      (false (getf (saved-for-building world player) :gold) "Gold hasn't been mined yet")
      (push :gold (harvested player))
      (is = 50 (getf (saved-for-building world player) :gold))
      (set-stock player :gold 59)
      (false (leaves-savings-p player :amazon (saved-for-building world player)))
      (true (leaves-savings-p player :orc (saved-for-building world player)))
      (set-stock player :gold 60)
      (true (leaves-savings-p player :amazon (saved-for-building world player))))))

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
        (is equal (list (list :move (list 1) '(6 0))) (orders)
            "The closest unknown place, by the farmer, as there is nobody else")
        (let ((scout (place-actor world bert :swordsman '(1 0))))
          (is equal (list (list :move (list (id scout)) '(6 0))) (orders))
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
              (cddr (find :build (orders) :key #'first))))))))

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
        (false (clearing) "There is another place")))))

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
        (loop repeat 60
              until (find :sawmill (player-buildings world player) :key #'kind)
              do
                 (advance world 10))
        (true (find :sawmill (player-buildings world player) :key #'kind))
        (advance world 60)
        (false (eq :wood (missing-by-hand world player)) "Now the sawmill is for it")
        ;; its only farmer must not change between wood and stone all the time
        (loop repeat 90
              until (find :farm (player-buildings world player) :key #'kind)
              do
                 (advance world 10))
        (true (find :farm (player-buildings world player) :key #'kind) "It goes on")))))
