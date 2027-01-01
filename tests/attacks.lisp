(in-package :the-world-tests)

(define-test fighting)

(defun duel (row attacker x other other-x)
  "Return a world with ROW, an ATTACKER of Anna at X and an OTHER of Bert.
They are the second and third value. Nothing has happened yet."
  (let ((world (draw-world row)))
    (values world
            (place-actor world (anna world) attacker (list x 0))
            (place-actor world (bert world) other (list other-x 0)))))

(define-test attack-table
  :parent fighting
  (loop for (name) in +attacks+
        do
           (true (or (attack-property name :damage) (attack-property name :heals))
                 "~S has an impact" name)
           (true (plusp (attack-property name :seconds)) "~S needs time" name)
           (true (<= (attack-property name :closest 0)
                     (attack-property name :range))
                 "~S is possible somewhere" name))
  ;; what the player expects of them
  (flet ((only-direct-p (kind)
           (loop for attack in (kind-property +actors+ kind :attacks)
                 always (= 1 (attack-property attack :range)))))
    (true (only-direct-p :swordsman))
    (true (only-direct-p :orc))
    (false (only-direct-p :amazon))
    (false (only-direct-p :elf))
    (true (> (length (kind-property +actors+ :wizard :attacks)) 3))))

(define-test reach
  :parent fighting
  (true (attack-reaches-p :sword '(5 5) '(5 5)))
  (true (attack-reaches-p :sword '(5 5) '(6 6)) "Diagonal neighbours")
  (false (attack-reaches-p :sword '(5 5) '(7 5)))
  (true (attack-reaches-p :crossbow '(5 5) '(8 5)))
  (false (attack-reaches-p :crossbow '(5 5) '(9 5)))
  (false (attack-reaches-p :crossbow '(5 5) '(6 5)) "Too close"))

(define-test direct-attack
  :parent fighting
  (multiple-value-bind (world swordsman farmer) (duel "....." :swordsman 0 :farmer 4)
    (true (order world (anna world) :attack (list (id swordsman)) (id farmer)))
    (advance world 4)
    (is = (max-life farmer) (life farmer) "It is still on the way")
    (advance world 3)
    (is equal '(3 0) (coords swordsman) "It stops beside its target")
    (is eq :fighting (status swordsman))
    (true (hurt-p farmer))
    (advance world 10)
    (false (alive-p farmer))
    (false (get-actors world '(4 0)))
    (is = 1 (hash-table-count (actors world)))
    (is eq :idle (status swordsman))
    (false (target swordsman))
    (true (hurt-p swordsman) "The farmer has defended itself")
    (true (defeated-p world (bert world)))
    (false (defeated-p world (anna world)))))

(define-test damage-and-pace
  :parent fighting
  (multiple-value-bind (world orc farmer) (duel ".." :orc 0 :farmer 1)
    (order world (anna world) :attack (list (id orc)) (id farmer))
    (advance world 0.2)
    (is = 26 (life farmer) "The axe hits at once with 14")
    (advance world 1.6)
    (is = 26 (life farmer))
    (advance world 0.4)
    (is = 12 (life farmer) "Every 2 seconds")))

(define-test distance-and-direct-attack
  :parent fighting
  (multiple-value-bind (world amazon orc) (duel "......" :amazon 0 :orc 3)
    ;; the orc doesn't see anything coming
    (setf (owner orc) (bert world))
    (order world (anna world) :attack (list (id amazon)) (id orc))
    (advance world 0.1)
    (is equal '(0 0) (coords amazon) "It is close enough")
    (is eq :crossbow (the-world::last-attack amazon))
    (is = (max-life orc) (life orc) "The bolt is still flying")
    (is = 1 (length (shots world)))
    (advance world 0.4)
    (is = (- (max-life orc) 16) (life orc))
    (advance world +shot-rest+)
    (advance world 6)
    (is = 1 (floor (distance (coords amazon) (coords orc))) "The orc has come")
    (is eq :dagger (the-world::last-attack amazon) "Too close for the crossbow")))

(define-test follow-the-target
  :parent fighting
  (multiple-value-bind (world elf farmer) (duel "...................." :elf 0 :farmer 8)
    (order world (anna world) :attack (list (id elf)) (id farmer))
    (order world (bert world) :move (list (id farmer)) '(19 0))
    (advance world 60)
    (false (alive-p farmer))
    (true (> (first (coords elf)) 8))))

(define-test unreachable-target
  :parent fighting
  (multiple-value-bind (world swordsman farmer) (duel "..~~~.." :swordsman 0 :farmer 6)
    (order world (anna world) :attack (list (id swordsman)) (id farmer))
    (advance world 20)
    (is equal '(1 0) (coords swordsman))
    (false (target swordsman) "It gives up")
    (is eq :idle (status swordsman)))
  (multiple-value-bind (world elf farmer) (duel "..~~~.." :elf 0 :farmer 5)
    (order world (anna world) :attack (list (id elf)) (id farmer))
    (advance world 20)
    (false (alive-p farmer) "Arrows fly over the water")))

(define-test attack-orders
  :parent fighting
  (multiple-value-bind (world swordsman farmer) (duel ".........." :swordsman 0 :farmer 9)
    (let ((own (place-actor world (anna world) :farmer '(0 0)))
          (goose (place-actor world (anna world) :goose '(0 0)))
          (anna (anna world)))
      (false (order world anna :attack (list (id swordsman)) (id own)) "Not the own")
      (false (order world anna :attack (list (id swordsman)) 999))
      (false (order world anna :attack (list (id swordsman)) '(3 0)))
      (false (order world anna :attack (list (id swordsman)) '(-3 0)))
      (false (order world anna :attack (list (id farmer)) (id own)) "It isn't hers")
      (false (order world anna :attack (list (id goose)) (id farmer)) "No attacks")
      (false (order world anna :attack (list (id swordsman)) (id farmer) :bow))
      (true (order world anna :attack (list (id swordsman)) (id farmer)))
      (order world anna :move (list (id swordsman)) '(1 0))
      (false (target swordsman) "Another order ends the attack")
      (advance world 5)
      (is equal '(1 0) (coords swordsman)))))

(define-test defence
  :parent fighting
  ;; warriors attack by themselves, what is near
  (multiple-value-bind (world swordsman farmer) (duel "............" :swordsman 0 :farmer 4)
    (advance world 20)
    (false (alive-p farmer))
    (true (alive-p swordsman)))
  (multiple-value-bind (world swordsman farmer) (duel "............" :swordsman 0 :farmer 9)
    (declare (ignore swordsman))
    (advance world 20)
    (false (hurt-p farmer) "It is too far away"))
  ;; farmers only hit back
  (multiple-value-bind (world farmer other) (duel "..." :farmer 0 :farmer 1)
    (advance world 5)
    (false (hurt-p other))
    (order world (anna world) :attack (list (id farmer)) (id other))
    (advance world 5)
    (true (hurt-p other))
    (true (hurt-p farmer))))

(define-test back-to-work
  :parent fighting
  (multiple-value-bind (world farmer orc) (duel "ww" :farmer 0 :orc 1)
    (finished-building world (anna world) :sawmill 0 0)
    (order world (anna world) :harvest (list (id farmer)) '(0 0))
    (advance world 1)
    (setf (life orc) 5)
    (advance world 5)
    (false (alive-p orc))
    (is eq :harvest (first (task farmer)))
    (is eq :working (status farmer))))

(define-test destroy-building
  :parent fighting
  (let* ((world (draw-world "..."))
         (orc (place-actor world (anna world) :orc '(0 0)))
         (barracks (finished-building world (bert world) :barracks 2 0)))
    (order world (bert world) :train '(2 0) :orc)
    (setf (life barracks) 30)
    (true (order world (anna world) :attack (list (id orc)) '(2 0)))
    (advance world 8)
    (false (overlay (tile-at world 2 0)))
    (false (buildings world))
    (true (defeated-p world (bert world)))
    (false (target orc))
    (advance world 20)
    (is = 1 (hash-table-count (actors world)) "Nobody is trained any more")))

(define-test distracted-from-building
  :parent fighting
  (let* ((world (draw-world "......"))
         (orc (place-actor world (anna world) :orc '(1 0)))
         (barracks (finished-building world (bert world) :barracks 0 0)))
    (order world (anna world) :attack (list (id orc)) '(0 0))
    (advance world 1)
    (true (hurt-p barracks))
    (let ((swordsman (place-actor world (bert world) :swordsman '(2 0))))
      (advance world 2)
      (is eq swordsman (target orc) "It has to defend itself")
      (advance world 25)
      (false (alive-p swordsman))
      (is eq barracks (target orc) "Then it goes on"))))

(define-test area-damage
  :parent fighting
  (multiple-value-bind (world wizard farmer) (duel "......." :wizard 0 :farmer 4)
    (let ((neighbour (place-actor world (bert world) :farmer '(5 0)))
          (far (place-actor world (bert world) :farmer '(6 0)))
          (own (place-actor world (anna world) :farmer '(4 0))))
      (order world (anna world) :attack (list (id wizard)) (id farmer) :fireball)
      (advance world 1.2)
      (is = (- (max-life farmer) 25) (life farmer))
      (is = (- (max-life neighbour) 25) (life neighbour))
      (false (hurt-p far))
      (false (hurt-p own) "Friends aren't hit"))))

(define-test spells-recharge
  :parent fighting
  (multiple-value-bind (world wizard dragon) (duel "......" :wizard 0 :dragon 4)
    ;; it only stands there
    (setf (slot-value dragon 'the-world::kind) :ship)
    (let ((used nil))
      (order world (anna world) :attack (list (id wizard)) (id dragon))
      (loop repeat 100
            do
               (advance world 0.05)
               (setf (life wizard) 50)
               (pushnew (the-world::last-attack wizard) used))
      (true (subsetp '(:lightning :frost :fireball) used) "One after another")
      (true (plusp (getf (recharging wizard) :lightning))))))

(define-test slow-down
  :parent fighting
  (multiple-value-bind (world wizard orc) (duel "......" :wizard 0 :orc 4)
    (order world (anna world) :attack (list (id wizard)) (id orc) :frost)
    (advance world 1)
    (is = 2.5 (slowness orc))
    (is = 5 (seconds-to-cross orc (tile-at world 4 0)))
    (remove-actor world wizard)
    (advance world 6)
    (is = 1 (slowness orc))))

(define-test healing-spell
  :parent fighting
  (let* ((world (draw-world "..."))
         (wizard (place-actor world (anna world) :wizard '(0 0)))
         (orc (place-actor world (anna world) :orc '(2 0))))
    (false (order world (anna world) :attack (list (id wizard)) (id orc) :heal)
           "It is unhurt")
    (setf (life orc) 130)
    (advance world 1)
    (is = 130 (life orc) "It isn't bad enough")
    (true (order world (anna world) :attack (list (id wizard)) (id orc) :heal))
    (advance world 1)
    (is = (max-life orc) (life orc) "Not more than all")
    (setf (life orc) 50)
    (advance world 6)
    (is = 75 (life orc) "By itself")))

(define-test healing-at-home
  :parent fighting
  (let* ((world (draw-world ".."))
         (orc (place-actor world (anna world) :orc '(0 0)))
         (other (place-actor world (anna world) :orc '(1 0))))
    (finished-building world (anna world) :barracks 0 0)
    (setf (life orc) 50 (life other) 50)
    (advance world 10)
    (is near (+ 50 (* 10 +healing-rate+)) (life orc))
    (is = 50 (life other) "There is no building")
    (advance world 200)
    (is = (max-life orc) (life orc))))

(define-test whole-army
  :parent fighting
  ;; their ways are searched one after another, but all of them arrive
  (let* ((world (draw-world "......................"
                            "......................"))
         (farm (finished-building world (bert world) :farm 21 0))
         (army (loop for x from 0 below 5
                     append (loop for y below 2
                                  collect (place-actor world (anna world) :orc
                                                       (list x y))))))
    (setf (life farm) 100000)
    (true (order world (anna world) :attack (mapcar #'id army) '(21 0)))
    (advance world 0.05)
    (true (< (count-if #'way army) 10))
    (advance world 1)
    (is = 10 (count-if #'way army))
    (advance world 50)
    (is = 10 (count :fighting army :key #'status))
    (true (< (life farm) 100000))))

(define-test defence-tower
  :parent fighting
  (let* ((world (draw-world "............"))
         (player (anna world))
         (farmer (place-actor world player :farmer '(1 0))))
    (is eq :needs (build-problem world player :defence-tower '(0 0)))
    (finished-building world player :barracks 1 0)
    (set-stock player :wood 100 :stone 150)
    (is eq nil (build-problem world player :defence-tower '(0 0)))
    (let ((tower (place-building world player :defence-tower (tile-at world 0 0)))
          (enemy (place-actor world (bert world) :farmer '(4 0))))
      (advance world 3)
      (false (hurt-p enemy) "It is unfinished")
      (setf (seconds-left tower) 0)
      (is string= "On guard" (building-activity world tower))
      (advance world 5)
      (is string= "Ready in 10 s" (building-activity world tower))
      (is equal '() (shots world))
      (advance world 9.8)
      (is equal '() (shots world) "It needs 15 seconds")
      (advance world 0.3)
      (is string= "Firing" (building-activity world tower))
      (is = 2 (length (shots world)) "Both weapons at once")
      (advance world 1.5)
      (false (alive-p enemy))
      (false (hurt-p farmer) "Its own actors aren't hit")
      (is = 1200 (max-life tower))
      ;; the crossbow reaches 5 tiles, the catapult 6
      (advance world 10)
      (let ((far (place-actor world (bert world) :farmer '(8 0))))
        (advance world 5)
        (false (hurt-p far))))))

(define-test tower-close-by
  :parent fighting
  (let* ((world (draw-world "..."))
         (tower (finished-building world (anna world) :defence-tower 0 0))
         (orc (place-actor world (bert world) :orc '(1 0))))
    (setf (alertness tower) 15)
    (advance world 1)
    ;; the catapult can't shoot at neighbours
    (is = (- (max-life orc) (attack-property :ballista :damage)) (life orc))
    (is eq tower (target orc) "It strikes back")
    (advance world 2)
    (true (hurt-p tower))))

(define-test tower-gets-ready
  :parent fighting
  (let* ((world (draw-world ".........~~"))
         (tower (finished-building world (anna world) :defence-tower 0 0))
         ;; it can't come closer, and endures everything
         (ship (place-actor world (bert world) :ship '(9 0)))
         (near '(5 0))
         (seen nil))
    (setf (life ship) 100000)
    (advance world 20)
    (is = 0 (alertness tower) "Nobody is in reach")
    (flet ((put (coords)
             ;; ships don't walk, so move it by hand
             (setf (get-actors world (coords ship)) nil
                   (coords ship) coords
                   (the-world::location ship) coords
                   (get-actors world coords) (list ship)))
           (shots-in (seconds)
             ;; only the new ones of the tower
             (let ((before (length seen)))
               (loop repeat (round seconds +seconds-per-step+)
                     do
                        (step-world world)
                        (dolist (shot (shots world))
                          (when (eq (attacker shot) tower)
                            (pushnew shot seen))))
               (- (length seen) before))))
      (put near)
      (is = 0 (shots-in 10))
      ;; if it goes away for a while, the tower calms down again
      (put '(9 0))
      (is = 0 (shots-in 4))
      (true (near 6 (alertness tower)))
      (put near)
      (is = 0 (shots-in 8.8))
      (is = 2 (shots-in 1))
      (is = 0 (shots-in 5.8))
      (is = 2 (shots-in 1) "Again after 7 seconds")
      (is = 6 (shots-in 21)))))

(define-test tower-ignores-buildings
  :parent fighting
  (let ((world (draw-world "...")))
    (finished-building world (anna world) :defence-tower 0 0)
    (let ((farm (finished-building world (bert world) :farm 2 0)))
      (advance world 5)
      (false (hurt-p farm)))))

(define-test destroyed-tower
  :parent fighting
  ;; its last shot may still be flying
  (let* ((world (draw-world "......"))
         (tower (finished-building world (anna world) :defence-tower 0 0))
         (orc (place-actor world (bert world) :orc '(4 0))))
    (setf (alertness tower) 15)
    (advance world 0.1)
    (setf (life tower) 1)
    (the-world::hit world orc :axe tower)
    (false (overlay (tile-at world 0 0)))
    (advance world 2)
    (true (alive-p orc))
    (true (hurt-p orc))))

;;; Going back to the post

(define-test follow-only-some-tiles
  :parent fighting
  ;; the orc is as fast as the swordsman
  (multiple-value-bind (world swordsman orc)
      (duel "..............................." :swordsman 5 :orc 9)
    (order world (bert world) :move (list (id orc)) '(30 0))
    (let ((furthest (loop repeat 40
                          do
                             (advance world 0.5)
                          maximize (first (coords swordsman)))))
      (is = (+ 5 +chase-distance+) furthest "It follows, but not forever")
      (is equal '(5 0) (coords swordsman) "It has gone back")
      (is eq :idle (status swordsman))
      (false (target swordsman))
      (false (post swordsman)))))

(define-test follow-with-an-order
  :parent fighting
  (multiple-value-bind (world swordsman orc)
      (duel "..............................." :swordsman 5 :orc 9)
    (order world (anna world) :attack (list (id swordsman)) (id orc))
    (order world (bert world) :move (list (id orc)) '(30 0))
    (advance world 30)
    (true (> (first (coords swordsman)) 15) "It follows to the end")
    (is eq orc (target swordsman))
    (false (post swordsman))))

(define-test back-after-winning
  :parent fighting
  (multiple-value-bind (world swordsman farmer) (duel "............" :swordsman 0 :farmer 4)
    (loop repeat 400
          while (alive-p farmer)
          do
             (advance world 0.05))
    (is equal '(3 0) (coords swordsman))
    (advance world 0.1)
    (true (returning-p swordsman))
    (advance world 10)
    (is equal '(0 0) (coords swordsman)))
  ;; with an order it stays there
  (multiple-value-bind (world swordsman farmer) (duel "............" :swordsman 0 :farmer 4)
    (order world (anna world) :attack (list (id swordsman)) (id farmer))
    (advance world 40)
    (false (alive-p farmer))
    (is equal '(3 0) (coords swordsman))))

(define-test next-enemy-before-going-back
  :parent fighting
  (multiple-value-bind (world swordsman first) (duel "............" :swordsman 0 :farmer 3)
    (let ((second (place-actor world (bert world) :farmer '(4 0)))
          (third (place-actor world (bert world) :farmer '(9 0))))
      (setf (life second) 20 (life first) 20)
      (loop repeat 600
            while (alive-p second)
            do
               (advance world 0.05)
               (true (equal '(0 0) (post swordsman))))
      (false (alive-p first))
      (false (alive-p second) "It goes on with the next one")
      (advance world 20)
      (is equal '(0 0) (coords swordsman))
      (false (hurt-p third) "But it doesn't move from one to the next forever"))))

(define-test order-instead-of-going-back
  :parent fighting
  (multiple-value-bind (world swordsman farmer) (duel "............" :swordsman 0 :farmer 4)
    (loop repeat 400
          while (alive-p farmer)
          do
             (advance world 0.05))
    (order world (anna world) :move (list (id swordsman)) '(8 0))
    (false (post swordsman))
    (advance world 20)
    (is equal '(8 0) (coords swordsman))))

(define-test defence-on-the-way-back
  :parent fighting
  (multiple-value-bind (world swordsman farmer) (duel "............" :swordsman 0 :farmer 4)
    (loop repeat 400
          until (and (not (alive-p farmer)) (returning-p swordsman))
          do
             (advance world 0.05))
    (true (returning-p swordsman))
    (let ((orc (place-actor world (bert world) :orc (coords swordsman))))
      (setf (life orc) 10)
      (advance world 5)
      (false (alive-p orc) "It strikes back")
      (advance world 10)
      (is equal '(0 0) (coords swordsman)))))

(define-test unreachable-enemy
  :parent fighting
  ;; it tries once, and doesn't run to the shore and back forever
  (multiple-value-bind (world swordsman farmer) (duel "...~......." :swordsman 0 :farmer 4)
    (let ((furthest (loop repeat 40
                          do
                             (advance world 0.5)
                          maximize (first (coords swordsman)))))
      (is = 2 furthest))
    (is equal '(0 0) (coords swordsman))
    (loop repeat 40
          do
             (advance world 0.5)
             (is equal '(0 0) (coords swordsman)))
    ;; if the enemy moves, there may be a way
    (order world (bert world) :move (list (id farmer)) '(5 0))
    (is = 2 (loop repeat 40
                  do
                     (advance world 0.5)
                  maximize (first (coords swordsman))))))

(define-test destroying-without-an-order
  :parent fighting
  (let* ((world (draw-world "........"))
         (orc (place-actor world (anna world) :orc '(0 0)))
         (farm (finished-building world (bert world) :farm 5 0)))
    (setf (life farm) 30)
    (advance world 40)
    (false (alive-p farm))
    (is equal '(0 0) (coords orc) "It has gone back")))

(define-test news-of-the-dead
  :parent fighting
  (let* ((world (draw-world "..~"))
         (player (anna world))
         (ship (place-actor world player :ship '(2 0)))
         (elf (place-actor world player :elf '(1 0))))
    (order world player :anchor (list (id ship)) '(2 0))
    (advance world 1)
    (order world player :board (list (id elf)) (id ship))
    (advance world 5)
    (is equal (list elf) (passengers ship))
    (the-world::remove-dead world ship)
    (is equal '((:lost :ship) (:lost :elf)) (mapcar #'rest (news-since player 0)))
    (is equal '((:lost :elf)) (mapcar #'rest (news-since player 1)))
    (is equal '() (news (bert world)))
    (loop repeat (* 2 +news-size+)
          do
             (add-news player :lost :orc))
    (is = +news-size+ (length (news player)) "Old ones are forgotten")
    (is = (+ 2 (* 2 +news-size+)) (first (first (news player))))))
