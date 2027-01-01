(in-package :the-world-tests)

(define-test tasks)

(define-test search
  :parent tasks
  (let* ((world (draw-world ".h"))
         (player (anna world))
         (tile (tile-at world 1 0))
         (farmer (place-actor world player :farmer '(0 0)))
         (elf (place-actor world player :elf '(0 0))))
    (setf (resource tile :gold) 50)
    (false (known-resource player tile :gold))
    (is = (average :hills :wood) (known-resource player tile :wood) "Only gold is hidden")
    (false (order world player :search (list (id elf)) '(1 0)) "Elves can't")
    (true (order world player :search (list (id farmer)) '(1 0)))
    (is eq :moving (status farmer))
    (loop while (way farmer) do (step-world world))
    (advance world 5)
    (is eq :working (status farmer))
    (is near 5 (task-seconds farmer))
    (false (known-resource player tile :gold))
    (advance world 5.5)
    (is = 50 (known-resource player tile :gold))
    (false (known-resource (bert world) tile :gold) "It isn't told to others")
    (is eq :idle (status farmer))
    (false (order world player :search (list (id farmer)) '(1 0)) "Once is enough")))

(define-test unreachable-place
  :parent tasks
  (let* ((world (draw-world "..~h"))
         (player (anna world))
         (farmer (place-actor world player :farmer '(0 0))))
    (order world player :search (list (id farmer)) '(3 0))
    (advance world 10)
    (is equal '(1 0) (coords farmer))
    (is eq :idle (status farmer))
    (false (task farmer))
    (false (searched-p player '(3 0)))))

(define-test build
  :parent tasks
  (without-needs
    (let* ((world (draw-world "hh"))
           (player (anna world))
           (tile (tile-at world 0 0))
           (farmer (place-actor world player :farmer '(0 0))))
      (true (order world player :build (list (id farmer)) :barracks '(0 0)))
      (is = 200 (resource player :wood) "It is paid, when the work begins")
      (advance world 10)
      (is = 0 (resource player :wood))
      (is = 0 (resource player :stone))
      (is = 200 (resource (bert world) :wood))
      (is eq player (owner (overlay tile)))
      (false (finished-p (overlay tile)))
      (is near 20 (seconds-left (overlay tile)))
      (advance world 20.5)
      (true (finished-p (overlay tile)))
      (is eq :idle (status farmer))
      (is eq :occupied (build-problem world player :barracks '(0 0))))))

(define-test building-on-hold
  :parent tasks
  (without-needs
    (let* ((world (draw-world "...."))
           (player (anna world))
           (view (make-view world))
           (farmer (place-actor world player :farmer '(0 0)))
           (tile (tile-at world 2 0)))
      (set-stock player :wood 59)
      (false (order world player :build (list (id farmer)) :farm '(2 0)) "It has to be affordable")
      (set-stock player :wood 60)
      (true (order world player :build (list (id farmer)) :farm '(2 0)))
      ;; something else is bought meanwhile
      (set-stock player :wood 29.5)
      (advance world 15)
      (let ((farm (overlay tile)))
        (is eq :farm (kind farm))
        (is equal '(:wood 31) (missing-for-building farm))
        (is equal '("31 wood missing!") (missing-texts (shown-missing view farm)))
        (is string= "Farm 0% on hold" (building-text world farm))
        (is string= "Farm 0% paused" (building-text world farm (bert world)) "It is a secret")
        (is string= "Missing: wood 31" (building-activity world farm))
        (is string= "Farmer (waiting)" (actor-text world farmer))
        (is equal '() (tile-symbols view tile) "Nobody is hammering")
        (is = 15 (seconds-left farm))
        (is = 29.5 (resource player :wood))
        ;; also, if it is saved meanwhile
        (let ((copy (restore-game (game-data world player))))
          (is equal '(:wood 31) (missing-for-building (overlay (tile-at copy 2 0)))))
        ;; it goes on by itself
        (set-stock player :wood 70)
        (advance world 1)
        (is = 10 (resource player :wood))
        (is equal '() (missing-for-building farm))
        (is eq :working (status farmer))
        (true (< (seconds-left farm) 15))
        (set-stock player :wood 0)
        (advance world 15)
        (true (finished-p farm) "It is paid only once")))))

(define-test build-problems
  :parent tasks
  (without-needs
    (let* ((world (draw-world "w.~"))
           (player (anna world))
           (farmer (place-actor world player :farmer '(0 0))))
      (flet ((problem (kind x)
               (build-problem world player kind (list x 0))))
        (is eq :impossible (problem :factory 0) "It has no cost")
        (is eq :impossible (problem :castle 0))
        (is eq :impossible (problem :sawmill -1))
        (is eq :ground (problem :barracks 0))
        (is eq :ground (problem :farm 0))
        (is eq :ground (problem :sawmill 1))
        (is eq nil (problem :sawmill 0))
        (is eq nil (problem :farm 1))
        (set-stock player :wood 10)
        (is eq :cost (problem :farm 1)))
      (false (order world player :build (list (id farmer)) :farm '(1 0)))
      (false (order world (bert world) :build (list (id farmer)) :sawmill '(0 0))
             "It isn't his farmer"))))

(define-test interrupted-building
  :parent tasks
  (without-needs
    (let* ((world (draw-world "h."))
           (player (anna world))
           (farmer (place-actor world player :farmer '(0 0)))
           (helper (place-actor world player :farmer '(0 0))))
      (order world player :build (list (id farmer)) :barracks '(0 0))
      (advance world 10)
      (let ((building (overlay (tile-at world 0 0))))
        (false (paused-p world building))
        (order world player :move (list (id farmer)) '(0 0))
        (advance world 5)
        (is near 20 (seconds-left building) "Nobody goes on")
        (true (paused-p world building))
        (is eq :occupied (build-problem world (bert world) :barracks '(0 0)))
        ;; there is nothing left to pay with
        (true (order world player :build (list (id farmer) (id helper))
                     :barracks '(0 0)))
        (advance world 5)
        (is near 10 (seconds-left building) "Two are twice as fast")
        (advance world 6)
        (true (finished-p building))
        (false (paused-p world building))))))

(define-test search-while-building
  :parent tasks
  (without-needs
    ;; the farmer used to forget the building
    (let* ((world (draw-world "w"))
           (player (anna world))
           (farmer (place-actor world player :farmer '(0 0))))
      (order world player :build (list (id farmer)) :sawmill '(0 0))
      (advance world 9)
      (true (order world player :search (list (id farmer)) '(0 0)))
      (advance world 10.5)
      (is eq :build (first (task farmer)))
      (advance world 7)
      (true (finished-p (overlay (tile-at world 0 0))))
      (is eq :harvest (first (task farmer))))))

;;; Searching a whole area

(define-test areas
  :parent tasks
  (is equal '((1 2) (2 2) (1 3) (2 3)) (area-coords '((1 2) (2 3))))
  (is equal '((1 2) (2 2) (1 3) (2 3)) (area-coords '((2 3) (1 2))) "Any corners")
  (is equal '((1 2)) (area-coords '((1 2) (1 2)))))

(define-test search-area
  :parent tasks
  (let* ((world (draw-world "......"
                            "......"
                            "......"))
         (player (anna world))
         (farmer (place-actor world player :farmer '(0 0)))
         (area (area-coords '((1 0) (3 1)))))
    (true (order world player :search (list (id farmer)) '(1 0) '(3 1)))
    (advance world 14)
    (is = 1 (count-if (lambda (coords) (searched-p player coords)) area)
        "One tile after another")
    (true (task farmer))
    (advance world 90)
    (true (every (lambda (coords) (searched-p player coords)) area))
    (false (searched-p player '(0 0)) "Only the area")
    (false (searched-p player '(4 0)))
    (is eq :idle (status farmer))
    (false (order world player :search (list (id farmer)) '(1 0) '(3 1))
           "There is nothing left")))

(define-test search-area-together
  :parent tasks
  (let* ((world (draw-world "......"))
         (player (anna world))
         (farmers (loop repeat 3
                        collect (place-actor world player :farmer '(0 0)))))
    (order world player :search (mapcar #'id farmers) '(0 0) '(5 0))
    (is = 3 (length (remove-duplicates (mapcar #'second (mapcar #'task farmers))
                                       :test #'equal))
        "Everybody begins at another tile")
    (advance world 45)
    (true (every (lambda (coords) (searched-p player coords))
                 (area-coords '((0 0) (5 0)))))
    (true (every (lambda (farmer) (eq (status farmer) :idle)) farmers))))

(define-test search-area-with-obstacles
  :parent tasks
  (let* ((world (draw-world "...~."
                            "...~~"))
         (player (anna world))
         (farmer (place-actor world player :farmer '(1 0))))
    (true (order world player :search (list (id farmer)) '(4 1) '(2 0)))
    (is equal '((2 0) (4 0) (2 1))
        (searchable-coords world player (list farmer) '((4 1) (2 0)))
        "Not in the water")
    (advance world 60)
    (true (searched-p player '(2 0)))
    (true (searched-p player '(2 1)))
    (false (searched-p player '(4 0)) "There is no way")
    (is eq :idle (status farmer) "It gives up")
    (false (order world player :search (list (id farmer)) '(3 0) '(3 1))
           "Only water")))

(define-test stop-searching-an-area
  :parent tasks
  (let* ((world (draw-world "......"))
         (player (anna world))
         (farmer (place-actor world player :farmer '(0 0))))
    (order world player :search (list (id farmer)) '(0 0) '(5 0))
    (advance world 11)
    (order world player :move (list (id farmer)) '(0 0))
    (advance world 30)
    (is eq :idle (status farmer))
    (is = 1 (count-if (lambda (coords) (searched-p player coords))
                      (area-coords '((0 0) (5 0)))))))

(define-test repair
  :parent tasks
  (let* ((world (draw-world "w."))
         (player (anna world))
         (tile (tile-at world 0 0))
         (farmer (place-actor world player :farmer '(0 0)))
         (sawmill (place-building world player :sawmill tile)))
    (is eq :impossible (repair-problem player (tile-at world 1 0)))
    (is eq :impossible (repair-problem player tile) "It is unfinished")
    (setf (seconds-left sawmill) 0)
    (is eq :undamaged (repair-problem player tile))
    (false (order world player :repair (list (id farmer)) '(0 0)))
    (setf (life sawmill) 300)
    (is eq :impossible (repair-problem (bert world) tile))
    (set-stock player :wood 100 :stone 100)
    ;; a half of the building for the half of the price
    (is equalp '(:wood 12.5 :stone 5.0) (repair-cost sawmill 300))
    (true (order world player :repair (list (id farmer)) '(0 0)))
    (advance world 10)
    (is near (+ 300 (* 10 +repair-rate+)) (life sawmill))
    (advance world 21)
    (false (hurt-p sawmill))
    (is = (max-life sawmill) (life sawmill))
    (is near 95 (resource player :stone))
    (is eq :harvest (first (task farmer)) "It goes back to work")
    ;; without resources it has to stop
    (setf (life sawmill) 300)
    (set-stock player :wood 1 :stone 100)
    (order world player :repair (list (id farmer)) '(0 0))
    (advance world 5)
    (true (< 300 (life sawmill) 330))
    (true (<= 0 (resource player :wood)))))

(define-test garbage
  :parent tasks
  (without-needs
    (let* ((world (draw-world "w.."))
           (player (anna world))
           (tile (tile-at world 0 0))
           (farmer (place-actor world player :farmer '(0 0)))
           (sawmill (finished-building world player :sawmill 0 0)))
      (is eq :impossible (clearing-problem player tile))
      (order world player :harvest (list (id farmer)) '(0 0))
      (setf (resource tile :wood) 0.5)
      (advance world 5)
      (let ((garbage (overlay tile)))
        (true (garbage-p garbage) "Everything is harvested")
        (false (alive-p sawmill))
        (is equal (list garbage) (buildings world))
        (is eq nil (owner garbage))
        (true (object-known-p player garbage))
        (is eq :idle (status farmer))
        (false (enemy-p player garbage) "Nobody attacks it")
        (is eq :occupied (build-problem world player :sawmill '(0 0)))
        ;; it is expensive
        (set-stock player :wood 149 :stone 100)
        (is eq :cost (clearing-problem player tile))
        (false (order world player :clear (list (id farmer)) '(0 0)))
        (set-stock player :wood 200 :stone 100)
        (setf (gethash '(0 0) (searched player)) t)
        (true (order world player :clear (list (id farmer)) '(0 0)))
        (advance world 60)
        (is = 50 (resource player :wood))
        (is = 0 (resource player :stone))
        (true (near 120 (seconds-left garbage)) "It takes very long")
        (is equal (list farmer) (workers world garbage))
        ;; it can be continued without paying again, also by others
        (order world player :move (list (id farmer)) '(2 0))
        (advance world 10)
        (true (paused-p world garbage))
        (let ((other (place-actor world (bert world) :farmer '(0 0))))
          (set-stock (bert world))
          (order world player :clear (list (id farmer)) '(0 0))
          (true (order world (bert world) :clear (list (id other)) '(0 0)))
          (advance world 70)
          (is eq nil (overlay tile) "Together they are faster")
          (is eq :idle (status other)))
        (is equal '() (buildings world))
        (is = 50 (resource player :wood))
        (true (<= (* 0.5 (average :light-wood :wood)) (resource tile :wood)
                  (* 1.5 (average :light-wood :wood))) "There is something new")
        (false (searched-p player '(0 0)))
        (set-stock player :wood 50 :stone 20)
        (is eq nil (build-problem world player :sawmill '(0 0)))))))

(define-test garbage-of-mines
  :parent tasks
  (let* ((world (draw-world "hh.."))
         (player (anna world))
         (mine (finished-building world player :mine 0 0))
         (farm (finished-building world player :farm 2 0)))
    (setf (resource (tile-at world 0 0) :stone) 0
          (resource (tile-at world 0 0) :gold) 5
          (resource (tile-at world 2 0) :grain) 0)
    (advance world 1)
    (is eq mine (overlay (tile-at world 0 0)) "There is gold, but nobody knows")
    (true (exhausted-p world mine))
    (is eq farm (overlay (tile-at world 2 0)) "Grain grows again")
    (setf (resource (tile-at world 0 0) :gold) 0)
    (advance world 1)
    (true (garbage-p (overlay (tile-at world 0 0))))))

(define-test work-on-unfinished-building
  :parent tasks
  (let* ((world (draw-world "...." "h..."))
         (player (anna world))
         (farmer (place-actor world player :farmer '(0 0)))
         (dwarf (place-actor world player :dwarf '(3 0)))
         (view (make-view world)))
    (set-stock player :wood 60)
    (true (order world player :build (list (id farmer)) :farm '(2 0)))
    (advance world 10)
    (let ((farm (overlay (tile-at world 2 0))))
      ;; it is sent away
      (true (order world player :move (list (id farmer)) '(0 0)))
      (advance world 20)
      (is equal '(0 0) (coords farmer))
      (false (finished-p farm))
      (false (order world (bert world) :harvest (list (id farmer)) '(2 0)))
      (false (order world player :harvest (list (id dwarf)) '(2 0)) "Dwarfs only build mines")
      (select-actors view (list dwarf) nil)
      (is string= "Dwarfs only build mines"
          (the-world::action-problem view '(:harvest) (tile-at world 2 0)))
      (without-fog
        (select-actors view (list farmer) nil)
        (is eq nil (the-world::action-problem view '(:harvest) (tile-at world 2 0)))
        (is string= "Finish farm" (the-world::action-text view '(:harvest) (tile-at world 2 0))))
      ;; it is paid already
      (is = 0 (resource player :wood))
      (true (order world player :harvest (list (id farmer) (id dwarf)) '(2 0)))
      (is eq nil (task dwarf))
      (is eq :build (first (task farmer)))
      (advance world 25)
      (true (finished-p farm))
      (is eq :harvest (first (task farmer)) "Then it works there"))
    ;; dwarfs do it with mines
    (place-building world player :mine (tile-at world 0 1))
    (true (order world player :harvest (list (id dwarf)) '(0 1)))
    (is eq :build (first (task dwarf)))))
