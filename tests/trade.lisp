(in-package :the-world-tests)

(define-test trade)

(defun draw-trading-world (&rest rows)
  "Return a world like DRAW-WORLD, but with villages (v) and cities (c), too."
  (let ((+letters+ (append +letters+ '((#\v . :village) (#\c . :city)))))
    (apply #'draw-world rows)))

(define-test partners
  :parent trade
  (let* ((world (draw-trading-world "...v..c~v"))
         (anna (anna world))
         (bert (bert world)))
    (flet ((partner-p (x) (trading-partner-p anna (tile-at world x 0))))
      (true (partner-p 3))
      (true (partner-p 6))
      (false (partner-p 0))
      (finished-building world anna :trading-outpost 0 0)
      (false (partner-p 0) "Not with oneself")
      (let ((other (finished-building world bert :trading-outpost 1 0)))
        (false (partner-p 1) "Not with enemies")
        (setf (faction anna) :light (faction bert) :light)
        (true (partner-p 1) "But with allies")
        (setf (seconds-left other) 5)
        (false (partner-p 1) "It isn't finished")))))

(define-test trading
  :parent trade
  (let* ((world (draw-trading-world ".....v" "......"))
         (player (anna world))
         (caravan (place-actor world player :caravan '(0 0)))
         (farmer (place-actor world player :farmer '(0 0))))
    (set-stock player :gold 0)
    (false (order world player :trade (list (id caravan)) '(5 0)) "There is no outpost")
    (is eq :outpost (trade-problem world player caravan '(5 0)))
    (let ((outpost (finished-building world player :trading-outpost 0 0)))
      (is eq :impossible (trade-problem world player caravan '(4 0)))
      (false (order world player :trade (list (id caravan)) '(4 0)) "Nobody is there")
      (false (order world player :trade (list (id farmer)) '(5 0)) "Farmers don't trade")
      (true (order world player :trade (list (id farmer) (id caravan)) '(5 0)))
      (is equal '((5 0) (0 0)) (trade-route caravan))
      (is equal (list caravan) (caravans-of world outpost))
      (is string= "Caravan (trading)" (actor-text world caravan))
      ;; 5 tiles in 2 seconds each, and 4 seconds for loading
      (advance world 12)
      (is equal '(5 0) (coords caravan))
      (is eq :working (status caravan))
      (is = 0 (resource player :gold) "Nothing yet")
      (advance world 13)
      (is equal '(0 0) (coords caravan))
      (is = 0 (resource player :gold) "It is still unloading")
      (advance world 3.5)
      (let ((profit (* +trade-rate+ (trade-factor '(5 0) '(0 0)) 28/60)))
        (true (< (abs (- (resource player :gold) profit)) 0.05) "Paid for 28 seconds")
        (advance world 28)
        (true (< (abs (- (resource player :gold) (* 2 profit))) 0.1) "It goes on and on"))
      ;; as much as half a worker in a mine
      (is = 2 (/ (getf (kind-property +overlays+ :mine :harvests) :gold) +trade-rate+))
      (let ((gold (resource player :gold)))
        (order world player :move (list (id caravan)) '(2 1))
        (is equal '() (trade-route caravan))
        (advance world 60)
        (is = gold (resource player :gold) "Another order ends it")))))

(define-test trade-ends
  :parent trade
  (let* ((world (draw-trading-world "....v.m.v"))
         (player (anna world))
         (caravan (place-actor world player :caravan '(0 0)))
         (outpost (finished-building world player :trading-outpost 0 0)))
    (set-stock player :gold 0)
    (is eq :outpost (trade-problem world player caravan '(8 0)) "Mountains are in the way")
    (is eq :outpost (trade-problem world player (place-actor world player :caravan '(7 0)) '(4 0)))
    (true (order world player :trade (list (id caravan)) '(4 0)))
    (advance world 5)
    (remove-dead world outpost)
    (advance world 40)
    (is equal '() (task caravan) "There is no way back")
    (is eq :idle (status caravan))
    (is = 0 (resource player :gold))))

(define-test closest-outpost
  :parent trade
  (let* ((world (draw-trading-world "....v...."))
         (player (anna world))
         (caravan (place-actor world player :caravan '(7 0))))
    (finished-building world player :trading-outpost 0 0)
    (finished-building world player :trading-outpost 8 0)
    (finished-building world player :trading-outpost 4 0)
    (order world player :trade (list (id caravan)) '(4 0))
    (is equal '((4 0) (8 0)) (trade-route caravan) "Not the one of the village itself")))

(define-test near-home
  :parent trade
  (let* ((world (draw-world "................m"))
         (player (anna world)))
    (set-stock player :wood 1000 :stone 1000 :gold 1000)
    (flet ((problem (x) (build-problem world player :trading-outpost (list x 0))))
      (is eq :far (problem 3) "There is no building at all")
      (place-building world player :farm (tile-at world 8 0))
      (finished-building world player :farm 3 0)
      (is equal '(3 0) (coords (oldest-building world player)) "The other one isn't finished")
      (is eq nil (problem 13))
      (is eq :far (problem 14))
      (is eq :ground (problem 16))
      (is eq nil (build-problem world player :farm '(15 0)) "Others may be everywhere")
      (set-stock player :wood 1000 :stone 1000 :gold 0)
      (is eq :cost (problem 5) "It needs gold")))
  (is equal '(:caravan) (kind-property +overlays+ :trading-outpost :trains))
  (dolist (kind '(:meadow :hills :desert :light-wood :dense-wood :stony-plain :swamp :village :city))
    (true (member kind (kind-property +overlays+ :trading-outpost :ground)))))

(define-test trade-is-saved
  :parent trade
  (flet ((after (world)
           (advance world 40)
           (let ((caravan (find :caravan (all-actors world) :key #'kind)))
             (list (task caravan) (coords caravan) (resource (anna world) :gold)))))
    (let* ((world (draw-trading-world ".....v"))
           (player (anna world))
           (caravan (place-actor world player :caravan '(0 0))))
      (finished-building world player :trading-outpost 0 0)
      (order world player :trade (list (id caravan)) '(5 0))
      (advance world 7)
      (let ((copy (restore-game (game-data world player))))
        (is equal (after world) (after copy))))))

(define-test computers-trade
  :parent trade
  (without-fog
    (let* ((world (draw-trading-world "......v" "......."))
           (player (bert world))
           (farmer (place-actor world player :farmer '(0 0)))
           (computer (add-computer world player)))
      (declare (ignorable farmer))
      (finished-building world player :farm 0 0)
      (set-stock player :wood 1000 :stone 1000 :grain 1000 :gold 1000)
      (with-plan '((:trading-outpost))
        (let ((site (the-world::find-site world computer :trading-outpost nil)))
          (true site)
          (isnt eq :village (kind site)))
        (loop repeat 300
              until (find :trade (player-actors world player)
                          :key (lambda (actor) (first (task actor))))
              do
                 (advance world 1))
        (is = 1 (count :trading-outpost (player-buildings world player) :key #'kind))
        (let ((caravan (find :caravan (player-actors world player) :key #'kind)))
          (true caravan)
          (is equal '(6 0) (first (trade-route caravan))))
        (advance world 200)
        (is = 2 (count :caravan (player-actors world player) :key #'kind)
            "Not more than in +computer-limits+"))))
  ;; without anybody to trade with, it is useless
  (without-fog
    (let* ((world (draw-world "......."))
           (player (bert world)))
      (place-actor world player :farmer '(0 0))
      (finished-building world player :farm 0 0)
      (false (the-world::find-site world (add-computer world player) :trading-outpost nil)))))

(define-test trade-in-the-gui
  :parent trade
  (without-fog
    (let* ((world (draw-trading-world "....v.." "......."))
           (player (anna world))
           (view (make-view world))
           (caravan (place-actor world player :caravan '(0 0)))
           (outpost (finished-building world player :trading-outpost 0 0))
           (village (tile-at world 4 0)))
      (setf (selected-actors view) (list caravan))
      (is equal '((:trade)) (actions view) "They aren't armed")
      (is eq nil (action-problem view '(:trade) village))
      (is string= "Trade with this village  +8 % gold" (action-text view '(:trade) village))
      (true (stringp (action-problem view '(:trade) (tile-at world 2 0))))
      ;; a right click at a village is enough
      (send-to-tile view village)
      (is equal '((4 0) (0 0)) (trade-route caravan))
      (is equal '(((4 0) (0 0))) (trade-routes view))
      (is equal '((0 0) (1 0) (2 0) (3 0) (4 0)) (route-way view '(4 0) '(0 0)))
      (is = 4 (length (route-parts view (loop for x from 0 to 6 collect (tile-at world x 0)))))
      (is equal '() (path-parts view (list village)) "It isn't drawn as an ordinary way as well")
      (is equal '() (path-targets view))
      (setf (selected-actors view) nil)
      (is string= "Caravans: 1" (building-activity world outpost))
      ;; anywhere else, it just goes there
      (setf (selected-actors view) (list caravan))
      (send-to-tile view (tile-at world 2 1))
      (is equal '() (trade-routes view))
      (true (way caravan)))
    ;; too far from home
    (let* ((world (draw-world "................"))
           (view (make-view world)))
      (finished-building world (anna world) :farm 0 0)
      (setf (selected-actors view) (list (place-actor world (anna world) :farmer '(0 0))))
      (is string= "Only up to 10 tiles from your oldest building"
          (action-problem view '(:build :trading-outpost) (tile-at world 12 0))))))

(define-test route-color
  :parent trade
  (is equal '(0 0 100) (mixed-color '(0 0 100) '(200 100 0) 0))
  (is equal '(100 50 50) (mixed-color '(0 0 100) '(200 100 0) 1/2)))

(define-test legend
  :parent trade
  ;; every symbol is explained once
  (let ((shown (loop for (name) in +task-symbols+
                     collect (symbol-row name))))
    (is equal '() (set-exclusive-or shown (loop for (name) in +legend+ collect (symbol-row name))))
    (is = (length +legend+) (length (remove-duplicates +legend+ :key #'first)))
    (dolist (entry +legend+)
      (true (assoc (first entry) +task-symbols+) "~A is a symbol" (first entry))))
  (let ((places (legend-places 1000 400 200 10 2)))
    (is equal (subseq (mapcar #'first +legend+) 2 12) (mapcar #'first places))
    (loop for ((nil nil x y width height) . others) on places
          do
             (true (<= 1000 x (+ x width) 1200))
             (loop for (nil nil nil other-y) in others
                   do
                      (true (>= (- other-y y) height) "Each has its own line"))))
  (is = 10 (legend-rows 364 839))
  (is = (length +legend+) (legend-rows 364 2000) "Not more than there are")
  (is eq nil (legend-rows 364 450) "No space")
  ;; it is remembered, if it is folded
  (let* ((world (draw-world "."))
         (view (make-view world))
         (other (make-view world)))
    (true (legend-open-p view) "Unfolded at the beginning")
    (setf (legend-open-p view) nil)
    (restore-view other (view-state view))
    (false (legend-open-p other))
    (setf (legend-open-p view) t)
    (restore-view other (view-state view))
    (true (legend-open-p other))))

(define-test scrolling-the-legend
  :parent trade
  (let ((view (make-view (draw-world ".")))
        (last (- (length +legend+) 10)))
    (is = 0 (legend-start view 10))
    (scroll-legend view 10 3)
    (is = 3 (legend-start view 10))
    (scroll-legend view 10 100)
    (is = last (legend-start view 10) "The end")
    (is = 0 (legend-start view (length +legend+)) "In a larger window, everything is shown")
    (scroll-legend view 10 -1)
    (is = 0 (legend-start view 10))
    ;; the scrollbar
    (is = 0 (scrollbar-thumb 400 10 0))
    (multiple-value-bind (place height) (scrollbar-thumb 400 10 last)
      (is = 400 (+ place height) "It reaches the lower end"))
    (loop for first from 0 to last
          do
             (is = first (scrollbar-first 400 10 (scrollbar-thumb 400 10 first))))
    (is = 0 (scrollbar-first 400 10 -50))
    (is = last (scrollbar-first 400 10 1000))
    (is = 0 (scrollbar-first 400 (length +legend+) 30) "Nothing to scroll")))

(define-test far-trade
  :parent trade
  (is = 1 (trade-factor '(3 3) '(3 3)))
  (is = 2 (trade-factor '(50 0) '(0 0)))
  (let ((world (draw-world "...")))
    (setf (step-number world) 1200)
    (true (> (trade-profit world '(80 0) '(0 0) 0)
             (* 1.5 (trade-profit world '(20 0) '(0 0) 0)))
          "More for the same time"))
  (let* ((world (draw-trading-world ".....v" "......"))
         (player (anna world))
         (view (make-instance 'view :world world :player player))
         (caravan (place-actor world player :caravan '(0 0))))
    (finished-building world player :trading-outpost 0 0)
    (setf (selected-actors view) (list caravan))
    (is string= "Trade with this village  +10 % gold"
        (action-text view '(:trade) (tile-at world 5 0)))
    (is string= "Trade" (action-text view '(:trade) (tile-at world 3 0)))))
