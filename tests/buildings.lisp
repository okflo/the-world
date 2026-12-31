(in-package :the-world-tests)

(define-test buildings)

(define-test training-problems
  :parent buildings
  (without-needs
    (let* ((world (draw-world ".."))
           (player (anna world))
           (building (place-building world player :barracks (tile-at world 0 0))))
      (is eq :impossible (train-problem world player building :orc) "It is unfinished")
      (setf (seconds-left building) 0)
      (is eq nil (train-problem world player building :orc))
      (is eq :impossible (train-problem world player nil :orc))
      (is eq :impossible (train-problem world player building :dragon))
      (is eq :impossible (train-problem world player building :farmer))
      (is eq :impossible (train-problem world (bert world) building :orc))
      (is eq :cost (train-problem world player building :elf) "Gold is missing")
      (false (order world player :train '(0 0) :elf))
      (false (order world player :train '(1 0) :orc) "There is no building"))))

(define-test training
  :parent buildings
  (without-needs
    (let* ((world (draw-world ".."))
           (player (anna world))
           (building (finished-building world player :barracks 0 0)))
      (true (order world player :train '(0 0) :orc))
      (true (order world player :train '(0 0) :swordsman))
      (is = 10 (resource player :grain) "Both are paid at once")
      (advance world 19)
      (is equal '() (kinds-at world 0 0))
      (advance world 1.5)
      (is equal '(:orc) (kinds-at world 0 0))
      (advance world 13)
      (is equal '(:orc) (kinds-at world 0 0) "One after another")
      (advance world 2)
      (is equal '(:orc :swordsman) (kinds-at world 0 0))
      (false (queue building))
      (true (every (lambda (actor) (eq (owner actor) player))
                   (get-actors world '(0 0))))
      (let ((orc (find :orc (get-actors world '(0 0)) :key #'kind)))
        (true (order world player :move (list (id orc)) '(1 0)))
        (advance world 3)
        (is equal '(1 0) (coords orc))))))

(define-test queue-limit
  :parent buildings
  (without-needs
    (let* ((world (draw-world "."))
           (player (anna world))
           (building (finished-building world player :barracks 0 0)))
      (set-stock player :grain 1000 :gold 1000)
      (loop repeat +queue-max+
            do
               (true (order world player :train '(0 0) :amazon)))
      (false (order world player :train '(0 0) :amazon))
      (is eq :full (train-problem world player building :amazon))
      (is = (- 1000 (* 10 +queue-max+)) (resource player :gold)
          "The refused one isn't paid")
      (advance world (+ 1 (* 20 +queue-max+)))
      (is = +queue-max+ (length (get-actors world '(0 0)))))))

(define-test training-farmers
  :parent buildings
  (let* ((world (draw-world "."))
         (player (anna world)))
    (finished-building world player :farm 0 0)
    (true (order world player :train '(0 0) :farmer))
    (is = 50 (resource player :grain))
    (advance world 20.5)
    (is equal '(:farmer) (kinds-at world 0 0))
    (is = 50 (resource player :grain) "Farmers don't eat")))

(define-test harbour
  :parent buildings
  (without-needs
    ;; the water in the south is a river
    (let* ((world (draw-world ".h~~"
                              "..~~"
                              "...h"
                              "~~~."))
           (player (anna world))
           (farmer (place-actor world player :farmer '(0 1))))
      (flet ((problem (x y) (build-problem world player :harbour (list x y))))
        (is eq nil (problem 1 1))
        (is eq nil (problem 0 2) "At a river")
        (is eq :beside (problem 0 1))
        (is eq :beside (problem 0 0))
        (is eq :ground (problem 1 0) "Not in the hills")
        (is eq :ground (problem 2 0) "Not in the water"))
      (true (order world player :build (list (id farmer)) :harbour '(1 1)))
      (advance world 30)
      (true (finished-p (overlay (tile-at world 1 1))))
      (set-stock player :wood 170 :stone 50)
      (true (order world player :train '(1 1) :ship))
      (true (order world player :train '(1 1) :paper-ship))
      (is = 0 (resource player :wood))
      (advance world 39)
      (is equal '(:farmer :paper-ship :ship) (kinds-at world 1 1))
      (let ((ship (find :ship (get-actors world '(1 1)) :key #'kind)))
        (order world player :move (list (id ship)) '(3 0))
        (advance world 5)
        (is equal '(3 0) (coords ship) "It leaves the harbour")
        (order world player :move (list (id ship)) '(1 1))
        (advance world 5)
        (is equal '(1 1) (coords ship) "It comes back"))
      (let ((foreign (place-actor world (bert world) :ship '(2 1))))
        (false (can-enter-p foreign (tile-at world 1 1)) "It isn't his harbour")))))

(define-test harbour-diagonal-to-water
  :parent buildings
  (let ((world (draw-world ".."
                           ".~")))
    (is eq :beside (build-problem world (anna world) :harbour '(0 0))
        "Ships couldn't leave it")))

(define-test unfinished-harbour
  :parent buildings
  (let ((world (draw-world ".~")))
    (place-building world (anna world) :harbour (tile-at world 0 0))
    (false (can-enter-p (place-actor world (anna world) :ship '(1 0))
                        (tile-at world 0 0)))))

(define-test wizards-tower
  :parent buildings
  (let* ((world (draw-world "wh.." "...."))
         (player (anna world))
         (farmer (place-actor world player :farmer '(1 0))))
    (set-stock player :stone 1000 :gold 500 :grain 100)
    (flet ((needs () (missing-needs world player :wizards-tower)))
      (is equal '(:barracks) (needs))
      (is eq :needs (build-problem world player :wizards-tower '(3 0)))
      (false (order world player :build (list (id farmer)) :wizards-tower '(3 0)))
      (finished-building world (bert world) :barracks 3 1)
      (is equal '(:barracks) (needs) "They belong to somebody else")
      (let ((barracks (place-building world player :barracks (tile-at world 0 1))))
        (is equal '(:barracks) (needs) "They are unfinished")
        (setf (seconds-left barracks) 0))
      (is equal '() (needs)))
    (true (order world player :build (list (id farmer)) :wizards-tower '(3 0)))
    (advance world 50)
    (true (finished-p (overlay (tile-at world 3 0))))
    (finished-building world player :farm 2 0)
    (true (order world player :train '(3 0) :wizard))
    (advance world 31)
    (true (member :wizard (kinds-at world 3 0)))))

(define-test tree-of-buildings
  :parent buildings
  (let* ((world (draw-world "....." "....."))
         (player (anna world)))
    (flet ((possible ()
             (loop for (kind . properties) in +overlays+
                   when (and (getf properties :cost)
                             (null (missing-needs world player kind)))
                     collect kind)))
      (loop for (kind x y . new) in '((:farm 0 0 :mine :sawmill)
                                      (:mine 1 0)
                                      (:sawmill 2 0 :barracks)
                                      (:barracks 3 0 :wizards-tower :defence-tower)
                                      (:wizards-tower 4 0 :eyrie :honey-tree)
                                      (:eyrie 0 1))
            for before = (possible)
            initially
               (is equal '() (set-exclusive-or '(:farm :harbour :trading-outpost) (possible)))
            do
               (true (member kind before) "~A is possible" kind)
               (finished-building world player kind x y)
               (is equal '() (set-exclusive-or new (set-difference (possible) before))
                   "After ~A" kind)))
    (is equal '(:mine :sawmill)
        (let ((other (draw-world "..")))
          (finished-building other (anna other) :farm 0 0)
          (missing-needs other (anna other) :barracks))
        "It tells, what is missing")))

(define-test eyrie
  :parent buildings
  (let* ((world (draw-world "mmh." "...."))
         (player (anna world))
         (farmer (place-actor world player :farmer '(2 0)))
         (order (list :build (list (id farmer)) :eyrie '(1 0))))
    (flet ((give () (apply #'order world player order)))
      (set-stock player :wood 1000 :stone 1000 :gold 1000 :grain 1000)
      (false (give) "There is no wizards' tower")
      (finished-building world player :wizards-tower 3 0)
      (dolist (coords '((2 0) (0 1)))
        (is eq :ground (build-problem world player :eyrie coords) "Only on mountains"))
      (true (give))
      (is eq :any (kind-property +actors+ :dragon :terrain) "It can leave them"))
    (let ((cost (kind-property +overlays+ :eyrie :cost)))
      (loop for (kind . properties) in +overlays+
            unless (or (eq kind :eyrie) (null (getf properties :cost)))
              do
                 (true (> (reduce #'+ (remove-if-not #'numberp cost))
                          (* 2 (reduce #'+ (remove-if-not #'numberp (getf properties :cost)))))
                       "It is more expensive than ~A" kind)))
    (finished-building world player :farm 3 1)
    (let ((eyrie (finished-building world player :eyrie 0 0)))
      (is equal '(:dragon) (trainable-kinds eyrie))
      (set-stock player :grain 1000 :gold 299)
      (is eq :cost (train-problem world player eyrie :dragon))
      (set-stock player :grain 1000 :gold 300)
      (true (order world player :train '(0 0) :dragon))
      (is = 0 (resource player :gold))
      (advance world (+ 1 (kind-property +actors+ :dragon :training-seconds)))
      (is equal '(:dragon) (kinds-at world 0 0)))))

(define-test farms-for-actors
  :parent buildings
  (let* ((+actors-per-farm+ 2)
         (world (draw-world "...~~~~." "...~~~~."))
         (player (anna world))
         (barracks (finished-building world player :barracks 0 0))
         (farm (finished-building world player :farm 1 0)))
    (set-stock player :grain 1000 :gold 1000)
    (flet ((train () (order world player :train '(0 0) :orc))
           (problem () (train-problem world player barracks :orc)))
      (is = 2 (actors-fed world player))
      (is = 0 (actors-number world player))
      (true (train))
      (is = 1 (actors-number world player) "Who is in training counts, too")
      (true (train))
      (false (train))
      (is eq :farms (problem))
      (is = 900 (resource player :grain) "The refused one isn't paid")
      (finished-building world (bert world) :farm 7 1)
      (is eq :farms (problem) "It's somebody else's farm")
      (let ((second (place-building world player :farm (tile-at world 2 0))))
        (is eq :farms (problem) "It isn't finished")
        (setf (seconds-left second) 0))
      (is = 4 (actors-fed world player))
      (true (train))
      ;; people on board are still there
      (advance world 80)
      (is = 3 (length (kinds-at world 0 0)))
      (let ((ship (place-actor world player :ship '(3 0)))
            (orc (first (get-actors world '(0 0)))))
        (is = 4 (actors-number world player))
        (order world player :anchor (list (id ship)) '(3 0))
        (advance world 0.2)
        (true (order world player :board (list (id orc)) (id ship)))
        (advance world 20)
        (is equal (list orc) (passengers ship))
        (is = 4 (actors-number world player)))
      ;; without a farm, nobody has to go
      (leave-garbage world farm)
      (is = 2 (actors-fed world player))
      (is = 4 (actors-number world player))
      (is eq :farms (problem))
      (let ((+actors-per-farm+ nil))
        (is eq nil (actors-fed world player))
        (is eq nil (problem) "There is no limit")))))

(define-test stop-training
  :parent buildings
  (without-needs
    (let* ((world (draw-world ".."))
           (player (anna world))
           (building (finished-building world player :barracks 0 0)))
      (false (order world player :stop-training '(0 0)) "Nobody is trained")
      (false (order world player :stop-training '(1 0)) "There is no building")
      (set-stock player :grain 1000)
      (order world player :train '(0 0) :orc)
      (order world player :train '(0 0) :orc)
      (is = 2 (actors-number world player))
      (advance world 5)
      (false (order world (bert world) :stop-training '(0 0)))
      (true (order world player :stop-training '(0 0)))
      (is equal '() (queue building))
      (is = 0 (actors-number world player))
      (is = 900 (resource player :grain) "What was paid is lost")
      (advance world 60)
      (is equal '() (kinds-at world 0 0))
      ;; the next one needs the whole time
      (order world player :train '(0 0) :orc)
      (is = (kind-property +actors+ :orc :training-seconds)
          (the-world::training-seconds building)))))
