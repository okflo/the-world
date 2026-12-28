(in-package :the-world-tests)

(define-test buildings)

(define-test training-problems
  :parent buildings
  (let* ((world (draw-world ".."))
         (player (anna world))
         (building (place-building world player :barracks (tile-at world 0 0))))
    (is eq :impossible (train-problem player building :orc) "It is unfinished")
    (setf (seconds-left building) 0)
    (is eq nil (train-problem player building :orc))
    (is eq :impossible (train-problem player nil :orc))
    (is eq :impossible (train-problem player building :dragon))
    (is eq :impossible (train-problem player building :farmer))
    (is eq :impossible (train-problem (bert world) building :orc))
    (is eq :cost (train-problem player building :elf) "Gold is missing")
    (false (order world player :train '(0 0) :elf))
    (false (order world player :train '(1 0) :orc) "There is no building")))

(define-test training
  :parent buildings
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
      (is equal '(1 0) (coords orc)))))

(define-test queue-limit
  :parent buildings
  (let* ((world (draw-world "."))
         (player (anna world))
         (building (finished-building world player :barracks 0 0)))
    (set-stock player :grain 1000 :gold 1000)
    (loop repeat +queue-max+
          do
             (true (order world player :train '(0 0) :amazon)))
    (false (order world player :train '(0 0) :amazon))
    (is eq :full (train-problem player building :amazon))
    (is = (- 1000 (* 10 +queue-max+)) (resource player :gold)
        "The refused one isn't paid")
    (advance world (+ 1 (* 20 +queue-max+)))
    (is = +queue-max+ (length (get-actors world '(0 0))))))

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
      (false (can-enter-p foreign (tile-at world 1 1)) "It isn't his harbour"))))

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
      (is equal '(:sawmill :farm :barracks :gold) (needs))
      (is eq :needs (build-problem world player :wizards-tower '(3 0)))
      (finished-building world player :sawmill 0 0)
      (finished-building world player :farm 2 0)
      (finished-building world (bert world) :barracks 3 1)
      (let ((barracks (place-building world player :barracks (tile-at world 0 1))))
        (is equal '(:barracks :gold) (needs) "They are unfinished")
        (setf (seconds-left barracks) 0))
      (is equal '(:gold) (needs) "It has to be mined")
      (finished-building world player :mine 1 0)
      (setf (resource (tile-at world 1 0) :gold) 50
            (gethash '(1 0) (searched player)) t)
      (order world player :produce '(1 0) :gold)
      (order world player :harvest (list (id farmer)) '(1 0))
      (advance world 1)
      (is equal '() (needs))
      (false (missing-needs world player :farm) "Others need nothing"))
    (true (order world player :build (list (id farmer)) :wizards-tower '(3 0)))
    (advance world 50)
    (true (finished-p (overlay (tile-at world 3 0))))
    (true (order world player :train '(3 0) :wizard))
    (advance world 31)
    (true (member :wizard (kinds-at world 3 0)))))
