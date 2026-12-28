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
