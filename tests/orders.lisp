(in-package :the-world-tests)

(define-test orders)

(define-test move
  :parent orders
  (let* ((world (draw-world "..."))
         (own (place-actor world (anna world) :farmer '(0 0)))
         (foreign (place-actor world (bert world) :farmer '(0 0))))
    (false (order world (anna world) :move (list (id foreign)) '(2 0)))
    (false (way foreign))
    (true (order world (anna world) :move (list (id own) (id foreign)) '(2 0)))
    (true (way own))
    (false (way foreign) "Only the own actors obey")
    (advance world 6)
    (is equal '(2 0) (coords own))
    (is equal (location own) (previous-location own))
    (false (moving-actors world))))

(define-test nonsense
  :parent orders
  (let* ((world (draw-world "..."))
         (player (anna world))
         (farmer (place-actor world player :farmer '(0 0))))
    (false (order world player :move (list (id farmer)) '(-1 5)))
    (false (order world player :move '(999) '(1 0)))
    (false (order world player :dance 1))
    (false (order world player :place-actor :unicorn '(1 0)))
    (false (order world player :place-actor :elf '(99 0)))
    (false (order world player :change-tile :nowhere '(1 0)))
    (false (order world player :train '(-1 0) :orc))
    (false (order world player :build (list (id farmer)) :barracks '(-1 0)))))
