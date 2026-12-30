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

(define-test testing-feature
  :parent orders
  (let ((world (draw-world ".."))
        (+features+ (list :testing nil)))
    (declare (special +features+))
    (false (order world (anna world) :place-actor :elf '(0 0)))
    (false (order world (anna world) :change-tile :hills '(0 0)))
    (setf (feature-p :testing) t)
    (true (order world (anna world) :place-actor :elf '(0 0)))
    (true (order world (anna world) :change-tile :hills '(0 0)))))

(define-test moving-together
  :parent orders
  (let* ((world (draw-world "...................."
                            "...................."))
         (anna (anna world))
         (elf (place-actor world anna :elf '(0 0)))
         (farmer (place-actor world anna :farmer '(0 0)))
         (dragon (place-actor world anna :dragon '(0 0)))
         (all (list elf farmer dragon)))
    (flet ((x (actor) (first (location actor))))
      (order world anna :move (mapcar #'id all) '(10 0))
      (advance world 12)
      (true (< 4 (x farmer) 6) "It is as fast as ever")
      (is = (x farmer) (x elf) "The others wait for the slowest")
      (is = (x farmer) (x dragon))
      ;; one of them gets another order
      (order world anna :move (list (id elf)) '(19 0))
      (advance world 6)
      (true (> (x elf) (+ (x farmer) 1)) "Alone it is faster")
      (is = (x farmer) (x dragon))
      (advance world 20)
      (is equal '(10 0) (coords dragon))
      (false (some #'group-pace all) "Everybody has arrived")
      (is = 1.5 (seconds-to-cross elf (tile-at world 0 0))))))

(define-test flying-together
  :parent orders
  (let* ((world (draw-world ".ssssss."))
         (anna (anna world))
         (dragon (place-actor world anna :dragon '(0 0)))
         (goose (place-actor world anna :goose '(0 0)))
         (orc (place-actor world anna :orc '(0 0))))
    (order world anna :move (list (id dragon) (id goose)) '(7 0))
    (is = 0.8 (seconds-to-cross dragon (tile-at world 1 0)) "Swamps don't matter")
    (order world anna :move (list (id dragon) (id orc)) '(7 0))
    (is = 6 (seconds-to-cross dragon (tile-at world 1 0)) "They do for the orc")
    (advance world 10)
    (is = (first (location orc)) (first (location dragon)))))

(define-test attacking-together
  :parent orders
  (let* ((world (draw-world "................"))
         (anna (anna world))
         (elf (place-actor world anna :elf '(0 0)))
         (orc (place-actor world anna :orc '(0 0)))
         (farm (finished-building world (bert world) :farm 15 0)))
    (order world anna :attack (list (id elf) (id orc)) '(15 0))
    (advance world 10)
    (is = (first (location orc)) (first (location elf)))
    (advance world 30)
    (true (hurt-p farm))
    (false (group-pace elf) "It's fighting now")
    ;; the target disappears, while they are on the way
    (let ((other (place-actor world (bert world) :farmer '(0 0))))
      (order world anna :attack (list (id elf) (id orc)) (id other))
      (true (group-pace elf))
      (advance world 2)
      (setf (life other) 0)
      (advance world 0.2)
      (false (group-pace elf)))))

(define-test move-on
  :parent orders
  (let* ((world (draw-world "......~." "......~." "......~."))
         (player (anna world))
         (orc (place-actor world player :orc '(0 0)))
         (elf (place-actor world player :elf '(0 0)))
         (ids (list (id orc) (id elf)))
         (visited nil))
    (false (order world player :move-on ids '(99 0)))
    (false (order world (bert world) :move-on ids '(3 0)))
    (true (order world player :move-on ids '(5 0)) "They start at once")
    (is equal '(5 0) (first (last (way orc))))
    (advance world 1)
    (true (order world player :move-on ids '(5 2)))
    (true (order world player :move-on ids '(0 2)))
    (loop repeat 600
          while (way orc)
          do
             (pushnew (coords orc) visited :test #'equal)
             (advance world 0.1)
             ;; still at the same pace
             (when (and (way orc) (way elf))
               (unless (<= (distance (location orc) (location elf)) 0.01)
                 (true nil "They are together"))))
    (is equal '(0 2) (coords orc))
    (is equal '(0 2) (coords elf))
    (true (member '(5 0) visited :test #'equal))
    (true (member '(5 2) visited :test #'equal))
    ;; not reachable: as close as possible, and on from there
    (order world player :move ids '(2 2))
    (order world player :move-on ids '(7 2))
    (is equal '(5 2) (first (last (way orc))))
    (order world player :move-on ids '(5 0))
    (is equal '(5 0) (first (last (way orc))))
    (order world player :move ids '(1 1))
    (false (member '(5 2) (way orc) :test #'equal) "Another order replaces everything")))

(define-test move-on-instead-of-working
  :parent orders
  (without-needs
    (let* ((world (draw-world "......"))
           (player (anna world))
           (farmer (place-actor world player :farmer '(0 0))))
      (set-stock player :wood 500)
      (order world player :build (list (id farmer)) :farm '(5 0))
      (advance world 0.5)
      (true (order world player :move-on (list (id farmer)) '(2 0)))
      (is eq nil (task farmer))
      (is equal '(2 0) (first (last (way farmer)))))))
