(in-package :the-world-tests)

(define-test movement)

(defun walk (world actor x y &optional (step 0.02))
  "Send ACTOR to X, Y, wait until it stops there and return the seconds needed."
  (send-actors world (list actor) (list x y))
  (loop for steps from 0
        while (way actor)
        when (> steps 100000)
          do
             (error "~S never arrives." actor)
        do
           (advance-actors world step)
        finally
           (return (* steps step))))

;; An elf needs 1.5 seconds for a meadow.

(define-test speed
  :parent movement
  (let* ((world (draw-world "....."
                            "....."
                            "....."))
         (elf (place-actor world nil :elf '(0 0))))
    (is near 6 (walk world elf 4 0))
    (is equal '(4 0) (coords elf))
    (is equal '(4.0 0.0) (location elf))
    (is eq :idle (status elf))
    (false (get-actors world '(0 0)))
    (true (member elf (get-actors world '(4 0))))
    (is near (* 2 1.5 (sqrt 2)) (walk world elf 2 2) "Diagonal")))

(define-test terrain
  :parent movement
  (let* ((world (draw-world ".s."))
         (elf (place-actor world nil :elf '(0 0))))
    ;; a half meadow, a swamp (3 times slower), a half meadow
    (is near (+ 0.75 4.5 0.75) (walk world elf 2 0)))
  (let* ((world (draw-world "...."
                            ".ss."
                            "...."))
         (elf (place-actor world nil :elf '(0 1))))
    (true (notany (lambda (coords) (member coords '((1 1) (2 1)) :test #'equal))
                  (find-way world elf '(3 1)))
          "The way around the swamp is faster")))

(define-test corners
  :parent movement
  (let* ((world (draw-world "..~.."
                            "..~.."
                            "....."))
         (elf (place-actor world nil :elf '(0 0))))
    (true (member '(2 2) (find-way world elf '(4 0)) :test #'equal)
          "It doesn't cut the corners of the water"))
  (let* ((world (draw-world ".~"
                            "~."))
         (elf (place-actor world nil :elf '(0 0))))
    (walk world elf 1 1)
    (is equal '(0 0) (coords elf) "It doesn't squeeze through")))

(define-test obstacles
  :parent movement
  (let* ((world (draw-world "..~..~.."
                            "..~..~.."
                            ".....~.."))
         (elf (place-actor world nil :elf '(0 0)))
         (dragon (place-actor world nil :dragon '(0 0)))
         (ship (place-actor world nil :ship '(2 0))))
    (walk world elf 7 0)
    (is equal '(4 0) (coords elf) "It stops at the final obstacle")
    (walk world elf 5 0)
    (is equal '(4 0) (coords elf) "It can't enter the target")
    (walk world dragon 7 0)
    (is equal '(7 0) (coords dragon) "It flies")
    (walk world ship 7 0)
    (is equal '(2 0) (coords ship) "It stays on the water"))
  (let* ((world (draw-world "....."
                            ".~~~."
                            ".~.~."
                            ".~~~."
                            "....."))
         (elf (place-actor world nil :elf '(0 0))))
    (walk world elf 2 2)
    (is = 2 (distance (coords elf) '(2 2)))
    (is near 0 (walk world elf 2 2) "It doesn't walk around in vain")))

(define-test change-of-mind
  :parent movement
  (let* ((world (draw-world "......"
                            "......"
                            "......"))
         (elf (place-actor world nil :elf '(0 1)))
         (largest-jump 0))
    (loop for target in '((5 1) (0 1) (3 0) (3 2) (0 0) (5 2))
          for seconds in '(1.0 0.4 0.5 1.3 0.9 20)
          do
             (send-actors world (list elf) target)
             (loop repeat (round seconds 0.02)
                   for before = (location elf)
                   do
                      (advance-actors world 0.02)
                      (setf largest-jump
                            (max largest-jump (distance before (location elf))))))
    (is equal '(5 2) (coords elf))
    (true (< largest-jump 0.015) "It moves smoothly")))

(define-test blocked-meanwhile
  :parent movement
  (let* ((world (draw-world "....."))
         (elf (place-actor world nil :elf '(0 0))))
    (send-actors world (list elf) '(4 0))
    (advance-actors world 0.3)
    (change-tile (tile-at world 1 0) :water (chance world))
    (loop repeat 500 do (advance-actors world 0.02))
    (is equal '(0.0 0.0) (location elf) "It returns to its tile")
    (false (moving-actors world))))

(define-test frame-rate
  :parent movement
  (flet ((position-after-5-seconds (&rest frames)
           (let* ((world (draw-world "....s..."))
                  (elf (place-actor world nil :elf '(0 0))))
             (send-actors world (list elf) '(7 0))
             (loop with time = 0
                   for frame = (pop frames)
                   while (< time 5)
                   do
                      (setf frames (append frames (list frame)))
                      (advance-world world frame)
                      (incf time frame))
             (first (location elf)))))
    (true (< (abs (- (position-after-5-seconds 0.02)
                     (position-after-5-seconds 0.007 0.031)))
             0.05)))
  (let* ((world (draw-world "........"))
         (elf (place-actor world nil :elf '(0 0))))
    (send-actors world (list elf) '(7 0))
    (advance-world world 60)
    (true (< (first (location elf)) 1) "Long pauses are skipped")))

(define-test ways-on-a-generated-map
  :parent movement
  (with-seed (1)
    (let ((world (make-world '("Anna" "Bert") 1)))
      (loop repeat 30
            for actor = (loop for coords = (list (random 200) (random 200))
                              for kind = (first (nth (random (length +actors+))
                                                     +actors+))
                              for actor = (make-instance 'actor :kind kind
                                                                :coords coords)
                              when (accessible-p world actor coords)
                                return actor)
            for target = (list (random 200) (random 200))
            for way = (cons (coords actor) (find-way world actor target))
            for closest = (loop for coords being the hash-keys
                                  of (reachable-coords world actor)
                                minimize (distance coords target))
            do
               (is = closest (distance (first (last way)) target)
                   "~S gets as close as possible" (kind actor))
               (true (loop for (from to) on way
                           while to
                           always (legal-step-p from to
                                                (lambda (coords)
                                                  (accessible-p world actor
                                                                coords))))
                     "~S only takes legal steps" (kind actor))))))

(define-test limited-search
  :parent movement
  (let* ((world (draw-world "...~..." "...~..." "...~..." "......."))
         (actor (place-actor world (anna world) :swordsman '(0 0))))
    (is equal '(6 0) (first (last (find-way world actor '(6 0)))))
    (let ((way (find-way world actor '(6 0) '(0 0) 4)))
      (true way "As close as possible after a few tiles")
      (true (< (length way) 4)))
    (is eq nil (the-world::search-limit world actor '(6 0)) "Somebody there can be reached")
    (true (< (the-world::search-limit world actor '(3 0)) 400) "But not a ship")
    (the-world::send-actors world (list actor) '(3 0) t)
    (is equal '(2 0) (first (last (way actor))) "It goes to the coast")))
