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
  (sort (mapcar #'kind (remove-if-not #'finished-p (buildings world)))
        #'string<))

(define-test first-order
  :parent computer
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
          "It doesn't care for land, that it can't reach")))

(define-test river
  :parent computer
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
        "The other wood looks closer, but it's a long way around")))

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
      (is equal '(:barracks :farm :farm :mine :sawmill) (building-kinds world))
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
  (multiple-value-bind (world computer) (draw-computer-world)
    (let ((player (bert world)))
      (finished-building world player :sawmill 0 0)
      ;; enough for barracks, but the farm is more important
      (set-stock player :wood 59 :stone 100)
      (false (find :build (think world computer) :key #'first))
      (true (find :harvest (think world computer) :key #'first))
      (set-stock player :wood 60)
      (is eq :farm (third (find :build (think world computer) :key #'first))))))

(define-test nobody-left
  :parent computer
  (let* ((world (draw-world "."))
         (player (bert world))
         (farmer (place-actor world player :farmer '(0 0)))
         (computer (add-computer world player)))
    (remhash (id farmer) (actors world))
    (is equal '() (think world computer))))

(define-test on-a-generated-map
  :parent computer
  (with-seed (1)
    (let* ((world (make-world '("Anna" "Bert") 1))
           (player (bert world)))
      (add-computer world player)
      (advance world 720)
      (true (subsetp '(:sawmill :farm :barracks) (building-kinds world)))
      (true (warriors (player-actors world player))))))
