(in-package :the-world-tests)

(define-test exploring)

(define-test look-around
  :parent exploring
  (let* ((world (draw-world "...................."
                            "...................."
                            "...................."
                            "...................."
                            "...................."
                            "...................."
                            "...................."))
         (player (anna world))
         (farmer (place-actor world player :farmer '(0 0))))
    (false (explored-p player '(0 0)) "She hasn't looked around yet")
    (advance world 0.1)
    (true (explored-p player '(0 0)))
    (true (explored-p player (list +sight-distance+ 0)))
    (false (explored-p player (list (1+ +sight-distance+) 0)))
    (false (explored-p player (list +sight-distance+ +sight-distance+))
           "It is a circle")
    (false (explored-p (bert world) '(0 0)) "Everybody for himself")
    (false (explored-p player '(-1 0)))
    (false (explored-p player '(0 99)))
    (let ((number (explored-number player)))
      (advance world 1)
      (is = number (explored-number player) "Nothing new")
      (order world player :move (list (id farmer)) '(8 0))
      (advance world 25)
      (true (explored-p player '(13 0)))
      (true (explored-p player '(0 0)) "It stays explored")
      (true (> (explored-number player) number)))
    ;; buildings as well
    (finished-building world (bert world) :farm 19 0)
    (advance world 0.1)
    (true (explored-p (bert world) '(16 0)))
    (is = 7 (sight (finished-building world player :defence-tower 0 0)))))

(define-test fog-of-war
  :parent exploring
  (let* ((world (draw-world "............"))
         (player (anna world))
         (view (make-instance 'view :world world :player player))
         (far (tile-at world 11 0))
         (farmer (place-actor world player :farmer '(0 0)))
         (enemy (place-actor world (bert world) :farmer '(11 0)))
         (+features+ (list :testing t :fog-of-war t)))
    (declare (special +features+))
    (advance world 0.1)
    (setf (selected-actors view) (list farmer))
    (true (seen-p view '(0 0)))
    (false (seen-p view '(11 0)))
    (is equal '() (tile-entries view far))
    (false (attack-target view far) "Nobody knows, that he is there")
    (is string= "Not explored yet" (action-problem view '(:build :farm) far))
    (is eq nil (action-problem view '(:search) far) "That's how to explore it")
    (is equal '(0 0 0) (minimap-color view 11 0))
    (isnt equal '(0 0 0) (minimap-color view 0 0))
    ;; the fog clears
    (true (clear-fog view 0))
    (is = 0 (aref (fog view) 0 0) "At once at the beginning")
    (is = 255 (aref (fog view) 11 0))
    (false (clear-fog view 0.1) "Nothing has changed")
    (explore world player '(11 0) 1)
    (true (clear-fog view 0.5))
    (true (< 100 (aref (fog view) 11 0) 150) "Later on slowly")
    (clear-fog view 0.6)
    (is = 0 (aref (fog view) 11 0))
    (false (clear-fog view 0.1))
    (false (attack-target view far) "The place is known, but not, who is there now")
    (place-actor world player :farmer '(9 0))
    (watch world)
    (is eq enemy (attack-target view far))
    ;; without the feature
    (setf (feature-p :fog-of-war) nil)
    (true (seen-p view '(8 0)))
    (is eq nil (action-problem view '(:build :farm) (tile-at world 8 0)))))

(define-test out-of-sight
  :parent exploring
  (let* ((world (draw-world "...................."))
         (player (anna world))
         (view (make-instance 'view :world world :player player))
         (farmer (place-actor world player :farmer '(0 0)))
         (enemy (place-actor world (bert world) :farmer '(4 0)))
         (tile (tile-at world 4 0))
         (+features+ (list :testing t :fog-of-war t)))
    (advance world 0.1)
    (true (visible-p player '(4 0)))
    (is equal (list enemy) (shown-actors view tile))
    (true (move-mist view 0))
    (false (move-mist view 1) "Nothing has changed")
    ;; everybody sees the own ones
    (order world player :move (list (id farmer)) '(15 0))
    (advance world 45)
    (is equal '(15 0) (coords farmer))
    (true (known-p player '(4 0)) "The ground is remembered")
    (false (visible-p player '(4 0)))
    (is equal '() (shown-actors view tile))
    (is equal '() (tile-entries view tile))
    (is equal (list farmer) (shown-actors view (tile-at world 15 0)))
    ;; the mist comes slowly
    (true (move-mist view 0.5))
    (true (< 100 (aref (mist view) 4 0) 150))
    (move-mist view 0.6)
    (is = 255 (aref (mist view) 4 0))
    (is = 0 (aref (mist view) 15 0))
    ;; a building, that is built meanwhile, isn't known before it is seen
    (let ((farm (finished-building world (bert world) :farm 4 0)))
      (advance world 0.5)
      (is eq nil (shown-building view tile))
      (is equal '() (tile-owners view tile))
      (order world player :move (list (id farmer)) '(6 0))
      (advance world 25)
      (is eq farm (shown-building view tile))
      (is equal (list (bert world)) (tile-owners view tile))
      (order world player :move (list (id farmer)) '(15 0))
      (advance world 25)
      (false (visible-p player '(4 0)))
      (is eq farm (shown-building view tile) "It is remembered"))
    ;; without the feature
    (setf (feature-p :fog-of-war) nil)
    (is equal (list enemy) (shown-actors view tile))))

(define-test watching-seldom
  :parent exploring
  (let* ((world (draw-world "...."))
         (player (anna world)))
    (place-actor world player :farmer '(0 0))
    (advance world 0.5)
    (let ((number (visible-number player)))
      (advance world 5)
      (is = number (visible-number player) "Nobody has moved"))))

(define-test key-to-show-players
  :parent exploring
  (let* ((world (draw-world "...."))
         (view (make-view world))
         (+features+ (list :testing nil :fog-of-war t)))
    (show-next-player view)
    (is eq (anna world) (shown-player view) "Only herself")
    (setf (feature-p :testing) t)
    (show-next-player view)
    (is eq (bert world) (shown-player view))))

(define-test first-encounter
  :parent exploring
  (let* ((world (draw-world "..................~."))
         (anna (anna world))
         (bert (bert world))
         (scout (place-actor world anna :swordsman '(0 0))))
    (place-actor world bert :farmer '(19 0))
    (advance world 1)
    (is equal '() (news anna))
    (order world anna :move (list (id scout)) '(17 0))
    (advance world 60)
    (is equal (list (list 1 :found (id bert))) (news anna))
    (is equal (list (id anna)) (mapcar #'third (news bert)) "Seen from the other side")
    (order world anna :move (list (id scout)) '(0 0))
    (advance world 60)
    (order world anna :move (list (id scout)) '(17 0))
    (advance world 60)
    (is = 1 (length (news anna)) "Only the first time")))

(define-test buildings-are-found
  :parent exploring
  (let ((world (draw-world "...")))
    (place-actor world (anna world) :farmer '(0 0))
    (finished-building world (bert world) :farm 2 0)
    (advance world 1)
    (is equal (list (id (bert world))) (mapcar #'third (news (anna world))))))
