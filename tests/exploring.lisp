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
    (is eq enemy (attack-target view far))
    ;; without the feature
    (setf (feature-p :fog-of-war) nil)
    (true (seen-p view '(8 0)))
    (is eq nil (action-problem view '(:build :farm) (tile-at world 8 0)))))
