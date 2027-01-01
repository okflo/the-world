(in-package :the-world-tests)

;;; Only what doesn't need a window.

(define-test gui)

(define-test texts
  :parent gui
  (is string= "Dense wood" (kind-name :dense-wood))
  (flet ((text (height)
           (height-text (make-tile :meadow '(0 0) height))))
    (is string= "Height unknown" (text nil))
    (is string= "10000 ft above sea" (text 1))
    (is string= "10000 ft below sea" (text 0))
    (is string= "At sea level" (text map-generation:*sea-level*))))

(define-test symbols
  :parent gui
  (loop for (name) in +tasks+
        do
           (true (assoc name +task-symbols+) "~S has a symbol" name)
           (true (assoc name +activities+) "~S has a text" name)))

(define-test symbol-styles
  :parent gui
  (is eq :tools +symbol-style+)
  (loop for (name) in +task-symbols+
        do
           (true (symbol-row name) "~S has pictures" name))
  (loop for (style filename) in +symbol-sheets+
        do
           (with-open-file (sheet (assets-file filename) :element-type '(unsigned-byte 8))
             ;; width and height are at the beginning of a png-file
             (flet ((read-number ()
                      (loop with number = 0
                            repeat 4
                            do
                               (setf number (+ (* 256 number) (read-byte sheet)))
                            finally
                               (return number))))
               (file-position sheet 16)
               (is = (* +symbol-width+ (getf +symbol-frames+ :number)) (read-number)
                   "~S has all pictures" style)
               (is = (* +symbol-width+ (length +symbol-pictures+)) (read-number)
                   "~S has all rows" style)))))

(define-test symbol-rows
  :parent gui
  (let* ((world (draw-world "wh."))
         (anna (anna world)))
    (flet ((row (kind x)
             (symbol-row :harvest (finished-building world anna kind x 0))))
      (is eql (symbol-row :gather) (row :sawmill 0) "Trees need an axe")
      (is eql (symbol-row :stone) (row :mine 1) "It doesn't tell, if there is gold")
      (is eql (symbol-row :harvest) (row :farm 2)))
    (is eql (symbol-row :mount) (symbol-row :pick-up))
    (false (symbol-row :nonsense))))

(define-test symbol-frames
  :parent gui
  (let ((+symbol-frames+ '(:number 4 :seconds 2)))
    (is equal '(0 0 1 3 0)
        (mapcar (lambda (time) (symbol-frame :build time)) '(0 0.4 0.6 1.9 2.1)))
    (is = 0 (symbol-frame :exhausted 1.9) "Nobody is working there")))

(define-test activities
  :parent gui
  (without-needs
    (let* ((world (draw-world "w."))
           (player (anna world))
           (farmer (place-actor world player :farmer '(0 0))))
      (is string= "Farmer (idle)" (actor-text world farmer))
      (order world player :build (list (id farmer)) :sawmill '(0 0))
      (advance world 9)
      (is string= "Farmer (building 6 s)" (actor-text world farmer))
      (is string= "Sawmill 60%" (building-text world (overlay (tile-at world 0 0))))
      (order world player :move (list (id farmer)) '(1 0))
      (advance world 0.1)
      (is string= "Farmer (moving)" (actor-text world farmer))
      (is string= "Sawmill 60% paused"
          (building-text world (overlay (tile-at world 0 0)))))))

;;; Selecting

(defun make-view (world)
  "Return the view of Anna, it doesn't need a window as long as nothing is drawn.
She has already explored everything."
  (explore world (anna world) '(0 0) 1000)
  (make-instance 'view :world world :player (anna world)))

(define-test click-single-actor
  :parent gui
  (let* ((world (draw-world "..."))
         (view (make-view world))
         (farmer (place-actor world (anna world) :farmer '(0 0)))
         (orc (place-actor world (anna world) :orc '(1 0)))
         (foreign (place-actor world (bert world) :orc '(2 0))))
    (click-tile view (tile-at world 0 0) nil)
    (is equal (list farmer) (selected-actors view))
    (false (popup-tile view))
    (click-tile view (tile-at world 1 0) nil)
    (is equal (list orc) (selected-actors view) "It replaces the other one")
    (click-tile view (tile-at world 0 0) t)
    (is = 2 (length (selected-actors view)) "Shift adds it")
    (click-tile view (tile-at world 0 0) t)
    (is equal (list orc) (selected-actors view) "Shift again removes it")
    (click-tile view (tile-at world 2 0) t)
    (false (member foreign (selected-actors view)))
    (is equal (list orc) (selected-actors view))
    (click-tile view (tile-at world 2 0) nil)
    (is equal '() (selected-actors view) "She sees nobody there")
    (is eq (tile-at world 2 0) (selected-tile view) "This is for testing")
    (click-tile view (tile-at world 1 0) nil)
    (click-tile view nil t)
    (is equal (list orc) (selected-actors view) "Shift keeps the selection")
    (click-tile view nil nil)
    (is equal '() (selected-actors view) "Outside of the map")
    (let ((+features+ (list :testing nil :fog-of-war nil)))
      (click-tile view (tile-at world 0 0) nil)
      (remove-actor world foreign)
      (setf (get-actors world '(2 0)) nil)
      (click-tile view (tile-at world 2 0) nil)
      (is equal '() (selected-actors view) "An empty tile deselects everything")
      (is eq nil (selected-tile view)))))

(define-test frame-around-building
  :parent gui
  (let* ((world (draw-world "...."))
         (view (make-view world))
         (farmer (place-actor world (anna world) :farmer '(0 0)))
         (building (finished-building world (anna world) :barracks 2 0)))
    (flet ((framed ()
             (loop for x below 4
                   when (framed-p view (tile-at world x 0))
                     collect x)))
      (click-tile view (tile-at world 0 0) nil)
      (is equal (list farmer) (selected-actors view))
      (is equal '() (framed) "Only buildings get one")
      (click-tile view (tile-at world 2 0) nil)
      (is eq building (selected-building view))
      (is equal '(2) (framed))
      (click-tile view (tile-at world 3 0) nil)
      (is eq nil (selected-building view))
      (is equal '() (framed)))))

(define-test click-several-actors
  :parent gui
  (without-fog
    (let* ((world (draw-world ".."))
           (view (make-view world))
           (tile (tile-at world 0 0))
           (farmer (place-actor world (anna world) :farmer '(0 0)))
           (orc (place-actor world (anna world) :orc '(0 0)))
           (foreign (place-actor world (bert world) :orc '(0 0)))
           (elsewhere (place-actor world (anna world) :elf '(1 0))))
      (click-tile view tile nil)
      (is eq tile (popup-tile view))
      (is equal '() (selected-actors view))
      (is equal (list :all farmer orc foreign) (tile-entries view tile))
      (is string= "All (2)" (entry-text view :all))
      (click-popup view foreign nil)
      (is equal '() (selected-actors view))
      (is eq tile (popup-tile view) "Nothing happens")
      (click-popup view orc nil)
      (is equal (list orc) (selected-actors view))
      (false (popup-tile view))
      ;; several with shift
      (click-tile view (tile-at world 1 0) nil)
      (click-tile view tile t)
      (is equal (list elsewhere) (selected-actors view))
      (click-popup view farmer t)
      (click-popup view orc t)
      (is eq tile (popup-tile view) "It stays open")
      (is = 3 (length (selected-actors view)))
      (click-popup view orc t)
      (is = 2 (length (selected-actors view)))
      (click-popup view :all t)
      (is = 3 (length (selected-actors view)))
      (click-popup view :all nil)
      (is = 2 (length (selected-actors view)) "Without shift only these")
      (false (popup-tile view)))))

(define-test click-building
  :parent gui
  (let* ((world (draw-world ".wh"))
         (view (make-view world))
         (barracks (finished-building world (anna world) :barracks 0 0))
         (sawmill (finished-building world (anna world) :sawmill 1 0))
         (farmer (place-actor world (anna world) :farmer '(1 0))))
    (place-building world (anna world) :mine (tile-at world 2 0))
    (click-tile view (tile-at world 0 0) nil)
    (is eq barracks (selected-building view))
    (click-tile view (tile-at world 1 0) nil)
    (is equal (list sawmill farmer) (popup-entries view))
    (is string= "Sawmill (wood)" (entry-text view sawmill))
    (click-popup view sawmill nil)
    (is eq sawmill (selected-building view))
    (is equal '() (actions view) "There is nothing to do for now")
    (click-tile view (tile-at world 1 0) nil)
    (click-popup view farmer nil)
    (is equal (list farmer) (selected-actors view))
    (false (selected-building view))
    (click-tile view (tile-at world 0 0) t)
    (is equal (list farmer) (selected-actors view)
        "A building can't be added to actors")
    (click-tile view (tile-at world 2 0) nil)
    (is eq :mine (kind (selected-building view)) "Although it is unfinished")
    (is equal '() (actions view) "It can't do anything yet")
    (is string= "Mine (0%)" (entry-text view (selected-building view)))
    (is string= "Builders: 0"
        (building-activity world (selected-building view)))
    (order world (anna world) :place-actor :orc '(0 0))
    (click-tile view (tile-at world 0 0) nil)
    (is = 2 (length (tile-entries view (tile-at world 0 0))))
    (click-popup view barracks nil)
    (is eq barracks (selected-building view))
    (false (popup-tile view))
    (order world (bert world) :move (list (id farmer)) '(0 0))
    (move-actor world farmer '(0 0))
    (click-tile view (tile-at world 1 0) nil)
    (is eq sawmill (selected-building view) "Nobody is there")))

(define-test many-actors
  :parent gui
  (let* ((world (draw-world "."))
         (view (make-view world)))
    (loop repeat 30 do (place-actor world (anna world) :orc '(0 0)))
    (click-tile view (tile-at world 0 0) nil)
    (multiple-value-bind (entries number) (popup-entries view)
      (is = +popup-rows+ (length entries))
      (is = 31 number)
      (is eq :all (first entries)))
    (the-world::scroll-popup view 1000)
    (is eq (first (last (tile-entries view (tile-at world 0 0))))
        (first (last (popup-entries view))))))

;;; Selecting the target of an action

(define-test choose-target
  :parent gui
  (without-needs
    (let* ((world (draw-world "ww."))
           (view (make-view world))
           (farmer (place-actor world (anna world) :farmer '(0 0)))
           (helper (place-actor world (anna world) :farmer '(0 0)))
           (orc (place-actor world (anna world) :orc '(0 0)))
           (action '(:build :sawmill)))
      (setf (selected-actors view) (list farmer helper orc))
      (click-action view action)
      (is equal action (current-action view))
      (advance world 1)
      (false (task farmer) "Nothing happens, before a tile is clicked")
      (false (overlay (tile-at world 0 0)))
      (click-target view nil)
      (click-target view (tile-at world 2 0))
      (is equal action (current-action view) "It isn't possible there")
      (false (task farmer))
      (click-target view (tile-at world 1 0))
      (is equal '(:build (1 0) :sawmill) (task farmer))
      (is equal '(:build (1 0) :sawmill) (task helper))
      (false (task orc) "It can't build")
      (false (current-action view) "It is done only once")
      (is = 3 (length (selected-actors view))))))

(define-test cancel-action
  :parent gui
  (let* ((world (draw-world "w"))
         (view (make-view world))
         (farmer (place-actor world (anna world) :farmer '(0 0))))
    (click-tile view (tile-at world 0 0) nil)
    (click-action view '(:search))
    (click-action view '(:harvest))
    (is equal '(:harvest) (current-action view) "The last one counts")
    (click-action view '(:harvest))
    (false (current-action view) "A second click cancels it")
    (click-action view '(:harvest))
    (setf (selected-actors view) nil)
    (false (current-action view) "Nobody is left to do it")
    (false (task farmer))))

(define-test target-problems
  :parent gui
  (without-needs
    (let* ((world (draw-world "w.~h"))
           (player (anna world))
           (view (make-view world))
           (farmer (place-actor world player :farmer '(0 0))))
      (setf (selected-actors view) (list farmer))
      (flet ((problem (x &rest action)
               (action-problem view action (tile-at world x 0)))
             (text (x &rest action)
               (action-text view action (tile-at world x 0))))
        (is eq nil (problem 0 :build :sawmill))
        (is string= "Not on this ground" (problem 1 :build :sawmill))
        (is string= "Can't go there" (problem 2 :build :sawmill))
        (is string= "Can't go there" (problem 2 :search))
        (is eq nil (problem 3 :search))
        (setf (gethash '(3 0) (the-world::searched player)) t)
        (is string= "Already searched" (problem 3 :search))
        (is string= "Nothing to harvest" (problem 0 :harvest))
        (finished-building world player :farm 1 0)
        (is eq nil (problem 1 :harvest))
        (set-stock player :wood 10)
        (is string= "Too expensive" (problem 0 :build :sawmill))
        (is string= "Build sawmill" (text 0 :build :sawmill))
        ;; an own unfinished one is already paid
        (let ((building (place-building world player :sawmill (tile-at world 0 0))))
          (is eq nil (problem 0 :build :sawmill))
          (is string= "Continue sawmill" (text 0 :build :sawmill))
          (setf (seconds-left building) 0)
          (is string= "There is a building" (problem 0 :build :sawmill))
          (is string= "Build sawmill" (text 0 :build :sawmill)))))))

(define-test training-needs-no-target
  :parent gui
  (without-needs
    (let* ((world (draw-world "."))
           (view (make-view world))
           (barracks (finished-building world (anna world) :barracks 0 0)))
      (click-tile view (tile-at world 0 0) nil)
      (click-action view '(:train :orc))
      (is equal '(:orc) (queue barracks))
      (false (current-action view)))))

;;; Moving

(define-test jumps
  :parent gui
  (flet ((appearance (location seconds)
           (values (jump location seconds)))
         (height (location seconds)
           (nth-value 1 (jump location seconds))))
    ;; so slow, that it only jumps on a fifth of the way
    (let ((slow (* 5 +jump-seconds+)))
      (is equalp '(3 4) (appearance '(3.0 4.0) slow))
      (is = 0 (height '(3.0 4.0) slow))
      (is equalp '(3 4) (appearance '(3.3 4.0) slow) "It still rests")
      (is = 0 (height '(3.3 4.0) slow))
      (is near 3.5 (first (appearance '(3.5 4.0) slow)))
      (is near 1 (height '(3.5 4.0) slow) "The highest point is at the border")
      (is equalp '(4 4) (appearance '(3.7 4.0) slow) "It has already landed"))
    ;; so fast, that it is always jumping
    (let ((fast (/ +jump-seconds+ 2)))
      (is near 3.2 (first (appearance '(3.2 4.0) fast)))
      (true (< 0 (height '(3.2 4.0) fast) 1)))
    ;; there and diagonally without leaps
    (loop for seconds in '(0.5 1.5 2.5 7.5)
          do
             (true (loop for i from 0 below 1000
                         for a = (/ i 1000.0)
                         for b = (/ (1+ i) 1000.0)
                         always (< (distance (appearance (list a (- 5 a)) seconds)
                                             (appearance (list b (- 5 b)) seconds))
                                   (* 0.002 (max 1 (/ seconds +jump-seconds+)))))
                   "It moves smoothly with ~D s for a tile" seconds))))

(define-test jump-heights
  :parent gui
  (loop for (kind) in +actors+
        do
           (true (<= 0 (jump-height kind) 1) "~S" kind))
  (true (< (jump-height :ship) (jump-height :farmer)) "Ships stay on the water"))

(define-test jumping-actor
  :parent gui
  (let* ((world (draw-world "..."))
         (view (make-view world))
         (farmer (place-actor world (anna world) :farmer '(0 0)))
         (highest 0))
    (order world (anna world) :move (list (id farmer)) '(2 0))
    (loop repeat 120
          do
             (step-world world)
             (setf highest (max highest (nth-value 1 (drawn-location view farmer)))))
    (true (< (* 0.9 (jump-height :farmer)) highest (* 1.01 (jump-height :farmer))))
    (multiple-value-bind (location height) (drawn-location view farmer)
      (is equalp '(2 0) location)
      (is = 0 height "It has landed"))
    ;; tiles are 256 wide
    (multiple-value-bind (x y height) (actor-center view farmer)
      (is = 640 x)
      (is = 128 y)
      (is = 0 height))))

(define-test path-pattern
  :parent gui
  (is equal '((0 0) (10 10) (20 20)) (dashes 30 30 '(0 10)) "Dots")
  (is equal '((0 6) (10 16)) (dashes 20 20 '(6 4)) "Dashes")
  (is equal '((0 6) (8 8)) (dashes 10 10 '(6 2 0 2)) "By turns")
  (is equal '((0 6) (10 13)) (dashes 20 13 '(6 4)) "Only the first part")
  (is equal '((0 20)) (dashes 20 20 nil) "Continuous")
  (is equal '((0 0) (12 12)) (dashes 24 24 '(0 10)) "It is stretched to fit")
  (is equal '((0 0)) (dashes 4 4 '(0 10)) "At least once"))

(define-test path
  :parent gui
  (let* ((world (draw-world "...."))
         (view (make-view world))
         (farmer (place-actor world (anna world) :farmer '(0 0))))
    (order world (anna world) :move (list (id farmer)) '(3 0))
    (is equalp '((0 0) (1 0) (2 0) (3 0))
        (remove-duplicates (path-points view farmer) :test #'equalp))
    (advance world 4)
    (is equalp '((2 0) (3 0)) (last (path-points view farmer) 2))
    (true (<= (length (path-points view farmer)) 3) "What is behind disappears")))

(define-test shared-path
  :parent gui
  (let* ((world (draw-world "....."))
         (view (make-view world))
         (tiles (loop for x below 5 collect (tile-at world x 0)))
         (orcs (loop repeat 10 collect (place-actor world (anna world) :orc '(0 0))))
         (foreign (place-actor world (bert world) :orc '(4 0))))
    (is equal '() (path-parts view tiles))
    (order world (anna world) :move (mapcar #'id orcs) '(3 0))
    (order world (bert world) :move (list (id foreign)) '(0 0))
    (advance world 1)
    (is = 3 (length (path-parts view tiles)) "Everything is drawn only once")
    (is = 1 (length (path-parts view (last tiles 2))) "Only what is visible")
    (is equal '((3 0)) (path-targets view) "Foreign targets are secret")
    (order world (anna world) :move (list (id (first orcs))) '(4 0))
    (is = 2 (length (path-targets view)))
    (is = 4 (length (path-parts view tiles)))))

;;; Symbols at the tiles

(define-test tile-symbols
  :parent gui
  (without-needs
    (without-fog
      (let* ((world (draw-world ".w"))
             (anna (anna world))
             (bert (bert world))
             (view (make-view world))
             (farm (tile-at world 0 0))
             (farmers (loop repeat 2 collect (place-actor world anna :farmer '(0 0)))))
        (true (assoc :train +task-symbols+))
        (finished-building world anna :farm 0 0)
        (is equal '() (tile-symbols view farm) "Nobody is doing anything")
        (order world anna :train '(0 0) :farmer)
        (is equal (list (list :train anna 1)) (tile-symbols view farm))
        (order world anna :harvest (mapcar #'id farmers) '(0 0))
        (advance world 1)
        (is equal (list (list :train anna 1) (list :harvest anna 2))
            (tile-symbols view farm) "Two harvesting farmers share one")
        (advance world 20)
        (is equal (list (list :harvest anna 2)) (tile-symbols view farm)
            "The training is finished")
        ;; the others as well
        (finished-building world bert :barracks 1 0)
        (order world bert :train '(1 0) :orc)
        (is equal (list (list :train bert 1)) (tile-symbols view (tile-at world 1 0)))
        ;; different tasks
        (order world anna :search (list (id (first farmers))) '(0 0))
        (advance world 1)
        (is equal (list (list :search anna 1) (list :harvest anna 1))
            (tile-symbols view farm))
        (order world anna :move (list (id (first farmers))) '(0 0))
        (advance world 1)
        (is equal (list (list :harvest anna 1)) (tile-symbols view farm)
            "Only the ones, that are working, count")))))

(define-test harvest-texts
  :parent gui
  (let* ((world (draw-world "wh."))
         (player (anna world))
         (hills (tile-at world 1 0))
         (farmer (place-actor world player :farmer '(0 0))))
    (flet ((text-at (x)
             (order world player :harvest (list (id farmer)) (list x 0))
             (advance world 10)
             (actor-text world farmer)))
      (finished-building world player :sawmill 0 0)
      (finished-building world player :mine 1 0)
      (finished-building world player :farm 2 0)
      (setf (resource hills :gold) 100)
      (is string= "Farmer (harvesting wood)" (text-at 0))
      (is string= "Farmer (harvesting stone)" (text-at 1)
          "It doesn't tell, that there is gold")
      (setf (gethash '(1 0) (the-world::searched player)) t)
      (is string= "Farmer (harvesting stone)" (text-at 1))
      (order world player :produce '(1 0) :gold)
      (is string= "Farmer (harvesting gold)" (text-at 1))
      (order world player :produce '(1 0) :stone)
      (setf (resource hills :stone) 0)
      (is string= "Farmer (harvesting gold)" (text-at 1) "The stone is used up")
      (is string= "Farmer (harvesting grain)" (text-at 2)))))

;;; Fighting

(define-test attack-looks
  :parent gui
  (true (assoc :fight +task-symbols+))
  (loop for (name) in +attacks+
        for look = (rest (assoc name +attack-looks+))
        do
           (when (> (attack-property name :range) 1)
             (true look "~S can be seen flying" name))
           (when look
             (true (member (getf look :shape) '(:arrow :ball :flame :snow :bolt :glow)) "~S" name)
             (is = 3 (length (getf look :color)) "~S" name)
             (true (plusp (getf look :size)) "~S" name))))

(define-test attack-buttons
  :parent gui
  (let* ((world (draw-world "...."))
         (view (make-view world)))
    (flet ((buttons (&rest kinds)
             (setf (selected-actors view)
                   (loop for kind in kinds
                         collect (place-actor world (anna world) kind '(0 0))))
             (remove :attack (actions view) :key #'first :test-not #'eq)))
      (is equal '((:attack) (:attack :sword) (:attack :axe)) (buttons :swordsman :orc))
      (is equal '((:attack) (:attack :crossbow) (:attack :dagger) (:attack :sword))
          (buttons :amazon :swordsman))
      (is equal '((:attack)) (buttons :farmer) "Their menu is for work")
      (is = 6 (length (buttons :wizard)))
      (is equal '() (buttons :goose)))))

(define-test attack-descriptions
  :parent gui
  (loop for (name) in +attacks+
        for texts = (attack-texts name)
        do
           (true (cdr (assoc name +attack-hints+)) "~S" name)
           (true (every #'stringp texts))
           (is eq (> (attack-property name :range) 1)
               (and (search "Distance" (second texts)) t) "~S" name)
           (is eq (> (attack-property name :range) 1)
               (and (search "Distance" (reach-text name)) t) "~S" name))
  (is string= "25 damage" (power-text :fireball))
  (is string= "heals 25" (power-text :heal))
  (is string= "Close combat" (reach-text :sword))
  (is string= "Distance 2-4, whole area" (reach-text :fireball))
  (is string= "Distance 1-4, whole area, slows down" (reach-text :frost))
  (is string= "Distance attack: 2 to 4 tiles away, not closer" (second (attack-texts :fireball)))
  (true (find "Damage: 30, buildings: 60" (attack-texts :cannon) :test #'string=))
  (true (find "Gives back 25 life" (attack-texts :heal) :test #'string=))
  ;; they are smaller in a long menu
  (is > (button-height '(:attack :bow) 20) (button-height '(:attack :bow) 4))
  (is = (button-height '(:attack)) (button-height '(:attack :bow) 20)))

(define-test fight-motions-to-both-sides
  :parent gui
  (multiple-value-bind (world elf farmer) (duel "......" :elf 3 :farmer 0)
    (let ((view (make-view world)))
      (false (fights-visibly-p view elf))
      (order world (anna world) :attack (list (id elf)) (id farmer))
      (advance world 0.3)
      (true (fights-visibly-p view elf))
      (multiple-value-bind (motion passed mirrored-p) (shown-fight-motion view elf)
        (is eq :shoot-bow motion)
        (true (< 0 passed 0.5))
        (true mirrored-p "The target is at the left, but the image looks to the right"))
      (setf (raylib:camera2d-rotation (the-world::camera view)) 180.0)
      (false (nth-value 2 (shown-fight-motion view elf)) "Seen from the other side"))))

(define-test shown-impacts
  :parent gui
  (multiple-value-bind (world wizard farmer) (duel "....." :wizard 0 :farmer 3)
    (let ((view (make-view world)))
      (setf (life farmer) 1000)
      (order world (anna world) :attack (list (id wizard)) (id farmer) :fireball)
      (advance world 0.2)
      (let ((shot (first (shots world))))
        (is eq nil (shot-passed view shot) "It is still flying")
        (advance world 1)
        (true (< 0 (shot-passed view shot) 1))
        (is string= "WOOOSHHH!" (shot-word shot))))))

(define-test units
  :parent gui
  (let* ((world (draw-world "..."))
         (player (anna world))
         (barracks (finished-building world player :barracks 0 0)))
    (place-actor world player :orc '(1 0))
    (finished-building world player :farm 2 0)
    (is string= "Units 1 / 5" (units-text world player))
    (setf (queue barracks) '(:orc :elf))
    (is string= "Units 3 (2) / 5" (units-text world player))
    (let ((+actors-per-farm+ nil))
      (is string= "Units 3 (2)" (units-text world player)))))

(define-test attack-by-clicking
  :parent gui
  (without-fog
    (let* ((world (draw-world "........."))
           (view (make-view world))
           (swordsman (place-actor world (anna world) :swordsman '(0 0)))
           (tile (tile-at world 8 0))
           (farmer (place-actor world (bert world) :farmer '(8 0)))
           (orc (place-actor world (bert world) :orc '(8 0))))
      (setf (selected-actors view) (list swordsman))
      (is eq orc (attack-target view tile) "Warriors first")
      (is string= "Nobody to attack"
          (action-problem view '(:attack) (tile-at world 3 0)))
      (is eq nil (action-problem view '(:attack) tile))
      ;; with the frame
      (click-action view '(:attack))
      (click-target view (tile-at world 3 0))
      (false (target swordsman))
      (click-target view tile)
      (is eq orc (target swordsman))
      ;; with a right click
      (send-to-tile view (tile-at world 2 0))
      (false (target swordsman))
      (true (way swordsman))
      (send-to-tile view tile)
      (is eq orc (target swordsman))
      (is string= "Swordsman (attacking)"
          (progn (advance world 0.1) (actor-text world swordsman)))
      (remove-actor world orc)
      (setf (get-actors world '(8 0)) (list farmer))
      (is eq farmer (attack-target view tile))
      (setf (get-actors world '(8 0)) nil)
      (is eq (finished-building world (bert world) :farm 8 0)
          (attack-target view tile)))))

(define-test healing-by-clicking
  :parent gui
  (let* ((world (draw-world "..."))
         (view (make-view world))
         (wizard (place-actor world (anna world) :wizard '(0 0)))
         (orc (place-actor world (anna world) :orc '(1 0)))
         (other (place-actor world (anna world) :orc '(1 0)))
         (tile (tile-at world 1 0)))
    (setf (selected-actors view) (list wizard))
    (is string= "Nobody is hurt" (action-problem view '(:attack :heal) tile))
    (setf (life orc) 120
          (life other) 110)
    (is eq other (attack-target view tile :heal) "The one, who needs it most")
    (is eq nil (attack-target view tile) "Friends aren't attacked")
    (click-action view '(:attack :heal))
    (click-target view tile)
    (advance world 0.5)
    (is = 135 (life other))))

(define-test forget-the-dead
  :parent gui
  (let* ((world (draw-world ".."))
         (view (make-view world))
         (orc (place-actor world (anna world) :orc '(0 0)))
         (farmer (place-actor world (anna world) :farmer '(0 0)))
         (farm (finished-building world (anna world) :farm 1 0)))
    (setf (selected-actors view) (list orc farmer)
          (life orc) 0)
    (forget-dead view)
    (is equal (list farmer) (selected-actors view))
    (setf (selected-building view) farm)
    (forget-dead view)
    (is eq farm (selected-building view))
    (setf (life farm) 0)
    (forget-dead view)
    (false (selected-building view))))

(define-test strike
  :parent gui
  (multiple-value-bind (world orc farmer) (duel ".." :orc 0 :farmer 1)
    (is equalp '(0 0) (strike-offset orc))
    (order world (anna world) :attack (list (id orc)) (id farmer))
    (advance world 0.2)
    (true (< 0.1 (first (strike-offset orc)) 0.5) "It dashes to the right")
    (is equal (list (list :fight (anna world) 1))
        (tile-symbols (make-view world) (tile-at world 0 0)))
    (advance world 0.5)
    (is equalp '(0 0) (strike-offset orc))))

(define-test result
  :parent gui
  (multiple-value-bind (world orc farmer) (duel ".." :orc 0 :farmer 1)
    (let ((view (make-view world)))
      (is eq nil (result-text view))
      (remove-actor world farmer)
      (is string= "You have won" (result-text view))
      (place-actor world (bert world) :farmer '(1 0))
      (remove-actor world orc)
      (is string= "You have lost" (result-text view)))))

(define-test search-area-by-dragging
  :parent gui
  (let* ((world (draw-world "...~"
                            "...~"))
         (view (make-view world))
         (farmer (place-actor world (anna world) :farmer '(0 0)))
         (action '(:search)))
    (flet ((texts (x y)
             (multiple-value-list (target-texts view action (tile-at world x y)))))
      (setf (selected-actors view) (list farmer))
      (click-action view action)
      (is equal '("Search for gold" nil) (texts 0 0))
      (setf (area-start view) (tile-at world 1 0))
      (is equal '("Search for gold" nil) (texts 1 0) "Only one tile")
      (is equal '("Search 4 tiles for gold" nil) (texts 3 1))
      (setf (area-start view) (tile-at world 3 0))
      (is equal '("Search 0 tiles for gold" "Nothing left to search") (texts 3 1))
      (order-search view (tile-at world 3 0) (tile-at world 3 1))
      (is equal action (current-action view) "It stays chosen")
      (order-search view (tile-at world 1 0) (tile-at world 2 1))
      (false (current-action view))
      (is equal '(:search (1 0)) (subseq (task farmer) 0 2)))))

(define-test exhausted-buildings
  :parent gui
  (let* ((world (draw-world "ww"))
         (view (make-view world))
         (own (finished-building world (anna world) :sawmill 0 0))
         (foreign (finished-building world (bert world) :sawmill 1 0)))
    (is string= "Sawmill" (building-text world own))
    (is equal '() (tile-symbols view (tile-at world 0 0)))
    (setf (resource (tile-at world 0 0) :wood) 0
          (resource (tile-at world 1 0) :wood) 0)
    (is string= "Sawmill exhausted" (building-text world own))
    (is equal (list (list :exhausted (anna world) 1))
        (tile-symbols view (tile-at world 0 0)))
    (true (assoc :exhausted +task-symbols+))
    (is string= "Sawmill" (building-text world foreign (anna world))
        "Others aren't told")
    (is equal '() (tile-symbols view (tile-at world 1 0)))))

(define-test select-mine
  :parent gui
  (let* ((world (draw-world "hh"))
         (view (make-view world))
         (tile (tile-at world 0 0))
         (mine (finished-building world (anna world) :mine 0 0))
         (farmer (place-actor world (anna world) :farmer '(0 0))))
    (setf (resource tile :gold) 50)
    (click-tile view tile nil)
    (is equal (list mine farmer) (popup-entries view) "Although somebody is there")
    (is string= "Mine (stone)" (entry-text view mine))
    (click-popup view mine nil)
    (is eq mine (selected-building view))
    (is equal '((:train :dwarf) (:send-trained) (:produce :stone) (:produce :gold)) (actions view))
    (true (active-action-p view '(:produce :stone)))
    (is string= "Harvest stone" (product-text view :stone))
    (is string= "Gold: not found yet" (product-text view :gold))
    (click-action view '(:produce :gold))
    (true (active-action-p view '(:produce :stone)) "It isn't possible yet")
    (setf (gethash '(0 0) (searched (anna world))) t)
    (is string= "Harvest gold" (product-text view :gold))
    (click-action view '(:produce :gold))
    (true (active-action-p view '(:produce :gold)))
    (false (active-action-p view '(:produce :stone)))
    (false (current-action view) "It needs no target")
    (is string= "Mine (gold)" (entry-text view mine))
    (setf (resource tile :gold) 0)
    (is string= "Gold: nothing left" (product-text view :gold))
    (setf (resource tile :stone) 0)
    (is string= "Mine (exhausted)" (entry-text view mine))
    (finished-building world (bert world) :mine 1 0)
    (click-tile view (tile-at world 1 0) nil)
    (is eq nil (selected-building view) "The other one isn't hers")))

(define-test gold-mark
  :parent gui
  (let* ((world (draw-world "h"))
         (view (make-view world))
         (tile (tile-at world 0 0)))
    (setf (resource tile :gold) 50)
    (false (gold-found-p view tile) "Nobody has searched")
    (setf (gethash '(0 0) (searched (bert world))) t)
    (false (gold-found-p view tile) "Only Bert knows it")
    (setf (gethash '(0 0) (searched (anna world))) t)
    (true (gold-found-p view tile))
    (setf (resource tile :gold) 0)
    (false (gold-found-p view tile) "Nothing is left")))

(define-test gold-symbol
  :parent gui
  (is equal '((2 -1 3)) (mirrored-curl '((1 -2 3))))
  (is equal +gold-curl+ (mirrored-curl (mirrored-curl +gold-curl+))))

(define-test ripples
  :parent gui
  (loop for (nil nil waves-right waves-down seconds) in +ripples+
        do
           (true (and (integerp waves-right) (integerp waves-down))
                 "Otherwise there are edges between the tiles")
           (true (plusp seconds)))
  (true (subsetp +rippling-kinds+ (mapcar #'first +tiles+)))
  (true (search "shift += vec2(1.000, 2.000) * sin(6.2831853 * (dot(place, vec2(-3.000, 4.000)) / 8.000 - time / 5.000));"
                (ripple-source '((1 2 -3 4 5)))))
  (false (search "+=" (ripple-source '())) "The water stands still")
  (flet ((area (x y)
           (multiple-value-list
            (ripple-source-area (make-tile :water (list x y) nil)))))
    (is equal '(0 0) (area 0 0))
    (is equal '(256 768) (area 1 3))
    (is equal (area 1 3) (area (+ 1 +ripple-tiles+) (+ 3 +ripple-tiles+)))))

(define-test select-all-kinds-of-buildings
  :parent gui
  (loop for (kind) in +overlays+
        do
           (let* ((world (draw-world "."))
                  (view (make-view world))
                  (tile (tile-at world 0 0))
                  (building (finished-building world (anna world) kind 0 0)))
             (click-tile view tile nil)
             (is eq building (selected-building view) "~A, nobody is there" kind)
             (place-actor world (anna world) :farmer '(0 0))
             (click-tile view tile nil)
             (true (member building (popup-entries view))
                   "~A with a farmer" kind)
             (true (stringp (entry-text view building))))))

(define-test build-actions
  :parent gui
  (let* ((world (draw-world "h.~" "..."))
         (player (anna world))
         (view (make-view world)))
    (setf (selected-actors view)
          (list (place-actor world player :farmer '(0 0))))
    (is equal (loop for kind in +build-order+
                    collect (list :build kind))
        (build-actions view) "All of them, also the ones, that aren't possible yet")
    (is string= "Only at the coast or a river"
        (action-problem view '(:build :harbour) (tile-at world 0 1)))
    (is string= "Needs farm, mine, sawmill"
        (action-problem view '(:build :barracks) (tile-at world 0 1)))
    (is string= "Needs barracks" (needs-text view :wizards-tower))
    (is eq nil (needs-text view :farm))
    ;; they are in a menu of their own
    (true (member '(:build-menu) (actions view) :test #'equal))
    (false (find :build (actions view) :key #'first))
    (click-action view '(:build-menu))
    (true (eq :build-menu (submenu view)))
    (false (current-action view))
    ;; one, that isn't possible yet, only tells, what is missing
    (false (message-texts view))
    (click-action view '(:build :wizards-tower))
    (true (search "Needs barracks" (first (message-texts view))))
    (false (current-action view))
    (true (eq :build-menu (submenu view)) "Something else can be chosen")
    (let ((+message-seconds+ -1))
      (false (message-texts view) "It disappears after a while"))
    (click-action view '(:build :harbour))
    (is equal '(:build :harbour) (current-action view))
    (false (eq :build-menu (submenu view)) "It folds, to see the map")
    (true (active-action-p view '(:build-menu)))
    (click-action view '(:build-menu))
    (setf (selected-actors view) nil)
    (forget-dead view)
    (false (eq :build-menu (submenu view)) "There is nobody to build")))

(define-test more-farms-needed
  :parent gui
  (let* ((+actors-per-farm+ 1)
         (world (draw-world ".." ".."))
         (player (anna world))
         (view (make-view world))
         (barracks (finished-building world player :barracks 0 0)))
    (finished-building world player :farm 1 0)
    (set-stock player :grain 1000 :gold 1000)
    (setf (selected-building view) barracks)
    (click-action view '(:train :orc))
    (is equal '(:orc) (queue barracks))
    (false (message-texts view))
    (click-action view '(:train :orc))
    (is = 1 (length (queue barracks)))
    (true (search "more farms" (first (message-texts view))))
    (finished-building world player :farm 0 1)
    (set-stock player :grain 1000)
    (click-action view '(:train :amazon))
    (true (search "Too expensive" (first (last (message-texts view)))))))

(define-test minimap
  :parent gui
  ;; 4 tiles wide, so each is a quarter of the minimap
  (let* ((world (draw-world "...." "...."))
         (view (make-view world))
         (tile (/ +minimap-size+ 4)))
    (place-actor world (anna world) :farmer '(0 0))
    (place-actor world (anna world) :orc '(3 1))
    (place-actor world (bert world) :orc '(2 0))
    (is equal (list (list (* 0.5 tile) (* 0.5 tile))
                    (list (* 3.5 tile) (* 1.5 tile)))
        (sort (minimap-dots view) #'< :key #'first)
        "The others aren't shown")
    (is equal (list 0 (* 2 tile)) (minimap-position view -5 9)
        "Never outside of the minimap")
    (loop for (kind) in +minimap-colors+
          do
             (true (assoc kind +tiles+)))))

(define-test harvest-symbols
  :parent gui
  (let* ((world (draw-world "hwh"))
         (view (make-view world)))
    (flet ((start (player kind x)
             (finished-building world player kind x 0)
             (setf (resource (tile-at world x 0) :gold) 500
                   (gethash (list x 0) (searched player)) t)
             (let ((farmer (place-actor world player :farmer (list x 0))))
               (order world player :harvest (list (id farmer)) (list x 0))))
           (names (x)
             (mapcar #'first (tile-symbols view (tile-at world x 0)))))
      (start (anna world) :mine 0)
      (start (anna world) :sawmill 1)
      (start (bert world) :mine 2)
      (order world (bert world) :produce '(2 0) :gold)
      (advance world 1)
      (is equal '(:stone) (names 0))
      (order world (anna world) :produce '(0 0) :gold)
      (is equal '(:gold) (names 0))
      (is equal '(:harvest) (names 1) "Only mines have a choice")
      (is equal '(:harvest) (names 2) "It doesn't tell, that he has found gold"))))

(define-test health-of-buildings
  :parent gui
  (let* ((world (draw-world "w"))
         (sawmill (finished-building world (anna world) :sawmill 0 0)))
    (is string= "Health 600 / 600" (health-text sawmill))
    (setf (life sawmill) 449.5)
    (is string= "Health 450 / 600" (health-text sawmill))
    (is string= "Workers: 0" (building-activity world sawmill))))

(define-test farmer-menu
  :parent gui
  (let* ((world (draw-world ".."))
         (player (anna world))
         (view (make-view world)))
    (setf (selected-actors view) (list (place-actor world player :farmer '(0 0))))
    (is equal '((:build-menu) (:harvest) (:gather-menu) (:search) (:repair) (:clear) (:attack))
        (actions view))
    (is equal '() (submenu-actions view))
    (click-action view '(:gather-menu))
    (is equal '((:gather :wood) (:gather :stone) (:gather :grain)) (submenu-actions view))
    (click-action view '(:build-menu))
    (is equal (build-actions view) (submenu-actions view) "Only one is unfolded")
    (click-action view '(:build-menu))
    (is equal '() (submenu-actions view))
    (click-action view '(:gather-menu))
    (setf (selected-actors view) (list (place-actor world player :elf '(1 0))))
    (is equal '() (submenu-actions view))
    (forget-dead view)
    (is eq nil (submenu view))
    (is equal '((:attack)) (subseq (actions view) 0 1))))

(define-test farmers-choose
  :parent gui
  (let* ((world (draw-world "h.h"))
         (player (anna world))
         (view (make-view world))
         (tile (tile-at world 0 0))
         (mine (finished-building world player :mine 0 0))
         (farmers (loop repeat 3 collect (place-actor world player :farmer '(0 0)))))
    (setf (resource tile :gold) 500)
    (setf (selected-actors view) farmers)
    (flet ((work ()
             (click-action view '(:harvest))
             (click-target view tile)))
      ;; as long as no gold is found, there is nothing to choose
      (is string= "Work here" (action-text view '(:harvest) tile))
      (work)
      (is eq nil (work-choice view))
      (advance world 1)
      (is equal '(:stone 3) (products-in-work world mine))
      (setf (gethash '(0 0) (searched player)) t)
      (is equal '(:stone :gold) (work-options view tile))
      (work)
      (is eq tile (work-choice view))
      (false (current-action view))
      (true (active-action-p view '(:work-on :stone)))
      (click-action view '(:work-on :gold))
      (is eq nil (work-choice view))
      (advance world 1)
      (is equal '(:gold 3) (products-in-work world mine))
      (true (active-action-p view '(:work-on :gold)))
      ;; only one of them changes
      (setf (selected-actors view) (list (first farmers)))
      (work)
      (click-action view '(:work-on :stone))
      (advance world 1)
      (is equal '(:stone 1 :gold 2) (products-in-work world mine))
      (is string= "Farmer (harvesting stone)" (actor-text world (first farmers)))
      (is string= "Farmer (harvesting gold)" (actor-text world (second farmers)))
      (is string= "Mine (stone, gold)" (entry-text view mine))
      (is string= "Workers: stone 1, gold 2" (building-activity world mine))
      (is equal (list (list :stone player 1) (list :gold player 2))
          (tile-symbols view tile))
      ;; the mine still changes all of them
      (setf (selected-actors view) nil
            (selected-building view) mine)
      (true (active-action-p view '(:produce :gold)))
      (click-action view '(:produce :stone))
      (is equal '(:stone 3) (products-in-work world mine))
      (false (active-action-p view '(:produce :gold)))
      (setf (selected-building view) nil
            (selected-actors view) farmers)
      ;; the question disappears together with the farmers
      (work)
      (setf (selected-actors view) nil)
      (forget-dead view)
      (is eq nil (work-choice view))
      ;; without gold, there is nothing to choose any more
      (setf (resource tile :gold) 0
            (selected-actors view) farmers)
      (work)
      (is eq nil (work-choice view)))))

(define-test repair-by-clicking
  :parent gui
  (let* ((world (draw-world "w."))
         (view (make-view world))
         (tile (tile-at world 0 0))
         (sawmill (finished-building world (anna world) :sawmill 0 0)))
    (setf (selected-actors view)
          (list (place-actor world (anna world) :farmer '(1 0))))
    (is string= "Not damaged" (action-problem view '(:repair) tile))
    (is string= "No own building"
        (action-problem view '(:repair) (tile-at world 1 0)))
    (setf (life sawmill) 500)
    (click-action view '(:repair))
    (click-target view tile)
    (advance world 5)
    (is string= "Farmer (repairing)"
        (actor-text world (first (selected-actors view))))
    (is equal (list (list :repair (anna world) 1)) (tile-symbols view tile))))

(define-test remember-groups
  :parent gui
  (let* ((world (draw-world "......"))
         (view (make-view world))
         (elf (place-actor world (anna world) :elf '(0 0)))
         (orc (place-actor world (anna world) :orc '(1 0)))
         (farmer (place-actor world (anna world) :farmer '(2 0)))
         (farm (finished-building world (anna world) :farm 3 0)))
    (setf (selected-actors view) (list elf orc))
    (handle-number view 1 :control-p t)
    (setf (selected-actors view) (list orc farmer))
    (handle-number view 9 :control-p t)
    (setf (selected-actors view) nil
          (selected-building view) farm)
    (handle-number view 2 :control-p t)
    (false (assoc 2 (groups view)) "Buildings aren't remembered")
    (handle-number view 5)
    (is eq farm (selected-building view) "There is no group 5")
    (handle-number view 1)
    (is equal (list elf orc) (selected-actors view))
    (is eq nil (selected-building view))
    (handle-number view 9)
    (is equal (list orc farmer) (selected-actors view))
    (is equal '(1 9) (group-numbers view orc))
    (is equal '(1) (group-numbers view elf))
    ;; the dead leave their groups
    (setf (life orc) 0)
    (forget-dead view)
    (handle-number view 1)
    (is equal (list elf) (selected-actors view))
    ;; replace a group
    (setf (selected-actors view) (list farmer))
    (handle-number view 1 :control-p t)
    (is equal '() (group-numbers view elf))
    (is equal '(1 9) (group-numbers view farmer))
    (setf (life farmer) 0)
    (forget-dead view)
    (is equal '() (groups view) "Nobody is left")))

(define-test change-tiles-by-key
  :parent gui
  (let* ((world (draw-world ".."))
         (view (make-view world))
         (tile (tile-at world 0 0))
         (+features+ (list :testing t)))
    (setf (selected-tile view) tile)
    (handle-number view 2)
    (is eq :meadow (kind tile) "The numbers alone are for groups")
    (handle-number view 2 :alt-p t)
    (is eq :hills (kind tile))
    (setf (feature-p :testing) nil)
    (handle-number view 3 :alt-p t)
    (is eq :hills (kind tile) "Only for testing")))

(define-test clearing-by-clicking
  :parent gui
  (let* ((world (draw-world "w.."))
         (view (make-view world))
         (player (anna world))
         (tile (tile-at world 0 0))
         (farmer (place-actor world player :farmer '(0 0)))
         (garbage (leave-garbage world
                                 (finished-building world player :sawmill 0 0))))
    (setf (selected-actors view) (list farmer))
    (true (member '(:clear) (actions view) :test #'equal))
    (is string= "No garbage" (action-problem view '(:clear) (tile-at world 1 0)))
    (is string= "There is garbage" (action-problem view '(:build :sawmill) tile))
    (set-stock player)
    (is string= "Needs Wood 150  Stone 100" (action-problem view '(:clear) tile))
    (set-stock player :wood 150 :stone 100)
    (is eq nil (action-problem view '(:clear) tile))
    (is string= "Clear up  Wood 150  Stone 100" (action-text view '(:clear) tile))
    (is string= "Garbage" (building-text world garbage player))
    (is equal (list farmer) (tile-entries view tile) "It can't be selected")
    (click-action view '(:clear))
    (click-target view tile)
    (advance world 90)
    (is string= "Farmer (clearing up 90 s)" (actor-text world farmer))
    (is string= "Garbage 50%" (building-text world garbage player))
    (is string= "Clear up" (action-text view '(:clear) tile) "It is paid")
    (is equal (list (list :clear player 1)) (tile-symbols view tile))))

(define-test foreign-actor-in-popup
  :parent gui
  (without-fog
    (let* ((world (draw-world ".."))
           (view (make-view world))
           (orc (place-actor world (bert world) :orc '(0 0))))
      (click-tile view (tile-at world 0 0) nil)
      (is equal (list orc) (popup-entries view))
      (is equal '() (selected-actors view)))))

(define-test building-with-actors
  :parent gui
  (let* ((world (draw-world "w."))
         (view (make-view world))
         (sawmill (finished-building world (anna world) :sawmill 0 0))
         (farmer (place-actor world (anna world) :farmer '(0 0)))
         (elf (place-actor world (anna world) :elf '(1 0))))
    (click-tile view (tile-at world 0 0) nil)
    (is eq sawmill (selected-building view) "It is selected at once")
    (is equal (list sawmill farmer) (popup-entries view) "The actors are listed")
    (true (entry-selected-p view sawmill))
    (false (entry-selected-p view farmer))
    (click-popup view farmer nil)
    (is equal (list farmer) (selected-actors view))
    (false (selected-building view))
    ;; with shift, the building doesn't replace the actors
    (click-tile view (tile-at world 1 0) nil)
    (click-tile view (tile-at world 0 0) t)
    (is equal (list elf) (selected-actors view))
    (false (selected-building view))
    (is equal (list sawmill farmer) (popup-entries view))))

(define-test rubber-band
  :parent gui
  (without-fog
    (let* ((world (draw-world "......"
                              "......"))
           (view (make-view world))
           (farmer (place-actor world (anna world) :farmer '(0 0)))
           (orc (place-actor world (anna world) :orc '(1 1)))
           (elf (place-actor world (anna world) :elf '(4 0)))
           (sawmill (finished-building world (anna world) :farm 5 1)))
      (place-actor world (bert world) :orc '(1 0))
      (select-building view sawmill)
      ;; it doesn't matter, where it starts
      (select-area view 700 500 0 0 nil)
      (is equal (list orc farmer) (selected-actors view) "Only the own ones")
      (false (selected-building view))
      (is equal (list :all farmer orc) (popup-entries view))
      (is string= "All (2)" (entry-text view :all))
      (true (entry-selected-p view :all) "All are preselected")
      (true (popup-tile view))
      ;; both are 160 wide, the orc stands at the right, however far the band was drawn
      (is equalp (list (list (+ 384 80) (- 384 80)) (list (- 128 80) (- 128 80)))
          (popup-sides view))
      ;; choose from them
      (click-popup view orc t)
      (is equal (list farmer) (selected-actors view))
      (false (entry-selected-p view :all))
      (click-popup view :all t)
      (is = 2 (length (selected-actors view)))
      (click-popup view orc nil)
      (is equal (list orc) (selected-actors view))
      (false (popup-tile view))
      (is equal '() (popup-actors view))
      (is equal '() (popup-sides view))
      ;; more with shift
      (select-area view 1000 0 1400 200 t)
      (is equal (list elf orc) (selected-actors view))
      (false (popup-tile view) "It is only one")
      (select-area view 1000 0 1400 200 t)
      (is equal (list elf orc) (selected-actors view) "It never deselects")
      ;; the dead aren't listed any more
      (select-area view 0 0 5000 5000 nil)
      (is = 4 (length (popup-entries view)))
      (setf (life elf) 0)
      (is equal (list :all farmer orc) (popup-entries view))
      ;; nobody
      (select-area view 600 0 900 200 nil)
      (is equal '() (selected-actors view)))))

(define-test gather-by-hand
  :parent gui
  (let* ((world (draw-world "w.~"))
         (player (anna world))
         (view (make-view world))
         (farmer (place-actor world player :farmer '(0 0)))
         (wood (tile-at world 0 0)))
    (setf (selected-actors view) (list farmer))
    (click-action view '(:gather-menu))
    (is eq :gather-menu (submenu view))
    (is string= "Gather wood" (action-text view '(:gather :wood) wood))
    (is string= "No stone here" (action-problem view '(:gather :stone) wood))
    (is eq nil (action-problem view '(:gather :wood) wood))
    (click-action view '(:gather :wood))
    (is equal '(:gather :wood) (current-action view))
    (is eq nil (submenu view) "It folds, to see the map")
    (true (active-action-p view '(:gather-menu)))
    (click-target view wood)
    (advance world 1)
    (is equal (list (list :gather player 1)) (tile-symbols view wood))
    (true (active-action-p view '(:gather :wood)))
    (false (active-action-p view '(:gather :grain)))
    (finished-building world player :sawmill 0 0)
    (is string= "There is a building" (action-problem view '(:gather :wood) wood))
    (setf (selected-actors view) (list (place-actor world player :elf '(1 0))))
    (false (find :gather-menu (actions view) :key #'first))
    (order world player :gather (list (id farmer)) :grain '(1 0))
    (advance world 8)
    (is equal (list (list :harvest player 1)) (tile-symbols view (tile-at world 1 0))
        "Grain needs no axe")))

(define-test bring-into-view
  :parent gui
  (let ((places '((0 0) (100 40))))
    (is equal '(50 20) (best-center places 300 300))
    (is equal '(50 20) (best-center places 101 300))
    (true (member (best-center places 50 300) places :test #'equal)
          "Too far apart, so at least one of them"))
  (let* ((world (draw-world "...................." "...................."))
         (view (make-view world))
         (elf (place-actor world (anna world) :elf '(18 1))))
    (flet ((target-x ()
             (round (the-world::vx (raylib:camera2d-target (the-world::camera view)))))
           (middle-x ()
             (round (- (first (multiple-value-list (actor-center view elf)))
                       (/ (+ the-world::+menu-margin+ the-world::+menu-width+)
                          2 (raylib:camera2d-zoom (the-world::camera view))))))
           (place ()
             (subseq (multiple-value-list (actor-center view elf)) 0 2)))
      (false (in-view-p view (place) 1024 1024))
      (show-actors view (list elf) 1024 1024)
      (is = (middle-x) (target-x) "In the middle beside the menu")
      ;; the offset is the middle of the window, but there is none
      (setf (raylib:camera2d-offset (the-world::camera view)) (3d-vectors:vec 512 512))
      (true (in-view-p view (place) 1024 1024))
      ;; whoever is in view doesn't move the map
      (setf (raylib:camera2d-target (the-world::camera view)) (3d-vectors:vec (- (first (place)) 100)
                                                                   (second (place))))
      (let ((before (target-x)))
        (show-actors view (list elf) 1024 1024)
        (is = before (target-x)))
      ;; with its number
      (setf (selected-actors view) (list elf)
            (raylib:camera2d-target (the-world::camera view)) (3d-vectors:vec 0 0))
      (handle-number view 3 :control-p t)
      (setf (selected-actors view) nil)
      (handle-number view 3)
      (is equal (list elf) (selected-actors view))
      (is = (middle-x) (target-x)))))

(define-test home
  :parent gui
  (let* ((world (draw-world "...................."))
         (player (anna world))
         (view (make-view world)))
    (flet ((shown-column ()
             (floor (the-world::vx (raylib:camera2d-target (the-world::camera view))) 256)))
      (show-home view)
      (place-actor world player :farmer '(4 0))
      (show-home view)
      (is = 4 (shown-column) "Without buildings, it is the first actor")
      (place-building world player :farm (tile-at world 5 0))
      (is = 5 (first (coords (home-building view))) "Better than nothing")
      (finished-building world (bert world) :farm 6 0)
      (let ((oldest (finished-building world player :farm 7 0)))
        (finished-building world player :barracks 8 0)
        (is eq oldest (home-building view))
        (show-home view)
        (is = 7 (shown-column))
        (the-world::remove-dead world oldest)
        (is = 8 (first (coords (home-building view))))))))

(define-test messages
  :parent gui
  (let ((view (make-view (draw-world ".")))
        (+message-rows+ 3))
    (show-message view "Orc lost" :count-p t)
    (is equal '("Orc lost") (message-texts view))
    (show-message view "Too expensive")
    (show-message view "Orc lost" :count-p t)
    (show-message view "Too expensive")
    (is equal '("Orc lost (2)" "Too expensive") (message-texts view))
    (show-message view "a")
    (show-message view "b")
    (is equal '("Too expensive" "a" "b") (message-texts view) "Only the latest")))

(define-test news-as-messages
  :parent gui
  (let* ((world (draw-world "..........~....."))
         (anna (anna world))
         (orc (place-actor world anna :orc '(0 0)))
         (view (make-view world)))
    (place-actor world (bert world) :farmer '(12 0))
    (advance world 1)
    (show-news view)
    (is equal '() (message-texts view))
    (order world anna :move (list (id orc)) '(9 0))
    (advance world 30)
    (show-news view)
    (is equal '("Player \"Bert\" found (enemy)") (message-texts view))
    (the-world::remove-dead world orc)
    (show-news view)
    (show-news view)
    (is equal '("Player \"Bert\" found (enemy)" "Orc lost") (message-texts view)
        "Everything is shown once")))

(define-test stop-button
  :parent gui
  (without-needs
    (let* ((world (draw-world ".."))
           (player (anna world))
           (view (make-view world))
           (barracks (finished-building world player :barracks 0 0)))
      (set-stock player :grain 1000)
      (setf (selected-building view) barracks)
      (false (member '(:stop-training) (actions view) :test #'equal))
      (click-action view '(:train :orc))
      (true (member '(:stop-training) (actions view) :test #'equal))
      (click-action view '(:stop-training))
      (is equal '() (queue barracks))
      (false (member '(:stop-training) (actions view) :test #'equal)))))

(define-test way-points-by-clicking
  :parent gui
  (let* ((world (draw-world "......" "......"))
         (orc (place-actor world (anna world) :orc '(0 0)))
         (view (make-view world)))
    (setf (selected-actors view) (list orc))
    (send-on view (tile-at world 3 0))
    (send-on view (tile-at world 3 1))
    (send-on view (tile-at world 0 1))
    (is equal '(0 1) (first (last (way orc))))
    (is equal '((0 1)) (path-targets view))
    (true (member '(3 0) (way orc) :test #'equal))
    (send-to-tile view (tile-at world 1 0))
    (false (member '(3 0) (way orc) :test #'equal) "Without shift, it begins anew")))

(define-test tile-frames
  :parent gui
  (let ((+features+ (list* :tile-frames t +features+)))
    (is = (getf +tile-frame+ :opacity) (tile-frame-opacity 1))
    (true (< 0 (tile-frame-opacity (* 1.5 +tile-frame-zoom+)) (tile-frame-opacity 1)))
    (is = 0 (tile-frame-opacity (/ +tile-frame-zoom+ 2)) "Small tiles have none"))
  (let ((+features+ (list* :tile-frames nil +features+)))
    (is = 0 (tile-frame-opacity 1) "It can be switched off")))

(defun close-to-p (numbers others)
  "Return true, if NUMBERS and OTHERS are the same, except for tiny differences."
  (every (lambda (a b) (< (abs (- a b)) 0.05)) numbers others))

(define-test turned-map
  :parent gui
  (without-fog
    (let* ((world (draw-world "...." "...." "...."))
           (view (make-view world))
           (camera (the-world::camera view))
           (elf (place-actor world (anna world) :elf '(1 1)))
           (orc (place-actor world (anna world) :orc '(2 1))))
      (setf (raylib:camera2d-zoom camera) 1.0)
      (is = 0 (rotation view))
      (is equal '(3 4) (upright-place view 3 4))
      (center-map-at view 0 0)
      (setf (raylib:camera2d-offset camera) (3d-vectors:vec 0 0))
      (true (close-to-p '(256 512) (tile-corner view (tile-at world 1 1) 0 1)))
      ;; a quarter clockwise: what was at the right is below now
      (turn-map view 90 1000 1000)
      (is = 90 (rotation view))
      (true (close-to-p '(-20 10) (upright-place view 10 20)))
      (true (close-to-p '(10 20) (apply #'map-place view (upright-place view 10 20))))
      (flet ((shown (actor)
               (multiple-value-call #'screen-place view (actor-place view actor))))
        (destructuring-bind ((x1 y1) (x2 y2)) (list (shown elf) (shown orc))
          (true (< (abs (- x1 x2)) 0.05))
          (true (< (abs (- (- y2 y1) 256)) 0.05))
          ;; corners are the ones of the upright picture
          (true (close-to-p (list (- x1 128) (+ y1 128))
                            (tile-corner view (tile-at world 1 1) 0 1))))
        ;; what moves an actor on its tile or lets it jump, is seen from the window
        (let ((before (shown elf)))
          (setf (gethash elf (the-world::poses view)) '(30 -10 1.0))
          (true (close-to-p (mapcar #'+ before '(30 -10)) (shown elf)))
          (remhash elf (the-world::poses view)))
        ;; the rubber band is parallel to the window, at any angle
        (turn-map view 45 1000 1000)
        (destructuring-bind (x y) (shown elf)
          (flet ((corner (dx dy)
                   (let ((place (raylib:get-screen-to-world-2d
                                 (3d-vectors:vec (+ x dx) (+ y dy)) camera)))
                     (list (the-world::vx place) (the-world::vy place)))))
            (apply #'select-area view (append (corner -20 -20) (corner 150 150) '(nil)))
            (is equal (list elf) (selected-actors view))
            (apply #'select-area view (append (corner -20 -20) (corner 200 200) '(nil)))
            (is = 2 (length (selected-actors view)))
            ;; the list is beside the one, that is at the right in the window
            (true (close-to-p (mapcar #'+ (shown orc) '(80 -80))
                              (apply #'screen-place view (first (popup-sides view)))))))))))

(define-test turning-keeps-the-center
  :parent gui
  (let* ((view (make-view (draw-world "....")))
         (camera (the-world::camera view)))
    (setf (raylib:camera2d-target camera) (3d-vectors:vec 300 200)
          (raylib:camera2d-offset camera) (3d-vectors:vec 100 50))
    (flet ((center ()
             (let ((place (raylib:get-screen-to-world-2d (3d-vectors:vec 500 400) camera)))
               (list (the-world::vx place) (the-world::vy place)))))
      (let ((before (center)))
        (dolist (angle '(30 77 200 359))
          (turn-map view angle 1000 800)
          (true (close-to-p before (center)) "~A degrees" angle))))
    (is = 0 (rotation view) "359 is nearly north")
    (is = 0 (snapped-rotation -3))
    (is = 90 (snapped-rotation 87))
    (is = 350 (snapped-rotation -10))
    (is = 80 (snapped-rotation 440))))

(define-test visible-tiles-of-a-turned-map
  :parent gui
  (let* ((world (apply #'draw-world (loop repeat 30 collect (make-string 30 :initial-element #\.))))
         (view (make-view world))
         (camera (the-world::camera view)))
    (setf (raylib:camera2d-zoom camera) 1.0
          (raylib:camera2d-target camera) (3d-vectors:vec 3840 3840)
          (raylib:camera2d-offset camera) (3d-vectors:vec 500 500))
    (dolist (angle '(0 30 45 90 200))
      (turn-map view angle 1000 1000)
      (let ((tiles (tiles-currently-visible view 0 1000 1000)))
        ;; every point of the window is on one of them
        (loop for x from 0 to 1000 by 50
              do
                 (loop for y from 0 to 1000 by 50
                       for place = (raylib:get-screen-to-world-2d (3d-vectors:vec x y) camera)
                       unless (find (list (floor (the-world::vx place) 256)
                                          (floor (the-world::vy place) 256))
                                    tiles :key #'coords :test #'equal)
                         do
                            (true nil "~A ~A is missing at ~A degrees" x y angle)))
        (true (<= 16 (length tiles) 45) "~D tiles at ~A degrees" (length tiles) angle)))))

(define-test compass
  :parent gui
  (is equal '(924 700) (compass-center 1024 800))
  (flet ((direction (x y)
           (round (compass-direction (3d-vectors:vec x y) '(100 100)))))
    (is = 0 (direction 150 100))
    (is = 90 (direction 100 150))
    (is = -90 (direction 100 20))
    (is = 45 (direction 120 120)))
  (let ((world (draw-world ".")))
    (isnt equal (compass-ground (anna world)) (compass-ground (bert world)))
    (dolist (part (compass-ground (anna world)))
      (true (<= 130 part 255) "It is pale enough for the black needle")))
  ;; the angle is saved
  (let* ((world (draw-world "."))
         (view (make-view world))
         (other (make-view world)))
    (setf (raylib:camera2d-rotation (the-world::camera view)) 120.0)
    (is = 120 (getf (view-state view) :rotation))
    (restore-view other (view-state view))
    (is = 120 (rotation other))
    ;; an older game doesn't know it
    (restore-view other '(:zoom 1.0))
    (is = 120 (rotation other))))

(define-test compass-double-click
  :parent gui
  (false (double-click-p nil 10))
  (true (double-click-p 10 10.2))
  (false (double-click-p 10 11))
  (let* ((view (make-view (draw-world ".")))
         (mouse (3d-vectors:vec 950 900)))
    (turn-map view 120 1000 1000)
    (click-compass view 10 mouse 1000 1000)
    (is = 120 (rotation view) "A single click doesn't turn it")
    (true (turning view))
    (click-compass view 12 mouse 1000 1000)
    (is = 120 (rotation view) "That was too late")
    (click-compass view 12.2 mouse 1000 1000)
    (is = 0 (rotation view))
    (false (turning view))
    (false (compass-click view) "A third click isn't one more double click")))

(define-test edge-of-window
  :parent gui
  (flet ((direction (x y)
           (edge-direction (3d-vectors:vec x y) 1000 800)))
    (is equal '(0 0) (direction 500 400))
    (is equal '(-1 0) (direction 0 400))
    (is equal '(1 0) (direction 999 400))
    (is equal '(0 -1) (direction 500 2))
    (is equal '(1 1) (direction 998 799))
    (is equal '(0 0) (direction 30 770)))
  (let* ((view (make-view (draw-world "....." "....." ".....")))
         (camera (the-world::camera view)))
    (flet ((center ()
             (let ((place (raylib:get-screen-to-world-2d (3d-vectors:vec 500 400) camera)))
               (list (round (the-world::vx place)) (round (the-world::vy place)))))
           (start (x y angle)
             (setf (raylib:camera2d-zoom camera) 0.5
                   (raylib:camera2d-rotation camera) angle
                   (raylib:camera2d-offset camera) (3d-vectors:vec 500 400)
                   (raylib:camera2d-target camera) (3d-vectors:vec x y)))
           (scroll (direction seconds)
             (scroll-map view direction seconds 1000 800)))
      (let ((+edge-speed+ 100))
        (start 600 400 0.0)
        (scroll '(1 0) 1)
        (is equal '(800 400) (center) "100 pixels of the window")
        (scroll '(-1 -1) 1/2)
        (is equal '(700 300) (center))
        (scroll '(1 1) 100)
        (is equal '(1280 768) (center) "It stops at the edge of the map")
        (start -500 400 0.0)
        (scroll '(-1 0) 1)
        (is equal '(-500 400) (center) "Not further away")
        (scroll '(1 0) 1)
        (is equal '(-300 400) (center) "But back")
        ;; east is at the bottom: the right edge shows, what is in the north
        (start 600 400 90.0)
        (scroll '(1 0) 1)
        (is equal '(600 200) (center)))
      (let ((+edge-speed+ 0))
        (start 600 400 0.0)
        (scroll '(1 0) 1)
        (is equal '(600 400) (center))))))

(define-test build-order
  :parent gui
  (false (set-exclusive-or +build-order+ (buildable-kinds)) "Each building has its place")
  (loop for (kind . before) on (reverse +build-order+)
        do
           (dolist (need (kind-property +overlays+ kind :needs))
             (when (assoc need +overlays+)
               (true (member need before) "~A is after ~A" kind need))))
  (let* ((world (draw-world "."))
         (view (make-view world)))
    (setf (selected-actors view) (list (place-actor world (anna world) :farmer '(0 0))))
    (is equal +build-order+ (mapcar #'second (build-actions view)))
    (let ((+build-order+ '(:mine :farm)))
      (is equal '(:mine :farm) (subseq (mapcar #'second (build-actions view)) 0 2))
      (is = (length (buildable-kinds)) (length (build-actions view)) "The others follow"))))

(define-test still-water
  :parent gui
  (let* ((world (draw-world "~~~~~~~~~~~~~~~~~~~~~~~~." "........................."))
         (view (make-view world))
         (tiles (loop for x from 0 to 24 collect (tile-at world x 0)))
         (+features+ (list* :fog-of-war t +features+)))
    (place-actor world (anna world) :farmer '(0 1))
    (advance world 0.1)
    (destructuring-bind (moving still) (moving-and-still-water view tiles)
      (true (member (tile-at world 0 0) moving))
      (true (member (tile-at world 23 0) still) "Nobody is there")
      (is = 24 (+ (length moving) (length still)) "The meadow isn't water"))
    (let ((+features+ (list* :fog-of-war nil +features+)))
      (is equal '(24 0) (mapcar #'length (moving-and-still-water view tiles))))))

(define-test upright-keeps-variables
  :parent gui
  ;; the coordinates of the caller stay the same inside
  (let* ((world (draw-world "..."))
         (view (make-view world))
         (x 1)
         (y 2))
    (is equal '(1 2) (upright-at-tile (view (tile-at world 2 0)) (list x y)))
    (is equal '(1 2) (upright (view 100 200) (list x y)))))
