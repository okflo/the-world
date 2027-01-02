(in-package :the-world-tests)

;;; The styles of computer players, see styles.lisp, and how the better ones fight, settle and sail,
;;; see tactics.lisp.

(define-test styles)

(defun styled-world (style &rest rows)
  "Return a world with a map like ROWS (or a large meadow), and the computer in it, that plays for Bert in
STYLE. It has a farmer at 2, 2."
  (let ((world (apply #'draw-world
                      (or rows (loop repeat 40
                                     collect (make-string 40 :initial-element #\.))))))
    (setf (the-world::style (bert world)) style)
    (place-actor world (bert world) :farmer '(2 2))
    (values world (add-computer world (bert world)))))

(defun place-army (world player kind number coords)
  "Place NUMBER actors of KIND at COORDS. Return them."
  (loop repeat number
        collect (place-actor world player kind coords)))

(define-test complete-styles
  :parent styles
  (loop for (style . properties) in the-world::+styles+
        do
           (true (and (stringp (getf properties :name)) (stringp (getf properties :text)))
                 "~S can be chosen" style)
           (is eq nil (set-difference
                       (loop for (key) on properties by #'cddr collect key)
                       '(:name :text :plan :farms :farmers :builders :army :guards :reserve :scouts
                         :dragons :limits :tactics :stealthy :colonies :warships :far-trade)))
           (true (loop for (kind) in (getf properties :plan)
                       always (assoc kind +overlays+))
                 "All buildings of ~S exist" style)))

(define-test style-values
  :parent styles
  (let ((world (styled-world :raider)))
    (is = 4 (the-world::style-value (bert world) :army))
    (is = +computer-army+ (the-world::style-value (anna world) :army) "Without a style")
    (is eq +computer-plan+ (the-world::style-value (anna world) :plan))
    (is = 1 (the-world::style-value (anna world) :builders 1))
    (is string= "Raider" (the-world::style-name :raider))
    (is string= "Beginner" (the-world::style-name nil))))

(define-test chosen-styles
  :parent styles
  (let ((three (default-participants 2)))
    (let ((changed (choose three '(:style 2 :brutal))))
      (is equal '(nil nil :brutal) (mapcar (lambda (one) (getf one :style)) changed))
      (true (chosen-p changed '(:style 2 :brutal)))
      (true (chosen-p changed '(:style 1 :beginner)))
      (is equal '(nil nil :brutal)
          (mapcar #'the-world::style (players (start-game changed 3)))))
    (is eq three (choose three '(:style 0 :brutal)) "Humans play as they like")
    (is eq three (choose three '(:style 1 :nonsense)))
    (is = 1 (the-world::open-list three nil '(:styles 1) t))
    (is = 1 (the-world::open-list three 1 nil nil))
    (is eq nil (the-world::open-list three 1 '(:style 1 :brutal) t))
    (is eq nil (the-world::open-list (default-participants 1) 2 nil nil) "It has left")
    (loop for (width height) in '((1024 1024) (1600 1200) (1024 700))
          do
             (loop for (nil x y w h) in (the-world::style-buttons (default-participants 5) 5
                                                                  width height)
                   do
                      (true (and (<= 0 x) (<= (+ x w) width) (<= 0 y) (<= (+ y h) height))
                            "The list is inside the window")))))

(define-test strength
  :parent styles
  (let* ((world (styled-world :brutal))
         (farmer (place-actor world (bert world) :farmer '(1 1)))
         (orc (place-actor world (bert world) :orc '(2 2)))
         (dragon (place-actor world (bert world) :dragon '(2 2))))
    (true (< (the-world::power farmer) (the-world::power orc) (the-world::power dragon)))
    (let ((before (the-world::power orc)))
      (setf (life orc) (/ (life orc) 2))
      (true (< (the-world::power orc) before) "Who is hurt is weaker"))
    (is = 0 (the-world::power (finished-building world (bert world) :farm 5 5)))
    (true (plusp (the-world::power (finished-building world (bert world) :defence-tower 6 6))))))

(define-test weakest-target
  :parent styles
  (without-fog
    (multiple-value-bind (world computer) (styled-world :brutal)
      (think world computer)
      (let ((guarded (finished-building world (anna world) :farm 20 10))
            (weak (finished-building world (anna world) :farm 10 20)))
        (place-army world (anna world) :orc 8 '(21 10))
        (is eq weak (the-world::choose-target
                     computer (append (buildings world) (all-actors world)))
            "As far as the other one, but nobody defends it")
        (true guarded)))))

(define-test several-sides
  :parent styles
  (without-fog
    (multiple-value-bind (world computer) (styled-world :brutal)
      (let ((army (place-army world (bert world) :orc 20 '(2 2)))
            (farm (finished-building world (anna world) :farm 25 25)))
        (think world computer)
        (is equal '(5 5 5 5) (mapcar #'length (the-world::squads army)))
        (flet ((last-places (orders)
                 (remove-duplicates
                  (loop for id in (mapcar #'id army)
                        collect (third (find-if (lambda (order) (member id (second order)))
                                                orders :from-end t)))
                  :test #'equal)))
          (let ((places (last-places (the-world::march-orders world computer army (coords farm)
                                                             (list farm)))))
            (is = 4 (length places) "Each squad has another place")
            (true (> (loop for a in places
                           maximize (loop for b in places maximize (distance a b)))
                     8)
                  "They come from different sides")))
        ;; who goes around doesn't come too close to the target
        (loop for side in (the-world::sides (coords farm) 10)
              for places = (the-world::way-to-side '(2 2) side (coords farm)
                                                   (the-world::sides (coords farm) 10))
              do
                 (true (loop for (a b) on (cons '(2 2) places)
                             while b
                             never (the-world::near-line-p (coords farm) a b 5))))))))

(define-test whole-assault
  :parent styles
  (without-fog
    (multiple-value-bind (world computer) (styled-world :brutal)
      (place-army world (bert world) :orc 40 '(2 2))
      (set-stock (bert world) :grain 9000)
      (finished-building world (anna world) :farm 20 20)
      (let ((stages (loop repeat 4000
                          until (null (player-buildings world (anna world)))
                          do
                             (step-world world)
                          collect (getf (first (the-world::assaults computer)) :stage) into stages
                          finally
                             (return (remove-duplicates (remove nil stages))))))
        (is equal '() (player-buildings world (anna world)) "The farm is destroyed")
        (is equal '(:march :strike) stages "First they gather")))))

(define-test retreat-from-the-stronger
  :parent styles
  (without-fog
    (multiple-value-bind (world computer) (styled-world :brutal)
      (let ((squad (place-army world (bert world) :swordsman 3 '(20 20))))
        (place-army world (anna world) :orc 12 '(21 21))
        (setf (the-world::assaults computer)
              (list (list :stage :strike :ids (mapcar #'id squad) :target '(22 22) :since 0)))
        (let ((orders (the-world::lead-army world computer (player-actors world (bert world)))))
          (is equal '(:move) (mapcar #'first orders))
          (true (< (distance (third (first orders)) (home computer)) 4))
          (is eq :retreat (getf (first (the-world::assaults computer)) :stage))
          (is = the-world::+assault-caution+ (the-world::caution computer)
              "The next army will be larger"))))))

(define-test defend-the-home
  :parent styles
  (without-fog
    (multiple-value-bind (world computer) (styled-world :fortress)
      (let ((orcs (place-army world (bert world) :orc 4 '(2 2)))
            (enemy (place-actor world (anna world) :swordsman '(7 2))))
        (think world computer)
        (let ((order (find :attack (the-world::lead-army world computer
                                                         (player-actors world (bert world)))
                           :key #'first)))
          (is = (id enemy) (third order))
          (true (subsetp (second order) (mapcar #'id orcs)))
          (true (< 1 (length (second order)) 4) "As many as needed, the others stay free"))))))

(define-test computers-take-turns
  :parent styles
  (let* ((world (start-game (default-participants 5) 1))
         (seconds (mapcar #'seconds-left (computers world))))
    (is = 5 (length (remove-duplicates seconds)) "They don't think in the same step")
    (true (every (lambda (left) (<= 0 left 1)) seconds))))

(define-test neutral-computers-stay-at-home
  :parent styles
  (without-fog
    (multiple-value-bind (world computer) (styled-world :brutal)
      (setf (faction (bert world)) :neutral)
      (place-army world (bert world) :orc 40 '(2 2))
      (finished-building world (anna world) :farm 20 20)
      (advance world 5)
      (is equal '() (the-world::assaults computer) "Nobody is its enemy")
      (the-world::provoke (bert world) (anna world))
      (advance world 5)
      (isnt equal '() (the-world::assaults computer) "Now it defends itself"))))

(define-test hidden-scouts
  :parent styles
  (without-fog
    (multiple-value-bind (world computer) (styled-world :stealth)
      (let ((scout (place-actor world (bert world) :swordsman '(30 30))))
        (think world computer)
        (is eq nil (the-world::hide-scouts world computer (list scout)))
        (place-actor world (anna world) :farmer '(33 30))
        (is equal (list (list :move (list (id scout)) '(2 2)))
            (the-world::hide-scouts world computer (list scout)) "It isn't seen")))))

(define-test founded-colonies
  :parent styles
  (without-fog
    (without-needs
      (multiple-value-bind (world computer)
          (apply #'styled-world :settler
                 (loop for y from 0 below 40
                       collect (if (< 28 y 32)
                                   (substitute #\. #\Space (format nil "~28A~12A" "" "wwwww"))
                                   (make-string 40 :initial-element #\.))))
        (let ((player (bert world)))
          (finished-building world player :barracks 2 2)
          (set-stock player :wood 9000 :stone 9000 :grain 9000 :gold 9000)
          (think world computer)
          (the-world::lead-colonies world computer (player-actors world player))
          (let ((colony (first (the-world::colonies computer))))
            (true colony "There is a place with wood")
            (true (> (distance colony '(2 2)) the-world::+colony-distance+))
            (destructuring-bind (name ids kind place)
                (first (the-world::lead-colonies world computer (player-actors world player)))
              (is eq :build name)
              (is = 1 (length ids))
              (true (member kind the-world::+colony-plan+))
              (true (<= (distance place colony) (* 1.5 the-world::+colony-size+))))
            (is equal the-world::+colony-plan+ (the-world::colony-gaps world computer colony))
            (finished-building world player :farm (first colony) (second colony))
            (is = (1- (length the-world::+colony-plan+))
                (length (the-world::colony-gaps world computer colony)))))))))

(define-test honest-seekers
  :parent styles
  (multiple-value-bind (world computer) (styled-world :brutal)
    (place-army world (bert world) :orc 30 '(2 2))
    (finished-building world (anna world) :farm 35 35)
    (advance world 2)
    (is equal '() (the-world::assaults computer) "It doesn't know, where the enemy is")
    (true (the-world::seeking-p computer))
    (true (> (length (scouts computer (player-actors world (bert world))))
             the-world::+computer-scouts+)
          "So many look for it")
    (true (loop for actor in (player-actors world (bert world))
                always (or (null (way actor))
                           (known-p (bert world) (first (last (way actor))))))
          "They only walk to places, they know")))

(define-test saved-plans
  :parent styles
  (without-fog
    (multiple-value-bind (world computer) (styled-world :brutal)
      (place-army world (bert world) :orc 40 '(2 2))
      (set-stock (bert world) :grain 9000)
      (finished-building world (anna world) :farm 30 30)
      (advance world 10)
      (setf (the-world::caution computer) 3
            (the-world::colonies computer) (list '(20 20)))
      (true (the-world::assaults computer))
      (let* ((loaded (saved-and-loaded world (anna world)))
             (again (first (computers loaded))))
        (is eq :brutal (the-world::style (the-world::player again)))
        (is equal (the-world::assaults computer) (the-world::assaults again))
        (is = 3 (the-world::caution again))
        (is equal '((20 20)) (the-world::colonies again))
        (advance world 30)
        (advance loaded 30)
        (is = (world-checksum world) (world-checksum loaded) "Both go on in the same way")))))
