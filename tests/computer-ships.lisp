(in-package :the-world-tests)

(define-test geography)

(define-test lands-and-seas
  :parent geography
  (let ((world (draw-world "..~~.m."
                           "..~~.m."
                           "~~~~.m."
                           "....m.~")))
    (is = (land-at world '(0 0)) (land-at world '(1 1)))
    (isnt eql (land-at world '(0 0)) (land-at world '(4 0)))
    (isnt eql (land-at world '(4 0)) (land-at world '(6 0)) "There are mountains between")
    (is eq nil (land-at world '(2 0)))
    (is eq nil (land-at world '(5 0)))
    (is eq nil (land-at world '(-1 0)))
    (is = 4 (land-size world (land-at world '(0 0))))
    (is = 8 (sea-size world (sea-at world '(2 0))))
    (is = 1 (sea-size world (sea-at world '(6 3))))
    (is = (sea-at world '(2 0)) (sea-at world '(1 1)) "It is beside")
    (is eq nil (sea-at world '(6 0)))))

(define-test coasts-of-one-land
  :parent geography
  (let* ((world (draw-world ".~.~~~."))
         (coasts (coasts (world-geography world))))
    (is equal '((3 0) (5 0)) (mapcar #'first coasts)
        "In a strait, nobody knows, on which side somebody goes ashore")
    (is = (land-at world '(2 0)) (third (first coasts)))
    (is = (land-at world '(6 0)) (third (second coasts)))))

(define-test different-islands
  :parent geography
  (let* ((participants (switch-islands (default-participants 2)))
         (world (start-game participants 3))
         (starts (loop for player in (players world)
                       collect (coords (first (player-actors world player)))))
         (lands (loop for start in starts collect (land-at world start))))
    (is = 3 (length (remove-duplicates (remove nil lands))))
    (dolist (land lands)
      (true (>= (land-size world land) +island-size+))
      (true (find land (coasts (world-geography world)) :key #'third)
            "Ships can get there"))))

(define-test switching-islands
  :parent geography
  (let ((two (default-participants 1)))
    (false (islands-p two))
    (true (islands-p (switch-islands two)))
    (false (islands-p (switch-islands (switch-islands two))))
    (true (islands-p (change-number (switch-islands two) 3)))
    (true (islands-p (change-name (switch-islands two) "Ada")))
    (true (islands-p (choose two '(:islands))))))

(define-test computer-ships)

(defmacro with-small-seas (&body body)
  "Evaluate BODY, while small seas and islands are worth it for computer players."
  `(let ((+computer-sea+ 5)
         (+computer-island+ 5)
         (+computer-crew+ 2))
     ,@body))

(defun draw-two-islands (&optional (distance 8))
  "Return a world with an island in the west and one in the east, DISTANCE tiles away,
and the computer, who is at home in the west with a farmer, the guards and a crew."
  (let* ((row (format nil ".....~A....."
                      (make-string distance :initial-element #\~)))
         (world (draw-world row row row))
         (bert (bert world)))
    (place-actor world bert :farmer '(0 1))
    (loop repeat (+ +computer-guards+ +computer-crew+)
          do
             (place-actor world bert :orc '(2 1)))
    (set-stock bert :wood 2000 :stone 2000 :grain 2000 :gold 2000)
    (values world (add-computer world bert))))

(defun orders-for (world computer kind)
  "Return the orders of COMPUTER, that are about KIND."
  (remove kind (think world computer)
          :key (lambda (order)
                 (case (first order)
                   (:build (third order))
                   (:train (third order))
                   (t (first order))))
          :test-not #'eq))

(define-test harbour-and-ship
  :parent computer-ships
  (without-needs
    (with-small-seas
      (without-fog
        (multiple-value-bind (world computer) (draw-two-islands)
          (let* ((bert (bert world))
                 (actors (player-actors world bert))
                 (farmers (remove :farmer actors :key #'kind :test-not #'eq)))
            (destructuring-bind (name ids kind (x y))
                (think-of-harbour world computer actors farmers farmers)
              (declare (ignore y))
              (is eq :build name)
              (is equal (mapcar #'id farmers) ids)
              (is eq :harbour kind)
              (is = 4 x "At the coast"))
            (finished-building world bert :harbour 4 1)
            (is equal '((:train (4 1) :ship)) (orders-for world computer :ship))
            (place-actor world bert :ship '(5 1))
            (is equal '() (orders-for world computer :ship) "One is enough")
            (is = (+ +computer-guards+ +computer-crew+)
                (length (warriors (player-actors world bert)))
                "The ship is no warrior")))))))

(define-test no-ship-needed
  :parent computer-ships
  (with-small-seas
    (without-fog
      (multiple-value-bind (world computer) (draw-two-islands)
        (flet ((needed-p ()
                 (sea-needed-p world computer (player-actors world (bert world)))))
          (true (needed-p))
          (place-actor world (anna world) :farmer '(4 0))
          (false (needed-p) "There is an enemy on the own land"))))
    (let ((+computer-sea+ 1000))
      (multiple-value-bind (world computer) (draw-two-islands)
        (is eq nil (find-harbour-site world computer) "The sea is only a lake")))))

(define-test invasion
  :parent computer-ships
  (with-small-seas
    (without-fog
      (multiple-value-bind (world computer) (draw-two-islands)
        (let* ((bert (bert world))
               (ship (place-actor world bert :ship '(8 1))))
          (place-actor world (anna world) :farmer '(16 1))
          (is equal (list (list :anchor (list (id ship)) '(5 1)))
              (orders-for world computer :anchor)
              "It gets the crew first")
          (advance world 200)
          (true (defeated-p world (anna world)))
          (true (<= +computer-guards+
                    (count (land-at world (home computer))
                           (warriors (player-actors world bert))
                           :key (lambda (warrior)
                                  (land-at world (coords warrior)))))
              "The guards have stayed at home"))))))

(define-test exploring-by-ship
  :parent computer-ships
  (with-small-seas
    (multiple-value-bind (world computer) (draw-two-islands 25)
      (let* ((bert (bert world))
             (ship (place-actor world bert :ship '(5 1))))
        (place-actor world (anna world) :farmer '(34 1))
        ;; actors are forgotten, when nobody sees them any more, buildings aren't
        (setf (life (finished-building world (anna world) :farm 33 1)) 100)
        (advance world 1)
        (false (known-p bert '(34 1)))
        (false (find-destination world computer ship) "Nothing is known yet")
        (advance world 300)
        (true (known-p bert '(34 1)))
        (true (defeated-p world (anna world)) "Found and attacked")))))

(define-test thinking-damages-nothing
  :parent computer-ships
  (without-fog
    (let* ((world (draw-world "............"))
           (bert (bert world))
           (farmer (place-actor world bert :farmer '(0 0)))
           (computer (add-computer world bert))
           ;; the newest first, so that sorting has something to do
           (actors (reverse (loop repeat 6
                                  collect (place-actor world bert :orc '(1 0)))))
           (farmers (list farmer (place-actor world bert :farmer '(5 0))
                          (place-actor world bert :farmer '(3 0))))
           (before (copy-list actors))
           (farmers-before (copy-list farmers)))
      (scouts computer actors)
      (is equal before actors)
      (closest-farmer farmers '(6 0))
      (is equal farmers-before farmers)
      ;; the buildings of the world as well
      (finished-building world (anna world) :farm 3 0)
      (finished-building world (anna world) :farm 9 0)
      (finished-building world (anna world) :farm 6 0)
      (let ((buildings (copy-list (buildings world))))
        (find-destination world computer
                          (place-actor world bert :paper-ship '(0 0)))
        (is equal buildings (buildings world))))))

(define-test dragons-stay-off-ships
  :parent computer-ships
  (with-small-seas
    (without-fog
      (multiple-value-bind (world computer) (draw-two-islands)
        (let* ((bert (bert world))
               (dragon (place-actor world bert :dragon '(2 1)))
               (crew (find-crew world computer (player-actors world bert))))
          (true crew)
          (false (member dragon crew) "It is too heavy"))))))
