(in-package :the-world-tests)

(define-test world)

(define-test clamp
  :parent world
  (is = 5 (clamp 5 0 10))
  (is = 0 (clamp -5 0 10))
  (is = 10 (clamp 15 0 10)))

(define-test steps
  :parent world
  (let* ((world (draw-world "..~"
                            ".~."
                            "..."))
         (farmer (place-actor world (anna world) :farmer '(1 0)))
         (steps (reachable-coords world farmer)))
    (is = 0 (gethash '(1 0) steps))
    (is = 1 (gethash '(0 0) steps))
    (is = 6 (gethash '(2 1) steps))
    (is eq nil (gethash '(2 0) steps))
    (is = 7 (hash-table-count steps))))

(define-test same-map
  :parent world
  (flet ((kinds (seed)
           (let ((field (the-world::generate-map '(60 60) :seed seed)))
             (loop for i below (array-total-size field)
                   collect (kind (row-major-aref field i))))))
    (is equal (kinds 7) (kinds 7))
    (isnt equal (kinds 7) (kinds 8))))

(define-test start
  :parent world
  (with-seed (2)
    (let* ((world (make-world '("Anna" "Bert" "Cleo") 2))
           (actors (loop for actor being the hash-values of (actors world)
                         collect actor)))
      (is equal '(:farmer :swordsman :farmer :swordsman :farmer :swordsman)
          (mapcar #'kind actors))
      (is = 3 (length (remove-duplicates (mapcar #'owner actors))))
      (is = 6 (length (remove-duplicates (mapcar #'id actors))))
      (loop for (farmer swordsman) on actors by #'cddr
            do
               (true (<= (distance (coords farmer) (coords swordsman)) 1)
                     "They start side by side")
               (true (the-world::good-start-p
                      world (coords farmer)
                      (the-world::warrior-land world (coords farmer)))
                     "All resources are near"))
      (is = 3 (length (remove-duplicates (mapcar #'color (players world))
                                         :test #'equal)))
      (dolist (actor actors)
        (true (accessible-p world actor (coords actor)))
        (true (>= (hash-table-count (reachable-coords world actor)) 300)
              "There is space to start")
        (true (gethash (coords (first actors))
                       (the-world::warrior-land world (coords actor)))
              "Their warriors can meet")))))
