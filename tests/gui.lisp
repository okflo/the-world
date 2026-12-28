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

(define-test activities
  :parent gui
  (let* ((world (draw-world "w."))
         (player (anna world))
         (farmer (place-actor world player :farmer '(0 0))))
    (is string= "Farmer (idle)" (actor-text farmer))
    (order world player :harvest (list (id farmer)) '(0 0))
    (advance world 1)
    (is string= "Farmer (harvesting)" (actor-text farmer))
    (order world player :build (list (id farmer)) :sawmill '(0 0))
    (advance world 9)
    (is string= "Farmer (building 6 s)" (actor-text farmer))
    (is string= "Sawmill 60%" (building-text world (overlay (tile-at world 0 0))))
    (order world player :move (list (id farmer)) '(1 0))
    (advance world 0.1)
    (is string= "Farmer (moving)" (actor-text farmer))
    (is string= "Sawmill 60% paused"
        (building-text world (overlay (tile-at world 0 0))))))

;;; Selecting

(defun make-view (world)
  "Return the view of Anna, it doesn't need a window as long as nothing is drawn."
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
    (is equal '() (selected-actors view))
    (is eq (tile-at world 2 0) (selected-tile view))
    (click-tile view nil nil)
    (false (selected-tile view) "Outside of the map")))

(define-test click-several-actors
  :parent gui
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
    (false (popup-tile view))))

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
    (is equal (list farmer) (selected-actors view)
        "The sawmill can't be given orders, so there is no choice")
    (false (selected-building view))
    (click-tile view (tile-at world 0 0) t)
    (is equal (list farmer) (selected-actors view)
        "A building can't be added to actors")
    (click-tile view (tile-at world 2 0) nil)
    (false (selected-building view) "It is unfinished")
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
