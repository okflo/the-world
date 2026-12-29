(in-package :the-world-tests)

(define-test map)

(define-test tables
  :parent map
  ;; typing errors in the tables would only show up while playing
  (loop for (kind . properties) in +overlays+
        do
           (when (getf properties :cost)
             (true (plusp (getf properties :seconds)) "~S needs time" kind)
             (true (getf properties :ground) "~S needs a ground" kind))
           (dolist (ground (getf properties :ground))
             (true (assoc ground +tiles+) "~S: ~S is a tile" kind ground))
           (dolist (actor (getf properties :trains))
             (true (kind-property +actors+ actor :cost)
                   "~S: ~S has a cost" kind actor)
             (true (kind-property +actors+ actor :training-seconds)
                   "~S: ~S needs time" kind actor))
           (loop for plist in (list (getf properties :cost)
                                    (getf properties :harvests)
                                    (getf properties :grows))
                 do
                    (loop for (resource) on plist by #'cddr
                          do
                             (true (member resource +resources+)
                                   "~S: ~S is a resource" kind resource))))
  (loop for (kind . properties) in +actors+
        do
           (true (plusp (getf properties :seconds-per-tile)) "~S has a speed" kind)
           (dolist (task (getf properties :tasks))
             (true (assoc task +tasks+) "~S: ~S is a task" kind task))
           (dolist (attack (getf properties :attacks))
             (true (assoc attack +attacks+) "~S: ~S is an attack" kind attack))))

(define-test tiles
  :parent map
  (let ((world (draw-world ".~"
                           "sh")))
    (is eq :water (kind (tile-at world 1 0)))
    (is eq :swamp (kind (tile-at world 0 1)))
    (is equal '(1 1) (coords (tile-at world 1 1)))
    (false (tile-at world -1 0))
    (false (tile-at world 0 2))
    (change-tile (tile-at world 1 0) :light-wood (chance world))
    (is eq :light-wood (kind (tile-at world 1 0)))
    (true (plusp (resource (tile-at world 1 0) :wood)) "It gets new resources")))

(define-test feet
  :parent map
  (flet ((feet (height)
           (height-in-feet (make-tile :meadow '(0 0) height))))
    (is eql nil (feet nil))
    (is = 0 (feet map-generation:*sea-level*))
    (is = 10000 (feet 1))
    (is = -10000 (feet 0))))
