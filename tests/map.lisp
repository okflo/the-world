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
    (change-tile (tile-at world 1 0) :light-wood)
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

(define-test saving
  :parent map
  (let* ((world (draw-world ".h"
                            "w~"))
         (player (anna world)))
    (setf (resource (tile-at world 0 0) :grain) 123
          (height (tile-at world 1 0)) 0.75)
    (finished-building world player :sawmill 0 1)
    (place-building world player :barracks (tile-at world 1 0))
    (uiop:with-temporary-file (:pathname file)
      (save-map (field (playfield world)) file)
      (let ((loaded (load-map file '(2 2))))
        (is eq :water (kind (aref loaded 1 1)))
        (is = 123 (resource (aref loaded 0 0) :grain))
        (is = 0.75 (height (aref loaded 1 0)))
        (is eq :sawmill (kind (overlay (aref loaded 0 1))))
        (true (finished-p (overlay (aref loaded 0 1))))
        (false (overlay (aref loaded 1 0)) "Unfinished ones aren't saved")))))

(define-test old-map
  :parent map
  (uiop:with-temporary-file (:stream stream :pathname file :direction :output)
    ;; without height and resources
    (print '((:meadow 0 0 nil) (:light-wood 1 0 :sawmill)) stream)
    (finish-output stream)
    (let ((loaded (load-map file '(2 1))))
      (true (plusp (resource (aref loaded 0 0) :grain)))
      (false (height (aref loaded 0 0)))
      (is eq :sawmill (kind (overlay (aref loaded 1 0)))))))

(define-test old-kinds
  :parent map
  (uiop:with-temporary-file (:pathname file)
    (with-open-file (out file :direction :output :if-exists :supersede)
      (print '((:stoney-plain 0 0 nil) (:meadow 1 0 nil)) out))
    (let ((field (load-map file '(2 1))))
      (is eq :stony-plain (kind (aref field 0 0)) "The old name is understood")
      (true (plusp (resource (aref field 0 0) :stone)))
      (is eq :meadow (kind (aref field 1 0))))))
