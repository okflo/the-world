(in-package :the-world)

;;; What the players have explored: every tile, that was in sight of one of their
;;; actors or buildings. It is always recorded, but only the GUI makes use of it, if
;;; the feature :FOG-OF-WAR is on.

(defparameter +sight-distance+ 5
  "How far actors and buildings see in tiles, if they have no :SIGHT.")

(defgeneric sight (object)
  (:documentation "Return, how far OBJECT sees in tiles.")
  (:method ((actor actor))
    (kind-property +actors+ (kind actor) :sight +sight-distance+))
  (:method ((building building))
    (kind-property +overlays+ (kind building) :sight +sight-distance+)))

(defun explored-p (player coords)
  "Return true, if PLAYER has ever seen the tile at COORDS."
  (let ((explored (explored player)))
    (and explored
         (array-in-bounds-p explored (first coords) (second coords))
         (plusp (aref explored (first coords) (second coords))))))

(defun explore (world player coords distance)
  "Let PLAYER see everything around COORDS up to DISTANCE."
  (destructuring-bind (width height) (size (playfield world))
    (unless (explored player)
      (setf (explored player)
            (make-array (list width height) :element-type 'bit
                                            :initial-element 0)))
    (loop with (x y) = coords
          with reach = (floor distance)
          for ix from (max 0 (- x reach)) to (min (1- width) (+ x reach))
          do
             (loop for iy from (max 0 (- y reach)) to (min (1- height) (+ y reach))
                   when (and (zerop (aref (explored player) ix iy))
                             ;; rather a circle than a square
                             (< (distance coords (list ix iy)) (+ distance 0.5)))
                     do
                        (setf (aref (explored player) ix iy) 1)
                        (incf (explored-number player))))))

(defun look (world object)
  "Let the owner of OBJECT see, what is around it, if it is at a new place."
  (when (and (owner object)
             (not (equal (seen-from object) (coords object))))
    (setf (seen-from object) (coords object))
    (explore world (owner object) (coords object) (sight object))))

(defun advance-exploring (world)
  (loop for actor being the hash-values of (actors world)
        do
           (look world actor))
  (dolist (building (buildings world))
    (look world building)))
