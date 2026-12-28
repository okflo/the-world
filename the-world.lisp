(in-package :the-world)

(defclass world ()
  ((playfield :initarg :playfield :accessor playfield
              :documentation "Playfield.")
   (camera :initarg :camera :accessor camera)
   (selected-tile :initform nil :accessor selected-tile
                  :documentation "The selected tile or nil.")
   (selected-actors :initform nil :accessor selected-actors)
   (moving-actors :initform nil :accessor moving-actors
                  :documentation "All actors, that are on their way.")
   (actors-menu-open-p :initform nil :accessor actors-menu-open-p
                       :documentation "True, if the actors-menu is unfolded.")
   (arena)
   (message :initform "" :initarg :message :accessor message)))


(defun make-world (camera)
  "Return a new world with a generated map, viewed through CAMERA."
  (make-instance 'world
                 :playfield
                 (make-instance 'playfield
                                :size '(200 200)
                                :field  (generate-map '(200 200))
                                ;;(load-map "~/the-world.map" '(100 100))
                                :arena (make-array '(200 200) :initial-element nil)
                                )
                 :camera camera))

(defun clamp (v min max)
  "Return V limited to the inclusive range [MIN, MAX].
MIN is expected to be less than or equal to MAX."
  (if (> v max)
      max (if (< v min)
              min v)))

(defun vec2list-floor (vec)
  (list (floor (vx vec))
        (floor (vy vec))))

(defun vec2list-ceiling (vec)
  (list (ceiling (vx vec))
        (ceiling (vy vec))))

(defun handle-calcs (world seconds)
  "Update WORLD, SECONDS have passed since the last time."
  (advance-actors world seconds))

(defparameter +last-world+ nil)
