(in-package :the-world)

;;; The players. How they are controlled (at the screen, by the computer or via
;;; network) doesn't matter here: all of them act by orders, see orders.lisp.

(defclass player ()
  ((id :initarg :id :accessor id
       :documentation "Distinct id of the player.")
   (name :initarg :name :accessor name)
   (color :initarg :color :accessor color
          :documentation "List of red, green and blue from 0 to 255.")
   (resources :initform (copy-list +start-resources+) :accessor resources
              :documentation "Plist of the amounts of resources.")
   (harvested :initform nil :accessor harvested
              :documentation "List of the kinds of resources harvested until now.")
   (explored :initform nil :accessor explored
             :documentation "Array of bits: 1 for each tile seen until now, or nil.")
   (explored-number :initform 0 :accessor explored-number
                    :documentation "How many tiles are explored.")
   (hungry-p :initform nil :accessor hungry-p
             :documentation "True, if there is not enough grain for the actors.")
   (searched :initform (make-hash-table :test 'equal) :accessor searched
             :documentation "Coords -> true, if the tile has been searched.")))

(defparameter +player-colors+
  '((0 140 255) (210 40 40) (30 150 60) (150 60 180) (240 130 20) (0 160 170))
  "The colors of the players in the order of their creation.")

(defun make-players (names)
  "Return a list of players with NAMES."
  (loop for name in names
        for id from 1
        collect (make-instance 'player
                               :id id
                               :name name
                               :color (nth (mod (1- id) (length +player-colors+))
                                           +player-colors+))))
