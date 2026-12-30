(in-package :the-world)

(defparameter +version+
  (asdf:component-version (asdf:find-system :the-world))
  "The version of the game, it is defined in the-world.asd.")

;;; Features, that can be switched on and off, also while the game is running:
;;; (setf (feature-p :fog-of-war) nil)

(defparameter +features+ (list :testing t :fog-of-war t :tile-frames t)
  "Name of a feature -> true, if it is on:
:TESTING     place actors for free with the actors-menu, change tiles with Alt and
             the number keys and show the other players with the key C.
:FOG-OF-WAR  tiles, that nobody of the player has seen yet, are dark.
:TILE-FRAMES a light frame around each tile, like on a real board.")

(defun feature-p (name)
  "Return true, if the feature NAME is on."
  (getf +features+ name))

(defun (setf feature-p) (on-p name)
  "Switch the feature NAME on or off."
  (setf (getf +features+ name) on-p))
