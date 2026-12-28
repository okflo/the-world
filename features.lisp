(in-package :the-world)

;;; Features, that can be switched on and off, also while the game is running:
;;; (setf (feature-p :fog-of-war) nil)

(defparameter +features+ (list :testing t :fog-of-war t)
  "Name of a feature -> true, if it is on:
:TESTING     place actors for free with the actors-menu and change tiles with the
             number keys.
:FOG-OF-WAR  tiles, that nobody of the player has seen yet, are dark.")

(defun feature-p (name)
  "Return true, if the feature NAME is on."
  (getf +features+ name))

(defun (setf feature-p) (on-p name)
  (setf (getf +features+ name) on-p))
