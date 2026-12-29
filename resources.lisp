(in-package :the-world)

;;; Resources: tiles contain them and players own them. Both have a slot
;;; RESOURCES, a plist like (:wood 200 :stone 100).

(defparameter +resources+ '(:wood :stone :grain :gold)
  "All kinds of resources in the order to show them.")

(defparameter +hidden-resources+ '(:gold)
  "Resources of a tile, a player doesn't know before having searched for them.")

(defparameter +start-resources+ '(:wood 200 :stone 100 :grain 100 :gold 0)
  "What each player owns at the beginning.")

(defparameter +resource-variation+ 0.5
  "How much the initial amount of a tile varies: 0.5 is from 50% to 150%.")

(defvar +random-state+ (make-random-state t))

(defun resource (holder resource)
  "Return the amount of RESOURCE, HOLDER (a tile or a player) has."
  (getf (resources holder) resource 0))

(defun vary-resources (amounts chances)
  "Return a random variation of the plist AMOUNTS.
CHANCES is a plist with the probability of resources, that are not always there."
  (loop for (resource amount) on amounts by #'cddr
        when (< (random 1.0 +random-state+) (getf chances resource 1))
          collect resource
          and collect (round (* amount
                                (+ (- 1 +resource-variation+)
                                   (random (* 2.0 +resource-variation+)
                                           +random-state+))))))

(defun (setf resource) (amount holder resource)
  "Set, how much of RESOURCE HOLDER (a tile or a player) has."
  (setf (getf (resources holder) resource) amount))

(defun affordable-p (holder cost)
  "Return true, if HOLDER has all resources of the plist COST."
  (loop for (resource amount) on cost by #'cddr
        always (>= (resource holder resource) amount)))

(defun pay (holder cost)
  "Take the resources of the plist COST from HOLDER."
  (loop for (resource amount) on cost by #'cddr
        do
           (decf (resource holder resource) amount)))
