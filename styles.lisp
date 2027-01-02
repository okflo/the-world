(in-package :the-world)

;;; How computer players play. All of them follow the same rules and only know, what their player
;;; knows. But each has an own style: what it builds first, how many farmers and warriors it wants to
;;; have, and when and how it attacks. Whatever a style doesn't tell, is as in the variables of
;;; computer.lisp.

(defparameter +styles+
  '((:beginner :name "Beginner" :text "builds a bit, and attacks now and then")
    (:settler :name "Settler" :text "spreads over the whole land"
     :plan ((:farm :grain) (:sawmill :wood) (:farm :grain) (:mine :stone) (:barracks)
            (:sawmill :wood) (:mine :gold) (:wizards-tower) (:trading-outpost)
            (:defence-tower) (:barracks) (:mine :stone) (:eyrie) (:honey-tree))
     :farms 18 :farmers 20 :builders 3 :army 16 :guards 6 :tactics t :colonies 8)
    (:trader :name "Trader" :text "loves gold, caravans and far markets"
     :plan ((:farm :grain) (:sawmill :wood) (:farm :grain) (:mine :stone) (:barracks) (:mine :gold)
            (:trading-outpost) (:wizards-tower) (:mine :gold) (:trading-outpost) (:defence-tower)
            (:mine :gold) (:eyrie) (:honey-tree) (:defence-tower))
     :farms 18 :farmers 14 :builders 2 :army 18 :guards 8 :tactics t :far-trade t
     :limits (:dwarf 9 :colibri 4 :caravan 12) :dragons 8)
    (:admiral :name "Admiral" :text "rules the waves, and lands at your coast"
     :plan ((:farm :grain) (:sawmill :wood) (:farm :grain) (:mine :stone) (:harbour) (:barracks)
            (:sawmill :wood) (:mine :gold) (:wizards-tower) (:trading-outpost) (:defence-tower)
            (:honey-tree) (:eyrie))
     :farms 14 :farmers 14 :builders 2 :army 14 :guards 5 :tactics t :warships 5)
    (:raider :name "Raider" :text "comes early, with few but fast warriors"
     :plan ((:farm :grain) (:sawmill :wood) (:mine :stone) (:barracks) (:farm :grain)
            (:sawmill :wood) (:mine :gold) (:barracks) (:wizards-tower) (:trading-outpost)
            (:honey-tree) (:eyrie) (:defence-tower))
     :farms 12 :farmers 11 :builders 2 :army 4 :guards 1 :reserve 2 :tactics t)
    (:fortress :name "Fortress" :text "hides behind towers, and waits for dragons"
     :plan ((:farm :grain) (:sawmill :wood) (:farm :grain) (:mine :stone) (:barracks)
            (:defence-tower) (:mine :gold) (:defence-tower) (:wizards-tower) (:defence-tower)
            (:mine :stone) (:eyrie) (:trading-outpost) (:defence-tower) (:defence-tower)
            (:honey-tree) (:defence-tower) (:defence-tower))
     :farms 14 :farmers 14 :builders 2 :army 26 :guards 12 :tactics t :dragons 4)
    (:stealth :name "Stealth fighter" :text "stays unseen, until it is too late"
     :plan ((:farm :grain) (:sawmill :wood) (:farm :grain) (:mine :stone) (:barracks) (:mine :gold)
            (:sawmill :wood) (:wizards-tower) (:barracks) (:trading-outpost) (:honey-tree) (:eyrie)
            (:defence-tower))
     :farms 16 :farmers 16 :builders 2 :army 30 :guards 2 :scouts 1 :tactics t :stealthy t)
    (:brutal :name "Brutal" :text "finds your weakness, and comes from behind"
     :plan ((:farm :grain) (:sawmill :wood) (:farm :grain) (:mine :stone) (:barracks)
            (:mine :gold) (:wizards-tower) (:sawmill :wood) (:barracks) (:mine :gold)
            (:trading-outpost) (:wizards-tower) (:barracks) (:defence-tower) (:eyrie) (:honey-tree)
            (:mine :stone) (:wizards-tower))
     :farms 20 :farmers 20 :builders 3 :army 28 :guards 3 :reserve 3 :tactics t :dragons 4
     :limits (:dwarf 9 :colibri 6 :caravan 4)))
  "All styles of computer players with their properties, the first one is the default:
:NAME      shown at the start screen, with :TEXT beside it.
:PLAN      instead of +COMPUTER-PLAN+. In the same way :FARMS, :FARMERS, :RESERVE, :GUARDS, :ARMY,
           :SCOUTS, :DRAGONS and :LIMITS.
:BUILDERS  how many buildings are built at once, otherwise 1.
:TACTICS   true, if it plans its attacks, see tactics.lisp.
:STEALTHY  true, if it avoids to be seen by enemies, until it attacks.
:COLONIES  how many colonies it wants to found.
:WARSHIPS  how many ships it wants to have for fights.
:FAR-TRADE true, if its caravans prefer far partners, as they bring more gold.")

(defparameter +style-variables+
  '(:plan +computer-plan+ :farms +computer-farms+ :farmers +computer-farmers+
    :reserve +computer-reserve+ :guards +computer-guards+ :army +computer-army+
    :scouts +computer-scouts+ :dragons +computer-dragons+ :limits +computer-limits+)
  "Property of a style -> the variable with its value, if the style doesn't tell it.")

(defun style-value (player property &optional default)
  "Return PROPERTY of the style of PLAYER. Without one, it is the one of the variable for it, or DEFAULT."
  (let ((value (getf (rest (assoc (style player) +styles+)) property :none))
        (variable (getf +style-variables+ property)))
    (cond
      ((not (eq value :none)) value)
      (variable (symbol-value variable))
      (t default))))

(defun style-name (style)
  "Return the name of STYLE for the player."
  (getf (rest (or (assoc style +styles+) (first +styles+))) :name))
