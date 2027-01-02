(in-package :the-world)

;;; The players. How they are controlled (at the screen, by the computer or via
;;; network) doesn't matter here: all of them act by orders, see orders.lisp.

(defclass player ()
  ((id :initarg :id :accessor id
       :documentation "Distinct id of the player.")
   (name :initarg :name :accessor name)
   (color :initarg :color :accessor color
          :documentation "List of red, green and blue from 0 to 255.")
   (human-p :initform nil :initarg :human-p :accessor human-p
            :documentation "True, if it is somebody in a network game, who can return, after
a computer has taken over.")
   (style :initform nil :initarg :style :accessor style
          :documentation "How a computer plays for the player, one of +STYLES+, or nil.")
   (faction :initform nil :initarg :faction :accessor faction
            :documentation "Name of the faction. Players with the same one are allied,
without one, a player is on its own. A :NEUTRAL one is nobody's ally, see AT-WAR-P.")
   (provoked-by :initform nil :accessor provoked-by
                :documentation "Of a neutral player: list of the ids of the players, who have attacked
it.")
   (resources :initform (copy-list +start-resources+) :accessor resources
              :documentation "Plist of the amounts of resources.")
   (harvested :initform nil :accessor harvested
              :documentation "List of the kinds of resources harvested until now.")
   (explored :initform nil :accessor explored
             :documentation "Array of bits: 1 for each tile seen until now, or nil.")
   (explored-number :initform 0 :accessor explored-number
                    :documentation "How many tiles are explored.")
   (visible :initform nil :accessor visible
            :documentation "Array of bits: 1 for each tile in sight now, or nil.")
   (visible-number :initform 0 :accessor visible-number
                   :documentation "Is increased, whenever VISIBLE changes.")
   (viewpoints :initform nil :accessor viewpoints
               :documentation "List of lists, from where VISIBLE is seen: how far and
the coords.")
   (hungry-p :initform nil :accessor hungry-p
             :documentation "True, if there is not enough grain for the actors.")
   (met :initform nil :accessor met
        :documentation "List of the ids of the other players, that were found until now.")
   (news :initform nil :accessor news
         :documentation "What has happened to the player, the latest first: lists of a number,
:FOUND or :PROVOKED and the id of a player, or :LOST and the kind of an actor, see ADD-NEWS.")
   (news-number :initform 0 :accessor news-number
                :documentation "The number of the latest NEWS.")
   (searched :initform (make-hash-table :test 'equal) :accessor searched
             :documentation "Coords -> true, if the tile has been searched.")))

(defparameter +player-colors+
  '((0 140 255) (210 40 40) (30 150 60) (150 60 180) (130 80 35) (0 160 170))
  "The colors of the players in the order of their creation. There is no orange, as it is the color of
everything selected.")

(defun make-players (descriptions)
  "Return a list of players, one for each of DESCRIPTIONS.
Each is a name or a plist with :NAME, :COLOR, :FACTION and :STYLE, see game.lisp."
  (loop for description in descriptions
        for id from 1
        collect (destructuring-bind (&key name color faction style &allow-other-keys)
                    (if (listp description)
                        description
                        (list :name description))
                  (make-instance 'player
                                 :id id
                                 :name name
                                 :faction faction
                                 :style style
                                 :color (or color
                                            (nth (mod (1- id)
                                                      (length +player-colors+))
                                                 +player-colors+))))))

(defparameter +news-size+ 20
  "How many of the latest NEWS of a player are kept.")

(defun add-news (player name argument)
  "Add NAME with its ARGUMENT, plain data, to the news of PLAYER."
  (push (list (incf (news-number player)) name argument) (news player))
  (when (nthcdr +news-size+ (news player))
    (setf (news player) (subseq (news player) 0 +news-size+))))

(defun news-since (player number)
  "Return the news of PLAYER after the one with NUMBER, the oldest first."
  (reverse (remove-if (lambda (entry) (<= (first entry) number)) (news player))))

(defun allied-p (player other)
  "Return true, if both players are the same or in the same faction."
  (or (eq player other)
      (and (faction player)
           (not (neutral-p player))
           (eq (faction player) (faction other)))))

(defun neutral-p (player)
  "Return true, if PLAYER leaves everybody in peace, who hasn't attacked it."
  (eq (faction player) :neutral))

(defun at-war-p (player other)
  "Return true, if the actors of both players attack each other by themselves. A neutral one is only at
war with the ones, who have attacked it."
  (and (not (allied-p player other))
       (or (and (not (neutral-p player)) (not (neutral-p other)))
           (member (id other) (provoked-by player))
           (member (id player) (provoked-by other)))
       t))

(defun provoke (player attacker)
  "Let the neutral PLAYER be at war with ATTACKER from now on, and tell it. For the others, it is still
neutral."
  (when (and (neutral-p player)
             (not (allied-p player attacker))
             (not (at-war-p player attacker)))
    (push (id attacker) (provoked-by player))
    (add-news attacker :provoked (id player))
    (add-news player :provoked (id attacker))))
