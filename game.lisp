(in-package :the-world)

;;; Preparing a new game: who takes part, in which color and in which faction. The
;;; participants are plain data, a list of plists like
;;; (:name "Computer 1" :color (210 40 40) :faction :other :computer t :style :brutal).
;;; The first one is the player in front of the screen. How to choose them is shown
;;; in start-screen.lisp. In a network game, the other humans have a :GUEST, the number of
;;; their connection. They come before the computer players. If the first one has
;;; :ISLANDS t, everybody starts on another island.

(defparameter +factions+ '(:own :other :neutral)
  "The factions to choose from: the one of the player and the other one. Everybody
in the same faction is allied, see ALLIED-P. Computer players can also be neutral, see AT-WAR-P.")

(defparameter +default-computers+ 1
  "The number of computer players, that is offered first.")

(defparameter +name-length+ 12
  "The highest number of letters for the name of the player.")

(defun humans (participants)
  "Return the ones of PARTICIPANTS, who aren't computers."
  (remove-if (lambda (participant) (getf participant :computer)) participants))

(defun max-computers (&optional (humans 1))
  "Return the highest number of computer players beside HUMANS: everybody needs an own
color."
  (- (length +player-colors+) humans))

(defun change-style (participants index style)
  "Return PARTICIPANTS, in which the computer player at INDEX plays in STYLE, one of +STYLES+."
  (if (and (computer-at-p participants index) (assoc style +styles+))
      (change-participant participants index :style style)
      participants))

(defun computer-at-p (participants index)
  "Return true, if the one at INDEX of PARTICIPANTS is a computer player."
  (getf (nth index participants) :computer))

(defun free-color (participants)
  "Return the first color, that none of PARTICIPANTS has."
  (find-if-not (lambda (color)
                 (find color participants
                       :key (lambda (participant) (getf participant :color))
                       :test #'equal))
               +player-colors+))

(defun change-number (participants number)
  "Return PARTICIPANTS with NUMBER computer players. The first ones stay as they are.
Without guests, at least one is needed."
  (let* ((humans (length (humans participants)))
         (number (clamp number (if (> humans 1) 0 1) (max-computers humans)))
         (result (subseq participants 0 (min (length participants) (+ humans number)))))
    (loop for index from (1+ (- (length result) humans)) to number
          do
             (setf result
                   (append result
                           (list (list :name (format nil "Computer ~D" index)
                                       :color (free-color result)
                                       :faction :other
                                       :computer t)))))
    result))

(defun default-participants (&optional (computers +default-computers+))
  "Return the player in front of the screen and COMPUTERS computer players."
  (change-number (list (list :name "Player"
                             :color (first +player-colors+)
                             :faction :own))
                 computers))

(defun change-participant (participants index key value)
  "Return PARTICIPANTS with VALUE for KEY of the one at INDEX."
  (loop for participant in participants
        for number from 0
        collect (if (= number index)
                    (let ((copy (copy-list participant)))
                      (setf (getf copy key) value)
                      copy)
                    participant)))

(defun change-color (participants index color)
  "Return PARTICIPANTS, in which the one at INDEX has COLOR.
If somebody else has it already, they swap their colors."
  (let ((other (position color participants
                         :key (lambda (participant) (getf participant :color))
                         :test #'equal))
        (old (getf (nth index participants) :color)))
    (when other
      (setf participants (change-participant participants other :color old)))
    (change-participant participants index :color color)))

(defun switch-faction (participants index)
  "Return PARTICIPANTS, in which the computer player or guest at INDEX is in the next faction."
  (let* ((participant (nth index participants))
         (faction (getf participant :faction))
         (factions (if (getf participant :computer)
                       +factions+
                       (remove :neutral +factions+))))
    (if (or (getf participant :computer) (getf participant :guest))
        (change-participant participants index :faction
                            (or (second (member faction factions))
                                (first factions)))
        participants)))

(defun unique-name (participants name)
  "Return NAME, or one like it, that none of PARTICIPANTS has. It isn't too long, so it can be
typed again to return to the game."
  (loop for candidate = name
          then (format nil "~A ~D" (subseq name 0 (min (length name) (- +name-length+ 2)))
                       number)
        for number from 2
        while (find candidate participants :test #'string-equal
                                           :key (lambda (participant)
                                                  (getf participant :name)))
        finally
           (return candidate)))

(defun add-guest (participants number name)
  "Return PARTICIPANTS with the guest NUMBER, a human with NAME at another computer, or nil,
if there is no place. If necessary, a computer player leaves."
  (let ((humans (humans participants)))
    (when (plusp (max-computers (length humans)))
      (let* ((computers (nthcdr (length humans) participants))
             (computers (if (>= (length participants) (length +player-colors+))
                            (butlast computers)
                            computers))
             (others (append humans computers)))
        (append humans
                (list (list :name (unique-name others name)
                            :color (free-color others)
                            :faction :other
                            :guest number))
                computers)))))

(defun guest-index (participants number)
  "Return the index of the guest NUMBER in PARTICIPANTS or nil."
  (position number participants
            :key (lambda (participant) (getf participant :guest))))

(defun remove-guest (participants number)
  "Return PARTICIPANTS without the guest NUMBER."
  (let ((rest (remove number participants
                      :key (lambda (participant) (getf participant :guest)))))
    ;; somebody has to be there to play against
    (change-number rest (- (length rest) (length (humans rest))))))

(defun without-guests (participants)
  "Return PARTICIPANTS for a game at a single computer."
  (loop for guest in (rest (humans participants))
        do
           (setf participants (remove-guest participants (getf guest :guest))))
  participants)

;;; The participants of a saved game, that is played on via network. The first one has :SAVED t.
;;; Nothing about them can be changed any more. Humans, who aren't there yet, have :ABSENT t.

(defun saved-p (participants)
  "Return true, if PARTICIPANTS are the ones of a saved game."
  (getf (first participants) :saved))

(defun human-player-p (world player)
  "Return true, if a human has played for PLAYER in WORLD, although maybe a computer does it at
the moment."
  (or (human-p player)
      (not (find player (computers world) :key #'player))))

(defun saved-participants (world player)
  "Return the participants of WORLD, a saved game: the one of PLAYER is the host, all other humans
are absent."
  (loop for other in (players world)
        for first-p = t then nil
        collect (append (list :name (name other) :color (color other)
                              :faction (or (faction other) (id other)))
                        (when first-p
                          (list :saved t))
                        (cond
                          ((eq other player) nil)
                          ((human-player-p world other) (list :absent t))
                          (t (list :computer t :style (style other)))))))

(defun host-index (participants)
  "Return the index of the host in PARTICIPANTS."
  (position-if-not (lambda (participant)
                     (or (getf participant :guest) (getf participant :computer)
                         (getf participant :absent)))
                   participants))

(defun take-place (participants number name)
  "Return PARTICIPANTS of a saved game, in which the guest NUMBER is the absent one with NAME, or
nil, if there is none."
  (let ((index (position-if (lambda (participant)
                              (and (getf participant :absent)
                                   (string-equal (getf participant :name) name)))
                            participants)))
    (when index
      (change-participant (change-participant participants index :absent nil)
                          index :guest number))))

(defun leave-place (participants number)
  "Return PARTICIPANTS of a saved game, in which the guest NUMBER is absent."
  (let ((index (guest-index participants number)))
    (change-participant (change-participant participants index :guest nil)
                        index :absent t)))

(defun islands-p (participants)
  "Return true, if everybody should start on another island."
  (getf (first participants) :islands))

(defun switch-islands (participants)
  "Return PARTICIPANTS, who start on different islands instead of the same land, or
the other way round."
  (change-participant participants 0 :islands (not (islands-p participants))))

(defun opponents-p (participants)
  "Return true, if there is somebody to fight against."
  (some (lambda (participant)
          (not (eq (getf participant :faction)
                   (getf (first participants) :faction))))
        participants))

(defun letter-possible-p (letter)
  "Return true, if names may contain LETTER: the font has to know it."
  (let ((code (char-code letter)))
    (or (<= 32 code 126) (<= 161 code 255))))

(defun let-computers-play (world player &optional ids)
  "Let computers play for all humans in WORLD, except PLAYER and the ones with IDS."
  (dolist (other (players world))
    (when (and (human-p other)
               (not (eq other player))
               (not (member (id other) ids))
               (not (find other (computers world) :key #'player)))
      (add-computer world other)))
  world)

(defun start-game (participants &optional (seed (random-seed)))
  "Return a new world for PARTICIPANTS, the computer players are ready to think.
The same SEED results in the same game, as long as the orders are the same, too."
  (let ((world (make-world participants seed (islands-p participants))))
    (loop for player in (players world)
          for participant in participants
          when (getf participant :computer)
            do
               (add-computer world player))
    world))
