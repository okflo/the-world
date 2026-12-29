(in-package :the-world)

;;; Preparing a new game: who takes part, in which color and in which faction. The
;;; participants are plain data, a list of plists like
;;; (:name "Computer 1" :color (210 40 40) :faction :other :computer t).
;;; The first one is the player in front of the screen. How to choose them is shown
;;; in start-screen.lisp. If the first one has :ISLANDS t, everybody starts on another
;;; island.

(defparameter +factions+ '(:own :other)
  "The factions to choose from: the one of the player and the other one. Everybody
in the same faction is allied, see ALLIED-P.")

(defparameter +default-computers+ 1
  "The number of computer players, that is offered first.")

(defun max-computers ()
  "Return the highest number of computer players: everybody needs an own color."
  (1- (length +player-colors+)))

(defun free-color (participants)
  "Return the first color, that none of PARTICIPANTS has."
  (find-if-not (lambda (color)
                 (find color participants
                       :key (lambda (participant) (getf participant :color))
                       :test #'equal))
               +player-colors+))

(defun change-number (participants number)
  "Return PARTICIPANTS with NUMBER computer players. The first ones stay as they are."
  (let* ((number (clamp number 1 (max-computers)))
         (result (subseq participants 0 (min (length participants) (1+ number)))))
    (loop for index from (length result) to number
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
  "Return PARTICIPANTS, in which the computer player at INDEX is in the next faction."
  (let* ((participant (nth index participants))
         (faction (getf participant :faction)))
    (if (getf participant :computer)
        (change-participant participants index :faction
                            (or (second (member faction +factions+))
                                (first +factions+)))
        participants)))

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
