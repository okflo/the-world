;;; The lobby and what the player sees of a network game, without a window. The network itself is
;;; tested in network.lisp.

(in-package :the-world-tests)

(define-test lobby)

(define-test choices-in-the-lobby
  :parent lobby
  (let ((four (add-guest (add-guest (default-participants 1) 1 "Eva") 2 "Ben")))
    (flet ((choices (&rest arguments)
             (mapcar #'first (apply #'start-buttons four 1024 1024 arguments)))
           (find-choice (name number choices)
             (find-if (lambda (choice)
                        (and (eq (first choice) name) (eql (second choice) number)))
                      choices)))
      (let ((host (choices :role :host))
            (ben (choices :role :guest :index 2)))
        (loop for number from 0 to 3
              for (color faction) in '((t nil) (nil t) (nil t) (t t))
              do
                 (is eq color (and (find-choice :color number host) t))
                 (is eq faction (and (find-choice :faction number host) t))
                 (is eq (= number 2) (and (find-choice :color number ben) t))
                 (false (find-choice :faction number ben)))
        (is equal '(0 1 2 3) (loop for (name value) in host
                                   when (eq name :number) collect value))
        (dolist (choice '((:start) (:islands) (:back)))
          (true (member choice host :test #'equal) "~S is for the host" choice))
        (dolist (choice '((:load) (:leave) (:host) (:join)))
          (false (member choice host :test #'equal))
          (false (member choice ben :test #'equal)))
        (false (member '(:start) ben :test #'equal))
        (true (member '(:back) ben :test #'equal))))
    (true (chosen-p four '(:number 1)))
    (is equal '(1 2 3 4 5) (possible-numbers (default-participants)))
    ;; the factions are the ones from the point of view of each player
    (is string= "Other faction" (faction-text four 1 0))
    (is string= "Other faction" (faction-text four 0 1))
    (is string= "Your faction" (faction-text four 2 1))
    (is equal (default-participants 1) (without-guests four))
    (is = 2 (length (without-guests (change-number four 0))) "Somebody has to be there")))

(define-test names-to-return
  :parent lobby
  (let ((name (unique-name (list (list :name "Maximilian12")) "maximilian12")))
    (is string= "maximilian 2" name)
    (is = +name-length+ (length name))))

(define-test notes-for-the-host
  :parent lobby
  (is string= "Others can join at 10.0.0.5" (host-note "10.0.0.5" +port+))
  (is string= "Others can join at 10.0.0.5:4000" (host-note "10.0.0.5" 4000))
  (is string= "No network was found" (host-note nil +port+)))

(define-test choosing-in-the-lobby
  :parent lobby
  (with-party (host address)
    (let ((eva (join-party address "Eva"))
          (color (sixth +player-colors+)))
      (until (host eva) (own-index eva))
      (is = 0 (own-index host))
      (is = 1 (own-index eva))
      (choose-in-lobby eva (list :color 1 color))
      (rename-player eva "Evi")
      (rename-player host "Ada")
      (rename-player host "  ")
      (choose-in-lobby host '(:number 3))
      (choose-in-lobby host '(:faction 1))
      (until (host eva) (equal (participants host) (participants eva)))
      (until (host eva) (string= "Evi" (name-of (second (participants host)))))
      (until (host eva) (equal (participants host) (participants eva)))
      (is equal color (color-of (second (participants eva))))
      (is string= "Ada" (name-of (first (participants eva))))
      (is = 5 (length (participants eva)))
      (is eq :own (getf (second (participants eva)) :faction))
      (is string= "Evi" (name-of (first (take-name (default-participants) eva)))))))

(defun color-of (participant)
  "Return the color of PARTICIPANT."
  (getf participant :color))

(define-test view-of-a-network-game
  :parent lobby
  (with-party (host address)
    (let ((eva (join-party address "Eva")))
      (until (host eva) (own-index eva))
      (start-party host)
      (until (host eva) (session eva))
      (let* ((view (make-party-view eva))
             (host-view (make-party-view host))
             (farmer (first (player-actors (world view) (the-world::player view)))))
        (is string= "Eva" (the-world::name (the-world::player view)))
        (is eq view (current-view view) "Nothing has changed")
        ;; an order takes its way via the host
        (setf (selected-actors view) (list farmer)
              (groups view) (list (list 3 farmer))
              (dialog view) :save)
        (destructuring-bind (x y) (mapcar #'round (location farmer))
          (let ((goal (find-if (lambda (coords)
                                 (let ((tile (get-tile (playfield (world view)) coords)))
                                   (and tile (can-enter-p farmer tile))))
                               (list (list (1+ x) y) (list (1- x) y) (list x (1+ y))
                                     (list x (1- y)) (list (1+ x) (1+ y))
                                     (list (1- x) (1- y))))))
            (true (give-order view :move (list (id farmer)) goal))
            (until (host eva) (equal goal (mapcar #'round (location farmer))))))
        ;; the pause: everybody sees, who it was, and may end it
        (is eq nil (pause-text view))
        (choose-in-game-menu view :pause)
        (until (host eva) (pause-text view))
        (is string= "You have paused the game" (pause-text view))
        (is string= "Eva has paused the game" (pause-text host-view))
        (is eq :save (dialog view) "It is no dialog")
        (submit-pause (session host) (the-world::player host) nil)
        (until (host eva) (null (pause-text view)))
        ;; the host sends the world again
        (let ((old-world (world view)))
          (setf (different-p (session eva)) t)
          (until (host eva) (not (eq old-world (world (session eva)))))
          (let ((new (current-view view)))
            (is eq (world (session eva)) (world new))
            (is eq eva (party new))
            (is eq :save (dialog new))
            (is equal (list (id farmer)) (mapcar #'id (selected-actors new)))
            (isnt eq farmer (first (selected-actors new)))
            (is eq (first (selected-actors new)) (second (assoc 3 (groups new))))
            (is eq new (current-view new))))))))

(define-test nobody-there
  :parent lobby
  ;; the port was free a moment ago
  (let* ((address (with-party (host address) address))
         (visit (join-party address "Eva")))
    (true (wait-until (lambda () (problem visit)) (list visit) 3)
          "It doesn't take long, if the other computer refuses")
    (is string= "Nobody can be reached there" (problem visit))))

(define-test texts-of-found-games
  :parent lobby
  (flet ((state (&rest rest) (third (game-texts (list* "10.0.0.5" "Eva" rest)))))
    (is equal (list "Eva" "10.0.0.5" "1 player waiting")
        (game-texts (list "10.0.0.5" "Eva" 1 nil +version+)))
    (is string= "3 players waiting" (state 3 nil +version+))
    (is string= "Already started" (state 3 t +version+))
    (is string= "Version 9.9" (state 3 t "9.9"))))

(define-test no-party
  :parent lobby
  (let ((view (make-view (draw-world "..."))))
    (is eq nil (pause-text view))
    (is eq view (current-view view))))
