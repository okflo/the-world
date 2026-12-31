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
        (dolist (choice '((:start) (:islands) (:load) (:back)))
          (true (member choice host :test #'equal) "~S is for the host" choice))
        (false (member '(:load) ben :test #'equal))
        (dolist (choice '((:leave) (:host) (:join) (:about)))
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
        ;; the same with Escape
        (toggle-pause view)
        (until (host eva) (pause-text view))
        (toggle-pause host-view)
        (until (host eva) (null (pause-text view)))
        (is eq nil (pause-text host-view) "Everybody may end it")
        (is eq nil (dialog host-view))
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

;;; Saved games

(defun adas-game ()
  "Return a world of Ada and Eva with a computer, that Eva has left, and Ada."
  (let ((world (start-game '((:name "Ada" :color (0 140 255) :faction :own)
                             (:name "Eva" :color (210 40 40) :faction :other :guest 1)
                             (:name "Computer 1" :color (30 150 60) :faction :other
                              :computer t))
                           5)))
    (dolist (player (list (first (players world)) (second (players world))))
      (setf (human-p player) t))
    (add-computer world (second (players world)))
    (values world (first (players world)))))

(define-test participants-of-a-saved-game
  :parent lobby
  (multiple-value-bind (world ada) (adas-game)
    (let* ((all (saved-participants world ada))
           (there (take-place all 7 "eva")))
      (true (saved-p all))
      (false (saved-p (default-participants)))
      (is = 0 (host-index all))
      (is = 1 (host-index (saved-participants world (second (players world)))))
      (is equal '(nil t nil) (mapcar (lambda (one) (getf one :absent)) all))
      (is equal '(nil nil t) (mapcar (lambda (one) (getf one :computer)) all))
      (is = 1 (guest-index there 7))
      (false (getf (second there) :absent))
      (is eq nil (take-place all 7 "Ben"))
      (is eq nil (take-place all 7 "Computer 1"))
      (is eq nil (take-place there 8 "Eva") "It is taken")
      (is equal '(nil t nil) (mapcar (lambda (one) (getf one :absent)) (leave-place there 7)))
      (is equal '((:start) (:load) (:back))
          (mapcar #'first (start-buttons all 1024 1024 :role :host)))
      (is equal '((:back))
          (mapcar #'first (start-buttons there 1024 1024 :role :guest :index 1))))))

(define-test hosting-a-saved-game
  :parent lobby
  (multiple-value-bind (world ada) (adas-game)
    (with-party (host address)
      ;; both have joined, before the game is chosen
      (let ((eva (join-party address "Eva"))
            (ben (join-party address "Ben")))
        (until (host eva ben) (and (own-index eva) (own-index ben)))
        (offer-saved-game host world ada '(:zoom 1.5))
        (until (host eva ben) (and (problem ben) (saved-p (participants eva))))
        (true (search "saved game" (problem ben)))
        (is = 1 (own-index eva))
        ;; nothing can be changed
        (rename-player eva "Evi")
        (rename-player host "Adi")
        (choose-in-lobby eva (list :color 1 (sixth +player-colors+)))
        ;; she leaves and returns
        (leave-party eva)
        (until (host) (getf (second (participants host)) :absent))
        (let ((eva (join-party address "Eva"))
              (zoe (join-party address "Zoe")))
          (until (host eva zoe) (and (own-index eva) (problem zoe)))
          (is equal '("Ada" "Eva" "Computer 1") (mapcar #'name-of (participants host)))
          (is eq world (start-party host))
          (is = 1 (length (computers world)) "Eva plays herself again")
          (is eq ada (the-world::player host))
          (until (host eva) (session eva))
          (is = 2 (id (the-world::player eva)))
          (until (host eva) (> (step-number (world (session eva))) 20))
          (is = (third (list 0 0 1.5))
              (cl-raylib:camera2d-zoom (the-world::camera (make-party-view host)))
              "It looks like before"))))))

(define-test host-of-a-saved-game
  :parent lobby
  ;; Ada has saved it, but Eva is the host now
  (multiple-value-bind (world ada) (adas-game)
    (with-party (host address)
      (rename-player host "Eva")
      (offer-saved-game host world ada '(:zoom 1.5))
      (is = 1 (own-index host))
      (start-party host)
      (is = 2 (id (the-world::player host)))
      (is equal '(1 3) (sort (mapcar (lambda (computer) (id (the-world::player computer)))
                                     (computers world))
                             #'<)
          "A computer plays for Ada")
      (let ((ada (join-party address "Ada")))
        (until (host ada) (session ada))
        (is = 1 (length (computers world)))))))

(define-test shared-game-alone
  :parent lobby
  (multiple-value-bind (world ada) (adas-game)
    (setf (computers world) (remove (second (players world)) (computers world)
                                    :key #'the-world::player))
    (the-world::first-view nil (list world ada nil) nil)
    (is = 2 (length (computers world)) "Computers play for all others")))

(define-test leaving-as-host
  :parent lobby
  (with-party (host address)
    (start-party host)
    (let ((view (make-party-view host)))
      (choose-in-game-menu view :surrender)
      (is eq :surrender (dialog view) "Nobody else is there")))
  (with-party (host address)
    (let ((eva (join-party address "Eva")))
      (until (host eva) (own-index eva))
      (start-party host)
      (until (host eva) (session eva))
      (let ((view (make-party-view host))
            (guest-view (make-party-view eva)))
        (choose-in-game-menu view :surrender)
        (false (leaving-p view))
        (is eq :leave (dialog view) "It is asked before")
        (choose-in-game-menu guest-view :surrender)
        (is eq :surrender (dialog guest-view) "It goes on without a guest")))))

(define-test no-party
  :parent lobby
  (let ((view (make-view (draw-world "..."))))
    (is eq nil (pause-text view))
    (is eq view (current-view view))))
