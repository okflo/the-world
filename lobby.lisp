(in-package :the-world)

;;; Before a network game: the host waits in the lobby for others, until it starts the game.
;;; Guests choose it in a list or enter its address, then they are in the same lobby. The host can
;;; also load a saved game, to play on in it. The lobby looks like the start screen, and uses its
;;; functions. The network itself is in network.lisp.

(defparameter +address-length+ 40
  "The highest number of letters for the address of a host.")

(defparameter +last-address+ ""
  "The address entered last. It is offered again.")

(defgeneric lobby-role (party)
  (:documentation "Return, what the player is in the lobby of PARTY, see START-BUTTONS.")
  (:method ((host host)) :host)
  (:method ((visit visit)) :guest))

(defgeneric lobby-note (party)
  (:documentation "Return the text, that tells the player, what to do in the lobby of PARTY.")
  (:method ((host host))
    (host-note (own-address) (port host)))
  (:method ((visit visit))
    "The host will start the game"))

(defun host-note (address port)
  "Return the text, that tells the host, how others can join at PORT of ADDRESS or nil."
  (cond
    ((null address) "No network was found")
    ((= port +port+) (format nil "Others can join at ~A" address))
    (t (format nil "Others can join at ~A:~D" address port))))

(defgeneric choose-in-lobby (party choice)
  (:documentation "Change the participants in the lobby of PARTY, see CHOOSE.")
  (:method ((host host) choice)
    (change-participants host (choose (participants host) choice)))
  (:method ((visit visit) choice)
    ;; the host does it, and tells everybody
    (when (eq (first choice) :color)
      (send-message (connection visit) (list :color (third choice))))))

(defun load-in-lobby (host)
  "Let the player choose a saved game for the lobby of HOST."
  ;; at first a frame, so that the browser doesn't get the same click
  (raylib:with-drawing
    (draw-start-background))
  (let ((game (choose-saved-game (lambda ()
                                   ;; the guests don't disappear meanwhile
                                   (attend host)
                                   (draw-start-background)))))
    (when game
      (apply #'offer-saved-game host game))))

(defun show-lobby (party)
  "Show the lobby of PARTY. Return true, when the game begins, or nil, if the player goes back,
has closed the window or if there is a problem."
  (loop with typed = nil
        with role = (lobby-role party)
        with note = (lobby-note party)
        with open = nil
        until (raylib:window-should-close)
        do
           (attend party)
           (when (problem party)
             (return nil))
           (when (session party)
             (return t))
           (let* ((participants (participants party))
                  (index (own-index party))
                  (buttons (if (setf open (open-list participants open nil nil))
                               (style-buttons participants open (raylib:get-screen-width)
                                              (raylib:get-screen-height))
                               (start-buttons participants (raylib:get-screen-width)
                                              (raylib:get-screen-height)
                                              :role role :index index))))
             (multiple-value-bind (choice still-typed name)
                 (read-choice buttons typed (getf (nth index participants) :name))
               (setf typed still-typed
                     open (open-list participants open choice (close-list-p)))
               (when name
                 (rename-player party name))
               (case (first choice)
                 ((nil :name :styles))
                 (:start
                  ;; it takes some seconds to create the world
                  (draw-start-screen participants :message "Creating the world ...")
                  (return t))
                 (:back
                  (return nil))
                 (:load
                  (load-in-lobby party))
                 (t
                  (choose-in-lobby party choice))))
             (unless (raylib:window-should-close)
               (draw-start-screen (participants party) :role role :index (own-index party)
                                                       :typed typed :note note
                                                       :open open)))))

(defun host-game (participants)
  "Open a party with PARTICIPANTS and show its lobby. Return it, when the player starts the game,
or nil. The second value are the participants without guests, the third one is a text, if it isn't
possible."
  (let ((host (handler-case (open-party participants)
                (error (condition)
                  (log-text (format nil "Hosting isn't possible: ~A" condition))
                  nil))))
    (cond
      ((null host)
       (values nil participants
               (format nil "Port ~D is in use, maybe by another game" +port+)))
      (t
       (let* ((start-p (show-lobby host))
              (own-participants (if (saved-game host)
                                    ;; the ones of a saved game only belong to it
                                    participants
                                    (without-guests (participants host)))))
         (unless start-p
           (say-goodbye host))
         (values (when start-p host) own-participants))))))

;;; Choosing a host: one, that was found in the network, or by its address

(defun join-buttons (width height &optional games)
  "Return the buttons to choose a host as list like START-BUTTONS, the choices are (:address),
(:join), (:back), and (:found address) for GAMES, see FOUND-GAMES, as many as there is space for."
  (multiple-value-bind (x y panel-width panel-height) (start-panel-area width height)
    (let* ((rows-y (start-rows-y y))
           (left-x (+ x +start-margin+))
           (right-x (+ x (- panel-width +start-margin+ 190)))
           (back-y (+ y panel-height -90)))
      (append
       (list (list '(:address) left-x (+ rows-y 40) 540 40)
             (list '(:join) right-x (+ rows-y 40) 190 40)
             (list '(:back) right-x back-y 190 60))
       (loop for (address) in games
             for row-y from (+ rows-y 170) by 44
             while (<= (+ row-y 40) (- back-y 10))
             collect (list (list :found address)
                           left-x row-y (- panel-width (* 2 +start-margin+)) 40))))))

(defun game-texts (game)
  "Return the texts for GAME in the list, see FOUND-GAMES: whose it is, where, and how it is going."
  (destructuring-bind (address name humans running-p version) game
    (list name
          address
          (cond
            ((string/= version +version+) (format nil "Version ~A" version))
            (running-p "Already started")
            (t (format nil "~D player~:P waiting" humans))))))

(defun draw-found-game (game x y width height)
  "Draw the button for GAME. It is gray, if usually it isn't possible to join."
  (destructuring-bind (running-p version) (nthcdr 3 game)
    (let ((over-p (mouse-over-area-p x y width height)))
      (raylib:draw-rectangle x y width height :lightgray)
      (raylib:draw-rectangle-lines-ex
       (raylib:make-rectangle :x x :y y :width width :height height)
       (if over-p 4.0 1.0) (if over-p :black :darkgray))
      (loop for text in (game-texts game)
            for text-x in '(12 250 540)
            do
               (raylib:draw-text text (+ x text-x)
                                 (+ y (floor (- height +menu-font-size+) 2))
                                 +menu-font-size+
                                 (if (or running-p (string/= version +version+))
                                     :gray
                                     :black))))))

(defun draw-join-screen (address typed games &key connecting-p warning)
  "Draw the screen to choose one of GAMES, see FOUND-GAMES, or to enter the ADDRESS of a host.
TYPED is the text, while it is entered. CONNECTING-P is true, while waiting for the answer, WARNING
is a text or nil."
  (with-start-panel (x y panel-width panel-height)
    (let ((rows-y (start-rows-y y)))
      (raylib:draw-text "Address of the host" (+ x +start-margin+) (+ rows-y 10)
                        +menu-font-size+ :black)
      (cond
        (connecting-p
         (draw-centered-text "Connecting ..." (+ rows-y 94) +menu-font-size+ :darkgray))
        (warning
         (draw-centered-text warning (+ rows-y 94) +menu-font-size+ :maroon)))
      (raylib:draw-text (if games
                            "Games in your network"
                            "Searching for games in your network ...")
                        (+ x +start-margin+) (+ rows-y 136) +menu-font-size+
                        (if games :black :darkgray))
      (dolist (button (join-buttons (raylib:get-screen-width) (raylib:get-screen-height)
                                    games))
        (destructuring-bind ((name &optional value) . area) button
          (case name
            (:address (apply #'draw-name-field (or typed address) typed area))
            (:found (apply #'draw-found-game
                           (assoc value games :test #'string=) area))
            (t (draw-start-button nil button))))))))

(defun choose-host (name search)
  "Let the player with NAME choose one of the games of SEARCH or enter an address, and show the
lobby there. Return the party, when the game begins, or nil, if the player goes back or has closed
the window."
  (loop with visit = nil
        with typed = +last-address+
        with warning = nil
        until (raylib:window-should-close)
        do
           (when visit
             (attend visit)
             ;; to return to a running game, there is no lobby
             (when (or (session visit)
                       (and (own-index visit) (show-lobby visit)))
               (return visit))
             (when (or (problem visit) (own-index visit))
               ;; or the player has left the lobby
               (setf warning (problem visit))
               (say-goodbye visit)
               (setf visit nil
                     typed +last-address+)
               ;; a frame, so that the click in the lobby doesn't count here as well
               (unless (raylib:window-should-close)
                 (draw-join-screen +last-address+ typed (found-games search)
                                   :warning warning))))
           (unless (raylib:window-should-close)
             (let ((games (found-games search)))
               (multiple-value-bind (choice still-typed address enter-p)
                   (read-choice (join-buttons (raylib:get-screen-width)
                                              (raylib:get-screen-height)
                                              games)
                                typed +last-address+
                                :field '(:address) :limit +address-length+)
                 (setf typed still-typed)
                 (when address
                   (setf +last-address+ (string-trim " " address)))
                 (when (eq (first choice) :found)
                   (setf +last-address+ (second choice)))
                 (when (equal choice '(:back))
                   (when visit
                     (say-goodbye visit))
                   (return nil))
                 (when (or enter-p (member (first choice) '(:join :found)))
                   ;; maybe it is still trying to reach another one
                   (when visit
                     (say-goodbye visit))
                   (setf warning nil
                         visit (join-party +last-address+ name))))
               (draw-join-screen +last-address+ typed games
                                 :connecting-p visit :warning warning)))
        finally
           (when visit
             (say-goodbye visit))
           (return nil)))

(defun join-game (name)
  "Let the player with NAME join a game, see CHOOSE-HOST. Meanwhile, others are searched."
  (let ((search (search-games)))
    (unwind-protect (choose-host name search)
      (stop-search search))))
