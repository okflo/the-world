(in-package :the-world)

;;; Before a network game: the host waits in the lobby for others, until it starts the game.
;;; Guests enter its address, then they are in the same lobby. It looks like the start screen,
;;; and uses its functions. The network itself is in network.lisp.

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

(defun show-lobby (party)
  "Show the lobby of PARTY. Return true, when the game begins, or nil, if the player goes back,
has closed the window or if there is a problem."
  (loop with typed = nil
        with role = (lobby-role party)
        with note = (lobby-note party)
        until (raylib:window-should-close)
        do
           (attend party)
           (when (problem party)
             (return nil))
           (when (session party)
             (return t))
           (let* ((participants (participants party))
                  (index (own-index party))
                  (buttons (start-buttons participants (raylib:get-screen-width)
                                          (raylib:get-screen-height)
                                          :role role :index index)))
             (multiple-value-bind (choice still-typed name)
                 (read-choice buttons typed (getf (nth index participants) :name))
               (setf typed still-typed)
               (when name
                 (rename-player party name))
               (case (first choice)
                 ((nil :name))
                 (:start
                  ;; it takes some seconds to create the world
                  (draw-start-screen participants :message "Creating the world ...")
                  (return t))
                 (:back
                  (return nil))
                 (t
                  (choose-in-lobby party choice))))
             (unless (raylib:window-should-close)
               (draw-start-screen (participants party) :role role :index (own-index party)
                                                       :typed typed :note note)))))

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
      ((show-lobby host)
       (values host (without-guests (participants host))))
      (t
       (say-goodbye host)
       (values nil (without-guests (participants host)))))))

;;; Entering the address

(defun join-buttons (width height)
  "Return the buttons to enter the address of a host as list like START-BUTTONS, the choices are
(:address), (:join) and (:back)."
  (multiple-value-bind (x y panel-width panel-height) (start-panel-area width height)
    (let ((row-y (+ (start-rows-y y) 40)))
      (list (list '(:address) (+ x +start-margin+) row-y 540 40)
            (list '(:join) (+ x (- panel-width +start-margin+ 190)) row-y 190 40)
            (list '(:back)
                  (+ x (- panel-width +start-margin+ 190)) (+ y panel-height -90)
                  190 60)))))

(defun draw-join-screen (address typed &key connecting-p warning)
  "Draw the screen to enter the ADDRESS of a host, TYPED is the text, while it is entered.
CONNECTING-P is true, while waiting for the answer, WARNING is a text or nil."
  (with-start-panel (x y panel-width panel-height)
    (let ((rows-y (start-rows-y y)))
      (raylib:draw-text "Address of the host" (+ x +start-margin+) (+ rows-y 10)
                        +menu-font-size+ :black)
      (dolist (button (join-buttons (raylib:get-screen-width) (raylib:get-screen-height)))
        (if (equal (first button) '(:address))
            (apply #'draw-name-field (or typed address) typed (rest button))
            (draw-start-button nil button)))
      (cond
        (connecting-p
         (draw-centered-text "Connecting ..." (+ rows-y 110) 30 :darkgray))
        (warning
         (draw-centered-text warning (+ rows-y 110) +menu-font-size+ :maroon))))))

(defun join-game (name)
  "Let the player with NAME enter an address, and show the lobby there. Return the party, when
the game begins, or nil, if the player goes back or has closed the window."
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
                 (draw-join-screen +last-address+ typed :warning warning))))
           (unless (raylib:window-should-close)
             (multiple-value-bind (choice still-typed address enter-p)
                 (read-choice (join-buttons (raylib:get-screen-width)
                                            (raylib:get-screen-height))
                              typed +last-address+
                              :field '(:address) :limit +address-length+)
               (setf typed still-typed)
               (when address
                 (setf +last-address+ (string-trim " " address)))
               (when (equal choice '(:back))
                 (when visit
                   (say-goodbye visit))
                 (return nil))
               (when (or enter-p (equal choice '(:join)))
                 ;; maybe it is still trying to reach another one
                 (when visit
                   (say-goodbye visit))
                 (setf warning nil
                       visit (join-party +last-address+ name))))
             (draw-join-screen +last-address+ typed :connecting-p visit :warning warning))
        finally
           (when visit
             (say-goodbye visit))
           (return nil)))
