(in-package :the-world)

;;; Playing with others via network. One computer is the host, the others are guests. At first
;;; they meet in the lobby, then they play: how the copies of the world stay the same is
;;; described in session.lisp, and how messages are sent in connection.lisp. Nothing
;;; GUI-related in here: the GUI calls ATTEND or ADVANCE-PARTY in each frame.
;;;
;;; Messages of guests:                      Messages of the host:
;;;   (:hello version rules name)              (:refused reason)
;;;   (:name name) (:color color)              (:lobby participants index)
;;;   (:order order) (:pause t)                (:start id world paused-by)
;;;   (:reached step) (:different step)        (:notice text) (:waiting name)
;;;   (:chat text)                             (:chat id text)
;;;   (:bye)                                   (:bye), and the ones of session.lisp
;;; Both send (:alive), if there is nothing else to say.

(defparameter +port+ 47110
  "The port for TCP, where guests reach the host, and for UDP, where the host is searched.")

(defparameter +host-patience+ 3
  "If a guest is more seconds than that behind, the host waits.")

(defparameter +guest-timeout+ 30
  "How many seconds the host waits for a guest, then a computer plays for it.")

(defparameter +silence-seconds+ 15
  "If nothing at all was heard for so many seconds, the connection is lost.")

(defparameter +notice-seconds+ 8
  "How long a notice is shown.")

(defparameter +rules+
  '(+resources+ +hidden-resources+ +start-resources+ +resource-variation+
    +tiles+ +overlays+ +terrains+ +actors+
    +start-actors+ +seconds-per-step+ +directions+
    +sight-distance+ +watch-seconds+ +queue-max+ +actors-per-farm+ +news-size+
    +attacks+ +alert-distance+ +chase-distance+ +search-area+ +healing-rate+ +spell-need+ +shot-rest+ +building-top+
    +ways-per-step+ +tasks+ +trading-places+ +trade-rate+ +trade-bonus+ +repair-rate+ +repair-cost+ +gathering+
    +thinking-seconds+ +computer-plan+ +computer-stock+ +computer-savings+
    +computer-farmers+ +computer-searchers+ +computer-workers+ +computer-reserve+
    +computer-guards+ +computer-army+ +computer-home+ +computer-scouts+
    +computer-surroundings+ +computer-tiles+ +computer-repair+ +computer-crew+
    +computer-farms+ +computer-dragons+ +computer-limits+ +computer-miners+
    +computer-sea+ +computer-island+ +computer-explored+ +computer-expedition-scouts+
    +computer-wealth+ +computer-barracks+ +computer-seekers+ +computer-spread+ +computer-horizon+
    +styles+ +style-variables+ +assault-distance+ +assault-seconds+ +assault-courage+
    +assault-caution+ +assault-rally+ +assault-way+ +assault-squad+ +assault-sides+ +assault-waves+ +target-values+
    +colony-plan+ +colony-distance+ +colony-size+)
  "All variables, that have to be the same on all computers during a game. The ones only
needed to create a world are missing.")

(defun rules-checksum ()
  "Return the checksum of everything, that has to be the same on all computers."
  (checksum (list (feature-p :fog-of-war) (mapcar #'symbol-value +rules+))))

(defun clean-name (name)
  "Return NAME, as it may be used for a player, or nil."
  (when (stringp name)
    (let ((name (string-trim " " (remove-if-not #'letter-possible-p name))))
      (when (plusp (length name))
        (string-trim " " (subseq name 0 (min (length name) +name-length+)))))))

;;; Both, the host and the guests

(defclass party ()
  ((participants :initform nil :initarg :participants :accessor participants
                 :documentation "Everybody in the lobby, see game.lisp.")
   (session :initform nil :accessor session
            :documentation "The game, see session.lisp, or nil in the lobby.")
   (player :initform nil :accessor player
           :documentation "The player in front of the screen, as soon as there is a game.")
   (waiting-for :initform nil :accessor waiting-for
                :documentation "The name of the player, everybody has to wait for, or nil.")
   (notices :initform nil :accessor notices
            :documentation "List of (text time), what has happened recently.")
   (chat :initform nil :accessor chat
         :documentation "What the allies have said, the latest first: lists of a number, the id of
the player and the text.")
   (problem :initform nil :accessor problem
            :documentation "Why the party is over, as a text for the player, or nil."))
  (:documentation "Several people, who play together via network."))

(defgeneric attend (party)
  (:documentation "Do everything the others have sent. Never waits for them."))

(defgeneric leave-party (party)
  (:documentation "Tell the others, that the player leaves, and close all connections."))

(defgeneric own-index (party)
  (:documentation "Return, which one of the participants in the lobby is the player in front of
the screen, or nil, as long as this isn't known."))

(defgeneric rename-player (party name)
  (:documentation "Let the player in front of the screen have NAME in the lobby, or one like
it."))

(defun add-notice (party text)
  "Show TEXT to the player for a while."
  (setf (notices party)
        (append (last (current-notices party) 3)
                (list (list text (get-internal-real-time))))))

(defun current-notices (party)
  "Return the notices, that aren't too old yet."
  (remove-if (lambda (notice)
               (> (- (get-internal-real-time) (second notice))
                  (* +notice-seconds+ internal-time-units-per-second)))
             (notices party)))

;;; Talking to the allies. It has nothing to do with the world, so it isn't saved either.

(defparameter +chat-length+ 100
  "The highest number of letters, that can be said at once.")

(defparameter +chat-size+ 50
  "How many of the latest lines of the chat are kept.")

(defgeneric say (party text)
  (:documentation "Tell TEXT to all allies of the player in front of the screen."))

(defun clean-chat (text)
  "Return TEXT, as it may be shown to others, or nil, if nothing is left."
  (when (stringp text)
    (let ((text (string-trim " " (remove-if-not #'letter-possible-p text))))
      (when (plusp (length text))
        (subseq text 0 (min (length text) +chat-length+))))))

(defun note-chat (party id text)
  "Remember, that the player with ID has said TEXT."
  (let ((text (clean-chat text)))
    (when (and text (integerp id))
      (push (list (1+ (or (first (first (chat party))) 0)) id text) (chat party))
      (when (nthcdr +chat-size+ (chat party))
        (setf (chat party) (subseq (chat party) 0 +chat-size+))))))

(defun human-allies (party)
  "Return the other humans, who are allied with the player of PARTY, also the ones, for whom a computer
plays at the moment."
  (when (session party)
    (remove-if-not (lambda (other)
                     (and (human-p other)
                          (not (eq other (player party)))
                          (allied-p (player party) other)))
                   (players (world (session party))))))

(defun advance-party (party seconds)
  "Do everything the others have sent, and let the game go on after SECONDS."
  (attend party)
  (when (and (session party) (null (problem party)))
    (advance-session (session party) (if (waiting-for party)
                                         (waiting-seconds party seconds)
                                         seconds)))
  (attend-after-steps party))

(defgeneric waiting-seconds (party seconds)
  (:documentation "Return, how much of SECONDS counts, while everybody waits."))

(defgeneric attend-after-steps (party)
  (:documentation "Do, what is necessary after the world of PARTY has gone on."))

;;; The host

(defclass guest ()
  ((number :initarg :number :reader guest-number
           :documentation "The same as :GUEST of the participant.")
   (connection :initarg :connection :reader connection)
   (greeted-p :initform nil :accessor greeted-p
              :documentation "True, if it was accepted.")
   (player-id :initform nil :accessor player-id)
   (reached-step :initform 0 :accessor reached-step
                 :documentation "How far its world is.")
   (slow-since :initform nil :accessor slow-since
               :documentation "The time, since when the host waits for it, or nil."))
  (:documentation "What the host knows about somebody at another computer."))

(defclass host (party)
  ((listener :initarg :listener :reader listener)
   (port :initarg :port :reader port)
   (id :initform (random-seed) :reader id
       :documentation "A number, by which searching guests know, that it is the same host.")
   (listening-p :initform t :accessor listening-p)
   (lock :initform (bt2:make-lock :name "host") :reader lock)
   (arrivals :initform nil :accessor arrivals
             :documentation "New connections, that aren't guests yet.")
   (guests :initform nil :accessor guests)
   (last-number :initform 0 :accessor last-number)
   (saved-game :initform nil :accessor saved-game
               :documentation "The game, that will be played on: list of its world, the player of
the host and the state of the view. Nil, if it will be a new one."))
  (:documentation "The party of the host."))

(defun open-party (participants &optional (port +port+))
  "Return a new party with PARTICIPANTS, that others can join. If PORT is 0, any free one is
used. An error is signalled, if it isn't possible."
  (let* ((listener (usocket:socket-listen "0.0.0.0" port :reuse-address t
                                                         :element-type '(unsigned-byte 8)))
         (host (make-instance 'host :participants participants
                                    :listener listener
                                    :port (usocket:get-local-port listener))))
    (in-thread ("listening")
      (unwind-protect (listen-for-guests host)
        (ignore-errors (usocket:socket-close listener))))
    (in-thread ("answering")
      (answer-searches host))
    host))

(defun listen-for-guests (host)
  "Accept connections, until the party is over. A thread does it."
  (loop while (listening-p host)
        do
           (when (usocket:wait-for-input (listener host) :timeout 0.3 :ready-only t)
             (handler-case
                 (let* ((socket (usocket:socket-accept (listener host)
                                                       :element-type '(unsigned-byte 8)))
                        (connection (make-instance 'connection
                                                   :socket socket
                                                   :limit +message-limit+)))
                   (if (bt2:with-lock-held ((lock host))
                         ;; maybe the host has left meanwhile
                         (when (and (listening-p host) (< (length (arrivals host)) 20))
                           (push connection (arrivals host))))
                       (start-connection connection)
                       (usocket:socket-close socket)))
               ;; somebody has changed his mind already
               (error () nil)))))

(defun greeted-guests (host)
  "Return all guests, that were accepted."
  (remove-if-not #'greeted-p (guests host)))

(defun tell-guests (host message &optional (guests (greeted-guests host)))
  "Send MESSAGE to GUESTS."
  (when guests
    (let ((text (data-to-text message)))
      (dolist (guest guests)
        (send-text (connection guest) text)))))

(defun tell-lobby (host)
  "Tell all guests, who takes part."
  (dolist (guest (greeted-guests host))
    (send-message (connection guest)
                  (list :lobby (participants host)
                        (guest-index (participants host) (guest-number guest))))))

(defun change-participants (host participants)
  "Let PARTICIPANTS be the new ones in the lobby of HOST, and tell the guests."
  (unless (equal participants (participants host))
    (setf (participants host) participants)
    (tell-lobby host)))

(defun announce (host text)
  "Show TEXT to everybody."
  (add-notice host text)
  (tell-guests host (list :notice text)))

(defun refuse (guest reason)
  "Tell GUEST the REASON, why it can't join."
  (send-message (connection guest) (list :refused reason))
  (close-connection (connection guest) :closing))

(defun send-world (host guest)
  "Send the whole state of the game to GUEST."
  (let ((world (world (session host))))
    (setf (reached-step guest) (step-number world)
          (slow-since guest) nil)
    (send-message (connection guest)
                  (list :start (player-id guest) (game-data world (player host))
                        (paused-by (session host))))))

(defun offer-saved-game (host world player &optional state)
  "Let the ones in the lobby of HOST play on in WORLD, a saved game. PLAYER has saved it, STATE is
the one of the view. The host is the human with the same name as before, or else PLAYER. All guests
need the name of another human in it."
  (let* ((name (getf (nth (own-index host) (participants host)) :name))
         (own (or (find-if (lambda (other)
                             (and (human-player-p world other)
                                  (string-equal (name other) name)))
                           (players world))
                  player))
         (before (participants host))
         (participants (saved-participants world own)))
    (dolist (guest (greeted-guests host))
      (let* ((number (guest-number guest))
             (name (getf (nth (guest-index before number) before) :name))
             (changed (take-place participants number name)))
        (cond
          (changed
           (setf participants changed))
          (t
           (setf (greeted-p guest) nil)
           (refuse guest :saved)))))
    (setf (saved-game host) (list world own (when (eq own player) state)))
    (change-participants host participants)))

(defun missing-player (host name)
  "Return the player with NAME, a human, who isn't connected at the moment, or nil."
  (find-if (lambda (player)
             (and (human-p player)
                  (not (eq player (player host)))
                  (string-equal (name player) name)
                  (not (find (id player) (guests host) :key #'player-id))))
           (players (world (session host)))))

(defun greet (host guest version rules name)
  "Let GUEST join, if it is possible."
  (let* ((name (clean-name name))
         (missing (and name (session host) (missing-player host name)))
         (participants (and name (null (session host))
                            (funcall (if (saved-game host) #'take-place #'add-guest)
                                     (participants host) (guest-number guest) name))))
    (cond
      ((not (equal version +version+)) (refuse guest :version))
      ((not (eql rules (rules-checksum))) (refuse guest :rules))
      ((null name) (refuse guest :name))
      (missing
       (setf (player-id guest) (id missing)
             (greeted-p guest) t)
       (replace-by-computer (session host) missing nil)
       (send-world host guest)
       (announce host (format nil "~A is back" (name missing))))
      ((session host) (refuse guest :running))
      (participants
       (setf (greeted-p guest) t)
       (change-participants host participants))
      ((saved-game host) (refuse guest :saved))
      (t (refuse guest :full)))))

(defun change-guest (host guest function value)
  "Change the participant of GUEST in the lobby with FUNCTION, f.e. CHANGE-COLOR."
  (let ((index (guest-index (participants host) (guest-number guest))))
    (when (and index (null (session host)) (null (saved-game host)))
      (change-participants host (funcall function (participants host) index value)))))

(defun rename-participant (participants index name)
  "Return PARTICIPANTS, in which the one at INDEX has NAME or one like it."
  (let ((others (append (subseq participants 0 index)
                        (nthcdr (1+ index) participants))))
    (change-participant participants index :name (unique-name others name))))

(defmethod own-index ((host host))
  (host-index (participants host)))

(defmethod rename-player ((host host) name)
  (let ((name (clean-name name)))
    (when (and name (null (saved-game host)))
      (change-participants host (rename-participant (participants host) 0 name)))))

(defun own-address ()
  "Return the address of this computer in its network as text, or nil, if there is none."
  (ignore-errors
   ;; nothing is sent: the system only chooses, from where it would be. The address is one
   ;; reserved for examples.
   (let ((socket (usocket:socket-connect "192.0.2.1" 9 :protocol :datagram)))
     (unwind-protect
          (let ((address (usocket:host-to-hostname (usocket:get-local-address socket))))
            (unless (member address '("0.0.0.0" "127.0.0.1") :test #'string=)
              address))
       (usocket:socket-close socket)))))

(defun pass-on (host speaker text)
  "Tell TEXT of the player SPEAKER to all its allies, also to itself, and to nobody else."
  (when (allied-p speaker (player host))
    (note-chat host (id speaker) text))
  (tell-guests host (list :chat (id speaker) text)
               (remove-if-not (lambda (guest)
                                (let ((player (find (player-id guest)
                                                    (players (world (session host)))
                                                    :key #'id)))
                                  (and player (allied-p speaker player))))
                              (greeted-guests host))))

(defmethod say ((host host) text)
  (let ((text (clean-chat text)))
    (when (and text (session host))
      (pass-on host (player host) text))))

(defun do-guest-message (host guest message)
  "Do, what GUEST wants with MESSAGE. An error is signalled, if it is nonsense."
  (let* ((session (session host))
         (player (and session (find (player-id guest) (players (world session))
                                    :key #'id))))
    (destructuring-bind (name . arguments) message
      (cond
        ((not (greeted-p guest))
         (if (eq name :hello)
             (destructuring-bind (version rules name) arguments
               (greet host guest version rules name))
             (error "It doesn't greet.")))
        (t
         (ecase name
           (:name (let ((name (clean-name (first arguments))))
                    (when name
                      (change-guest host guest #'rename-participant name))))
           (:color (when (member (first arguments) +player-colors+ :test #'equal)
                     (change-guest host guest #'change-color (first arguments))))
           (:order (when player
                     (submit-order session player (first arguments))))
           (:pause (when player
                     (submit-pause session player (first arguments))))
           (:chat (let ((text (clean-chat (first arguments))))
                    (when (and player text)
                      (pass-on host player text))))
           (:reached (let ((step (first arguments)))
                       (check-type step integer)
                       (setf (reached-step guest)
                             (max (reached-step guest)
                                  (min step (if session
                                                (step-number (world session))
                                                0))))))
           (:different (when player
                         (log-text (format nil "The world of ~A is different at step ~A."
                                           (name player) (first arguments)))
                         (send-world host guest)))
           (:bye (close-connection (connection guest)))))))))

(defun drop-guest (host guest)
  "Forget GUEST, whose connection is closed. In a game, a computer plays on."
  (close-connection (connection guest))
  (setf (guests host) (remove guest (guests host)))
  (when (greeted-p guest)
    (when (failure (connection guest))
      (log-text (format nil "A guest is lost: ~A" (failure (connection guest)))))
    (cond
      ((session host)
       (let ((player (find (player-id guest) (players (world (session host)))
                           :key #'id)))
         (replace-by-computer (session host) player t)
         ;; nobody else could let the game go on
         (when (eql (paused-by (session host)) (id player))
           (submit-pause (session host) player nil))
         (announce host (format nil "~A has left, a computer plays on" (name player)))))
      (t
       (change-participants host (funcall (if (saved-game host) #'leave-place #'remove-guest)
                                          (participants host) (guest-number guest)))))))

(defmethod attend ((host host))
  (dolist (connection (bt2:with-lock-held ((lock host))
                        (prog1 (reverse (arrivals host))
                          (setf (arrivals host) nil))))
    (setf (guests host)
          (append (guests host)
                  (list (make-instance 'guest :number (incf (last-number host))
                                              :connection connection)))))
  (dolist (guest (guests host))
    (handler-case
        (dolist (message (take-messages (connection guest)))
          (do-guest-message host guest message))
      (error () (close-connection (connection guest))))
    (when (or (not (open-p (connection guest)))
              (> (silent-seconds (connection guest)) +silence-seconds+))
      (unless (eq (state (connection guest)) :closing)
        (drop-guest host guest)))))

(defun find-slow-guest (host)
  "Return the guest, everybody has to wait for, or nil. If it takes too long, it is dropped."
  (let ((step (step-number (world (session host))))
        (now (get-internal-real-time)))
    (dolist (guest (greeted-guests host))
      (setf (slow-since guest)
            (when (> (* (- step (reached-step guest)) +seconds-per-step+) +host-patience+)
              (or (slow-since guest) now)))
      (when (and (slow-since guest)
                 (> (- now (slow-since guest))
                    (* +guest-timeout+ internal-time-units-per-second)))
        (drop-guest host guest)))
    (find-if #'slow-since (greeted-guests host))))

(defmethod waiting-seconds ((host host) seconds)
  (declare (ignore seconds))
  0)

(defmethod attend-after-steps ((host host))
  (when (session host)
    (let* ((guest (find-slow-guest host))
           (name (when guest
                   (name (find (player-id guest) (players (world (session host)))
                               :key #'id)))))
      (unless (equal name (waiting-for host))
        (setf (waiting-for host) name)
        (tell-guests host (list :waiting name))))))

(defun host-world (host world player)
  "Let everybody play in WORLD, PLAYER is in front of the screen of HOST. For everybody, who
isn't there, a computer plays, until the player with this name joins."
  (setf (player host) player
        (session host) (make-instance 'host-session
                                      :world world
                                      :sender (lambda (message)
                                                (tell-guests host message))))
  ;; also PLAYER: maybe somebody else is the host, when the game is continued some day
  (dolist (player (players world))
    (unless (find player (computers world) :key #'player)
      (setf (human-p player) t)))
  (let ((present (cons (id player) (remove nil (mapcar #'player-id (guests host))))))
    ;; maybe a computer has played for somebody, when the game was saved
    (dolist (id present)
      (set-computer world id nil))
    (let-computers-play world player present))
  (dolist (guest (greeted-guests host))
    (send-world host guest))
  world)

(defun start-party (host)
  "Start the game with everybody in the lobby, or play on in the saved one. Return the world."
  (let* ((participants (participants host))
         (saved-game (saved-game host))
         (world (if saved-game
                    (first saved-game)
                    (start-game participants))))
    (dolist (guest (greeted-guests host))
      (setf (player-id guest)
            (id (nth (guest-index participants (guest-number guest)) (players world)))))
    (host-world host world (if saved-game
                               (second saved-game)
                               (first (players world))))))

(defmethod leave-party ((host host))
  (dolist (connection (bt2:with-lock-held ((lock host))
                        (setf (listening-p host) nil)
                        (prog1 (arrivals host)
                          (setf (arrivals host) nil))))
    ;; nobody has greeted them yet
    (close-connection connection))
  (dolist (guest (guests host))
    (send-message (connection guest) '(:bye))
    (close-connection (connection guest) :closing))
  (setf (guests host) nil))

;;; The guests

(defclass visit (party)
  ((connection :initarg :connection :reader connection)
   (index :initform nil :accessor index
          :documentation "Which one of the participants the player is.")
   (told-step :initform 0 :accessor told-step
              :documentation "The last step told to the host."))
  (:documentation "The party of a guest."))

(defmethod own-index ((visit visit))
  (index visit))

(defmethod rename-player ((visit visit) name)
  ;; the host decides, and tells everybody
  (when (clean-name name)
    (send-message (connection visit) (list :name name))))

(defmethod say ((visit visit) text)
  ;; the host sends it to everybody, also back to this one
  (let ((text (clean-chat text)))
    (when (and text (session visit))
      (send-message (connection visit) (list :chat text)))))

(defun split-address (text)
  "Return the host and the port in TEXT, f.e. 10.0.0.5 or somewhere.net:4000, or nil."
  (let* ((text (string-trim " " text))
         (colon (position #\: text))
         (host (subseq text 0 colon))
         (port (if colon
                   (ignore-errors (parse-integer text :start (1+ colon)))
                   +port+)))
    (when (and (plusp (length host))
               (every (lambda (letter) (or (alphanumericp letter) (find letter ".-_")))
                      host)
               port (< 0 port 65536))
      (values host port))))

(defun saved-words ()
  "Return all keywords, that a saved world contains in addition to the ones in the source:
the names of classes and slots. Without calling it once, they don't exist yet, and TEXT-TO-DATA
would refuse them."
  (append (loop for class in +saved-classes+
                collect (intern (symbol-name class) :keyword))
          (loop for class in (append '(world player actor building) +saved-classes+)
                append (mapcar #'slot-key (saved-slots class)))))

(defun join-party (address name)
  "Return the party at ADDRESS, see SPLIT-ADDRESS, for the player with NAME. It returns at
once: later there is a PROBLEM, or the lobby, or the game."
  (saved-words)
  (multiple-value-bind (host port) (split-address address)
    (let ((visit (make-instance 'visit :connection (when host (connect host port)))))
      (if host
          (send-message (connection visit)
                        (list :hello +version+ (rules-checksum) name))
          (setf (problem visit) "This is no address"))
      visit)))

(defun refusal-text (reason)
  "Return the text for the REASON, why the host doesn't let anybody join."
  (case reason
    (:version "The host has another version of the game")
    (:rules "The host has changed the rules of the game")
    (:full "There is no place left")
    (:running "The game has already started. To return, use the same name as before")
    (:name "Please enter a name")
    (:saved "This is a saved game, you need the same name as in it")
    (t "The host doesn't allow it")))

(defun do-host-message (visit message)
  "Do, what the host wants with MESSAGE."
  (destructuring-bind (name . arguments) message
    (case name
      (:refused (setf (problem visit) (refusal-text (first arguments))))
      (:lobby (setf (participants visit) (first arguments)
                    (index visit) (second arguments)))
      (:start (destructuring-bind (id data paused-by) arguments
                (let ((world (restore-game data)))
                  (setf (session visit)
                        (make-instance 'guest-session
                                       :world world
                                       :sender (lambda (message)
                                                 (send-message (connection visit) message)))
                        (paused-by (session visit)) paused-by
                        (told-step visit) (step-number world)
                        (player visit) (find id (players world) :key #'id)))))
      (:notice (add-notice visit (first arguments)))
      (:chat (note-chat visit (first arguments) (second arguments)))
      (:waiting (setf (waiting-for visit) (first arguments)))
      (:bye (setf (problem visit) "The host has ended the game"))
      (t (when (session visit)
           (receive-message (session visit) message))))))

(defmethod attend ((visit visit))
  (unless (problem visit)
    (let ((connection (connection visit)))
      (handler-case
          (loop for message in (take-messages connection)
                until (problem visit)
                do
                   (do-host-message visit message))
        (error (condition)
          (log-error condition (log-file))
          (setf (problem visit) "The host has sent something, that can't be understood")))
      (when (and (null (problem visit))
                 (or (not (open-p connection))
                     (> (silent-seconds connection) +silence-seconds+)))
        (setf (problem visit)
              (if (or (session visit) (participants visit))
                  "The connection to the host is lost"
                  "Nobody can be reached there"))
        (log-text (format nil "~A: ~@[~A~]" (problem visit) (failure connection))))
      (when (problem visit)
        (close-connection connection :closing)))))

(defmethod waiting-seconds ((visit visit) seconds)
  ;; maybe they are waiting for this one
  seconds)

(defmethod attend-after-steps ((visit visit))
  (let ((session (session visit)))
    (when (and session (null (problem visit)))
      (let ((step (step-number (world session))))
        (when (or (>= (- step (told-step visit)) 5)
                  (and (> step (told-step visit)) (= step (host-step session))))
          (setf (told-step visit) step)
          (send-message (connection visit) (list :reached step))))
      (when (and (different-p session) (not (repair-asked-p session)))
        (setf (repair-asked-p session) t)
        (log-text (format nil "The world is different from the one of the host at step ~D."
                          (step-number (world session))))
        (send-message (connection visit)
                      (list :different (step-number (world session))))))))

(defmethod leave-party ((visit visit))
  (when (connection visit)
    (send-message (connection visit) '(:bye))
    (close-connection (connection visit) :closing)))

;;; Finding games in the local network: whoever is searching calls to everybody, and all
;;; hosts answer.

(defparameter +search-seconds+ 1.5
  "How often somebody calls for hosts.")

(defun send-datagram (socket data host port)
  "Send DATA, plain data, with the UDP-SOCKET to PORT of HOST."
  (let ((bytes (babel:string-to-octets (data-to-text data) :encoding :utf-8)))
    (ignore-errors
     (usocket:socket-send socket bytes (length bytes) :host host :port port))))

(defun receive-datagram (socket seconds)
  "Return the plain data received at the UDP-SOCKET, its address and port, or nil, if there is
none within SECONDS or if it is nonsense."
  (ignore-errors
   (when (usocket:wait-for-input socket :timeout seconds :ready-only t)
     (multiple-value-bind (bytes length address port)
         (usocket:socket-receive socket nil 2000)
       (values (text-to-data (babel:octets-to-string bytes :end length :encoding :utf-8))
               address port)))))

(defun open-datagrams (port)
  "Return a socket for UDP at PORT, 0 is any one."
  (usocket:socket-connect nil nil :protocol :datagram :element-type '(unsigned-byte 8)
                                  :local-host "0.0.0.0" :local-port port))

(defun answer-searches (host)
  "Tell everybody, who is searching, about HOST, until the party is over. A thread does it."
  (let ((socket (open-datagrams (port host))))
    (unwind-protect
         (loop while (listening-p host)
               do
                  (multiple-value-bind (data address port) (receive-datagram socket 0.3)
                    (when (equal data '(:the-world :search))
                      (send-datagram socket
                                     (list :the-world :game +version+
                                           (getf (nth (own-index host) (participants host))
                                                 :name)
                                           (count-if-not (lambda (participant)
                                                           (getf participant :absent))
                                                         (humans (participants host)))
                                           (and (session host) t)
                                           (port host)
                                           (id host))
                                     address port))))
      (usocket:socket-close socket))))

(defclass game-search ()
  ((active-p :initform t :accessor active-p)
   (port :initarg :port :reader port)
   (found :initform nil :accessor found
          :documentation "List of (address name humans running-p version id time)."))
  (:documentation "A search for games in the local network."))

(defun search-games (&optional (port +port+))
  "Return a new search for hosts at PORT. It goes on until STOP-SEARCH."
  (let ((search (make-instance 'game-search :port port)))
    (in-thread ("searching")
      (let ((socket (open-datagrams 0)))
        (unwind-protect
             (progn
               (setf (usocket:socket-option socket :broadcast) t)
               (loop with called-at = nil
                     while (active-p search)
                     do
                        (when (or (null called-at)
                                  (> (- (get-internal-real-time) called-at)
                                     (* +search-seconds+ internal-time-units-per-second)))
                          (setf called-at (get-internal-real-time))
                          ;; not every system sends the first one to itself
                          (dolist (host '("255.255.255.255" "127.0.0.1"))
                            (send-datagram socket '(:the-world :search) host port)))
                        (multiple-value-bind (data address) (receive-datagram socket 0.2)
                          (when data
                            (note-game search data address)))))
          (usocket:socket-close socket))))
    search))

(defun note-game (search data address)
  "Remember the game described by DATA, that somebody at ADDRESS has sent."
  (ignore-errors
   ;; other versions may tell more
   (destructuring-bind (world game version name humans running-p port id &rest more) data
     (declare (ignore more))
     (when (and (eq world :the-world) (eq game :game) (stringp version) (integerp humans)
                (clean-name name) (typep port '(integer 1 65535)) (integerp id))
       (let* ((host (usocket:host-to-hostname address))
              (address (if (= port +port+) host (format nil "~A:~D" host port)))
              (entry (list address (clean-name name) humans (and running-p t) version id
                           (get-internal-real-time))))
         (setf (found search)
               (sort (cons entry (remove address (found search)
                                         :key #'first :test #'string=))
                     #'string< :key #'first)))))))

(defun found-games (search)
  "Return the games of SEARCH, that have answered recently, as list of (address name humans
running-p version). A host at several addresses is only there once, with the one others can use as
well."
  (let ((now (get-internal-real-time))
        (games nil))
    (dolist (entry (found search))
      (destructuring-bind (address name humans running-p version id time) entry
        (when (< (- now time) (* 3 +search-seconds+ internal-time-units-per-second))
          (let ((same (assoc id games)))
            (cond
              ((null same)
               (push (list id address name humans running-p version) games))
              ((eql 0 (search "127." (second same)))
               (setf (second same) address)))))))
    (mapcar #'rest (reverse games))))

(defun stop-search (search)
  "End SEARCH."
  (setf (active-p search) nil))
