;;; Playing via network. Host and guests are in one process, but the connections are real.

(in-package :the-world-tests)

(define-test network)

(define-test plain-data
  :parent network
  (dolist (data '((:step 12) (:order (:move (1 2) (3 4))) (nil t "a \"b\" \\ (c) #." -5)
                  (1.5 -2.5e-7 1.0e10 0.1d0) ()))
    (is equal data (text-to-data (data-to-text data))))
  (is equal '("Jörg") (text-to-data (data-to-text '("Jörg"))))
  (dolist (text '("#.(quit)" "(#.(quit))" "(a b)" "(:never-heard-of-this)" "(cl:car)"
                  "'(1)" "(1 . 2)" "(1 2" "1)" "(\"abc)" "|a|" "`(1)" "(1 ;)"
                  "(1d999999999)" "(1.0e999)" "#1=(#1#)" "#(1 2)" "(\\a)" "(1/0)" ":"
                  "(12345678901234567890123456789012345678901234567890)" ""))
    (fail (text-to-data text) 'error "~S" text))
  (false (find-symbol "NEVER-HEARD-OF-THIS" :keyword) "It isn't created")
  (flet ((nested (depth)
           (concatenate 'string (make-string depth :initial-element #\()
                        (make-string depth :initial-element #\)))))
    (true (plain-text-p (nested 20)))
    (false (plain-text-p (nested 1000)) "Too deep")))

(define-test words-of-saved-worlds
  :parent network
  ;; a guest only knows the words, that are in the source or in SAVED-WORDS
  (let ((words (the-world::saved-words))
        (used nil))
    (labels ((collect (data)
               (loop for (key value) on data by #'cddr
                     do
                        (pushnew key used)
                        (when (and (consp value) (consp (first value))
                                   (eq (first (first value)) :object))
                          (dolist (object value)
                            (pushnew (second object) used)
                            (collect (cddr object)))))))
      (let* ((world (start-game (default-participants 1) 3))
             (data (progn (advance world 100)
                          (cddr (the-world::game-data world (anna world))))))
        (dolist (part '(:players :actors :buildings))
          (mapc #'collect (getf data part)))
        (collect (getf data :world))))
    (true (> (length used) 20))
    (is equal '() (set-difference used words))))

(define-test valid-orders
  :parent network
  (let ((world (draw-world "....")))
    (dolist (order '((:move (1) (0 0)) (:attack (1 2) 7) (:attack (1) (2 0) :sword)
                     (:search (1) (0 0)) (:search (1) (0 0) (3 0)) (:train (0 0) :orc)
                     (:build (1) :farm (1 0)) (:board (1) 2) (:unload (1))))
      (true (order-valid-p world order) "~S" order))
    (dolist (order '((:move (1) (0 9)) (:move 1 (0 0)) (:move (1)) (:move (1) (0 0) 5)
                     (:move ("a") (0 0)) (:move (1) (0 0 0)) (:move (1) (-1 0)) (:move)
                     (:place-actor :elf (0 0)) (:change-tile :hills (0 0)) (:dance) 5 nil
                     ("move" (1) (0 0)) (:train (0 0) "orc") (:search (1) (0 0) (999 0))))
      (false (order-valid-p world order) "~S" order)))
  (is equal '()
      (set-exclusive-or
       (mapcar #'first +shared-orders+)
       (loop for method in (sb-mop:generic-function-methods #'the-world::perform-order)
             for name = (third (sb-mop:method-specializers method))
             when (typep name 'sb-mop:eql-specializer)
               unless (member (sb-mop:eql-specializer-object name)
                              '(:place-actor :change-tile))
                 collect (sb-mop:eql-specializer-object name)))
      "All orders are possible, except the ones for testing"))

(define-test rules
  :parent network
  (let ((before (rules-checksum)))
    (is = before (rules-checksum))
    (let ((the-world::+healing-rate+ 5))
      (isnt = before (rules-checksum))))
  ;; everything in the files of the model has to be there, or to be known as harmless
  (is equal '()
      (set-difference
       (loop for name in '("resources" "map" "players" "actors" "the-world" "movement"
                           "exploring" "buildings" "attacks" "tasks" "ships" "geography"
                           "economy" "trade" "computer" "computer-ships" "styles"
                           "tactics")
             append (with-open-file (in (asdf:component-pathname
                                         (asdf:find-component :the-world name)))
                      (loop with *package* = (find-package :the-world)
                            for form = (read in nil in)
                            until (eq form in)
                            when (and (consp form) (eq (first form) 'defparameter))
                              collect (second form))))
       (append +rules+
               '(the-world::+highest-feet+ the-world::+deepest-feet+
                 the-world::+unknown-tile+ the-world::+player-colors+
                 the-world::+start-needs+ the-world::+start-distance+ +island-size+
                 the-world::+max-steps+ the-world::+last-world+ the-world::+circles+)))
      "Decide for a new variable, if it has to be the same on all computers"))

(define-test guests-in-the-lobby
  :parent network
  (let* ((two (default-participants))
         (three (add-guest two 1 "Eva"))
         (four (add-guest three 2 "eva")))
    (is equal '("Player" "Eva" "Computer 1") (mapcar #'name-of three))
    (is equal '("Player" "Eva" "eva 2" "Computer 1") (mapcar #'name-of four))
    (is = 4 (length (remove-duplicates (colors four) :test #'equal)))
    (is equal three (remove-guest four 2))
    (is equal two (remove-guest three 1))
    (is equal '("Player" "Eva") (mapcar #'name-of (change-number three 0)))
    (is equal '("Player" "Computer 1")
        (mapcar #'name-of (remove-guest (change-number three 0) 1))
        "Somebody has to be there")
    (is = 6 (length (change-number three 100)))
    (is = 6 (length (add-guest (change-number two 5) 1 "Eva")) "A computer leaves")
    (let ((all two))
      (loop for number from 1 to 5
            do
               (setf all (add-guest all number "Eva")))
      (is = 6 (length all))
      (false (find-if (lambda (one) (getf one :computer)) all))
      (is eq nil (add-guest all 6 "Eva")))
    (is eq :own (getf (second (switch-faction three 1)) :faction))))

(defun name-of (participant)
  "Return the name of PARTICIPANT."
  (getf participant :name))

(define-test addresses
  :parent network
  (flet ((parts (text) (multiple-value-list (split-address text))))
    (is equal (list "10.0.0.5" the-world::+port+) (parts " 10.0.0.5 "))
    (is equal '("somewhere.net" 4000) (parts "somewhere.net:4000"))
    (dolist (text '("" ":4000" "a b" "a:b" "a:99999" "a/b"))
      (is equal '(nil) (parts text)))))

;;; Parties

(defun wait-until (function parties &optional (seconds 10))
  "Let time pass for PARTIES, until FUNCTION returns true. Return this, or nil after
SECONDS."
  (loop with the-world::+log-name+ = "the-world/tests.log" ; not the one of the player
        with end = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        for result = (funcall function)
        until (or result (> (get-internal-real-time) end))
        do
           (dolist (party parties)
             (advance-party party 0.02))
           (sleep 0.002)
        finally
           (return result)))

(defmacro until ((&rest parties) form)
  "Test, that FORM becomes true, while time passes for PARTIES."
  `(true (wait-until (lambda () ,form) (list ,@parties)) "~S" ',form))

(defun quiet-port ()
  "Return a port, that is free for TCP and UDP. With 0 for any port, it may be used for UDP. It is one
of those, that systems don't give to programs by themselves."
  (loop for port = (+ 20000 (random 10000 (make-random-state t)))
        until (ignore-errors
               (usocket:socket-close (usocket:socket-listen "0.0.0.0" port))
               (usocket:socket-close (the-world::open-datagrams port))
               t)
        finally
           (return port)))

(defmacro with-party ((host address &key (computers 1) (port 0)) &body body)
  "Evaluate BODY, while HOST is an open party at ADDRESS."
  `(let* ((,host (open-party (default-participants ,computers) ,port))
          (,address (format nil "127.0.0.1:~D" (the-world::port ,host))))
     (declare (ignorable ,address))
     (unwind-protect (progn ,@body)
       (leave-party ,host))))

(defun session-world (party)
  "Return the world of PARTY."
  (world (the-world::session party)))

(defun same-worlds-p (host guest)
  "Return true, if both have reached the same step and the same state."
  (and (the-world::session guest)
       (= (step-number (session-world host)) (step-number (session-world guest)))
       (= (world-checksum (session-world host)) (world-checksum (session-world guest)))))

(defun open-neighbour (world actor)
  "Return the coords of a tile beside ACTOR, that it can enter. The map is another one each
time, so there may be water on one side."
  (loop for step in '((1 0) (-1 0) (0 1) (0 -1))
        for place = (mapcar #'+ (coords actor) step)
        for tile = (get-tile (playfield world) place)
        when (and tile (the-world::can-enter-p actor tile))
          return place))

(define-test play-with-guests
  :parent network
  (with-party (host address :computers 2)
    (let ((eva (join-party address "Eva"))
          (ben (join-party address "Ben")))
      (until (host eva ben) (and (= 5 (length (participants eva)))
                                 (equal (participants eva) (participants ben))))
      (is equal (participants host) (participants eva))
      (let ((index (the-world::index eva)))
        (is string= "Eva" (name-of (nth index (participants eva))))
        ;; changes in the lobby
        (the-world::send-message (connection eva) '(:name "Ben"))
        (the-world::send-message (connection eva) '(:color (0 140 255)))
        (until (host eva ben)
               (equal '("Ben 2" (0 140 255))
                      (let ((eva (nth index (participants ben))))
                        (list (name-of eva) (getf eva :color))))))
      (start-party host)
      (until (host eva ben) (and (the-world::session eva) (the-world::session ben)))
      (is string= "Ben 2" (the-world::name (the-world::player eva)))
      (is = 2 (length (computers (session-world eva))))
      ;; an order of a guest arrives everywhere
      (let* ((player (the-world::player eva))
             (farmer (first (the-world::player-actors (session-world eva) player)))
             (start (coords farmer)))
        (submit-order (the-world::session eva) player
                      (list :move (list (id farmer))
                            (open-neighbour (session-world eva) farmer)))
        (until (host eva ben)
               (loop for party in (list host eva ben)
                     for copy = (find-actor (session-world party) (id farmer))
                     always (or (way copy) (not (equal start (coords copy)))))))
      ;; everybody may pause
      (submit-pause (the-world::session ben) (the-world::player ben) t)
      (until (host eva ben) (and (paused-by (the-world::session host))
                                 (paused-by (the-world::session eva))))
      (is = (id (the-world::player ben)) (paused-by (the-world::session eva)))
      (until (host eva ben) (and (same-worlds-p host eva) (same-worlds-p host ben)))
      (let ((step (step-number (session-world host))))
        (loop repeat 20 do (advance-party host 0.1))
        (is = step (step-number (session-world host)) "The time stands still"))
      (submit-pause (the-world::session host) (the-world::player host) nil)
      (until (host eva ben) (> (step-number (session-world ben)) 200))
      (false (different-p (the-world::session eva)))
      ;; the host leaves
      (leave-party host)
      (until (eva ben) (and (problem eva) (problem ben))))))

(define-test leaving-and-returning
  :parent network
  (with-party (host address)
    (let ((eva (join-party address "Eva"))
          (ben (join-party address "Ben")))
      (until (host eva ben) (= 4 (length (participants eva))))
      (start-party host)
      (until (host eva ben) (and (the-world::session eva) (the-world::session ben)
                                 (> (step-number (session-world host)) 40)))
      (let ((id (id (the-world::player eva))))
        (leave-party eva)
        (until (host ben) (= 2 (length (computers (session-world ben)))))
        (true (notices ben) "Ben is told")
        ;; only with the same name
        (let ((stranger (join-party address "Zoe")))
          (until (host ben stranger) (problem stranger)))
        (let ((eva (join-party address "eva")))
          (until (host ben eva) (the-world::session eva))
          (is = id (id (the-world::player eva)))
          (until (host ben eva) (= 1 (length (computers (session-world ben)))))
          (submit-pause (the-world::session host) (the-world::player host) t)
          (until (host ben eva) (and (same-worlds-p host eva) (same-worlds-p host ben)))
          ;; whoever has paused and is lost doesn't stop everybody forever
          (submit-pause (the-world::session eva) (the-world::player eva) t)
          (until (host ben eva) (eql id (paused-by (the-world::session host))))
          (the-world::close-connection (connection eva))
          (until (host ben) (null (paused-by (the-world::session host)))))
        (leave-party ben)))))

(define-test repaired-world
  :parent network
  (with-party (host address)
    (let ((eva (join-party address "Eva"))
          (+check-seconds+ 0.5))
      (until (host eva) (participants eva))
      (start-party host)
      (until (host eva) (the-world::session eva))
      (let ((session (the-world::session eva)))
        (incf (resource (first (players (session-world eva))) :wood))
        (until (host eva) (not (eq session (the-world::session eva))))
        (submit-pause (the-world::session host) (the-world::player host) t)
        (until (host eva) (same-worlds-p host eva)))
      (leave-party eva))))

(define-test waiting-for-somebody
  :parent network
  (with-party (host address)
    (let ((eva (join-party address "Eva"))
          (the-world::+guest-timeout+ 0.5))
      (until (host eva) (participants eva))
      (start-party host)
      (until (host eva) (> (step-number (session-world host)) 20))
      ;; the window of Eva hangs
      (until (host) (equal "Eva" (waiting-for host)))
      (let ((step (step-number (session-world host))))
        (advance-party host 0.5)
        (is = step (step-number (session-world host)) "Time stands still"))
      (until (host) (null (guests host)))
      (is = 2 (length (computers (session-world host))) "But not forever")
      (until (host) (> (step-number (session-world host)) 100)))))

(define-test continue-a-shared-game
  :parent network
  (let ((saved nil))
    (with-party (host address)
      (let ((eva (join-party address "Eva")))
        (until (host eva) (participants eva))
        (start-party host)
        (until (host eva) (and (the-world::session eva)
                               (> (step-number (session-world eva)) 20)))
        (uiop:with-temporary-file (:pathname file)
          ;; Eva has saved it, and is the host the next time
          (save-game (session-world eva) (the-world::player eva) file nil)
          (setf saved (multiple-value-list (load-game file))))
        (leave-party eva)))
    (with-party (host address)
      (the-world::host-world host (first saved) (second saved))
      (is = 2 (length (computers (session-world host))) "One plays for the missing one")
      (let ((other (join-party address "Player")))
        (until (host other) (the-world::session other))
        (is = 1 (length (computers (session-world host))))
        (is = 1 (id (the-world::player other)))
        (leave-party other)))))

(define-test refused
  :parent network
  (with-party (host address)
    (let ((old (let ((+version+ "0.0"))
                 (join-party address "Eva")))
          (cheat (let ((the-world::+healing-rate+ 99))
                   (join-party address "Eva")))
          (nameless (join-party address "  ")))
      (until (host old cheat nameless)
             (and (problem old) (problem cheat) (problem nameless)))
      (true (search "version" (problem old)))
      (true (search "rules" (problem cheat)))
      (is = 2 (length (participants host)))))
  (true (problem (join-party "no address" "Eva")))
  (let ((nobody (join-party "127.0.0.1:1" "Eva")))
    (until (nobody) (problem nobody))))

(define-test many-connections
  :parent network
  (with-party (host address)
    ;; the ones before must not disturb the next one
    (loop repeat 15
          do
             (let ((old (let ((+version+ "0.0"))
                          (join-party address "Old")))
                   (eva (join-party address "Eva")))
               (until (host old eva) (and (problem old) (participants eva)))
               (leave-party eva)
               (until (host) (null (guests host)))))))

(define-test nonsense-from-the-network
  :parent network
  (with-party (host address)
    (dolist (bytes '((0 0 0 3 40 35 46) (255 255 255 255 1) (0 0 0 5 40 58 97 98 41)
                     (0 0 0 2 40 41) (71 69 84 32 47)))
      (let ((socket (usocket:socket-connect "127.0.0.1" (the-world::port host)
                                            :element-type '(unsigned-byte 8))))
        (write-sequence (coerce bytes '(vector (unsigned-byte 8)))
                        (usocket:socket-stream socket))
        (force-output (usocket:socket-stream socket))
        (until (host) (null (guests host)))
        (usocket:socket-close socket)))
    ;; plain data, but without sense: only the sender is thrown out
    (let ((eva (join-party address "Eva")))
      (until (host eva) (participants eva))
      (start-party host)
      (dolist (message '((:reached "far") (:order) (:hello) (:step 5) (:name)))
        (let ((bad (join-party address "Bad")))
          (the-world::send-message (connection bad) message)
          (until (host eva bad) (problem bad))))
      (until (host eva) (the-world::session eva))
      (the-world::send-message (connection eva) '(:reached "far"))
      (until (host eva) (problem eva))
      (until (host) (> (step-number (session-world host)) 50)))))

(define-test found-only-once
  :parent network
  (let ((search (make-instance 'the-world::game-search :port +port+)))
    (flet ((note (address name id &optional (port +port+) &rest more)
             (the-world::note-game search
                                   (list* :the-world :game "0.1" name 1 nil port id more)
                                   address))
           (addresses () (mapcar #'first (found-games search))))
      (note #(127 0 0 1) "Eva" 5)
      (is equal '("127.0.0.1") (addresses) "Better than nothing")
      (note #(192 168 1 7) "Eva" 5)
      (is equal '("192.168.1.7") (addresses))
      (note #(10 0 0 3) "Eva" 5)
      (is = 1 (length (addresses)))
      (note #(10 0 0 4) "Ben" 6 4000 :something "new")
      (is = 2 (length (addresses)))
      (true (member "10.0.0.4:4000" (addresses) :test #'string=))
      (note #(10 0 0 9) "Bad" "id")
      (note #(10 0 0 9) "" 7)
      (is = 2 (length (addresses)) "Nonsense is ignored"))))

(define-test finding-games
  :parent network
  (with-party (host address :port (quiet-port))
    (let ((search (search-games (the-world::port host))))
      (unwind-protect
           (progn
             (until (host) (found-games search))
             (destructuring-bind (found name humans running-p version)
                 (first (last (found-games search)))
               (true (search (format nil ":~D" (the-world::port host)) found))
               (is string= "Player" name)
               (is = 1 humans)
               (false running-p)
               (is string= +version+ version)))
        (stop-search search)))))
