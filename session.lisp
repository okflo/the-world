(in-package :the-world)

;;; A game on several computers. Each of them has a copy of the whole world. The one of the
;;; /host/ is the original: orders are performed there at once, and time passes there. It
;;; tells the /guests/ everything, that matters, as a stream of messages, plain data like
;;;
;;;   (:order 2 (:move (17) (12 40)))    player 2 has given this order
;;;   (:step 4711)                       time goes on until this step
;;;   (:check 4700 123456)               the checksum after this step
;;;   (:computer 2 t)                    a computer plays for player 2 from now on
;;;   (:pause 2)                         player 2 has stopped the time, nil: it goes on
;;;
;;; Guests do the same in the same sequence, so their copies stay the same. How the messages
;;; get to them doesn't matter here. Nothing GUI-related in here.

(defparameter +guest-delay+ 0.1
  "How many seconds guests are behind the host, so that they move smoothly, although the
messages don't arrive regularly.")

(defparameter +guest-patience+ 1.0
  "If guests are more seconds than that behind the host, they catch up at once.")

(defparameter +check-seconds+ 2
  "How often the host sends a checksum.")

;;; Checksums. They only contain, what is quick to look at, but any difference spreads soon.

(defconstant +32-bits+ (1- (expt 2 32))
  "The highest number with 32 bits.")

(defun add-to-checksum (sum value)
  "Return the checksum SUM after adding VALUE, plain data. It doesn't depend on the Lisp."
  (flet ((add (number)
           (setf sum (logand (* (logxor sum (logand number +32-bits+)) 16777619)
                             +32-bits+))))
    (etypecase value
      (null (add 1))
      (integer (add 2)
       (add value)
       (add (ash value -32)))
      (float (multiple-value-bind (digits exponent sign) (integer-decode-float value)
               (add 3)
               (add digits)
               (add (ash digits -32))
               (add (* sign (+ exponent 5000)))))
      (ratio (add 4)
       (add (numerator value))
       (add (denominator value)))
      (symbol (setf sum (add-to-checksum sum (symbol-name value))))
      (string (add 5)
       (loop for letter across value
             do
                (add (char-code letter))))
      (cons (add 6)
       (loop for rest = value then (cdr rest)
             while (consp rest)
             do
                (setf sum (add-to-checksum sum (car rest)))
             finally
                (setf sum (add-to-checksum sum rest)))))
    sum))

(defun checksum (value)
  "Return the checksum of VALUE, plain data."
  (add-to-checksum 2166136261 value))

(defun world-summary (world)
  "Return the most important part of the state of WORLD as plain data."
  (flet ((owner-id (object)
           (when (owner object) (id (owner object)))))
    (list (step-number world)
          (state (chance world))
          (last-id world)
          (length (shots world))
          (loop for player in (players world)
                collect (list (id player) (resources player) (hungry-p player)
                              (explored-number player) (provoked-by player)))
          (loop for actor in (all-actors world)
                collect (list (id actor) (kind actor) (owner-id actor) (status actor)
                              (location actor) (life actor) (length (way actor))
                              (first (task actor)) (length (passengers actor))))
          (loop for building in (buildings world)
                collect (list (coords building) (kind building) (owner-id building)
                              (life building) (seconds-left building) (queue building))))))

(defun world-checksum (world)
  "Return the checksum of WORLD. It is the same for all copies of it."
  (checksum (world-summary world)))

;;; The host

(defclass host-session ()
  ((world :initarg :world :accessor world)
   (sender :initarg :sender :accessor sender
           :documentation "Function called with each message for the guests.")
   (paused-by :initform nil :accessor paused-by
              :documentation "The id of the player, who has paused the game, or nil.")
   (checked-step :initform 0 :accessor checked-step
                 :documentation "The step of the last checksum."))
  (:documentation "What the host needs for a game with guests."))

(defun tell (session &rest message)
  "Send MESSAGE to everybody else in SESSION."
  (funcall (sender session) message))

(defclass guest-session ()
  ((world :initarg :world :accessor world)
   (sender :initarg :sender :accessor sender
           :documentation "Function called with each message for the host.")
   (messages :initform nil :accessor messages
             :documentation "The messages of the host, that are still to do.")
   (host-step :initarg :host-step :accessor host-step
              :documentation "The step, up to which the world may go on.")
   (paused-by :initform nil :accessor paused-by
              :documentation "The id of the player, who has paused the game, or nil.")
   (repair-asked-p :initform nil :accessor repair-asked-p
                   :documentation "True, if the host has to send its world again.")
   (different-p :initform nil :accessor different-p
                :documentation "True, if the world isn't the same as the one of the host."))
  (:documentation "What a guest needs."))

(defmethod initialize-instance :after ((session guest-session) &key)
  "It starts with the same world as the host."
  (unless (slot-boundp session 'host-step)
    (setf (host-step session) (step-number (world session)))))

;;; Orders of others are only performed, if they look like an order. Everybody does this, so
;;; the copies stay the same.

(defparameter +shared-orders+
  '((:move :ids :coords)
    (:move-on :ids :coords)
    (:stop-training :coords)
    (:send-trained :coords :coords)
    (:attack :ids :target &optional :name)
    (:search :ids :coords &optional :coords)
    (:build :ids :name :coords)
    (:harvest :ids :coords &optional :name)
    (:gather :ids :name :coords)
    (:repair :ids :coords)
    (:clear :ids :coords)
    (:train :coords :name)
    (:produce :coords :name)
    (:anchor :ids :coords)
    (:board :ids :id)
    (:mount :ids :ids)
    (:dismount :ids)
    (:trade :ids :coords)
    (:unload :ids &optional :name))
  "The orders, that are possible in a game on several computers, with the kinds of their
arguments. The ones for testing are missing.")

(defun argument-valid-p (world kind value)
  "Return true, if VALUE is an argument of KIND, see +SHARED-ORDERS+."
  (flet ((number-p (value) (typep value '(integer 0 1000000000))))
    (ecase kind
      (:id (number-p value))
      (:name (keywordp value))
      (:ids (and (consp value) (<= (length value) 1000) (every #'number-p value)))
      (:coords (and (consp value) (= (length value) 2) (every #'number-p value)
                    (get-tile (playfield world) value)
                    t))
      (:target (or (argument-valid-p world :id value)
                   (argument-valid-p world :coords value))))))

(defun order-valid-p (world order)
  "Return true, if ORDER is one of +SHARED-ORDERS+ with sensible arguments. It may still be
impossible to do it."
  (and (consp order)
       (assoc (first order) +shared-orders+)
       (loop with optional-p = nil
             with values = (rest order)
             for kind in (rest (assoc (first order) +shared-orders+))
             do
                (cond
                  ((eq kind '&optional) (setf optional-p t))
                  ((null values) (return optional-p))
                  ((not (argument-valid-p world kind (pop values))) (return nil)))
             finally
                (return (null values)))))

(defun perform-shared-order (world id order)
  "Perform ORDER of the player with ID in WORLD, if it is valid. Return true, if it was
possible."
  (let ((player (find id (players world) :key #'id)))
    (and player
         (order-valid-p world order)
         (execute-order world player order))))

(defun set-computer (world id on-p)
  "Let a computer play for the player with ID in WORLD, if ON-P, else a human."
  (let ((player (find id (players world) :key #'id)))
    (setf (computers world) (remove player (computers world) :key #'player))
    (when (and player on-p)
      (add-computer world player))))

(defgeneric submit-pause (session player paused-p)
  (:documentation "Let PLAYER pause the game of SESSION, if PAUSED-P, or let it go on.")
  (:method ((session host-session) player paused-p)
    (setf (paused-by session) (when paused-p (id player)))
    (tell session :pause (paused-by session)))
  (:method ((session guest-session) player paused-p)
    (declare (ignore player))
    (tell session :pause (and paused-p t))))

(defun replace-by-computer (session player on-p)
  "Let a computer play for PLAYER in all copies of the game, if ON-P, else a human. Only the
host decides it."
  (set-computer (world session) (id player) on-p)
  (tell session :computer (id player) (and on-p t)))

(defgeneric submit-order (session player order)
  (:documentation "Let PLAYER give ORDER in a game on several computers. Return true, if it
may be possible: guests only know it, when the host has answered.")
  (:method ((session host-session) player order)
    (prog1 (perform-shared-order (world session) (id player) order)
      ;; also if it wasn't possible, so that really everybody does the same
      (tell session :order (id player) order)))
  (:method ((session guest-session) player order)
    (declare (ignore player))
    ;; the host knows, who it is
    (tell session :order order)
    t))

(defgeneric advance-session (session seconds)
  (:documentation "Let the world of SESSION go on, SECONDS have passed since the last time."))

(defmethod advance-session ((session host-session) seconds)
  (let* ((world (world session))
         (before (step-number world)))
    (unless (paused-by session)
      (advance-world world seconds))
    (let ((step (step-number world)))
      (when (> step before)
        (tell session :step step)
        (when (>= (* (- step (checked-step session)) +seconds-per-step+) +check-seconds+)
          (setf (checked-step session) step)
          (tell session :check step (world-checksum world)))))))

;;; The guests

(defun receive-message (session message)
  "Remember MESSAGE of the host, until it is its turn."
  (when (eq (first message) :step)
    (setf (host-step session) (max (host-step session) (second message))))
  (setf (messages session) (nconc (messages session) (list message))))

(defun do-messages (session)
  "Do everything the host has done before its next step of time."
  (loop with world = (world session)
        for (name . arguments) = (first (messages session))
        while (and name
                   ;; there is nothing to do for a step, that has been reached
                   (or (not (eq name :step))
                       (>= (step-number world) (first arguments))))
        do
           (pop (messages session))
           (case name
             (:order (destructuring-bind (id order) arguments
                       (perform-shared-order world id order)))
             (:computer (destructuring-bind (id on-p) arguments
                          (set-computer world id on-p)))
             (:pause (setf (paused-by session) (first arguments)))
             (:check (destructuring-bind (step sum) arguments
                       (when (and (= step (step-number world))
                                  (/= sum (world-checksum world)))
                         (setf (different-p session) t)))))))

(defun guest-steps (session seconds)
  "Return, how many steps the world of SESSION should go on after SECONDS."
  (let* ((world (world session))
         (behind (- (host-step session) (step-number world)))
         (delay (/ +guest-delay+ +seconds-per-step+)))
    (if (> (* behind +seconds-per-step+) +guest-patience+)
        (min +max-steps+ (floor (- behind delay)))
        ;; a bit faster or slower, until the delay is right
        (let ((pace (clamp (+ 1 (* 0.1 (- behind delay))) 0.5 1.5)))
          (multiple-value-bind (steps rest)
              (floor (+ (pending-seconds world) (* pace seconds)) +seconds-per-step+)
            (setf (pending-seconds world)
                  ;; without news from the host, everything stands still
                  (if (> steps behind) +seconds-per-step+ rest))
            (min steps behind))))))

(defmethod advance-session ((session guest-session) seconds)
  (do-messages session)
  (loop repeat (guest-steps session seconds)
        do
           (step-world (world session))
           (do-messages session)))
