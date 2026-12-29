(in-package :the-world)

;;; A game on several computers. Each of them has a copy of the whole world. The one of the
;;; /host/ is the original: orders are performed there at once, and time passes there. It
;;; tells the /guests/ everything, that matters, as a stream of messages, plain data like
;;;
;;;   (:order 2 (:move (17) (12 40)))    player 2 has given this order
;;;   (:step 4711)                       time goes on until this step
;;;   (:check 4700 123456)               the checksum after this step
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
                              (explored-number player)))
          ;; their sequence in the table may be another one in a copy
          (loop for actor in (sort (loop for actor being the hash-values of (actors world)
                                         collect actor)
                                   #'< :key #'id)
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
   (different-p :initform nil :accessor different-p
                :documentation "True, if the world isn't the same as the one of the host."))
  (:documentation "What a guest needs."))

(defmethod initialize-instance :after ((session guest-session) &key)
  "It starts with the same world as the host."
  (unless (slot-boundp session 'host-step)
    (setf (host-step session) (step-number (world session)))))

(defgeneric submit-order (session player order)
  (:documentation "Let PLAYER give ORDER in a game on several computers. Return true, if it
may be possible: guests only know it, when the host has answered.")
  (:method ((session host-session) player order)
    (prog1 (execute-order (world session) player order)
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
    (advance-world world seconds)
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
                       (execute-order world (find id (players world) :key #'id) order)))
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
