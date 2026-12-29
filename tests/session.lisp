;;; A game on several computers, here all of them are in one process.

(in-package :the-world-tests)

(define-test session)

(defun transferred (data)
  "Return DATA after writing and reading it, as it is sent."
  (the-world::with-save-syntax
    (let ((*package* (find-package :the-world)))
      (read-from-string (prin1-to-string data)))))

(defun copied-world (world)
  "Return a copy of WORLD, as a guest gets it."
  (values (the-world::restore-game
           (transferred (the-world::game-data world (first (players world)))))))

(defun shared-game (world &optional (guests 1))
  "Return the session of the host with WORLD and a list of the ones of GUESTS."
  (let ((all (loop repeat guests
                   collect (make-instance 'guest-session :world (copied-world world)
                                                         :sender #'identity))))
    (values (make-instance 'host-session
                           :world world
                           :sender (lambda (message)
                                     (dolist (guest all)
                                       (receive-message guest (transferred message)))))
            all)))

(defun play-together (host guests seconds)
  "Let SECONDS pass for HOST and GUESTS, but with another frame rate for each of them."
  (loop repeat (round seconds 0.1)
        do
           (advance-session host 0.1)
           (loop for guest in guests
                 for frames from 3
                 do
                    (loop repeat frames
                          do
                             (advance-session guest (/ 0.1 frames))))))

(defun finish-together (guests)
  "Let GUESTS catch up with the host."
  (let ((+guest-delay+ 0) (+guest-patience+ -1))
    (dolist (guest guests)
      (loop while (messages guest)
            do
               (advance-session guest 0)))))

(defun same-copy-p (world copy)
  "Return true, if both are the same. Only the clocks between two steps are different."
  (setf (pending-seconds world) 0
        (pending-seconds copy) 0)
  (same-game-p world copy))

(define-test sums
  :parent session
  (is = (checksum '(1 2.5 :a "b" (nil))) (checksum (list 1 2.5 :a "b" (list nil))))
  (loop for other in '((1 2.5 :a "b") (1 2.5 :a "c" (nil)) (1 2.5 :b "b" (nil))
                       (1 -2.5 :a "b" (nil)) (1 2.5000002 :a "b" (nil))
                       (2 2.5 :a "b" (nil)) (1 2.5 :a "b" ((nil))) (1 5.0 :a "b" (nil)))
        do
           (isnt = (checksum '(1 2.5 :a "b" (nil))) (checksum other) "~S" other))
  (isnt = (checksum (expt 2 40)) (checksum (expt 2 41)))
  (let* ((world (busy-world))
         (before (world-checksum world)))
    (is = before (world-checksum world))
    (is = before (world-checksum (copied-world world)))
    (decf (life (find-actor world 1)) 1)
    (isnt = before (world-checksum world))))

(define-test orders-of-everybody
  :parent session
  (let* ((world (draw-world ".........."))
         (own (place-actor world (anna world) :farmer '(0 0)))
         (foreign (place-actor world (bert world) :farmer '(9 0))))
    (multiple-value-bind (host guests) (shared-game world 2)
      (let ((copy (world (first guests))))
        (true (submit-order host (anna world) (list :move (list (id own)) '(3 0))))
        (true (way own) "The host does it at once")
        (false (way (find-actor copy (id own))))
        ;; the host gets the order of Bert
        (true (submit-order host (bert world) (list :move (list (id foreign)) '(6 0))))
        (false (submit-order host (bert world) (list :move (list (id own)) '(6 0))))
        (play-together host guests 12)
        (finish-together guests)
        (is equal '(3 0) (coords (find-actor copy (id own))))
        (is equal '(6 0) (coords (find-actor copy (id foreign))))
        (dolist (guest guests)
          (is = (step-number world) (step-number (world guest)))
          (true (same-copy-p world (world guest)))
          (false (different-p guest)))))))

;; The sequence in a hash-table depends on what was removed before, so a copy may have another
(define-test sequence-of-actors
  :parent session
  (let* ((world (draw-world "........")))
    (dotimes (x 6)
      (place-actor world (anna world) :farmer (list x 0)))
    (dolist (id '(2 5))
      (the-world::remove-dead world (find-actor world id)))
    (let ((copy (copied-world world)))
      (dolist (world (list world copy))
        (place-actor world (anna world) :elf '(6 0))
        (is equal '(1 3 4 6 7) (mapcar #'id (all-actors world)))))))

(define-test order-of-a-guest
  :parent session
  (let* ((sent nil)
         (world (draw-world "...."))
         (farmer (place-actor world (bert world) :farmer '(0 0)))
         (guest (make-instance 'guest-session :world world
                                              :sender (lambda (message)
                                                        (push message sent)))))
    (true (submit-order guest (bert world) (list :move (list (id farmer)) '(2 0))))
    (false (way farmer) "Only the host decides")
    (is equal `((:order (:move (,(id farmer)) (2 0)))) sent)))

(define-test whole-game-together
  :parent session
  (let ((world (start-game (switch-islands (default-participants 3)) 11)))
    (add-computer world (anna world))
    ;; the original isn't a new one any more
    (advance world 200)
    (multiple-value-bind (host guests) (shared-game world 2)
      (play-together host guests 200)
      (finish-together guests)
      (dolist (guest guests)
        (is = (step-number world) (step-number (world guest)))
        (false (different-p guest))
        (is = (world-checksum world) (world-checksum (world guest)))
        (true (same-copy-p world (world guest)))))))

(define-test difference
  :parent session
  (let ((world (busy-world)))
    (multiple-value-bind (host guests) (shared-game world 2)
      (play-together host guests 1)
      (incf (resource (anna (world (first guests))) :wood))
      (play-together host guests (+ +check-seconds+ 1))
      (true (different-p (first guests)) "It is noticed")
      (false (different-p (second guests))))))

(define-test pace-of-guests
  :parent session
  (let ((world (draw-world "...")))
    (multiple-value-bind (host guests) (shared-game world)
      (let ((guest (first guests)))
        (flet ((behind ()
                 (* +seconds-per-step+ (- (step-number world)
                                          (step-number (world guest))))))
          (play-together host guests 5)
          (true (<= 0 (behind) (+ +guest-delay+ 0.11)) "It follows shortly after")
          ;; nothing arrives
          (let ((step (step-number (world guest))))
            (loop repeat 100 do (advance-session guest 0.05))
            (is = (step-number world) (step-number (world guest)) "It waits")
            (true (<= (- (step-number world) step) 5)))
          ;; a lot arrives at once
          (loop repeat 100 do (advance-session host 0.1))
          (true (> (behind) 9))
          (loop repeat 30 do (advance-session guest 0.02))
          (true (<= (behind) 1) "It catches up"))))))
