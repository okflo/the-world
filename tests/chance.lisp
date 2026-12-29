;;; Chance

(in-package :the-world-tests)

(define-test chance)

(define-test known-numbers
  :parent chance
  ;; the ones of the reference implementation of SplitMix64
  (let ((chance (make-chance 1234567)))
    (is equal '(6457827717110365317 3203168211198807973 9817491932198370423
                4593380528125082431 16408922859458223821)
        (loop repeat 5 collect (next-bits chance)))))

(define-test range-of-chance
  :parent chance
  (let* ((chance (make-chance 3))
         (numbers (loop repeat 6000 collect (chance-below chance 6)))
         (parts (loop repeat 6000 collect (chance-part chance))))
    (dotimes (number 6)
      (true (< 850 (count number numbers) 1150) "All are possible to the same extent"))
    (is = 6000 (count-if (lambda (number) (<= 0 number 5)) numbers))
    (true (every (lambda (part) (and (typep part 'single-float) (<= 0 part) (< part 1)))
                 parts))
    (true (< 0.48 (/ (reduce #'+ parts) 6000) 0.52)))
  (is = 0 (chance-below (make-chance 1) 1)))

(define-test seeds
  :parent chance
  (flet ((numbers (seed)
           (let ((chance (make-chance seed)))
             (loop repeat 5 collect (next-bits chance)))))
    (is equal (numbers 1) (numbers 1))
    (false (intersection (numbers 1) (numbers 2))))
  (isnt = (random-seed) (random-seed)))

(define-test same-seed-same-game
  :parent chance
  (flet ((game (seed)
           (let ((world (start-game (default-participants 2) seed)))
             ;; the one of Lisp must not matter
             (random 10)
             (advance world 90)
             world)))
    (let ((world (game 5)))
      (true (buildings world))
      (true (same-game-p world (game 5)))
      (false (same-game-p world (game 6))))))
