(in-package :the-world)

;;; Chance. Each world has its own source of it, so everything, that happens by chance in a
;;; game, only depends on its seed and is saved with it. This way, copies of a world on
;;; several computers stay the same. It doesn't use RANDOM, as its numbers depend on the Lisp.
;;;
;;; The model must not use RANDOM, and the GUI must not use the source of the world: it draws
;;; as often as it can, so it would be another number on each computer.

(defconstant +64-bits+ (1- (expt 2 64))
  "The highest number with 64 bits.")

(defclass chance ()
  ((state :initarg :state :initform 0 :accessor state
          :documentation "A number of 64 bits, the next random number depends on it."))
  (:documentation "A source of random numbers."))

(defun random-seed ()
  "Return a seed, that is another one each time."
  (random (expt 2 32) (make-random-state t)))

(defun make-chance (&optional (seed (random-seed)))
  "Return a new source of chance. With the same SEED, an integer, the numbers are the same."
  (make-instance 'chance :state (logand seed +64-bits+)))

(defun next-bits (chance)
  "Return the next random number of 64 bits from CHANCE. The method is SplitMix64."
  (flet ((mix (number shift factor)
           (logand (* (logxor number (ash number (- shift))) factor) +64-bits+)))
    (let ((number (setf (state chance)
                        (logand (+ (state chance) #x9E3779B97F4A7C15) +64-bits+))))
      (setf number (mix number 30 #xBF58476D1CE4E5B9)
            number (mix number 27 #x94D049BB133111EB))
      (logxor number (ash number -31)))))

(defun chance-below (chance limit)
  "Return a random integer from 0 to below LIMIT, that is much smaller than 64 bits."
  (ash (* (next-bits chance) limit) -64))

(defun chance-part (chance)
  "Return a random single-float from 0 to below 1."
  ;; it has 24 bits, so nothing has to be rounded
  (/ (float (ash (next-bits chance) -40) 1.0) (float (expt 2 24) 1.0)))
