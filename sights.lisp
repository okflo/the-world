(in-package :the-world)

;;; Sights: animals, that appear somewhere on the map for some seconds. They are
;;; only something to look at and no part of the world, nobody can catch them.
;;; Where they are follows from the coords and the time alone, so there is nothing
;;; to keep. How they are drawn is part of gui.lisp.

;; The order has to be the same as in the sheet of the sights.
(defparameter +sight-images+
  '((:fox) (:wolf) (:rabbit) (:sheep) (:eagle) (:eagle-flapping)
    (:toad) (:camel) (:llama) (:desert-fox) (:friendly-giant) (:grumpy-giant))
  "All images of animals and giants.")

(defparameter +sights+
  '((:water
     (:seamonster :motion :surface :chance 0.004 :seconds 8))
    (:hills
     (:fox  :motion :peek :chance 0.02 :seconds 4 :size 46
            :places ((62 38) (195 51) (128 160)))
     (:wolf :motion :peek :chance 0.015 :seconds 5 :size 46
            :places ((62 38) (195 51) (128 160)))
     (:friendly-giant :motion :peek :chance 0.007 :seconds 8 :size 84
                      :places ((128 160)))
     (:grumpy-giant :motion :peek :chance 0.007 :seconds 8 :size 84
                    :places ((128 160))))
    (:desert
     (:desert-fox :motion :peek :chance 0.025 :seconds 5 :size 44
                  :places ((80 38) (192 132) (52 194)))
     (:camel :motion :graze :chance 0.012 :seconds 24 :size 66 :number 2)
     (:llama :motion :graze :chance 0.012 :seconds 20 :size 54 :number 3))
    (:stony-plain
     (:eagle :motion :circle :chance 0.03 :seconds 16 :size 60
             :places ((128 90) (128 160))))
    (:mountain
     (:eagle :motion :circle :chance 0.08 :seconds 16 :size 60
             :places ((128 62))))
    (:meadow
     (:rabbit :motion :hop :chance 0.02 :seconds 6 :size 40)
     (:sheep  :motion :graze :chance 0.02 :seconds 20 :size 50 :number 3))
    (:light-wood
     (:wolf :motion :peek :chance 0.03 :seconds 5 :size 38 :places ((150 154))))
    (:dense-wood
     (:wolf :motion :peek :chance 0.03 :seconds 5 :size 38
            :places ((199 146) (231 69))))
    (:swamp
     (:toad :motion :emerge :chance 0.04 :seconds 5 :size 40
            :places ((81 144) (31 143) (155 209) (103 51)))))
  "Kind of tile -> list of the animals to see there with their properties:
:MOTION   how it moves: :PEEK out from behind something, :EMERGE from the water,
          :HOP, :GRAZE, :CIRCLE in the air, or :SURFACE: the tile looks like the one of this kind.
:SECONDS  how long it is there.
:CHANCE   probability, that it is there at a tile at any time.
:SIZE     width and height on the map, a tile is 256 wide.
:NUMBER   how many there are, 1 if missing.
:PLACES   list of the possible places x, y on the tile, for :PEEK the top of what is
          in front, for :EMERGE the surface of the water, best at a wave. Without, it is anywhere around the center.
Without any entry, there are no animals.")

(defparameter +sight-zoom+ 0.2
  "If the map is smaller than this, there are no animals.")

(defun chance-number (&rest integers)
  "Return a number from 0 to below 1, that looks random, but is always the same for
the same INTEGERS."
  (let ((hash 2166136261))
    (flet ((mix (number)
             (setf hash (ldb (byte 32 0) (* (logxor hash number) 16777619))
                   hash (logxor hash (ash hash -15)))))
      (loop for integer in integers
            do
               (mix (ldb (byte 16 0) integer))
               (mix (ldb (byte 16 16) integer)))
      (mix 77)
      (mix 1234))
    (/ hash 4294967296.0)))

(defun current-sight (kind coords time)
  "Return the entry of +SIGHTS+ to see at the tile of KIND at COORDS at TIME or nil.
The other values are, how much of its time has passed from 0 to 1, and a list of
integers, that is another one each time."
  (loop with (x y) = coords
        for sight in (rest (assoc kind +sights+))
        for number from 0
        for seconds = (getf (rest sight) :seconds)
        do
           ;; the tiles don't change all at once
           (multiple-value-bind (turn passed)
               (floor (+ (/ time seconds) (chance-number x y number)))
             (let ((seed (list x y number turn)))
               (when (< (apply #'chance-number 1 seed)
                        (getf (rest sight) :chance))
                 (return (values sight passed seed)))))))

(defun fading (passed &optional (part 0.15))
  "Return a number, that rises smoothly from 0 to 1 in the first PART of the time
and falls again in the last one."
  (let ((value (max 0 (min 1 (/ passed part) (/ (- 1 passed) part)))))
    (* value value (- 3 (* 2 value)))))

(defun sight-place (sight seed)
  "Return, where on the tile SIGHT is."
  (let ((places (getf (rest sight) :places)))
    (if places
        (elt places (floor (* (length places) (apply #'chance-number 2 seed))))
        (list (+ 90 (* 76 (apply #'chance-number 3 seed)))
              (+ 80 (* 110 (apply #'chance-number 4 seed)))))))

(defgeneric sight-poses (motion sight passed seed)
  (:documentation "Return a list of what to draw for SIGHT.
Each is a list of the image, x and y of its center on the tile, how visible it is
from 0 to 1, true, if it is mirrored: normally they look to the right, and
optionally, which part of its height is shown, seen from the top."))

(defmethod sight-poses ((motion (eql :surface)) sight passed seed)
  (declare (ignore seed))
  (list (list (first sight) 128 128 (fading passed 0.3) nil)))

(defparameter +peek-depth+ 30
  "What peeks out is drawn up to so far below the top of what is in front.")

(defmethod sight-poses ((motion (eql :peek)) sight passed seed)
  (destructuring-bind (x top) (sight-place sight seed)
    (let* ((size (getf (rest sight) :size))
           ;; from completely hidden to two thirds visible
           (upper-edge (+ top 14 (* (fading passed) (- (+ 14 (* 0.67 size))))))
           ;; what is in front may be lower than the animal is high
           (part (min 1 (/ (- (+ top +peek-depth+) upper-edge) size))))
      (list (list (first sight)
                  x (+ upper-edge (* 1/2 part size))
                  1
                  ;; it looks around
                  (< 0.35 passed 0.65)
                  part)))))

(defmethod sight-poses ((motion (eql :emerge)) sight passed seed)
  (destructuring-bind (x surface) (sight-place sight seed)
    ;; its lower part always stays in the water
    (let ((part (* 0.8 (fading passed))))
      (list (list (first sight)
                  x (- surface (* 1/2 part (getf (rest sight) :size)))
                  1
                  (< 0.35 passed 0.65)
                  part)))))

(defmethod sight-poses ((motion (eql :hop)) sight passed seed)
  (destructuring-bind (x y) (sight-place sight seed)
    (let ((left-p (< (apply #'chance-number 5 seed) 0.5)))
      (multiple-value-bind (hop rest) (floor (* passed 7))
        ;; it rests after each hop
        (let* ((jump (min 1 (* rest 2)))
               (way (* 70 (- (/ (+ hop jump) 7) 0.5))))
          (list (list (first sight)
                      (+ x (if left-p (- way) way))
                      (- y (* 14 (sin (* pi jump))))
                      (fading passed)
                      left-p)))))))

(defmethod sight-poses ((motion (eql :graze)) sight passed seed)
  (destructuring-bind (x y) (sight-place sight seed)
    (sort (loop with herd = (getf (rest sight) :number 1)
                for number from 0 below herd
                for chance = (apply #'chance-number 6 number seed)
                for left-p = (< chance 0.5)
                for way = (* 24 (- passed 0.5))
                collect (list (first sight)
                              (+ x (* 0.92 (getf (rest sight) :size)
                                      (- number (/ (1- herd) 2)))
                                 (if left-p (- way) way))
                              (+ y (* 50 (- (apply #'chance-number 7 number seed)
                                            0.5)))
                              (fading passed 0.1)
                              left-p))
          ;; the ones in front are drawn last
          #'< :key #'third)))

(defmethod sight-poses ((motion (eql :circle)) sight passed seed)
  (destructuring-bind (x y) (sight-place sight seed)
    (let* ((angle (* 2 pi (+ (* 2 passed) (apply #'chance-number 5 seed))))
           (seconds (* passed (getf (rest sight) :seconds)))
           ;; it glides most of the time
           (flapping-p (and (< (mod seconds 4) 1.2)
                            (< (mod seconds 0.4) 0.2))))
      (list (list (if flapping-p :eagle-flapping (first sight))
                  (+ x (* 84 (cos angle)))
                  (+ y (* 26 (sin angle)))
                  (fading passed 0.1)
                  (plusp (sin angle)))))))
