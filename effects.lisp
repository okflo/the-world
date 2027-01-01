(in-package :the-world)

;;; Effects: what is seen, where an attack hits: explosions, clouds, flames or ice, and words like
;;; in a comic. Like glimpses.lisp, it is only something to look at and no part of the world, and how
;;; it is drawn is part of gui.lisp.

(defparameter +impacts+
  '((:sword        :sparks    0.4 0.25 "CLANG!" "SWISH!" "ZING!")
    (:axe          :thump     0.7 0.35 "WHAM!" "CRUNCH!" "BAM!")
    (:dagger       :sparks    0.4 0.2  "SWISH!" "STAB!")
    (:pitchfork    :sparks    0.4 0.3  "POKE!" "PIEKS!")
    (:staff        :sparks    0.4 0.5  "BONK!")
    (:claws        :scratches 0.6 0.5  "SLASH!" "RRRIP!")
    (:pickaxe      :thump     0.7 0.35 "KLONK!" "CRACK!")
    (:beak         :sparks    0.3 0.15 "PECK!")
    (:bow          :dust      0.6 0.3  "THWACK!" "ZIP!")
    (:crossbow     :dust      0.6 0.35 "TWANG!" "THUNK!")
    (:long-bolt    :dust      0.7 0.5  "THWACK!")
    (:ballista     :thump     0.8 1    "THUD!" "THWOMP!")
    (:cannon       :explosion 1.5 1    "KABOOM!" "BAAAM!")
    (:catapult     :crash     1.5 1    "WHAM!" "CRASH!")
    (:thunder-bolt :thunder   1.4 1    "KRAKABOOM!")
    (:fire-breath  :flames    1.4 0.6  "FOOOSH!")
    (:fireball     :flames    1.6 1    "WOOOSHHH!")
    (:lightning    :lightning 1.2 1    "KRRZZZT!" "ZAPPP!")
    (:frost        :ice       1.6 1    "BRRRRR!" "KRRRKS!")
    (:heal         :healing   1.4 1    "AAAHHH!"))
  "Kind of attack -> its effect, where it hits, see IMPACT-PARTS, for how many seconds it is seen, how
often a word appears from 0 (never) to 1 (always), and the possible words. It mustn't take longer than
+SHOT-REST+.")

(defparameter +effect-colors+
  '((:sparks 90 90 90) (:thump 130 80 30) (:scratches 200 30 30) (:dust 120 90 50)
    (:explosion 225 70 20) (:crash 110 80 50) (:thunder 200 130 0) (:flames 230 90 10)
    (:lightning 150 110 0) (:ice 30 120 220) (:healing 20 150 70))
  "Kind of effect -> color of its word.")

(defun impact (attack)
  "Return the effect of ATTACK and its seconds as values, see +IMPACTS+."
  (destructuring-bind (&optional effect (seconds 0) &rest rest) (rest (assoc attack +impacts+))
    (declare (ignore rest))
    (values effect seconds)))

(defun impact-word (attack &rest integers)
  "Return the word, that appears, where ATTACK hits, or nil. It looks like chance, but is always the
same for the same INTEGERS."
  (destructuring-bind (&optional effect seconds (chance 0) &rest words)
      (rest (assoc attack +impacts+))
    (declare (ignore effect seconds))
    (when (and words (< (apply #'chance-number 11 integers) chance))
      (elt words (floor (* (length words) (apply #'chance-number 12 integers)))))))

;;; The parts are the ones of GLIMPSE-PARTS. The point 0, 0 is the place, that was hit, and all numbers
;;; are pixels of the map, a tile is 256 wide.

(defgeneric impact-parts (effect passed spread)
  (:documentation "Return a list of what to draw, if PASSED (from 0 to 1) of EFFECT is over. SPREAD is,
how far from the center enemies are hit as well, in pixels."))

(defun faded (color part)
  "Return COLOR with the opacity PART from 0 (invisible) to 1."
  (append (subseq color 0 3) (list (round (* 255 (max 0 (min 1 part)))))))

(defun cloud (x y radius color part)
  "Return the circles of a cloud around X, Y in COLOR with the opacity PART from 0 to 1."
  (when (and (plusp part) (plusp radius))
    (list (list :circle x y radius (faded '(0 0 0) part))
          (list :circle x y (* 0.86 radius) (faded color part)))))

(defun around (number radius &key (flat 0.55) (turn 0))
  "Return NUMBER points around 0, 0 on an ellipse, RADIUS wide and FLAT times as high. The first one is
turned by TURN from 0 to 1."
  (loop for i from 0 below number
        for angle = (* 2 pi (+ turn (/ i number)))
        collect (list (* radius (cos angle)) (* radius flat (sin angle)))))

(defun scattered (i number)
  "Return, where the thing I of NUMBER is, from -1 (left) to 1 (right). They are spread evenly, but
neighbours don't follow each other."
  (let ((place (mod (* i 0.618034) 1)))
    (+ -1 (* 2 place) (* (/ 0.6 number) (- (chance-number 21 i) 0.5)))))

(defun rising-clouds (passed number width height color &key (start 0.1) (radius 26))
  "Return NUMBER clouds in COLOR, that rise from the ground up to HEIGHT, one after the other, over a
WIDTH to both sides. They begin at the time START and get RADIUS large."
  (loop for i from 0 below number
        for begin = (+ start (* (/ i number) 0.25))
        for way = (span passed begin (+ begin (- 0.75 start)))
        for x = (* width (scattered i number))
        when (< 0 way 1)
          append (cloud (* x (+ 0.7 (* 0.5 way)))
                        (- 50 (* height (+ 0.5 (* 0.5 (chance-number 22 i))) way))
                        (* radius (+ 0.4 (* 0.8 way)) (+ 0.7 (* 0.5 (chance-number 23 i))))
                        color
                        (* 0.9 (- 1 (* way way))))))

(defun flying-stones (passed number reach color)
  "Return NUMBER stones in COLOR, that fly up to REACH and fall down again."
  (loop for i from 0 below number
        for side = (scattered i number)
        for up = (+ 0.5 (* 0.5 (chance-number 32 i)))
        for way = (span passed 0 0.7)
        when (< 0 way 1)
          append (cloud (* reach side way)
                        (+ 30 (* -4 reach (min 1 (/ 150 reach)) up way (- 1 way)))
                        (+ 5 (* 6 (chance-number 33 i)))
                        color 1)))

(defun shock-wave (passed radius color)
  "Return a disc in COLOR, that spreads quickly up to RADIUS."
  (let ((way (span passed 0 0.35)))
    (when (< 0 way 1)
      (list (list :circle 0 0 (* radius (sqrt way)) (faded color (* 0.45 (- 1 way))))))))

(defun flame (x y size color &optional (grow 0))
  "Return a tongue of fire with its foot at X, Y, SIZE high, in COLOR. It is wider by GROW."
  (loop for (part width) in '((0 0.34) (0.25 0.3) (0.5 0.21) (0.75 0.11))
        collect (list :circle x (- y (* size part)) (+ (* size width) grow) color)))

(defun flash-star (x y size)
  "Return a white and yellow star around X, Y."
  (when (plusp size)
    (append (loop for (grow color) in '((5 (0 0 0)) (0 (255 205 40)))
                  append (loop for (dx dy) in '((1 0) (0 1) (0.66 0.66) (0.66 -0.66))
                               for length = (+ size (/ grow 2))
                               collect (list :line (- x (* length dx)) (- y (* length dy))
                                             (+ x (* length dx)) (+ y (* length dy))
                                             (+ (* 0.16 size) grow) color)))
            (list (list :circle x y (+ (* 0.42 size) 2.5) '(0 0 0))
                  (list :circle x y (* 0.42 size) '(255 205 40))
                  (list :circle x y (* 0.28 size) '(255 250 215))))))

(defmethod impact-parts ((effect (eql :sparks)) passed spread)
  (let ((way (sqrt passed)))
    (loop for (x y) in (around 7 1 :flat 1 :turn 0.03)
          for from = (+ 10 (* 34 way))
          for to = (+ from (* 26 (- 1 passed)))
          append (loop for (width color) in '((7 (0 0 0)) (3.5 (255 215 60)))
                       collect (list :line (* x from) (* y from) (* x to) (* y to) width
                                     (faded color (- 1 (* passed passed))))))))

(defmethod impact-parts ((effect (eql :thump)) passed spread)
  (append (flash-star 0 0 (* 46 (sin (* pi (span passed 0 0.5)))))
          (rising-clouds passed 5 55 50 '(215 195 160) :start 0 :radius 17)))

(defmethod impact-parts ((effect (eql :scratches)) passed spread)
  (loop for x in '(-30 0 30)
        for number from 0
        for way = (span passed (* 0.08 number) (+ 0.3 (* 0.08 number)))
        when (plusp way)
          append (loop for (width color) in '((13 (0 0 0)) (7 (220 40 40)))
                       collect (list :line (+ x 22) -55 (+ x 22 (* -44 way)) (+ -55 (* 110 way))
                                     width (faded color (- 1 (span passed 0.5 1)))))))

(defmethod impact-parts ((effect (eql :dust)) passed spread)
  (append (flash-star 0 -6 (* 22 (sin (* pi (span passed 0 0.4)))))
          (rising-clouds passed 4 38 34 '(225 210 180) :start 0 :radius 13)))

(defmethod impact-parts ((effect (eql :explosion)) passed spread)
  ;; a flash, a ball of fire, stones, and then smoke rises
  (let ((fire (* (span passed 0 0.15) (- 1 (span passed 0.25 0.5)))))
    (append (shock-wave passed (+ 128 spread) '(255 190 90))
            (rising-clouds passed 9 90 190 '(120 115 110) :start 0.15 :radius 42)
            (when (plusp fire)
              (append (loop for (x y) in (around 8 58 :flat 0.8)
                            append (cloud x y (* 42 fire) '(240 95 20) 1))
                      (loop for (x y) in (around 6 34 :flat 0.8 :turn 0.1)
                            collect (list :circle x y (* 34 fire) '(255 170 30)))
                      (list (list :circle 0 0 (* 36 fire) '(255 245 190)))))
            (flash-star 0 0 (* 120 (sin (* pi (span passed 0 0.18)))))
            (flying-stones passed 9 150 '(95 90 85)))))

(defmethod impact-parts ((effect (eql :crash)) passed spread)
  ;; a rock: no fire, but a lot of earth and dust
  (append (shock-wave passed (+ 128 spread) '(150 115 70))
          (rising-clouds passed 14 (+ 90 (* 0.7 spread)) 150 '(205 180 140) :start 0 :radius 52)
          (flash-star 0 0 (* 80 (sin (* pi (span passed 0 0.2)))))
          (flying-stones passed 14 (+ 120 (* 0.6 spread)) '(120 95 65))))

(defmethod impact-parts ((effect (eql :flames)) passed spread)
  ;; the ground burns, everywhere, where somebody is hit
  (append (shock-wave passed (+ 128 spread) '(255 120 20))
          (loop for (x y) in (sort (append (around 9 (* 0.95 (max 70 spread)) :flat 0.75)
                                           (around 5 (* 0.45 (max 70 spread)) :flat 0.75 :turn 0.1)
                                           (list (list 0 10)))
                                   #'< :key #'second)
                for number from 0
                for start = (* 0.12 (chance-number 41 number))
                for height = (* (+ 60 (* 45 (chance-number 42 number)))
                                (sin (* pi (expt (span passed start (+ 0.75 start)) 0.6)))
                                (+ 1 (* 0.18 (sin (+ number (* 50 passed))))))
                when (> height 3)
                  append (append (flame x (+ y 30) height '(0 0 0) 3)
                                 (flame x (+ y 30) height '(235 75 15))
                                 (flame x (+ y 30) (* 0.66 height) '(255 185 40))
                                 (flame x (+ y 30) (* 0.34 height) '(255 245 180))))
          (rising-clouds passed 8 (* 0.8 (max 70 spread)) 170 '(95 90 90) :start 0.25 :radius 30)))

(defun jagged-line (points width color)
  "Return the lines through POINTS in COLOR."
  (loop for ((x1 y1) (x2 y2)) on points
        while x2
        collect (list :line x1 y1 x2 y2 width color)))

(defmethod impact-parts ((effect (eql :lightning)) passed spread)
  ;; a flash, and sparks creep over the one, who was hit
  (append (flash-star 0 0 (* 95 (sin (* pi (span passed 0 0.3)))))
          ;; they are at other places ten times
          (loop with time = (floor (* 10 passed))
                for number from 0 below 5
                for angle = (* 2 pi (chance-number 51 number time))
                for points = (loop for i from 0 to 4
                                   for wobble = (* 26 (- (chance-number 52 number time i) 0.5))
                                   collect (list (+ (* (cos angle) (+ 18 (* 17 i))) wobble)
                                                 (+ (* (sin angle) (+ 18 (* 17 i))) wobble)))
                when (< passed 0.85)
                  append (append (jagged-line points 9 '(0 0 0))
                                 (jagged-line points 4.5 '(255 225 50))))
          (rising-clouds passed 4 35 110 '(70 70 70) :start 0.3 :radius 17)))

(defmethod impact-parts ((effect (eql :thunder)) passed spread)
  (append (impact-parts :crash passed spread)
          (impact-parts :lightning passed spread)))

(defun snowflake (x y size part)
  "Return a flake of snow around X, Y with the opacity PART."
  (loop for (width color) in '((5 (30 110 200)) (2.5 (255 255 255)))
        append (loop for (dx dy) in '((0 1) (0.87 0.5) (0.87 -0.5))
                     collect (list :line (- x (* size dx)) (- y (* size dy))
                                   (+ x (* size dx)) (+ y (* size dy))
                                   width (faded color part)))))

(defun icicle (x y height lean part)
  "Return a spike of ice, that stands at X, Y and is HEIGHT high. Its top is moved by LEAN."
  (loop for (color grow) in '(((20 70 140) 3.5) ((150 210 250) 0) ((235 250 255) -4))
        append (loop for i from 0 below 5
                     for low = (/ i 5)
                     for high = (/ (1+ i) 5)
                     for width = (+ (* 20 (- 1 low)) grow grow)
                     when (> width 1)
                       collect (list :line (+ x (* lean low)) (- y (* height low))
                                     (+ x (* lean high)) (- y (* height high))
                                     width (faded color part)))))

(defmethod impact-parts ((effect (eql :ice)) passed spread)
  ;; ice grows out of the ground, and it snows
  (let ((rest (- 1 (span passed 0.75 1))))
    (append (list (list :circle 0 10 (* (+ 60 (* 0.9 spread)) (sqrt (span passed 0 0.2)))
                        (faded '(170 220 255) (* 0.45 rest))))
            (loop for (x y) in (sort (append (around 9 (* 0.9 (max 60 spread)) :flat 0.7)
                                             (around 5 (* 0.35 (max 60 spread)) :turn 0.15))
                                     #'< :key #'second)
                  for number from 0
                  for start = (* 0.15 (chance-number 61 number))
                  for height = (* (+ 45 (* 50 (chance-number 62 number)))
                                  (smooth (span passed start (+ start 0.15))))
                  when (> height 1)
                    append (icicle x (+ y 40) height (* 0.12 x) rest))
            (loop for number from 0 below 12
                  for x = (* (+ 60 (* 0.9 spread)) (scattered number 12))
                  for way = (mod (+ passed (chance-number 64 number)) 1)
                  append (snowflake (+ x (* 12 (sin (+ number (* 9 passed)))))
                                    (+ -150 (* 210 way))
                                    (+ 9 (* 6 (chance-number 65 number)))
                                    (* rest (min 1 (* 4 (- 1 way)) (* 4 way))))))))

(defmethod impact-parts ((effect (eql :healing)) passed spread)
  ;; crosses rise, and a green light shines
  (append (list (list :circle 0 0 (+ 50 (* 40 (sin (* pi passed))))
                      (faded '(90 220 120) (* 0.4 (sin (* pi passed))))))
          (loop for number from 0 below 8
                for start = (* 0.06 number)
                for way = (span passed start (+ start 0.55))
                for x = (* 75 (scattered number 8))
                for y = (- 60 (* 150 way))
                for size = (+ 9 (* 7 (chance-number 72 number)))
                when (< 0 way 1)
                  append (loop for (width grow color) in '((11 2.5 (0 70 30)) (6 0 (70 215 110)))
                               append (loop for (dx dy) in '((1 0) (0 1))
                                            for length = (+ size grow)
                                            collect (list :line (- x (* length dx)) (- y (* length dy))
                                                          (+ x (* length dx)) (+ y (* length dy))
                                                          width (faded color (* 2 (- 1 way)))))))))

(defun muzzle-parts (passed)
  "Return the smoke and the flash, where a cannon is fired, if PASSED (from 0 to 1) is over."
  (append (rising-clouds passed 6 40 70 '(225 225 225) :start 0 :radius 24)
          (flash-star 0 0 (* 55 (sin (* pi (span passed 0 0.25)))))))

;;; The words

(defun word-size (passed)
  "Return, how large a word is, if PASSED of its effect is over: it pops up, and is a bit too large at
first. At the end, it vanishes."
  (let ((growing (span passed 0 0.15)))
    (* (+ growing (* 0.35 (sin (* pi (span passed 0.05 0.3)))))
       (- 1 (span passed 0.9 1)))))

(defparameter +burst-spikes+ 13
  "How many spikes the bubbles of words have.")

(defun burst-points (width height)
  "Return the points of a bubble with spikes around 0, 0. WIDTH and HEIGHT are half of its size without
the spikes."
  (loop for i from 0 below (* 2 +burst-spikes+)
        for angle = (/ (* pi i) +burst-spikes+)
        for factor = (if (evenp i)
                         (+ 1.25 (* 0.3 (chance-number 81 i)))
                         1)
        collect (list (* width factor (cos angle)) (* height factor (sin angle)))))
