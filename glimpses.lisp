(in-package :the-world)

;;; Glimpses: actors, that have nothing to do, make short moves now and then: they wink,
;;; shrug or raise their hat. Like the animals in sights.lisp, they are only something to
;;; look at and no part of the world. When they happen follows from the id of the actor and
;;; the time alone. How they are drawn is part of gui.lisp.

(defparameter +glimpses+
  '((:swordsman (:wink 1.6) (:salute 2.6))
    (:orc       (:fart 2.4) (:shrug 1.8))
    (:amazon    (:raise-spear 2.4) (:wave-spear 3.0))
    (:elf       (:draw-bow 4.5) (:cower 2.2) (:jump-aside 2.2))
    (:wizard    (:raise-hat 2.8))
    (:farmer    (:yawn 3.0) (:lift-fork 2.4) (:look-around 7.0))
    (:dragon    (:flap 2.4))
    (:dwarf     (:swear 2.6) (:turn-around 6.0)))
  "Kind of actor -> list of its short moves and how many seconds they take. Without any
entry, it always stands still.")

(defparameter +glimpse-pause+ 25
  "Each idle actor makes one of its moves during that many seconds.")

(defparameter +glimpse-zoom+ 0.2
  "If the map is smaller than this, nobody makes such moves.")

(defparameter +constant-motions+
  '((:colibri :flutter 0.5))
  "Kind of actor -> what it does all the time, whatever else it does, and how many seconds it takes,
until it starts again.")

(defun constant-motion (kind id time)
  "Return the motion of KIND in +CONSTANT-MOTIONS+ or nil, and as second value, how much of it has
passed at TIME from 0 to 1. It isn't the same for all actors, therefore the ID is needed."
  (destructuring-bind (&optional motion duration) (rest (assoc kind +constant-motions+))
    (when motion
      (values motion (mod (+ (/ time duration) (chance-number 1 id)) 1)))))

(defparameter +building-glimpses+
  '((:farm (:cow-runs 8) (:cow-moos 3.5) (:cows-chase 9)))
  "Like +GLIMPSES+, but for finished buildings: what moves in their images.")

(defun building-number (building)
  "Return a number, that is another one for each BUILDING, like the id of an actor."
  (destructuring-bind (x y) (coords building)
    (+ (* 10000 x) y)))

(defun current-glimpse (kind id time since &optional (table +glimpses+))
  "Return the move of TABLE, that the actor of KIND with ID makes at TIME, or nil.
The second value is, how much of it has passed from 0 to 1. The actor is idle SINCE that
time: it doesn't start in the middle of a move."
  (let ((glimpses (rest (assoc kind table))))
    (when glimpses
      ;; the actors don't move all at once
      (multiple-value-bind (turn seconds)
          (floor (+ time (* +glimpse-pause+ (chance-number 1 id))) +glimpse-pause+)
        (destructuring-bind (motion duration)
            (elt glimpses (floor (* (length glimpses) (chance-number 2 id turn))))
          (let ((passed (- seconds
                           (* (chance-number 3 id turn) (- +glimpse-pause+ duration)))))
            (when (and (<= 0 passed duration)
                       (<= since (- time passed)))
              (values motion (/ passed duration)))))))))

;;; An image is cut into pieces, that are moved, and some lines and circles are added. All
;;; numbers are pixels of the image of the actor in actors_sheet.png, 160 wide and high.

(defgeneric glimpse-parts (motion passed)
  (:documentation "Return a list of what to draw for an actor, the first one first, if
PASSED (from 0 to 1) of MOTION is over. Each is one of:
(:piece (x y width height) &key dx dy angle pivot stretch opacity)
   This piece of the image, moved by DX, DY, turned by ANGLE (in degrees, clockwise) around
   the point PIVOT and stretched from there by the two factors STRETCH. If the first one is
   negative, the piece is mirrored. OPACITY is from 0 to 255.
(:line x1 y1 x2 y2 width color)
(:circle x y radius color)
(:bubble x y text)
   TEXT, that somebody says, around the point X, Y.
   COLOR is a list of red, green, blue and optionally the opacity from 0 to 255."))

(defparameter +feet+ '(80 150)
  "The point between the feet in the images of actors.")

(defun pieces (&rest areas)
  "Return parts, that show these AREAS of the image, where they are."
  (mapcar (lambda (area) (list :piece area)) areas))

(defun between (from to part)
  "Return the point, that is PART (from 0 to 1) of the way FROM one point TO another."
  (mapcar (lambda (a b) (+ a (* part (- b a)))) from to))

(defun turned (point pivot angle)
  "Return POINT turned by ANGLE (in degrees, clockwise) around PIVOT."
  (destructuring-bind (dx dy) (mapcar #'- point pivot)
    (let* ((radians (* angle (/ pi 180)))
           (sine (sin radians))
           (cosine (cos radians)))
      (mapcar #'+ pivot (list (- (* cosine dx) (* sine dy))
                              (+ (* sine dx) (* cosine dy)))))))

(defun span (passed start end)
  "Return, how much of the time from START to END is over, from 0 to 1."
  (max 0 (min 1 (/ (- passed start) (- end start)))))

(defun smooth (part)
  "Return PART (from 0 to 1), but starting and ending slowly."
  (* part part (- 3 (* 2 part))))

(defun arm (shoulder hand)
  "Return parts for a white arm with a black border from SHOULDER to HAND."
  (loop for (width color) in '((10 (0 0 0)) (6 (255 255 255)))
        append (list (list* :circle (append shoulder (list (/ width 2) color)))
                     (list* :line (append shoulder hand (list width color))))
        collect (list* :circle (append hand (list (1+ (/ width 2)) color)))))

(defmethod glimpse-parts ((motion (eql :wink)) passed)
  (let* ((neck '(80 69))
         (angle (* 8 (fading passed 0.25)))
         (spark (* 6 (sin (* pi (span passed 0.3 0.6))))))
    (flet ((line (from to)
             (append '(:line) (turned from neck angle) (turned to neck angle)
                     '(2 (0 0 0)))))
      (append (pieces '(0 70 160 90))
              (list (list :piece '(0 0 160 70) :angle angle :pivot neck))
              (when (< 0.25 passed 0.7)
                (list (append '(:circle) (turned '(76 57) neck angle)
                              '(4 (255 255 255)))
                      (line '(72 57) '(76 59))
                      (line '(76 59) '(80 57))))
              (when (plusp spark)
                (list (line (list (- 60 spark) 48) (list (+ 60 spark) 48))
                      (line (list 60 (- 48 spark)) (list 60 (+ 48 spark)))))))))

(defmethod glimpse-parts ((motion (eql :salute)) passed)
  ;; the sword swings from the ground to the front of the face
  (let* ((part (fading passed 0.3))
         (hand (between '(108 95) '(104 74) part)))
    (append (pieces '(0 0 96 160) '(96 0 64 69) '(119 69 41 78) '(96 147 64 13))
            (arm '(95 76) hand)
            ;; the pommel is beside the old arm
            (loop for area in '((105 82 14 14) (99 96 20 51))
                  collect (list :piece area
                                :dx (- (first hand) 108) :dy (- (second hand) 95)
                                :pivot '(108 95) :angle (* -180 part))))))

(defmethod glimpse-parts ((motion (eql :fart)) passed)
  (append (pieces '(0 148 160 12))
          (list (list :piece '(0 0 160 148)
                      :pivot +feet+ :angle (* 7 (fading passed 0.2))))
          (loop for number from 0 below 5
                for way = (span passed (+ 0.15 (* 0.09 number)) (+ 0.6 (* 0.09 number)))
                when (< 0 way 1)
                  collect (list :circle
                                (- 58 (* 52 way))
                                (- 122 (* (- (* 14 number) 16) way))
                                (+ 4 (* 11 way))
                                (list 140 165 50 (round (* 210 (- 1 way))))))))

(defmethod glimpse-parts ((motion (eql :shrug)) passed)
  (let* ((part (fading passed 0.3))
         (up (* -9 part)))
    (append (pieces '(60 66 42 94) '(0 120 60 40) '(102 134 58 26) '(0 0 60 56)
                    '(102 0 58 36))
            ;; the shoulders rise and the hands turn outwards
            (list (list :piece '(0 56 60 64)
                        :dy up :pivot '(57 72) :angle (* 14 part))
                  (list :piece '(60 66 7 14) :dy up)
                  (list :piece '(93 66 9 14) :dy up)
                  (list :piece '(102 36 58 98)
                        :dy up :pivot '(103 72) :angle (* -10 part))
                  (list :piece '(60 0 42 66) :dy (* 3 part))))))

(defun spear-parts (up angle)
  "Return the parts of an amazon, who holds the spear UP and turned by ANGLE."
  (let ((hand (list 102 (- 96 up))))
    (append (pieces '(0 0 98 160) '(98 45 3 45) '(98 98 2 50) '(98 148 62 12))
            ;; hair, where the arm was
            (when (plusp up)
              '((:line 94 78 99 90 9 (0 0 0))))
            (loop for area in '((98 0 62 45) (101 45 59 45) (100 98 60 50) (98 90 62 8))
                  collect (list :piece area :dy (- up) :pivot '(102 96) :angle angle))
            (when (plusp up)
              (arm '(92 76) hand)))))

(defmethod glimpse-parts ((motion (eql :raise-spear)) passed)
  ;; up twice
  (spear-parts (* 30 (max (fading (span passed 0 0.45) 0.4)
                          (fading (span passed 0.45 1) 0.3)))
               0))

(defmethod glimpse-parts ((motion (eql :wave-spear)) passed)
  (let ((part (fading passed 0.2)))
    (spear-parts (* 34 part) (* 20 part (sin (* 6 pi passed))))))

(defmethod glimpse-parts ((motion (eql :cower)) passed)
  (let ((part (fading passed 0.2)))
    (list (list :piece '(0 0 160 160)
                :pivot +feet+
                :stretch (list (+ 1 (* 0.12 part)) (- 1 (* 0.38 part)))
                ;; it trembles
                :dx (* 1.5 part (sin (* 40 pi passed)))))))

(defmethod glimpse-parts ((motion (eql :jump-aside)) passed)
  ;; away with one jump and back with another
  (let ((away (span passed 0.1 0.3))
        (back (span passed 0.7 0.9)))
    (list (list :piece '(0 0 160 160)
                :dx (* -50 (- away back))
                :dy (* -28 (+ (sin (* pi away)) (sin (* pi back))))))))

(defmethod glimpse-parts ((motion (eql :raise-hat)) passed)
  (let ((reach (fading passed 0.25))
        (lift (* 26 (fading (span passed 0.22 0.78) 0.3))))
    (append (when (plusp lift)
              ;; nobody has seen the top of this head before
              '((:circle 80 56 12 (0 0 0)) (:circle 80 56 10 (255 255 255))))
            (pieces '(0 0 63 48) '(0 48 54 7) '(0 55 160 105))
            ;; the robe, where the arm was
            (when (plusp reach)
              (list (list :piece '(91 112 10 36) :dy -38)))
            (list (list :piece '(63 0 97 48) :dy (- lift))
                  (list :piece '(54 48 106 7) :dy (- lift))
                  ;; the arm with its hand reaches for the brim and follows the hat
                  (list :piece '(86 76 16 36)
                        :pivot '(94 78) :angle (* -168 reach)
                        :stretch (list 1 (+ 1 (/ lift 32))))))))

(defun arrow-parts (x y angle)
  "Return the lines of an arrow, that is held at its end at X, Y and points to the right, turned by
ANGLE."
  (loop for (from-x from-y to-x to-y) in '((0 0 36 0) (31 -4 36 0) (31 4 36 0)
                                           ;; the feathers
                                           (2 0 -2 -4) (2 0 -2 4) (6 0 2 -4) (6 0 2 4))
        collect (append '(:line)
                        (turned (list (+ x from-x) (+ y from-y)) (list x y) angle)
                        (turned (list (+ x to-x) (+ y to-y)) (list x y) angle)
                        '(2 (0 0 0)))))

(defmethod glimpse-parts ((motion (eql :draw-bow)) passed)
  ;; One hand fetches an arrow from behind the shoulder and lays it on the string, while the
  ;; other one raises the bow. Then it is stretched.
  (let* ((reach (smooth (span passed 0 0.14)))
         (fetch (smooth (span passed 0.17 0.28)))
         (lay (smooth (span passed 0.28 0.46)))
         (back (smooth (span passed 0.87 1)))
         (raise (- (smooth (span passed 0.24 0.42)) back))
         (pull (fading (span passed 0.5 0.87) 0.35))
         (dx (* 13 raise))
         (dy (* -10 raise))
         (string-x (+ 101 dx))
         ;; where the string and the end of the arrow are held
         (held (list (- string-x (* 16 pull)) (+ 84 dy)))
         (shoulder '(66 78))
         ;; the arm goes on in the same direction, over the head, until it is at the string
         (angle (if (plusp back)
                    (* -97 (- 1 back))
                    (+ (* 165 reach) (* 98 lay))))
         ;; the elbow is bent, while the hand is behind the shoulder
         (stretch (+ 1 (* -0.4 reach) (* 0.4 fetch) (* 0.12 lay) (* -0.12 back) (* -0.1 pull)))
         (hand (turned (list 66 (+ 78 (* 31 stretch))) shoulder angle))
         (arrow (when (and (< 0.14 passed) (or (< passed 0.51) (plusp pull)))
                  (destructuring-bind (x y) (between hand held (expt lay 3))
                    (arrow-parts x y (* 62 (- 1 lay)))))))
    (append (unless (plusp lay)
              ;; it is still behind the back
              arrow)
            (pieces '(0 0 160 42) '(0 42 97 118) '(97 48 3 32) '(97 80 6 80)
                    '(103 118 57 42))
            ;; the cloak, where the arms were
            (when (plusp raise)
              '((:piece (92 113 10 26) :dy -36) (:piece (92 113 10 26) :dy -26)))
            (when (< 0 passed 1)
              '((:piece (58 113 10 25) :dy -25)))
            (list (list :piece '(97 42 63 6) :dx dx :dy dy)
                  (list :piece '(103 48 57 70) :dx dx :dy dy))
            (if (plusp raise)
                (list (append (list :line string-x (+ 47 dy)) held '(1.5 (0 0 0)))
                      (append '(:line) held (list (+ 104 dx) (+ 116 dy) 1.5 '(0 0 0))))
                (pieces '(100 48 3 32)))
            (when (plusp lay)
              arrow)
            (list (list :piece '(92 74 11 39) :pivot '(94 78) :angle (* -95 raise))
                  (list :piece '(58 74 10 39)
                        :pivot shoulder :angle angle :stretch (list 1 stretch))))))

(defmethod glimpse-parts ((motion (eql :yawn)) passed)
  (let* ((part (fading passed 0.3))
         (neck '(80 70))
         (angle (* -7 part)))
    (flet ((eye (x)
             (list (append '(:circle) (turned (list x 59) neck angle) '(3 (255 255 255)))
                   (append '(:line) (turned (list (- x 3) 59) neck angle)
                           (turned (list (+ x 3) 59) neck angle) '(1.5 (0 0 0))))))
      (append (pieces '(0 70 96 90) '(96 116 64 44) '(0 0 57 70))
              (when (plusp part)
                ;; the shadow, where the arm was
                '((:line 94 80 94 113 5 (0 0 0))))
              (list (list :piece '(57 0 103 70) :pivot neck :angle angle)
                    ;; the arm is stretched
                    (list :piece '(92 70 68 46) :pivot '(95 77) :angle (* -115 part)))
              (when (> part 0.2)
                (append (eye 76) (eye 83)
                        (list (append '(:circle) (turned '(79 65) neck angle)
                                      (list (* 4.5 part) '(0 0 0))))))))))

(defmethod glimpse-parts ((motion (eql :lift-fork)) passed)
  ;; up twice, the arm turns around the shoulder and takes the fork with it
  (let* ((angle (* 50 (max (fading (span passed 0 0.5) 0.35)
                           (fading (span passed 0.5 1) 0.35))))
         (shoulder '(66 76))
         (hand '(54 100))
         (way (mapcar #'- (turned hand shoulder angle) hand)))
    (append (pieces '(62 0 98 70) '(56 40 6 30) '(66 70 94 90) '(57 107 9 53) '(0 150 57 10))
            (loop for area in '((0 0 62 40) (0 40 56 53) (0 107 57 43))
                  collect (list :piece area :dx (first way) :dy (second way)))
            (loop for area in '((55 70 11 23) (0 93 66 14))
                  collect (list :piece area :pivot shoulder :angle angle)))))

(defun farmer-arm (hand mirrored-p)
  "Return the parts of the right arm of a farmer, bent, so that it reaches HAND, or of the left one, if
MIRRORED-P. The elbow points away from the body."
  (flet ((side (point)
           (if mirrored-p
               (list (- 160 (first point)) (second point))
               point))
         (direction (from to)
           (* (/ 180 pi) (atan (- (second to) (second from)) (- (first to) (first from))))))
    ;; where they are in the image
    (let* ((shoulder '(95 77))
           (elbow '(100 95))
           (wrist '(98 110))
           (upper (distance shoulder elbow))
           (lower (distance elbow wrist))
           (target (side hand))
           (reach (max 6 (min (distance shoulder target) (- (+ upper lower) 0.1))))
           ;; the law of cosines
           (bend (* (/ 180 pi)
                    (acos (/ (- (+ (* upper upper) (* reach reach)) (* lower lower))
                             (* 2 upper reach)))))
           (upper-direction (- (direction shoulder target) bend))
           (new-elbow (turned (list (+ (first shoulder) upper) (second shoulder))
                              shoulder upper-direction)))
      (loop for (areas from to place)
              ;; without the edge of the apron beside it
              in (list (list '((90 70 17 13) (95 83 12 12)) shoulder elbow shoulder)
                       (list '((96 93 11 13) (93 105 14 11)) elbow wrist new-elbow))
            for new-direction in (list upper-direction (direction new-elbow target))
            for angle = (- new-direction (direction from to))
            for (dx dy) = (mapcar #'- (side place) from)
            append (loop for area in areas
                         collect (list :piece area
                                       :pivot from :dx dx :dy dy
                                       :angle (if mirrored-p (- angle) angle)
                                       :stretch (if mirrored-p '(-1 1) '(1 1))))))))

(defun fork-parts (hand angle ground)
  "Return the lines of the fork of a farmer, held by HAND and turned by ANGLE. Nothing of it is seen
below GROUND."
  (destructuring-bind (x y) hand
    (loop for (from to width color)
            in '(((0 -69) (0 50) 4 (0 0 0)) ((0 -67) (0 49) 1.5 (255 255 255))
                 ((-9 -69) (9 -69) 2.5 (0 0 0)) ((-8 -69) (-8 -87) 2.5 (0 0 0))
                 ((0 -69) (0 -87) 2.5 (0 0 0)) ((8 -69) (8 -87) 2.5 (0 0 0)))
          collect (append '(:line)
                          (loop for (dx dy) in (list from to)
                                for (px py) = (turned (list (+ x dx) (+ y dy)) hand angle)
                                append (list px (min py ground)))
                          (list width color)))))

(defmethod glimpse-parts ((motion (eql :look-around)) passed)
  ;; The farmer turns the fork, rams it into the ground, puts the hands on the hips and looks to
  ;; both sides. Then everything goes back.
  (flet ((way (start end)
           ;; there and back again
           (- (smooth (span passed start end))
              (smooth (span passed (- 1 end) (- 1 start))))))
    (let* ((lift (way 0 0.08))
           (turn (way 0.05 0.17))
           (ram (way 0.18 0.22))
           (rest (way 0.24 0.32))
           (grip (list (- 54 (* 20 lift)) (+ (- 100 (* 48 lift)) (* 20 ram))))
           ;; how far it looks to the right, and to the left, if it is negative
           (look (- (fading (span passed 0.5 0.66) 0.2)
                    (+ (fading (span passed 0.34 0.5) 0.2)
                       (* 0.7 (fading (span passed 0.66 0.76) 0.3))))))
      (if (< 0 passed 1)
          (append (pieces '(62 0 98 16) '(66 70 24 90) '(90 116 70 44) '(57 107 9 53)
                          '(0 150 57 10))
                  ;; the shadows, where the arms were
                  '((:line 91 84 92 112 4 (0 0 0)))
                  (fork-parts grip (* -180 turn) 151)
                  ;; the hat and the head
                  (loop for area in '((62 30 45 15) (56 45 51 25))
                        collect (list :piece area
                                      :pivot '(80 70) :dx (* 3 look)
                                      ;; the face looks to the left in the image
                                      :stretch (list (if (> look 0.3) -1 1) 1)))
                  (farmer-arm (between grip '(70 104) rest) t)
                  (farmer-arm (between '(98 110) '(90 104) rest) nil))
          (pieces '(0 0 160 160))))))

(defmethod glimpse-parts ((motion (eql :flap)) passed)
  ;; three times, its body rises, while the wings go down
  (let* ((down (expt (sin (* 3 pi passed)) 2))
         (dy (* -8 down)))
    (append (loop for area in '((74 0 28 84) (102 36 32 48) (134 52 26 32) (0 84 160 76))
                  collect (list :piece area :dy dy))
            ;; the wing behind the head is folded
            (list (list :piece '(102 0 58 36)
                        :dy dy :pivot '(102 36) :stretch (list 1 (- 1 (* 0.8 down))))
                  (list :piece '(134 36 26 16)
                        :dy dy :pivot '(134 36) :stretch (list (- 1 (* 0.7 down)) 1))
                  (list :piece '(0 0 74 84)
                        :dy dy :pivot '(70 82) :angle (* -55 down))))))

(defparameter +wing-beats+ 7
  "How often the wings of a colibri go up and down during :FLUTTER.")

(defmethod glimpse-parts ((motion (eql :flutter)) passed)
  ;; the wings are at several places at once, so nobody can see them clearly
  (append (pieces '(0 82 160 78) '(55 75 13 7) '(83 61 77 21))
          ;; the back, where the wings were
          '((:line 66 78 85 75 2 (0 0 0)))
          (loop for part from 0 below 5
                for beat = (sin (* 2 pi (+ (* +wing-beats+ passed) (* 0.13 part))))
                for opacity = (- 125 (* 18 part))
                collect (list :piece '(80 16 28 47) :opacity opacity
                              :pivot '(84 70) :angle (+ 25 (* 50 beat)))
                collect (list :piece '(44 12 38 71) :opacity opacity
                              :pivot '(74 81) :angle (- (* -50 beat) 25)))))

(defmethod glimpse-parts ((motion (eql :swear)) passed)
  ;; it stamps its feet
  (let ((rage (fading passed 0.2)))
    (append (list (list :piece '(0 0 160 160)
                        :dx (* 2 rage (sin (* 30 pi passed)))
                        :dy (* -7 rage (abs (sin (* 7 pi passed))))))
            (when (< 0.1 passed 0.9)
              '((:bubble 80 24 "#@%&!!"))))))

(defmethod glimpse-parts ((motion (eql :turn-around)) passed)
  ;; it looks around in this terrible world without a ceiling, to the left and to the right
  (flet ((side (time)
           (- 1 (* 2 (span passed time (+ time 0.05))))))
    (let ((width (* (side 0.05) (side 0.45) (side 0.55) (side 0.92))))
      (append (list (list :piece '(0 0 160 160)
                          :pivot +feet+
                          :stretch (list (if (minusp width) (min width -0.05) (max width 0.05))
                                         1)))
              (cond
                ((< 0.12 passed 0.42) '((:bubble 80 24 "Too much sky!")))
                ((< 0.62 passed 0.9) '((:bubble 80 24 "#@%&!!"))))))))

;;; The cows of the farm. Their image is a piece of the one of the farm in overlays_sheet.png,
;;; 256 wide and high.

(defparameter +cows+
  '((:areas ((22 160 49 35)) :center (46 178) :reach 72 :right-p t :mouth (66 172))
    (:areas ((71 183 45 20) (82 203 34 11)) :center (94 198) :reach 50 :mouth (76 194)))
  "The cows in the image of the farm: the AREAS, that show them, their CENTER, the REACH of their
way around the yard, if they look to the RIGHT, and where the MOUTH is.")

(defun remaining-areas (size holes)
  "Return areas, that show an image, SIZE wide and high, but for the areas HOLES."
  (let ((edges (sort (remove-duplicates
                      (list* 0 size (loop for (nil y nil height) in holes
                                          collect y collect (+ y height))))
                     #'<)))
    (loop for (top bottom) on edges
          while bottom
          append (loop with left = 0
                       for (x y width height) in (sort (copy-list holes) #'< :key #'first)
                       when (and (<= y top) (>= (+ y height) bottom))
                         when (> x left)
                           collect (list left top (- x left) (- bottom top)) into areas
                         end
                         and do
                            (setf left (+ x width))
                       finally
                          (return (if (< left size)
                                      (append areas (list (list left top (- size left)
                                                                (- bottom top))))
                                      areas))))))

(defun cow-parts (cow passed)
  "Return the parts for COW, one of +COWS+, if PASSED (from 0 to 1) of its way around the yard is
over."
  (destructuring-bind (&key areas center reach right-p &allow-other-keys) cow
    (let* ((angle (* 2 pi passed passed (- 3 (* 2 passed))))
           (running-p (< 0.001 passed 0.999))
           (rightwards-p (if running-p (< angle pi) right-p))
           (jumps (* 14 pi passed)))
      (loop for area in areas
            collect (list :piece area
                          :pivot center
                          :dx (* reach (- 1 (cos angle)))
                          :dy (- (* (if right-p 12 5) (sin angle))
                                 (if running-p (* 5 (abs (sin jumps))) 0))
                          :angle (if running-p (* 7 (sin jumps)) 0)
                          :stretch (list (if (eq (and rightwards-p t) right-p) 1 -1) 1))))))

(defun yard-parts ()
  "Return the parts of a farm without its cows."
  (apply #'pieces (remaining-areas 256 (loop for cow in +cows+
                                             append (getf cow :areas)))))

(defun farm-parts (first second)
  "Return the parts of a farm, if FIRST and SECOND (from 0 to 1) of the ways of both cows are over."
  (append (yard-parts)
          (cow-parts (first +cows+) first)
          (cow-parts (second +cows+) second)))

(defun moo (cow passed)
  "Return parts, that let COW, one of +COWS+, moo, while it stands still."
  (when (< 0 passed 1)
    (destructuring-bind (x y) (getf cow :mouth)
      (list (list :bubble (+ x 14) (- y 42) "Muuhhh")))))

(defmethod glimpse-parts ((motion (eql :cow-runs)) passed)
  (append (farm-parts (span passed 0 0.8) 0)
          (moo (first +cows+) (span passed 0.8 1))))

(defmethod glimpse-parts ((motion (eql :cow-moos)) passed)
  (let ((stretch (list 1 (+ 1 (* 0.08 (fading passed 0.3)))))
        (cow (second +cows+)))
    ;; it takes a deep breath
    (append (yard-parts)
            (cow-parts (first +cows+) 0)
            (loop for part in (cow-parts cow 0)
                  collect (append (list (first part) (second part))
                                  (list :pivot '(94 213) :stretch stretch)))
            (moo cow passed))))

(defmethod glimpse-parts ((motion (eql :cows-chase)) passed)
  (append (farm-parts (span passed 0 0.7) (span passed 0.05 0.8))
          (moo (first +cows+) (span passed 0.72 0.94))
          (moo (second +cows+) (span passed 0.8 1))))
