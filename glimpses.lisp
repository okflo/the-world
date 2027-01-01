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
    (:dwarf     (:swear 2.6) (:turn-around 6.0))
    (:caravan   (:wiggle-ears 3.5) (:bray 3.0)))
  "Kind of actor -> list of its short moves and how many seconds they take. Without any
entry, it always stands still.")

(defparameter +glimpse-pause+ 25
  "Each idle actor makes one of its moves during that many seconds.")

(defparameter +glimpse-zoom+ 0.2
  "If the map is smaller than this, nobody makes such moves.")

(defparameter +constant-motions+
  '((:colibri :flutter 0.5)
    (:ship :sails 3.0 :full-sails)
    (:paper-ship :paper-sail 2.4 :full-paper-sail))
  "Kind of actor -> what it does all the time, whatever else it does, how many seconds it takes, until
it starts again, and optionally, what it does instead, while it moves.")

(defparameter +building-motions+
  '((:trading-outpost :smoke 7.0))
  "Like +CONSTANT-MOTIONS+, but for finished buildings. It is drawn above their images.")

(defun constant-motion (kind id time &key moving-p (table +constant-motions+))
  "Return the motion of KIND in TABLE or nil, and as second value, how much of it has passed at TIME
from 0 to 1. It isn't the same for all actors, therefore the ID is needed. With MOVING-P, it is the one
for who is on the way."
  (destructuring-bind (&optional motion duration moving-motion) (rest (assoc kind table))
    (when motion
      (values (or (and moving-p moving-motion) motion)
              (mod (+ (/ time duration) (chance-number 1 id)) 1)))))

(defparameter +building-glimpses+
  '((:farm (:cow-runs 8) (:cow-moos 3.5) (:cows-chase 9))
    (:wizards-tower (:glimmer 6) (:explosion 3.5) (:glimmer 6))
    (:trading-outpost (:barrel-falls 14)))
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
(:person kind x y size parts)
   An actor of KIND with the same owner, drawn with PARTS and SIZE times as large, whose feet are at
   the point X, Y.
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
  (let ((back (smooth (span passed 0.87 1)))
        (pull (fading (span passed 0.5 0.87) 0.35)))
    (bow-parts :reach (smooth (span passed 0 0.14))
               :fetch (smooth (span passed 0.17 0.28))
               :lay (smooth (span passed 0.28 0.46))
               :back back
               :raise (- (smooth (span passed 0.24 0.42)) back)
               :pull pull
               :arrow-p (and (< 0.14 passed) (or (< passed 0.51) (plusp pull)))
               :moving-p (< 0 passed 1))))

(defun bow-parts (&key reach fetch lay back raise pull arrow-p (moving-p t))
  "Return the parts of an elf with a bow. All but the last two are from 0 to 1: how far the hand has
REACHed behind the shoulder, FETCHed an arrow, if ARROW-P, LAYed it on the string and gone BACK, how far
the bow is RAISEd and the string PULLed. MOVING-P is nil, if the arm is, where it is in the image."
  (let* ((dx (* 13 raise))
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
         (arrow (when arrow-p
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
            (when moving-p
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

;;; Caravans

(defparameter +donkeys+ '((-90 -62) (-45 -31) (0 0))
  "Where the donkeys of a caravan are in its image, compared with the first one of them, that is the
last one here.")

(defun ears (angle)
  "Return the parts for the ears of all donkeys, the one at the back turned by - ANGLE, the other one by
ANGLE."
  (loop for (dx dy) in +donkeys+
        append (loop for ((x y width height) (pivot-x pivot-y) sign)
                       in '(((128 87 10 21) (137 107) -1) ((138 87 10 21) (142 107) 1))
                     collect (list :piece (list (+ x dx) (+ y dy) width height)
                                   :pivot (list (+ pivot-x dx) (+ pivot-y dy))
                                   :angle (* sign angle)))))

(defun earless-parts (&rest holes)
  "Return the parts of a caravan without the ears of the donkeys and without the areas HOLES."
  (apply #'pieces
         (remaining-areas 160 (append (loop for (dx dy) in +donkeys+
                                            collect (list (+ 128 dx) (+ 87 dy) 20 21))
                                      holes))))

(defun donkey-face (blink-p)
  "Return the parts of the face of the first donkey, that looks at you. With BLINK-P, its eyes are
closed."
  (append '((:circle 141 114 11 (0 0 0)) (:circle 141 124 9.5 (0 0 0))
            (:circle 141 114 9 (255 255 255))
            ;; the nose
            (:circle 141 125 7.5 (70 70 70))
            (:circle 138 125 1.4 (255 255 255)) (:circle 144 125 1.4 (255 255 255)))
          (if blink-p
              '((:line 135 113 139 113 1.5 (0 0 0)) (:line 143 113 147 113 1.5 (0 0 0)))
              '((:circle 137 113 2 (0 0 0)) (:circle 145 113 2 (0 0 0))))))

(defmethod glimpse-parts ((motion (eql :wiggle-ears)) passed)
  ;; the first donkey turns its head to you meanwhile
  (let ((angle (* 20 (fading passed 0.2) (sin (* 12 pi passed))))
        (looks-p (< 0.25 passed 0.8)))
    (append (if looks-p
                ;; without the nose at the side
                (earless-parts '(147 108 13 20))
                (earless-parts))
            (ears angle)
            (when looks-p
              (donkey-face (< 0.5 passed 0.56))))))

(defmethod glimpse-parts ((motion (eql :bray)) passed)
  ;; the first one raises its head, and the others lay back their ears
  (let ((lift (fading passed 0.2))
        (shake (* 2 (sin (* 24 pi passed)))))
    (append (earless-parts '(136 108 24 20))
            (butlast (ears (* -16 (fading passed 0.2))) 2)
            (loop for area in '((128 87 10 21) (138 87 10 21) (136 108 24 20))
                  collect (list :piece area
                                :pivot '(137 122)
                                :angle (* lift (+ -24 shake))))
            (when (< 0.15 passed 0.85)
              '((:bubble 104 22 "IAAAHHH!"))))))

;;; Ships: the wind is always in their sails

(defparameter +sails+
  '((36 39 23 17) (33 60 30 19) (40 84 25 20)
    (69 18 29 22) (66 46 34 23) (65 76 38 26)
    (105 32 25 18) (102 55 33 21) (103 81 34 22)
    (138 44 16 47))
  "The areas of the sails in the image of a ship, without their yards.")

(defparameter +paper-sail+ '(55 50 55 60)
  "The area of the sail in the image of a paper ship.")

(defun slices (area height function)
  "Cut AREA into slices of HEIGHT. Return a list of parts with the properties, that FUNCTION returns for
the middle of each slice, from 0 (at the top) to 1."
  (destructuring-bind (x y width whole) area
    (loop for top from 0 below whole by height
          for its-height = (min height (- whole top))
          collect (list* :piece (list x (+ y top) width its-height)
                         (funcall function (/ (+ top (/ its-height 2)) whole))))))

(defun sail-parts (passed strength flutter)
  "Return the parts of a ship, whose sails are blown up by STRENGTH, more or less by FLUTTER, compared
with their width."
  (append (apply #'pieces (remaining-areas 160 +sails+))
          (loop for sail in +sails+
                for number from 0
                append (let ((phase (* 0.13 number)) (sail sail))
                         (slices sail 3
                                 (lambda (place)
                                   (list :pivot (subseq sail 0 2)
                                         ;; the ends of the sail are fastened
                                         :stretch
                                         (list (+ 1 (* (sin (* pi place))
                                                       (+ strength
                                                          (* flutter
                                                             (sin (* 2 pi (- (+ passed phase)
                                                                             (* 0.4 place))))))))
                                               1))))))))

(defmethod glimpse-parts ((motion (eql :sails)) passed)
  (sail-parts passed 0.05 0.05))

(defmethod glimpse-parts ((motion (eql :full-sails)) passed)
  (sail-parts passed 0.2 0.06))

(defun paper-sail-parts (passed strength flutter)
  "Return the parts of a paper ship, whose sail is bent by STRENGTH pixels, more or less by FLUTTER."
  (append (apply #'pieces (remaining-areas 160 (list +paper-sail+)))
          (slices +paper-sail+ 2
                  (lambda (place)
                    (list :dx (* (sin (* pi place))
                                 (+ strength (* flutter (sin (* 2 pi (- passed (* 0.4 place))))))))))))

(defmethod glimpse-parts ((motion (eql :paper-sail)) passed)
  (paper-sail-parts passed 1.5 1.5))

(defmethod glimpse-parts ((motion (eql :full-paper-sail)) passed)
  (paper-sail-parts passed 7 2))

;;; The wizards' tower. Like the farm, the image of a building is 256 wide and high.

(defun star (x y size color)
  "Return the lines of a star around X, Y."
  (loop for (dx dy width) in '((1 0 2.5) (0 1 2.5) (0.4 0.4 1.5) (0.4 -0.4 1.5))
        collect (list :line (- x (* size dx)) (- y (* size dy)) (+ x (* size dx)) (+ y (* size dy))
                      width color)))

(defparameter +glimmer+
  '((70 30 11) (196 52 13) (52 92 9) (204 108 10) (78 128 12) (186 150 9) (60 168 10)
    (150 20 9) (210 190 11) (88 66 8) (178 84 8) (44 138 8))
  "The stars around the wizards' tower: their places and sizes.")

(defmethod glimpse-parts ((motion (eql :glimmer)) passed)
  (append (pieces '(0 0 256 256))
          (loop for (x y size) in +glimmer+
                for number from 0
                for part = (sin (* pi (span passed (* 0.05 number) (+ 0.42 (* 0.05 number)))))
                for color = (elt '((130 70 220) (250 205 40) (70 130 230)) (mod number 3))
                when (> part 0.01)
                  append (cons (list :circle x y (* 1.3 size part)
                                     (append color (list (round (* 50 part)))))
                               (star x y (* size part) color)))))

(defun puff (x y radius opacity)
  "Return the circles of a small cloud of smoke around X, Y."
  (list (list :circle x y radius (list 0 0 0 (round opacity)))
        (list :circle x y (* 0.82 radius) (list 255 255 255 (round opacity)))))

(defmethod glimpse-parts ((motion (eql :explosion)) passed)
  ;; something went wrong again: a flash in the window, the roof hops, and smoke comes out
  (let* ((flash (sin (* pi (span passed 0.06 0.3))))
         (hop (sin (* pi (span passed 0.08 0.34))))
         (shake (* 3 (- 1 (span passed 0.06 0.5)) (if (> passed 0.06) 1 0)
                   (sin (* 60 pi passed))))
         (roof '(86 0 86 76)))
    (if (< 0 passed 1)
        (append (when (plusp flash)
                  (list (list :circle 124 72 (* 24 flash) '(130 70 220 255))
                        (list :circle 124 72 (* 14 flash) '(255 235 120 255))))
                (loop for (nil area) in (apply #'pieces (remaining-areas 256 (list roof)))
                      collect (list :piece area :dx shake))
                (list (list :piece roof :pivot '(150 74) :dx shake
                                        :dy (* -20 hop) :angle (* 9 hop)))
                (when (plusp flash)
                  (append (star 118 108 (* 32 flash) '(255 220 60))
                          (list (list :circle 118 108 (* 10 flash) '(255 250 200)))))
                (loop for number from 0 below 9
                      for start = (+ 0.1 (* 0.045 number))
                      for way = (span passed start (+ start 0.45))
                      for side = (if (evenp number) -1 1)
                      when (< 0 way 1)
                        append (puff (+ 122 (* side (+ 14 (* (+ 24 (* 5 number)) way))))
                                     (- (if (< (mod number 3) 1) 104 72) (* 44 way))
                                     (+ 5 (* 10 way))
                                     (* 230 (- 1 (* way way)))))
                (when (< 0.45 passed 0.9)
                  '((:bubble 176 128 "Oops!"))))
        (pieces '(0 0 256 256)))))

;;; The trading outpost

(defmethod glimpse-parts ((motion (eql :smoke)) passed)
  ;; only the smoke, it is drawn above the image
  (loop for number from 0 below 6
        for way = (mod (+ passed (/ number 6)) 1)
        append (puff (+ 93 (* 26 way way) (* 3 (sin (* 2 pi (+ passed (/ number 3))))))
                     (- 42 (* 32 way))
                     (+ 2.5 (* 7 way))
                     (* 220 (min 1 (* 8 way)) (- 1 way)))))

(defparameter +barrel+ '(202 189 39 44)
  "The area of the barrel in the image of the trading outpost.")

(defparameter +goods+
  '((206 246 (205 50 45)) (247 245 (250 205 40)) (221 249 (205 50 45)) (191 248 (90 160 60))
    (235 249 (205 50 45)))
  "What is in the barrel: where it rolls to, and its color.")

(defun farmer-without-fork (left-hand right-hand)
  "Return the parts of a farmer without the fork, whose hands are at these points."
  (append (pieces '(62 30 45 15) '(56 45 51 25) '(66 70 24 90) '(90 116 70 44) '(57 107 9 53))
          '((:line 91 84 92 112 4 (0 0 0)))
          (farmer-arm left-hand t)
          (farmer-arm right-hand nil)))

(defun mirrored-part (part)
  "Return PART of the image of an actor, mirrored, so that it looks to the other side."
  (flet ((side (x) (- 160 x)))
    (ecase (first part)
      (:piece
       (destructuring-bind (area &key (dx 0) (dy 0) (angle 0) (pivot '(0 0)) (stretch '(1 1))
                                   (opacity 255))
           (rest part)
         (list :piece area :pivot pivot
                           :dx (- (side (+ (first pivot) dx)) (first pivot))
                           :dy dy :angle (- angle) :opacity opacity
                           :stretch (list (- (first stretch)) (second stretch)))))
      (:line
       (destructuring-bind (x1 y1 x2 y2 &rest rest) (rest part)
         (list* :line (side x1) y1 (side x2) y2 rest)))
      (:circle
       (list* :circle (side (second part)) (cddr part)))
      ;; it still has to be readable
      (:bubble
       (list* :bubble (side (second part)) (cddr part))))))

(defun helper (passed)
  "Return the nice person, who cleans up, if PASSED (from 0 to 1) of the whole accident is over, or nil,
if nobody is there."
  (let* ((there (smooth (span passed 0.28 0.42)))
         (back (smooth (span passed 0.86 0.98)))
         (walking-p (or (< 0 there 1) (< 0 back 1)))
         (picking (span passed 0.46 0.72))
         ;; from one to the next
         (bow (if (< 0 picking 1)
                  (abs (sin (* pi (length +goods+) picking)))
                  (fading (span passed 0.73 0.83) 0.3)))
         (x (+ 86 (* (- there back) 92) (* 22 (- picking back) (if (plusp back) (- 1 back) 1))))
         (y (+ 236 (* 11 (- there back)) (if walking-p (* -3 (abs (sin (* 70 pi passed)))) 0)))
         (hands (if (plusp bow) '((60 112) (82 114)) '((66 108) (94 110))))
         (parts (farmer-without-fork (first hands) (second hands))))
    (when (< 0.28 passed 0.98)
      (list :person :farmer x y (* 0.44 (- 1 (* 0.12 bow)))
            ;; the image looks to the left
            (if (plusp back) parts (mapcar #'mirrored-part parts))))))

(defmethod glimpse-parts ((motion (eql :barrel-falls)) passed)
  ;; the barrel staggers and falls over, its goods roll out. Somebody comes out of the house,
  ;; collects everything, and raises it again.
  (let* ((stagger (* 7 (sin (* pi (span passed 0 0.06))) (sin (* 200 pi passed))))
         (fallen (- (expt (span passed 0.06 0.11) 2) (smooth (span passed 0.75 0.82))))
         (bounce (* -4 (sin (* pi (span passed 0.11 0.13)))))
         (picking (* (length +goods+) (span passed 0.46 0.72)))
         (helper (helper passed)))
    (append (apply #'pieces (remaining-areas 256 (list +barrel+)))
            (when (< 0 passed 1)
              ;; the ground, where it stood
              '((:line 200 234 236 234 5 (0 0 0))))
            (if (< 0 passed 1)
                (let ((pivot (if (plusp fallen) '(221 213) '(221 236)))
                      (dy (+ (* 7 fallen) bounce))
                      (angle (+ stagger (* 90 fallen))))
                  (flet ((place (point)
                           (mapcar #'+ (turned point pivot angle) (list 0 dy))))
                    (list (list :piece +barrel+ :pivot pivot :dy dy :angle angle)
                          ;; its bottom, that can't be told from the ground in the image
                          (append '(:line) (place '(206 234)) (place '(233 234)) '(3 (0 0 0))))))
                (pieces +barrel+))
            (loop for (x y color) in +goods+
                  for number from 0
                  for way = (span passed (+ 0.11 (* 0.012 number)) (+ 0.19 (* 0.02 number)))
                  for taken-p = (> picking (+ number 0.5))
                  when (and (plusp way) (not taken-p))
                    append (destructuring-bind (place-x place-y)
                               (between '(240 222) (list x y) (- 1 (expt (- 1 way) 2)))
                             (let ((y (- place-y (* 7 (abs (sin (* 3 pi way))) (- 1 way)))))
                               (list (list :circle place-x y 5 '(0 0 0))
                                     (list :circle place-x y 3.5 color)))))
            (when helper
              (list helper))
            (when (< 0.43 passed 0.56)
              '((:bubble 186 166 "Oh dear!"))))))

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

;;; Fighting. All of these motions begin with the strike or the shot itself, and end with getting ready for
;;; the next one. So they fit together, as long as the fight goes on.

(defparameter +fight-motions+
  '((:swordsman :right (:sword :swing-sword))
    (:orc       :right (:axe :swing-axe))
    (:dwarf     :right (:pickaxe :swing-pickaxe))
    (:elf       :right (:bow :shoot-bow) (:dagger :stab))
    (:amazon    :right (:crossbow :shoot-crossbow) (:dagger :thrust-spear))
    (:dragon    :right (:fire-breath :breathe-fire) (:claws :pounce))
    (:farmer    :left  (:pitchfork :poke))
    (:wizard    :left  (:lightning :call-lightning) (:frost :point-frost) (:fireball :point-fire)
                       (:heal :bless) (:staff :beat)))
  "Kind of actor -> the side, to which it attacks in its image, and lists of its attacks and how it moves
meanwhile. If the target is at the other side, the image is mirrored.")

(defun fight-motion (kind attack)
  "Return the motion, that an actor of KIND makes for ATTACK, or nil, and the side, to which it looks."
  (destructuring-bind (&optional side &rest motions) (rest (assoc kind +fight-motions+))
    (values (second (assoc attack motions)) side)))

(defun swing (passed)
  "Return, where a weapon is, if PASSED of an attack is over: from -1 (far back) to 1 (it has hit). 0 is
in between, at rest."
  (cond
    ((< passed 0.12) (- (* 2 (expt (/ passed 0.12) 2)) 1))
    ((< passed 0.35) 1)
    (t (- 1 (smooth (span passed 0.35 0.6)) (smooth (span passed 0.62 0.92))))))

(defun pose (position back rest hit)
  "Return the numbers in between for POSITION, the result of SWING. BACK, REST and HIT are lists of
numbers for -1, 0 and 1."
  (if (minusp position)
      (between rest back (- position))
      (between rest hit position)))

(defun swoosh (center radius from to passed)
  "Return the trace of a weapon around CENTER from the angle FROM to TO (in degrees, 0 is to the right),
that is seen shortly after the strike."
  (let ((part (- 1 (span passed 0.1 0.3))))
    (when (and (< 0.03 passed) (plusp part))
      (loop with parts = 7
            for i from 0 below parts
            for (a b) = (loop for n in (list i (1+ i))
                              collect (turned (list (+ (first center) radius) (second center)) center
                                              (+ from (* (/ n parts) (- to from)))))
            collect (append '(:line) a b
                            (list (* 1.1 (1+ i))
                                  (list 120 120 120 (round (* 190 part (/ (1+ i) parts))))))))))

(defmethod glimpse-parts ((motion (eql :swing-sword)) passed)
  (destructuring-bind (x y angle)
      (pose (swing passed) '(98 62 -225) '(112 82 -150) '(121 86 -65))
    (let ((hand (list x y)))
      (append (pieces '(0 0 96 160) '(96 0 64 69) '(119 69 41 78) '(96 147 64 13))
              (swoosh '(104 76) 62 -110 25 passed)
              (loop for area in '((105 82 14 14) (99 96 20 51))
                    collect (list :piece area :dx (- x 108) :dy (- y 95)
                                              :pivot '(108 95) :angle angle))
              (arm '(95 76) hand)))))

(defun moved-to (areas hand place angle)
  "Return the pieces AREAS, moved so, that the point HAND is at PLACE, and turned by ANGLE around it."
  (destructuring-bind (dx dy) (mapcar #'- place hand)
    (loop for area in areas
          collect (list :piece area :dx dx :dy dy :pivot hand :angle angle))))

(defmethod glimpse-parts ((motion (eql :swing-axe)) passed)
  ;; the whole orc leans into the strike
  (let* ((position (swing passed))
         (shoulder '(107 80))
         (arm '((100 80 18 25)))
         (axe '((108 36 32 28) (114 64 26 11) (102 105 12 30))))
    (destructuring-bind (arm-angle axe-angle lean)
        (pose position '(-150 -45 -5) '(-50 5 0) '(-80 105 6))
      (let* ((hand (turned '(108 97) shoulder arm-angle))
             (handle (mapcar #'+ hand (turned '(8 -42) '(0 0) axe-angle))))
        (append (loop for part in (apply #'pieces (remaining-areas 160 (append arm axe)))
                      collect (append part (list :pivot +feet+ :angle lean)))
                (swoosh shoulder 66 -115 20 passed)
                (loop for (width color) in '((6 (0 0 0)) (2.5 (255 255 255)))
                      collect (append '(:line) hand handle (list width color)))
                (moved-to axe '(108 97) hand axe-angle)
                (list (list :piece (first arm) :pivot shoulder :angle arm-angle)))))))

(defmethod glimpse-parts ((motion (eql :swing-pickaxe)) passed)
  (destructuring-bind (angle dy lean)
      (pose (swing passed) '(-42 -14 -4) '(-8 -3 0) '(58 -6 7))
    (let ((pick '((113 57 38 24) (117 81 10 26) (113 107 16 14) (112 121 14 32))))
      (append (loop for part in (apply #'pieces (remaining-areas 160 pick))
                    collect (append part (list :pivot +feet+ :angle lean)))
              (swoosh '(108 100) 52 -95 0 passed)
              (loop for area in pick
                    collect (list :piece area :pivot '(108 102) :dy dy :angle angle))))))

(defmethod glimpse-parts ((motion (eql :poke)) passed)
  ;; both hands hold the fork, that points to the left
  (destructuring-bind (x) (pose (swing passed) '(66) '(56) '(38))
    (append (pieces '(62 0 98 16) '(66 70 24 90) '(90 116 70 44) '(57 107 9 53) '(0 150 57 10)
                    '(62 30 45 15) '(56 45 51 25))
            '((:line 91 84 92 112 4 (0 0 0)))
            (fork-parts (list x 94) -84 151)
            (farmer-arm (list (- x 4) 94) t)
            (farmer-arm (list (+ x 22) 97) nil))))

(defmethod glimpse-parts ((motion (eql :shoot-bow)) passed)
  ;; the arrow has just left. The hand fetches the next one and pulls the string.
  (let ((lay (+ (- 1 (smooth (span passed 0.08 0.28)))
                (smooth (span passed 0.38 0.6)))))
    (bow-parts :reach 1 :fetch lay :lay lay :back 0 :raise 1
               :pull (smooth (span passed 0.64 0.92))
               :arrow-p (> passed 0.33))))

(defmethod glimpse-parts ((motion (eql :stab)) passed)
  ;; the hand, that isn't holding the bow, has a dagger
  (destructuring-bind (angle stretch) (pose (swing passed) '(-40 0.9) '(-60 1.1) '(-98 1.55))
    (let* ((shoulder '(66 78))
           (hand (turned (list 66 (+ 78 (* 31 stretch))) shoulder angle)))
      (flet ((along (distance aside)
               (turned (mapcar #'+ hand (list (+ distance 4) aside)) hand (+ angle 92))))
        (append (apply #'pieces (remaining-areas 160 '((58 74 10 39))))
                '((:piece (58 113 10 25) :dy -25) (:piece (58 113 10 25) :dy -39))
                (list (append '(:line) (along 0 0) (along 27 0) '(6 (0 0 0)))
                      (append '(:line) (along 2 0) (along 22 0) '(2.5 (255 255 255)))
                      (append '(:line) (along 3 -6) (along 3 6) '(3 (0 0 0)))
                      (list :piece '(58 74 10 39)
                            :pivot shoulder :angle angle :stretch (list 1 stretch))))))))

(defparameter +spearless+ '((0 0 98 160) (98 45 3 45) (98 98 2 50) (98 148 62 12))
  "The areas of the image of an amazon without her spear and the hand, that holds it.")

(defmethod glimpse-parts ((motion (eql :thrust-spear)) passed)
  ;; too close for the crossbow: the spear does it
  (destructuring-bind (x y angle) (pose (swing passed) '(92 88 62) '(102 90 70) '(124 86 84))
    (append (apply #'pieces +spearless+)
            '((:line 94 78 99 90 9 (0 0 0)))
            (moved-to '((98 0 62 45) (101 45 59 45) (100 98 60 50) (98 90 62 8))
                      '(102 96) (list x y) angle)
            (arm '(92 76) (list x y)))))

(defun crossbow-parts (hand angle string bolt-p)
  "Return the lines of a crossbow, held at HAND and turned by ANGLE. The STRING is from 0 (loose) to 1
(stretched), with BOLT-P, there is a bolt on it."
  (flet ((place (x y)
           (turned (mapcar #'+ hand (list x y)) hand angle)))
    (let ((middle (place (- 24 (* 20 string)) -4)))
      (append (loop for (width color) in '((8 (0 0 0)) (4 (190 140 80)))
                    collect (append '(:line) (place -14 0) (place 32 -2) (list width color)))
              (loop for ((x1 y1) (x2 y2)) on '((22 -24) (30 -14) (33 -2) (30 10) (22 20))
                    while x2
                    collect (append '(:line) (place x1 y1) (place x2 y2) '(4 (0 0 0))))
              (list (append '(:line) (place 22 -24) middle '(1.5 (0 0 0)))
                    (append '(:line) (place 22 20) middle '(1.5 (0 0 0))))
              (when bolt-p
                (list (append '(:line) middle (place 42 -5) '(3 (0 0 0)))
                      (append '(:line) (place 37 -9) (place 43 -5) '(2.5 (0 0 0)))
                      (append '(:line) (place 37 -1) (place 43 -5) '(2.5 (0 0 0)))))))))

(defmethod glimpse-parts ((motion (eql :shoot-crossbow)) passed)
  ;; she leaves the spear out, lowers the crossbow to stretch it, and aims again
  (let* ((recoil (* (- 1 (span passed 0.02 0.2)) (if (plusp passed) 1 0)))
         (low (- (smooth (span passed 0.22 0.36)) (smooth (span passed 0.7 0.86))))
         (hand (list (- 114 (* 7 recoil) (* 6 low)) (+ 82 (* 14 low))))
         (string (smooth (span passed 0.4 0.6)))
         (angle (- (* 48 low) (* 9 recoil))))
    (append (apply #'pieces +spearless+)
            '((:line 94 78 99 90 9 (0 0 0)))
            (crossbow-parts hand angle string (> passed 0.64))
            (arm '(92 76) hand)
            ;; the other hand pulls the string
            (when (< 0.36 passed 0.66)
              (arm '(70 77) (turned (mapcar #'+ hand (list (- 20 (* 20 string)) -6)) hand angle))))))

(defmethod glimpse-parts ((motion (eql :breathe-fire)) passed)
  ;; it leans forward, and fire comes out of its mouth
  (let* ((lean (- (smooth (span passed 0 0.08)) (smooth (span passed 0.45 0.7))))
         (breath (* 0.9 (smooth (span passed 0.72 0.97))))
         (mouth (turned '(138 50) '(80 110) (* 12 lean))))
    (append (list (list :piece '(0 0 160 160) :pivot '(80 110) :angle (- (* 12 lean) (* 8 breath))))
            (when (< 0 passed 0.5)
              (loop for number from 0 below 7
                    for way = (mod (+ (* 3 passed) (/ number 7)) 1)
                    for fade = (* 255 (- 1 (span passed 0.35 0.5)))
                    append (loop for (size color) in '((1 (225 70 15)) (0.6 (255 190 50)))
                                 collect (list :circle (+ (first mouth) (* 42 way))
                                               (+ (second mouth) (* 9 way)
                                                  (* 4 (sin (+ number (* 40 passed)))))
                                               (* size (+ 4 (* 13 way)))
                                               (append color
                                                       (list (round (* fade (- 1 (* 0.7 way)))))))))))))

(defmethod glimpse-parts ((motion (eql :pounce)) passed)
  (destructuring-bind (dx dy angle) (pose (swing passed) '(-10 -14 -20) '(0 0 0) '(14 6 18))
    (list (list :piece '(0 0 160 160) :pivot '(80 100) :dx dx :dy dy :angle angle))))

;;; The wizard and his staff

(defparameter +staff+ '((36 20 19 74) (55 20 8 24) (48 106 8 45))
  "The areas of the staff in the image of a wizard.")
(defparameter +staff-arm+ '((55 74 14 20) (44 94 18 12))
  "The areas of the arm with the hand, that holds the staff.")

(defun staff-parts (arm-angle staff-angle other-hand light color)
  "Return the parts of a wizard, whose arm with the staff is turned by ARM-ANGLE, and the staff by
STAFF-ANGLE. The OTHER-HAND is raised from 0 to 1. At the top of the staff is a LIGHT (from 0 to 1) in
COLOR."
  (let* ((shoulder '(67 77))
         (hand (turned '(51 100) shoulder arm-angle))
         (top (mapcar #'+ hand (turned '(-1 -67) '(0 0) staff-angle))))
    (append (apply #'pieces (remaining-areas 160 (append +staff+ +staff-arm+)))
            ;; the robe, where the other arm was
            (when (plusp other-hand)
              (list (list :piece '(91 112 10 36) :dy -38)))
            (when (plusp light)
              (list (list :circle (first top) (second top) (* 24 light)
                          (append color '(110)))))
            (moved-to +staff+ '(51 100) hand staff-angle)
            (when (plusp light)
              (append (star (first top) (second top) (* 26 light) color)
                      (list (list :circle (first top) (second top) (* 9 light) color)
                            (list :circle (first top) (second top) (* 5 light) '(255 255 255)))))
            (loop for area in +staff-arm+
                  collect (list :piece area :pivot shoulder :angle arm-angle))
            (when (plusp other-hand)
              (list (list :piece '(86 76 16 36) :pivot '(94 78) :angle (* -140 other-hand)))))))

(defun casting (passed)
  "Return, how far a wizard has moved from rest (0) to casting a spell (1), if PASSED of it is over."
  (- (smooth (span passed 0 0.12)) (smooth (span passed 0.68 0.95))))

(defmethod glimpse-parts ((motion (eql :call-lightning)) passed)
  ;; the staff and the other hand are raised to the sky
  (let ((reach (casting passed)))
    (staff-parts (* 75 reach) (* 8 reach (sin (* 20 pi passed))) reach reach '(240 180 0))))

(defmethod glimpse-parts ((motion (eql :point-fire)) passed)
  ;; the staff points to the target
  (let ((reach (casting passed)))
    (staff-parts (* 40 reach) (* -72 reach) (* 0.75 reach) reach '(235 80 20))))

(defmethod glimpse-parts ((motion (eql :point-frost)) passed)
  ;; the staff draws a circle
  (let ((reach (casting passed)))
    (staff-parts (* 50 reach) (* reach (+ -50 (* 24 (sin (* 6 pi passed))))) (* 0.4 reach)
                 reach '(60 150 240))))

(defmethod glimpse-parts ((motion (eql :bless)) passed)
  (let ((reach (casting passed)))
    (staff-parts (* 20 reach) 0 reach reach '(40 180 80))))

(defmethod glimpse-parts ((motion (eql :beat)) passed)
  (destructuring-bind (arm-angle staff-angle)
      (pose (swing passed) '(45 35) '(10 0) '(35 -78))
    (append (staff-parts arm-angle staff-angle 0 0 '(0 0 0))
            (swoosh '(50 90) 62 -80 -165 passed))))

(defparameter +battle-cries+
  '((:wizard 1
     (:lightning "Fulmen maximum!" "Thunder, obey me!" "By Jove!")
     (:fireball "Ignis et fumus!" "Burn, you scoundrels!" "Abra-cadaver!")
     (:frost "Glacies!" "Freeze, you oafs!" "Hocus frocus!")
     (:heal "Sana, amice!" "Simsala-balm!")
     (:staff "Shoo!" "Hands off my beard!"))
    (:orc 0.25 (:axe "GRRROAAAR!" "RUMBLE!" "Orc hungry!"))
    (:swordsman 0.15 (:sword "En garde!" "Have at you!" "Take that!"))
    (:dwarf 0.2 (:pickaxe "#@%&!!" "Like granite!"))
    (:amazon 0.12 (:crossbow "Bull's eye!" "Next!") (:dagger "Keep off!"))
    (:elf 0.12 (:bow "Swoosh!" "Too easy!") (:dagger "Not so close!"))
    (:farmer 0.3 (:pitchfork "Off my land!" "Help!")))
  "Kind of actor -> how often it says something, while it attacks, from 0 (never) to 1 (always), and its
attacks with the possible words: spells, curses and battle cries.")

(defun battle-cry (kind attack &rest integers)
  "Return, what an actor of KIND says with ATTACK, or nil. It looks like chance, but is always the same for
the same INTEGERS."
  (destructuring-bind (&optional (chance 0) &rest attacks) (rest (assoc kind +battle-cries+))
    (let ((words (rest (assoc attack attacks))))
      (when (and words (< (apply #'chance-number 91 integers) chance))
        (elt words (floor (* (length words) (apply #'chance-number 92 integers))))))))
