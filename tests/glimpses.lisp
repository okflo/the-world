(in-package :the-world-tests)

(define-test glimpses)

(defun covered-part (parts)
  "Return, how much of the image of an actor is covered by the pieces in PARTS."
  (let ((covered (make-array '(160 160) :initial-element nil)))
    (loop for (kind area) in parts
          when (eq kind :piece)
            do
               (destructuring-bind (left top width height) area
                 (loop for x from left below (+ left width)
                       do
                          (loop for y from top below (+ top height)
                                do
                                   (setf (aref covered x y) t)))))
    (/ (loop for i from 0 below (array-total-size covered)
             count (row-major-aref covered i))
       (array-total-size covered))))

(defun moved-p (part)
  "Return true, if PART is a piece, that isn't at its place in the image."
  (destructuring-bind (kind area &rest properties) part
    (declare (ignore area))
    (when (eq kind :piece)
      (destructuring-bind (&key (dx 0) (dy 0) (angle 0) pivot (stretch '(1 1)))
          properties
        (declare (ignore pivot))
        (notevery (lambda (number) (< (abs number) 1/1000))
                  (list dx dy angle (1- (first stretch)) (1- (second stretch))))))))

(defun parts-drawable-p (parts)
  "Return true, if all PARTS have possible colors and numbers."
  (loop for (kind . properties) in parts
        always (ecase kind
                 (:piece t)
                 (:bubble (stringp (third properties)))
                 ((:line :circle)
                  (and (every #'realp (butlast properties))
                       (<= 3 (length (first (last properties))) 4)
                       (every (lambda (n) (typep n '(integer 0 255)))
                              (first (last properties))))))))

(define-test fight-motions
  :parent glimpses
  (loop for (kind side . motions) in +fight-motions+
        do
           (true (member side '(:left :right)))
           (loop for (attack motion) in motions
                 do
                    (true (member attack (kind-property +actors+ kind :attacks)) "~S" attack)
                    (is eq motion (fight-motion kind attack))
                    (loop for step from 0 to 40
                          for parts = (glimpse-parts motion (/ step 40))
                          count (and (parts-drawable-p parts)
                                     (parts-drawable-p (mapcar #'mirrored-part parts)))
                            into drawable
                          finally
                             (is = 41 drawable "~S can be drawn" motion))))
  ;; everybody made for fighting on foot moves with each attack
  (loop for kind in '(:swordsman :orc :elf :amazon :wizard :dwarf :farmer :dragon)
        do
           (loop for attack in (kind-property +actors+ kind :attacks)
                 do
                    (true (fight-motion kind attack) "~S with ~S" kind attack)))
  (is = -1 (the-world::swing 0))
  (is = 1 (the-world::swing 0.2))
  (is = -1 (the-world::swing 1)))

(define-test battle-cries
  :parent glimpses
  (loop for (kind nil . attacks) in +battle-cries+
        do
           (loop for (attack . words) in attacks
                 do
                    (true (member attack (kind-property +actors+ kind :attacks)))
                    (true (every #'stringp words))))
  (flet ((cries (kind attack)
           (loop for number from 0 below 200
                 collect (battle-cry kind attack 7 number))))
    (false (member nil (cries :wizard :fireball)) "Without words, there is no spell")
    (is = 3 (length (remove-duplicates (cries :wizard :fireball) :test #'equal)))
    (true (< 20 (count-if #'identity (cries :orc :axe)) 90) "Only now and then")
    (is equal (cries :orc :axe) (cries :orc :axe))
    (false (battle-cry :goose :beak 1 1))))

(define-test impacts
  :parent glimpses
  (loop for (attack) in +attacks+
        do
           (multiple-value-bind (effect seconds) (impact attack)
             (true effect "~S" attack)
             (true (< 0 seconds) "~S" attack)
             (true (<= seconds +shot-rest+) "~S is over, before the shot is forgotten" attack)
             (true (assoc effect +effect-colors+) "~S" effect)
             (loop for step from 0 to 40
                   for parts = (impact-parts effect (/ step 40) 256)
                   count (parts-drawable-p parts) into drawable
                   count parts into visible
                   finally
                      (is = 41 drawable "~S" effect)
                      (true (> visible 20) "~S" effect))))
  ;; each spell looks different
  (is = 4 (length (remove-duplicates (mapcar #'impact '(:fireball :lightning :frost :heal)))))
  (is string= "WOOOSHHH!" (impact-word :fireball 1 2))
  (let ((words (loop for number from 0 below 200 collect (impact-word :sword 5 number))))
    (true (< 20 (count-if #'identity words) 90)))
  (true (< (word-size 0) 0.1))
  (is = 1 (word-size 0.5))
  (true (< (word-size 1) 0.1)))

(define-test glimpse-table
  :parent glimpses
  (loop for (kind . motions) in +glimpses+
        do
           (true (assoc kind +actors+))
           (loop for (motion seconds) in motions
                 do
                    (true (< 0 seconds +glimpse-pause+))
                    ;; it begins and ends with the unchanged image
                    (loop for passed in '(0 1)
                          for parts = (glimpse-parts motion passed)
                          do
                             (false (some #'moved-p parts) "~A at ~A" motion passed)
                             (true (> (covered-part parts) 0.97)
                                   "~A at ~A is complete" motion passed))
                    ;; in between, something happens, all with possible colors
                    (loop for step from 1 below 40
                          for parts = (glimpse-parts motion (/ step 40))
                          count (some #'moved-p parts) into moved
                          do
                             (loop for part in parts
                                   for color = (first (last part))
                                   unless (member (first part) '(:piece :bubble))
                                     do
                                        (unless (every (lambda (n)
                                                         (typep n '(integer 0 255)))
                                                       color)
                                          (true nil "~A has the color ~A" motion color)))
                          finally
                             (true (> moved 10) "~A moves" motion)))))

(define-test constant-motions
  :parent glimpses
  (loop for (kind motion seconds moving-motion) in +constant-motions+
        do
           (true (assoc kind +actors+))
           (true (plusp seconds))
           (is eq motion (constant-motion kind 1 0))
           (is eq motion (constant-motion kind 1 12345.6))
           (is eq (or moving-motion motion) (constant-motion kind 1 12345.6 :moving-p t))
           (loop for step from 0 to 20
                 for parts = (append (glimpse-parts motion (/ step 20))
                                     (when moving-motion
                                       (glimpse-parts moving-motion (/ step 20))))
                 do
                    (loop for (nil nil . properties) in parts
                          for opacity = (when (evenp (length properties))
                                          (getf properties :opacity))
                          do
                             (unless (typep opacity '(or null (real 0 255)))
                               (true nil "~A isn't possible" opacity)))))
  (is eq nil (constant-motion :dragon 1 0))
  ;; not all of them at the same time
  (isnt = (nth-value 1 (constant-motion :colibri 1 10))
        (nth-value 1 (constant-motion :colibri 2 10)))
  ;; the wings can be seen at several places at once
  (let ((wings (remove-if-not (lambda (part) (getf (cddr part) :opacity))
                              (remove :piece (glimpse-parts :flutter 0.3)
                                      :key #'first :test-not #'eq))))
    (is = 10 (length wings))
    (is = 5 (length (remove-duplicates (mapcar (lambda (part) (getf (cddr part) :angle))
                                               (remove-if-not (lambda (part)
                                                                (= 44 (first (second part))))
                                                              wings)))))))

(define-test when-actors-move
  :parent glimpses
  (false (loop for time from 0 to 100
               thereis (current-glimpse :goose 1 time -100))
         "Geese aren't in the table")
  (loop with number = 0
        with motions = nil
        with before = nil
        for time from 0 below (* 40 +glimpse-pause+) by 1/10
        for (motion passed) = (multiple-value-list (current-glimpse :orc 7 time -100))
        do
           (when motion
             (unless (<= 0 passed 1)
               (true nil "Passed ~A" passed))
             (pushnew motion motions))
           (when (and motion (not before))
             (incf number))
           (setf before motion)
        finally
           (true (<= 39 number 41) "Once in each pause")
           (is = 2 (length motions) "Not always the same"))
  ;; not all at once
  (true (< (loop for id from 0 below 100
                 count (current-glimpse :wizard id 1000 0))
           30))
  ;; nobody starts in the middle
  (let ((time (loop for time from 0 by 1/10
                    when (> (or (nth-value 1 (current-glimpse :elf 3 time -100)) 0) 1/2)
                      return time)))
    (true (current-glimpse :elf 3 time (- time 20)))
    (false (current-glimpse :elf 3 time (- time 1/10)))))

(define-test only-idle-actors-move
  :parent glimpses
  (let* ((world (draw-world "....." "....."))
         (wizard (place-actor world (anna world) :wizard '(1 1)))
         (view (make-instance 'view :world world :player (anna world)))
         (moving (loop for time from 0 to 1000 by 1/2
                       when (shown-glimpse view wizard time)
                         collect time)))
    (true (> (length moving) 100))
    (flet ((moves-p ()
             (loop for time in moving thereis (shown-glimpse view wizard time))))
      (true (moves-p))
      (dolist (status '(:moving :working :fighting))
        (setf (status wizard) status)
        (false (moves-p) "~A" status))
      (setf (status wizard) :idle
            (the-world::busy-seconds wizard) 1)
      (false (moves-p) "It attacks")
      (setf (the-world::busy-seconds wizard) 0
            (raylib:camera2d-zoom (the-world::camera view)) 0.1)
      (false (moves-p) "The map is too small"))))

(define-test turning
  :parent glimpses
  (loop for value in (turned '(2 1) '(1 1) 90)
        for right in '(1 2)
        do
           (true (< (abs (- value right)) 1/1000) "Clockwise on the screen"))
  (is = 0 (span 0.1 0.2 0.4))
  (is = 1/2 (span 3/10 2/10 4/10))
  (is = 1 (span 0.9 0.2 0.4)))

(define-test farm-in-pieces
  :parent glimpses
  (let ((holes '((2 2 3 4) (5 4 2 3))))
    (loop with covered = (make-array '(10 10) :initial-element 0)
          for (left top width height) in (append holes (the-world::remaining-areas 10 holes))
          do
             (loop for x from left below (+ left width)
                   do
                      (loop for y from top below (+ top height)
                            do
                               (incf (aref covered x y))))
          finally
             (true (loop for i below 100 always (= 1 (row-major-aref covered i)))
                   "Everything is there once")))
  (loop for (kind . motions) in +building-glimpses+
        do
           (true (assoc kind +overlays+))
           (loop for (motion seconds) in motions
                 do
                    (true (< 0 seconds +glimpse-pause+))
                    (loop for passed in '(0 1)
                          for parts = (glimpse-parts motion passed)
                          do
                             (false (some #'moved-p parts) "~A at ~A" motion passed)
                             (true (notany (lambda (part) (eq (first part) :bubble)) parts))
                             (setf parts (remove :piece parts :key #'first :test-not #'eq))
                             (is = (* 256 256)
                                 (loop for (nil (x y width height)) in parts
                                       sum (* width height))
                                 "~A at ~A is complete" motion passed))
                    (unless (eq motion :glimmer)
                      (true (loop for step from 1 below 40
                                  thereis (assoc :bubble (glimpse-parts motion (/ step 40))))
                            "Somebody says something during ~A" motion)))))

(defun widest-stretch (motion passed)
  "Return, how many times wider than usual the widest piece of MOTION is."
  (loop for (nil nil . properties) in (glimpse-parts motion passed)
        maximize (first (getf properties :stretch '(1 1)))))

(define-test sails-in-the-wind
  :parent glimpses
  (loop for step from 0 to 20
        for passed = (/ step 20)
        do
           (true (< 1.02 (widest-stretch :sails passed) 1.11) "There is always some wind")
           (true (> (widest-stretch :full-sails passed) (+ 0.05 (widest-stretch :sails passed)))
                 "More, if it moves"))
  (is = (widest-stretch :sails 0.25) (widest-stretch :sails 0.25))
  (isnt = (widest-stretch :sails 0.25) (widest-stretch :sails 0.5))
  ;; the sails don't overlap, else a part would be drawn twice
  (is = (* 160 160) (loop for (x y width height)
                            in (append +sails+ (the-world::remaining-areas 160 +sails+))
                          sum (* width height)))
  (true (equal (glimpse-parts :sails 0) (glimpse-parts :sails 0)))
  ;; it starts again, where it has ended
  (loop for (nil nil . first) in (glimpse-parts :full-sails 0)
        for (nil nil . last) in (glimpse-parts :full-sails 1)
        for a = (first (getf first :stretch '(1 1)))
        for b = (first (getf last :stretch '(1 1)))
        unless (< (abs (- a b)) 0.001)
          do
             (true nil "~A is not ~A" a b)))

(define-test smoke-of-the-outpost
  :parent glimpses
  (loop for (kind motion) in +building-motions+
        do
           (true (assoc kind +overlays+))
           (is eq motion (constant-motion kind 1 5 :table +building-motions+)))
  (loop for step from 0 to 20
        do
           (loop for (kind x y radius (nil nil nil opacity)) in (glimpse-parts :smoke (/ step 20))
                 do
                    (unless (and (eq kind :circle) (< 80 x 130) (< 0 (- y radius)) (<= y 42)
                                 (<= 0 opacity 255))
                      (true nil "This is no smoke above the chimney: ~A ~A ~A" x y opacity)))
        finally
           (true t)))

(define-test somebody-cleans-up
  :parent glimpses
  (flet ((goods (passed)
           (count-if (lambda (part)
                       (and (eq (first part) :circle) (= 3.5 (fourth part))))
                     (glimpse-parts :barrel-falls passed)))
         (helper (passed)
           (assoc :person (glimpse-parts :barrel-falls passed)))
         (angle (passed)
           (getf (cddr (find +barrel+ (glimpse-parts :barrel-falls passed)
                             :key #'second :test #'equal))
                 :angle 0)))
    (is = 0 (goods 0.05))
    (is = (length +goods+) (goods 0.3))
    (is = 90 (round (angle 0.3)))
    (false (helper 0.2))
    (is eq :farmer (second (helper 0.4)))
    (true (< 0 (goods 0.6) (length +goods+)) "One after the other")
    (is = 0 (goods 0.74))
    (is = 0 (round (angle 0.9)) "It stands again")
    (false (helper 0.99))
    ;; who comes, looks to the right, who goes, to the left
    (flet ((side (passed)
             (signum (first (getf (cddr (find '(56 45 51 25) (sixth (helper passed))
                                              :key #'second :test #'equal))
                                  :stretch '(1 1))))))
      (is = -1 (side 0.35))
      (is = 1 (side 0.92)))))

(define-test mirrored
  :parent glimpses
  (is equal '(:line 160 2 150 4 1 :black) (mirrored-part '(:line 0 2 10 4 1 :black)))
  (is equal '(:circle 130 7 3 :black) (mirrored-part '(:circle 30 7 3 :black)))
  ;; the point 30, 50 of a piece, that isn't moved, is at 130, 50 then
  (destructuring-bind (&key pivot dx dy angle stretch opacity)
      (cddr (mirrored-part '(:piece (20 40 30 30) :pivot (25 45) :angle 10)))
    (declare (ignore opacity))
    (is = -10 angle)
    (is = 0 dy)
    (is = 130 (+ (first pivot) dx (* (first stretch) (- 30 (first pivot))))))
  ;; twice is the same again
  (is equal '(:piece (20 40 30 30) :pivot (25 45) :dx 4 :dy 2 :angle 10 :opacity 255 :stretch (1 1))
      (mirrored-part (mirrored-part '(:piece (20 40 30 30) :pivot (25 45) :dx 4 :dy 2 :angle 10)))))

(define-test cows-stay-in-the-yard
  :parent glimpses
  (loop for step from 0 to 200
        do
           (dolist (cow the-world::+cows+)
             (destructuring-bind (center-x center-y) (getf cow :center)
               (destructuring-bind (kind area &key dx dy &allow-other-keys)
                   (first (the-world::cow-parts cow (/ step 200)))
                 (declare (ignore kind area))
                 (unless (and (<= 30 (+ center-x dx) 215) (<= 158 (+ center-y dy) 205))
                   (true nil "A cow has left the yard: ~A ~A" dx dy)))))
        finally
           (true t)))

(define-test only-where-somebody-looks
  :parent glimpses
  (let* ((world (draw-world "...................."))
         (anna (anna world))
         (view (make-view world))
         (farm (finished-building world anna :farm 0 0))
         (tile (tile-at world 19 0)))
    (flet ((moves-p ()
             (loop for time from 0 to 2000
                   thereis (shown-building-glimpse view farm time)))
           (animals-p ()
             (loop for time from 0 to 5000
                   thereis (visible-sight view tile time)))
           (look (number)
             ;; everything is explored, but only seen now, if NUMBER isn't 0
             (setf (visible anna) (make-array '(20 1) :initial-element number))))
      (look 1)
      (true (moves-p))
      (true (animals-p))
      (look 0)
      (false (moves-p) "The cows stand still in the mist")
      (false (animals-p) "There are no animals in the mist")
      (without-fog
        (true (moves-p))
        (true (animals-p))))))

(define-test elf-fetches-an-arrow
  :parent glimpses
  (flet ((arrow (passed)
           ;; its shaft is the only line of that length and width
           (find-if (lambda (part)
                      (and (eq (first part) :line)
                           (destructuring-bind (x1 y1 x2 y2 width color) (rest part)
                             (declare (ignore color))
                             (and (= 2 width)
                                  (< 35 (sqrt (+ (expt (- x2 x1) 2) (expt (- y2 y1) 2))))))))
                    (glimpse-parts :draw-bow passed)))
         (bow (passed)
           (getf (cddr (find '(103 48 57 70) (glimpse-parts :draw-bow passed)
                             :key #'second :test #'equal))
                 :dx)))
    (false (arrow 0.1) "The hand is still empty")
    (is = 0 (bow 0.2) "First the arrow, then the bow")
    (destructuring-bind (x1 y1 x2 y2 &rest rest) (rest (arrow 0.2))
      (declare (ignore rest))
      (true (and (< x1 80) (< y1 78)) "Its end is above the shoulder")
      (true (and (< x2 80) (> y2 y1)) "The rest is behind the back"))
    (destructuring-bind (x1 y1 x2 y2 &rest rest) (rest (arrow 0.68))
      (declare (ignore rest))
      (true (< (abs (- y1 y2)) 0.01) "It lies on the bow")
      (true (< 90 x1 x2)))
    (false (arrow 0.95))))

(define-test spot-has-the-color-of-the-owner
  :parent glimpses
  (let ((world (draw-world "..")))
    (dolist (player (list (anna world) (bert world)))
      (is equal (append (color player) '(200))
          (spot-color (place-actor world player :elf '(0 0)))))))

(define-test farmer-looks-around
  :parent glimpses
  (flet ((lowest (passed)
           (loop for (kind nil y1 nil y2) in (glimpse-parts :look-around passed)
                 when (eq kind :line)
                   maximize (max y1 y2)))
         (hands (passed)
           ;; the pieces with a hand
           (loop for part in (glimpse-parts :look-around passed)
                 when (equal (second part) '(93 105 14 11))
                   collect (destructuring-bind (&key pivot dx dy angle stretch) (cddr part)
                             (destructuring-bind (x y) (mapcar #'- '(98 110) pivot)
                               (mapcar #'+ pivot (list dx dy)
                                       (turned (list (* x (first stretch)) y) '(0 0) angle))))))
         (mirrored-p (passed)
           (minusp (first (getf (cddr (find '(56 45 51 25) (glimpse-parts :look-around passed)
                                            :key #'second :test #'equal))
                                :stretch)))))
    (true (<= (lowest 0.4) 151) "The points of the fork are in the ground")
    ;; both hands are at the hips
    (loop for (x y) in (hands 0.5)
          for expected in '(70 90)
          do
             (true (< (abs (- x expected)) 0.5))
             (true (< (abs (- y 104)) 0.5)))
    (false (mirrored-p 0.42))
    (true (mirrored-p 0.58) "It looks to the other side")))
