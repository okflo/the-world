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
  (loop for (kind motion seconds) in +constant-motions+
        do
           (true (assoc kind +actors+))
           (true (plusp seconds))
           (is eq motion (constant-motion kind 1 0))
           (is eq motion (constant-motion kind 1 12345.6))
           (loop for step from 0 to 20
                 for parts = (glimpse-parts motion (/ step 20))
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
                             (true (every (lambda (part) (eq (first part) :piece)) parts))
                             (is = (* 256 256)
                                 (loop for (nil (x y width height)) in parts
                                       sum (* width height))
                                 "~A at ~A is complete" motion passed))
                    (true (loop for step from 1 below 40
                                thereis (assoc :bubble (glimpse-parts motion (/ step 40))))
                          "~A moos" motion))))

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
