(in-package :the-world-tests)

(define-test sights)

(defun sights-outside (sight)
  "Return the wrong ones of the poses of SIGHT, f.e. if it leaves its tile."
  (destructuring-bind (&key motion (size 256) &allow-other-keys) (rest sight)
    (loop with half = (/ size 2)
          for turn from 0 below 200
          append (loop for pose in (sight-poses motion sight (/ (mod turn 21) 20)
                                                (list 3 4 0 turn))
                       for (image x y visible) = pose
                       unless (and (or (eq motion :surface)
                                       (assoc image +sight-images+))
                                   (<= 0 visible 1)
                                   (<= half x (- 256 half))
                                   (<= half y (- 256 half)))
                         collect pose))))

(define-test sight-table
  :parent sights
  (loop for (kind . sights) in +sights+
        do
           (true (assoc kind +tiles+))
           (loop for sight in sights
                 for (name . properties) = sight
                 for motion = (getf properties :motion)
                 do
                    (true (assoc name (if (eq motion :surface)
                                          +tiles+
                                          +sight-images+))
                          "~A has an image" name)
                    (true (< 0 (getf properties :chance) 1))
                    ;; the whole time and with different chances
                    (is equal '() (sights-outside sight) "~A leaves its tile"
                        name))))

(define-test chance-numbers
  :parent sights
  (is = (chance-number 1 2 3) (chance-number 1 2 3))
  (isnt = (chance-number 1 2 3) (chance-number 1 3 2))
  (let ((numbers (loop for x from 0 below 100
                       append (loop for y from 0 below 100
                                    collect (chance-number x y 0)))))
    (true (every (lambda (number) (and (<= 0 number) (< number 1))) numbers))
    (true (< 0.48 (/ (reduce #'+ numbers) 10000) 0.52))
    (true (< 60 (count-if (lambda (number) (< number 0.01)) numbers) 140))))

(define-test when-to-see
  :parent sights
  (flet ((foxes (time)
           (loop for x from 0 below 100
                 sum (loop for y from 0 below 100
                           count (eq :fox (first (current-sight
                                                  :hills (list x y) time)))))))
    ;; the chance is 0.02
    (true (< 140 (foxes 0) 260))
    (true (< 140 (foxes 1000.5) 260)))
  (false (current-sight :city '(1 1) 5) "There are no animals")
  ;; follow one from its beginning to its end
  (let* ((coords (loop for x from 0
                       when (eq :fox (first (current-sight :hills (list x 0) 50)))
                         return (list x 0)))
         (times (loop for time from 40 to 60 by 0.1
                      for (sight passed) = (multiple-value-list
                                            (current-sight :hills coords time))
                      when (eq :fox (first sight))
                        collect passed)))
    (true (<= 38 (length times)) "4 seconds, if it isn't there twice")
    (true (every (lambda (passed) (<= 0 passed 1)) times))))

(define-test fade
  :parent sights
  (is = 0 (fading 0))
  (is = 1 (fading 0.5))
  (is = 0 (fading 1))
  (true (< 0 (fading 0.05) (fading 0.1) 1)))

(define-test ground
  :parent sights
  ;; a ring with a white center
  (let ((white-p (map 'vector (lambda (letter) (char= letter #\.))
                      (concatenate 'string
                                   "....."
                                   ".###."
                                   ".#.#."
                                   ".###."
                                   "....."))))
    (is = 16 (length (ground-pixels white-p 5)))
    (false (member 12 (ground-pixels white-p 5)) "The center isn't connected")
    (is = 17 (length (ground-pixels white-p 1)))
    (is = 8 (count nil white-p) "It isn't changed")))

(define-test toad
  :parent sights
  (let ((sight '(:toad :motion :emerge :seconds 5 :size 40 :places ((60 80)))))
    (flet ((pose (passed)
             (destructuring-bind (image x y visible mirrored-p part)
                 (first (sight-poses :emerge sight passed '(1 2 3 4)))
               (declare (ignore image x visible mirrored-p))
               (list (+ y (* 20 part)) part))))
      (is = 0 (second (pose 0)) "It is under water")
      (is = 0.8 (second (pose 0.5)))
      (is = 0 (second (pose 1)))
      (loop for passed from 0 to 1 by 0.1
            do
               (true (< (abs (- 80 (first (pose passed)))) 0.001)
                     "Its lower edge stays at the surface")))))

(define-test toad-places
  :parent sights
  ;; the toad needs open water behind a wave of the tile, not a tree
  (let* ((sheet (raylib:load-image (assets-file "tileset.png")))
         (pixels (raylib:load-image-colors sheet))
         (width (* 256 (length +tiles+)))
         (left (* 256 (position :swamp +tiles+ :key #'first)))
         (toad (rest (assoc :toad (rest (assoc :swamp +sights+)))))
         (half (/ (getf toad :size) 2)))
    (flet ((black-count (x from to)
             (loop for y from from below to
                   sum (loop for i from (- x half) below (+ x half)
                             count (< (cffi:mem-ref pixels :unsigned-char
                                                    (* 4 (+ left i (* y width))))
                                      128)))))
      (loop for (x y) in (getf toad :places)
            do
               (true (<= half x (- 256 half)) "It fits on the tile")
               (true (< (black-count x (- y 36) (- y 5)) 30) "Nothing is in its way")
               (true (< 24 (black-count x (- y 3) (+ y 2))) "There is a wave")))
    (raylib:unload-image-colors pixels)
    (raylib:unload-image sheet)))

(define-test giant
  :parent sights
  ;; he is higher than the hill
  (let ((sight '(:friendly-giant :motion :peek :seconds 5 :size 84
                 :places ((128 160)))))
    (loop for passed from 0 to 1 by 0.05
          for (nil nil y nil nil part) = (first (sight-poses :peek sight passed
                                                             '(1 2 3 4)))
          do
             (true (< 0 part))
             (true (<= part 1))
             (true (<= (+ y (* 42 part)) 190.01) "He never sticks out below it"))))
