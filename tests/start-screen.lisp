(in-package :the-world-tests)

(define-test start-screen)

(define-test start-buttons-fit
  :parent start-screen
  (loop with participants = (default-participants 5)
        for (width height) in '((1024 1024) (1600 1200) (1024 700))
        for buttons = (start-buttons participants width height)
        do
           (multiple-value-bind (left top panel-width panel-height)
               (start-panel-area width height)
             (loop for ((choice x y w h) . others) on buttons
                   do
                      (true (and (<= left x) (<= (+ x w) (+ left panel-width))
                                 (<= top y) (<= (+ y h) (+ top panel-height))
                                 (<= (+ y h) height))
                            "~S is inside the panel" choice)
                      (true (loop for (nil x2 y2 w2 h2) in others
                                  never (and (< x (+ x2 w2)) (< x2 (+ x w))
                                             (< y (+ y2 h2)) (< y2 (+ y h))))
                            "~S overlaps no other" choice)))))

(define-test start-choices
  :parent start-screen
  (let ((two (default-participants 1)))
    (flet ((choices (participants)
             (mapcar #'first (start-buttons participants 1024 1024))))
      (true (member '(:faction 1) (choices two) :test #'equal))
      (false (member '(:faction 0) (choices two) :test #'equal)
             "The player's faction is fixed")
      (dolist (choice (choices two))
        (true (listp (choose two choice))))
      (is = 3 (length (choose two '(:number 2))))
      (true (chosen-p two '(:number 1)))
      (false (chosen-p two '(:number 2)))
      (is eq two (choose two '(:start))))
    (let ((color (third +player-colors+)))
      (true (chosen-p (choose two (list :color 1 color)) (list :color 1 color))))))
