(in-package :the-world-tests)

(define-test start-screen)

(defun test-buttons (buttons width height)
  "Test, that BUTTONS are inside the panel in a window of WIDTH and HEIGHT and don't overlap."
  (multiple-value-bind (left top panel-width panel-height) (start-panel-area width height)
    (loop for ((choice x y w h) . others) on buttons
          do
             (true (and (<= left x) (<= (+ x w) (+ left panel-width))
                        (<= top y) (<= (+ y h) (+ top panel-height))
                        (<= (+ y h) height))
                   "~S is inside the panel" choice)
             (true (loop for (nil x2 y2 w2 h2) in others
                         never (and (< x (+ x2 w2)) (< x2 (+ x w))
                                    (< y (+ y2 h2)) (< y2 (+ y h))))
                   "~S overlaps no other" choice))))

(define-test start-buttons-fit
  :parent start-screen
  (loop with guests = (add-guest (add-guest (default-participants 5) 1 "Eva") 2 "Ben")
        for (width height) in '((1024 1024) (1600 1200) (1024 700))
        do
           (test-buttons (start-buttons (default-participants 5) width height) width height)
           (test-buttons (start-buttons guests width height :role :host) width height)
           (test-buttons (start-buttons guests width height :role :guest :index 2)
                         width height)
           (test-buttons (join-buttons width height) width height)
           (let ((buttons (join-buttons width height
                                        (loop for number from 1 to 30
                                              collect (list (format nil "10.0.0.~D" number)
                                                            "Eva" 1 nil "0.1")))))
             (test-buttons buttons width height)
             (true (>= (length buttons) 8) "There is space for five games"))))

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
      (is eq two (choose two '(:start)))
      (dolist (choice '((:start) (:load) (:leave) (:host) (:join) (:about) (:options)))
        (true (member choice (choices two) :test #'equal) "~S is there" choice)))
    (let ((color (third +player-colors+)))
      (true (chosen-p (choose two (list :color 1 color)) (list :color 1 color))))))

(define-test numbers-below-players
  :parent start-screen
  (loop with buttons = (start-buttons (default-participants 5) 1024 1024)
        for ((name) nil y) in buttons
        when (member name '(:color :faction :name))
          maximize y into players-y
        when (eq name :number)
          minimize y into numbers-y
        finally
           (true (> numbers-y players-y))))

(define-test own-name
  :parent start-screen
  (let ((two (default-participants 1)))
    (is string= "Ada" (type-letter "Ad" (char-code #\a)))
    (is string= "Jö" (type-letter "J" 246) "Umlauts are possible")
    (is string= "Ad" (type-letter "Ad" 0))
    (is string= "123456789012" (type-letter "123456789012" 65) "It is long enough")
    (is string= "A" (delete-letter "Ad"))
    (is string= "" (delete-letter ""))
    (flet ((name (participants) (getf (first participants) :name)))
      (is string= "Ada" (name (change-name two "Ada")))
      (is string= "Ada" (name (change-number (change-name two "Ada") 3)))
      (is string= "Ada" (name (complete-name (change-name two " Ada "))))
      (is string= "Player" (name (complete-name (change-name two "  ")))))
    (is equal '(:number 3) (key-choice :key-three))
    (is equal '(:start) (key-choice :key-enter))
    (is eq nil (key-choice :key-nine))
    (is equal '(:number 0) (key-choice :key-zero) "Only in the lobby there is a button for it")
    (false (member '(:number 0) (start-buttons two 1024 1024)
                   :key #'first :test #'equal))))
