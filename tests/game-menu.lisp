(in-package :the-world-tests)

(define-test game-menu)

(define-test choosing-in-the-game-menu
  :parent game-menu
  (let ((view (make-view (draw-world "..."))))
    (setf (game-menu-open-p view) t)
    (choose-in-game-menu view :options)
    (true (game-menu-open-p view) "There are none yet")
    (is eq nil (dialog view))
    (choose-in-game-menu view :pause)
    (is eq :pause (dialog view))
    (false (game-menu-open-p view))
    (choose-in-game-menu view :save)
    (is eq :save (dialog view))
    (choose-in-game-menu view :about)
    (is eq :about (dialog view))
    (false (leaving-p view))
    (choose-in-game-menu view :surrender)
    (true (leaving-p view))))

(define-test escape-pauses
  :parent game-menu
  (let ((view (make-view (draw-world "..."))))
    (setf (game-menu-open-p view) t)
    (toggle-pause view)
    (is eq :pause (dialog view))
    (false (game-menu-open-p view))
    (false (leaving-p view)))
  ;; the file browser must not let Escape close the window afterwards
  (let ((arguments nil))
    (sb-int:encapsulate 'file-browser:browse 'test
                        (lambda (function &rest rest)
                          (declare (ignore function))
                          (setf arguments rest)
                          (values nil the-world::+save-directory+)))
    (unwind-protect (browse-games :load (constantly nil) (constantly nil))
      (sb-int:unencapsulate 'file-browser:browse 'test))
    (is eq :key-null (getf (rest arguments) :exit-key))))

(define-test game-menu-entries
  :parent game-menu
  (dolist (name +missing-entries+)
    (true (assoc name +game-menu+)))
  (multiple-value-bind (x y width height) (hamburger-area)
    (declare (ignore x width))
    (multiple-value-bind (menu-x menu-y menu-width menu-height) (game-menu-area)
      (true (>= menu-y (+ y height)) "It is below the button")
      (let ((rows nil))
        (map-game-menu (lambda (name text x y width height)
                         (true (stringp text))
                         (true (and (<= menu-x x) (<= (+ x width) (+ menu-x menu-width))
                                    (<= menu-y y)
                                    (<= (+ y height) (+ menu-y menu-height)))
                               "~S is inside" name)
                         (push y rows)))
        (is = (length +game-menu+) (length (remove-duplicates rows))))))
  (let ((view (make-view (draw-world "..."))))
    (true (>= (nth-value 1 (minimap-area view))
              (multiple-value-bind (x y width height) (hamburger-area)
                (declare (ignore x width))
                (+ y height)))
          "The button is above the minimap")))
