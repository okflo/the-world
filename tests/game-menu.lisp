(in-package :the-world-tests)

(define-test game-menu)

(define-test choosing-in-the-game-menu
  :parent game-menu
  (let* ((world (draw-world "..."))
         (view (make-view world)))
    ;; else the game would be over
    (place-actor world (anna world) :farmer '(0 0))
    (place-actor world (bert world) :farmer '(2 0))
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
    (false (leaving-p view) "The player is asked before")
    (is eq :surrender (dialog view))))

(define-test surrender
  :parent game-menu
  (let* ((world (draw-world "..."))
         (view (make-view world))
         (answer nil)
         (asked nil))
    (sb-int:encapsulate 'the-world::wait-for-click 'test
                        (lambda (function background buttons &key text escape)
                          (declare (ignore function background))
                          (setf asked (list buttons text escape))
                          answer))
    (unwind-protect
         (loop for (reply leaving-p) in '(("No" nil) (nil nil) ("Yes" t))
               do
                  (setf answer reply)
                  (the-world::ask-to-surrender view #'identity)
                  (is eq leaving-p (leaving-p view) "After ~A" reply))
      (sb-int:unencapsulate 'the-world::wait-for-click 'test))
    (is equal '(("Yes" "No") "Are you sure you want to surrender?" "No") asked))
  ;; nobody is asked, if it is over
  (let* ((world (draw-world "..."))
         (view (make-view world)))
    (place-actor world (anna world) :elf '(0 0))
    (true (result-text view))
    (choose-in-game-menu view :surrender)
    (is eq nil (dialog view))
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
