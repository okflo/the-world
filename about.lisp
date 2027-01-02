(in-package :the-world)

;;; "About": the version of the game and everything it is made of. It can be opened at the start
;;; screen and in the menu of the game.

(defparameter +components+
  '((("raylib") "Ramon Santamaria and others" "zlib")
    (("GLFW" "in raylib") "Marcus Geelnard, Camilla Löwy" "zlib")
    (("SBCL") "The SBCL developers" "Public domain, BSD")
    (("cl-raylib") "loong0 and others" "MIT")
    (("usocket") "Erik Enge, Erik Huelsmann, Chun Tian" "MIT")
    (("bordeaux-threads") "Stelian Ionescu" "MIT")
    (("cffi") "James Bielman, Luis Oliveira" "MIT")
    (("libffi") "Anthony Green, Red Hat and others" "MIT")
    (("babel" "trivial-features") "Luis Oliveira" "MIT")
    (("trivial-garbage") "Luis Oliveira" "Public domain")
    (("alexandria") "Nikodemus Siivola and others" "Public domain")
    (("split-sequence") "Arthur Lemmens and others" "MIT")
    (("global-vars") "James M. Lawrence" "MIT")
    (("documentation-utils" "3d-vectors") "Yukari Hafner" "zlib")
    (("3d-matrices" "trivial-indent") "Yukari Hafner" "zlib")
    (("Mesa" "for Windows") "Brian Paul and others" "MIT")
    (("LLVM" "in Mesa") "The LLVM project" "Apache 2.0")
    (("AppImage" "for Linux") "Simon Peter and others" "MIT, LGPL"))
  "Everything, that is in the game or its packages: list of names or remarks, the authors and the
license.")

(defparameter +tools+
  '((("Emacs") "Free Software Foundation" "GPL 3")
    (("agent-shell") "Alvaro Ramirez" "GPL 3")
    (("Quicklisp") "Zach Beane" "MIT")
    (("parachute") "Yukari Hafner" "zlib"))
  "What the game was developed with, like +COMPONENTS+. Nothing of it is in the packages.")

(defparameter +confession+
  '("I confess - I discussed concepts with Claude and parts of the code"
    "were written by Claude under my direction.")
  "The lines about the part of an AI in this game.")

(defparameter +about-width+ 990
  "The width of the box with the components.")

(defparameter +about-columns+ '(40 390 790)
  "Where the names, the authors and the licenses start, seen from the left of the box.")

(defun about-rows ()
  "Return the lines to show as list of lists of texts: a headline has one, a component three."
  (flet ((rows (components)
           (loop for (names authors license) in components
                 collect (list (format nil "~{~A~^, ~}" names) authors license))))
    (append '(("The game contains - a big thank you to everybody, who develops and maintains all this"))
            (rows +components+)
            '(("It was developed with"))
            (rows +tools+))))

(defun about-area (width height)
  "Return x, y, width and height of the box in a window of WIDTH and HEIGHT as values."
  (let ((box-height (+ 168 (* (length (about-rows)) (menu-line-height)))))
    (values (floor (- width +about-width+) 2)
            (max 0 (floor (- height box-height) 2))
            +about-width+ box-height)))

(defun about-back-area (width height)
  "Return x, y, width and height of the button to close the box as values."
  (multiple-value-bind (x y box-width box-height) (about-area width height)
    (values (+ x (floor (- box-width 190) 2)) (+ y (- box-height 48)) 190 40)))

(defun draw-about ()
  "Draw the box with the version, the confession, the thanks and all components."
  (let ((width (raylib:get-screen-width))
        (height (raylib:get-screen-height)))
    (multiple-value-bind (x y box-width box-height) (about-area width height)
      (draw-box x y box-width box-height)
      (draw-centered-text (format nil "The World ~A" +version+) (+ y 8) 30 :black)
      (draw-centered-text "(c) 2026 okflo, zlib license" (+ y 40) +menu-font-size+ :darkgray)
      (loop for line in +confession+
            for line-y from (+ y 64) by (menu-line-height)
            do
               (draw-centered-text line line-y +menu-font-size+ :maroon))
      (loop for (name . rest) in (about-rows)
            for row-y from (+ y 112) by (menu-line-height)
            do
               (raylib:draw-text name (+ x (if rest (first +about-columns+) 20)) row-y +menu-font-size+
                                 (if rest :black :maroon))
               (loop for text in rest
                     for text-x in (rest +about-columns+)
                     do
                        (raylib:draw-text text (+ x text-x) row-y +menu-font-size+
                                          :darkgray))))
    (multiple-value-bind (x y button-width button-height) (about-back-area width height)
      (let ((over-p (mouse-over-area-p x y button-width button-height)))
        (raylib:draw-rectangle x y button-width button-height :lightgray)
        (raylib:draw-rectangle-lines-ex
         (raylib:make-rectangle :x x :y y :width button-width :height button-height)
         (if over-p 4.0 1.0) (if over-p :black :darkgray))
        (draw-centered-text "Back" (+ y 10) +menu-font-size+ :black)))))

(defun show-about (background)
  "Show the components in front of BACKGROUND, a function, until the player goes back,
also with Escape."
  (loop with closed-p = nil
        until (or closed-p (raylib:window-should-close))
        do
           (handle-window-keys)
           (setf closed-p (or (eq (raylib:get-key-pressed) :key-escape)
                              (and (mouse-button-pressed-p :mouse-button-left)
                                   (multiple-value-call #'mouse-over-area-p
                                     (about-back-area (raylib:get-screen-width)
                                                      (raylib:get-screen-height))))))
           ;; also after the click, so that nothing else gets it as well
           (raylib:with-drawing
             (funcall background)
             (draw-about))))
