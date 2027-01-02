;;; Makes the pictures for README.md in delivery/screenshots/, see "make screenshots".
;;; Everything in them is drawn by the game itself. With the variable TRIES of the
;;; environment, the battle is taken at several times, to choose from.

(ql:quickload :the-world/tests :silent t)
(in-package :the-world-tests)

(defparameter +battlefield+
  '("mmmmmmhhhhmmmmhhhmmmmmmmmhhh"
    "mmmhhhhwwhhmmmmhhhhmmmmhhhhh"
    "hhhhwwwdwwwhmmmhhhhhmmmmhhhh"
    "hhwwwddddwwhhmmmhhhhhmmhhhhh"
    "wwwdddddddwwhhhhhwwwhhhhhh.."
    "wdddddddddwwhhhm..ww..hhh..."
    "wwddwwwwww.....h.......ww..."
    "www....................ww..."
    "ww...........h.......wwdw..."
    "......ss....hh.......wddw..."
    ".....sss.........ww..wwdw..."
    "~~........wwd....www....~~~~"
    "~~~~~~~~~~~~~~~~~~~~~~~~~~~~"
    "~~~~~~~~~~~~~~~~~~~~~~~~~~~~"
    "~~~~~~~~~~~~~~~~~~~~~~~~~~~~"
    "~~~~~~~~~~~~~~~~~~~~~~~~~~~~")
  "The land of the battle, for the letters see tests/helpers.lisp.")

(defun battle ()
  "Return a world with two armies, that are about to meet."
  (let* ((world (apply #'draw-world +battlefield+))
         (own (anna world))
         (other (bert world)))
    (setf (the-world::name own) "Player"
          (the-world::name other) "Computer 1")
    (set-stock own :wood 640 :stone 380 :grain 510 :gold 120)
    (loop for (player . buildings)
            in `((,own (:sawmill 10 5) (:mine 12 4) (:wizards-tower 12 6) (:farm 10 7)
                       (:barracks 11 9) (:defence-tower 13 8) (:harbour 13 11)
                       (:eyrie 15 5) (:farm 11 8) (:farm 10 9))
                 (,other (:barracks 20 8) (:defence-tower 19 6) (:farm 20 10)))
          do
             (loop for (kind x y) in buildings
                   do
                      (finished-building world player kind x y)))
    (loop for (player . actors)
            in `((,own (:swordsman 15 7) (:swordsman 15 9) (:orc 15 8) (:orc 15 10)
                       (:amazon 14 9) (:elf 14 7) (:elf 13 10) (:wizard 14 8) (:dragon 16 6)
                       (:farmer 10 7) (:farmer 10 5) (:farmer 12 4) (:ship 13 12))
                 (,other (:swordsman 17 7) (:swordsman 17 10) (:orc 17 8) (:orc 17 9)
                         (:elf 18 7) (:amazon 18 9) (:wizard 18 8) (:wizard 19 9)
                         (:ship 17 12)))
          do
             (loop for (kind x y) in actors
                   do
                      (place-actor world player kind (list x y))))
    (loop for actor in (all-actors world)
          when (and (eq (kind actor) :farmer) (eq (owner actor) own))
            do
               (order world own :harvest (list (id actor)) (coords actor)))
    ;; warriors fight by themselves, ships don't
    (flet ((ship (player)
             (find :ship (the-world::player-actors world player) :key #'kind)))
      (order world own :attack (list (id (ship own))) (id (ship other)))
      (order world other :attack (list (id (ship other))) (id (ship own))))
    world))

(defun film (view seconds)
  "Let SECONDS pass and draw them, so that everything moves and the fog clears."
  (loop repeat (round seconds 0.05)
        do
           (the-world::advance-world (the-world::world view) 0.05)
           (the-world::handle-drawing view)))

(defun picture (name)
  "Write the window to the file NAME."
  (raylib:take-screenshot (format nil "delivery/screenshots/~A.png" name)))

(defun series (view name time times)
  "Write the picture NAME after TIME. With TRIES, write one after each of TIMES instead."
  (loop with passed = 0
        for next in (if (uiop:getenvp "TRIES") times (list time))
        do
           (film view (- next passed))
           (setf passed next)
           (picture (if (uiop:getenvp "TRIES") (format nil "~A-~A" name next) name))))

(with-seed (7)
  (setf +features+ '(:fog-of-war t :tile-frames t))
  (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :inexact)
    (the-world::with-game-window (1024 1024)
      (the-world::load-sheets)
      (loop repeat 3
            do
               (the-world::draw-start-screen
                (loop for choice in '((:style 1 :brutal) (:style 2 :admiral) (:style 3 :trader)
                                      (:faction 3))
                      for participants = (the-world::choose (or participants (default-participants 3))
                                                            choice)
                      finally
                         (return participants))))
      (picture "start-screen")
      (raylib:set-window-size 1600 1000)
      (let* ((world (battle))
             (view (the-world::make-game-view world (anna world))))
        (setf (raylib:camera2d-zoom (the-world::camera view)) 0.4)
        (the-world::center-map-at view (* 13.6 256) (* 8.5 256))
        (setf (the-world::selected-actors view)
              (remove-if-not #'the-world::warrior-p
                             (the-world::player-actors world (anna world))))
        (series view "battle" 3 '(2 3 4 5 6))))))
(uiop:quit 0)
