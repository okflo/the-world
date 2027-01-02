(in-package :the-world-tests)

(define-test sounds)

(define-test all-sounds
  :parent sounds
  (loop for (name) in +sounds+
        do
           (true (probe-file (assets-file (sound-property name :file))) "~A is there" name)
           (true (<= 0 (sound-property name :volume) 1))
           (true (plusp (sound-property name :gap)))))

(define-test pauses-between-sounds
  :parent sounds
  ;; without a window, nothing is loaded, but it has to work nevertheless
  (let ((+played-sounds+ (make-hash-table))
        (+sounds+ '((:message :file "bling.wav" :volume 1 :gap 2)
                    (:horn :file "horn.wav" :volume 1 :gap 20))))
    (true (play-sound :message 10))
    (false (play-sound :message 11) "Too soon")
    (true (play-sound :horn 11) "Each has its own pause")
    (true (play-sound :message 12))
    (false (due-p :horn 30))
    (true (due-p :horn 31))))

(define-test volume
  :parent sounds
  (let ((+volume+ 0.5))
    (change-volume 2)
    (is = 1 +volume+)
    (change-volume -1)
    (is = 0 +volume+)))

(define-test enemies-in-sight
  :parent sounds
  (let* ((world (draw-world ".................."))
         (view (make-view world))
         (first-one (place-actor world (bert world) :orc '(2 0))))
    (place-actor world (anna world) :farmer '(0 0))
    (advance world 0.5)
    (is equal '() (new-enemies view 0) "At the beginning, nobody is new")
    (let ((far (place-actor world (bert world) :farmer '(17 0)))
          (near (place-actor world (bert world) :farmer '(4 0))))
      (place-actor world (anna world) :farmer '(0 0))
      (is equal (list near) (new-enemies view 1))
      (is equal '() (new-enemies view 2) "Now they are known")
      (true far)
      (setf (coords near) '(16 0))
      (is equal '() (new-enemies view 3))
      (setf (coords near) '(4 0))
      (is equal '() (new-enemies view 20) "It was only away for a moment")
      (is equal (list first-one near)
          (new-enemies view 60) "After a long time, they are new again"))))

(define-test messages-with-sound
  :parent sounds
  (let ((+played-sounds+ (make-hash-table))
        (view (make-view (draw-world "..."))))
    (show-message view "Hello")
    (false (due-p :message (/ (get-internal-real-time) internal-time-units-per-second)))))

(define-test outside-of-the-window
  :parent sounds
  (let* ((world (draw-world "...................."))
         (view (make-view world))
         (near (place-actor world (bert world) :orc '(3 0)))
         (far (place-actor world (bert world) :orc '(19 0))))
    (the-world::show-actors view (list near) 1024 1024)
    ;; the offset is the middle of the window, but there is none
    (setf (raylib:camera2d-offset (the-world::camera view)) (3d-vectors:vec 512 512))
    (is equal (list far) (the-world::outside view (list near far) 1024 1024))))

(define-test message-with-the-horn
  :parent sounds
  (let* ((world (draw-world "...................." "...................."))
         (view (make-view world))
         (+played-sounds+ (make-hash-table)))
    (place-actor world (anna world) :farmer '(2 1))
    (place-actor world (anna world) :farmer '(17 1))
    (advance world 0.5)
    (the-world::watch-out view 1024 1024)
    (is equal '() (message-texts view))
    (setf (raylib:camera2d-offset (the-world::camera view)) (3d-vectors:vec 512 512)
          (raylib:camera2d-target (the-world::camera view)) (3d-vectors:vec 384 128))
    (loop for kind in '(:orc :elf :orc)
          do
             (place-actor world (bert world) kind '(18 0)))
    (place-actor world (bert world) :farmer '(2 0))
    (the-world::watch-out view 1024 1024)
    (is equal '("Enemies in the east: Orc (2), Elf") (message-texts view)
        "Without the farmer, who can be seen")
    (true (gethash :horn +played-sounds+))
    (false (gethash :message +played-sounds+) "Not both at once")
    (the-world::watch-out view 1024 1024)
    (is = 1 (length (message-texts view)) "They are only reported once")
    (place-actor world (bert world) :wizard '(18 1))
    (the-world::watch-out view 1024 1024)
    (is string= "Enemy in the east: Wizard" (second (message-texts view)))
    (true (gethash :message +played-sounds+) "The horn has to wait")))

(define-test names-of-directions
  :parent sounds
  (loop for (dx dy name) in '((1 0 "east") (1 1 "south-east") (0 1 "south") (-1 1 "south-west")
                              (-1 0 "west") (-1 -1 "north-west") (0 -1 "north") (1 -1 "north-east"))
        do
           (is string= name (the-world::direction-name dx dy))))
