(in-package :the-world-tests)

(define-test saving)

(defun saved-and-loaded (world player &optional view)
  "Save WORLD to a file and load it again. Return the same values as LOAD-GAME."
  (uiop:with-temporary-file (:pathname file)
    (save-game world player file view)
    (load-game file)))

(defun without-order (data)
  "Return DATA of a game without the time, and with everything sorted, whose order depends
on the table of all actors: there, new ones take the places of those, who have gone."
  (flet ((sorted (list)
           (sort (copy-list list) #'string< :key #'prin1-to-string)))
    (let ((data (copy-tree data)))
      (setf (getf (cddr data) :saved) nil
            (getf (cddr data) :actors) (sorted (getf (cddr data) :actors)))
      (dolist (player (getf (cddr data) :players) data)
        (when (getf player :viewpoints)
          (setf (getf player :viewpoints) (sorted (getf player :viewpoints))))))))

(defun same-game-p (world other)
  "Return true, if the state of both worlds is the same, see WITHOUT-ORDER."
  (equal (without-order (game-data world (anna world)))
         (without-order (game-data other (anna other)))))

(defun busy-world ()
  "Return a world, in which a lot is going on."
  (let* ((world (draw-world "..wh~~~~"
                            "..wh~~~~"
                            "....~~~~"
                            "....~~~~"))
         (anna (anna world))
         (bert (bert world))
         (farmer (place-actor world anna :farmer '(0 0)))
         (digger (place-actor world anna :farmer '(3 1)))
         (ship (place-actor world anna :ship '(4 2)))
         (elf (place-actor world anna :elf '(3 2)))
         (archer (place-actor world anna :elf '(0 3)))
         (orc (place-actor world bert :orc '(3 3))))
    (set-stock anna :wood 1000 :stone 1000 :grain 1000 :gold 1000)
    (set-stock bert :wood 10 :stone 10 :grain 10 :gold 10)
    (finished-building world anna :barracks 1 0)
    (order world anna :train '(1 0) :swordsman)
    (order world anna :train '(1 0) :orc)
    (order world anna :build (list (id farmer)) :sawmill '(2 0))
    (order world anna :search (list (id digger)) '(3 1))
    (order world anna :anchor (list (id ship)) '(4 2))
    (advance world 1)
    (order world anna :board (list (id elf)) (id ship))
    (order world anna :attack (list (id archer)) (id orc))
    (advance world 5)
    (values world ship elf archer orc)))

(define-test everything-saved
  :parent saving
  (multiple-value-bind (world ship elf) (busy-world)
    (true (member elf (passengers ship)) "Somebody is on board")
    (true (buildings world))
    (multiple-value-bind (loaded player) (saved-and-loaded world (bert world))
      (is eq (bert loaded) player)
      (isnt eq (bert world) player)
      (true (same-game-p world loaded))
      (let* ((ship (find :ship (the-world::player-actors loaded (anna loaded))
                         :key #'kind))
             (elf (first (passengers ship))))
        (is eq :elf (kind elf))
        (is eq ship (carrier elf) "They know each other")
        (is eq (anna loaded) (owner elf)))
      (is eq (first (last (buildings loaded))) (overlay (tile-at loaded 1 0)))
      ;; and it goes on the same way
      (advance world 20)
      (false (same-game-p world loaded))
      (advance loaded 20)
      (true (same-game-p world loaded)))))

(define-test generated-game
  :parent saving
  (let ((world (start-game (default-participants 2) 42)))
    (advance world 60)
    (let ((loaded (saved-and-loaded world (anna world))))
      (true (same-game-p world loaded))
      (is = 2 (length (the-world::computers loaded)))
      (is equalp (mapcar (lambda (entry) (list (coords (first entry)) (second entry)))
                         (land (first (computers world))))
          (mapcar (lambda (entry) (list (coords (first entry)) (second entry)))
                  (land (first (computers loaded))))
          "The computer knows its land again")
      (advance world 20)
      (advance loaded 20)
      (true (same-game-p world loaded) "The computers think the same"))))

(define-test saved-post
  :parent saving
  (let* ((world (draw-world "............"))
         (swordsman (place-actor world (anna world) :swordsman '(0 0)))
         (farmer (place-actor world (bert world) :farmer '(4 0))))
    (loop repeat 400
          until (and (not (alive-p farmer)) (returning-p swordsman))
          do
             (advance world 0.05))
    (setf (the-world::given-up swordsman) '((7 (3 0)) (5 5)))
    (let* ((loaded (saved-and-loaded world (anna world)))
           (own (find-actor loaded (id swordsman))))
      (is equal '(0 0) (post own))
      (true (returning-p own))
      (is equal '((7 (3 0)) (5 5)) (the-world::given-up own))
      (advance loaded 20)
      (is equal '(0 0) (coords own) "It still goes back"))))

(define-test dead-ones
  :parent saving
  (let* ((world (draw-world "...."))
         (elf (place-actor world (anna world) :elf '(0 0)))
         (orc (place-actor world (bert world) :orc '(3 0)))
         (mill (finished-building world (bert world) :farm 2 0)))
    (setf (target elf) orc
          (the-world::next-target elf) mill)
    (remove-actor world orc)
    (setf (the-world::get-actors world '(3 0)) nil
          (life orc) 0
          (buildings world) nil
          (overlay (tile-at world 2 0)) nil)
    (let* ((loaded (saved-and-loaded world (anna world)))
           (elf (first (get-actors loaded '(0 0)))))
      (is eq :orc (kind (target elf)))
      (false (alive-p (target elf)))
      (is eq :farm (kind (the-world::next-target elf)))
      (is = 1 (hash-table-count (actors loaded)))
      (is equal '() (buildings loaded))
      (is eq nil (overlay (tile-at loaded 2 0))))))

(define-test saved-view
  :parent saving
  (let* ((world (draw-world "..."))
         (farmer (place-actor world (anna world) :farmer '(0 0)))
         (orc (place-actor world (anna world) :orc '(0 0)))
         (view (make-view world)))
    (setf (selected-actors view) (list orc))
    (remember-group view 3)
    (setf (selected-actors view) (list farmer))
    (the-world::center-map-at view 100 200)
    (multiple-value-bind (loaded player state)
        (saved-and-loaded world (anna world) (view-state view))
      (let ((view (make-game-view loaded player state)))
        (is equal '(:farmer) (mapcar #'kind (selected-actors view)))
        (is eq (find-actor loaded (id farmer)) (first (selected-actors view)))
        (select-group view 3)
        (is equal '(:orc) (mapcar #'kind (selected-actors view)))
        (is equalp (view-state view)
            (progn (restore-view view (view-state view)) (view-state view)))
        (is equalp '(100.0 200.0) (getf (view-state view) :center))))))

(define-test other-versions
  :parent saving
  (let* ((world (busy-world))
         (data (game-data world (anna world))))
    (flet ((changed (function)
             (let ((copy (copy-tree data)))
               (funcall function copy)
               copy)))
      (let ((older (restore-game
                    (changed (lambda (copy)
                               (dolist (slots (getf (cddr copy) :actors))
                                 (remf slots :way)
                                 (setf (getf (cddr slots) :no-such-slot) 1)))))))
        (true (plusp (hash-table-count (actors older)))))
      (fail (restore-game (changed (lambda (copy)
                                     (setf (second copy) (1+ +save-version+)))))
          'error "It is newer than the game")
      (fail (restore-game '(:something-else)))
      (fail (restore-game 12)))))

(define-test damaged-files
  :parent saving
  (flet ((load-text (text)
           (uiop:with-temporary-file (:pathname file)
             (with-open-file (out file :direction :output :if-exists :supersede)
               (write-string text out))
             (load-game file))))
    (fail (load-text ""))
    (fail (load-text "(:the-world 1 :players ("))
    (fail (load-text "(:the-world 1)"))
    (fail (load-text "Just a letter"))
    (setf (get 'load-text :executed) nil)
    (fail (load-text "#.(setf (get 'the-world-tests::load-text :executed) t)"))
    (false (get 'load-text :executed) "Nothing in a file is executed")))

(define-test nothing-forgotten
  :parent saving
  (flet ((slots (class)
           (mapcar #'sb-mop:slot-definition-name
                   (sb-mop:class-slots (find-class class)))))
    ;; Is there a new slot? The map is written by ENCODE-FIELD, so change it, too.
    (make-instance 'the-world::tile)
    (make-instance 'playfield)
    (is equal '() (set-exclusive-or
                   '(kind coords overlay height resources) (slots 'the-world::tile)))
    (is equal '() (set-exclusive-or '(size field the-world::arena) (slots 'playfield)))
    (loop for (class . unsaved) in +unsaved-slots+
          do
             (make-instance class)
             (is equal '() (set-difference unsaved (slots class))
                 "~A has all of them" class)))
  (loop for (kind) in +tiles+
        do
           (true (assoc kind +map-letters+) "~S has a letter" kind))
  (let ((letters (mapcar #'second +map-letters+)))
    (is = (length letters) (length (remove-duplicates letters :test #'string=)))))

(define-test unknown-kinds-of-tiles
  :parent saving
  (let ((world (draw-world ".~")))
    (setf (kind (tile-at world 0 0)) :moon
          (kind (tile-at world 1 0)) :lava)
    (let ((loaded (saved-and-loaded world (anna world))))
      (is eq :moon (kind (tile-at loaded 0 0)))
      (is eq :lava (kind (tile-at loaded 1 0))))))

(define-test readable-files
  :parent saving
  (flet ((text (data)
           (with-output-to-string (out)
             (the-world::with-save-syntax (write-data data out)))))
    (is string= "(:kind :farmer :life 40)" (text '(:kind :farmer :life 40)))
    (let ((long (list :a (make-string 70 :initial-element #\a)
                      :b (list 1 (make-string 80 :initial-element #\b)) :c 0.5d0)))
      (is equal long (read-from-string (text long)))
      (is = 3 (count #\Newline (text (list long 1))) "A line for each key"))
    (true (every (lambda (line) (<= (length line) 101))
                 (uiop:split-string (text (loop for i below 500 collect i))
                                    :separator '(#\Newline))))))

(define-test saved-eyrie
  :parent saving
  (let* ((world (draw-world "m..." "...."))
         (player (anna world)))
    (finished-building world player :eyrie 0 0)
    (finished-building world player :farm 1 0)
    (place-actor world player :dragon '(2 0))
    (set-stock player :grain 500 :gold 300)
    (true (order world player :train '(0 0) :dragon))
    (advance world 30)
    (let ((loaded (saved-and-loaded world player)))
      (true (same-game-p world loaded))
      (is equal '(:dragon) (queue (overlay (tile-at loaded 0 0))))
      ;; what follows from the buildings, is still the same
      (is = 5 (actors-fed loaded (anna loaded)))
      (is = 2 (actors-number loaded (anna loaded)))
      (is equal '() (missing-needs loaded (anna loaded) :mine))
      (advance loaded 100)
      (is equal '(:dragon) (kinds-at loaded 0 0)))))

(define-test saved-news
  :parent saving
  (let* ((world (draw-world "...."))
         (player (anna world)))
    (place-actor world player :farmer '(0 0))
    (place-actor world (bert world) :farmer '(2 0))
    (advance world 1)
    (let* ((loaded (saved-and-loaded world player))
           (anna (anna loaded)))
      (is equal (list (id (bert loaded))) (the-world::met anna))
      (advance loaded 1)
      (is = 1 (length (news anna)) "They have already met"))))
