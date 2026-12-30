(in-package :the-world-tests)

;;; Small worlds, drawn with letters. They are always the same, so the tests
;;; don't depend on chance.

(defparameter +letters+
  '((#\. . :meadow) (#\~ . :water) (#\s . :swamp) (#\h . :hills)
    (#\m . :mountain) (#\w . :light-wood) (#\d . :dense-wood))
  "The letters for the kinds of tiles in a drawn map.")

(defun exact-resources (kind)
  "Return the average resources of a tile of KIND, but without hidden ones."
  (loop for (resource amount) on (kind-property +tiles+ kind :resources) by #'cddr
        unless (member resource +hidden-resources+)
          collect resource and collect amount))

(defun average (kind resource)
  "Return the average amount of RESOURCE of a tile of KIND."
  (getf (kind-property +tiles+ kind :resources) resource))

(defun draw-world (&rest rows)
  "Return a world with a map like ROWS (strings of +LETTERS+) and two players.
There are no actors in it."
  (let* ((width (length (first rows)))
         (height (length rows))
         (field (make-array (list width height))))
    (loop for row in rows
          for y from 0
          do
             (loop for letter across row
                   for x from 0
                   for kind = (or (cdr (assoc letter +letters+))
                                  (error "Unknown letter ~S." letter))
                   do
                      (setf (aref field x y)
                            (make-tile kind (list x y) nil nil
                                       (exact-resources kind)))))
    (make-instance 'world
                   :chance (make-chance 1)
                   :players (make-players '("Anna" "Bert"))
                   :playfield (make-instance
                               'playfield
                               :size (list width height)
                               :field field
                               :arena (make-array (list width height)
                                                  :initial-element nil)))))

(defun tile-at (world x y)
  "Return the tile at X, Y."
  (get-tile (playfield world) (list x y)))

(defun anna (world)
  "Return the first player of WORLD."
  (first (players world)))

(defun bert (world)
  "Return the second player of WORLD."
  (second (players world)))

(defun set-stock (player &rest resources)
  "Let PLAYER have exactly RESOURCES."
  (setf (resources player) (copy-list resources)))

(defun finished-building (world player kind x y)
  "Place a finished building of KIND, without paying for it. Return it."
  (let ((building (place-building world player kind (tile-at world x y))))
    (setf (seconds-left building) 0)
    building))

(defun order (world player &rest order)
  "Let PLAYER give ORDER. Return true, if it is possible."
  (execute-order world player order))

(defun advance (world seconds)
  "Let SECONDS pass, regardless of the limit for long pauses."
  (loop repeat (round seconds +seconds-per-step+)
        do
           (step-world world)))

(defun kinds-at (world x y)
  "Return the sorted kinds of the actors at X, Y."
  (sort (mapcar #'kind (get-actors world (list x y))) #'string<))

(defun near (a b)
  "Return true, if the numbers are the same but for a step of time or two."
  (< (abs (- a b)) 0.15))

(defmacro with-seed ((seed) &body body)
  "Evaluate BODY, so that RANDOM returns the same numbers each time. Worlds don't need it,
they have their own source of chance."
  `(let ((*random-state* (sb-ext:seed-random-state ,seed)))
     ,@body))

(defmacro without-fog (&body body)
  "Evaluate BODY, while all players know everything."
  `(let ((+features+ (list* :fog-of-war nil +features+)))
     ,@body))

(defmacro without-needs (&body body)
  "Evaluate BODY, while every building can be built at once and nobody needs farms to have
actors. It is for tests, that are about something else."
  `(let ((+overlays+ (loop for (kind . properties) in +overlays+
                           collect (cons kind (loop for (name value) on properties by #'cddr
                                                    unless (eq name :needs)
                                                      collect name and collect value))))
         (+actors-per-farm+ nil))
     ,@body))

(defmacro with-plan (plan &body body)
  "Evaluate BODY, while computer players only want to have the buildings of PLAN and need no
others for them."
  `(without-needs
     (let ((+computer-plan+ ,plan))
       ,@body)))
