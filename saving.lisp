(in-package :the-world)

;;; Saving the whole state of a game to a file and loading it again. The file is one
;;; S-expression, made to be read by humans, too:
;;;
;;;   (:the-world 2                      ; the version of the format
;;;    :saved "2026-12-29 17:30"
;;;    :player (:player 1)               ; the one in front of the screen
;;;    :view (...)                       ; what the GUI wants to remember
;;;    :players ((:id 1 :name "Ada" ...) ...)
;;;    :actors ((:id 1 :kind :farmer :owner (:player 1) :coords (12 7) ...) ...)
;;;    :buildings (...)
;;;    :others (...)                     ; everybody on board, and the dead and
;;;                                      ; destroyed, somebody still thinks of
;;;    :world (...)                      ; the other slots of the world
;;;    :stacks (((:actor 1) (:actor 5))) ; the order of several actors on a tile
;;;    :letters ((:meadow ".") ...)
;;;    :map ("..~~" ...)                 ; a letter for each tile, row by row
;;;    :heights (...)
;;;    :resources (((0 0) :wood 20) ...))
;;;
;;; All slots of players, actors, buildings and so on are saved by themselves, new ones,
;;; too. A slot, that is missing in a file, gets its initial value, so older files can
;;; still be loaded. What shouldn't be saved is listed in +UNSAVED-SLOTS+.

(defparameter +save-version+ 2
  "The version of the format. Increase it, if older files can't be understood any more
without help, and give RESTORE-GAME this help, or if older versions of the game can't load
the new ones. Since 2, the source of chance is saved.")

(defparameter +unsaved-slots+
  '((world playfield players actors  ; they have an own place in the file
     actor-list                      ; the same again
     geography)                      ; computed again from the map
    (computer land warrior-steps     ; the same, see EXPLORE-LAND
     surveys))                       ; see SURVEY
  "Class -> its slots, that are not saved as they are.")

(defparameter +map-letters+
  '((:mountain "^") (:hills "n") (:desert ":") (:light-wood "+") (:dense-wood "#")
    (:meadow ".") (:water "~") (:stony-plain ",") (:swamp "%") (:village "v")
    (:city "C") (:seamonster "S") (:unknown "?"))
  "Kind of tile -> its letter in the map of a saved game. The file contains them.")

(defparameter +save-columns+ 100
  "Lines of a saved game are broken, if they are longer than that, if possible.")

;;; Slots

(defun saved-slots (class)
  "Return the definitions of all slots of CLASS (a symbol), that are saved."
  (let ((class (find-class class)))
    (sb-mop:finalize-inheritance class)
    (remove-if (lambda (slot)
                 (member (sb-mop:slot-definition-name slot)
                         (rest (assoc (class-name class) +unsaved-slots+))))
               (sb-mop:class-slots class))))

(defun slot-key (slot)
  "Return the keyword for SLOT in a file."
  (intern (symbol-name (sb-mop:slot-definition-name slot)) :keyword))

(defun initial-value-p (slot value)
  "Return true, if VALUE is, what SLOT always has at the beginning. It isn't written."
  (and (sb-mop:slot-definition-initfunction slot)
       (constantp (sb-mop:slot-definition-initform slot))
       (equal value (funcall (sb-mop:slot-definition-initfunction slot)))))

;;; Objects -> plain data. An object, that is somewhere else in the file, is replaced by
;;; a reference like (:actor 12).

(defun encode (value refer)
  "Return VALUE as plain data. REFER is a function, returning the reference for an object
or nil, if it has to be written in place."
  (etypecase value
    ((or number symbol string) value)
    (list (mapcar (lambda (part) (encode part refer)) value))
    (hash-table (cons :table (loop for key being the hash-keys of value
                                     using (hash-value content)
                                   collect (list (encode key refer)
                                                 (encode content refer)))))
    ((array bit (* *)) (cons :bits (encode-bits value)))
    (standard-object (or (funcall refer value)
                         (list* :object
                                (intern (symbol-name (type-of value)) :keyword)
                                (encode-slots value refer))))))

(defun encode-bits (bits)
  "Return the rows of the array BITS as strings: # for 1 and - for 0."
  (destructuring-bind (width height) (array-dimensions bits)
    (loop for y below height
          collect (let ((row (make-string width)))
                    (dotimes (x width row)
                      (setf (char row x) (if (plusp (aref bits x y)) #\# #\-)))))))

(defun decode-bits (rows)
  "Return the array for ROWS, see ENCODE-BITS."
  (let ((bits (make-array (list (length (first rows)) (length rows))
                          :element-type 'bit :initial-element 0)))
    (loop for row in rows
          for y from 0
          do
             (loop for letter across row
                   for x from 0
                   when (char= letter #\#)
                     do
                        (setf (aref bits x y) 1)))
    bits))

(defun encode-slots (object refer)
  "Return a plist with the saved slots of OBJECT, but without initial values. Arrays and
tables come last, as they are long."
  (loop for slot in (saved-slots (type-of object))
        for name = (sb-mop:slot-definition-name slot)
        for value = (when (slot-boundp object name)
                      (slot-value object name))
        for data = (list (slot-key slot) (encode value refer))
        unless (or (not (slot-boundp object name))
                   (initial-value-p slot value))
          if (typep value '(or hash-table (array bit (* *))))
            append data into long
          else
            append data into short
        finally
           (return (append short long))))

;;; Plain data -> objects

(defparameter +saved-classes+ '(computer shot chance)
  "The classes, whose objects are written in place, as nobody else refers to them.")

(defun decode (data find)
  "Return the value for DATA, see ENCODE. FIND is a function, returning the object for a
reference or nil, if it is none."
  (cond
    ((atom data) data)
    ((funcall find data))
    (t
     (case (first data)
       (:table (let ((table (make-hash-table :test 'equal)))
                 (loop for (key content) in (rest data)
                       do
                          (setf (gethash (decode key find) table)
                                (decode content find)))
                 table))
       (:bits (decode-bits (rest data)))
       (:object
        (let ((class (or (find (second data) +saved-classes+ :test #'string=)
                         (error "Unknown kind of object ~S." (second data)))))
          (decode-slots (make-instance class) (cddr data) find)))
       (t (mapcar (lambda (part) (decode part find)) data))))))

(defun decode-slots (object data find)
  "Set the slots of OBJECT to the values in the plist DATA. Return OBJECT.
Slots missing in DATA stay as they are, unknown ones in DATA are left out."
  (loop for slot in (saved-slots (type-of object))
        for value = (getf data (slot-key slot) data)
        unless (eq value data)
          do
             (setf (slot-value object (sb-mop:slot-definition-name slot))
                   (decode value find)))
  object)

;;; The map

(defun map-rows (field function)
  "Return a list of the rows of FIELD, each a list of the results of FUNCTION for the
tiles."
  (destructuring-bind (width height) (array-dimensions field)
    (loop for y below height
          collect (loop for x below width
                        collect (funcall function (aref field x y))))))

(defun letters-for (field)
  "Return a list like +MAP-LETTERS+ for the kinds of tiles in FIELD. A kind without
letter gets a free one."
  (let ((letters nil))
    (dolist (row (map-rows field #'kind) (reverse letters))
      (dolist (kind row)
        (unless (assoc kind letters)
          (push (or (assoc kind +map-letters+)
                    (list kind
                          (string (find-if-not
                                   (lambda (letter)
                                     (find (string letter)
                                           (append letters +map-letters+)
                                           :key #'second :test #'string=))
                                   "ABDEFGHIJKLMNOPQRSTUVWXYZ0123456789"))))
                letters))))))

(defun encode-field (field)
  "Return the plist with the map for the tiles in FIELD, but without buildings."
  (let ((letters (letters-for field)))
    (list :letters letters
          :map (loop for row in (map-rows field #'kind)
                     collect (format nil "~{~A~}"
                                     (loop for kind in row
                                           collect (second (assoc kind letters)))))
          :heights (map-rows field #'height)
          :resources (loop for row in (map-rows field #'identity)
                           append (loop for tile in row
                                        when (resources tile)
                                          collect (cons (coords tile)
                                                        (resources tile)))))))

(defun decode-field (data)
  "Return the array of tiles for DATA, see ENCODE-FIELD."
  (destructuring-bind (&key letters map heights resources &allow-other-keys) data
    (let ((field (make-array (list (length (first map)) (length map)))))
      (loop for row in map
            for y from 0
            for heights-of-row = (nth y heights)
            do
               (loop for letter across row
                     for x from 0
                     for height in heights-of-row
                     for kind = (first (find (string letter) letters
                                             :key #'second :test #'string=))
                     do
                        (setf (aref field x y)
                              (make-tile (or kind (error "Unknown letter ~A in the map."
                                                         letter))
                                         (list x y) height nil nil))))
      (loop for ((x y) . amounts) in resources
            do
               (setf (resources (aref field x y)) amounts))
      field)))

;;; The whole game

(defun game-data (world player &optional view)
  "Return the state of WORLD as plain data. PLAYER is the one in front of the screen.
VIEW is a plist with anything the GUI wants to remember, it may contain actors and
buildings."
  (let ((references (make-hash-table :test 'eq))
        (field (field (playfield world)))
        (actors (all-actors world))
        (buildings nil)
        (lost 0)
        (waiting nil))
    (loop for row in (map-rows field #'overlay)
          do
             (dolist (building (remove nil row))
               (push building buildings)
               (setf (gethash building references)
                     (cons :building (coords building)))))
    (dolist (actor actors)
      (setf (gethash actor references) (list :actor (id actor))))
    (labels ((note (object reference)
               ;; it isn't in the world, so it has to be written as well
               (push object waiting)
               (setf (gethash object references) reference))
             (refer (object)
               (or (gethash object references)
                   (typecase object
                     (player (list :player (id object)))
                     (actor (note object (list :actor (id object))))
                     (building (note object (list :lost-building (incf lost))))
                     (tile (cons :tile (coords object))))))
             (slots (object) (encode-slots object #'refer))
             (others ()
               (loop while waiting
                     collect (let ((object (pop waiting)))
                               (cons (refer object) (slots object))))))
      (multiple-value-bind (second minute hour day month year) (get-decoded-time)
        (declare (ignore second))
        (let ((data (list :the-world +save-version+
                          :saved (format nil "~D-~2,'0D-~2,'0D ~2,'0D:~2,'0D"
                                         year month day hour minute)
                          :player (refer player)
                          :view (encode view #'refer)
                          :players (mapcar #'slots (players world))
                          :actors (mapcar #'slots actors)
                          :buildings (mapcar #'slots (reverse buildings))
                          :world (slots world))))
          (append data
                  ;; after everything else, so that nobody is missing
                  (list :others (others)
                        :stacks (loop for row in (map-rows field #'coords)
                                      append (loop for coords in row
                                                   for stack = (get-actors world coords)
                                                   when (rest stack)
                                                     collect (mapcar #'refer stack))))
                  (encode-field field)))))))

(defun restore-game (data)
  "Return the world for DATA, see GAME-DATA. The second value is the player in front of
the screen, the third one the plist for the GUI."
  (unless (and (consp data) (eq (first data) :the-world))
    (error "This is no saved game."))
  (when (> (second data) +save-version+)
    (error "It was saved by a newer version of the game."))
  (unless (and (getf (cddr data) :players) (getf (cddr data) :map))
    (error "It is damaged, there are no players or no map."))
  (destructuring-bind (&key player view players actors buildings others stacks
                         ((:world world-slots)) &allow-other-keys)
      data
    (let* ((objects (make-hash-table :test 'equal))
           (field (decode-field data))
           (size (array-dimensions field))
           (world (make-instance 'world
                                 :playfield (make-instance
                                             'playfield
                                             :size size :field field
                                             :arena (make-array size
                                                                :initial-element nil)))))
      (labels ((find-object (reference)
                 (case (first reference)
                   ((:player :actor :building :lost-building)
                    ;; else it is an ordinary list
                    (when (integerp (second reference))
                      (or (gethash reference objects)
                          (error "~(~S~) is missing in the file." reference))))
                   (:tile (apply #'aref field (rest reference)))))
               (create (class reference slots)
                 ;; the kind is needed at once for the life
                 (setf (gethash reference objects)
                       (if (eq class 'player)
                           (make-instance class)
                           (make-instance class :kind (getf slots :kind)))))
               (fill-slots (reference slots)
                 (decode-slots (gethash reference objects) slots #'find-object)))
        (let ((all (append
                    (loop for slots in players
                          collect (list 'player (list :player (getf slots :id)) slots))
                    (loop for slots in actors
                          collect (list 'actor (list :actor (getf slots :id)) slots))
                    (loop for slots in buildings
                          collect (list 'building (cons :building (getf slots :coords))
                                        slots))
                    (loop for (reference . slots) in others
                          collect (list (if (eq (first reference) :actor)
                                            'actor
                                            'building)
                                        reference slots)))))
          ;; they refer to each other, so all of them have to exist first
          (loop for (class reference slots) in all
                do
                   (create class reference slots))
          (loop for (nil reference slots) in all
                do
                   (fill-slots reference slots)))
        (setf (players world) (loop for slots in players
                                    collect (find-object
                                             (list :player (getf slots :id)))))
        (dolist (slots actors)
          (let ((actor (find-object (list :actor (getf slots :id)))))
            (enter-actor world actor)
            (push actor (get-actors world (coords actor)))))
        (dolist (slots buildings)
          (let ((building (find-object (cons :building (getf slots :coords)))))
            (setf (overlay (get-tile (playfield world) (coords building))) building)))
        (dolist (stack stacks)
          (let ((actors (mapcar #'find-object stack)))
            (setf (get-actors world (coords (first actors))) actors)))
        (decode-slots world world-slots #'find-object)
        (world-geography world)
        (dolist (computer (computers world))
          (explore-land world computer
                        (make-instance 'actor :kind (first +start-actors+)
                                              :owner (player computer)
                                              :coords (home computer))))
        (values world (find-object player) (decode view #'find-object))))))

;;; Writing and reading

(defun write-data (data stream &optional (indent 0))
  "Write DATA to STREAM, so that humans can read it: what is short in one line, otherwise
line by line. A keyword and its value stay together. INDENT is the current column."
  (let ((text (prin1-to-string data)))
    (cond
      ((or (atom data) (<= (+ indent (length text)) +save-columns+))
       (write-string text stream))
      ((every #'atom data)
       (write-atoms data stream (1+ indent)))
      (t
       (write-char #\( stream)
       (loop with key = nil
             for (part . more) on data
             for first-p = t then nil
             do
                (cond
                  (first-p)
                  (key (write-char #\Space stream))
                  (t (format stream "~%~V@T" (1+ indent))))
                (write-data part stream (+ indent 1
                                           (if key
                                               (1+ (length (prin1-to-string key)))
                                               0)))
                (setf key (when (and (keywordp part) (null key) more)
                            part)))
       (write-char #\) stream)))))

(defun write-atoms (atoms stream indent)
  "Write the list ATOMS with as many of them in a line as possible."
  (write-char #\( stream)
  (loop with column = indent
        for atom in atoms
        for text = (prin1-to-string atom)
        for first-p = t then nil
        do
           (cond
             (first-p)
             ((> (+ column 1 (length text)) +save-columns+)
              (format stream "~%~V@T" indent)
              (setf column indent))
             (t
              (write-char #\Space stream)
              (incf column)))
           (write-string text stream)
           (incf column (length text)))
  (write-char #\) stream))

(defmacro with-save-syntax (&body body)
  "Evaluate BODY, so that data is written and read the same way everywhere."
  `(with-standard-io-syntax
     (let ((*print-readably* nil)       ; else some strings look strange
           (*print-case* :downcase)
           (*read-eval* nil))           ; files can't execute anything
       ,@body)))

(defun save-game (world player file &optional view)
  "Write the state of WORLD to FILE. See GAME-DATA. If it fails, an existing file isn't
changed."
  (let ((data (game-data world player view)))
    (with-open-file (out file :direction :output :if-exists :supersede
                              :external-format :utf-8)
      (with-save-syntax
        (format out ";;; A saved game of The World, see documentation.org~%")
        (write-data data out)
        (terpri out)))
    file))

(defun load-game (file)
  "Return the world saved in FILE, its player and the plist for the GUI. See
RESTORE-GAME."
  (restore-game
   (with-open-file (in file :external-format :utf-8)
     (with-save-syntax
       (handler-case (read in)
         ((or reader-error end-of-file) ()
           (error "This is no saved game, or it is damaged.")))))))
