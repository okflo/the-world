(in-package :the-world)

;;; The lands and seas of a map: parts, whose tiles are connected with each other.
;;; Mountains separate lands, as most warriors can't cross them. This takes some time,
;;; but the ground doesn't change, so it is done only once.

(defclass geography ()
  ((lands :initarg :lands :reader lands
          :documentation "Array: the number of the land of each tile or nil.")
   (land-sizes :initarg :land-sizes :reader land-sizes
               :documentation "Vector: number of a land -> how many tiles it has.")
   (seas :initarg :seas :reader seas
         :documentation "Array: the number of the sea of each tile or nil.")
   (sea-sizes :initarg :sea-sizes :reader sea-sizes
              :documentation "Vector: number of a sea -> how many tiles it has.")
   (coasts :initform nil :accessor coasts
           :documentation "List of lists: the coords of a tile, where ships can anchor,
the number of its sea and the number of the land beside it."))
  (:documentation "Which tiles are connected with each other."))

(defun find-parts (world terrain)
  "Return an array with the number of the connected part of TERRAIN for each tile (nil
for the others), and a vector with the sizes of the parts."
  (let* ((field (field (playfield world)))
         (numbers (make-array (array-dimensions field) :initial-element nil))
         (sizes (make-array 0 :adjustable t :fill-pointer t)))
    (flet ((new-p (x y)
             (and (array-in-bounds-p field x y)
                  (null (aref numbers x y))
                  (terrain-includes-p terrain (kind (aref field x y))))))
      (dotimes (x (array-dimension field 0))
        (dotimes (y (array-dimension field 1))
          (when (new-p x y)
            (let ((number (fill-pointer sizes))
                  (size 0)
                  (border (list (list x y))))
              (setf (aref numbers x y) number)
              (loop while border
                    for (from-x from-y) = (pop border)
                    do
                       (incf size)
                       (loop for (dx dy) in '((1 0) (-1 0) (0 1) (0 -1))
                             for next-x = (+ from-x dx)
                             for next-y = (+ from-y dy)
                             when (new-p next-x next-y)
                               do
                                  (setf (aref numbers next-x next-y) number)
                                  (push (list next-x next-y) border)))
              (vector-push-extend size sizes))))))
    (values numbers sizes)))

(defun find-coasts (world geography)
  "Return the COASTS for GEOGRAPHY.
Straits between two lands are left out, there nobody knows, on which side the
passengers go ashore."
  (loop with seas = (seas geography)
        for x below (array-dimension seas 0)
        append (loop for y below (array-dimension seas 1)
                     for sea = (aref seas x y)
                     for lands = (when sea
                                   (remove-duplicates
                                    (loop for (place-x place-y)
                                            in (landing-places world (list x y))
                                          collect (aref (lands geography)
                                                        place-x place-y))))
                     when (= (length lands) 1)
                       collect (list (list x y) sea (first lands)))))

(defun world-geography (world)
  "Return the geography of WORLD, it is found out, when it is needed first."
  (or (geography world)
      (multiple-value-bind (lands land-sizes) (find-parts world '(:land))
        (multiple-value-bind (seas sea-sizes) (find-parts world '(:sea))
          (let ((geography (make-instance 'geography :lands lands
                                                     :land-sizes land-sizes
                                                     :seas seas
                                                     :sea-sizes sea-sizes)))
            (setf (coasts geography) (find-coasts world geography)
                  (geography world) geography))))))

(defun land-at (world coords)
  "Return the number of the land at COORDS or nil, if there is none."
  (let ((lands (lands (world-geography world))))
    (when (array-in-bounds-p lands (first coords) (second coords))
      (aref lands (first coords) (second coords)))))

(defun land-size (world land)
  "Return, how many tiles the land with the number LAND has."
  (aref (land-sizes (world-geography world)) land))

(defun sea-at (world coords)
  "Return the number of the sea at COORDS or, for harbours, of the largest one beside
it. If there is none, return nil."
  (let* ((geography (world-geography world))
         (seas (seas geography)))
    (destructuring-bind (x y) coords
      (or (aref seas x y)
          (loop with best = nil
                for (dx dy) in '((1 0) (-1 0) (0 1) (0 -1))
                for sea = (when (array-in-bounds-p seas (+ x dx) (+ y dy))
                            (aref seas (+ x dx) (+ y dy)))
                when (and sea
                          (or (null best)
                              (> (sea-size world sea) (sea-size world best))))
                  do
                     (setf best sea)
                finally
                   (return best))))))

(defun sea-size (world sea)
  "Return, how many tiles the sea with the number SEA has."
  (aref (sea-sizes (world-geography world)) sea))
