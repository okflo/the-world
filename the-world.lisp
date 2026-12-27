(in-package :the-world)

(defclass world ()
  ((playfield :initarg :playfield :accessor playfield
              :documentation "Playfield.")
   (camera :initarg :camera :accessor camera)
   (selected-tiles :initform nil :accessor selected-tiles)
   (arena)
   (message :initform "" :initarg :message :accessor message)))


(defun make-world ()
  (load-sheets)
  (let ((world
         (make-instance 'world
                        :playfield
                        (make-instance 'playfield
                                       :size '(200 200)
                                       :field  (generate-map '(200 200))
                                       ;;(load-map "~/the-world.map" '(100 100))
                                       )
                        :camera
                        (cl-raylib:make-camera2d
                         :offset (vec 0 0)
                         :target (vec 0 0)
                         :rotation 0.0
                         :zoom 0.5))))

    world))

(defun clamp (v min max)
  "Return V limited to the inclusive range [MIN, MAX].
MIN is expected to be less than or equal to MAX."
  (if (> v max)
      max (if (< v min)
              min v)))

(defun vec2list-floor (vec)
  (list (floor (vx vec))
        (floor (vy vec))))

(defun vec2list-ceiling (vec)
  (list (ceiling (vx vec))
        (ceiling (vy vec))))

(defun handle-input (world)
  (let ((wheel (raylib:get-mouse-wheel-move))
        scale)
    ;; keys
    (case (raylib:get-key-pressed)
      (:key-s
       (save-map (field (playfield world))
                 "/home/okflo/the-world.map"))
      (:key-zero
       (change-selected-tiles world 'water))
      (:key-one
       (change-selected-tiles world 'mountain))
      (:key-two
       (change-selected-tiles world 'hills))
      (:key-three
       (change-selected-tiles world 'desert))
      (:key-four
       (change-selected-tiles world 'light-woods))
      (:key-five
       (change-selected-tiles world 'dense-woods))
      (:key-six
       (change-selected-tiles world 'meadow))
      (:key-t
       (print
        (mapcar (lambda (x)
                  (coords x)) (tiles-currently-visible world)))))
    ;; wheel
    (when (/= wheel 0 )
      (let ((mouse-world-pos
              (raylib:get-screen-to-world-2d (raylib:get-mouse-position)
                                             (camera world))))
        (setf (raylib:camera2d-offset (camera world))
              (raylib:get-mouse-position))
        (setf (raylib:camera2d-target (camera world))
              mouse-world-pos)
        (setf scale (* wheel 0.05))
        (setf (raylib:camera2d-zoom (camera world))
              (clamp (+ (raylib:camera2d-zoom (camera world)) scale) 0.1 3.0))))
    ;; mouse-button-right
    (when (or (raylib:is-mouse-button-pressed :mouse-button-right)
              (raylib:is-key-down :key-space))
      (let ((delta (raylib:get-mouse-delta)))
        (setf delta (v* delta (/ -1 (raylib:camera2d-zoom (camera world)))))
        (setf (raylib:camera2d-target (camera world))
              (v+ (raylib:camera2d-target (camera world))
                  delta))))
    ;; mouse-botton-left
    (cond
      ((and (raylib:is-mouse-button-pressed :mouse-button-left)
            (or (raylib:is-key-down :key-left-shift)
                (raylib:is-key-down :key-right-shift)))
       (push (tile-under-pointer world)
             (selected-tiles world)))
      ((raylib:is-mouse-button-pressed :mouse-button-left)
       (setf (selected-tiles world)
             (list (tile-under-pointer world)))))))

(defun handle-calcs (world)
  (declare (ignore world))
  nil)

(defun draw-compass ()
  (raylib:draw-circle (- (raylib:get-screen-width) 100)
                      (- (raylib:get-screen-height) 100)
                      75.0
                      (raylib:make-rgba 250 230 230 200))
  (raylib:draw-texture +compass+
                       (- (raylib:get-screen-width) 169)
                       (- (raylib:get-screen-height) 169)
                       :white)
  (raylib:draw-texture +compass+
                       (- (raylib:get-screen-width) 170)
                       (- (raylib:get-screen-height) 170) :black))

(defun handle-drawing (world)
  (raylib:with-drawing
    (raylib:clear-background :lightgray)
    (raylib:with-mode-2d ((camera world))
      (loop for i in (tiles-currently-visible world)
            do
               (repaint-tile i)
               (when (find i (selected-tiles world))
                 (raylib:draw-rectangle-lines-ex
                  (raylib:make-rectangle
                   :x (* (first (coords i)) +tile-width+)
                   :y (* (second (coords i)) +tile-height+)
                   :width +tile-width+
                   :height +tile-height+)
                  5.0 :red)))
      (raylib:draw-texture (second (assoc 'ship +actors+))
                           1230 1120 :white))
    (draw-compass)))

(defparameter +last-world+ nil)

(defun the-world ()
  (raylib:set-config-flags 4)
  (raylib:set-target-fps 50)
  (raylib:with-window (1024 1024 "The World")
    (let ((world (make-world)))
      (place-actor world 'wizard '(2 2))
      (setf +last-world+ world)
      (loop while (not (raylib:window-should-close))
            do
               (handle-input world)
               (handle-calcs world)
               (handle-drawing world))
      (unload-sheets))))




