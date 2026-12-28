(in-package :the-world-tests)

;;; Only what doesn't need a window.

(define-test gui)

(define-test texts
  :parent gui
  (is string= "Dense wood" (kind-name :dense-wood))
  (flet ((text (height)
           (height-text (make-tile :meadow '(0 0) height))))
    (is string= "Height unknown" (text nil))
    (is string= "10000 ft above sea" (text 1))
    (is string= "10000 ft below sea" (text 0))
    (is string= "At sea level" (text map-generation:*sea-level*))))

(define-test symbols
  :parent gui
  (loop for (name) in +tasks+
        do
           (true (assoc name +task-symbols+) "~S has a symbol" name)))
