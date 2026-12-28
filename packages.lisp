(in-package :cl)

(defpackage :net.diesenbacher.the-world
  (:use :cl :3d-vectors)
  (:nicknames :the-world))

(defpackage :net.diesenbacher.map-generation
  (:use :cl)
  (:nicknames :map-generation)
  (:export #:generate-map #:print-map
           #:tile #:tile-kind #:tile-height
           #:*tile-kinds* #:*sea-level*
           #:make-heap #:heap-push #:heap-pop))



