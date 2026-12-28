(in-package :cl-user)
;;(declaim (optimize (debug 0) (speed 3)))
(asdf:defsystem
    :the-world
  :version "0.1"
  :depends-on (:cl-raylib :cffi) 
  :components ((:file "packages")
               (:file "map-generation" :depends-on ("packages"))
               (:file "map"
                :depends-on ("packages" "map-generation"))
               (:file "players" :depends-on ("packages"))
               (:file "actors" :depends-on ("packages" "map" "players"))
               (:file "load-assets" :depends-on ("packages" "map" "actors"))
               (:file "the-world" :depends-on ("packages" "map" "actors"))
               (:file "movement"
                :depends-on ("packages" "map-generation" "map" "actors" "the-world"))
               (:file "orders"
                :depends-on ("packages" "map" "players" "actors" "the-world"
                             "movement"))
               (:file "gui"
                :depends-on ("packages" "load-assets" "map" "actors" "the-world"
                             "movement" "orders"))))

