(in-package :cl-user)
;;(declaim (optimize (debug 0) (speed 3)))
(asdf:defsystem
    :the-world
  :version "0.1"
  :depends-on (:cl-raylib :cffi) 
  :components ((:file "packages")
               (:file "map-generation" :depends-on ("packages"))
               (:file "resources" :depends-on ("packages"))
               (:file "map"
                :depends-on ("packages" "map-generation" "resources"))
               (:file "players" :depends-on ("packages" "resources"))
               (:file "actors" :depends-on ("packages" "map" "players"))
               (:file "load-assets" :depends-on ("packages" "map" "players" "actors"))
               (:file "the-world" :depends-on ("packages" "map" "actors"))
               (:file "movement"
                :depends-on ("packages" "map-generation" "map" "actors" "the-world"))
               (:file "buildings"
                :depends-on ("packages" "resources" "map" "players" "actors"))
               (:file "tasks"
                :depends-on ("packages" "map" "players" "actors" "movement"
                             "buildings"))
               (:file "economy"
                :depends-on ("packages" "resources" "map" "players" "actors"
                             "the-world" "buildings" "tasks"))
               (:file "orders"
                :depends-on ("packages" "map" "players" "actors" "the-world"
                             "movement" "buildings" "tasks"))
               (:file "computer"
                :depends-on ("packages" "resources" "map" "players" "actors"
                             "the-world" "movement" "buildings" "tasks"
                             "economy" "orders"))
               (:file "gui"
                :depends-on ("packages" "load-assets" "map" "actors" "the-world"
                             "movement" "buildings" "tasks" "economy" "orders"
                             "computer"))))

