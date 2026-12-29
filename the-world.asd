(in-package :cl-user)
;;(declaim (optimize (debug 0) (speed 3)))
(asdf:defsystem
    :the-world
  :version "0.1"
  :depends-on (:cl-raylib :cffi)
  :in-order-to ((asdf:test-op (asdf:test-op :the-world/tests)))
  :components ((:file "packages")
               (:file "features" :depends-on ("packages"))
               (:file "map-generation" :depends-on ("packages"))
               (:file "resources" :depends-on ("packages"))
               (:file "map"
                :depends-on ("packages" "map-generation" "resources"))
               (:file "players" :depends-on ("packages" "resources"))
               (:file "actors" :depends-on ("packages" "map" "players"))
               (:file "sights" :depends-on ("packages"))
               (:file "load-assets"
                :depends-on ("packages" "map" "players" "actors" "sights"))
               (:file "the-world" :depends-on ("packages" "map" "actors"))
               (:file "movement"
                :depends-on ("packages" "map-generation" "map" "actors" "the-world"))
               (:file "exploring"
                :depends-on ("packages" "features" "map" "players" "actors"
                             "the-world" "movement"))
               (:file "buildings"
                :depends-on ("packages" "resources" "map" "players" "actors"))
               (:file "attacks"
                :depends-on ("packages" "map" "players" "actors" "the-world"
                             "movement"))
               (:file "tasks"
                :depends-on ("packages" "map" "players" "actors" "movement"
                             "buildings" "attacks"))
               (:file "ships"
                :depends-on ("packages" "map" "players" "actors" "the-world"
                             "movement" "tasks" "attacks"))
               (:file "geography"
                :depends-on ("packages" "map" "actors" "the-world" "ships"))
               (:file "economy"
                :depends-on ("packages" "resources" "map" "players" "actors"
                             "the-world" "buildings" "tasks"))
               (:file "orders"
                :depends-on ("packages" "features" "map" "players" "actors"
                             "the-world" "movement" "buildings" "attacks" "tasks"
                             "ships"))
               (:file "computer"
                :depends-on ("packages" "resources" "map" "players" "actors"
                             "the-world" "movement" "exploring" "buildings"
                             "ships" "attacks" "tasks" "economy" "orders"))
               (:file "computer-ships"
                :depends-on ("packages" "map" "players" "actors" "the-world" "ships"
                             "geography" "exploring" "attacks" "tasks" "orders"
                             "computer"))
               (:file "game"
                :depends-on ("packages" "players" "actors" "the-world" "computer"))
               (:file "gui"
                :depends-on ("packages" "features" "exploring" "sights" "load-assets" "map" "actors" "the-world"
                             "movement" "buildings" "attacks" "tasks" "economy"
                             "orders" "computer" "game" "ships"))
               (:file "start-screen"
                :depends-on ("packages" "load-assets" "players" "the-world" "game"
                             "gui"))))
;; Run them with (asdf:test-system :the-world). A single one can be run with
;; (parachute:test 'the-world-tests::hunger).
(asdf:defsystem
    :the-world/tests
  :depends-on (:the-world :parachute)
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "helpers")
               (:file "resources")
               (:file "map")
               (:file "movement")
               (:file "orders")
               (:file "tasks")
               (:file "buildings")
               (:file "ships" :depends-on ("package" "helpers"))
               (:file "economy")
               (:file "attacks")
               (:file "world")
               (:file "computer")
               (:file "exploring" :depends-on ("package" "helpers"))
               (:file "sights" :depends-on ("package" "helpers"))
               (:file "gui")
               (:file "game")
               (:file "start-screen")
               (:file "computer-ships")
               (:file "documentation")
               (:file "manual"))
  :perform (asdf:test-op (operation system)
             (uiop:symbol-call :parachute :test :the-world-tests)))
