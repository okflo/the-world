(in-package :cl-user)
;;(declaim (optimize (debug 0) (speed 3)))
;; The library in this directory, so that ASDF finds it without further configuration.
(asdf:load-asd (merge-pathnames "file-browser/file-browser.asd"
                                (or *load-truename* *compile-file-truename*)))
(asdf:defsystem
    :the-world
  :version "0.4"
  :license "zlib"
  :depends-on (:cl-raylib :cffi :file-browser :usocket :bordeaux-threads :babel)
  :in-order-to ((asdf:test-op (asdf:test-op :the-world/tests)))
  :components ((:file "packages")
               (:file "features" :depends-on ("packages"))
               (:file "map-generation" :depends-on ("packages"))
               (:file "chance" :depends-on ("packages"))
               (:file "resources" :depends-on ("packages" "chance"))
               (:file "map"
                :depends-on ("packages" "map-generation" "chance" "resources"))
               (:file "players" :depends-on ("packages" "resources"))
               (:file "actors" :depends-on ("packages" "map" "players"))
               (:file "sights" :depends-on ("packages"))
               (:file "glimpses" :depends-on ("packages" "sights"))
               (:file "effects" :depends-on ("packages" "sights" "glimpses"))
               (:file "load-assets"
                :depends-on ("packages" "map" "players" "actors" "sights"))
               (:file "the-world" :depends-on ("packages" "chance" "map" "actors"))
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
               (:file "riding"
                :depends-on ("packages" "map" "actors" "the-world" "movement" "tasks"
                             "attacks" "ships"))
               (:file "geography"
                :depends-on ("packages" "map" "actors" "the-world" "ships"))
               (:file "economy"
                :depends-on ("packages" "resources" "map" "players" "actors"
                             "the-world" "buildings" "tasks"))
               (:file "trade"
                :depends-on ("packages" "resources" "map" "players" "actors" "the-world"
                             "attacks" "tasks" "geography" "economy"))
               (:file "orders"
                :depends-on ("packages" "features" "map" "players" "actors"
                             "the-world" "movement" "buildings" "attacks" "tasks"
                             "ships" "trade"))
               (:file "computer"
                :depends-on ("packages" "resources" "map" "players" "actors"
                             "chance" "the-world" "movement" "exploring" "buildings"
                             "ships" "attacks" "tasks" "economy" "orders"))
               (:file "computer-ships"
                :depends-on ("packages" "map" "players" "actors" "the-world" "ships"
                             "geography" "exploring" "attacks" "tasks" "orders"
                             "computer"))
               (:file "game"
                :depends-on ("packages" "players" "actors" "the-world" "computer"))
               (:file "session"
                :depends-on ("packages" "chance" "map" "players" "actors" "the-world"
                             "orders"))
               (:file "saving"
                :depends-on ("packages" "map" "players" "actors" "the-world" "attacks"
                             "geography" "computer"))
               (:file "connection" :depends-on ("packages" "saving"))
               (:file "network"
                :depends-on ("packages" "features" "players" "actors" "computer"
                             "computer-ships" "game" "session" "saving" "connection"))
               (:file "gui"
                :depends-on ("packages" "features" "exploring" "sights" "glimpses" "effects" "load-assets" "map" "actors" "the-world"
                             "movement" "buildings" "attacks" "tasks" "economy"
                             "orders" "computer" "game" "ships" "saving" "session"
                             "network"))
               (:file "about" :depends-on ("packages" "features" "gui"))
               (:file "game-menu"
                :depends-on ("packages" "load-assets" "saving" "gui" "about"))
               (:file "start-screen"
                :depends-on ("packages" "load-assets" "players" "the-world" "game"
                             "gui" "game-menu"))
               (:file "party-view"
                :depends-on ("packages" "session" "network" "gui" "game-menu"
                             "start-screen"))
               (:file "lobby"
                :depends-on ("packages" "game" "network" "gui" "start-screen"
                             "party-view"))
               (:file "main"
                :depends-on ("packages" "features" "load-assets" "gui" "game-menu"
                             "start-screen" "party-view" "lobby" "game" "the-world"
                             "session"))))
;; Run them with (asdf:test-system :the-world). A single one can be run with
;; (parachute:test 'the-world-tests::hunger).
(asdf:defsystem
    :the-world/tests
  :depends-on (:the-world :parachute :file-browser/tests)
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "helpers")
               (:file "chance")
               (:file "resources")
               (:file "map")
               (:file "movement")
               (:file "orders")
               (:file "tasks")
               (:file "buildings")
               (:file "ships" :depends-on ("package" "helpers"))
               (:file "riding" :depends-on ("package" "helpers"))
               (:file "economy")
               (:file "trade" :depends-on ("package" "helpers"))
               (:file "attacks")
               (:file "world")
               (:file "computer")
               (:file "exploring" :depends-on ("package" "helpers"))
               (:file "sights" :depends-on ("package" "helpers"))
               (:file "glimpses" :depends-on ("package" "helpers"))
               (:file "gui")
               (:file "game")
               (:file "start-screen")
               (:file "computer-ships")
               (:file "saving")
               (:file "session")
               (:file "network")
               (:file "game-menu")
               (:file "about")
               (:file "lobby")
               (:file "main")
               (:file "documentation")
               (:file "manual"))
  :perform (asdf:test-op (operation system)
             (uiop:symbol-call :parachute :test
                               '(:file-browser-tests :the-world-tests))))
