(in-package :cl-user)
;;(declaim (optimize (debug 0) (speed 3)))
(asdf:defsystem
    :the-world
  :version "0.1"
  :depends-on (:cl-raylib) 
  :components ((:file "packages")
               (:file "map-generation" :depends-on ("packages"))
               (:file "load-assets" :depends-on ("packages"))
               (:file "map"
                :depends-on ("packages" "load-assets" "map-generation"))
               (:file "the-world" :depends-on ("packages" "map"))))

