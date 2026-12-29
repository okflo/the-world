(in-package :cl-user)
;; A library of its own, it knows nothing about The World.
(asdf:defsystem
    :file-browser
  :version "0.1"
  :license "zlib"
  :description "A simple file browser for raylib, to choose a file to save or load."
  :depends-on (:cl-raylib :cffi)
  :in-order-to ((asdf:test-op (asdf:test-op :file-browser/tests)))
  :components ((:file "file-browser")))

(asdf:defsystem
    :file-browser/tests
  :depends-on (:file-browser :parachute)
  :components ((:file "tests"))
  :perform (asdf:test-op (operation system)
             (uiop:symbol-call :parachute :test :file-browser-tests)))
