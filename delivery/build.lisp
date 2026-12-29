;;; Builds the program for the system, SBCL is running on. Used by linux.sh and windows.sh
;;; with these variables of the environment:
;;;
;;;   PROGRAM  the file to write
;;;   SOURCES  the directory with the game and all Lisp libraries, see sources.lisp

(require :asdf)

(flet ((variable (name)
         (or (uiop:getenvp name)
             (error "The variable ~A of the environment is missing." name))))
  (asdf:initialize-source-registry
   `(:source-registry
     (:tree ,(uiop:ensure-directory-pathname (variable "SOURCES")))
     :ignore-inherited-configuration))
  (asdf:load-system :the-world)
  (uiop:symbol-call :the-world :save-program
                    (sb-ext:parse-native-namestring (variable "PROGRAM"))))
