(in-package :the-world)

(defun root-path ()
  (asdf:system-source-directory :the-world))
(defun assets-file (file)
  (format nil "~A/assets/~A"
          (namestring (root-path))
          file))

;;; Textures are only valid as long as the window is open. So they are kept
;;; here, separated from the model, and are looked up by kind when drawing.

(defparameter +tile-textures+ (make-hash-table)
  "Kind of tile -> texture.")
(defparameter +actor-textures+ (make-hash-table)
  "Kind of actor -> texture.")
(defparameter +overlay-textures+ (make-hash-table)
  "Kind of overlay -> texture.")
(defparameter +compass+ nil)

(defun load-sheet (textures definitions filename width)
  "Fill the hash-table TEXTURES with the images of the first row of a sheet.
The images are WIDTH wide and high and in the same order as DEFINITIONS."
  (let ((sheet (raylib:load-image (assets-file filename))))
    (loop for (kind) in definitions
          for x from 0 by width
          do
             (let ((img (raylib:image-from-image
                         sheet
                         (raylib:make-rectangle :x x :y 0.0
                                                :width width :height width))))
               (setf (gethash kind textures)
                     (raylib:load-texture-from-image img))
               (raylib:unload-image img)))
    (raylib:unload-image sheet)))

(defun load-sheets ()
  "Load all textures. The window has to be open."
  (load-sheet +tile-textures+ +tiles+ "tileset.png" 256)
  (load-sheet +actor-textures+ +actors+ "actors_sheet.png" 160)
  (load-sheet +overlay-textures+ +overlays+ "overlays_sheet.png" 256)
  (setf +compass+ (raylib:load-texture (assets-file "compass-small.png"))))

(defun unload-sheet (textures)
  (loop for texture being the hash-values of textures
        do
           (raylib:unload-texture texture))
  (clrhash textures))

(defun unload-sheets ()
  (unload-sheet +tile-textures+)
  (unload-sheet +actor-textures+)
  (unload-sheet +overlay-textures+)
  (raylib:unload-texture +compass+)
  (setf +compass+ nil))

(defun find-texture (kind textures)
  "Return the texture of KIND, or the one of the :unknown tile, if there is none."
  (or (gethash kind textures)
      (gethash :unknown +tile-textures+)))

(defun actor-texture (kind)
  (find-texture kind +actor-textures+))

(defun overlay-texture (kind)
  (find-texture kind +overlay-textures+))

(defgeneric texture-of (object)
  (:documentation "Return the texture to draw OBJECT with.")
  (:method ((tile tile))
    (find-texture (kind tile) +tile-textures+))
  (:method ((actor actor))
    (actor-texture (kind actor))))
