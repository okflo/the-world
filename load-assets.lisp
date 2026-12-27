(in-package :the-world)

(defun root-path ()
  (asdf:system-source-directory :the-world))
(defun assets-file (file)
  (format nil "~A/assets/~A"
          (namestring (root-path))
          file))

(defun load-sheet (list filename width)
  (let ((sheet (raylib:load-image (assets-file filename))))
    (setf list
          (loop for i in list
                for ipos = 0 then (incf ipos)
                collect
                (list
                 (first i)
                 (let* ((img (raylib:image-from-image
                              sheet
                              (raylib:make-rectangle :x (* width ipos) :y 0.0
                                                     :width width :height width)))
                        (text (raylib:load-texture-from-image img)))
                   (raylib:unload-image img)
                   text))))
    (make-tile 'unknown (list nil nil))
    (raylib:unload-image sheet)
    list))

(defparameter +compass+ nil)

(defun load-sheets ()
  (setf +tiles+ (load-sheet +tiles+ "tileset.png" 256))
  (setf +actors+ (load-sheet +actors+ "actors_sheet.png" 160))
  (setf +overlays+ (load-sheet +overlays+ "overlays_sheet.png" 256))
  (setf +compass+ (raylib:load-texture (assets-file "compass-small.png"))))

(defun unload-sheet (sheet)
  (loop for i in sheet
        do
           (raylib:unload-texture (second i))))

(defun unload-sheets ()
  (unload-sheet +tiles+)
  (unload-sheet +actors+)
  (unload-sheet +overlays+)
  (raylib:unload-texture +compass+))

