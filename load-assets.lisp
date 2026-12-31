(in-package :the-world)

(defvar +root+ nil
  "The directory of the delivered game, see main.lisp. In the REPL it is nil.")

(defun root-path ()
  "Return the directory, that contains the one with the assets."
  (or +root+ (asdf:system-source-directory :the-world)))

(defun assets-file (file)
  "Return the whole name of FILE in the directory of the assets."
  (let ((name (sb-ext:native-namestring
               (merge-pathnames (format nil "assets/~A" file) (root-path)))))
    (unless (probe-file (sb-ext:parse-native-namestring name))
      ;; raylib would go on without it and fail somewhere else
      (error "The file ~A is missing." name))
    ;; On Windows, raylib can't open files in directories like C:/Jörg/. So the delivered
    ;; game runs in its own directory, see ENTER-DIRECTORY.
    (if (and +root+ (member :win32 *features*))
        (format nil "assets/~A" file)
        name)))

;;; Textures are only valid as long as the window is open. So they are kept
;;; here, separated from the model, and are looked up by kind when drawing.

(defparameter +tile-textures+ (make-hash-table)
  "Kind of tile -> texture.")
(defparameter +actor-textures+ (make-hash-table :test 'equal)
  "List of the kind of actor and the color of its owner or nil -> texture.")
(defparameter +overlay-textures+ (make-hash-table :test 'equal)
  "List of the kind of overlay and the color of its owner or nil -> texture.")
(defparameter +sight-textures+ (make-hash-table)
  "Image of +SIGHT-IMAGES+ -> texture.")
(defparameter +front-textures+ (make-hash-table)
  "Kind of tile -> texture with only the hills or trees, without the ground.")
(defparameter +symbol-textures+ (make-hash-table)
  "Style of the symbols of the tasks -> texture of its sheet, see SYMBOL-TEXTURE.")
(defparameter +compass+ nil)

(defparameter +ink+ '(203 55 60)
  "The red of the hatching in the sheets, which is replaced by the players' colors.")

(defun replace-ink (pixels number color)
  "Replace the red ink by COLOR in NUMBER PIXELS (a pointer to RGBA-bytes).
The edges are mixed with white or black, so replace as much as there is of it."
  (let ((ink-strength (- (first +ink+) (second +ink+))))
    (loop for i from 0 below (* 4 number) by 4
          for red = (cffi:mem-ref pixels :unsigned-char i)
          for green = (cffi:mem-ref pixels :unsigned-char (+ i 1))
          for blue = (cffi:mem-ref pixels :unsigned-char (+ i 2))
          for part = (/ (float (- red (max green blue))) ink-strength)
          when (> part 0.02)
            do
               (loop for value in (list red green blue)
                     for from in +ink+
                     for to in color
                     for offset from i
                     do
                        (setf (cffi:mem-ref pixels :unsigned-char offset)
                              (max 0 (min 255 (round (+ value
                                                        (* (min part 1.0)
                                                           (- to from)))))))))))

(defun load-colored-texture (image width color)
  "Return a texture of IMAGE, WIDTH wide and high, with its red ink in COLOR."
  (let ((texture (raylib:load-texture-from-image image))
        (pixels (raylib:load-image-colors image)))
    (replace-ink pixels (* width width) color)
    (raylib:update-texture texture pixels)
    (raylib:unload-image-colors pixels)
    texture))

(defun load-sheet (textures definitions filename width &optional colors)
  "Fill the hash-table TEXTURES with the images of the first row of a sheet.
The images are WIDTH wide and high and in the same order as DEFINITIONS. If there
are COLORS, the keys are lists of kind and color (nil for the original one)."
  (let ((sheet (raylib:load-image (assets-file filename))))
    (loop for (kind) in definitions
          for x from 0 by width
          do
             (let ((img (raylib:image-from-image
                         sheet
                         (raylib:make-rectangle :x x :y 0.0
                                                :width width :height width))))
               (setf (gethash (if colors (list kind nil) kind) textures)
                     (raylib:load-texture-from-image img))
               (loop for color in colors
                     do
                        (setf (gethash (list kind color) textures)
                              (load-colored-texture img width color)))
               (raylib:unload-image img)))
    (raylib:unload-image sheet)))

;;; The symbols of the tasks. Their sheets are drawn by assets/draw-symbols.py: a row for each
;;; symbol, see +SYMBOL-PICTURES+, with the pictures of its movement.

(defparameter +symbol-sheets+
  '((:tools "symbols-tools.png") (:hands "symbols-hands.png") (:folk "symbols-folk.png"))
  "Style of the symbols of the tasks -> the file with its pictures.")
(defparameter +symbol-width+ 128
  "Width and height of a picture in the sheets of the symbols.")

(defun load-white-texture (filename)
  "Return the texture of FILENAME with white instead of any other color, so it can be drawn in each one."
  (let* ((image (raylib:load-image (assets-file filename)))
         (texture (raylib:load-texture-from-image image))
         (pixels (raylib:load-image-colors image)))
    (dotimes (i (* (raylib:texture-width texture) (raylib:texture-height texture)))
      (dotimes (part 3)
        (setf (cffi:mem-ref pixels :unsigned-char (+ (* 4 i) part)) 255)))
    (raylib:update-texture texture pixels)
    (raylib:unload-image-colors pixels)
    (raylib:unload-image image)
    (raylib:set-texture-filter texture 1) ; bilinear
    texture))

(defun load-smooth-texture (filename)
  "Return the texture of FILENAME, that also looks fine, when it is drawn much smaller."
  (let ((texture (raylib:load-texture (assets-file filename)))
        (type '(:struct raylib::%texture)))
    (cffi:with-foreign-object (pointer type)
      (setf (cffi:mem-ref pointer type) texture)
      (raylib:gen-texture-mipmaps pointer)
      (let ((texture (cffi:mem-ref pointer type)))
        (raylib:set-texture-filter texture 2) ; trilinear
        texture))))

(defun symbol-texture (style)
  "Return the texture with the symbols of STYLE, or nil, if they are drawn with lines.
It is loaded, when it is needed for the first time, so the style can be changed at any time."
  (or (gethash style +symbol-textures+)
      (let ((filename (second (assoc style +symbol-sheets+))))
        (when filename
          (setf (gethash style +symbol-textures+) (load-smooth-texture filename))))))

;;; Animals peek out from behind hills and trees. So these are needed without the
;;; ground, to draw them once more in front of the animals.

(defparameter +ground-size+ 10000
  "White areas with at least that many pixels are the ground of a tile.")

(defun white-area (white-p start)
  "Return a list of the indices connected with START in WHITE-P, a square given as
vector. They are set to nil there."
  (let ((width (isqrt (length white-p)))
        (open (list start))
        (area nil))
    (setf (aref white-p start) nil)
    (loop while open
          for index = (pop open)
          for (y x) = (multiple-value-list (floor index width))
          do
             (push index area)
             (loop for (next inside-p) in (list (list (1- index) (plusp x))
                                                (list (1+ index) (< x (1- width)))
                                                (list (- index width) (plusp y))
                                                (list (+ index width)
                                                      (< y (1- width))))
                   when (and inside-p (aref white-p next))
                     do
                        (setf (aref white-p next) nil)
                        (push next open)))
    area))

(defun ground-pixels (white-p &optional (size +ground-size+))
  "Return a list of the indices of all areas in WHITE-P with at least SIZE pixels."
  (loop with white-p = (copy-seq white-p)
        for start from 0 below (length white-p)
        when (aref white-p start)
          append (let ((area (white-area white-p start)))
                   (when (>= (length area) size)
                     area))))

(defun load-front-texture (image width)
  "Return a texture of IMAGE, WIDTH wide and high, with a transparent ground."
  (let* ((pixels (raylib:load-image-colors image))
         (number (* width width))
         (white-p (make-array number))
         ;; the image itself may be of a format without transparency
         (empty (raylib:gen-image-color width width :blank))
         (texture (raylib:load-texture-from-image empty)))
    (dotimes (i number)
      (setf (aref white-p i) (> (cffi:mem-ref pixels :unsigned-char (* 4 i)) 127)))
    (dolist (i (ground-pixels white-p))
      (setf (cffi:mem-ref pixels :unsigned-char (+ 3 (* 4 i))) 0))
    (raylib:update-texture texture pixels)
    (raylib:unload-image-colors pixels)
    (raylib:unload-image empty)
    texture))

(defun load-front-textures ()
  "Load the ones for all kinds of tiles, where animals peek out."
  (let ((sheet (raylib:load-image (assets-file "tileset.png"))))
    (loop for (kind) in +tiles+
          for x from 0 by 256
          when (find :peek (rest (assoc kind +sights+))
                     :key (lambda (sight) (getf (rest sight) :motion)))
            do
               (let ((image (raylib:image-from-image
                             sheet
                             (raylib:make-rectangle :x x :y 0.0
                                                    :width 256 :height 256))))
                 (setf (gethash kind +front-textures+)
                       (load-front-texture image 256))
                 (raylib:unload-image image)))
    (raylib:unload-image sheet)))

(defun load-sights ()
  "Load the images of the animals and giants and what they hide behind."
  (load-sheet +sight-textures+ +sight-images+ "sights_sheet.png" 64)
  (loop for texture being the hash-values of +sight-textures+
        do
           (raylib:set-texture-filter texture 1)) ; bilinear
  (load-front-textures))

;;; Water ripples: a shader (a small program for the graphics card) moves each
;;; pixel of its texture a bit by a sum of waves.

(defparameter +rippling-kinds+ '(:water :seamonster)
  "The kinds of tiles, that ripple.")
(defparameter +ripple-tiles+ 8
  "The ripples are repeated after that many tiles in each direction.")
(defparameter +ripples+
  '((0 5 16 3 3.1)
    (0 3 -11 5 4.3)
    (7 0 3 9 5.7)
    (3 1 -5 14 3.7))
  "List of waves, that are added. Each consists of
- how far it moves the picture to the right and down in pixels of the texture,
- how many waves there are in +RIPPLE-TILES+ tiles to the right and down, these
  have to be integers, otherwise there would be visible edges,
- the seconds for one wave to pass.
Without any wave, the water stands still. The window has to be opened again to see
changes.")

(defparameter +ripple-shader+ nil
  "The loaded shader or nil.")
(defparameter +ripple-time+ nil
  "Location of the variable of the shader for the time.")

(defun ripple-source (&optional (ripples +ripples+))
  "Return the source code of the shader for RIPPLES."
  (format nil "#version 330
in vec2 fragTexCoord;
in vec4 fragColor;
uniform sampler2D texture0;
uniform float time;
out vec4 finalColor;
void main()
{
    vec2 place = fragTexCoord; // in tiles
    vec2 shift = vec2(0.0);
~:{    shift += vec2(~,3F, ~,3F) * sin(6.2831853 * (dot(place, vec2(~,3F, ~,3F)) / ~,3F - time / ~,3F));
~}    finalColor = texture(texture0, place + shift / vec2(textureSize(texture0, 0))) * fragColor;
}
"
          (loop for (right down waves-right waves-down seconds) in ripples
                collect (list right down waves-right waves-down
                              +ripple-tiles+ seconds))))

(defun load-ripples ()
  "Load the shader and prepare the textures for it."
  (setf +ripple-shader+ (raylib:load-shader-from-memory (cffi:null-pointer) ; the default one
                                                         (ripple-source))
        +ripple-time+ (raylib:get-shader-location +ripple-shader+ "time"))
  (dolist (kind +rippling-kinds+)
    (let ((texture (gethash kind +tile-textures+)))
      ;; it is moved by parts of pixels and beyond its edges
      (raylib:set-texture-filter texture 1) ; bilinear
      (raylib:set-texture-wrap texture :texture-wrap-repeat))))

(defun unload-ripples ()
  "Unload the shader for the water."
  (raylib:unload-shader +ripple-shader+)
  (setf +ripple-shader+ nil))

(defun set-shader-time (shader location seconds)
  "Set the variable of SHADER at LOCATION to SECONDS."
  (cffi:with-foreign-object (value :float)
    (setf (cffi:mem-ref value :float) (float seconds 1.0))
    (raylib:set-shader-value shader location value :shader-uniform-float)))

;;; The fog of war: a texture with one pixel for each tile is stretched over the
;;; whole map. Red is the fog on unexplored tiles, green the thin mist on explored
;;; ones, that nobody sees at the moment. The shader makes clouds of their edges.

(defparameter +fog-wobble+ 0.8
  "How irregular the edge of the fog is, in tiles.")
(defparameter +fog-drift+ 0.12
  "How many tiles the clouds move per second.")
(defparameter +mist-color+ '(60 65 75)
  "The color of the mist as red, green and blue from 0 to 255.")
(defparameter +mist-density+ 0.4
  "How much the mist hides: 0 is nothing, 1 is everything.")
(defparameter +fog-shader+ nil
  "The loaded shader or nil.")
(defparameter +fog-time+ nil
  "Location of the variable of the shader for the time.")

(defun fog-source ()
  "Return the source code of the shader."
  (format nil "#version 330
in vec2 fragTexCoord;
in vec4 fragColor;
uniform sampler2D texture0;
uniform float time;
out vec4 finalColor;
float dots(vec2 p)
{
    return fract(sin(dot(mod(p, 289.0), vec2(12.9898, 78.233))) * 43758.5453);
}
float noise(vec2 p)
{
    vec2 i = floor(p);
    vec2 f = fract(p);
    f = f * f * (3.0 - 2.0 * f);
    return mix(mix(dots(i), dots(i + vec2(1.0, 0.0)), f.x),
               mix(dots(i + vec2(0.0, 1.0)), dots(i + vec2(1.0, 1.0)), f.x), f.y);
}
float clouds(vec2 p)
{
    return 0.5 * noise(p) + 0.3 * noise(2.1 * p + 7.0) + 0.2 * noise(4.3 * p + 19.0);
}
void main()
{
    vec2 size = vec2(textureSize(texture0, 0));
    vec2 place = fragTexCoord * size; // in tiles
    // most places are far away from any edge, so there is nothing to compute
    vec2 r = vec2(~,3F) / size;
    vec2 sum = texture(texture0, fragTexCoord + r).rg + texture(texture0, fragTexCoord - r).rg
             + texture(texture0, fragTexCoord + vec2(r.x, -r.y)).rg
             + texture(texture0, fragTexCoord + vec2(-r.x, r.y)).rg;
    vec4 mist = vec4(~,3F, ~,3F, ~,3F, ~,3F);
    if (sum.r > 3.999) { finalColor = vec4(0.0, 0.0, 0.0, 1.0); return; }
    if (sum.r < 0.001 && sum.g < 0.001) discard;
    if (sum.r < 0.001 && sum.g > 3.999) { finalColor = mist; return; }
    vec2 drift = vec2(~,3F, ~,3F) * time;
    vec2 shift = vec2(clouds(1.6 * place + drift), clouds(1.6 * place - drift + 40.0));
    vec2 both = texture(texture0, (place + ~,3F * 2.0 * (shift - 0.5)) / size).rg;
    float hidden = both.r;
    // the edges are a bit lighter, as smoke
    float light = 0.45 * clouds(2.5 * place - drift) * (1.0 - smoothstep(0.45, 0.95, hidden));
    float fog = smoothstep(0.2, 0.7, hidden);
    float thin = mist.a * smoothstep(0.2, 0.8, both.g);
    finalColor = vec4(mix(mist.rgb, vec3(light), fog), fog + thin * (1.0 - fog)) * fragColor;
}
"
          (max 0.5 (/ +fog-wobble+ 2))
          (/ (first +mist-color+) 255) (/ (second +mist-color+) 255)
          (/ (third +mist-color+) 255) +mist-density+
          (* 1.6 +fog-drift+) (* 0.8 +fog-drift+) (/ +fog-wobble+ 2)))

(defun load-fog ()
  "Load the shader for the fog."
  (setf +fog-shader+ (raylib:load-shader-from-memory (cffi:null-pointer)
                                                     (fog-source))
        +fog-time+ (raylib:get-shader-location +fog-shader+ "time")))

(defun unload-fog ()
  "Unload the shader for the fog."
  (raylib:unload-shader +fog-shader+)
  (setf +fog-shader+ nil))

;;; While the game is paused, a shader takes away all colors

(defparameter +gray-shader+ nil
  "The loaded shader or nil.")
(defparameter +pause-paleness+ 0.35
  "How pale the picture of a paused game is, from 0 (full of contrast) to 1.")

(defun gray-source ()
  "Return the source code of the shader."
  (format nil "#version 330
in vec2 fragTexCoord;
uniform sampler2D texture0;
out vec4 finalColor;
void main()
{
    float light = dot(texture(texture0, fragTexCoord).rgb, vec3(0.3, 0.59, 0.11));
    finalColor = vec4(vec3(mix(light, 0.6, ~,3F)), 1.0);
}
" +pause-paleness+))

(defun load-gray ()
  "Load the shader for a paused game."
  (setf +gray-shader+ (raylib:load-shader-from-memory (cffi:null-pointer)
                                                      (gray-source))))

(defun unload-gray ()
  "Unload the shader for a paused game."
  (raylib:unload-shader +gray-shader+)
  (setf +gray-shader+ nil))

(defun make-pixel-texture (width height)
  "Return an empty texture, see PAINT-PIXELS."
  (let* ((image (raylib:gen-image-color width height :white))
         (texture (raylib:load-texture-from-image image)))
    (raylib:unload-image image)
    texture))

(defun pixel (red green blue)
  "Return the color as number, as it is needed for a texture."
  (logior red (ash green 8) (ash blue 16) (ash 255 24)))

(defun paint-pixels (texture width height color)
  "Paint TEXTURE. COLOR is a function of x and y, returning a PIXEL."
  (declare (type fixnum width height) (type function color))
  (cffi:with-foreign-object (pixels :uint32 (* width height))
    (dotimes (y height)
      (dotimes (x width)
        (setf (cffi:mem-aref pixels :uint32 (+ x (the fixnum (* y width))))
              (the (unsigned-byte 32) (funcall color x y)))))
    (raylib:update-texture texture pixels)))

(defun paint-fog (texture fog mist)
  "Paint TEXTURE with FOG and MIST, arrays of the thickness from 0 to 255.
This happens in each frame, while the fog is clearing, so it has to be fast."
  (declare (type (simple-array (unsigned-byte 8) (* *)) fog mist)
           (optimize speed))
  (let* ((width (array-dimension fog 0))
         (height (array-dimension fog 1))
         (pixels (make-array (array-total-size fog)
                             :element-type '(unsigned-byte 32))))
    (dotimes (x width)
      (dotimes (y height)
        (setf (aref pixels (+ x (the fixnum (* y width))))
              (logior #xFF000000 (ash (aref mist x y) 8) (aref fog x y)))))
    (cffi:with-pointer-to-vector-data (pointer pixels)
      (raylib:update-texture texture pointer))))

(defun load-sheets ()
  "Load all textures. The window has to be open."
  (load-sheet +tile-textures+ +tiles+ "tileset.png" 256)
  (load-sheet +actor-textures+ +actors+ "actors_sheet.png" 160 +player-colors+)
  (load-sheet +overlay-textures+ +overlays+ "overlays_sheet.png" 256
              +player-colors+)
  (load-ripples)
  (load-sights)
  (load-fog)
  (load-gray)
  (setf +compass+ (load-white-texture "compass-small.png")))

(defun unload-sheet (textures)
  "Unload all textures of the hash-table TEXTURES and remove them from it."
  (loop for texture being the hash-values of textures
        do
           (raylib:unload-texture texture))
  (clrhash textures))

(defun unload-sheets ()
  "Unload everything, that LOAD-SHEETS has loaded."
  (unload-ripples)
  (unload-fog)
  (unload-gray)
  (unload-sheet +tile-textures+)
  (unload-sheet +actor-textures+)
  (unload-sheet +overlay-textures+)
  (unload-sheet +sight-textures+)
  (unload-sheet +front-textures+)
  (unload-sheet +symbol-textures+)
  (raylib:unload-texture +compass+)
  (setf +compass+ nil))

(defun find-texture (key textures)
  "Return the texture of KEY, or the one of the :unknown tile, if there is none."
  (or (gethash key textures)
      (gethash :unknown +tile-textures+)))

(defun actor-texture (kind &optional owner)
  "Return the texture for the actor KIND in the color of the player OWNER."
  (find-texture (list kind (and owner (color owner))) +actor-textures+))

(defun overlay-texture (kind &optional owner)
  "Return the texture for the building KIND in the color of the player OWNER."
  (find-texture (list kind (and owner (color owner))) +overlay-textures+))

(defgeneric texture-of (object)
  (:documentation "Return the texture to draw OBJECT with.")
  (:method ((tile tile))
    (find-texture (kind tile) +tile-textures+))
  (:method ((actor actor))
    (actor-texture (kind actor) (owner actor)))
  (:method ((building building))
    (overlay-texture (kind building) (owner building))))
