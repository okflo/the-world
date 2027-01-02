(in-package :the-world)

;;; Sounds. They are made by assets/make-sounds.py. Like the textures, they only exist, while the
;;; window is open. Without any loudspeaker, the game is silent, and nothing else is different.

(defparameter +sounds+
  '((:message :file "bling.wav" :volume 0.5 :gap 0.4)
    (:horn    :file "horn.wav"  :volume 0.9 :gap 20))
  "All sounds with their properties:
:FILE    the file in assets/.
:VOLUME  how loud it is compared to the others, from 0 to 1.
:GAP     how many seconds it isn't played again.")

(defparameter +volume+ 0.7
  "How loud all sounds are, from 0 to 1. The player changes it in the options.")

(defparameter +loaded-sounds+ (make-hash-table)
  "Name of a sound -> what raylib has loaded for it.")

(defparameter +played-sounds+ (make-hash-table)
  "Name of a sound -> the time in seconds, when it was played.")

(defun sound-property (name property)
  "Return PROPERTY of the sound NAME."
  (getf (rest (assoc name +sounds+)) property))

(defun load-sounds ()
  "Open the loudspeakers and load all sounds. The window has to be open."
  (clrhash +played-sounds+)
  (raylib:init-audio-device)
  (when (raylib:is-audio-device-ready)
    (loop for (name) in +sounds+
          for sound = (raylib:load-sound (assets-file (sound-property name :file)))
          do
             (raylib:set-sound-volume sound (float (sound-property name :volume) 1.0))
             (setf (gethash name +loaded-sounds+) sound))
    (change-volume +volume+)))

(defun unload-sounds ()
  "Forget all sounds and close the loudspeakers."
  (loop for sound being the hash-values of +loaded-sounds+
        do
           (raylib:unload-sound sound))
  (clrhash +loaded-sounds+)
  (when (raylib:is-audio-device-ready)
    (raylib:close-audio-device)))

(defun change-volume (volume)
  "Let all sounds have VOLUME, from 0 to 1."
  (setf +volume+ (clamp volume 0 1))
  (when (plusp (hash-table-count +loaded-sounds+))
    (raylib:set-master-volume (float +volume+ 1.0))))

(defun due-p (name time)
  "Return true, if the sound NAME may be played at TIME in seconds: the last time was long enough ago."
  (let ((played (gethash name +played-sounds+)))
    (or (null played)
        (>= (- time played) (sound-property name :gap)))))

(defun play-sound (name &optional (time (/ (get-internal-real-time)
                                           internal-time-units-per-second)))
  "Play the sound NAME, unless it was played just before. Return true, if it is due at TIME."
  (when (due-p name time)
    (setf (gethash name +played-sounds+) time)
    (let ((sound (gethash name +loaded-sounds+)))
      (when sound
        (raylib:play-sound sound)))
    t))
