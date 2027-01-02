(in-package :the-world)

;;; The window to talk to the allies in a network game, beside the box with the player. Tab opens and
;;; closes it. While it is open, all other keys are letters. How the texts get to the others is in
;;; network.lisp.

(defparameter +chat-width+ 420
  "The width of the window for the chat.")
(defparameter +chat-rows+ 8
  "How many lines it shows, the latest ones.")

(defun chat-area ()
  "Return x, y, width and height of the window for the chat as values. It is beside the menu, at the
lower border."
  (multiple-value-bind (x y width height) (menu-area)
    (let ((box-height (+ (* (+ 1 +chat-rows+) (menu-line-height)) 36 (* 3 +menu-padding+))))
      (values (+ x width 10) (- (+ y height) box-height) +chat-width+ box-height))))

(defun mouse-over-chat-p (view)
  "Return true, if the chat is open and the mouse-pointer is over it."
  (and (chat-text view)
       (multiple-value-call #'mouse-over-area-p (chat-area))))

(defun wrapped-text (text width &optional (measure (lambda (text)
                                                     (raylib:measure-text text +menu-font-size+))))
  "Return TEXT as list of lines, none of them is wider than WIDTH. MEASURE returns the width of a text.
Lines are broken at spaces, if possible."
  (loop with lines = nil
        while (> (funcall measure text) width)
        do
           (let* ((fitting (or (loop for end from (1- (length text)) above 1
                                     when (<= (funcall measure (subseq text 0 end)) width)
                                       return end)
                               1))
                  (space (position #\Space text :end (min (length text) (1+ fitting)) :from-end t))
                  (end (if (and space (plusp space)) space fitting)))
             (push (string-right-trim " " (subseq text 0 end)) lines)
             (setf text (string-left-trim " " (subseq text end))))
        finally
           (return (nreverse (if (and lines (string= text ""))
                                 lines
                                 (cons text lines))))))

(defun chat-header (view)
  "Return, who can read, what the player writes in VIEW."
  (let ((allies (when (party view) (human-allies (party view)))))
    (if allies
        (format nil "To ~{~A~^, ~}" (mapcar #'name allies))
        "You have no allies to talk to")))

(defun speaker (view id)
  "Return the player with ID, who has said something in the chat of VIEW, or nil."
  (find id (players (world view)) :key #'id))

(defun chat-line (view id text)
  "Return the line for TEXT, that the player with ID has said."
  (format nil "~A: ~A" (if (speaker view id) (name (speaker view id)) "?") text))

(defun handle-chat-key (view key)
  "Use KEY for the chat, if it is open, or if it opens it. Return the key, that is still to be handled
by others, or nil."
  (cond
    ((eq key :key-tab)
     (setf (chat-text view) (if (chat-text view) nil ""))
     nil)
    ((null (chat-text view)) key)
    (t
     (case key
       (:key-escape
        (setf (chat-text view) nil))
       ((:key-enter :key-kp-enter)
        (when (and (party view) (human-allies (party view)))
          (say (party view) (chat-text view)))
        (setf (chat-text view) ""))
       (t
        (setf (chat-text view) (typed-name (chat-text view) key +chat-length+))))
     nil)))

(defun show-chat (view)
  "Tell the player about new lines in the chat: with a message, if it isn't open, and with a sound, if
they are from somebody else."
  (when (party view)
    (let ((new (remove-if (lambda (line) (<= (first line) (shown-chat view)))
                          (chat (party view)))))
      (when new
        (setf (shown-chat view) (first (first new)))
        (loop for (nil id text) in (reverse new)
              unless (eql id (id (player view)))
                do
                   (if (chat-text view)
                       (play-sound :message)
                       (show-message view (chat-line view id text) :color :black)))))))

(defun draw-chat (view)
  "Draw the window for the chat, if it is open."
  (when (chat-text view)
    (multiple-value-bind (x y width height) (chat-area)
      (let* ((inner-x (+ x +menu-padding+))
             (inner-width (- width (* 2 +menu-padding+)))
             (rows (loop for (nil id text) in (reverse (when (party view) (chat (party view))))
                         for speaker = (speaker view id)
                         append (loop for line in (wrapped-text (chat-line view id text) inner-width)
                                      collect (list line (if speaker
                                                             (player-color speaker)
                                                             :darkgray))))))
        (draw-box x y width height)
        (raylib:draw-text (chat-header view) inner-x (+ y +menu-padding+) +menu-font-size+ :darkgray)
        (loop for (line color) in (last rows +chat-rows+)
              for line-y from (+ y +menu-padding+ (menu-line-height) 4) by (menu-line-height)
              do
                 (raylib:draw-text line inner-x line-y +menu-font-size+ color))
        ;; only the end of a long text is shown, there the player is writing
        (draw-name-field (loop for start from 0 to (length (chat-text view))
                               for end = (subseq (chat-text view) start)
                               when (<= (raylib:measure-text end +menu-font-size+)
                                        (- inner-width 16))
                                 return end)
                         t inner-x (- (+ y height) +menu-padding+ 36) inner-width 36)))))
