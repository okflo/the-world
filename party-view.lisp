(in-package :the-world)

;;; What the player sees of the others during a network game: who has paused it, for whom
;;; everybody waits, what has happened, and why the game is over. The network itself is in
;;; network.lisp, and how a game begins in lobby.lisp.

(defun make-party-view (party)
  "Return the view for the game of PARTY, that has just begun."
  (let ((view (make-game-view (world (session party)) (player party)
                              ;; if it is a saved one, it looks like before
                              (when (typep party 'host)
                                (third (saved-game party))))))
    (setf (party view) party)
    view))

(defun renew-view (view)
  "Return a view like VIEW for the world, that its party has now. The same is selected, as far as
it still exists."
  (let* ((party (party view))
         (world (world (session party)))
         (building (selected-building view))
         (new (make-party-view party)))
    (flet ((same-actors (actors)
             (remove nil (mapcar (lambda (actor) (gethash (id actor) (actors world)))
                                 actors))))
      (restore-view new
                    (append
                     (list :selected-actors (same-actors (selected-actors view))
                           :selected-building
                           (when building
                             (find (coords building) (buildings world)
                                   :key #'coords :test #'equal))
                           :groups (loop for (number . actors) in (groups view)
                                         for same = (same-actors actors)
                                         when same
                                           collect (cons number same)))
                     (view-state view))))
    (setf (messages new) (messages view)
          (shown-news new) (shown-news view)
          (sighted new) (sighted view)
          (chat-text new) (chat-text view)
          (shown-chat new) (shown-chat view)
          (turning new) (turning view)
          (compass-click new) (compass-click view)
          (legend-first new) (legend-first view)
          (legend-grip new) (legend-grip view)
          (game-menu-open-p new) (game-menu-open-p view)
          (dialog new) (dialog view)
          (leaving-p new) (leaving-p view))
    new))

(defun current-view (view)
  "Return VIEW, or a new one, if the host has sent the whole world again."
  (cond
    ((or (null (party view))
         (eq (world view) (world (session (party view)))))
     view)
    (t
     (forget-textures view)
     (let ((new (renew-view view)))
       (setf +last-world+ (world new))
       new))))

;;; The pause. Everybody may start and end it.

(defun pausing-player (view)
  "Return the player, who has paused the network game of VIEW, or nil."
  (when (party view)
    (let ((id (paused-by (session (party view)))))
      (when id
        (find id (players (world view)) :key #'id)))))

(defun pause-text (view)
  "Return, who has paused the game of VIEW, or nil."
  (let ((player (pausing-player view)))
    (cond
      ((null player) nil)
      ((eq player (player view)) "You have paused the game")
      (t (format nil "~A has paused the game" (name player))))))

(defun status-area (text &optional (buttons 1))
  "Return x, y, width and height of the box with TEXT and BUTTONS big buttons in the middle of the
window as values."
  (centered-area (+ (max (* 260 buttons) (raylib:measure-text text 30)) 40) 170 -35))

(defun mouse-over-pause-p (view)
  "Return true, if the game is paused and the mouse-pointer is over the box, that tells it."
  (let ((text (pause-text view)))
    (and text
         (multiple-value-call #'mouse-over-area-p (status-area text)))))

(defun click-pause (view)
  "Let the game go on, if the button for it was clicked."
  (when (multiple-value-call #'mouse-over-area-p (resume-area))
    (submit-pause (session (party view)) (player view) nil)))

;;; Drawing

(defun draw-notices (view)
  "Draw at the lower border or above the chat, what has happened recently."
  (loop for (text) in (reverse (current-notices (party view)))
        for y downfrom (- (if (chat-text view)
                              (nth-value 1 (chat-area))
                              (- (raylib:get-screen-height) 24))
                          36)
          by 36
        for width = (+ (raylib:measure-text text +menu-font-size+) 20)
        do
           (draw-box (floor (- (raylib:get-screen-width) width) 2) y width 32)
           (draw-centered-text text (+ y 6) +menu-font-size+ :black)))

(defun draw-party (view)
  "Draw, who has paused the game or for whom everybody waits, and the notices."
  (let* ((party (party view))
         (pause-text (pause-text view))
         (text (or pause-text
                   (when (waiting-for party)
                     (format nil "Waiting for ~A ..." (waiting-for party))))))
    (draw-notices view)
    (when text
      (multiple-value-call #'draw-box (status-area text))
      (draw-centered-text text (- (nth-value 1 (resume-area)) (if pause-text 60 20))
                          30 :black))
    (when pause-text
      (draw-big-button "Resume" (first (button-areas 1))))))

;;; The end

(defun show-problem (view)
  "Tell the player, why the network game is over, and go back to the start screen."
  (setf (press view) nil
        (area-start view) nil)
  (with-frozen-game (background view)
    (offer-saving view background "Back" (problem (party view))))
  (setf (leaving-p view) t))

(defun offer-saving (view background button text &optional other-button)
  "Show TEXT, a button to save the game of VIEW, BUTTON and maybe OTHER-BUTTON, until one of the
last two is clicked. Escape is like OTHER-BUTTON. Return its text, or nil, if the
window was closed."
  (loop for clicked = (wait-for-click background
                                      (remove nil (list "Save" button other-button))
                                      :text text :escape other-button)
        while (equal clicked "Save")
        do
           (browse-to-save view background)
        finally
           (return clicked)))

(defun leave-as-host (view background)
  "Ask the host, if the game of VIEW should really end for everybody."
  (when (equal "Yes" (offer-saving view background "Yes"
                                   "Surrender? The game ends for everybody" "No"))
    (setf (leaving-p view) t)))

(defun others-there-p (view)
  "Return true, if the game of VIEW would end for others as well, if the player leaves."
  (and (typep (party view) 'host)
       (greeted-guests (party view))
       t))

(defun say-goodbye (party)
  "Leave PARTY. If the program ends now, wait a moment, so that the others get to know it."
  (leave-party party)
  (when (raylib:window-should-close)
    (sleep 0.3)))
