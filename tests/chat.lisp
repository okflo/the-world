(in-package :the-world-tests)

(define-test chat)

(define-test lines-of-the-chat
  :parent chat
  (flet ((wrap (text width) (the-world::wrapped-text text width #'length)))
    (is equal '("") (wrap "" 5))
    (is equal '("hello") (wrap "hello" 5))
    (is equal '("hello" "you") (wrap "hello you" 5))
    (is equal '("hell" "ooo") (wrap "hellooo" 4))
    (is equal '("a b" "c d") (wrap "a b c d" 3))
    (is equal '("x" "y") (wrap "xy" 1)))
  (is equal nil (the-world::clean-chat "   "))
  (is equal nil (the-world::clean-chat 17))
  (is string= "Hi Jörg" (the-world::clean-chat (format nil " Hi~C Jörg " (code-char 7))))
  (is = the-world::+chat-length+
      (length (the-world::clean-chat (make-string 999 :initial-element #\a)))))

(define-test keys-of-the-chat
  :parent chat
  (let ((view (make-view (draw-world "..."))))
    ;; raylib isn't asked for letters without a window
    (sb-int:encapsulate 'the-world::typed-name 'test
                        (lambda (function name key &optional limit)
                          (declare (ignore function limit))
                          (format nil "~A~A" name key)))
    (unwind-protect
         (flet ((press (key) (the-world::handle-chat-key view key)))
           (is eq :key-m (press :key-m) "Closed, all keys are for the game")
           (is eq nil (press :key-tab))
           (is string= "" (the-world::chat-text view))
           (is eq nil (press :key-m) "Now it is a letter")
           (is string= "KEY-M" (the-world::chat-text view))
           (is eq nil (press :key-enter) "Alone, it reaches nobody")
           (is string= "" (the-world::chat-text view))
           (is eq nil (press :key-escape) "This doesn't pause the game")
           (is eq nil (the-world::chat-text view))
           (is eq :key-escape (press :key-escape)))
      (sb-int:unencapsulate 'the-world::typed-name 'test))
    (is string= "You have no allies to talk to" (the-world::chat-header view))))

(define-test only-allies-hear-it
  :parent chat
  (with-party (host address)
    (let ((eva (join-party address "Eva"))
          (ben (join-party address "Ben")))
      (until (host eva ben) (= 4 (length (participants eva)) (length (participants ben))))
      ;; Eva is allied with the host, Ben with the computer
      (let ((index (the-world::guest-index (participants host) 1)))
        (is string= "Eva" (name-of (nth index (participants host))))
        (the-world::change-participants host (switch-faction (participants host) index)))
      (start-party host)
      (until (host eva ben) (and (the-world::session eva) (the-world::session ben)))
      (flet ((heard (party) (mapcar #'third (the-world::chat party))))
        (the-world::say eva "  Hello ")
        (the-world::say ben "Is anybody there?")
        (until (host eva ben) (and (heard host) (heard eva) (heard ben)))
        (is equal '("Hello") (heard host))
        (is equal '("Hello") (heard eva) "She sees, what she has said")
        (is equal '("Is anybody there?") (heard ben) "Nobody else hears him")
        (the-world::say host "Attack!")
        (until (host eva ben) (= 2 (length (heard eva))))
        (loop repeat 20 do (advance-party host 0.02) (advance-party ben 0.02))
        (is = 1 (length (heard ben)))
        (is equal '("Eva") (mapcar #'the-world::name (the-world::human-allies host)))
        (is equal '() (the-world::human-allies ben))
        ;; nonsense is ignored
        (the-world::send-message (connection eva) '(:chat 17))
        (the-world::send-message (connection eva) '(:chat "And?"))
        (until (host eva ben) (= 3 (length (heard host)))))
      (let* ((view (make-instance 'view :world (session-world host)
                                        :player (the-world::player host))))
        (setf (the-world::party view) host)
        (is string= "To Eva" (the-world::chat-header view))
        (the-world::show-chat view)
        (is equal '("Eva: Hello" "Eva: And?") (message-texts view) "Without the own lines")
        (the-world::show-chat view)
        (is = 2 (length (message-texts view)) "Only once"))
      (loop for number from 1 to 99
            do
               (the-world::note-chat host 1 (princ-to-string number)))
      (is = the-world::+chat-size+ (length (the-world::chat host)))
      (is string= "99" (third (first (the-world::chat host))))
      (leave-party eva)
      (leave-party ben))))
