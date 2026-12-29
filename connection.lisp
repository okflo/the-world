(in-package :the-world)

;;; Connections to other computers: plain data is sent as text via TCP, each message with
;;; its length before it. Two threads for each connection send and receive, so the window
;;; never has to wait. What is sent and why, is defined in network.lisp.
;;;
;;; Nobody knows, who is at the other end. So messages are only read, if they contain nothing
;;; but lists, numbers, strings, and symbols, that exist already.

(defparameter +connect-seconds+ 8
  "How long it is tried to reach another computer.")

(defparameter +message-limit+ 20000
  "How many bytes a message of a guest may have.")

(defparameter +host-message-limit+ 30000000
  "How many bytes a message of the host may have: it sends the whole world.")

(defparameter +waiting-limit+ 2000
  "If more messages of somebody wait to be read, the connection is closed.")

;;; Text -> plain data

(defun number-text-p (text)
  "Return true, if TEXT is a number like 12, -1.5, 2.0e-7 or 0.5d0."
  (let ((position 0)
        (length (length text)))
    (labels ((next () (when (< position length) (char text position)))
             (skip (letters)
               (when (and (next) (find (next) letters))
                 (incf position)))
             (digits ()
               (loop while (and (next) (digit-char-p (next)))
                     do
                        (incf position)
                     count t)))
      (skip "+-")
      (and (plusp (digits))
           (or (null (skip ".")) (plusp (digits)))
           (or (null (skip "edsfEDSF"))
               (progn (skip "+-")
                      ;; more would only take long
                      (<= 1 (digits) 3)))
           (= position length)
           (<= length 40)))))

(defun known-word-p (text)
  "Return true, if TEXT is a number, nil, t, or a keyword, that exists already."
  (if (char= (char text 0) #\:)
      (nth-value 1 (find-symbol (string-upcase (subseq text 1)) :keyword))
      (or (string-equal text "nil")
          (string-equal text "t")
          (number-text-p text))))

(defun plain-text-p (text)
  "Return true, if TEXT contains nothing but plain data, so that it is safe to read it."
  (let ((depth 0)
        (start nil)
        (string-p nil)
        (position 0)
        (length (length text)))
    (flet ((end-word ()
             (when start
               (unless (known-word-p (subseq text start position))
                 (return-from plain-text-p nil))
               (setf start nil))))
      (loop while (< position length)
            for letter = (char text position)
            do
               (cond
                 (string-p
                  (case letter
                    (#\\ (incf position))
                    (#\" (setf string-p nil))))
                 ((or (alphanumericp letter) (find letter ":+-.*/"))
                  (unless start (setf start position)))
                 (t
                  (end-word)
                  (case letter
                    (#\( (when (> (incf depth) 60) (return-from plain-text-p nil)))
                    (#\) (when (minusp (decf depth)) (return-from plain-text-p nil)))
                    (#\" (setf string-p t))
                    ((#\Space #\Newline))
                    ;; anything else would be special for the reader
                    (t (return-from plain-text-p nil)))))
               (incf position))
      (setf position (min position length))
      (end-word)
      (and (zerop depth) (not string-p)))))

(defun finite-p (data)
  "Return true, if there is no infinite number in DATA."
  (cond
    ((consp data) (every #'finite-p data))
    ((floatp data) (<= most-negative-double-float data most-positive-double-float))
    (t t)))

(defun text-to-data (text)
  "Return the plain data in TEXT, or signal an error."
  (unless (plain-text-p text)
    (error "This is no plain data."))
  (let ((data (with-save-syntax
                (values (read-from-string text)))))
    (unless (finite-p data)
      (error "A number is too large."))
    data))

(defun data-to-text (data)
  "Return the text for DATA, see TEXT-TO-DATA."
  (with-save-syntax
    (prin1-to-string data)))

;;; Connections

(defclass connection ()
  ((socket :initform nil :initarg :socket :accessor socket)
   (address :initform nil :initarg :address :accessor address
            :documentation "The address of the other computer as text.")
   (limit :initarg :limit :accessor limit
          :documentation "How many bytes a message may have, that is received.")
   (lock :initform (bt2:make-lock :name "connection") :reader lock)
   (news :initform (bt2:make-condition-variable) :reader news
         :documentation "Wakes up the thread, that sends.")
   (inbox :initform nil :accessor inbox :documentation "Received messages, the last first.")
   (outbox :initform nil :accessor outbox :documentation "Texts to send, the last first.")
   (state :initform :connecting :accessor state
          :documentation ":connecting, :open, :closing after everything is sent, :closed.")
   (failure :initform nil :accessor failure
            :documentation "Text for the log: the first error of its threads, or nil.")
   (heard-at :initform (get-internal-real-time) :accessor heard-at
             :documentation "When something was received last."))
  (:documentation "A connection to another computer. What is received and sent waits in it."))

(defmacro with-connection ((connection) &body body)
  "Evaluate BODY, while no other thread changes CONNECTION."
  `(bt2:with-lock-held ((lock ,connection)) ,@body))

(defun open-p (connection)
  "Return true, if CONNECTION can still be used, or may be soon."
  (member (state connection) '(:connecting :open)))

(defun close-connection (connection &optional (state :closed))
  "End CONNECTION. If STATE is :CLOSING, everything is sent before. The socket itself is only
closed by its own thread, see FORGET-SOCKET."
  (with-connection (connection)
    (unless (eq (state connection) :closed)
      (setf (state connection) state)
      (when (and (eq state :closed) (socket connection))
        ;; this wakes up the thread, that is waiting for messages
        (ignore-errors (usocket:socket-shutdown (socket connection) :io))))
    (bt2:condition-notify (news connection))))

(defun forget-socket (connection)
  "Close the socket of CONNECTION, when nobody uses it any more. The system may give its
number to the next one at once, so it must never be used again."
  (with-connection (connection)
    (let ((socket (socket connection)))
      (setf (socket connection) nil)
      (ignore-errors (usocket:socket-close socket)))))

(defun send-text (connection text)
  "Send TEXT as soon as possible, see DATA-TO-TEXT."
  (with-connection (connection)
    (when (open-p connection)
      (push text (outbox connection))
      (bt2:condition-notify (news connection)))))

(defun send-message (connection message)
  "Send MESSAGE, plain data, as soon as possible."
  (send-text connection (data-to-text message)))

(defun take-messages (connection)
  "Return the messages received since the last time."
  (with-connection (connection)
    (prog1 (nreverse (inbox connection))
      (setf (inbox connection) nil))))

(defun silent-seconds (connection)
  "Return, for how many seconds nothing was received."
  (/ (- (get-internal-real-time) (heard-at connection))
     internal-time-units-per-second))

(defun write-messages (connection)
  "Send everything in the outbox of CONNECTION, until it is closed. A thread does it."
  (loop with stream = (usocket:socket-stream (socket connection))
        for texts = (with-connection (connection)
                      (loop until (or (outbox connection)
                                      (not (eq (state connection) :open)))
                            do
                               (bt2:condition-wait (news connection) (lock connection)
                                                   :timeout 1)
                               ;; so that the other one knows, that there is a connection
                               (unless (outbox connection)
                                 (push "(:alive)" (outbox connection))))
                      (prog1 (reverse (outbox connection))
                        (setf (outbox connection) nil)))
        while (and texts (not (eq (state connection) :closed)))
        do
           (dolist (text texts)
             (let* ((bytes (babel:string-to-octets text :encoding :utf-8))
                    (length (length bytes)))
               (loop for position from 24 downto 0 by 8
                     do
                        (write-byte (ldb (byte 8 position) length) stream))
               (write-sequence bytes stream)))
           (force-output stream))
  ;; the last words shall arrive, so the other one should hang up first
  (when (eq (state connection) :closing)
    (with-connection (connection)
      (when (eq (state connection) :closing)
        (ignore-errors (usocket:socket-shutdown (socket connection) :output))))
    (loop repeat 20
          until (eq (state connection) :closed)
          do
             (sleep 0.1))))

(defun read-messages (connection)
  "Put everything received into the inbox of CONNECTION, until it is closed. A thread does
it. Nonsense closes it as well."
  (loop with stream = (usocket:socket-stream (socket connection))
        for length = (loop with number = 0
                           repeat 4
                           do
                              (setf number (+ (* 256 number) (read-byte stream)))
                           finally
                              (return number))
        for bytes = (if (<= length (limit connection))
                        (make-array length :element-type '(unsigned-byte 8))
                        (error "The message is too long."))
        do
           (unless (= (read-sequence bytes stream) length)
             (error "The message isn't complete."))
           (let ((data (text-to-data (babel:octets-to-string bytes :encoding :utf-8))))
             (unless (and (consp data) (keywordp (first data)))
               (error "This is no message."))
             (with-connection (connection)
               (unless (eq (first data) :alive)
                 (push data (inbox connection)))
               (setf (heard-at connection) (get-internal-real-time))
               (when (> (length (inbox connection)) +waiting-limit+)
                 (error "These are too many messages."))))))

(defmacro in-thread ((name) &body body)
  "Evaluate BODY in a new thread with NAME. Errors end it silently."
  `(bt2:make-thread (lambda ()
                      (handler-case (progn ,@body)
                        (error () nil)))
                    :name ,name))

(defmacro noting-failure ((connection) &body body)
  "Evaluate BODY and remember an error in it as the failure of CONNECTION."
  `(handler-bind ((error (lambda (condition)
                           (unless (or (failure ,connection) (not (open-p ,connection)))
                             (setf (failure ,connection)
                                   (format nil "~A: ~A" (type-of condition) condition))))))
     ,@body))

(defun start-connection (connection)
  "Let two threads send and receive the messages of CONNECTION, its socket is open."
  (ignore-errors
   (setf (usocket:socket-option (socket connection) :tcp-nodelay) t))
  (with-connection (connection)
    (when (eq (state connection) :connecting)
      (setf (state connection) :open)))
  (let ((sending (in-thread ("sending")
                   (unwind-protect (noting-failure (connection) (write-messages connection))
                     (close-connection connection)))))
    (in-thread ("receiving")
      (unwind-protect (noting-failure (connection) (read-messages connection))
        (close-connection connection)
        (bt2:join-thread sending)
        (forget-socket connection))))
  connection)

(defun connect (host port)
  "Return a new connection to PORT of HOST, a name or an address. It returns at once, the
state tells, if it has worked."
  (let ((connection (make-instance 'connection
                                   :address (format nil "~A:~D" host port)
                                   :limit +host-message-limit+)))
    (in-thread ("connecting")
      (let ((socket (handler-case
                        (usocket:socket-connect host port
                                                :element-type '(unsigned-byte 8))
                      (error ()
                        (close-connection connection)
                        nil))))
        (when socket
          (setf (socket connection) socket)
          (if (open-p connection)
              (start-connection connection)
              ;; nobody waits for it any more
              (usocket:socket-close socket)))))
    ;; not with the timeout of usocket: on Windows it does nothing, and on Linux nobody would
    ;; notice, that the other computer has refused at once
    (in-thread ("patience")
      (sleep +connect-seconds+)
      (when (eq (state connection) :connecting)
        (close-connection connection)))
    connection))
