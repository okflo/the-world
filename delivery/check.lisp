;;; Compiles the whole game again and shows all warnings, also the ones, that ASDF only shows
;;; once. Fails, if there is any. Used by "make check".

(let ((number 0)
      (output *standard-output*))
  (handler-bind ((warning
                   (lambda (condition)
                     (unless (typep condition
                                    '(or asdf:compile-warned-warning
                                      ;; macros are loaded again after compiling
                                      sb-kernel:redefinition-warning))
                       (incf number)
                       (format output "~&~A in ~A:~%  ~A~%" (type-of condition)
                               (or *compile-file-truename* "the whole game")
                               condition)))))
    (let ((*standard-output* (make-broadcast-stream))
          (*error-output* (make-broadcast-stream)))
      (asdf:load-system :the-world/tests
                        :force '(:the-world :the-world/tests
                                 :file-browser :file-browser/tests))))
  (format t "~&~D warning~:P~%" number)
  (uiop:quit (if (zerop number) 0 1)))
