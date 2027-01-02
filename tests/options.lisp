(in-package :the-world-tests)

(define-test options)

(define-test remembering-options
  :parent options
  (uiop:with-temporary-file (:pathname file)
    (let ((+volume+ 0.25) (+full-screen-p+ t))
      (true (save-options file))
      (setf +volume+ 1
            +full-screen-p+ nil)
      (read-options file)
      (is = 1/4 +volume+)
      (true +full-screen-p+))
    ;; whatever somebody has written there
    (dolist (text '("" "(" "17" "(:volume)" "(:volume 1000)" "(:volume :loud)" "#.(error \"no\")"
                    "(:volume . 3)"))
      (with-open-file (out file :direction :output :if-exists :supersede)
        (write-string text out))
      (let ((+volume+ 0.25) (+full-screen-p+ nil))
        (read-options file)
        (is = 0.25 +volume+ "After ~S" text)
        (false +full-screen-p+))))
  (let ((+volume+ 0.25))
    (read-options "/nowhere/at/all.txt")
    (is = 0.25 +volume+)))

(define-test options-fit
  :parent options
  (loop for (width height) in '((1024 1024) (1920 1080) (800 600))
        do
           (multiple-value-bind (left top box-width box-height) (options-area width height)
             (loop for ((name x y w h) . others) on (options-buttons width height)
                   do
                      (true (and (<= left x) (<= (+ x w) (+ left box-width))
                                 (<= top y) (<= (+ y h) (+ top box-height)))
                            "~S is inside" name)
                      (true (loop for (nil nil y2 nil h2) in others
                                  never (and (< y (+ y2 h2)) (< y2 (+ y h)))))))))

(define-test slider
  :parent options
  (is = 0 (slider-value 50 100 200))
  (is = 1/2 (slider-value 200 100 200))
  (is = 1 (slider-value 999 100 200))
  (is = 33/100 (slider-value 166 100 200) "Only whole percents"))
