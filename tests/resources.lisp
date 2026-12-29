(in-package :the-world-tests)

(define-test resources)

(define-test paying
  :parent resources
  (let ((player (anna (draw-world "."))))
    (set-stock player :wood 50 :stone 20)
    (true (affordable-p player '(:wood 50 :stone 20)))
    (true (affordable-p player '()))
    (false (affordable-p player '(:wood 51)))
    (false (affordable-p player '(:gold 1)) "It has none of it")
    (pay player '(:wood 30))
    (is = 20 (resource player :wood))
    (is = 20 (resource player :stone))))

(define-test start-stock
  :parent resources
  (let ((world (draw-world ".")))
    (is = 200 (resource (anna world) :wood))
    (is = 0 (resource (anna world) :gold))
    (pay (anna world) '(:wood 200))
    (is = 200 (resource (bert world) :wood) "The stocks are not shared")))

(define-test variation
  :parent resources
  (let* ((chance (make-chance 1))
         (amounts (loop repeat 1000
                        collect (getf (vary-resources '(:stone 1000) nil chance) :stone)))
         (gold (loop repeat 1000
                     count (getf (vary-resources '(:gold 100) '(:gold 0.3) chance)
                                 :gold))))
    (true (every (lambda (amount) (<= 500 amount 1500)) amounts))
    (true (< 950 (/ (reduce #'+ amounts) 1000) 1050))
    (true (< 250 gold 350) "Not every tile has gold")))
