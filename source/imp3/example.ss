(define (f x) (add1 x))
(f (call/cc (lambda (k) (+ 10 (k 2)))))
