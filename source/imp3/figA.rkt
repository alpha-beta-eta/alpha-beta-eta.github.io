#lang racket/base
;the programs of appendix A
(provide (all-defined-out))
(define fib
  '((define add (rec add (lambda (x y) (if (zero? y) x (add (add1 x) (sub1 y))))))
    (define fib
      (rec fib
        (lambda (x)
          (if (zero? x) 1
              (if (zero? (sub1 x)) 1
                  (add (fib (sub1 x)) (fib (sub1 (sub1 x)))))))))
    (fib 10)))
(define fibk
  '((define addk (rec addk (lambda (x y k) (if (zero? y) (k x) (addk (add1 x) (sub1 y) k)))))
    (define fibk
      (rec fibk
        (lambda (x k)
          (if (zero? x) (k 1)
              (if (zero? (sub1 x)) (k 1)
                  (fibk (sub1 x)
                        (lambda (a) (fibk (sub1 (sub1 x)) (lambda (b) (addk a b k))))))))))
    (fibk 10 (lambda (x) x))))
(define fibc
  '((define addc (rec addc (lambda (x y c) (if (zero? y) (c x) (addc (add1 x) (sub1 y) c)))))
    (define fibc
      (rec fibc
        (lambda (x c)
          (if (zero? x) (c 1)
              (if (zero? (sub1 x)) (c 1)
                  (addc (call/cc (lambda (c) (fibc (sub1 x) c)))
                        (call/cc (lambda (c) (fibc (sub1 (sub1 x)) c)))
                        c))))))
    (call/cc (lambda (c) (fibc 10 c)))))
;the figures of the thesis belong to this program, in which fib! calls the function fib above,
;so that only the outermost addition uses assignments
(define fib!
  `(,(car fib) ,(cadr fib)
    (define add!
      (lambda (x y)
        ((rec add!
           (lambda ()
             (if (zero? y) x
                 (begin (set! x (add1 x)) (set! y (sub1 y)) (add!))))))))
    (define fib!
      (rec fib!
        (lambda (x)
          (if (zero? x) 1
              (if (zero? (sub1 x)) 1
                  (add! (fib (sub1 x)) (fib (sub1 (sub1 x)))))))))
    (fib! 10)))
;as printed in the thesis: (rec fib ...) hides the function fib, so that every addition uses add!
(define fib!-printed
  `(,(caddr fib!)
    (define fib!
      (rec fib
        (lambda (x)
          (if (zero? x) 1
              (if (zero? (sub1 x)) 1
                  (add! (fib (sub1 x)) (fib (sub1 (sub1 x)))))))))
    (fib! 10)))
;program, and (allocation references) of the heap-based and the stack-based model in the thesis
(define figure*
  `((fib ,fib (22302 45806) (0 19145))
    (fibk ,fibk (22956 48199) (617 23261))
    (fibc ,fibc (25426 52521) (8023 53945))
    (fib! ,fib! (22592 46889) (177 19793))))
