#lang racket/base
;the whole compiler. A program is a list of forms:
;<form> ::= (define (<symbol> <symbol> ...) <s> ...) | (define <symbol> <s>) | <s>
(provide compile-expr compile-program run racket-run racket-load evaluate-program version-info
         (all-from-out "prims.rkt") alphatize optimize cps unparse unparse-cps generate
         (struct-out block) (struct-out counts))
(require racket/match racket/list
         "prims.rkt" "core.rkt" "expand.rkt" "optimize.rkt" "cps.rkt" "codegen.rkt" "machine.rkt"
         "reference.rkt")
(define (version-info) `(racket ,(version) ,(system-type 'vm)))
(define (form->expr f)
  (match f
    [`(define (,g . ,x*) . ,b) `(set! ,g (lambda ,x* . ,b))]
    [`(define ,x ,e) `(set! ,x ,e)]
    [_ f]))
;<s> -> <blocks> of a procedure of no arguments
(define (compile-expr s #:optimize? [optimize? #t])
  (define e (alphatize `(lambda () ,s)))
  (generate (cps (if optimize? (optimize e) e))))
(define (compile-program form* #:optimize? [optimize? #t])
  (map (lambda (f) (compile-expr (form->expr f) #:optimize? optimize?)) form*))
;a fresh set of globals for each run; the value is that of the last form
(define (add a b)
  (counts (+ (counts-steps a) (counts-steps b)) (+ (counts-moves a) (counts-moves b))
          (+ (counts-allocs a) (counts-allocs b)) (+ (counts-words a) (counts-words b))
          (+ (counts-gotos a) (counts-gotos b)) (+ (counts-calls a) (counts-calls b))))
;<result> ::= (value <datum> (<output> ...)) | (timeout <fuel>)
(define (run unit* #:fuel [fuel +inf.0])
  (define out (box '()))
  (parameterize ([output out] [globals (make-hasheq)])
    (let loop ([u* unit*] [r '(value #f)] [k (counts 0 0 0 0 0 0)])
      (cond ((null? u*) (values `(value ,(datum (cadr r)) ,(reverse (unbox out))) k))
            (else
             (define-values (r1 k1) (run-blocks (car u*) #:fuel fuel))
             (if (eq? (car r1) 'timeout) (values r1 (add k k1)) (loop (cdr u*) r1 (add k k1))))))))
;compiled by Racket; the result runs the program from the beginning, with the same globals
(define (racket-load unit*)
  (define p* (parameterize ([globals (make-hasheq)]) (map load-blocks unit*)))
  (lambda ()
    (define out (box '()))
    (parameterize ([output out])
      (define v (for/last ([p (in-list p*)]) (p)))
      `(value ,(datum v) ,(reverse (unbox out))))))
(define (racket-run unit*) ((racket-load unit*)))
(define (evaluate-program form* #:fuel [fuel +inf.0])
  (define out (box '()))
  (parameterize ([output out])
    (define r (reference-eval (map form->expr form*) fuel))
    (if (eq? (car r) 'timeout) r `(value ,(datum (cadr r)) ,(reverse (unbox out))))))
