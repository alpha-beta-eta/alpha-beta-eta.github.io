#lang racket/base
;what the models have in common: how a program is run, and the form of the results
;<outcome> ::= (value <obj>) | (error <string>)
;           |  (timeout <integer>)             the bound on the number of steps was reached
;           |  (space <integer>)               the program does not fit in the L-array
;a procedure in the result becomes the symbol procedure
(require racket/match "core.rkt" "count.rkt")
(provide (all-defined-out))
;<feature> ::= set! | call/cc | closures (that outlive their creator) | tail | parallel (arguments)
;evaluate : <core> (<var> -> <box>) -> value;  prim->value : <prim> -> value;  decode : value -> <obj>
;compile : <core> (<var> -> <box>) -> code, for display
(struct model (name section features compile evaluate prim->value decode))
(define (supports? m f) (and (memq f (model-features m)) #t))
(define (unsupported who x)
  (error who "not supported by this model: ~s" x))
(define (globals m)
  (define table
    (make-hasheq (for/list ([(x p) prims]) (cons x (box ((model-prim->value m) p))))))
  (lambda (x) (hash-ref! table x (lambda () (box 'undefined)))))
(define (run m p #:fuel [fuel +inf.0] #:space [space +inf.0])
  (reset! #:fuel fuel #:space space)
  (define global (globals m))
  (with-handlers ([exn:timeout? (lambda (e) `(timeout ,(exn:timeout-steps e)))]
                  [exn:space? (lambda (e) `(space ,(exn:space-cells e)))]
                  [exn:fail? (lambda (e) `(error ,(exn-message e)))])
    (for ([d (program-definitions p)])
      (set-box! (global (car d)) ((model-evaluate m) (cadr d) global)))
    ;the definitions are not counted
    (reset-counts!)
    `(value ,((model-decode m) ((model-evaluate m) (program-body p) global)))))
(define ((data closure?) v)
  (let loop ([v v])
    (cond [(closure? v) 'procedure]
          [(pair? v) (cons (loop (car v)) (loop (cdr v)))]
          [else v])))
