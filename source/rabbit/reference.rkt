#lang racket/base
;the meaning of core programs, as directly as possible: a CEK-style evaluator in
;continuation-passing style on unoptimized core nodes. It shares only expand.rkt with the compiler
(provide reference-eval)
(require racket/match "prims.rkt" "core.rkt" "expand.rkt")
(struct proc (arity code))
(define (reference-eval s* fuel)
  (define g (make-hasheq))
  (define n 0)
  (let/ec escape
    (define (tick!)
      (set! n (add1 n))
      (when (> n fuel) (escape `(timeout ,fuel))))
    (define (call f v* k)
      (cond
        ((proc? f)
         (unless (= (length v*) (proc-arity f)) (error 'call "arity"))
         ((proc-code f) v* k))
        ((prim-info? f) (k (apply (prim-info-proc f) v*)))
        (else (error 'call "not a procedure: ~s" (datum f)))))
    (define (extend r x* v*) (for/fold ([r r]) ([x (in-list x*)] [v (in-list v*)]) (hash-set r x (box v))))
    (define (ev e r k)
      (tick!)
      (match e
        [(const _ _ _ _ _ v) (k v)]
        [(ref _ _ _ _ _ x) (k (unbox (hash-ref r x)))]
        [(gref _ _ _ _ _ s) (k (hash-ref g s (lambda () (or (prim s) (error 'global "unbound: ~a" s)))))]
        [(lam _ _ _ _ _ x* b) (k (proc (length x*) (lambda (v* k) (ev b (extend r x* v*) k))))]
        [(iff _ _ _ _ _ p c a) (ev p r (lambda (v) (ev (if v c a) r k)))]
        [(setv _ _ _ _ _ x b) (ev b r (lambda (v) (set-box! (hash-ref r x) v) (k v)))]
        [(gset _ _ _ _ _ s b) (ev b r (lambda (v) (hash-set! g s v) (k v)))]
        [(catch _ _ _ _ _ x b)
         (ev b (extend r (list x) (list (proc 1 (lambda (v* _) (k (car v*)))))) k)]
        [(labels _ _ _ _ _ x* f* b)
         (define s (extend r x* x*))
         (for ([x (in-list x*)] [f (in-list f*)]) (ev f s (lambda (v) (set-box! (hash-ref s x) v))))
         (ev b s k)]
        [(app _ _ _ _ _ f e*)
         (let loop ([e* (cons f e*)] [v* '()])
           (if (null? e*)
               (let ((l (reverse v*))) (call (car l) (cdr l) k))
               (ev (car e*) r (lambda (v) (loop (cdr e*) (cons v v*))))))]))
    (let loop ([s* s*] [v #f])
      (if (null? s*) `(value ,v) (loop (cdr s*) (ev (alphatize (car s*)) none values))))))
