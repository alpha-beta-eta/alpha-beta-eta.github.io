#lang racket/base
;the core language: immutable nodes whose analyses are computed on construction
(provide (all-defined-out))
(require racket/match racket/list "prims.rkt")
;<e> ::= (const <value>) | (ref <var>) | (gref <symbol>)
;     |  (lam (<var> ...) <e>) | (iff <e> <e> <e>)
;     |  (setv <var> <e>) | (gset <symbol> <e>)
;     |  (catch <var> <e>) | (labels (<var> ...) (<lam> ...) <e>)
;     |  (app <e> (<e> ...))
;refs : var -> number of references;  sets : var -> number of assignments
;eff/aff : what the evaluation may cause / be affected by (bit sets, see prims.rkt)
;triv? : can be evaluated without the help of a continuation
(struct var (name id [set? #:mutable]))
(define counter (make-parameter (box 0)))
(define (fresh name)
  (define b (counter))
  (set-box! b (add1 (unbox b)))
  (var name (unbox b) #f))
(define (refresh x)
  (define y (fresh (var-name x)))
  (set-var-set?! y (var-set? x))
  y)
(define (var->symbol x)
  (string->symbol (format "~a_~a" (var-name x) (var-id x))))
(struct node (refs sets eff aff triv?))
(struct const node (value))
(struct ref node (var))
(struct gref node (name))
(struct lam node (vars body))
(struct iff node (pred con alt))
(struct setv node (var body))
(struct gset node (name body))
(struct catch node (var body))
(struct labels node (vars fns body))
(struct app node (fn args))
(define none (hasheq))
(define (plus . h*)
  (for*/fold ([r none]) ([h (in-list h*)] [(k n) (in-hash h)])
    (hash-update r k (lambda (m) (+ m n)) 0)))
(define (minus h x*) (foldl (lambda (x h) (hash-remove h x)) h x*))
(define (union . b*) (apply bitwise-ior b*))
(define (all-refs e*) (apply plus (map node-refs e*)))
(define (all-sets e*) (apply plus (map node-sets e*)))
(define (all-eff e*) (apply union 0 (map node-eff e*)))
(define (all-aff e*) (apply union 0 (map node-aff e*)))
(define (Const v) (const none none 0 0 #t v))
(define (Ref x) (ref (hasheq x 1) none 0 (if (var-set? x) &aset 0) #t x))
(define (GRef s) (gref none none 0 (if (prim? s) 0 &setq) #t s))
(define (Lam x* e)
  (lam (minus (node-refs e) x*) (minus (node-sets e) x*) &cons 0 #f x* e))
(define (If p c a)
  (define e* (list p c a))
  (iff (all-refs e*) (all-sets e*) (all-eff e*) (all-aff e*) (andmap node-triv? e*) p c a))
(define (SetV x e)
  (setv (node-refs e) (plus (node-sets e) (hasheq x 1))
        (union &aset (node-eff e)) (node-aff e) (node-triv? e) x e))
(define (GSet s e)
  (gset (node-refs e) (node-sets e) (union &setq (node-eff e)) (node-aff e) (node-triv? e) s e))
;once captured, the continuation may be entered again at any time,
;and then whatever had been moved behind the capture would be evaluated again
(define (Catch x e)
  (define used? (hash-has-key? (node-refs e) x))
  (catch (minus (node-refs e) (list x)) (minus (node-sets e) (list x))
    (if used? &any (node-eff e)) (if used? &any-aff (node-aff e)) #f x e))
(define (Labels x* f* e)
  (define e* (cons e f*))
  (labels (minus (all-refs e*) x*) (minus (all-sets e*) x*)
          (union &cons (node-eff e)) (node-aff e) #f x* f* e))
(define (App f e*)
  (define-values (eff aff triv?)
    (cond ((prim-node f) => (lambda (p) (values (prim-eff p) (prim-aff p) #t)))
          ((lam? f) (let ((b (lam-body f))) (values (node-eff b) (node-aff b) (node-triv? b))))
          (else (values &any &any-aff #f))))
  (app (all-refs (cons f e*)) (all-sets (cons f e*))
       (union eff (all-eff e*) (if (lam? f) 0 (node-eff f)))
       (union aff (all-aff e*) (node-aff f))
       (and triv? (andmap node-triv? e*)) f e*))
(define (prim-node f) (and (gref? f) (prim (gref-name f))))
(define (refs-to e x) (hash-ref (node-refs e) x 0))
(define (assigned? e x) (hash-has-key? (node-sets e) x))
;a copy of e whose bound variables are fresh
(define (copy e [r none])
  (define (rename x) (hash-ref r x x))
  (define (extend x* y*) (for/fold ([r r]) ([x (in-list x*)] [y (in-list y*)]) (hash-set r x y)))
  (match e
    [(or (? const?) (? gref?)) e]
    [(ref _ _ _ _ _ x) (Ref (rename x))]
    [(lam _ _ _ _ _ x* b)
     (define y* (map refresh x*))
     (Lam y* (copy b (extend x* y*)))]
    [(iff _ _ _ _ _ p c a) (If (copy p r) (copy c r) (copy a r))]
    [(setv _ _ _ _ _ x b) (SetV (rename x) (copy b r))]
    [(gset _ _ _ _ _ s b) (GSet s (copy b r))]
    [(catch _ _ _ _ _ x b)
     (define y (refresh x))
     (Catch y (copy b (hash-set r x y)))]
    [(labels _ _ _ _ _ x* f* b)
     (define y* (map refresh x*))
     (define s (extend x* y*))
     (Labels y* (map (lambda (f) (copy f s)) f*) (copy b s))]
    [(app _ _ _ _ _ f e*) (App (copy f r) (map (lambda (e) (copy e r)) e*))]))
;back to an S-expression; names are v1, v2, ... in order of binding,
;so that alpha-equivalent nodes unparse to equal data
(define (unparse e [r none])
  (define b (box (hash-count r)))
  (define (extend r x*)
    (for/fold ([r r]) ([x (in-list x*)])
      (set-box! b (add1 (unbox b)))
      (hash-set r x (string->symbol (format "v~a" (unbox b))))))
  (let walk ([e e] [r r])
    (define (name x) (hash-ref r x (lambda () (var->symbol x))))
    (match e
      [(const _ _ _ _ _ v) `(quote ,v)]
      [(ref _ _ _ _ _ x) (name x)]
      [(gref _ _ _ _ _ s) s]
      [(lam _ _ _ _ _ x* b)
       (define s (extend r x*))
       `(lambda ,(map (lambda (x) (hash-ref s x)) x*) ,(walk b s))]
      [(iff _ _ _ _ _ p c a) `(if ,(walk p r) ,(walk c r) ,(walk a r))]
      [(setv _ _ _ _ _ x b) `(set! ,(name x) ,(walk b r))]
      [(gset _ _ _ _ _ x b) `(set! ,x ,(walk b r))]
      [(catch _ _ _ _ _ x b)
       (define s (extend r (list x)))
       `(catch ,(hash-ref s x) ,(walk b s))]
      [(labels _ _ _ _ _ x* f* b)
       (define s (extend r x*))
       `(labels ,(for/list ([x (in-list x*)] [f (in-list f*)]) (list (hash-ref s x) (walk f s)))
          ,(walk b s))]
      [(app _ _ _ _ _ f e*) (map (lambda (e) (walk e r)) (cons f e*))])))
