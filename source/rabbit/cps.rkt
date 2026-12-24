#lang racket/base
;conversion to continuation-passing style
(provide (struct-out clam) (struct-out capp) (struct-out cif) (struct-out clabels)
         cps unparse-cps)
(require racket/match racket/list "prims.rkt" "core.rkt")
;<t> ::= (capp <v> (<v> ...)) | (cif <e> <t> <t>) | (clabels (<var> ...) (<clam> ...) <t>)
;<v> ::= <e> | (clam <kind> (<var> ...) <t>)      where <e> is a trivial core node
;<kind> ::= proc   its first variable is bound to the continuation
;        |  cont   a continuation, of one variable
;        |  let    only in the operator position; takes no continuation
;Unlike the original, the two worlds of procedures and continuations share one structure.
;(capp <v> ...) is a return if <v> denotes a continuation:
;mode says which convention applies when the operator is unknown
(struct clam (kind vars body))
(struct capp (mode fn args)) ;<mode> ::= call | return
(struct cif (pred con alt))
(struct clabels (vars fns body))
(define (cps e)
  (convert-lam e))
(define (Return k v)
  (capp 'return k (list v)))
(define (Let x* t v*) (capp 'call (clam 'let x* t) v*))
(define (Cont name body)
  (define x (fresh name))
  (clam 'cont (list x) (body (Ref x))))
;a continuation that is used twice, or moved, has to be a variable
(define (with-name k f)
  (if (ref? k)
      (f k)
      (let ((x (fresh 'k)))
        (Let (list x) (f (Ref x)) (list k)))))
(define (convert-lam e)
  (match-define (lam _ _ _ _ _ x* b) e)
  (define k (fresh 'k))
  (clam 'proc (cons k x*) (convert b (Ref k))))
(define (convert e k)
  (cond
    ((node-triv? e) (Return k e))
    (else
     (match e
       [(? lam?) (Return k (convert-lam e))]
       [(iff _ _ _ _ _ p c a)
        (with-name k
          (lambda (k)
            (define (branch p) (cif p (convert c k) (convert a k)))
            (if (node-triv? p) (branch p) (convert p (Cont 'p branch)))))]
       [(setv _ _ _ _ _ x b) (convert b (Cont 'b (lambda (v) (Return k (SetV x v)))))]
       [(gset _ _ _ _ _ s b) (convert b (Cont 'b (lambda (v) (Return k (GSet s v)))))]
       [(catch _ _ _ _ _ x b)
        (with-name k
          (lambda (k)
            (define v (fresh 'v))
            (Let (list x) (convert b k)
                 (list (clam 'proc (list (fresh 'ignore) v) (Return k (Ref v)))))))]
       [(labels _ _ _ _ _ x* f* b)
        (clabels x* (map convert-lam f*) (convert b k))]
       [(app _ _ _ _ _ f e*)
        (define p? (prim-node f))
        (define f-lam? (lam? f))
        ;evaluation is from left to right. A trivial argument may wait until the call only if
        ;the ones after it that need a continuation cannot tell the difference
        (define (waits? e e*)
          (define l* (filter (lambda (e) (not (or (node-triv? e) (lam? e)))) e*))
          (define eff (all-eff l*))
          (zero? (bitwise-ior (bitwise-and (node-aff e) eff)
                              (bitwise-and (node-eff e) (bitwise-not &cons) (union eff (all-aff l*))))))
        (define (finish v*)
          (cond (p? (Return k (App f (cdr v*))))
                (f-lam? (capp 'call (car v*) (cdr v*)))
                (else (capp 'call (car v*) (cons k (cdr v*))))))
        (define (go k)
          (let loop ([e* (cons f e*)] [head? #t] [v* '()])
            (cond
              ((null? e*) (finish (reverse v*)))
              (else
               (define e (car e*))
               (define (next v) (loop (cdr e*) #f (cons v v*)))
               (cond ((and head? f-lam?) (next (clam 'let (lam-vars f) (convert (lam-body f) k))))
                     ((and head? p?) (next f))
                     ((and (node-triv? e) (waits? e (cdr e*))) (next e))
                     ((node-triv? e)
                      (define x (fresh 'a))
                      (Let (list x) (next (Ref x)) (list e)))
                     ((lam? e)
                      (define c (convert-lam e))
                      (if p? ;a primitive needs the closure as a value
                          (let ((x (fresh 'f)))
                            (Let (list x) (next (Ref x)) (list c)))
                          (next c)))
                     (else (convert e (Cont 'a next))))))))
        (if f-lam? (with-name k (lambda (k1) (set! k k1) (go k1))) (go k))]))))
(define (unparse-cps v)
  (define n 0)
  (define (extend r x*)
    (for/fold ([r r]) ([x (in-list x*)])
      (set! n (add1 n))
      (hash-set r x (string->symbol (format "v~a" n)))))
  (define (name x r) (hash-ref r x (lambda () (var->symbol x))))
  (define (val v r)
    (match v
      [(clam kind x* t)
       (define s (extend r x*))
       `(,kind ,(map (lambda (x) (name x s)) x*) ,(term t s))]
      [_ (let loop ([d (unparse v r)]) d)]))
  (define (term t r)
    (match t
      [(capp mode f v*) `(,mode ,(val f r) . ,(map (lambda (v) (val v r)) v*))]
      [(cif p c a) `(if ,(val p r) ,(term c r) ,(term a r))]
      [(clabels x* f* t)
       (define s (extend r x*))
       `(labels ,(for/list ([x (in-list x*)] [f (in-list f*)]) (list (name x s) (val f s)))
          ,(term t s))]))
  (val v none))
