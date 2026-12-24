#lang racket/base
;meta-evaluation: source-to-source optimization of core nodes
(provide optimize statistics)
(require racket/match racket/list "prims.rkt" "core.rkt")
;how often each transformation was applied
(define statistics (make-parameter (make-hasheq)))
(define (tick! what [n 1]) (hash-update! (statistics) what (lambda (m) (+ m n)) 0))
;the nodes known to be fully optimized; substitution shares unchanged subtrees,
;so that only the changed ones are examined again
(define done (make-parameter #f))
(define (finish e) (hash-set! (done) e #t) e)
(define (optimize e)
  (parameterize ([done (make-weak-hasheq)])
    (meta e)))
(define (meta e)
  (if (hash-ref (done) e #f)
      e
      (match e
        [(or (? const?) (? ref?) (? gref?)) (finish e)]
        [(lam _ _ _ _ _ x* b) (finish (Lam x* (meta b)))]
        [(setv _ _ _ _ _ x b) (finish (SetV x (meta b)))]
        [(gset _ _ _ _ _ s b) (finish (GSet s (meta b)))]
        [(catch _ _ _ _ _ x b)
         (define b1 (meta b))
         (cond ((zero? (refs-to b1 x)) (tick! 'catch) b1)
               (else (finish (Catch x b1))))]
        [(labels _ _ _ _ _ x* f* b) (meta-labels x* (map meta f*) (meta b))]
        [(iff _ _ _ _ _ p c a) (meta-if (meta p) (meta c) (meta a))]
        [(app _ _ _ _ _ f e*)
         (cond ((prim-node f) => (lambda (p) (meta-prim p f (map meta e*))))
               ((lam? f) (meta-beta (lam-vars f) (meta (lam-body f)) (map meta e*)))
               (else
                (define f1 (meta f))
                (define e1* (map meta e*))
                (if (lam? f1)
                    (meta-beta (lam-vars f1) (lam-body f1) e1*)
                    (finish (App f1 e1*)))))])))
;functions that are not reachable from the body are dropped
(define (meta-labels x* f* b)
  (define live
    (let loop ([live (filter (lambda (x) (positive? (refs-to b x))) x*)])
      (define more
        (filter (lambda (x)
                  (and (not (memq x live))
                       (for/or ([y (in-list x*)] [f (in-list f*)])
                         (and (memq y live) (positive? (refs-to f x))))))
                x*))
      (if (null? more) live (loop (append more live)))))
  (define-values (y* g*)
    (for/lists (y* g*) ([x (in-list x*)] [f (in-list f*)] #:when (memq x live)) (values x f)))
  (unless (= (length y*) (length x*)) (tick! 'label (- (length x*) (length y*))))
  (if (null? y*) b (finish (Labels y* g* b))))
;(if (if a b c) d e) => ((lambda (p q) (if a (if b (p) (q)) (if c (p) (q)))) (lambda () d) (lambda () e))
(define (meta-if p c a)
  (match p
    [(const _ _ _ _ _ v) (tick! 'dead) (if v c a)]
    [(iff _ _ _ _ _ p1 c1 a1)
     (tick! 'if-if)
     (define con (fresh 'con))
     (define alt (fresh 'alt))
     (define (choose e) (If e (App (Ref con) '()) (App (Ref alt) '())))
     (meta (App (Lam (list con alt) (If p1 (choose c1) (choose a1)))
                (list (Lam '() c) (Lam '() a))))]
    [_ (finish (If p c a))]))
(define (meta-prim p f e*)
  (define (keep) (finish (App f e*)))
  (if (and (prim-info-fold? p) (andmap const? e*))
      (with-handlers ([exn:fail? (lambda (x) (keep))]) ;the error belongs to run time
        (define v (apply (prim-info-proc p) (map const-value e*)))
        (tick! 'fold)
        (finish (Const v)))
      (keep)))
(define (meta-beta x* b e*)
  (define-values (b1 y* d*)
    (for/fold ([b b] [y* '()] [d* '()] #:result (values b (reverse y*) (reverse d*)))
              ([x (in-list x*)] [e (in-list e*)] [l* (in-list (tails e*))])
      ;the arguments to the right are evaluated between e and the body
      (define-values (b1 n)
        (if (and (candidate? e x b) (andmap (lambda (d) (passable? d e)) l*))
            (substitute e x b)
            (values b 0)))
      (tick! 'substitute n)
      (if (and (zero? (refs-to b1 x)) (not (assigned? b1 x))
               (or (skippable? (node-eff e)) (positive? n)))
          (begin (tick! 'flush) (values b1 y* d*))
          (values b1 (cons x y*) (cons e d*)))))
  (define b2 (meta b1))
  (cond ((null? y*) (tick! 'beta) b2)
        ;the examination of the body may have removed further references
        ((for/or ([y (in-list y*)] [d (in-list d*)])
           (and (zero? (refs-to b2 y)) (not (assigned? b2 y)) (skippable? (node-eff d))))
         (meta-beta y* b2 d*))
        (else (finish (App (finish (Lam y* b2)) d*)))))
(define (tails l) (if (null? l) '() (cons (cdr l) (tails (cdr l)))))
;a conservative guess, for a substitution is never taken back
(define (candidate? e x b)
  (define n (refs-to b x))
  (and (positive? n)
       (not (var-set? x))
       (or (= n 1)
           (simple? e)
           (and (lam? e)
                (let ((b (lam-body e)))
                  (or (simple? b)
                      (and (app? b)
                           (<= (length (app-args b)) (length (lam-vars e)))
                           (simple? (app-fn b))
                           (andmap simple? (app-args b)))))))))
(define (simple? e) (or (const? e) (ref? e) (gref? e)))
;may e be evaluated after d instead of before it?
(define (passable? d e)
  (and (zero? (bitwise-and (node-eff e) (node-aff d)))
       (zero? (bitwise-and (node-aff e) (node-eff d)))
       (skippable? (bitwise-and (node-eff e) (node-eff d)))))
;-> the new body and the number of substitutions
(define (substitute e x b)
  (define n 0)
  (define movable? (and (skippable? (node-eff e)) (zero? (node-aff e))))
  ;into a branch that may not be taken only if e may be skipped
  (define skip? (skippable? (node-eff e)))
  (define (sub* d*)
    (define new (map sub d*))
    (if (andmap eq? d* new) d* new))
  (define (sub d)
    (if (zero? (refs-to d x))
        d
        (match d
          [(ref _ _ _ _ _ _) (set! n (add1 n)) (copy-done e)]
          [(lam _ _ _ _ _ x* b)
           (if movable? (let ((c (sub b))) (if (eq? b c) d (Lam x* c))) d)]
          [(iff _ _ _ _ _ p c a)
           (define p1 (sub p))
           (define-values (c1 a1)
             (if (and skip? (passable? p e)) (values (sub c) (sub a)) (values c a)))
           (if (and (eq? p p1) (eq? c c1) (eq? a a1)) d (If p1 c1 a1))]
          [(setv _ _ _ _ _ y b) (let ((c (sub b))) (if (eq? b c) d (SetV y c)))]
          [(gset _ _ _ _ _ s b) (let ((c (sub b))) (if (eq? b c) d (GSet s c)))]
          [(catch _ _ _ _ _ y b) (let ((c (sub b))) (if (eq? b c) d (Catch y c)))]
          [(labels _ _ _ _ _ x* f* b)
           (define f1* (sub* f*))
           (define b1 (sub b))
           (if (and (eq? f* f1*) (eq? b b1)) d (Labels x* f1* b1))]
          [(app _ _ _ _ _ f d*)
           (cond ((not (andmap (lambda (d) (passable? d e)) (if (lam? f) d* (cons f d*)))) d)
                 (else
                  (define d1* (sub* d*))
                  (define f1
                    (if (lam? f)
                        (let ((b (sub (lam-body f)))) (if (eq? b (lam-body f)) f (Lam (lam-vars f) b)))
                        (sub f)))
                  (if (and (eq? f f1) (eq? d* d1*)) d (App f1 d1*))))])))
  (define new (sub b))
  (values new n))
(define (copy-done e)
  (define c (copy e))
  (if (lam? c) c (finish c)))
