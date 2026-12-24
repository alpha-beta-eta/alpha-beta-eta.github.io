#lang racket/base
;from continuation-passing style to register code
(provide generate (struct-out block))
(require racket/match racket/list "prims.rkt" "core.rkt" "cps.rkt" "closure.rkt")
;a program is a list of blocks, the first one is where to start
;(struct block (label arity live code))
;arity : the number of arguments if the block is called through a closure, or #f
;live  : (<reg> ...) the registers whose contents matter on entry
;<reg> ::= env | <natural>
;<T> ::= (set ((<reg or #f> <E>) ...) <T>)   evaluate from left to right, then assign
;     |  (fix ((<reg> <label> <E> ...) ...) <T>)   closures that contain each other
;     |  (if <E> <T> <T>)
;     |  (goto <label>)
;     |  (call <natural>)    call the closure in env with registers 0, 1, ...
;     |  (return)            give register 0 to the continuation in env
;<E> ::= (reg <reg>) | (env <natural>) | (quote <value>) | (static <label>)
;     |  (global <symbol>) | (prim <symbol> <E> ...)
;     |  (if <E> <E> <E>) | (let ((<reg or #f> <E>) ...) <E>)
;     |  (closure <label> <E> ...) | (box <E>) | (unbox <E>) | (set-box! <E> <E>)
;     |  (set-reg! <reg> <E>) | (set-global! <symbol> <E>)
(struct block (label arity live code) #:transparent)
(define (generate top)
  (define i (analyze top))
  (define boxed? (info-boxed? i))
  (define label-table (make-hasheq))
  (define base (make-hasheq))
  (define name-of (for/hasheq ([(x c) (in-hash (info-known i))]) (values c x)))
  (define n 0)
  (define (label c)
    (or (hash-ref label-table c #f)
        (let ((l (string->symbol
                  (format "~a~a" (cond ((hash-ref name-of c #f) => var-name) (else (clam-kind c))) n))))
          (set! n (add1 n))
          (hash-set! label-table c l)
          l)))
  (define (strategy c) (hash-ref (info-strategy i) c))
  (define (closed? c) (not (eq? (strategy c) 'none)))
  (define (known x) (hash-ref (info-known i) x #f))
  (define (self? c x) (eq? (hash-ref name-of c #f) x))
  (define (fields c) (filter (lambda (x) (not (self? c x))) (hash-ref (info-fields i) c)))
  (define (static? c) (and (closed? c) (andmap (lambda (x) (self? c x)) (hash-ref (info-fields i) c))))
  (define blocks '())
  (define (emit! l arity code) (set! blocks (cons (block l arity #f code) blocks)))
  ;r : var -> <E>, where the contents (perhaps a box) of the variable is
  (define (place x r)
    (or (hash-ref r x #f)
        (let ((c (known x)))
          (if (and c (static? c)) `(static ,(label c)) (error 'generate "~a is not at hand" (var->symbol x))))))
  (define (read-var x r) (if (boxed? x) `(unbox ,(place x r)) (place x r)))
  (define (hold x e) (if (boxed? x) `(box ,e) e))
  (define (closure c r)
    (if (static? c)
        `(static ,(label c))
        `(closure ,(label c) . ,(map (lambda (x) (place x r)) (fields c)))))
  (define (function! c)
    (define x* (clam-vars c))
    (define r (for/fold ([r none]) ([x (in-list x*)] [k (in-naturals)]) (hash-set r x `(reg ,k))))
    (define r1 (for/fold ([r r]) ([x (in-list (fields c))] [k (in-naturals)]) (hash-set r x `(env ,k))))
    (define s (hash-ref name-of c #f))
    (define r2 (if s (hash-set r1 s '(reg env)) r1))
    (define box* (for/list ([x (in-list x*)] [k (in-naturals)] #:when (boxed? x)) `(,k (box (reg ,k)))))
    (define code (term (clam-body c) r2 (length x*)))
    (emit! (label c) (length x*) (if (null? box*) code `(set ,box* ,code))))
  (define (join! c r d)
    (hash-set! base c d)
    (define-values (r1 d1)
      (for/fold ([r r] [d d]) ([x (in-list (clam-vars c))] #:when (used? x))
        (values (hash-set r x `(reg ,d)) (add1 d))))
    (emit! (label c) #f (term (clam-body c) r1 d1)))
  (define (used? x) (positive? ((info-use i) x)))
  (define (value v r d)
    (cond ((clam? v) (unless (hash-ref label-table v #f) (label v) (function! v)) (closure v r))
          (else (node v r d))))
  ;assign, but not to a register what it already holds
  (define (Set b* t)
    (define changed (append* (map (lambda (b) (written (cadr b))) b*)))
    (define c* (filter (lambda (b)
                         (not (or (and (equal? (cadr b) `(reg ,(car b))) (not (memv (car b) changed)))
                                  (and (not (car b)) (memq (caadr b) '(reg env quote static))))))
                       b*))
    (if (null? c*) t `(set ,c* ,t)))
  (define (term t r d)
    (match t
      [(cif p c a) `(if ,(node p r d) ,(term c r d) ,(term a r d))]
      [(clabels x* f* t)
       (define-values (r1 d1)
         (for/fold ([r r] [d d]) ([x (in-list x*)] [f (in-list f*)]
                                  #:when (and (closed? f) (not (static? f))))
           (values (hash-set r x `(reg ,d)) (add1 d))))
       (for ([f (in-list f*)]) (label f))
       (for ([f (in-list f*)] #:unless (closed? f)) (hash-set! base f d1))
       (for ([f (in-list f*)]) (if (closed? f) (function! f) (join! f r1 d1)))
       (define c* (for/list ([x (in-list x*)] [f (in-list f*)] #:when (and (closed? f) (not (static? f))))
                    `(,(cadr (hash-ref r1 x)) . ,(cdr (closure f r1)))))
       (define code (term t r1 d1))
       (if (null? c*) code `(fix ,c* ,code))]
      [(capp _ (clam _ x* t) v*)
       (define-values (b* r1 d1)
         (for/fold ([b* '()] [r1 r] [d1 d]) ([x (in-list x*)] [v (in-list v*)])
           (define c (and (clam? v) v))
           (cond ((and c (known x) (not (closed? c)))
                  (label c)
                  (when (used? x) (join! c r d))
                  (values b* r1 d1))
                 ((and c (known x) (static? c)) (value c r d) (values b* r1 d1))
                 ((used? x) (values (cons (list d1 (hold x (value v r d))) b*)
                                    (hash-set r1 x `(reg ,d1)) (add1 d1)))
                 (else (values (cons (list #f (value v r d)) b*) r1 d1)))))
       (define code (term t r1 d1))
       (Set (reverse b*) code)]
      [(capp mode f v*)
       (define c (and (ref? f) (known (ref-var f))))
       (cond
         ((and c (= (length v*) (length (clam-vars c))) (not (closed? c)))
          (define-values (b* _)
            (for/fold ([b* '()] [k (hash-ref base c)]) ([v (in-list v*)] [x (in-list (clam-vars c))])
              (if (used? x)
                  (values (cons (list k (hold x (value v r d))) b*) (add1 k))
                  (values (cons (list #f (value v r d)) b*) k))))
          (Set (reverse b*) `(goto ,(label c))))
         (else
          (define direct? (and c (= (length v*) (length (clam-vars c)))))
          (define arg* (for/list ([v (in-list v*)] [k (in-naturals)]) (list k (value v r d))))
          (define fn (if (and direct? (static? c)) '() (list (list 'env (value f r d)))))
          (Set (append fn arg*)
               (cond (direct? `(goto ,(label c)))
                     ((eq? mode 'return) '(return))
                     (else `(call ,(length v*)))))))]))
  (define (node e r d)
    (match e
      [(const _ _ _ _ _ v) `(quote ,v)]
      [(ref _ _ _ _ _ x) (read-var x r)]
      [(gref _ _ _ _ _ s) `(global ,s)]
      [(iff _ _ _ _ _ p c a) `(if ,(node p r d) ,(node c r d) ,(node a r d))]
      [(setv _ _ _ _ _ x b)
       (define p (place x r))
       (cond ((boxed? x) `(set-box! ,p ,(node b r d)))
             (else `(set-reg! ,(cadr p) ,(node b r d))))]
      [(gset _ _ _ _ _ s b) `(set-global! ,s ,(node b r d))]
      [(app _ _ _ _ _ (? lam? f) e*)
       (define-values (b* r1 d1)
         (for/fold ([b* '()] [r1 r] [d1 d]) ([x (in-list (lam-vars f))] [e (in-list e*)])
           (if (or (positive? (refs-to (lam-body f) x)) (assigned? (lam-body f) x))
               (values (cons (list d1 (node e r d)) b*) (hash-set r1 x `(reg ,d1)) (add1 d1))
               (values (cons (list #f (node e r d)) b*) r1 d1))))
       `(let ,(reverse b*) ,(node (lam-body f) r1 d1))]
      [(app _ _ _ _ _ (gref _ _ _ _ _ s) e*)
       `(prim ,s . ,(map (lambda (e) (node e r d)) e*))]))
  (label top)
  (function! top)
  (define l0 (label top))
  (liveness (sort blocks < #:key (lambda (b) (if (eq? (block-label b) l0) 0 1)))))
;registers written while evaluating <E>
(define (written e)
  (match e
    [`(set-reg! ,r ,e) (cons r (written e))]
    [`(let ,b* ,e) (append (append* (map (lambda (b) (written (cadr b))) b*)) (written e))]
    [`(quote ,_) '()]
    [`(,_ . ,e*) (append* (map (lambda (e) (if (pair? e) (written e) '())) e*))]))
;registers needed by <E>; those it binds itself are not reported
(define (needs e)
  (match e
    [`(reg ,r) (list r)]
    [`(env ,_) '(env)]
    [`(set-reg! ,r ,e) (cons r (needs e))]
    [`(let ,b* ,e) (union* (append* (map (lambda (b) (needs (cadr b))) b*))
                           (remv* (map car b*) (needs e)))]
    [`(quote ,_) '()]
    [`(,_ . ,e*) (apply union* (map (lambda (e) (if (pair? e) (needs e) '())) e*))]))
(define (union* . l*) (remove-duplicates (append* l*) eqv?))
(define (liveness b*)
  (define arity (for/hasheq ([b (in-list b*)]) (values (block-label b) (block-arity b))))
  (define (own n) (cons 'env (range n)))
  (define live (make-hasheq (for/list ([b (in-list b*)])
                              (cons (block-label b) (if (block-arity b) (own (block-arity b)) '())))))
  (define (walk t)
    (match t
      [`(set ,b* ,t) (union* (append* (map (lambda (b) (needs (cadr b))) b*)) (remv* (map car b*) (walk t)))]
      [`(fix ,c* ,t) (remv* (map car c*) (union* (append* (map (lambda (c) (append* (map needs (cddr c)))) c*)) (walk t)))]
      [`(if ,p ,c ,a) (union* (needs p) (walk c) (walk a))]
      [`(goto ,l) (hash-ref live l)]
      [`(call ,n) (own n)]
      ['(return) '(env 0)]))
  (let loop ()
    (define changed?
      (for/fold ([changed? #f]) ([b (in-list b*)] #:unless (block-arity b))
        (define new (walk (block-code b)))
        (define old (hash-ref live (block-label b)))
        (cond ((= (length new) (length old)) changed?)
              (else (hash-set! live (block-label b) new) #t))))
    (when changed? (loop)))
  (for/list ([b (in-list b*)])
    (define l (hash-ref live (block-label b)))
    (struct-copy block b [live (if (block-arity b) l
                                   (append (if (memq 'env l) '(env) '()) (sort (remq 'env l) <)))])))
