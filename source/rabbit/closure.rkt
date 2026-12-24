#lang racket/base
;which functions need a run-time closure, and what is in it
(provide analyze (struct-out info))
(require racket/match racket/list "core.rkt" "cps.rkt")
;known    : var -> clam   the variable always denotes this function
;strategy : clam -> <strategy>
;<strategy> ::= none   no closure: always called where its environment is at hand
;            |  env    known to all its callers, which only have to supply the environment
;            |  full   may be called from anywhere
;fields   : clam -> (<var> ...)     what a closure (env or full) captures
;boxed?   : var -> boolean          assigned and captured
;use      : var -> number           remaining references
(struct info (known strategy fields boxed? use))
(define (analyze top)
  (define known (make-hasheq))
  (define use (make-hasheq))
  (define escaping (make-hasheq))
  (define sites (make-hasheq))   ;var -> list of owner chains of the calls
  (define free (make-hasheq))    ;clam -> variables free in it
  (define group* '())            ;every clam
  (define parent (make-hasheq))  ;clam -> chain at its definition
  (define (use! x) (hash-update! use x add1 0))
  (define (know! x v) (unless (var-set? x) (hash-set! known x v)))
  (define (union* . l*) (remove-duplicates (append* l*) eq?))
  ;chain: the functions around the current position, innermost first.
  ;each walk returns the free variables
  (define (value v chain)
    (match v
      [(? clam?) (function v chain)]
      [_ (define x* (remove-duplicates (append (hash-keys (node-refs v)) (hash-keys (node-sets v))) eq?))
         (for ([(x n) (in-hash (node-refs v))])
           (hash-update! use x (lambda (m) (+ m n)) 0)
           (hash-set! escaping x #t))
         (for ([x (in-hash-keys (node-sets v))]) (use! x))
         x*]))
  (define (function c chain)
    (set! group* (cons c group*))
    (hash-set! parent c chain)
    (define x* (remq* (clam-vars c) (term (clam-body c) (cons c chain))))
    (hash-set! free c x*)
    x*)
  (define (term t chain)
    (match t
      [(cif p c a) (union* (value p chain) (term c chain) (term a chain))]
      [(clabels x* f* t)
       (for-each know! x* f*)
       (remq* x* (apply union* (term t chain) (map (lambda (f) (function f chain)) f*)))]
      [(capp _ (clam _ x* t) v*)
       (for ([x (in-list x*)] [v (in-list v*)]) (when (clam? v) (know! x v)))
       (union* (remq* x* (term t chain))
               (append* (map (lambda (v) (value v chain)) v*)))]
      [(capp _ f v*)
       (define x (and (ref? f) (ref-var f)))
       (define c (and x (hash-ref known x #f)))
       (define f*
         (cond ((and c (= (length v*) (length (clam-vars c))))
                (use! x)
                (hash-update! sites x (lambda (l) (cons chain l)) '())
                (list x))
               (else (value f chain))))
       (apply union* f* (map (lambda (v) (value v chain)) v*))]))
  (function top '())
  (define name-of (for/hasheq ([(x c) (in-hash known)]) (values c x)))
  ;least solution: everything is none until proved otherwise
  (define strategy (make-hasheq))
  (for ([c (in-list group*)])
    (define x (hash-ref name-of c #f))
    (hash-set! strategy c (if (or (not x) (hash-ref escaping x #f)) 'full 'none)))
  (define (closed? c) (not (eq? (hash-ref strategy c) 'none)))
  (let loop ()
    (define changed?
      (for/fold ([changed? #f]) ([c (in-list group*)] #:unless (closed? c))
        (define outer (hash-ref parent c))
        (define bad?
          (for/or ([chain (in-list (hash-ref sites (hash-ref name-of c) '()))])
            (let inside ([l chain])
              (and (not (eq? l outer)) (pair? l)
                   (or (closed? (car l)) (inside (cdr l)))))))
        (cond (bad? (hash-set! strategy c 'env) #t) (else changed?))))
    (when changed? (loop)))
  ;a closure that captures nothing but such closures is a constant, and need not be captured
  (define static (make-hasheq))
  (for ([c (in-list group*)] #:when (closed? c)) (hash-set! static c #t))
  (define (captured c)
    (filter (lambda (x)
              (define d (hash-ref known x #f))
              (not (and d (or (not (closed? d)) (hash-ref static d #f)))))
            (hash-ref free c)))
  (let loop ()
    (define changed?
      (for/fold ([changed? #f]) ([c (in-list (hash-keys static))] #:unless (null? (captured c)))
        (hash-remove! static c) #t))
    (when changed? (loop)))
  (define fields (for/hasheq ([c (in-list group*)] #:when (closed? c)) (values c (captured c))))
  (define boxed (make-hasheq))
  (for* ([x* (in-hash-values fields)] [x (in-list x*)] #:when (var-set? x)) (hash-set! boxed x #t))
  (info known strategy fields (lambda (x) (hash-ref boxed x #f)) (lambda (x) (hash-ref use x 0))))
