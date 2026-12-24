#lang racket/base
;chapter 4: the stack-based models
;downward (section 4.1): the static and the dynamic links on the stack; assignments, but no call/cc,
;  and a function must not be applied after the function that created it has returned
;stack-heap (section 4.2): the call frames on the stack, the environments in the heap
;copying (section 4.3): like downward, with call/cc instead of assignments
;display (section 4.4), boxes (section 4.5), tail (section 4.6): display closures
(require racket/match racket/mpair racket/list "core.rkt" "count.rkt" "model.rkt")
(provide downward stack-heap copying display boxes tail)
;the stack, which grows when it is full; s is the index of the first free element
(define stack (make-vector 1000 0))
(define (push x s)
  (when (= s (vector-length stack))
    (define new (make-vector (* 2 s) 0))
    (vector-copy! new 0 stack)
    (set! stack new))
  (vector-set! stack s x)
  (ref! 1)
  (peak! (+ s 1))
  (+ s 1))
(define (index s i) (ref! 1) (vector-ref stack (- s i 1)))
(define (index-set! s i v) (ref! 1) (vector-set! stack (- s i 1) v))
(define (save-stack s)
  (alloc! s) (ref! (* 2 s))
  (define v (make-vector s))
  (vector-copy! v 0 stack 0 s)
  v)
(define (restore-stack v)
  (define s (vector-length v))
  (ref! (* 2 s))
  (when (< (vector-length stack) s) (error 'restore-stack "stack is too small"))
  (vector-copy! stack 0 v)
  s)
;the rib and the element of var in the compile-time environment e
(define (compile-lookup var e return)
  (let nxtrib ([e e] [rib 0])
    (define elt (index-of (car e) var))
    (if elt (return rib elt) (nxtrib (cdr e) (+ rib 1)))))
;c evaluates the function; the first argument is evaluated last
(define (compile-arguments e* c compile)
  (for/fold ([c c]) ([x e*]) (compile x `(argument ,c))))

;sections 4.1 and 4.3
;<code> ::= (halt) | (refer <n> <m> <code>) | (refer-global <box> <code>) | (constant <obj> <code>)
;        |  (close <code> <code>) | (test <code> <code>) | (assign <n> <m> <code>)
;        |  (conti <code>) | (nuate <stack> <code>) | (frame <code> <code>) | (argument <code>)
;        |  (apply) | (return <n>) | (primitive <proc> <n> <code>)
;registers: a accumulator, x next expression, e frame pointer, s stack pointer
(struct functional (body link))
(define ((compile:links features) x global)
  (let compile ([x x] [e '()] [next '(halt)])
    (match x
      [(? symbol?) (compile-lookup x e (lambda (n m) `(refer ,n ,m ,next)))]
      [`(global ,x) `(refer-global ,(global x) ,next)]
      [`(quote ,obj) `(constant ,obj ,next)]
      [`(lambda ,vars ,body)
       `(close ,(compile body (cons vars e) `(return ,(+ (length vars) 1))) ,next)]
      [`(if ,test ,then ,else)
       (compile test e `(test ,(compile then e next) ,(compile else e next)))]
      [`(set! ,var ,x) #:when (memq 'set! features)
       (compile-lookup var e (lambda (n m) (compile x e `(assign ,n ,m ,next))))]
      [`(call/cc ,x) #:when (memq 'call/cc features)
       `(frame ,next (conti (argument ,(compile x e '(apply)))))]
      [`(,(or 'set! 'call/cc) . ,_) (unsupported 'compile x)]
      [`(,f . ,e*)
       `(frame ,next ,(compile-arguments e* (compile f e '(apply))
                                         (lambda (x next) (compile x e next))))])))
(define (find-link n e)
  (if (= n 0) e (find-link (- n 1) (index e -1))))
(define (VM:links x)
  (let VM ([a '()] [x x] [e 0] [s 0])
    (tick!)
    (match x
      ['(halt) a]
      [`(refer ,n ,m ,x) (VM (index (find-link n e) m) x e s)]
      [`(refer-global ,b ,x) (VM (unbox b) x e s)]
      [`(constant ,obj ,x) (VM obj x e s)]
      [`(close ,body ,x) (alloc! 2) (ref! 2) (VM (functional body e) x e s)]
      [`(test ,then ,else) (VM a (if a then else) e s)]
      [`(assign ,n ,m ,x) (index-set! (find-link n e) m a) (VM a x e s)]
      [`(conti ,x)
       (alloc! 2) (ref! 2)
       (VM (functional `(refer 0 0 (nuate ,(save-stack s) (return 0))) 0) x e s)]
      [`(nuate ,stack ,x) (VM a x e (restore-stack stack))]
      [`(frame ,ret ,x) (VM a x e (push ret (push e s)))]
      [`(argument ,x) (VM a x e (push a s))]
      ['(apply)
       (match-define (functional body link) a)
       (ref! 2)
       (VM a body s (push link s))]
      [`(return ,n)
       (define s* (- s n))
       (VM a (index s* 0) (index s* 1) (- s* 2))]
      [`(primitive ,proc ,n ,x)
       (VM (apply proc (build-list n (lambda (i) (index e i)))) x e s)])))
(define (make-links name section features)
  (define compile (compile:links features))
  (model name section features compile
         (lambda (x global) (VM:links (compile x global)))
         (lambda (p)
           (define n (prim-arity p))
           (functional `(primitive ,(prim-proc p) ,n (return ,(+ n 1))) 0))
         (data functional?)))
(define downward (make-links 'downward "4.1" '(set!)))
(define copying (make-links 'copying "4.3" '(call/cc)))

;section 4.2
;the code is that of section 4.1, except that (close <code> <code>) makes a heap-allocated closure,
;(return) has no operand, and there is no frame around a tail call
;registers: a accumulator, x next expression, e environment, r value rib, s stack pointer
(struct heap-closure (body env))
(define (compile:stack-heap x global)
  (let compile ([x x] [e '()] [next '(halt)])
    (define (Frame c) (if (eq? (car next) 'return) c `(frame ,next ,c)))
    (match x
      [(? symbol?) (compile-lookup x e (lambda (n m) `(refer ,n ,m ,next)))]
      [`(global ,x) `(refer-global ,(global x) ,next)]
      [`(quote ,obj) `(constant ,obj ,next)]
      [`(lambda ,vars ,body) `(close ,(compile body (cons vars e) '(return)) ,next)]
      [`(if ,test ,then ,else)
       (compile test e `(test ,(compile then e next) ,(compile else e next)))]
      [`(set! ,var ,x)
       (compile-lookup var e (lambda (n m) (compile x e `(assign ,n ,m ,next))))]
      [`(call/cc ,x) (Frame `(conti (argument ,(compile x e '(apply)))))]
      [`(,f . ,e*)
       (Frame (compile-arguments e* (compile f e '(apply))
                                 (lambda (x next) (compile x e next))))])))
(define (lookup n m e)
  (ref! (+ n m 2))
  (let nxtelt ([r (list-ref e n)] [m m])
    (if (= m 0) r (nxtelt (mcdr r) (- m 1)))))
(define (VM:stack-heap x)
  (let VM ([a '()] [x x] [e '()] [r '()] [s 0])
    (tick!)
    (match x
      ['(halt) a]
      [`(refer ,n ,m ,x) (VM (mcar (lookup n m e)) x e r s)]
      [`(refer-global ,b ,x) (VM (unbox b) x e r s)]
      [`(constant ,obj ,x) (VM obj x e r s)]
      [`(close ,body ,x) (alloc! 2) (ref! 2) (VM (heap-closure body e) x e r s)]
      [`(test ,then ,else) (VM a (if a then else) e r s)]
      [`(assign ,n ,m ,x) (set-mcar! (lookup n m e) a) (VM a x e r s)]
      [`(conti ,x)
       (alloc! 2) (ref! 2)
       (VM (heap-closure `(refer 0 0 (nuate ,(save-stack s) (return))) '()) x e r s)]
      [`(nuate ,stack ,x) (VM a x e r (restore-stack stack))]
      [`(frame ,ret ,x) (VM a x e '() (push ret (push e (push r s))))]
      [`(argument ,x) (alloc! 2) (ref! 2) (VM a x e (mcons a r) s)]
      ['(apply)
       (match-define (heap-closure body e) a)
       (alloc! 2) (ref! 4)
       (VM a body (cons r e) '() s)]
      ['(return) (VM a (index s 0) (index s 1) (index s 2) (- s 3))]
      [`(primitive ,proc) (ref! 2) (VM (apply proc (mlist->list (car e))) '(return) e r s)])))
(define stack-heap
  (model 'stack-heap "4.2" '(set! call/cc closures tail)
         compile:stack-heap
         (lambda (x global) (VM:stack-heap (compile:stack-heap x global)))
         (lambda (p) (heap-closure `(primitive ,(prim-proc p)) '()))
         (data heap-closure?)))

;sections 4.4, 4.5 and 4.6
;<code> ::= (halt) | (refer-local <n> <code>) | (refer-free <n> <code>) | (refer-global <box> <code>)
;        |  (indirect <code>) | (constant <obj> <code>) | (close <n> <code> <code>) | (box <n> <code>)
;        |  (test <code> <code>) | (assign-local <n> <code>) | (assign-free <n> <code>)
;        |  (conti <n> <code>) | (nuate <stack> <code>) | (frame <code> <code>) | (argument <code>)
;        |  (shift <n> <m> <code>) | (apply) | (return <n>) | (primitive <proc> <n> <code>)
;registers: a accumulator, x next expression, f frame pointer, c current closure, s stack pointer
;a display closure is a vector of the body and the values of the free variables
(struct display-closure (vector))
(define ((compile:display features) x global)
  (define tail-calls? (memq 'tail features))
  ;s: the assigned variables that are visible in x
  (let compile ([x x] [e '(())] [s '()] [next '(halt)])
    (define tail? (and tail-calls? (eq? (car next) 'return)))
    (define (Frame c) (if tail? c `(frame ,next ,c)))
    (define (Apply n) (if tail? `(shift ,n ,(cadr next) (apply)) '(apply)))
    (match x
      [(? symbol?)
       (compile-refer x e (if (set-member? x s) `(indirect ,next) next))]
      [`(global ,x) `(refer-global ,(global x) ,next)]
      [`(quote ,obj) `(constant ,obj ,next)]
      [`(lambda ,vars ,body)
       (define free (find-free body vars))
       (define sets (find-sets body vars))
       (define code
         (compile body (cons vars free) (set-union sets (set-intersect s free))
                  `(return ,(length vars))))
       (collect-free free e `(close ,(length free) ,(make-boxes sets vars code) ,next))]
      [`(if ,test ,then ,else)
       (compile test e s `(test ,(compile then e s next) ,(compile else e s next)))]
      [`(set! ,var ,x) #:when (memq 'set! features)
       (compile x e s (display-lookup var e
                                      (lambda (n) `(assign-local ,n ,next))
                                      (lambda (n) `(assign-free ,n ,next))))]
      [`(set! . ,_) (unsupported 'compile x)]
      ;the continuation of a tail call must also remove the arguments of the current function
      [`(call/cc ,x)
       (Frame `(conti ,(if tail? (cadr next) 0) (argument ,(compile x e s (Apply 1)))))]
      [`(,f . ,e*)
       (Frame (compile-arguments e* (compile f e s (Apply (length e*)))
                                 (lambda (x next) (compile x e s next))))])))
(define (display-lookup x e return-local return-free)
  (define n (index-of (car e) x))
  (if n (return-local n) (return-free (index-of (cdr e) x))))
(define (compile-refer x e next)
  (display-lookup x e
                  (lambda (n) `(refer-local ,n ,next))
                  (lambda (n) `(refer-free ,n ,next))))
(define (collect-free vars e next)
  (for/fold ([next next]) ([x vars]) (compile-refer x e `(argument ,next))))
(define (make-boxes sets vars next)
  (for/foldr ([next next]) ([x vars] [n (in-naturals)])
    (if (set-member? x sets) `(box ,n ,next) next)))
(define (make-closure body n s)
  (alloc! (+ n 1)) (ref! (+ n 1))
  (define v (make-vector (+ n 1) body))
  (for ([i n]) (vector-set! v (+ i 1) (index s i)))
  (display-closure v))
(define (closure-body c) (ref! 1) (vector-ref (display-closure-vector c) 0))
(define (index-closure c n) (ref! 1) (vector-ref (display-closure-vector c) (+ n 1)))
;move the n topmost elements over the m elements below them
(define (shift-args n m s)
  (unless (= m 0)
    (for ([i (in-range (- n 1) -1 -1)]) (index-set! s (+ i m) (index s i))))
  (- s m))
(define (VM:display x)
  (let VM ([a '()] [x x] [f 0] [c #f] [s 0])
    (tick!)
    (match x
      ['(halt) a]
      [`(refer-local ,n ,x) (VM (index f n) x f c s)]
      [`(refer-free ,n ,x) (VM (index-closure c n) x f c s)]
      [`(refer-global ,b ,x) (VM (unbox b) x f c s)]
      [`(indirect ,x) (VM (unbox a) x f c s)]
      [`(constant ,obj ,x) (VM obj x f c s)]
      [`(close ,n ,body ,x) (VM (make-closure body n s) x f c (- s n))]
      [`(box ,n ,x)
       (alloc-box!)
       (index-set! s n (box (index s n)))
       (VM a x f c s)]
      [`(test ,then ,else) (VM a (if a then else) f c s)]
      [`(assign-local ,n ,x) (ref! 1) (set-box! (index f n) a) (VM a x f c s)]
      [`(assign-free ,n ,x) (ref! 1) (set-box! (index-closure c n) a) (VM a x f c s)]
      [`(conti ,n ,x)
       (VM (make-closure `(refer-local 0 (nuate ,(save-stack s) (return ,n))) 0 s) x f c s)]
      [`(nuate ,stack ,x) (VM a x f c (restore-stack stack))]
      [`(frame ,ret ,x) (VM a x f c (push ret (push f (push c s))))]
      [`(argument ,x) (VM a x f c (push a s))]
      [`(shift ,n ,m ,x) (VM a x f c (shift-args n m s))]
      ['(apply) (VM a (closure-body a) s a s)]
      [`(return ,n)
       (define s* (- s n))
       (VM a (index s* 0) (index s* 1) (index s* 2) (- s* 3))]
      [`(primitive ,proc ,n ,x)
       (VM (apply proc (build-list n (lambda (i) (index f i)))) x f c s)])))
(define (make-display name section features)
  (define compile (compile:display features))
  (model name section features compile
         (lambda (x global) (VM:display (compile x global)))
         (lambda (p)
           (define n (prim-arity p))
           (display-closure (vector `(primitive ,(prim-proc p) ,n (return ,n)))))
         (data display-closure?)))
(define display (make-display 'display "4.4" '(call/cc closures)))
(define boxes (make-display 'boxes "4.5" '(set! call/cc closures)))
(define tail (make-display 'tail "4.6" '(set! call/cc closures tail)))
