#lang racket/base
;chapter 3: the heap-based models
;heap-names (section 3.4): the environment is searched for the name of a variable
;heap (section 3.5): the compiler turns a variable into a pair (<rib> . <elt>)
;<code> ::= (halt) | (refer <access> <code>) | (refer-global <box> <code>) | (constant <obj> <code>)
;        |  (close <vars> <code> <code>) | (test <code> <code>) | (assign <access> <code>)
;        |  (conti <code>) | (nuate <stack> <access>) | (frame <code> <code>) | (argument <code>)
;        |  (apply) | (return) | (primitive <proc>)
;registers: a accumulator, x next expression, e environment, r value rib, s stack
(require racket/match racket/mpair "core.rkt" "count.rkt" "model.rkt")
(provide heap-names heap)
(struct closure (body env vars))
;a call frame; the stack is a list of frames
(struct frame (x e r s))
(define (tail? next) (eq? (car next) 'return))
;the two models differ in four places:
;access : <var> <compile-time env> -> <access>
;lookup : <access> <env> -> the mutable pair that holds the value
;extend : <env> <vars> <vals> -> <env>
;rib : <env> -> the values of the first rib
(struct variables (access lookup extend rib))
(define ((compile V) x e next global)
  (let compile ([x x] [e e] [next next])
    (match x
      [(? symbol?) `(refer ,((variables-access V) x e) ,next)]
      [`(global ,x) `(refer-global ,(global x) ,next)]
      [`(quote ,obj) `(constant ,obj ,next)]
      [`(lambda ,vars ,body) `(close ,vars ,(compile body (cons vars e) '(return)) ,next)]
      [`(if ,test ,then ,else)
       (compile test e `(test ,(compile then e next) ,(compile else e next)))]
      [`(set! ,var ,x) (compile x e `(assign ,((variables-access V) var e) ,next))]
      [`(call/cc ,x)
       (define c `(conti (argument ,(compile x e '(apply)))))
       (if (tail? next) c `(frame ,next ,c))]
      [`(,f . ,e*)
       (define c
         (for/fold ([c (compile f e '(apply))]) ([x e*])
           (compile x e `(argument ,c))))
       (if (tail? next) c `(frame ,next ,c))])))
(define ((VM V) x)
  (match-define (variables _ lookup extend rib) V)
  (let VM ([a '()] [x x] [e '()] [r '()] [s '()])
    (tick!)
    (match x
      ['(halt) a]
      [`(refer ,access ,x) (VM (mcar (lookup access e)) x e r s)]
      [`(refer-global ,b ,x) (VM (unbox b) x e r s)]
      [`(constant ,obj ,x) (VM obj x e r s)]
      [`(close ,vars ,body ,x) (alloc! 2) (ref! 2) (VM (closure body e vars) x e r s)]
      [`(test ,then ,else) (VM a (if a then else) e r s)]
      [`(assign ,access ,x) (set-mcar! (lookup access e) a) (VM a x e r s)]
      [`(conti ,x) (alloc! 2) (ref! 2) (VM (closure `(nuate ,s) '() '(v)) x e r s)]
      [`(nuate ,s) (ref! 2) (VM (mcar (rib e)) '(return) e r s)]
      [`(frame ,ret ,x) (alloc! 8) (ref! 8) (VM a x e '() (frame ret e r s))]
      [`(argument ,x) (alloc! 2) (ref! 2) (VM a x e (mcons a r) s)]
      ['(apply)
       (match-define (closure body e vars) a)
       (alloc! 2) (ref! 4)
       (VM a body (extend e vars r) '() s)]
      ['(return)
       (match-define (frame x e r s*) s)
       (ref! 7)
       (VM a x e r s*)]
      [`(primitive ,proc) (ref! 2) (VM (apply proc (mlist->list (rib e))) '(return) e r s)])))
(define (make name section V)
  (define C (compile V))
  (model name section '(set! call/cc closures tail)
         (lambda (x global) (C x '() '(halt) global))
         (lambda (x global) ((VM V) (C x '() '(halt) global)))
         (lambda (p)
           (closure `(primitive ,(prim-proc p)) '() (build-list (prim-arity p) values)))
         (data closure?)))
(define heap-names
  (make 'heap-names "3.4"
        (variables
         (lambda (var e) var)
         (lambda (var e)
           (let nxtrib ([e e])
             (let nxtelt ([vars (caar e)] [vals (cdar e)])
               (cond [(null? vars) (nxtrib (cdr e))]
                     [(eq? (car vars) var) vals]
                     [else (nxtelt (cdr vars) (mcdr vals))]))))
         (lambda (e vars r) (cons (cons vars r) e))
         cdar)))
(define heap
  (make 'heap "3.5"
        (variables
         (lambda (var e)
           (let nxtrib ([e e] [rib 0])
             (let nxtelt ([vars (car e)] [elt 0])
               (cond [(null? vars) (nxtrib (cdr e) (+ rib 1))]
                     [(eq? (car vars) var) (cons rib elt)]
                     [else (nxtelt (cdr vars) (+ elt 1))]))))
         (lambda (access e)
           (ref! (+ (car access) (cdr access) 2))
           (let nxtelt ([r (list-ref e (car access))] [elt (cdr access)])
             (if (= elt 0) r (nxtelt (mcdr r) (- elt 1)))))
         (lambda (e vars r) (cons r e))
         car)))
