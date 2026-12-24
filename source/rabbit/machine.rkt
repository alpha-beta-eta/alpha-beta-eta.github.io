#lang racket/base
;two ways to run register code: a machine that counts, and a translation to Racket
(provide run-blocks (struct-out counts) blocks->racket load-blocks globals)
(require racket/match racket/list "prims.rkt" "codegen.rkt" (prefix-in rt: "runtime.rkt"))
;what a run costs: E and T forms executed, registers written, objects allocated,
;fields in them, jumps to known places, and calls to unknown ones (returns included)
(struct counts (steps moves allocs words gotos calls) #:mutable #:transparent)
;unit: the blocks among which the labels of the code are to be found
(struct closure (block fields unit))
(define globals (make-parameter (make-hasheq)))
(define (global-value s)
  (hash-ref (globals) s
            (lambda ()
              (cond ((prim s) => values)
                    (else (error 'global "unbound: ~a" s))))))
(define halt (closure 'halt #f #f))
;returns (value <v>) or (timeout <fuel>), and the counts
(define (run-blocks b* #:fuel [fuel +inf.0] #:entry [f #f] #:args [arg* '()])
  (define k (counts 0 0 0 0 0 0))
  (define h (globals))
  (define table (make-hasheq (map (lambda (b) (cons (block-label b) b)) b*)))
  (define unit (make-hasheq))
  (define (static l)
    (hash-ref! (hash-ref! unit table make-hasheq) l (lambda () (closure (hash-ref table l) (vector) table))))
  (define reg* (make-vector 256 #f))
  (define env #f)
  (define (get r) (if (eq? r 'env) env (vector-ref reg* r)))
  (define (put! r v)
    (when r
      (set-counts-moves! k (add1 (counts-moves k)))
      (if (eq? r 'env) (set! env v) (vector-set! reg* r v))))
  (define (alloc! n)
    (set-counts-allocs! k (add1 (counts-allocs k)))
    (set-counts-words! k (+ n (counts-words k))))
  (define (tick!) (set-counts-steps! k (add1 (counts-steps k))))
  (define (E e)
    (tick!)
    (match e
      [`(reg ,r) (get r)]
      [`(env ,i) (vector-ref (closure-fields env) i)]
      [`(quote ,v) v]
      [`(static ,l) (static l)]
      [`(global ,s) (global-value s)]
      [`(prim ,s . ,e*)
       (define v* (map E e*))
       (when (memq s '(cons list)) (alloc! 2))
       (apply (prim-info-proc (prim s)) v*)]
      [`(if ,p ,c ,a) (if (E p) (E c) (E a))]
      [`(let ,b* ,e) (assign! b*) (E e)]
      [`(closure ,l . ,e*)
       (define v (list->vector (map E e*)))
       (alloc! (add1 (vector-length v)))
       (closure (hash-ref table l) v table)]
      [`(box ,e) (define v (E e)) (alloc! 1) (box v)]
      [`(unbox ,e) (unbox (E e))]
      [`(set-box! ,b ,e) (define v (E e)) (set-box! (E b) v) v]
      [`(set-reg! ,r ,e) (define v (E e)) (put! r v) v]
      [`(set-global! ,s ,e) (define v (E e)) (hash-set! h s v) v]))
  (define (assign! b*)
    (define v* (map (lambda (b) (E (cadr b))) b*))
    (for ([b (in-list b*)] [v (in-list v*)]) (put! (car b) v)))
  (define (return v) (put! 0 v) (T '(return)))
  (define (enter c) (set! table (closure-unit c)) (T (block-code (closure-block c))))
  (define (T t)
    (tick!)
    (match t
      [_ #:when (> (counts-steps k) fuel) `(timeout ,fuel)]
      [`(set ,b* ,t) (assign! b*) (T t)]
      [`(fix ,c* ,t)
       (define v* (for/list ([c (in-list c*)])
                    (define n (length (cddr c)))
                    (alloc! (add1 n))
                    (closure (hash-ref table (cadr c)) (make-vector n #f) table)))
       (for ([c (in-list c*)] [v (in-list v*)]) (put! (car c) v))
       (for ([c (in-list c*)] [v (in-list v*)])
         (for ([e (in-list (cddr c))] [i (in-naturals)]) (vector-set! (closure-fields v) i (E e))))
       (T t)]
      [`(if ,p ,c ,a) (if (E p) (T c) (T a))]
      [`(goto ,l) (set-counts-gotos! k (add1 (counts-gotos k))) (T (block-code (hash-ref table l)))]
      [`(call ,n)
       (set-counts-calls! k (add1 (counts-calls k)))
       (match env
         [(closure (block l a _ _) _ _)
          (unless (= a n) (error 'call "~a expects ~a arguments, given ~a" l (sub1 a) (sub1 n)))
          (enter env)]
         [(? prim-info?)
          (define v (apply (prim-info-proc env) (for/list ([i (in-range 1 n)]) (get i))))
          (put! 'env (get 0))
          (return v)]
         [_ (error 'call "not a procedure: ~s" (datum env))])]
      ['(return)
       (set-counts-calls! k (add1 (counts-calls k)))
       (if (eq? env halt) `(value ,(get 0)) (enter env))]))
  (define e0 (static (block-label (car b*))))
  (put! 'env e0)
  (put! 0 halt)
  (values (T `(goto ,(block-label (car b*)))) k))
;each block becomes a procedure whose parameters are its live registers; Racket's tail calls
;do the jumps, and registers become ordinary variables
(define (reg-name r) (if (eq? r 'env) 'env (string->symbol (format "r~a" r))))
(define (blocks->racket b*)
  (define live (for/hasheq ([b (in-list b*)]) (values (block-label b) (block-live b))))
  (define (static-name l) (string->symbol (format "~a:closure" l)))
  (define (bindings b*) (for/list ([b (in-list b*)])
                          `(,(if (car b) (reg-name (car b)) '_) ,(E (cadr b)))))
  (define (Let b* t)
    (define c* (bindings b*))
    ;Racket's let evaluates from left to right
    `(let ,(for/list ([c (in-list c*)] [i (in-naturals)])
             (if (eq? (car c) '_) (list (string->symbol (format "_~a" i)) (cadr c)) c))
       ,t))
  (define (E e)
    (match e
      [`(reg ,r) (reg-name r)]
      [`(env ,i) `(vector-ref (closure-fields env) ,i)]
      [`(quote ,v) (if (or (number? v) (boolean? v)) v `(quote ,v))]
      [`(static ,l) (static-name l)]
      [`(global ,s) `(global-ref ',s)]
      [`(prim ,s . ,e*) `(,s . ,(map E e*))]
      [`(if ,p ,c ,a) `(if ,(E p) ,(E c) ,(E a))]
      [`(let ,b* ,e) (Let b* (E e))]
      [`(closure ,l . ,e*) `(closure ,l (vector . ,(map E e*)))]
      [`(box ,e) `(box ,(E e))]
      [`(unbox ,e) `(unbox ,(E e))]
      [`(set-box! ,b ,e) `(let ([v ,(E e)]) (set-box! ,(E b) v) v)]
      [`(set-reg! ,r ,e) `(begin (set! ,(reg-name r) ,(E e)) ,(reg-name r))]
      [`(set-global! ,s ,e) `(global-set! ',s ,(E e))]))
  (define (T t)
    (match t
      [`(set ,b* ,t) (Let b* (T t))]
      [`(fix ,c* ,t)
       `(let ,(for/list ([c (in-list c*)])
                `(,(reg-name (car c)) (closure ,(cadr c) (make-vector ,(length (cddr c)) #f))))
          ,@(for*/list ([c (in-list c*)] [p (in-list (map cons (cddr c) (range (length (cddr c)))))])
              `(vector-set! (closure-fields ,(reg-name (car c))) ,(cdr p) ,(E (car p))))
          ,(T t))]
      [`(if ,p ,c ,a) `(if ,(E p) ,(T c) ,(T a))]
      [`(goto ,l) `(,l . ,(map reg-name (hash-ref live l)))]
      [`(call ,n) `(call env . ,(map reg-name (range n)))]
      ['(return) '((closure-code env) env r0)]))
  `(letrec (,@(for/list ([b (in-list b*)])
                `(,(block-label b) (lambda ,(map reg-name (block-live b)) ,(T (block-code b)))))
            ,@(for/list ([b (in-list b*)] #:when (block-arity b))
                `(,(static-name (block-label b)) (closure ,(block-label b) (vector)))))
     ,(static-name (block-label (car b*)))))
;primitives are called by their names in the table
(require racket/runtime-path (for-syntax racket/base))
(define-runtime-module-path runtime-path "runtime.rkt")
(define-namespace-anchor here)
(define namespace
  (parameterize ([current-namespace (make-base-empty-namespace)])
    (namespace-attach-module (namespace-anchor->empty-namespace here) runtime-path)
    (namespace-require 'racket/base)
    (namespace-require runtime-path)
    (for ([(s p) (in-hash prim-table)])
      (namespace-set-variable-value! s (prim-info-proc p) #t))
    (current-namespace)))
(define (load-blocks b*)
  (define c (parameterize ([current-namespace namespace]) (eval (blocks->racket b*))))
  (define h (globals))
  (lambda () (rt:use-table! h) ((rt:start c))))
