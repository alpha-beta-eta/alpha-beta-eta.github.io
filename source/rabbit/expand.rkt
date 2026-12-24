#lang racket/base
;macro expansion and alpha-conversion
(provide alphatize macro-table)
(require racket/match racket/list "prims.rkt" "core.rkt")
;<s> ::= <constant> | <symbol> | (quote <datum>) | (lambda (<symbol> ...) <s> ...)
;     |  (if <s> <s> [<s>]) | (set! <symbol> <s>) | (catch <symbol> <s> ...)
;     |  (labels ((<symbol> <s>) ...) <s> ...) | (<macro> . <datum>) | (<s> <s> ...)
(define macro-table (make-hasheq))
(define-syntax-rule (define-macro* (name clause ...) ...)
  (begin (hash-set! macro-table 'name (match-lambda clause ... [s (error 'expand "bad ~a: ~s" 'name s)]))
         ...))
(define (tmp) (string->uninterned-symbol "t"))
;as in the report, every macro is an ordinary closure pattern:
;a thunk protects user code from the variables of the macro
(define-macro*
  (begin
    [`(,_ ,x) x]
    [`(,_ ,x . ,x*) (define a (tmp)) (define b (tmp))
                    `((lambda (,a ,b) (,b)) ,x (lambda () (begin . ,x*)))])
  (let
   [`(,_ ((,x* ,e*) ...) . ,b) `((lambda ,x* . ,b) . ,e*)]
   [`(,_ ,(? symbol? f) ((,x* ,e*) ...) . ,b)
    `((labels ((,f (lambda ,x* . ,b))) ,f) . ,e*)])
  (let*
      [`(,_ () . ,b) `(begin . ,b)]
    [`(,_ (,c . ,c*) . ,b) `(let (,c) (let* ,c* . ,b))])
  (and [`(,_) #t]
       [`(,_ ,x) x]
       [`(,_ ,x . ,x*) `(if ,x (and . ,x*) #f)])
  (or [`(,_) #f]
      [`(,_ ,x) x]
      [`(,_ ,x . ,x*) (define v (tmp)) (define r (tmp))
                      `((lambda (,v ,r) (if ,v ,v (,r))) ,x (lambda () (or . ,x*)))])
  (cond [`(,_) #f]
        [`(,_ (else . ,b)) `(begin . ,b)]
        [`(,_ (,p) . ,c*) `(or ,p (cond . ,c*))]
        [`(,_ (,p . ,b) . ,c*) `(if ,p (begin . ,b) (cond . ,c*))])
  (do [`(,_ ,(list `(,x* ,i* . ,s*) ...) (,end . ,r) . ,b)
       (define loop (tmp))
       `(labels ((,loop (lambda ,x*
                          (if ,end
                              (begin . ,(if (null? r) '(#f) r))
                              (begin ,@b
                                     (,loop . ,(map (lambda (x s) (if (null? s) x (car s)))
                                                    x* s*)))))))
          (,loop . ,i*))]))
;two passes: the first renames and finds the assigned variables,
;the second builds nodes, whose analyses need to know the assigned variables
(define (alphatize s)
  (build (expand s (hasheq))))
(define (constant? s) (or (number? s) (boolean? s) (string? s)))
(define (body b)
  (match b [`(,s) s] [_ `(begin . ,b)]))
(define (extend env x* y*)
  (unless (and (andmap symbol? x*) (not (check-duplicates x* eq?)))
    (error 'expand "bad variables: ~s" x*))
  (for/fold ([env env]) ([x (in-list x*)] [y (in-list y*)]) (hash-set env x y)))
(define (expand s env)
  (define (free? x) (not (hash-ref env x #f)))
  (define (form? s x) (and (eq? s x) (free? x)))
  (match s
    [(? constant?) `(quote ,s)]
    [(? symbol?) (hash-ref env s (lambda () `(global ,s)))]
    [`(,(? (lambda (x) (form? x 'quote))) ,d) `(quote ,(constant d))]
    [`(,(? (lambda (x) (form? x 'lambda))) ,x* . ,(? pair? b))
     (define y* (map fresh x*))
     `(lambda ,y* ,(expand (body b) (extend env x* y*)))]
    [`(,(? (lambda (x) (form? x 'if))) ,p ,c) (expand `(if ,p ,c #f) env)]
    [`(,(? (lambda (x) (form? x 'if))) ,p ,c ,a)
     `(if ,(expand p env) ,(expand c env) ,(expand a env))]
    [`(,(? (lambda (x) (form? x 'set!))) ,(? symbol? x) ,e)
     (define v (hash-ref env x #f))
     (cond (v (set-var-set?! v #t) `(set! ,v ,(expand e env)))
           ((prim? x) (error 'expand "illegal to assign a primitive: ~s" x))
           (else `(gset! ,x ,(expand e env))))]
    [`(,(? (lambda (x) (form? x 'catch))) ,(? symbol? x) . ,(? pair? b))
     (define y (fresh x))
     `(catch ,y ,(expand (body b) (hash-set env x y)))]
    [`(,(? (lambda (x) (form? x 'labels))) ((,x* ,e*) ...) . ,(? pair? b))
     (define y* (map fresh x*))
     (define new (extend env x* y*))
     (define f* (map (lambda (e) (expand e new)) e*))
     (for ([f (in-list f*)] [e (in-list e*)])
       (unless (eq? (car f) 'lambda) (error 'expand "labels needs a lambda-expression: ~s" e)))
     (define b1 (expand (body b) new))
     (for ([y (in-list y*)])
       (when (var-set? y) (error 'expand "illegal to assign a labels variable: ~s" (var-name y))))
     `(labels ,y* ,f* ,b1)]
    [`(,(? symbol? m) . ,_)
     #:when (and (free? m) (hash-has-key? macro-table m))
     (expand ((hash-ref macro-table m) s) env)]
    [`(,_ . ,(? list?))
     (define f (expand (car s) env))
     (define e* (map (lambda (s) (expand s env)) (cdr s)))
     (when (and (pair? f) (eq? (car f) 'lambda) (not (= (length (cadr f)) (length e*))))
       (error 'expand "wrong number of arguments: ~s" s))
     `(call ,f . ,e*)]
    [_ (error 'expand "bad expression: ~s" s)]))
(define build
  (match-lambda
    [(? var? x) (Ref x)]
    [`(quote ,v) (Const v)]
    [`(global ,s) (GRef s)]
    [`(lambda ,x* ,b) (Lam x* (build b))]
    [`(if ,p ,c ,a) (If (build p) (build c) (build a))]
    [`(set! ,x ,b) (SetV x (build b))]
    [`(gset! ,s ,b) (GSet s (build b))]
    [`(catch ,x ,b) (Catch x (build b))]
    [`(labels ,x* ,f* ,b) (Labels x* (map build f*) (build b))]
    [`(call ,f . ,e*) (App (build f) (map build e*))]))
