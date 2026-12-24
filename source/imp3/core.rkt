#lang racket/base
;the source language and its expansion into the core language
;<program> ::= (<form> ... <exp>)
;<form> ::= (define <var> <exp>) | (define (<var> <var> ...) <exp> ...) | <exp>
;<core> ::= <var>                          a local variable
;        |  (global <var>)                 a defined variable or a primitive
;        |  (quote <obj>)
;        |  (lambda (<var> ...) <core>)
;        |  (if <core> <core> <core>)
;        |  (set! <var> <core>)
;        |  (call/cc <core>)
;        |  (<core> <core> ...)            application
(require racket/match racket/list)
(provide (all-defined-out))
;definitions : ((<var> <core>) ...)
(struct program (definitions body) #:transparent)
;a primitive takes a fixed number of arguments
(struct prim (name arity proc))
(define prims
  (for/hasheq ([p (list (prim 'add1 1 add1) (prim 'sub1 1 sub1) (prim 'zero? 1 zero?)
                        (prim '+ 2 +) (prim '- 2 -) (prim '* 2 *) (prim '= 2 =) (prim '< 2 <)
                        (prim 'cons 2 cons) (prim 'car 1 car) (prim 'cdr 1 cdr)
                        (prim 'pair? 1 pair?) (prim 'null? 1 null?) (prim 'not 1 not)
                        (prim 'eq? 2 eqv?))])
    (values (prim-name p) p)))
(define keyword*
  '(global quote lambda if set! call/cc define let let* rec recur begin and or when unless cond else))
(define (fresh name) (string->uninterned-symbol name))
;known: the defined variables, bound: the local variables
(define ((expand known) exp [bound '()])
  (define (E x) ((expand known) x bound))
  (define (Lam vars body*)
    (unless (and (andmap symbol? vars) (not (check-duplicates vars)))
      (error 'expand "bad formal parameters ~s" vars))
    (for ([v vars] #:when (memq v keyword*)) (error 'expand "~s is a keyword" v))
    `(lambda ,vars ,((expand known) `(begin . ,body*) (append vars bound))))
  (match exp
    [(? symbol? x)
     (cond [(memq x bound) x]
           [(or (memq x known) (hash-ref prims x #f)) `(global ,x)]
           [else (error 'expand "unbound variable ~s" x)])]
    [`(quote ,obj) `(quote ,obj)]
    [`(lambda ,vars ,b . ,b*) (Lam vars (cons b b*))]
    [`(if ,t ,c ,a) `(if ,(E t) ,(E c) ,(E a))]
    [`(set! ,x ,e)
     (unless (memq x bound) (error 'expand "set! of ~s, which is not a local variable" x))
     `(set! ,x ,(E e))]
    [`(call/cc ,e) `(call/cc ,(E e))]
    [`(begin ,e) (E e)]
    [`(begin ,e . ,e*) `(,(Lam (list (fresh "t")) `((begin . ,e*))) ,(E e))]
    [`(let ([,x* ,e*] ...) ,b . ,b*) `(,(Lam x* (cons b b*)) . ,(map E e*))]
    [`(let* () . ,b*) (E `(let () . ,b*))]
    [`(let* (,b . ,b*) . ,body) (E `(let (,b) (let* ,b* . ,body)))]
    ;the value of an assignment is the value assigned
    [`(rec ,x ,e) (E `(let ([,x '()]) (set! ,x ,e)))]
    ;the function is applied inside the scope of f, so that it need not outlive the frame of f
    [`(recur ,f ([,x* ,e*] ...) . ,body)
     (define t* (map (lambda (x) (fresh "t")) x*))
     (E `(let ,(map list t* e*)
           (let ([,f '()]) (set! ,f (lambda ,x* . ,body)) (,f . ,t*))))]
    [`(and) ''#t]
    [`(and ,e) (E e)]
    [`(and ,e . ,e*) (E `(if ,e (and . ,e*) '#f))]
    [`(or) ''#f]
    [`(or ,e) (E e)]
    [`(or ,e . ,e*) (let ([t (fresh "t")]) (E `(let ([,t ,e]) (if ,t ,t (or . ,e*)))))]
    [`(when ,t . ,e*) (E `(if ,t (begin . ,e*) '#f))]
    [`(unless ,t . ,e*) (E `(if ,t '#f (begin . ,e*)))]
    [`(cond [else . ,e*]) (E `(begin . ,e*))]
    [`(cond [,t . ,e*] . ,c*) (E `(if ,t (begin . ,e*) (cond . ,c*)))]
    [`(,f . ,e*)
     (when (memq f keyword*) (error 'expand "bad syntax ~s" exp))
     (cons (E f) (map E e*))]
    [(or (? number?) (? boolean?) (? string?)) `(quote ,exp)]
    [_ (error 'expand "bad syntax ~s" exp)]))
(define (parse form*)
  (define def*
    (for/list ([f (drop-right form* 1)])
      (match f
        [`(define (,x . ,vars) . ,body) `(,x (lambda ,vars . ,body))]
        [`(define ,(? symbol? x) ,e) (list x e)]
        [e (list (fresh "ignored") e)])))
  (define E (expand (map car def*)))
  (program (for/list ([d def*]) (list (car d) (E (cadr d)))) (E (last form*))))
;sets of variables, as lists
(define (set-member? x s) (and (memq x s) #t))
(define (set-cons x s) (if (memq x s) s (cons x s)))
(define (set-union s1 s2) (foldr set-cons s2 s1))
(define (set-minus s1 s2) (filter (lambda (x) (not (memq x s2))) s1))
(define (set-intersect s1 s2) (filter (lambda (x) (memq x s2)) s1))
(define (union* s*) (foldr set-union '() s*))
;the free variables of x, without those in b
(define (find-free x b)
  (match x
    [(? symbol?) (if (set-member? x b) '() (list x))]
    [`(global ,_) '()]
    [`(quote ,_) '()]
    [`(lambda ,vars ,body) (find-free body (set-union vars b))]
    [`(if . ,e*) (union* (map (lambda (e) (find-free e b)) e*))]
    [`(set! ,var ,e) (set-union (find-free var b) (find-free e b))]
    [`(call/cc ,e) (find-free e b)]
    [e* (union* (map (lambda (e) (find-free e b)) e*))]))
;the variables in v that are assigned in x
(define (find-sets x v)
  (match x
    [(? symbol?) '()]
    [`(global ,_) '()]
    [`(quote ,_) '()]
    [`(lambda ,vars ,body) (find-sets body (set-minus v vars))]
    [`(if . ,e*) (union* (map (lambda (e) (find-sets e v)) e*))]
    [`(set! ,var ,e) (set-union (if (set-member? var v) (list var) '()) (find-sets e v))]
    [`(call/cc ,e) (find-sets e v)]
    [e* (union* (map (lambda (e) (find-sets e v)) e*))]))
