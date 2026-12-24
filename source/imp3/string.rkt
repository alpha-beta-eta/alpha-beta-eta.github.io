#lang racket/base
;sections 5.2 to 5.5: the string-based models
;string (section 5.2), trim (section 5.3), string-boxes (section 5.4), string-conti (section 5.5)
;an expression becomes a term that is applied to the environment, a sequence of values
;the value of a procedure is (seq CLOSURE ...), (seq PRIM <name>) or (seq NUATE <seq> <seq>),
;the value of a pair is (seq PAIR <term> <term>), and that of any other object is (quote <obj>)
(require racket/match racket/list "core.rkt" "count.rkt" "model.rkt" "ffp.rkt")
(provide string trim string-boxes string-conti string-models
         string-table string-start)
(define (encode obj)
  (if (pair? obj) `(seq PAIR ,(encode (car obj)) ,(encode (cdr obj))) `(quote ,obj)))
(define (decode x)
  (match x
    [`(quote ,obj) obj]
    [`(seq PAIR ,a ,d) (cons (decode a) (decode d))]
    [`(seq ,(or 'CLOSURE 'PRIM 'NUATE) . ,_) 'procedure]))
;the primitives of the source language
(define (delta name arg*)
  (match (cons name arg*)
    [`(cons ,a ,d) `(seq PAIR ,a ,d)]
    [`(car (seq PAIR ,a ,_)) a]
    [`(cdr (seq PAIR ,_ ,d)) d]
    [`(pair? ,x) (match x [`(seq PAIR . ,_) ''#t] [_ ''#f])]
    [_
     (match-define (prim _ arity proc) (hash-ref prims name))
     (unless (= arity (length arg*)) (bottom "~s: wrong number of arguments" name))
     `(quote ,(apply proc (map (lambda (x) (match x [`(quote ,obj) obj] [_ x])) arg*)))]))
(define (Apply x*) (lambda (e) (map (lambda (x) `(app ,x ,e)) x*)))
;section 5.2
(define primitives:5.2
  (primitives (hasheq)
    [ID x x]
    [CONSTANT `(seq (seq CONSTANT ,x) ,e) x]
    [CLOSE `(seq (seq CLOSE ,x (seq . ,s*)) ,e) `(seq CLOSURE ,x (seq . ,((Apply s*) e)))]
    [CLOSURE `(seq (seq CLOSURE ,x (seq . ,x*)) (seq . ,y*)) `(app ,x (seq ,@x* . ,y*))]
    [TEST `(seq (seq TEST ,x1 ,x2 ,x3) ,e) `(app (app TEST1 (seq ,x1 ,x2 (app ,x3 ,e))) ,e)]
    [TEST1 `(seq ,x1 ,x2 ,b) (choose b x1 x2)]
    [APPLY `(seq (seq APPLY ,f (seq . ,x*)) ,e) `(app (app ,f ,e) (seq . ,((Apply x*) e)))]
    ;not in the thesis: global variables and the primitives of the source language
    [GLOBAL `(seq (seq GLOBAL (pointer ,b)) ,e) (unbox b)]
    [PRIM `(seq (seq PRIM ,name) (seq . ,x*)) (delta name x*)]))
;section 5.3
(define primitives:5.3
  (primitives primitives:5.2
    [TRIM `(seq (seq TRIM ,x (seq . ,s*)) ,e) `(app ,x (seq . ,((Apply s*) e)))]
    [CLOSE `(seq (seq CLOSE ,x) ,e) `(seq CLOSURE ,x ,e)]))
;section 5.4
(define primitives:5.4
  (primitives primitives:5.3
    [CLOSE `(seq (seq CLOSE ,x ,b) ,e) `(seq CLOSURE ,x ,e ,b)]
    [CLOSURE `(seq (seq CLOSURE ,x (seq . ,x*) (seq . ,b*)) (seq . ,y*))
             #:when (= (length b*) (length y*))
             `(app ,x (seq ,@x* . ,(map (lambda (b y) `(app ,b ,y)) b* y*)))]
    [BOX x (alloc-box!) `(pointer ,(box x))]
    [UNBOX `(seq (pointer ,b)) (unbox b)]
    [SETBOX `(seq (seq SETBOX ,s ,x) ,e) `(app SETBOX1 (seq (app ,s ,e) (app ,x ,e)))]
    [SETBOX1 `(seq (pointer ,b) ,x) (set-box! b x) x]))
;section 5.5; CONTI and NUATE are part of the machine
(define primitives:5.5
  (primitives primitives:5.4
    [CALLCC `(seq (seq CALLCC ,x) ,e) `(app CONTI (app ,x ,e))]))

(define (select x e) (+ (index-of e x) 1))
(define (select* x* e) `(seq . ,(map (lambda (x) (select x e)) x*)))
(define (compile:5.2 x global)
  (let compile ([x x] [e '()])
    (match x
      [(? symbol?) (select x e)]
      [`(global ,x) `(seq GLOBAL (pointer ,(global x)))]
      [`(quote ,obj) `(seq CONSTANT ,(encode obj))]
      [`(lambda ,vars ,body)
       (define free (find-free body vars))
       `(seq CLOSE ,(compile body (append free vars)) ,(select* free e))]
      [`(if ,test ,then ,else)
       `(seq TEST ,(compile then e) ,(compile else e) ,(compile test e))]
      [`(,(or 'set! 'call/cc) . ,_) (unsupported 'compile x)]
      [`(,f . ,e*) `(seq APPLY ,(compile f e) (seq . ,(map (lambda (x) (compile x e)) e*)))])))
(define ((compile:trim features) x global)
  ;e: the variables of the environment, s: those that are assigned
  (let compile ([x x] [e '()] [s '()])
    (define free (find-free x '()))
    (define sfree (set-intersect s free))
    (define (C x) (compile x free sfree))
    `(seq TRIM
          ,(match x
             [(? symbol?) (if (set-member? x s) 'UNBOX 1)]
             [`(global ,x) `(seq GLOBAL (pointer ,(global x)))]
             [`(quote ,obj) `(seq CONSTANT ,(encode obj))]
             [`(lambda ,vars ,body)
              (define sets (find-sets body vars))
              (define c (compile body (append free vars) (set-union sets sfree)))
              (if (memq 'set! features)
                  `(seq CLOSE ,c (seq . ,(map (lambda (x) (if (set-member? x sets) 'BOX 'ID)) vars)))
                  `(seq CLOSE ,c))]
             [`(if ,test ,then ,else) `(seq TEST ,(C then) ,(C else) ,(C test))]
             [`(set! ,var ,x) #:when (memq 'set! features) `(seq SETBOX ,(select var free) ,(C x))]
             [`(call/cc ,x) #:when (memq 'call/cc features) `(seq CALLCC ,(C x))]
             [`(,(or 'set! 'call/cc) . ,_) (unsupported 'compile x)]
             [`(,f . ,e*) `(seq APPLY ,(C f) (seq . ,(map C e*)))])
          ,(select* free e))))
(define (make name section features table compile)
  (define M (machine table))
  (model name section features compile
         (lambda (x global) (M `(app ,(compile x global) (seq))))
         (lambda (p) `(seq PRIM ,(prim-name p)))
         decode))
(define string (make 'string "5.2" '(closures tail parallel) primitives:5.2 compile:5.2))
(define trim (make 'trim "5.3" '(closures tail parallel) primitives:5.3 (compile:trim '())))
(define string-boxes
  (make 'string-boxes "5.4" '(set! closures tail parallel) primitives:5.4 (compile:trim '(set!))))
(define string-conti
  (make 'string-conti "5.5" '(set! call/cc closures tail parallel)
        primitives:5.5 (compile:trim '(set! call/cc))))
(define string-models (list string trim string-boxes string-conti))
;for traces and for the comparison with the meaning function
(define (string-table m)
  (case (model-name m)
    [(string) primitives:5.2] [(trim) primitives:5.3]
    [(string-boxes) primitives:5.4] [(string-conti) primitives:5.5]))
(define (string-start m x global) `(app ,((model-compile m) x global) (seq)))
