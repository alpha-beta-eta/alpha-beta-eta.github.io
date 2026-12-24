#lang racket/base
;every stage of the compiler as readable text, for rabbit_explained.rkt
(provide show pretty)
(require racket/match racket/string racket/list
         "core.rkt" "expand.rkt" "optimize.rkt" "cps.rkt" "codegen.rkt")
;<stage> ::= source | optimized | cps | code
(define (show stage s #:optimize? [optimize? #t])
  (define namer (make-namer))
  (define e (alphatize s))
  (define (opt) (if optimize? (optimize e) e))
  (case stage
    ((source) (pretty (expr e namer)))
    ((optimized) (pretty (expr (opt) namer)))
    ((cps) (pretty (cps->datum (cps (opt)) namer)))
    ((code) (string-join (map block->string (generate (cps (opt)))) "\n"))
    (else (error 'show "unknown stage: ~s" stage))))
;variables keep their names; a number is added only to tell them apart
(define (make-namer)
  (define name* (make-hasheq))
  (define used (make-hash))
  (lambda (x)
    (hash-ref! name* x
               (lambda ()
                 (define s (format "~a" (var-name x)))
                 (define n (hash-ref used s 0))
                 (hash-set! used s (add1 n))
                 (string->symbol (if (zero? n) s (format "~a~a" s n)))))))
(define (datum v)
  (if (or (number? v) (boolean? v)) v `(quote ,v)))
(define (expr e name)
  (let walk ([e e])
    (match e
      [(const _ _ _ _ _ v) (datum v)]
      [(ref _ _ _ _ _ x) (name x)]
      [(gref _ _ _ _ _ s) s]
      [(lam _ _ _ _ _ x* b)
       (define y* (map name x*))
       `(lambda ,y* ,(walk b))]
      [(iff _ _ _ _ _ p c a) `(if ,(walk p) ,(walk c) ,(walk a))]
      [(setv _ _ _ _ _ x b) `(set! ,(name x) ,(walk b))]
      [(gset _ _ _ _ _ s b) `(set! ,s ,(walk b))]
      [(catch _ _ _ _ _ x b)
       (define y (name x))
       `(catch ,y ,(walk b))]
      [(labels _ _ _ _ _ x* f* b)
       (define y* (map name x*))
       `(labels ,(map list y* (map walk f*)) ,(walk b))]
      [(app _ _ _ _ _ f e*) (map walk (cons f e*))])))
(define (cps->datum v name)
  (define (val v)
    (match v
      [(clam kind x* t)
       (define y* (map name x*))
       `(,(if (eq? kind 'cont) 'cont 'lambda) ,y* ,(term t))]
      [_ (expr v name)]))
  (define (term t)
    (match t
      [(capp _ f v*) (map val (cons f v*))]
      [(cif p c a) `(if ,(val p) ,(term c) ,(term a))]
      [(clabels x* f* t)
       (define y* (map name x*))
       `(labels ,(map list y* (map val f*)) ,(term t))]))
  (val v))
;a layout that breaks lines early: an if or a lambda is on one line only if it is very short
(define (pretty s)
  (define (flat s) (format "~s" s))
  (define (branching? s)
    (and (pair? s)
         (or (memq (car s) '(if labels)) (ormap branching? (filter pair? s)))))
  (define (fits? s n) (and (<= (string-length (flat s)) n) (not (branching? s))))
  (define (procedure-form? s) (and (pair? s) (memq (car s) '(lambda cont)) #t))
  (define (newline+ n) (string-append "\n" (make-string n #\space)))
  (define (lines s* n) (string-join (map (lambda (s) (walk s n)) s*) (newline+ n)))
  ;n: the column where s begins
  (define (walk s n)
    (match s
      [(? (lambda (s) (not (pair? s)))) (flat s)]
      [`(quote ,_) (flat s)]
      [`(if . ,s*)
       (if (and (<= (string-length (flat s)) 20) (not (ormap branching? s*)))
           (flat s)
           (string-append "(if " (lines s* (+ n 4)) ")"))]
      [`(,(and head (or 'lambda 'cont 'catch)) ,x ,b)
       (if (fits? s 32)
           (flat s)
           (string-append (format "(~a ~s" head x) (newline+ (+ n 2)) (walk b (+ n 2)) ")"))]
      [`(labels ,c* ,b)
       (define m (+ n 9))
       (string-append
        "(labels ("
        (string-join
         (for/list ((c (in-list c*)))
           (define head (format "(~a " (car c)))
           (string-append head (walk (cadr c) (+ m (string-length head))) ")"))
         (newline+ m))
        ")" (newline+ (+ n 2)) (walk b (+ n 2)) ")")]
      [_ #:when (and (fits? s 40) (not (ormap procedure-form? s))) (flat s)]
      [`(,(? symbol? f)) (flat s)]
      [`(,(? symbol? f) . ,s*)
       (string-append (format "(~a " f) (lines s* (+ n 2 (string-length (symbol->string f)))) ")")]
      [_ (string-append "(" (lines s (+ n 1)) ")")]))
  (walk s 0))
;register code
(define (reg r) (if (eq? r 'env) "env" (format "r~a" r)))
(define (commas l) (string-join l ", "))
(define (E e)
  (match e
    [`(reg ,r) (reg r)]
    [`(env ,i) (format "env[~a]" i)]
    [`(quote ,v) (format "~s" (datum v))]
    [`(static ,l) (format "[~a]" l)]
    [`(global ,s) (format "~a" s)]
    [`(prim ,s . ,e*) (format "(~a)" (string-join (cons (symbol->string s) (map E e*))))]
    [`(if ,p ,c ,a) (format "(if ~a ~a ~a)" (E p) (E c) (E a))]
    [`(let ,b* ,e)
     (format "(let (~a) ~a)"
             (string-join
              (for/list ((b (in-list b*)))
                (format "[~a ~a]" (if (car b) (reg (car b)) "_") (E (cadr b)))))
             (E e))]
    [`(closure ,l . ,e*) (format "[~a: ~a]" l (commas (map E e*)))]
    [`(box ,e) (format "(box ~a)" (E e))]
    [`(unbox ,e) (format "(unbox ~a)" (E e))]
    [`(set-box! ,b ,e) (format "(set-box! ~a ~a)" (E b) (E e))]
    [`(set-reg! ,r ,e) (format "(set! ~a ~a)" (reg r) (E e))]
    [`(set-global! ,s ,e) (format "(set! ~a ~a)" s (E e))]))
(define (block->string b)
  (define (line n . x*) (string-append (make-string n #\space) (apply format x*) "\n"))
  (define (T t n)
    (match t
      [`(set ,b* ,t)
       (string-append
        (line n "~a := ~a"
              (commas (for/list ((b (in-list b*))) (if (car b) (reg (car b)) "_")))
              (commas (for/list ((b (in-list b*))) (E (cadr b)))))
        (T t n))]
      [`(fix ,c* ,t)
       (string-append
        (line n "~a := ~a"
              (commas (for/list ((c (in-list c*))) (reg (car c))))
              (commas (for/list ((c (in-list c*))) (E `(closure . ,(cdr c))))))
        (T t n))]
      [`(if ,p ,c ,a)
       (string-append (line n "if ~a" (E p)) (T c (+ n 4))
                      (line n "else") (T a (+ n 4)))]
      [`(goto ,l) (line n "goto ~a" l)]
      [`(call ,_) (line n "call env")]
      ['(return) (line n "return")]))
  (string-append (format "~a:\n" (block-label b)) (string-trim (T (block-code b) 4) "\n" #:left? #f)))
