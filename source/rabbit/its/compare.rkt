#lang racket/base
;the optimizer and the CPS conversion against the output of the original RABBIT,
;up to the names of bound variables
(require racket/match racket/list racket/runtime-path racket/pretty "../main.rkt")
(define-runtime-path original "original.sexp")
(define entry* (parameterize ([read-case-sensitive #f])
                 (call-with-input-file original
                   (lambda (i) (for/list ([e (in-port read i)]) e)))))
(define names #hasheq((null . null?) (block . begin)))
;MacLISP source -> ours
(define (source s)
  (match s
    ['nil ''()] ['t #t]
    [(? symbol?) (hash-ref names s s)]
    [`(quote ,_) s]
    [`(aset (quote ,x) ,e) `(set! ,x ,(source e))]
    [`(lambda ,x* . ,b) `(lambda ,x* . ,(map source b))]
    [`(labels ,d* ,b) `(labels ,(map (lambda (d) (list (car d) (source (cadr d)))) d*) ,(source b))]
    [(? pair?) (map source s)]
    [_ s]))
(define (const v) (case v ((nil #f ()) ''nil) ((t #t) ''t) (else `(quote ,v))))
;both sides are brought to one form, with bound variables numbered in order
(define ((canonical node) e)
  (define n 0)
  (define (extend r x*)
    (for/fold ([r r]) ([x (in-list x*)]) (set! n (add1 n)) (hash-set r x (string->symbol (format "v~a" n)))))
  (node e #hasheq() extend))
(define (name r x) (hash-ref r x (lambda () (hash-ref names x x))))
(define (direct e r extend)
  (let walk ([e e] [r r])
    (match e
      [(? symbol?) (name r e)]
      [`(quote ,v) (const v)]
      [`(lambda ,x* ,b) (define s (extend r (if (eq? x* 'nil) '() x*)))
                        `(lambda ,(map (lambda (x) (name s x)) (if (eq? x* 'nil) '() x*)) ,(walk b s))]
      [(or `(aset (quote ,x) ,b) `(set! ,x ,b)) `(set! ,(name r x) ,(walk b r))]
      [`(catch ,x ,b) (define s (extend r (list x))) `(catch ,(name s x) ,(walk b s))]
      [`(labels ,d* ,b) (define s (extend r (map car d*)))
                        `(labels ,(map (lambda (d) (list (name s (car d)) (walk (cadr d) s))) d*) ,(walk b s))]
      [`(if . ,e*) `(if . ,(map (lambda (e) (walk e r)) e*))]
      [(? pair?) (map (lambda (e) (walk e r)) e)])))
;the original gives a LAMBDA in operator position a continuation variable of its own, which is
;always bound to a variable or never used, and lets primitives take continuations
(define (theirs e r extend)
  (define (val e r)
    (match e
      [`(trivial ,e) (direct e r extend)]
      [`(clambda ,x* ,b) (define s (extend r x*)) `(proc ,(map (lambda (x) (name s x)) x*) ,(term b s))]
      [`(continuation (,x) ,b) (define s (extend r (list x))) `(cont (,(name s x)) ,(term b s))]
      [(? symbol?) (name r e)]))
  (define (term e r)
    (match e
      [`(return ,k ,v) `(return ,(val k r) ,(val v r))]
      [`(cif ,p ,c ,a) `(if ,(val p r) ,(term c r) ,(term a r))]
      [`(clabels ,d* ,b) (define s (extend r (map car d*)))
                         `(labels ,(map (lambda (d) (list (name s (car d)) (val (cadr d) s))) d*) ,(term b s))]
      [`((clambda (,k . ,x*) ,b) ,(? symbol? k1) . ,v*)
       (define s (extend (hash-set r k (name r k1)) x*))
       `(call (let ,(map (lambda (x) (name s x)) x*) ,(term b s)) . ,(map (lambda (v) (val v r)) v*))]
      [`((clambda ,x* ,b) . ,v*)
       (define s (extend r x*))
       `(call (let ,(map (lambda (x) (name s x)) x*) ,(term b s)) . ,(map (lambda (v) (val v r)) v*))]
      [`((trivial ,(? symbol? f)) ,k . ,v*)
       #:when (prim (hash-ref names f f))
       `(return ,(val k r) (,(hash-ref names f f) . ,(map (lambda (v) (val v r)) v*)))]
      [`(,f . ,v*) `(call ,(val f r) . ,(map (lambda (v) (val v r)) v*))]))
  (val e r))
(define (ours e r extend)
  (define (val e r)
    (match e
      [`(,(and kind (or 'proc 'cont 'let)) ,x* ,b)
       (define s (extend r x*)) `(,kind ,(map (lambda (x) (name s x)) x*) ,(term b s))]
      [_ (direct e r extend)]))
  (define (term e r)
    (match e
      [`(,(and mode (or 'return 'call)) . ,v*) `(,mode . ,(map (lambda (v) (val v r)) v*))]
      [`(if ,p ,c ,a) `(if ,(val p r) ,(term c r) ,(term a r))]
      [`(labels ,d* ,b) (define s (extend r (map car d*)))
                        `(labels ,(map (lambda (d) (list (name s (car d)) (val (cadr d) s))) d*) ,(term b s))]))
  (val e r))
(for ([e (in-list entry*)])
  (match-define `(,name ,s (opt ,o) (cps ,c)) e)
  (define mine (optimize (alphatize (source s))))
  (define (compare what a b)
    (cond ((equal? a b) (printf "~s\n" `(same ,name ,what)))
          (else (printf "~s\n" `(different ,name ,what)) (pretty-write `(original ,a)) (pretty-write `(ours ,b)))))
  (compare 'optimized ((canonical direct) o) ((canonical direct) (unparse mine)))
  (compare 'cps ((canonical theirs) c) ((canonical ours) (unparse-cps (cps mine)))))
