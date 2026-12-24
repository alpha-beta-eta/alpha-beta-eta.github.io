#lang racket/base
;racket test.rkt [<count> [<seed>]]
;examples of the thesis, programs with known values, and random programs,
;on every model that supports them, compared with the meta-circular interpreter
(require racket/match racket/list
         "core.rkt" "count.rkt" "model.rkt" "meta.rkt" "models.rkt" "ffp.rkt" "string.rkt" "figA.rkt"
         "native.rkt")
(define failures 0)
(define (check what got want)
  (unless (equal? got want)
    (set! failures (+ failures 1))
    (printf "FAIL ~s\n  got  ~s\n  want ~s\n" what got want)))

;section 5.1.3
(define (ffp-check x want)
  (define (Outcome f)
    (reset! #:fuel 1000)
    (with-handlers ([exn:fail? (lambda (e) 'bottom)]) (f x)))
  (check `(meaning ,x) (Outcome (meaning primitives:5.1)) want)
  (check `(machine ,x) (Outcome (machine primitives:5.1)) want))
(define abc '(seq 'a 'b 'c))
(for-each
 ffp-check
 `((app ID ,abc)
   (app 2 ,abc)
   (app 4 ,abc)
   (app (seq CONSTANT 'a) 'b)
   (app (seq CONSTANT 'a) (app 4 ,abc))
   (app (seq COMPOSE 2 1) (seq (seq 'a 'b) 'c))
   (app (seq COMPOSE 2 1) (seq (seq CONSTANT 'a) 'b))
   (app (seq CONSTRUCT 3 2 1) ,abc)
   (app (seq COND 1 2 3) (seq '#t 'a 'b))
   (app (seq COND 1 2 3) (seq '#f 'a 'b)))
 '((seq 'a 'b 'c) 'b bottom 'a bottom 'b 'a (seq 'c 'b 'a) 'a 'b))
(define (balanced x) (check 'round-trip (cells->term (term->cells x)) x))

;does the core expression contain (<name> ...)?
(define (mentions? name x)
  (match x
    [`(quote ,_) #f]
    [`(lambda ,_ ,body) (mentions? name body)]
    [(cons a d) (or (eq? a name) (ormap (lambda (x) (mentions? name x)) x))]
    [_ #f]))
(define (program-uses? name p)
  (ormap (lambda (x) (mentions? name x)) (cons (program-body p) (map cadr (program-definitions p)))))
(define (program-map f p)
  (program (for/list ([d (program-definitions p)]) (list (car d) (f (cadr d)))) (f (program-body p))))
;name the operands one after the other, from right to left, so that the order of effects does not
;depend on the machine; chapter 6 leaves the control over parallelism to the programmer
(define (sequential x)
  (match x
    [(or (? symbol?) `(global ,_) `(quote ,_)) x]
    [`(lambda ,vars ,body) `(lambda ,vars ,(sequential body))]
    [`(,(and tag (or 'if 'call/cc)) . ,x*) `(,tag . ,(map sequential x*))]
    [`(set! ,var ,x) `(set! ,var ,(sequential x))]
    [_
     (define x* (map sequential x))
     (define (constant? x) (match x [`(,(or 'quote 'global 'lambda) . ,_) #t] [_ #f]))
     (define (simple? x) (or (symbol? x) (constant? x)))
     (if (or (andmap simple? x*) (<= (count (lambda (x) (not (constant? x))) x*) 1))
         x*
         (let ([t* (map (lambda (x) (if (constant? x) x (fresh "t"))) x*)])
           (for/fold ([c t*]) ([x x*] [t t*] #:unless (constant? x)) `((lambda (,t) ,c) ,x))))]))

(define tally (make-hash))
(define (count! . key) (hash-update! tally key add1 0))
;an error is the same as any other error
(define (summary o) (if (eq? (car o) 'error) 'error o))
(define (exhausted? o) (memq (car o) '(timeout space)))
;run the program on all models that support it; returns the outcome of the reference
(define (compare form* #:fuel [fuel 5000])
  (define p (parse form*))
  (define ref (run meta p #:fuel fuel))
  (cond
    [(exhausted? ref) (count! 'reference (car ref))]
    [else
     (count! 'reference (car ref))
     ;Racket itself, which does not share the expander with the models
     (count! 'native 'compared)
     (check (list 'native form*) (summary (run-native form*)) (summary ref))
     (define used
       (filter values (list (and (program-uses? 'set! p) 'set!) (and (program-uses? 'call/cc p) 'call/cc))))
     (define down
       (cons (run block-structured p #:fuel fuel)
             (run block-structured (program-map sequential p) #:fuel (* 4 fuel))))
     (for ([m models]
           #:unless (eq? m meta)
           #:when (andmap (lambda (f) (supports? m f)) used)
           #:when (or (supports? m 'closures) (equal? (summary (car down)) (summary ref))))
       (define q (if (and (supports? m 'parallel) (pair? used)) (program-map sequential p) p))
       (define o (run m q #:fuel (* 40 fuel) #:space 20000))
       (cond [(exhausted? o) (count! (model-name m) (car o))]
             [else
              (count! (model-name m) 'compared)
              (check (list (model-name m) form*) (summary o) (summary ref))])
       ;the meaning function, for which there are no continuations
       (when (and (supports? m 'parallel) (not (supports? m 'call/cc)) (not (exhausted? o)))
         (define mu (meaning (string-table m)))
         (define m* (struct-copy model m [evaluate (lambda (x global) (mu (string-start m x global)))]))
         (define o* (run m* q #:fuel (* 40 fuel)))
         (cond [(exhausted? o*) (count! 'meaning (car o*))]
               [else (count! 'meaning 'compared)
                     (check (list 'meaning (model-name m) form*) (summary o*) (summary ref))])))])
  ref)

;programs with known values
(define program*
  '([5 ((define (add x y) (if (zero? y) x (add (add1 x) (sub1 y)))) (add 2 3))]
    [(3 . 4) ((((lambda (x) (lambda (y) (cons x y))) 3) 4))]
    ;the examples of section 4.4.2
    [7 ((((lambda (x y) (lambda (f) (f x y))) 3 4) (lambda (a b) (+ a b))))]
    [120 ((recur fact ([n 5]) (if (zero? n) 1 (* n (fact (sub1 n))))))]
    [120 (((rec fact (lambda (n) (if (zero? n) 1 (* n (fact (sub1 n)))))) 5))]
    ;a functional that is passed down (section 4.1.3)
    [16 ((define (twice f x) (f (f x))) (let ([n 3]) (twice (lambda (x) (+ x (* 2 n))) (+ n 1))))]
    [3 ((let ([x 1]) (let ([f (lambda () x)]) (set! x 3) (f))))]
    [(1 2 3) ((define count
               (let ([n 0]) (lambda () (set! n (add1 n)))))
              (let* ([a (count)] [b (count)] [c (count)]) (cons a (cons b (cons c '())))))]
    ;a continuation that is created in the tail position of a function with arguments (section 4.6)
    [5 (((lambda (x) (call/cc (lambda (k) (k x)))) 5))]
    [6 (((lambda (x y z) (call/cc (lambda (k) (+ 1 (k (+ x (+ y z))))))) 1 2 3))]
    [11 ((add1 ((lambda (x y) (call/cc (lambda (k) x))) 10 20)))]
    ;and in a position that is not a tail position
    [15 ((+ 10 (call/cc (lambda (k) (* 100 (k 5))))))]
    ;an exit from a recursion, as in section 4.7.5
    [error-found
     ((define (sum l quit)
        (cond [(null? l) 0]
              [(eq? (car l) 'x) (quit 'error-found)]
              [else (+ (car l) (sum (cdr l) quit))]))
      (call/cc (lambda (quit) (sum '(1 2 x 3) quit))))]
    ;a continuation that is entered three times, after its creator has returned
    [(3 . 3) ((let ([n 0])
                (let ([k (call/cc (lambda (k) k))])
                  (set! n (add1 n))
                  (if (< n 3) (k k) (cons n n)))))]
    ;a continuation that is captured by another one, and survives its application
    [6 ((+ 1 (call/cc (lambda (a) (+ 10 (begin (call/cc (lambda (b) (b 0))) (a 5)))))))]
    ;the assignments made after the creation of a continuation are not undone (section 5.5.2)
    [1 ((let* ([x 0] [r (call/cc (lambda (k) (cons k 0)))])
          (if (zero? x) (begin (set! x 1) ((car r) (cons (car r) 1))) x)))]
    ;a parameter hides an assigned variable with the same name
    [(1 . 2) ((let ([x 0]) (set! x 1) (cons x ((lambda (x) x) 2))))]
    [procedure ((lambda (x) x))]
    ;the syntactic extensions
    [(1 . 2) ((let ([x 1] [y 2]) (let ([x y] [y x]) (cons y x))))]
    [(2 . 2) ((let ([x 1] [y 2]) (let* ([x y] [y x]) (cons y x))))]
    [((#t . 3) . (#f . 2)) ((cons (cons (and) (and 1 2 3)) (cons (or) (or #f 2 (car 1)))))]
    [(#f . 1) ((cons (and 1 #f (car 1)) (or 1 (car 1))))]
    [(#f . (2 . (#f . 4)))
     ((cons (when #f 1) (cons (when #t 1 2) (cons (unless #t 3) (unless #f 3 4)))))]
    [c ((cond [#f 'a] [(eq? 1 2) 'b] [else 'x 'c]))]
    [b ((cond [#f 'a] [(eq? 1 1) 'b] [else (car 1)]))]
    ;the arguments of recur are outside the scope of its function
    [4 ((define (f x) (+ x 1)) (recur f ([x (f 3)]) x))]
    [3 ((recur f ([f 3]) f))]
    ;the variables that the expander introduces do not capture those of the program
    [(1 2 3) ((let ([x 1] [y 2] [t 3])
                (cons (or #f x) (cons (or #f y) (cons (begin 0 (or #f t)) '())))))]
    ;a parameter hides a primitive and a defined variable
    [(5 . 6) ((define (g x) 0) ((lambda (car g) (cons car (g 5))) 5 (lambda (x) (add1 x))))]
    ;the arguments are evaluated from right to left
    [(1 . 2) ((let ([n 0]) (let ([a (set! n (add1 n))] [b (set! n (* n 2))]) (cons a (add1 a)))))]
    [a ('a)]))
(for ([p program*])
  (match-define (list want form*) p)
  (check form* (compare form*) `(value ,want)))
(for ([f figure*]) (check (car f) (compare (cadr f) #:fuel 100000) '(value 89)))
(check 'fib!-printed (compare fib!-printed #:fuel 100000) '(value 89))
(for ([form* '(((car 1)) ((add1 'a)) ((1 2)))]) (check form* (summary (compare form*)) 'error))
;the features that a model lacks are refused
(for* ([m models] [x '((set! ((let ([x 1]) (set! x 2)))) (call/cc ((call/cc (lambda (k) 1)))))])
  (check (list (model-name m) (car x)) (car (run m (parse (cadr x)))) (if (supports? m (car x)) 'value 'error)))
;tail calls need no space
(define (loop n)
  (parse `((define (loop n) (if (zero? n) 'done (loop (sub1 n)))) (loop ,n))))
(for ([m models] #:when (memq (model-name m) '(stack-heap display boxes tail string trim string-boxes string-conti)))
  (define (Peak n) (check (list (model-name m) 'loop) (run m (loop n)) '(value done)) peak)
  (check (list (model-name m) 'constant-space) (= (Peak 10) (Peak 500)) (supports? m 'tail)))
;the code of the string-based models can be stored in the L-array and read back
(for* ([m string-models] [d (cons '(let ([x 1]) (lambda (y) (cons x '(1 b "c" ())))) '((add1 2)))])
  (balanced (string-start m (program-body (parse (list d))) (globals m))))
;the figures of appendix A
(define exceptions '((fib! tail refs 19794)))  ;19793 in the thesis
(for* ([f figure*] [q '((heap 2) (tail 3))])
  (run (find-model (symbol->string (car q))) (parse (cadr f)))
  (define want (list-ref f (cadr q)))
  (define (Expect what n) (cond [(assoc (list (car f) (car q) what) (map (lambda (x) (list (take x 3) (last x))) exceptions)) => cadr] [else n]))
  (check (list (car f) (car q) 'cells) cells (Expect 'cells (car want)))
  (check (list (car f) (car q) 'refs) refs (Expect 'refs (cadr want))))

;random programs
;<type> ::= int | bool | pair | (-> (<type> ...) <type>);  a pair consists of two integers
;env : ((<var> <type>) ...)
(define (pick . x*) (list-ref x* (random (length x*))))
(define (random-type n)
  (if (or (= n 0) (< (random) 0.6)) (pick 'int 'int 'bool 'pair)
      `(-> ,(for/list ([_ (random 3)]) (random-type (- n 1))) ,(random-type (- n 1)))))
(define (random-program features)
  (define (Has f) (memq f features))
  ;the visible variables whose type satisfies ok?
  (define (Visible env ok?)
    (filter (lambda (b) (and (ok? (cadr b)) (eq? b (assq (car b) env)))) env))
  (define (Atom type env)
    (define b* (Visible env (lambda (t) (equal? t type))))
    (cond [(and (pair? b*) (< (random) 0.8)) (car (apply pick b*))]
          [else
           (match type
             ['int (random 5)]
             ['bool (pick #t #f)]
             ['pair `(quote ,(cons (random 5) (random 5)))]
             [`(-> ,t* ,t) (Lambda t* t env 0)])]))
  (define (Lambda t* t env n)
    (define x* (take (shuffle '(x y z f g)) (length t*)))
    `(lambda ,x* ,(E t (append (map list x* t*) env) n)))
  (define (E type env n)
    (define m (- n 1))
    (define (Let)
      (define x (pick 'x 'y 'z 'f 'g))
      (define t (random-type 2))
      (define y (pick 'x 'y 'z 'f 'g))
      (define u (random-type 1))
      (if (< (random) 0.3)
          (let ([env1 (cons (list x t) env)])
            `(let* ([,x ,(E t env m)] [,y ,(E u env1 m)]) ,(E type (cons (list y u) env1) m)))
          (Let1 x t)))
    (define (Let1 x t)
      `(let ([,x ,(E t env m)]) ,(E type (cons (list x t) env) m)))
    (define (Call)
      (define b* (Visible env (match-lambda [`(-> ,_ ,t) (equal? t type)] [_ #f])))
      (if (null? b*)
          (let ([t* (for/list ([_ (random 3)]) (random-type 1))])
            `(,(E `(-> ,t* ,type) env m) . ,(map (lambda (t) (E t env m)) t*)))
          (let ([b (apply pick b*)])
            `(,(car b) . ,(map (lambda (t) (E t env m)) (cadr (cadr b)))))))
    (define (Assign)
      (define b* (Visible env (lambda (t) #t)))
      (define same* (Visible env (lambda (t) (equal? t type))))
      (cond [(and (pair? same*) (< (random) 0.4)) `(set! ,(car (apply pick same*)) ,(E type env m))]
            [(null? b*) (Let)]
            [else (let ([b (apply pick b*)])
                    `(begin (set! ,(car b) ,(E (cadr b) env m)) ,(E type env m)))]))
    (define (Callcc)
      (define k (pick 'f 'g))
      `(call/cc (lambda (,k) ,(E type (cons (list k `(-> (,type) ,(random-type 1))) env) m))))
    (define (Special)
      (match type
        ['int (pick `(+ ,(E 'int env m) ,(E 'int env m)) `(add1 ,(E 'int env m))
                    `(,(pick 'car 'cdr) ,(E 'pair env m))
                    `(times ,(random 4) ,(E 'int env m) ,(E '(-> (int) int) env m)))]
        ['bool (pick `(,(pick '= '<) ,(E 'int env m) ,(E 'int env m))
                     `(,(pick 'and 'or) . ,(for/list ([_ (random 4)]) (E 'bool env m))))]
        ['pair `(cons ,(E 'int env m) ,(E 'int env m))]
        [`(-> ,t* ,t) (Lambda t* t env m)]))
    (define (Recur)
      (define body
        `(if (zero? y) x
             (f (sub1 y) ,(E type (list* `(x ,type) '(y int) (filter (lambda (b) (not (eq? (car b) 'f))) env)) m))))
      (pick `(recur f ([y ,(random 4)] [x ,(E type env m)]) ,body)
            `((rec f (lambda (y x) ,body)) ,(random 4) ,(E type env m))))
    (define (Conditional)
      (pick `(if ,(E 'bool env m) ,(E type env m) ,(E type env m))
            `(cond [,(E 'bool env m) ,(E type env m)] [,(E 'bool env m) ,(E type env m)]
                   [else ,(E type env m)])
            `(begin (,(pick 'when 'unless) ,(E 'bool env m) ,(E (random-type 1) env m))
                    ,(E type env m))))
    (if (<= n 0)
        (Atom type env)
        ((apply pick `(,Special ,Special ,Let ,Call ,Call
                       ,Conditional
                       ,(lambda () (Atom type env))
                       ,@(if (Has 'set!) (list Assign Assign Recur) '())
                       ,@(if (Has 'call/cc) (list Callcc Callcc) '()))))))
  `((define (times n x f) (if (zero? n) x (times (sub1 n) (f x) f)))
    ,(E (random-type 1) '() 6)))
(define args (current-command-line-arguments))
(define (argument i default) (if (< i (vector-length args)) (string->number (vector-ref args i)) default))
(define n (argument 0 500))
(define seed (argument 1 1))
(random-seed seed)
(for ([i n])
  (compare (random-program (list-ref '(() (set!) (call/cc) (set! call/cc)) (modulo i 4)))))
(for ([p (sort (hash->list tally) string<? #:key (lambda (p) (format "~s" p)))])
  (writeln (append (car p) (list (cdr p)))))
(writeln `(result (racket ,(version)) (random ,n) (seed ,seed) (failures ,failures)))
(exit (if (= failures 0) 0 1))
