#lang racket/base
;differential tests: the reference evaluator, the machine and the Racket backend, with and
;without the optimizer, have to agree on values and output
;usage: racket test.rkt [<number of random programs> [<seed>]]
(require racket/match racket/list rackunit "main.rkt")
(define fuel 200000)
(define (behaviors p)
  (define r (evaluate-program p #:fuel fuel))
  (cond
    ((eq? (car r) 'timeout) `((reference ,r)))
    (else
     (cons `(reference ,r)
           (append*
            (for/list ([o? '(#t #f)])
              (define u (compile-program p #:optimize? o?))
              (define-values (m k) (run u #:fuel (* 50 fuel)))
              `((machine ,o? ,m) (racket ,o? ,(racket-run u)))))))))
(define (agree? b*) (= 1 (length (remove-duplicates (map last b*)))))
(define (check p)
  (define b* (behaviors p))
  (unless (agree? b*) (fail (format "~s\n~s" p b*))))
;written by hand
(define program*
  '(((define (fact n) (if (= n 0) 1 (* n (fact (- n 1))))) (fact 20))
    ;the example of section 9
    ((define (ifact n) (labels ((f (lambda (m a) (if (= m 0) a (f (- m 1) (* m a)))))) (f n 1))) (ifact 20))
    ;an argument with an effect may not be moved into one branch
    ((define (g p) ((lambda (x) (if p x 0)) (print 1))) (list (g #t) (g #f)))
    ;assigned and captured
    ((define (counter) (let ((n 0)) (lambda () (set! n (+ n 1)) n)))
     (define a (counter)) (define b (counter)) (a) (a) (b) (list (a) (b)))
    ;mutual recursion, functions that escape
    ((define (h n) (labels ((e? (lambda (n) (if (= n 0) #t (o? (- n 1)))))
                            (o? (lambda (n) (if (= n 0) #f (e? (- n 1))))))
                     (list (e? n) (o? n) (map1 e? '(1 2 3)))))
     (define (map1 f l) (if (null? l) '() (cons (f (car l)) (map1 f (cdr l)))))
     (h 1001))
    ;a labelled function called from inside a closure
    ((define (k y) (labels ((f (lambda (x) (+ x y)))) (lambda (z) (f z)))) ((k 3) 4))
    ;labelled functions that build closures which contain them
    ((define (k y) (labels ((f (lambda (x) (if (= x 0) y (g (lambda () (f (- x 1)))))))
                            (g (lambda (t) (+ 1 (t)))))
                     (f 5)))
     (k 100))
    ;escapes, both ways
    ((define (find p l) (catch return (labels ((loop (lambda (l) (if (null? l) 'none
                                                                     (begin (if (p (car l)) (return (car l)) 0)
                                                                            (loop (cdr l)))))))
                                       (loop l))))
     (list (find (lambda (x) (> x 2)) '(1 2 3 4)) (find (lambda (x) (> x 9)) '(1 2))))
    ((define saved 0) (define n 0)
     (define (f) (let ((v (catch k (set! saved k) 0))) (print v) (set! n (+ n 1))
                   (if (< v 3) (saved (+ v 1)) (list v n))))
     (f))
    ;a loop variable captured by closures
    ((define (f n) (do ((i 0 (+ i 1)) (r '() (cons (lambda () i) r))) ((= i n) (map1 (lambda (g) (g)) r))))
     (define (map1 f l) (if (null? l) '() (cons (f (car l)) (map1 f (cdr l)))))
     (f 4))
    ;an assignment among the arguments
    ((define (f x) (labels ((g (lambda (a b n) (if (= n 0) (list a b x) (g b (set! x (+ x a)) (- n 1)))))) (g 1 2 6))) (f 1))
    ;what is read before a continuation is captured is not read again
    ((define s 0) (define n 0)
     (define (f y) ((lambda (x) (begin (catch k (set! s k)) (set-car! y 7) (set! n (+ n 1)) (if (< n 2) (s 0) x)))
                    (car y)))
     (f (list 1)))
    ;one pair, however often the procedure is called or the continuation entered
    ((define (f) (let ((p (cons 0 0))) (lambda () p))) (define g (f)) (eq? (g) (g)))
    ;an argument may not be moved past the arguments to its right
    ((define (f b) ((lambda (x y) (- y x)) b (set! b 7))) (f 1))
    ;primitives as values
    ((define (ap f x y) (f x y)) (list (ap + 1 2) (ap (if #t * -) 3 4) (ap cons 1 2)))
    ((define (ack m n) (cond ((= m 0) (+ n 1)) ((= n 0) (ack (- m 1) 1)) (else (ack (- m 1) (ack m (- n 1)))))) (ack 2 3))))
(for ([p program*]) (check p))
;random closed programs that always terminate unless they loop through a catch:
;functions are only bound to labels with a decreasing counter
(define (pick . l) (list-ref l (random (length l))))
(define (random-expr n v* f*)         ;numbers; v*: numeric variables, f*: (name . arity)
  (define (e [m (quotient n 2)]) (random-expr m v* f*))
  (define (var) (if (null? v*) (random 5) (list-ref v* (random (length v*)))))
  (define g (lambda () (string->symbol (format "~a~a" (pick 'x 'y 'z) (random 3)))))
  (if (< n 2)
      (pick (random 5) (var) (var))
      (case (random 21)
        ((0) (var))
        ((1 2) (list (pick '+ '- '*) (e) (e)))
        ((3 4) `(if (,(pick '< '= '>) ,(e) ,(e)) ,(e) ,(e)))
        ((5 6) (let ((x (g)) (y (g)))
               (if (eq? x y)
                   `(let ((,x ,(e))) ,(random-expr (- n 2) (cons x v*) (remove-fn f* x)))
                   `(let ((,x ,(e)) (,y ,(e)))
                      ,(random-expr (- n 2) (list* x y v*) (remove-fn (remove-fn f* x) y))))))
        ((7) (if (null? v*) (e) `(set! ,(var) ,(e))))
        ((8) `(print ,(e)))
        ((9) `(begin ,(e) ,(e)))
        ((10) (let ((f (pick 'f 'g 'h)) (x (g)))
                `(let ((,f (lambda (,x) ,(random-expr (quotient n 2) (cons x v*) (remove-fn f* x)))))
                   ,(random-expr (- n 2) v* (cons (cons f 1) (remove-fn f* f))))))
        ((11) (let ((f (pick 'f 'g 'h)) (x (g)))
                (define in (remove-fn (remove-fn f* f) x))
                `(labels ((,f (lambda (c ,x)
                                (if (< c 1) ,(random-expr (quotient n 3) (cons x v*) in)
                                    ,(random-expr (quotient n 2) (cons x v*) (cons (cons f 'c) in))))))
                   ,(random-expr (quotient n 2) v* (cons (cons f 2) (remove-fn f* f))))))
        ((12 13) (if (null? f*) (e)
                  (match (list-ref f* (random (length f*)))
                    [(cons f 1) `(,f ,(e))]
                    [(cons f 2) `(,f ,(random 4) ,(e))]
                    [(cons f 'c) `(,f (- c 1) ,(e))]
                    [(cons f 'k) `(,f ,(e))]
                    [(cons f 'p) `(cdr ,f)])))
        ((14) (let ((k (pick 'k 'j)))
                `(catch ,k ,(random-expr (- n 1) v* (cons (cons k 'k) (remove-fn f* k))))))
        ;pairs
        ((15) (let ((p (pick 'p 'q)))
                `(let ((,p (cons ,(e) ,(e)))) ,(random-expr (- n 2) v* (cons (cons p 'p) (remove-fn f* p))))))
        ((16) (let ((p (random-pair f*))) (if p `(,(pick 'car 'cdr) ,p) (e))))
        ((17) (let ((p (random-pair f*)))
                (if p `(,(pick 'set-car! 'set-cdr!) ,p ,(e)) (e))))
        ;a continuation that is entered again after it has been left, at most three times
        ((18) `(catch k (begin (set! saved k) ,(random-expr (- n 2) v* (cons (cons 'k 'k) (remove-fn f* 'k))))))
        ((19) `(if (< entered 3) (begin (set! entered (+ entered 1)) (saved ,(e))) ,(e)))
        ;closures as values
        ((20) (let ((x (g)))
                `(call-it (lambda (,x) ,(random-expr (- n 2) (cons x v*) (remove-fn f* x)))
                          ,(random-expr (quotient n 3) v* f*)))))))
(define (random-pair f*)
  (define p* (filter (lambda (p) (eq? (cdr p) 'p)) f*))
  (and (pair? p*) (car (list-ref p* (random (length p*))))))
(define (remove-fn f* x) (filter (lambda (p) (not (eq? (car p) x))) f*))
;c is only bound around the bodies where it is used, but inner labels rebind it
(define argv (current-command-line-arguments))
(define total (if (> (vector-length argv) 0) (string->number (vector-ref argv 0)) 1000))
(define seed (if (> (vector-length argv) 1) (string->number (vector-ref argv 1)) 1))
(random-seed seed)
(define timeouts 0)
(define larger 0)
(for ([i total])
  (define p `((define saved (lambda (x) x)) (define entered 0) (define kept (lambda (x) x))
              ;the closure is kept, and called by the next caller
              (define (call-it f x) ((lambda (g) (begin (set! kept f) (+ (f x) (g x)))) kept))
              (define (main a b) ,(random-expr (+ 4 (random 60)) '(a b) '())) (main 3 -2) (main 0 1)))
  (define b* (with-handlers ([exn:fail? (lambda (e) (eprintf "~a\n" (exn-message e)) `((a 1) (b 2)))]) (behaviors p)))
  (cond ((null? (cdr b*)) (set! timeouts (add1 timeouts)))
        ((not (agree? b*)) (write `(disagree ,p ,b*)) (newline) (exit 1))))
(write `(result (versions ,(version-info)) (hand-written ,(length program*)) (random ,total) (seed ,seed)
                (agreed ,(- total timeouts)) (timeout ,timeouts)))
(newline)
