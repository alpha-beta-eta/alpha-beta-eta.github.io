#lang racket/base
;section 5.1: FFP, its meaning function, and the FFP machine
;<term> ::= <atom>
;        |  (seq <term> ...)               a sequence <x1, ..., xn>
;        |  (app <term> <term>)            an application (y : z)
;<atom> ::= <symbol>                       the name of a primitive
;        |  <positive integer>             a selector
;        |  (quote <obj>)                  a datum of the source language, not a pair
;        |  (pointer <box>)                a pointer into the external store
;        |  (kept <cell>)                  a bracket captured by a continuation
;<cell> ::= app | end-app | seq | end-seq | <atom>        the contents of an L-cell
;bottom is an exception, which ends the computation
(require racket/match racket/list "count.rkt")
(provide (all-defined-out))
(define (bottom message . arg*)
  (raise (exn:fail (apply format message arg*) (current-continuation-marks))))
;a table of primitives maps names to functions from the argument to the reduct
(define-syntax-rule (primitives table [name pattern result ...] ...)
  (for/fold ([t table])
            ([p (list (cons 'name
                            (match-lambda
                              [pattern result ...]
                              [z (bottom "~s cannot be applied to ~s" 'name z)])) ...)])
    (hash-set t (car p) (cdr p))))
;<b, x1, x2>; as in Scheme, everything but #f is true
(define (choose b x1 x2) (if (equal? b ''#f) x2 x1))
;the primitives of section 5.1.3
(define primitives:5.1
  (primitives (hasheq)
    [ID x x]
    [CONSTANT `(seq (seq CONSTANT ,x) ,y) x]
    [COMPOSE `(seq (seq COMPOSE ,f ,g) ,x) `(app ,f (app ,g ,x))]
    [CONSTRUCT `(seq (seq CONSTRUCT . ,f*) ,x) `(seq . ,(map (lambda (f) `(app ,f ,x)) f*))]
    [COND `(seq (seq COND ,f1 ,f2 ,f3) ,x) `(app (app COND1 (seq (app ,f1 ,x) ,f2 ,f3)) ,x)]
    [COND1 `(seq ,b ,f2 ,f3) (choose b f2 f3)]))
;one reduction of an application whose parts contain no applications
(define ((reduce table) y z)
  (match y
    [(? symbol?)
     ((hash-ref table y (lambda () (bottom "~s is not a primitive" y))) z)]
    [(? exact-positive-integer?)
     (match z
       [`(seq . ,x*) #:when (<= y (length x*)) (list-ref x* (- y 1))]
       [_ (bottom "~s cannot select from ~s" y z)])]
    ;metacomposition
    [`(seq ,y1 . ,_) `(app ,y1 (seq ,y ,z))]
    [_ (bottom "~s cannot be applied to ~s" y z)]))
;the meaning function of figure 5.4
(define (meaning table)
  (define R (reduce table))
  (define (mu x)
    (match x
      [`(seq . ,x*) `(seq . ,(map mu x*))]
      [`(app ,y ,z) (define y1 (mu y)) (define z1 (mu z)) (tick!) (mu (R y1 z1))]
      [_ x]))
  mu)

;strings of cells
(define (term->cells x [tail '()])
  (match x
    [`(seq . ,x*) (cons 'seq (foldr term->cells (cons 'end-seq tail) x*))]
    [`(app ,y ,z) (cons 'app (term->cells y (term->cells z (cons 'end-app tail))))]
    [_ (cons x tail)]))
;the term that starts at the beginning of cell*, and the rest
(define (parse-cells cell*)
  (define (terms cell* end)
    (if (eq? (car cell*) end)
        (values '() (cdr cell*))
        (let*-values ([(x cell*) (parse-cells cell*)] [(x* cell*) (terms cell* end)])
          (values (cons x x*) cell*))))
  (define (Bracket tag end)
    (let-values ([(x* rest) (terms (cdr cell*) end)]) (values (cons tag x*) rest)))
  (case (car cell*)
    [(seq) (Bracket 'seq 'end-seq)]
    [(app) (Bracket 'app 'end-app)]
    [(end-seq end-app) (error 'parse-cells "misplaced ~s" (car cell*))]
    [else (values (car cell*) (cdr cell*))]))
(define (cells->term cell*)
  (define-values (x rest) (parse-cells cell*))
  (unless (null? rest) (error 'cells->term "cells after the end of the term: ~s" rest))
  x)
;brackets are converted when a continuation captures them, so that they need not be balanced
(define (keep c)
  (match c
    [(or 'app 'end-app 'seq 'end-seq `(kept ,_)) `(kept ,c)]
    [_ c]))
(define (restore c) (match c [`(kept ,c) c] [_ c]))

;the FFP machine: the program is kept as a string of cells in the L-array
;partitioning: the innermost applications ((<first> <last> <function> <argument>) ...), from left to right
(define (partition-cells v)
  (define-values (open ra*)
    (for/fold ([open #f] [ra* '()]) ([c (in-vector v)] [i (in-naturals)])
      (case c
        [(app) (values i ra*)]
        [(end-app) (values #f (if open (cons (cons open i) ra*) ra*))]
        [else (values open ra*)])))
  (for/list ([ra (reverse ra*)])
    (match-define (cons i j) ra)
    (match-define `(app ,y ,z) (cells->term (for/list ([c (in-vector v i (+ j 1))]) c)))
    (list i j y z)))
;execution and storage management: every RA is replaced with its reduct
(define (replace-cells v ra* reduct*)
  (list->vector
   (let loop ([i 0] [ra* ra*] [reduct* reduct*])
     (define end (if (null? ra*) (vector-length v) (car (car ra*))))
     (define rest
       (if (null? ra*) '()
           (term->cells (car reduct*) (loop (+ (cadr (car ra*)) 1) (cdr ra*) (cdr reduct*)))))
     (for/foldr ([rest rest]) ([c (in-vector v i end)]) (cons c rest)))))
;CONTI and NUATE operate on the whole L-array instead of on their own RA
(define (whole? ra)
  (match ra [`(,_ ,_ ,(or 'CONTI 'NUATE) ,_) #t] [_ #f]))
(define (reduce-whole v ra)
  (match ra
    [`(,i ,j CONTI ,x)
     (define (Keep start end) (for/list ([c (in-vector v start end)]) (keep c)))
     (define k `(seq NUATE (seq . ,(Keep 0 i)) (seq . ,(Keep (+ j 1) (vector-length v)))))
     ;the argument is a sequence of arguments
     (replace-cells v (list ra) (list `(app ,x (seq ,k))))]
    [`(,_ ,_ NUATE (seq (seq NUATE (seq . ,left) (seq . ,right)) (seq ,x)))
     (list->vector (append (map restore left) (term->cells x (map restore right))))]
    [`(,_ ,_ ,y ,z) (bottom "~s cannot be applied to ~s" y z)]))
;machine : table <term> -> <term>
;if there is a CONTI or a NUATE, the leftmost one has a cycle of its own
;the RAs of a cycle share only the external store; its operations are simulated from left to right
(define ((machine table) x #:trace [trace void])
  (define R (reduce table))
  (let cycle ([v (list->vector (term->cells x))])
    (occupy! (vector-length v))
    (trace v)
    (define ra* (partition-cells v))
    (define whole (and (hash-has-key? table 'CALLCC) (findf whole? ra*)))
    (cond [(null? ra*) (cells->term (vector->list v))]
          [whole (tick!) (cycle! 1) (cycle (reduce-whole v whole))]
          [else
           (cycle! (length ra*))
           (cycle (replace-cells v ra*
                                 (for/list ([ra ra*]) (tick!) (R (caddr ra) (cadddr ra)))))])))
;the notation of the thesis
(define (print-cells v [out (current-output-port)])
  (for ([c (in-vector v)] [i (in-naturals)])
    (define last (and (> i 0) (vector-ref v (- i 1))))
    (unless (or (not last) (memq last '(app seq)) (memq c '(end-app end-seq))) (write-string " " out))
    (match c
      ['app (write-string "(" out)]
      ['end-app (write-string ")" out)]
      ['seq (write-string "<" out)]
      ['end-seq (write-string ">" out)]
      [`(kept ,_) (write-string (let loop ([c c])
                                  (match c
                                    [`(kept ,c) (string-append "'" (loop c))]
                                    ['app "("] ['end-app ")"] ['seq "<"] ['end-seq ">"])) out)]
      [`(pointer ,_) (write-string "#box" out)]
      [`(quote ,obj) (write obj out)]
      [_ (write c out)]))
  (newline out))
