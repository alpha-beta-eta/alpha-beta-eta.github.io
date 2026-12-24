#lang racket/base
;section 2.5: a meta-circular interpreter, the reference for the other models
;<env> ::= (<rib> ...);  <rib> ::= (<vars> . <vals>), where <vals> is made of mutable pairs
(require racket/match racket/mpair "core.rkt" "count.rkt" "model.rkt")
(provide meta block-structured)
;live: the ribs of the calls that have not returned yet, without regard to tail calls
;a function takes the arguments and the live ribs of its caller
(define ((exec downward?) exp env live global)
  (let exec ([exp exp] [env env] [live live])
    (tick!)
    (define (X e) (exec e env live))
    (match exp
      [(? symbol?) (mcar (lookup exp env))]
      [`(global ,x) (unbox (global x))]
      [`(quote ,obj) obj]
      [`(lambda ,vars ,body)
       (lambda (vals live)
         (when (and downward? (pair? env) (not (memq (car env) live)))
           (error 'exec "the creator of the function has returned"))
         (define rib (cons vars vals))
         (exec body (cons rib env) (cons rib live)))]
      [`(if ,test ,then ,else) (if (X test) (X then) (X else))]
      [`(set! ,var ,val)
       (define v (X val))
       (set-mcar! (lookup var env) v)
       v]
      [`(call/cc ,e)
       (call/cc (lambda (k) ((X e) (mlist (lambda (vals live) (k (mcar vals)))) live)))]
      ;the arguments from right to left and then the function, like the machines
      [`(,f . ,e*)
       (define vals (foldr (lambda (e vals) (let ([v (X e)]) (mcons v vals))) '() e*))
       ((X f) vals live)])))
(define (lookup var env)
  (let nxtrib ([e env])
    (let nxtelt ([vars (caar e)] [vals (cdar e)])
      (cond [(null? vars) (nxtrib (cdr e))]
            [(eq? (car vars) var) vals]
            [else (nxtelt (cdr vars) (mcdr vals))]))))
(define (make name downward?)
  (model name "2.5" '(set! call/cc closures tail)
         (lambda (x global) x)
         (lambda (x global)
           (call-with-continuation-prompt (lambda () ((exec downward?) x '() '() global))))
         (lambda (p) (lambda (vals live) (apply (prim-proc p) (mlist->list vals))))
         (data procedure?)))
(define meta (make 'meta #f))
;the application of a function whose creator has returned is an error;
;these are the programs that sections 4.1 and 4.3 can run
(define block-structured (make 'block-structured #t))
