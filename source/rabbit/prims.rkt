#lang racket/base
;the data primitives: the only knowledge the compiler has about them is this table
(provide (all-defined-out))
(require racket/list racket/mpair)
;side effects are bit sets
(define &cons 1)
(define &aset 2)
(define &setq 4)
(define &set-car 8)
(define &set-cdr 16)
(define &io 32)
(define &other 64)
(define &any 127)
;an allocation cannot affect anything
(define &any-aff (- &any &cons))
(define (within? a b) (zero? (bitwise-and a (bitwise-not b))))
(define (skippable? eff) (within? eff &cons))
;eff: effects caused; aff: effects it is affected by; fold?: may run at compile time
(struct prim-info (name proc eff aff fold?))
(define prim-eff prim-info-eff)
(define prim-aff prim-info-aff)
(define prim-table (make-hasheq))
(define (prim s) (hash-ref prim-table s #f))
(define (prim? s) (hash-has-key? prim-table s))
(define (def! eff aff fold? . x*)
  (let loop ([x* x*])
    (unless (null? x*)
      (hash-set! prim-table (car x*) (prim-info (car x*) (cadr x*) eff aff fold?))
      (loop (cddr x*)))))
(def! 0 0 #t
  '+ + '- - '* * '= = '< < '> > '<= <= '>= >= 'quotient quotient 'remainder remainder
  'eq? eqv? 'not not 'null? null? 'pair? mpair? 'number? number? 'symbol? symbol?
  'procedure? (lambda (x) (error 'procedure? "representation dependent")))
(hash-remove! prim-table 'procedure?)
(def! 0 &set-car #f 'car mcar)
(def! 0 &set-cdr #f 'cdr mcdr 'cddr (lambda (x) (mcdr (mcdr x))))
(def! 0 (+ &set-car &set-cdr) #f
  'cadr (lambda (x) (mcar (mcdr x))) 'caddr (lambda (x) (mcar (mcdr (mcdr x)))))
;a pair has an identity, so it matters how often an allocation is evaluated: it may not move
;into a procedure, or past the capture of a continuation, which has the effect &other
(def! &cons &other #f 'cons mcons 'list mlist)
(def! &set-car 0 #f 'set-car! (lambda (p x) (set-mcar! p x) x))
(def! &set-cdr 0 #f 'set-cdr! (lambda (p x) (set-mcdr! p x) x))
;output goes to a parameter, so that runs can be compared
(define output (make-parameter #f))
(define (print-out x)
  (define b (output))
  (when b (set-box! b (cons (datum x) (unbox b))))
  x)
(def! &io (+ &io &set-car &set-cdr) #f 'print print-out)
;quoted constants use mutable pairs; datum goes back
(define (constant v)
  (if (pair? v) (mcons (constant (car v)) (constant (cdr v))) v))
(define (datum v)
  (cond ((mpair? v) (cons (datum (mcar v)) (datum (mcdr v))))
        ((or (number? v) (symbol? v) (boolean? v) (null? v) (string? v)) v)
        (else '<procedure>)))
