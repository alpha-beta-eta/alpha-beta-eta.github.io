#lang racket/base
;the source language as a language of Racket: the syntactic extensions are macros of Racket,
;so that nothing is shared with the expander of core.rkt
;like the machines, it evaluates arguments from right to left and then the function
(require "model.rkt")
(provide run-native)
(module language racket/base
  (require (for-syntax racket/base))
  (provide (rename-out [App #%app] [Let let] [Let* let*] [Set! set!] [When when] [Unless unless])
           #%datum #%top #%top-interaction define lambda quote if begin and or cond else rec recur
           call/cc add1 sub1 zero? + - * = < cons car cdr pair? null? not eq?)
  (define-syntax (App stx)
    (syntax-case stx ()
      [(_ f x ...)
       (with-syntax ([(t ...) (generate-temporaries #'(x ...))])
         (with-syntax ([((t1 x1) ...) (reverse (syntax->list #'((t x) ...)))])
           #'(let* ([t1 x1] ...) (#%app f t ...))))]))
  (define-syntax-rule (Let ([x e] ...) b ...) (App (lambda (x ...) b ...) e ...))
  (define-syntax Let*
    (syntax-rules ()
      [(_ () b ...) (Let () b ...)]
      [(_ (c c1 ...) b ...) (Let (c) (Let* (c1 ...) b ...))]))
  ;the value of an assignment is the value assigned
  (define-syntax-rule (Set! x e) (let ([v e]) (set! x v) v))
  (define-syntax-rule (When t b ...) (if t (begin b ...) #f))
  (define-syntax-rule (Unless t b ...) (if t #f (begin b ...)))
  (define-syntax-rule (rec x e) (letrec ([x e]) x))
  (define-syntax-rule (recur f ([x e] ...) b ...)
    (App (letrec ([f (lambda (x ...) b ...)]) f) e ...)))
(require (only-in (submod "." language)))
(define-namespace-anchor anchor)
(define language `(submod ,(variable-reference->module-source (#%variable-reference)) language))
;the outcome of a program; there are no steps to count, so the bound is in seconds
(define (run-native form* #:seconds [seconds 10])
  (define namespace (make-base-empty-namespace))
  (namespace-attach-module (namespace-anchor->empty-namespace anchor) language namespace)
  (parameterize ([current-namespace namespace]) (namespace-require language))
  (define result #f)
  (define t
    (thread
     (lambda ()
       (set! result
             (with-handlers ([exn:fail? (lambda (e) `(error ,(exn-message e)))])
               `(value ,((data procedure?)
                         (for/last ([form form*]) (eval form namespace)))))))))
  (unless (sync/timeout seconds t) (kill-thread t))
  (or result `(timeout ,seconds)))
