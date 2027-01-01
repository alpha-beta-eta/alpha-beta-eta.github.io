#lang reader "lang.rkt"
(require "blocks.rkt" "test.rkt")
;racket seeds.rkt <n>: the dialogue with the random seeds 1 ... n
;prints one line for each kind of answer that is not the book's: (<sentence> <times> <seed> <result>)
(module+ main
  (define n (match (current-command-line-arguments) ((vector x) (string->number x)) (_ 50)))
  (define seen (make-hash))
  (define same (make-hasheqv))
  (for ((i (in-range 1 (+ n 1))))
    (define r (parameterize ((seed i)) (run-dialogue)))
    (hash-update! same (count (lambda (x) (eq? (cdr x) 'same)) r) add1 0)
    (for ((x r) #:unless (eq? (cdr x) 'same))
      (hash-update! seen x (match-lambda ((list c s) (list (+ c 1) s))) (list 0 i))))
  (for ((p (sort (hash->list seen) (lambda (a b) (or (< (caar a) (caar b)) (and (= (caar a) (caar b)) (> (cadr a) (cadr b))))))))
    (printf "~s\n" (list (caar p) (cadr p) (caddr p) (cdar p))))
  (printf "~s\n" `(same-of-46 . ,(sort (hash->list same) > #:key car))))
