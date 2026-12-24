#lang racket/base
;all models
(require "model.rkt" "meta.rkt" "heap.rkt" (prefix-in s: "stack.rkt") "string.rkt")
(provide models find-model)
(define models
  (list* meta heap-names heap
         s:downward s:stack-heap s:copying s:display s:boxes s:tail
         string-models))
;by name or by section
(define (find-model name)
  (or (for/first ([m models]
                  #:when (member name (list (symbol->string (model-name m)) (model-section m)))) m)
      (error 'find-model "unknown model ~a; the models are ~a" name (map model-name models))))
