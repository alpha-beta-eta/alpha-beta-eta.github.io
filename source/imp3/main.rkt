#lang racket/base
;racket main.rkt models
;racket main.rkt run <model or all> <file>
;racket main.rkt code <model> <file>        the code of the last expression
;racket main.rkt trace <model> <file>       the L-array at the beginning of every cycle
(require racket/match racket/pretty racket/port
         "core.rkt" "count.rkt" "model.rkt" "models.rkt" "ffp.rkt" "string.rkt")
(define (load file) (parse (call-with-input-file file (lambda (in) (port->list read in)))))
(match (current-command-line-arguments)
  [(vector "models")
   (for ([m models]) (writeln (list (model-name m) (model-section m) (model-features m))))]
  [(vector "run" name file)
   (define p (load file))
   (for ([m (if (equal? name "all") models (list (find-model name)))])
     (writeln (list (model-name m) (run m p #:fuel 10000000 #:space 200000))))]
  [(vector "code" name file)
   ;the name of a global variable stands for its location
   (pretty-write ((model-compile (find-model name)) (program-body (load file)) values))]
  [(vector "trace" name file)
   (define m (find-model name))
   (unless (memq m string-models) (error 'trace "~a is not a string-based model" name))
   (define p (load file))
   (define global (globals m))
   (reset! #:fuel 1000 #:space 200000)
   (for ([d (program-definitions p)])
     (set-box! (global (car d)) ((model-evaluate m) (cadr d) global)))
   (writeln `(value ,((model-decode m)
                      ((machine (string-table m)) (string-start m (program-body p) global)
                                                  #:trace print-cells))))]
  [_ (raise-user-error "usage: racket main.rkt models | run <model or all> <file> | code <model> <file> | trace <model> <file>")])
