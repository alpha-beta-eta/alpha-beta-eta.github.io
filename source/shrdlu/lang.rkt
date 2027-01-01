#lang racket
;racket in which #BLOCK and #1 are symbols (a # before a capital letter or a digit)
;used as #lang reader "lang.rkt"
(provide (rename-out (read-module read) (read-module-syntax read-syntax)))
(define (hash-sign char in src line col pos)
  (define next (peek-char in))
  (cond ((and (char? next) (or (char-upper-case? next) (char-numeric? next)))
         (define name
           (let iter ((r '()))
             (define c (peek-char in))
             (if (or (eof-object? c) (char-whitespace? c) (memv c (string->list "()[]{}\"';,`")))
                 (list->string (reverse r))
                 (begin (read-char in) (iter (cons c r))))))
         (datum->syntax #f (string->symbol (string-append "#" name))
                        (list src line col pos (+ 1 (string-length name)))))
        (else (read-syntax/recursive src in #\# #f))))
(define table (make-readtable #f #\# 'non-terminating-macro hash-sign))
(define (read-module in) (syntax->datum (read-module-syntax #f in)))
(define (read-module-syntax src in)
  (parameterize ((current-readtable table))
    (define body (let iter ((r '())) (define x (read-syntax src in)) (if (eof-object? x) (reverse r) (iter (cons x r)))))
    (datum->syntax #f `(module ,(string->symbol (if (path? src) (path->string (path-replace-extension (file-name-from-path src) "")) "program")) racket
                         (#%module-begin . ,body)))))
