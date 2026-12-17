#lang racket
(provide thunk:iris-lecture-notes.html)
(require SMathML "iris_ln_defs.rkt"
         "iris_ln_p1.rkt" "iris_ln_p1b.rkt" "iris_ln_p2.rkt" "iris_ln_p3.rkt"
         "iris_ln_p4.rkt" "iris_ln_p5.rkt" "iris_ln_p6.rkt"
         "iris_ln_p7.rkt" "iris_ln_p8.rkt" "iris_ln_p9.rkt")
;Chrome ignores columnalign on mtable/mtd (MathML Core), so it centres every
;cell and left-aligned listings come out ragged. Copy each cell's alignment
;into a text-align style, which every browser honours.
(define (attr*? x)
  (and (list? x)
       (andmap (lambda (a) (and (pair? a) (symbol? (car a)))) x)))
(define (attr-ref attr* name)
  (cond ((assq name attr*) => cadr) (else #f)))
(define (add-text-align attr* align)
  (define style (attr-ref attr* 'style))
  (define new (format "text-align: ~a;~a" align (if style (string-append " " style) "")))
  (cons (list 'style new)
        (filter (lambda (a) (not (eq? (car a) 'style))) attr*)))
(define (nth-align aligns i)
  (if (< i (length aligns)) (list-ref aligns i) (last aligns)))
(define (element? x)
  (and (pair? x) (symbol? (car x)) (pair? (cdr x)) (attr*? (cadr x))))
(define (align-cells x [aligns #f])
  (cond
    [(element? x)
     (define tag (car x))
     (define attr* (cadr x))
     (define kid* (cddr x))
     (define own (attr-ref attr* 'columnalign))
     (case tag
       ((mtable)
        (define as (if own (string-split own) #f))
        (list* tag attr* (map (lambda (k) (align-cells k as)) kid*)))
       ((mtr mlabeledtr)
        (define as (if own (string-split own) aligns))
        (list* tag attr*
               (let loop ((kid* kid*) (i 0))
                 (cond ((null? kid*) '())
                       ((and (pair? (car kid*)) (eq? (caar kid*) 'mtd))
                        (cons (align-td (car kid*) (and as (nth-align as i)))
                              (loop (cdr kid*) (+ i 1))))
                       (else (cons (align-cells (car kid*)) (loop (cdr kid*) i)))))))
       (else
        (list* tag attr* (map align-cells kid*))))]
    [else x]))
(define (align-td td align)
  (cond
    [(element? td)
     (define attr* (cadr td))
     (define kid* (cddr td))
     (define a (or (attr-ref attr* 'columnalign) align))
     (list* 'mtd
            (if (and a (not (equal? a "center"))) (add-text-align attr* a) attr*)
            (map align-cells kid*))]
    [else (align-cells td)]))
(define (thunk:iris-lecture-notes.html)
  (parameterize ([parameter:format-num format-num])
  (align-cells
   (apply
    TnTmPrelude
    #:title "Iris讲义: 高阶并发分离逻辑"
    #:css "styles.css"
    (H1. "Iris讲义: 高阶并发分离逻辑")
    (append
     iris_ln_p1 iris_ln_p1b iris_ln_p2 iris_ln_p3
     iris_ln_p4 iris_ln_p5 iris_ln_p6
     iris_ln_p7 iris_ln_p8 iris_ln_p9)))))
