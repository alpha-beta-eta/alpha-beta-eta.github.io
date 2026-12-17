#lang racket
(provide thunk:iris-lecture-notes.html)
(require SMathML "iris_ln_defs.rkt"
         "iris_ln_p1.rkt" "iris_ln_p1b.rkt" "iris_ln_p2.rkt" "iris_ln_p3.rkt"
         "iris_ln_p4.rkt" "iris_ln_p5.rkt" "iris_ln_p6.rkt"
         "iris_ln_p7.rkt" "iris_ln_p8.rkt" "iris_ln_p9.rkt")
(define (thunk:iris-lecture-notes.html)
  (parameterize ([parameter:format-num format-num])
  (apply
   TnTmPrelude
   #:title "Iris讲义: 高阶并发分离逻辑"
   #:css "styles.css"
   (H1. "Iris讲义: 高阶并发分离逻辑")
   (append
    iris_ln_p1 iris_ln_p1b iris_ln_p2 iris_ln_p3
    iris_ln_p4 iris_ln_p5 iris_ln_p6
    iris_ln_p7 iris_ln_p8 iris_ln_p9))))
