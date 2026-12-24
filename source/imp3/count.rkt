#lang racket/base
;counters shared by all machines, and the bound on the number of steps
;the conventions are those that reproduce the figures of appendix A: a pair is two cells;
;what is not counted is the access to a global variable, and, in the display closure models,
;the allocation of a box (counted apart, in box-cells) and the reference through a box
(provide (all-defined-out))
(struct exn:timeout (steps))
(struct exn:space (cells))
(define fuel +inf.0)
(define space +inf.0) ;bound on the number of L-cells
(define steps 0)
(define start 0)      ;the value of steps when the counts were reset
(define cells 0)      ;heap cells allocated
(define box-cells 0)  ;heap cells allocated for boxes
(define refs 0)       ;memory references
(define peak 0)       ;largest stack pointer, or largest number of L-cells
(define cycles 0)     ;cycles of the FFP machine
(define parallel 0)   ;largest number of reductions in one cycle
(define (reset! #:fuel [n +inf.0] #:space [m +inf.0])
  (set! fuel n) (set! space m) (set! steps 0) (reset-counts!))
(define (reset-counts!)
  (set! cells 0) (set! box-cells 0) (set! refs 0) (set! peak 0) (set! cycles 0) (set! parallel 0) (set! start steps))
(define (tick!)
  (set! steps (+ steps 1))
  (when (> steps fuel) (raise (exn:timeout steps))))
(define (alloc! n) (set! cells (+ cells n)))
(define (ref! n) (set! refs (+ refs n)))
(define (peak! n) (when (> n peak) (set! peak n)))
(define (alloc-box!) (set! box-cells (+ box-cells 1)))
;a cycle of the FFP machine with n reductions
(define (cycle! n) (set! cycles (+ cycles 1)) (set! parallel (max parallel n)))
;the L-array has n cells
(define (occupy! n)
  (peak! n)
  (when (> n space) (raise (exn:space n))))
(define (steps-since-reset) (- steps start))
