#lang racket
(provide (all-defined-out))
(require SMathML)
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (Row . x*) (apply Tr (map Td x*)))
(define (Tt . html*)
  (keyword-apply Span '(#:attr*) '(((style "font-family: Iosevka"))) html*))
(define (Nt s . sub*)
  (if (null? sub*)
      (I s)
      (Span (I s) (apply Sub sub*))))
(define (Alt . html*) (apply Span html*))
(define (Rule lhs alt . alt*)
  (cons (Row (if (string? lhs) (Nt lhs) lhs) "&#x27F6;" alt)
        (map (lambda (a) (Row "" "|" a)) alt*)))
(define (Grammar . rule*)
  (apply CTable (apply append rule*)))
(define (P523Head n date)
  (P "R. Kent Dybvig和Andy Keep (Indiana University). "
     "原文为Indiana University的编译器课程P523 (2009年春季) 的"
     (Q (format "Assignment ~a" n)) "讲义, 写于" date ". "
     (LINK "返回作业索引" "p523.html") "."))
