#lang racket
(provide (all-defined-out)
         (all-from-out SMathML "dlp_diagrams.rkt"))
(require (except-in SMathML match)
         "dlp_diagrams.rkt")
;every part requires only this file
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (Row . x*) (apply Tr (map Td x*)))
(define (HRow . x*) (apply Tr (map (lambda (x) (Td (B x))) x*)))
(define (slug str) (string-replace (string-downcase str) " " "-"))
(define (Cite key)
  (Span "[" (Href (string-append "#bib-" (slug key)) key) "]"))
(define (Bib key . html*)
  (Li #:attr* `((id ,(string-append "bib-" (slug key)))) "[" key "] " (apply Span html*)))
;code, with the special characters escaped
(define (escape str)
  (string-replace (string-replace str "&" "&amp;") "<" "&lt;"))
(define (C str) (Code (escape str)))
;(C* "A" "B" "C") is the codes separated by commas
(define (C* . str*) (apply Span (add-between (map C str*) ", ")))
(define (Cb str) (CodeB (escape (string-trim str "\n"))))
;like Cb, but the comments are lined up
(define (Cc str)
  (define line* (string-split (string-trim str "\n") "\n" #:trim? #f))
  (define (parse line)
    (match (regexp-match #rx"^(.*?) *(;.*)$" line)
      ((list _ code comment) (cons code comment))
      (_ (cons line #f))))
  (define pair* (map parse line*))
  (define width
    (apply max (map (lambda (p) (if (cdr p) (string-length (car p)) 0)) pair*)))
  (Cb (string-join
       (map (lambda (p)
              (if (cdr p) (string-append (~a (car p) #:min-width (+ width 2)) (cdr p)) (car p)))
            pair*)
       "\n")))
;a figure with a caption
(define (Fig svg . caption*)
  (Div #:attr* '((style "margin: 1em 0"))
       svg
       (if (null? caption*)
           ""
           (keyword-apply Div '(#:attr*) '(((style "text-align: center"))) caption*))))
(define (Dl* . x*) (apply Ul x*))
