#lang racket
(provide (all-defined-out)
         (all-from-out SMathML "sublog_deriv.rkt" "sublog_rules.rkt"))
(require (except-in SMathML match S state)
         (only-in "sublog_term.rkt" (S S-term) Mix binop relop sized-op fence gap wide-gap Oline)
         "sublog_deriv.rkt" "sublog_rules.rkt" "sublog_bib.rkt")
(provide Mix binop relop sized-op fence gap wide-gap Oline)
;every part requires only this file; names shadowed here hide the SMathML ones
;===== 1. formulas and derivations =====
;the notations are S-expressions: terms are described in sublog_term.rkt, rules and derivations in
;sublog_deriv.rkt, the shared rules are in sublog_rules.rkt
;(S <term>) is quasiquoted: (S (⊢ (ord Ω_L (: x (• A B)) Ω_R) (: (blue (ap •L x (dot y (dot z P)))) C)))
(define-syntax-rule (S x) (S-term `x))
;everywhere else terms are quoted; #f and mathml are left alone
(define (->math x) (S-term x))
;(MS <term>) is a displayed formula
(define-syntax-rule (MS x) (MB+ (S x)))
;(Rules d ...) one displayed row of derivations or formulas; (Rules* (list d ...) ...) several rows
(define (rule-row d*)
  (if (null? (cdr d*)) (Pf (car d*)) (side-by-side (map Pf d*) "3em")))
;displayed formulas made of derivations get some vertical room
(define (MB+ . x*) (keyword-apply MB '(#:attr*) '(((style "margin: 0.8em 0"))) x*))
(define (Rules . d*) (MB+ (rule-row d*)))
(define (Rules* . row*)
  (MB+ (keyword-apply Mtable '(#:attr*) '(((displaystyle "true") (rowspacing "1.2em")))
                     (map (lambda (d*) (Mtr (Mtd (rule-row d*)))) row*))))
;(Red '⟶_R d1 d2 ...) d1, then each further one on a new line after the arrow
(define (Red arrow d . d*)
  (MB+ (keyword-apply
       Mtable '(#:attr*)
       '(((displaystyle "true") (columnalign "left") (rowspacing "1.2em")))
       (Mtr (Mtd (Pf d)))
       (map (lambda (d) (Mtr (Mtd (side-by-side (list (->math arrow) (Pf d)) "1.5em")))) d*))))
;===== 2. tables of formulas =====
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
;(STab "right center left" (list '(cm M N) '::= '(alt x y) "文字") ...)
(define (STab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) (displaystyle "true") . ,attr*))
   (map (lambda (row)
          (apply Mtr (map (lambda (x) (if (equal? x "") (Mtd) (Mtd (->math x)))) row)))
        row*)))
(define (Lines . x*) (apply STab "left" (map list x*)))
;numbered inference steps: (Steps '(3 6) (list '(paren 1) '(edge a b) "给定") ...)
;a line is drawn after the rows whose (1-based) number is in the first argument
(define (Steps rule-after . row*)
  (define n (length row*))
  (MB+ (keyword-apply
       Mtable '(#:attr*)
       `(((columnalign "left") (columnspacing "1em")
          (rowlines ,(string-join
                      (for/list ([i (in-range 1 (max 2 n))]) (if (memv i rule-after) "solid" "none"))
                      " "))
          ,@(if (memv n rule-after) '((style "border-bottom: 3px double")) '())))
       (map (lambda (row)
              (apply Mtr (map (lambda (x) (if (equal? x "") (Mtd) (Mtd (->math x)))) row)))
            row*))))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Side . x*) (: $quad (apply Txt x*)))
(define (Ind k . x*)
  (apply : (Mspace #:attr* `((width ,(format "~aem" k)))) (map ->math x*)))
;===== 3. text structure =====
;all numbers are written by hand: lecture.number, e.g. Theorem 2 of lecture 3 is 3.2
(define ((make-numbered name class prefix) n)
  (lambda html*
    (keyword-apply
     Div '(#:attr*) `(((class ,class) (id ,(string-append prefix n))))
     (B name n ". ") html*)))
(define-syntax-rule (define-numbered* (id name class prefix) ...)
  (begin (define id (make-numbered name class prefix)) ...))
(define-numbered*
  (Definition "定义" "definition" "def-")
  (Theorem "定理" "theorem" "thm-")
  (Lemma "引理" "lemma" "lem-")
  (Corollary "推论" "corollary" "cor-"))
(define (hash-link prefix n . html*)
  (keyword-apply A '(#:attr*) `(((href ,(string-append "#" prefix n)))) html*))
(define entry-prefixes (hash "定义" "def-" "定理" "thm-" "引理" "lem-" "推论" "cor-"))
(define (ERef name n) (Span name (hash-link (hash-ref entry-prefixes name) n n)))
(define (FigRef n) (Span "图" (hash-link "fig-" n n)))
(define (LstRef n) (Span "清单" (hash-link "lst-" n n)))
;(SecRef "3") 第3讲, (SecRef "3.1") 第3.1节, (SecRef "3.2.1") 第3.2.1小节
(define (sec-word n)
  (case (length (string-split n ".")) ((1) "讲") ((2) "节") (else "小节")))
(define (SecRef n) (Span "第" (hash-link "sec-" n n) (sec-word n)))
(define ((Heading H) n . html*)
  (keyword-apply H '(#:attr*) `(((id ,(string-append "sec-" n))))
                 (format "第~a~a " n (sec-word n)) html*))
(define Ch (Heading H2))
(define Sec (Heading H3))
(define SSec (Heading H4))
(define (Meta author date) (P author ", " date "."))
(define (Hd . html*) (apply H5 html*))
(define (Fn . html*) (apply Span `("{原注: " ,@html* "}")))
(define (Center . html*)
  (keyword-apply Div '(#:attr*) '(((style "text-align: center"))) html*))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (Row . x*) (apply Tr (map Td x*)))
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...) (CTable (Tr (Td x) ...) ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
;((Fig "3.1" "标题") content ...), ((Lst "8.1" "标题") (Cd "...")): box with a caption below
(define (((make-fig word prefix) n . caption*) . html*)
  (Div #:attr* `((id ,(string-append prefix n)) (style "margin: 1em 0"))
       (keyword-apply
        Div '(#:attr*) '(((style "border: 1px solid; padding: 0.5em; overflow-x: auto"))) html*)
       (apply Center (B word n ": ") caption*)))
(define Fig (make-fig "图" "fig-"))
(define Lst (make-fig "清单" "lst-"))
;code: < > & are escaped here, write them literally
(define (esc str)
  (string-replace (string-replace str "&" "&amp;") "<" "&lt;"))
(define (Cd str) (CodeB (esc str)))
(define (C str) (Code (esc str)))
;the system names in small capitals
(define (sc a b) (Span a (Span #:attr* '((style "font-size: 80%")) b)))
(define MPass (sc "MP" "ASS"))
;===== 4. citations =====
(define (bib-entry key)
  (or (assoc key bib) (error 'bib-entry "unknown key ~s" key)))
;(Ct "girard87") prints Girard [1987]; (Cp "girard87" "gentzen35") prints [Girard, 1987; Gentzen, 1935]
(define (Ct key)
  (define e (bib-entry key))
  (Span (cadr e) " [" (hash-link "bib-" key (caddr e)) "]"))
(define (Cp . key*)
  (apply Span
         `("[" ,@(add-between
                  (map (lambda (key)
                         (define e (bib-entry key))
                         (hash-link "bib-" key (cadr e) ", " (caddr e)))
                       key*)
                  "; ")
               "]")))
(define (Bibliography)
  (apply Ul
         (map (lambda (e)
                (keyword-apply
                 Li '(#:attr*) `(((id ,(string-append "bib-" (car e)))))
                 (map (lambda (x)
                        (match x
                          (`(i ,s) (I s))
                          (`(url ,s) (Href s s))
                          (_ x)))
                      (cdddr e))))
              bib)))
;===== 5. svg =====
(define (diagram width height . svg*)
  (keyword-apply
   Svg '(#:attr*)
   `(((width ,(n2s width)) (height ,(n2s height)) (stroke "black")
      (style "display: block; margin: auto;")))
   (Defs arrow-head)
   svg*))
;math or text placed at (x, y), centred by default
(define (:math x y #:anchor [anchor "middle"] #:w [w 60] #:h [h 24] #:color [color #f] . x*)
  (define x0 (case anchor (("start") x) (("end") (- x w)) (else (- x (/ w 2)))))
  (define justify (case anchor (("start") "flex-start") (("end") "flex-end") (else "center")))
  `(foreignObject ((x ,(n2s x0)) (y ,(n2s (- y (/ h 2)))) (width ,(n2s w)) (height ,(n2s h)))
                  (div ((style ,(string-append
                                 "display: flex; align-items: center; height: 100%; white-space: nowrap; justify-content: "
                                 justify
                                 (if color (string-append "; color: " color) ""))))
                       . ,(map ->math x*))))
(define (:seg x1 y1 x2 y2 #:arrow? [arrow? #f] #:dashed? [dashed? #f])
  `(line ((x1 ,(n2s x1)) (y1 ,(n2s y1)) (x2 ,(n2s x2)) (y2 ,(n2s y2))
          ,@(if arrow? '((marker-end "url(#arrow-head)")) '())
          ,@(if dashed? '((stroke-dasharray "4 3")) '()))))
(define (:circ x y #:r [r 12] #:bold? [bold? #f])
  `(circle ((cx ,(n2s x)) (cy ,(n2s y)) (r ,(n2s r)) (fill "white")
            ,@(if bold? '((stroke "blue") (stroke-width "2")) '()))))
(define (:rect x y w h #:dashed? [dashed? #f])
  `(rect ((x ,(n2s x)) (y ,(n2s y)) (width ,(n2s w)) (height ,(n2s h)) (fill "white")
          ,@(if dashed? '((stroke-dasharray "3 2")) '()))))
(define (:path d #:arrow? [arrow? #f] #:dashed? [dashed? #f])
  `(path ((d ,d) (fill "none")
          ,@(if arrow? '((marker-end "url(#arrow-head)")) '())
          ,@(if dashed? '((stroke-dasharray "4 3")) '()))))
