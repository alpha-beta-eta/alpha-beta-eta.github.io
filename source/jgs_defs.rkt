#lang racket
(provide (all-defined-out)
         (all-from-out SMathML))
(require SMathML)
;every part requires only this file; names shadowed here hide the SMathML ones
;the file is modelled on jcc_defs.rkt
;entries carry the book's own numbers, so that parts do not depend on each other:
;((Definition "2.1.1") ...) has id def-2.1.1, and (ERef "定义" "2.1.1") links to it
(define (make-numbered name class prefix)
  (lambda (n)
    (lambda html*
      (keyword-apply
       Div '(#:attr*) `(((class ,class) (id ,(string-append prefix n))))
       (B name n ". ") html*))))
(define-syntax-rule (define-numbered* (id name class prefix) ...)
  (begin
    (define id (make-numbered name class prefix))
    ...))
(define-numbered*
  (Definition "定义" "definition" "def-")
  (Theorem "定理" "theorem" "thm-")
  (Lemma "引理" "lemma" "lem-")
  (Proposition "命题" "proposition" "prop-")
  (Corollary "推论" "corollary" "cor-")
  (Example "例子" "example" "eg-")
  (Construction "构造" "definition" "con-")
  (Remark "评注" "remark" "rem-")
  (Ex "练习" "exercise" "ex-"))
(define (hash-link prefix n . html*)
  (keyword-apply A '(#:attr*) `(((href ,(string-append "#" prefix n)))) html*))
(define entry-prefixes
  (hash "定义" "def-" "定理" "thm-" "引理" "lem-" "命题" "prop-"
        "推论" "cor-" "例子" "eg-" "构造" "con-" "评注" "rem-"))
(define (ERef name n) (Span name (hash-link (hash-ref entry-prefixes name) n n)))
(define (ExRef n) (Span "练习" (hash-link "ex-" n n)))
(define (FigRef n) (Span "图" (hash-link "fig-" n n)))
(define (EqRef n) (Span "(" (hash-link "eq-" n n) ")"))
;(SecRef "3") 第3章, (SecRef "3.1") 第3.1节, (SecRef "3.1.2") 第3.1.2小节, (SecRef "A") 附录A
(define (SecRef n)
  (define k (length (string-split n ".")))
  (define link (hash-link "sec-" n n))
  (cond ((equal? n "A") (Span "附录" link))
        ((= k 1) (Span "第" link "章"))
        ((= k 2) (Span "第" link "节"))
        (else (Span "第" link "小节"))))
;unnumbered run-in heading
(define (Hd . html*) (apply H5 html*))
;(Fn "...") is a footnote, printed inline as {原注: ...}
(define (Fn . html*) (apply Span `("{原注: " ,@html* "}")))
;(Cites 97 164) prints [97, 164]; an item may also be (list 97 "第3章")
(define (Cites . n*)
  (apply Span
         `("["
           ,@(add-between
              (map (lambda (n)
                     (if (pair? n)
                         (Span (hash-link "bib-" (~a (car n)) (~a (car n))) ", " (cadr n))
                         (hash-link "bib-" (~a n) (~a n))))
                   n*)
              ", ")
           "]")))
;chapter headings with the book's numbers
(define (Heading H)
  (lambda (n . html*)
    (define k (length (string-split n ".")))
    (keyword-apply
     H '(#:attr*) `(((id ,(string-append "sec-" n))))
     (cond ((equal? n "A") "附录A ")
           ((= k 1) (format "第~a章 " n))
           ((= k 2) (format "第~a节 " n))
           (else (format "第~a小节 " n)))
     html*)))
(define Ch (Heading H2))
(define Sec (Heading H3))
(define SSec (Heading H4))
;(PartH "I" "编程语言的基本概念")
(define (PartH n . html*)
  (keyword-apply H2 '(#:attr*) `(((id ,(string-append "part-" n))))
                 (format "第~a部分 " n) html*))
;html helpers
(define (Center . html*)
  (keyword-apply Div '(#:attr*) '(((style "text-align: center"))) html*))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (Row . x*) (apply Tr (map Td x*)))
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (CTable
      (Tr (Td x) ...)
      ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
;((Fig "3.1" "标题" ...) content ...): content in a box, caption below
(define ((Fig n . caption*) . html*)
  (Div #:attr* `((id ,(string-append "fig-" n)) (style "margin: 1em 0"))
       (keyword-apply
        Div '(#:attr*) '(((style "border: 1px solid; padding: 0.5em; overflow-x: auto"))) html*)
       (apply Center (B "图" n ": ") caption*)))
;numbered display equations
(define (MBN n . exp*)
  (Div #:attr* `((id ,(string-append "eq-" n)))
       (apply MBL (format "(~a)" n) exp*)))
;math layout helpers
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Lines . x*)
  (apply Tab "left" (map list x*)))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Side . x*) (: $quad (apply Txt x*)))
(define (Ind k . x*)
  (apply : (Mspace #:attr* `((width ,(format "~aem" k)))) x*))
(define split2 (&split 2))
(define split4 (&split 4))
(define split8 (&split 8))
(define split16 (&split 16))
;(Calc (list lhs rhs just) (list #f rhs just) ...); just may be omitted, #f, a string or math
(define (Calc #:rel [rel $=] . row*)
  (apply Tab #:attr* '((columnspacing "0.3em 0.3em 2em")) "right center left left"
         (map (lambda (r)
                (define j (if (null? (cddr r)) #f (caddr r)))
                (list (or (car r) "") rel (cadr r)
                      (cond ((not j) "") ((string? j) (Txt j)) (else j))))
              row*)))
;(Rule label premise ... conclusion), label may be #f
(define (Rule label . j*)
  (let-values (((p* c) (split-at-right j* 1)))
    (define body
      (if (null? p*)
          (car c)
          (~ #:attr* '((displaystyle "true"))
             (apply split16 p*)
             (car c))))
    (if label
        (: body (Mspace #:attr* '((width "0.4em"))) label)
        body)))
;fonts
(define (It s) (Mi s #:attr* '((mathvariant "italic"))))
(define (Rm s) (Mi s #:attr* '((mathvariant "normal"))))
(define (Bf s) (Mi s #:attr* '((mathvariant "bold"))))
(define (Tt s) (Mi s #:attr* '((mathvariant "monospace"))))
;typewriter metavariables and program fragments inside mathematics: :p :X :L ...
(define-syntax-rule (define-tt* (id str) ...)
  (begin
    (define id (Tt str))
    ...))
(define-tt*
  (:a "a") (:b "b") (:c "c") (:d "d") (:e "e") (:f "f") (:g "g") (:h "h") (:i "i")
  (:j "j") (:k "k") (:l "l") (:m "m") (:n "n") (:o "o") (:p "p") (:q "q") (:r "r")
  (:s "s") (:t "t") (:u "u") (:v "v") (:w "w") (:x "x") (:y "y") (:z "z")
  (:A "A") (:B "B") (:C "C") (:D "D") (:E "E") (:F "F") (:G "G") (:H "H") (:I "I")
  (:J "J") (:K "K") (:L "L") (:M "M") (:N "N") (:O "O") (:P "P") (:Q "Q") (:R "R")
  (:S "S") (:T "T") (:U "U") (:V "V") (:W "W") (:X "X") (:Y "Y") (:Z "Z")
  (:0 "0") (:1 "1")
  (:2 "2") (:3 "3") (:4 "4") (:5 "5")
  (:in "in") (:in1 "in1") (:in2 "in2") (:out "out") (:pp "pp") (:vs "vs") (:div "div")
  (:p1 "p1") (:p2 "p2") (:s0 "s0") (:d0 "d0") (:te "te") (:op "op") (:lift "lift") (:fix "fix")
  (:nil "nil") (:true "true") (:false "false")
  (:cons "cons") (:car "car") (:cdr "cdr") (:hd "hd") (:tl "tl") (:quote "quote")
  (:let "let") (:while "while") (:do "do") (:read "read") (:write "write")
  (:if "if") (:then "then") (:else "else") (:goto "goto") (:return "return") (:call "call")
  (:mix "mix") (:int "int") (:sint "sint") (:spec "spec") (:cogen "cogen") (:comp "comp")
  (:compiler "compiler") (:source "source") (:target "target"))
;$bull is an operator in SMathML; here it is a placeholder argument
(define $bull (Mi "&bull;"))
(define $ell (Mi "&ell;"))
(define $ell^ (Msup $ell $prime))
(define $ell^^ (Msup $ell (Mo "&Prime;")))
(define $EE (Mi "&Escr;"))
(define $simeq (Mo "&simeq;"))
(define $ni (Mo "&ni;"))
(define $cdot (Mo "&middot;"))
(define $preceq (Mo "&preceq;"))
(define $->* (Msup $-> (Mo "*")))
(define-infix*
  (&simeq $simeq)
  (&ni $ni)
  (&cdot $cdot)
  (&preceq $preceq)
  (&->* $->*))
;(DDb) is D with bottom, likewise NNb
(define $DDb (Msub $DD $bottom))
(define $NNb (Msub $NN $bottom))
;meaning brackets: (den p) or (den p L); apply it with app
(define den
  (case-lambda
    ((p) (&db0 p))
    ((p L) (Msub (&db0 p) L))))
;(Run :mix :L :int :source) prints [[mix]]_L [int, source]; L may be #f
(define (Run p L . in*)
  ((&split 1) (if L (den p L) (den p))
          (bra0 (apply &cm in*))))
;(Run1 :p :L :d) prints [[p]]_L d, without list brackets
(define (Run1 p L . in*)
  (apply (&split 1) (if L (den p L) (den p)) in*))
;the pair (d.e), and lists (a b c) with spaces
(define pair-dot (Mo "." #:attr* '((mathvariant "monospace") (lspace "0") (rspace "0"))))
(define (Pair a d) (par0 (: a pair-dot d)))
(define (Lst . x*) (par0 (apply (&split 4) x*)))
;the running time of p in language L on d: (app (Time :p :L) :d); (Time :p) without language
(define $time (It "time"))
(define Time
  (case-lambda
    ((p) (Msub $time p))
    ((p L) (Msubsup $time p L))))
;underlined and overlined
(define (Uline x) (Menclose #:attr* '((notation "bottom")) x))
(define (Oline x) (Mover x (Mo "&oline;" #:attr* '((stretchy "true")))))
;two-level terms: (UTt "if") is an underlined typewriter word, $ulam an underlined lambda, $u@ an underlined @
(define (UTt s) (Uline (Tt s)))
(define $ulam (Uline $lambda))
(define $u@ (Uline (Tt "@")))
;svg
(define (diagram width height . svg*)
  (keyword-apply
   Svg
   '(#:attr*)
   `(((width ,(n2s width))
      (height ,(n2s height))
      (stroke "black")
      (style "display: block; margin: auto;")))
   (Defs arrow-head)
   svg*))
;math or text placed at (x, y), centred by default
(define (:math x y #:anchor [anchor "middle"] #:w [w 60] #:h [h 24] #:size [size #f] . x*)
  (define x0 (case anchor (("start") x) (("end") (- x w)) (else (- x (/ w 2)))))
  (define justify (case anchor (("start") "flex-start") (("end") "flex-end") (else "center")))
  `(foreignObject ((x ,(n2s x0))
                   (y ,(n2s (- y (/ h 2))))
                   (width ,(n2s w))
                   (height ,(n2s h)))
                  (div ((style ,(string-append
                                 "display: flex; align-items: center; height: 100%; white-space: nowrap; justify-content: "
                                 justify
                                 (if size (format "; font-size: ~apx" size) ""))))
                       . ,x*)))
(define (:dot x y #:r [r 2.5])
  `(circle ((cx ,(n2s x)) (cy ,(n2s y)) (r ,(n2s r)) (fill "black"))))
(define (:circ x y #:r [r 12])
  `(circle ((cx ,(n2s x)) (cy ,(n2s y)) (r ,(n2s r)) (fill "none"))))
(define (:seg x1 y1 x2 y2 #:arrow? [arrow? #f] #:dashed? [dashed? #f])
  `(line ((x1 ,(n2s x1)) (y1 ,(n2s y1)) (x2 ,(n2s x2)) (y2 ,(n2s y2))
          ,@(if arrow? '((marker-end "url(#arrow-head)")) '())
          ,@(if dashed? '((stroke-dasharray "4 3")) '()))))
(define (:rect x y w h #:rx [rx 0] #:dashed? [dashed? #f])
  `(rect ((x ,(n2s x)) (y ,(n2s y)) (width ,(n2s w)) (height ,(n2s h))
          (rx ,(n2s rx)) (fill "none")
          ,@(if dashed? '((stroke-dasharray "3 2")) '()))))
(define (:path d #:arrow? [arrow? #f] #:dashed? [dashed? #f])
  `(path ((d ,d) (fill "none")
          ,@(if arrow? '((marker-end "url(#arrow-head)")) '())
          ,@(if dashed? '((stroke-dasharray "4 3")) '()))))
;T-diagram of a compiler from S to T written in L; (x, y) is the top left corner
;the bar is 112 wide and 28 high, the stem starts at x+42 and is 28 by 28
(define (:tee x y S T L)
  (G (:path (format "M ~a ~a h 112 v 28 h -42 v 28 h -28 v -28 h -42 Z" (n2s x) (n2s y)))
     (:math (+ x 18) (+ y 14) #:w 34 S)
     (:seg (+ x 46) (+ y 14) (+ x 64) (+ y 14) #:arrow? #t)
     (:math (+ x 92) (+ y 14) #:w 34 T)
     (:math (+ x 56) (+ y 42) #:w 28 L)))
;I-diagram of an interpreter for S written in L, or (dashed) of programs ** in S: 28 by 56
(define (:ibox x y S L #:dashed? [dashed? #f])
  (G (:rect x y 28 56 #:dashed? dashed?)
     (:math (+ x 14) (+ y 14) #:w 28 S)
     (:math (+ x 14) (+ y 42) #:w 28 L)))
(define (:progs x y S)
  (:ibox x y (Tt "**") S #:dashed? #t))
