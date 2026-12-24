#lang racket
(provide (all-defined-out)
         (all-from-out SMathML)
         (all-from-out "aps_code.rkt"))
(require SMathML
         "aps_code.rkt")
;every part requires only this file; names shadowed here hide the SMathML ones
;entries carry the book's own numbers, so that parts do not depend on each other:
;((Definition "3.1" "比较排序") ...) prints 定义3.1 (比较排序). and has id def-3.1
(define (title-part title*)
  (if (null? title*) (list ". ") `(" (" ,@title* "). ")))
(define (make-numbered name class prefix)
  (lambda (n . title*)
    (lambda html*
      (keyword-apply
       Div '(#:attr*) `(((class ,class) (id ,(string-append prefix n)) (style "margin: 1em 0")))
       (apply B name n (title-part title*)) html*))))
(define-syntax-rule (define-numbered* prefixes (id name class prefix) ...)
  (begin
    (define id (make-numbered name class prefix))
    ...
    (define prefixes (make-hash (list (cons name prefix) ...)))))
(define-numbered* entry-prefixes
  (Definition "定义" "definition" "def-")
  (Theorem "定理" "theorem" "thm-")
  (Lemma "引理" "lemma" "lem-")
  (Corollary "推论" "corollary" "cor-")
  (Proposition "命题" "proposition" "prop-")
  (Fact "事实" "proposition" "fact-")
  (Claim "断言" "proposition" "claim-")
  (Property "性质" "proposition" "property-")
  (Example "例子" "example" "eg-")
  (Exercise "练习" "exercise" "ex-")
  (Algorithm "算法" "definition" "alg-")
  (Problem "问题" "definition" "prob-")
  (CostSpec "代价规格" "definition" "cost-")
  (DataType "数据类型" "definition" "adt-")
  (DataStructure "数据结构" "definition" "ds-")
  (Syntax "句法" "definition" "syn-")
  (Implementation "实现" "definition" "impl-")
  (Question "提问" "exercise" "q-"))
;unnumbered: (Note "...") prints 注记. ; the title is given as (Note #:t "标题" ...)
(define ((make-unnumbered name class) #:t [t #f] . html*)
  (keyword-apply
   Div '(#:attr*) `(((class ,class) (style "margin: 1em 0")))
   (B name (if t (Span " (" t ")") "") ". ") html*))
(define-syntax-rule (define-unnumbered* (id name class) ...)
  (begin
    (define id (make-unnumbered name class))
    ...))
(define-unnumbered*
  (Note "注记" "remark")
  (Remark "评注" "remark")
  (Reminder "提醒" "remark")
  (Important "要点" "remark")
  (Solution "解答" "remark"))
;(Proof ...) or (Proof #:t "定理3.1的" ...), with the box at the end
(define (Proof #:t [t #f] . html*)
  (Div #:attr* '((class "proof") (style "margin: 1em 0; display: flow-root"))
       (B (or t "") "证明. ") (apply Span html*)
       (Span #:attr* '((style "float: right")) "&EmptySmallSquare;")))
;run-in paragraph heading of the book: (Para "多核芯片" "...")
(define (Para title . html*) (apply P (B title ". ") html*))
;links
(define (hash-link prefix n . html*)
  (keyword-apply A '(#:attr*) `(((href ,(string-append "#" prefix n)))) html*))
;(Lnk "sec-54.2" "文字") links any text to an id
(define (Lnk id . html*)
  (keyword-apply A '(#:attr*) `(((href ,(string-append "#" id)))) html*))
(define (ERef name n) (Span name (hash-link (hash-ref entry-prefixes name) n n)))
;(SecRef "3") 第3章, (SecRef "3.1") 第3.1节, (SecRef "3.1.2") 第3.1.2小节
(define (sec-unit n)
  (case (length (string-split n "."))
    ((1) "章") ((2) "节") (else "小节")))
(define (SecRef n) (Span "第" (hash-link "sec-" n n) (sec-unit n)))
(define (EqRef n) (Span "(" (hash-link "eq-" n n) ")"))
;headings: the book restarts section numbers in every chapter, here they carry the chapter number
(define ((Heading H) n . html*)
  (keyword-apply
   H '(#:attr*) `(((id ,(string-append "sec-" n))))
   (format "第~a~a " n (sec-unit n)) html*))
(define Ch (Heading H2))
(define Sec (Heading H3))
(define SSec (Heading H4))
(define SSSec (Heading H5))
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
;table with borders, first row bold: (GTable (list a b) (list 1 2) ...)
(define (GTable head . row*)
  (keyword-apply
   Table '(#:attr*)
   '(((style "margin: 0.8em auto; border-collapse: collapse") (border "1") (cellpadding "5") (cellspacing "0")))
   (apply Tr (map Th head))
   (map (lambda (r) (apply Row r)) row*)))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
;the book's bold italic for a term being defined
(define (Term . x*) (B (apply Em x*)))
;footnote, printed inline
(define (Fn . html*) (apply Span `("{原注: " ,@html* "}")))
(define (MBN n . exp*)
  (Div #:attr* `((id ,(string-append "eq-" n)))
       (apply MBL (format "(~a)" n) exp*)))
;math layout helpers
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Side . x*) (: $quad (apply Txt x*)))
;(Calc (lhs rel rhs just) ...): cells are written with C, lhs and just may be #f
(define (Calc . row*)
  (MB (keyword-apply
       Mtable '(#:attr*)
       '(((columnalign "right center left left") (displaystyle "true") (columnspacing "0.3em 0.3em 2em")))
       (map (lambda (r)
              (apply Mtr
                     (map (lambda (x) (Mtd (cond ((not x) "") ((string? x) (Txt x)) (else x)))) r)))
            row*))))
;(Cases (value condition) ...) with a brace; text goes in strings
(define (Cases . row*)
  (: (Mo "{" #:attr* '((form "prefix") (stretchy "true")))
     (keyword-apply
      Mtable '(#:attr*) '(((columnalign "left left") (columnspacing "1em")))
      (map (lambda (r) (apply Mtr (map (lambda (x) (Mtd (if (string? x) (Txt x) x))) r))) row*))))
;svg
(define (opt-attr* . kv*)
  (let iter ((kv* kv*))
    (cond ((null? kv*) '())
          ((not (cadr kv*)) (iter (cddr kv*)))
          (else (cons (list (car kv*) (let ((v (cadr kv*))) (if (number? v) (n2s v) v)))
                      (iter (cddr kv*)))))))
;arrow heads take the colour of the line
(define (arrow-marker color)
  (define id (string-append "aps-arrow-" (regexp-replace* #rx"[^a-zA-Z0-9]" color "")))
  (values id
          (Marker #:attr* `((id ,id) (viewBox "0 0 10 10") (refX "9") (refY "5")
                            (markerWidth "7") (markerHeight "7") (orient "auto-start-reverse"))
                  (Path #:attr* `((d "M 0 1.5 L 10 5 L 0 8.5 z") (stroke "none") (fill ,color))))))
(define (marker-url color)
  (define-values (id m) (arrow-marker color))
  (format "url(#~a)" id))
(define arrow-colors '("black" "red" "blue" "green" "gray"))
(define (diagram width height . svg*)
  (keyword-apply
   Svg '(#:attr*)
   `(((width ,(n2s width)) (height ,(n2s height)) (stroke "black")
      (style "display: block; margin: 0.8em auto;")))
   (apply Defs (map (lambda (c) (define-values (id m) (arrow-marker c)) m) arrow-colors))
   svg*))
;math or text placed at (x, y), centred by default
(define (:math x y #:anchor [anchor "middle"] #:w [w 60] #:h [h 24] #:size [size #f] #:color [color #f] . x*)
  (define x0 (case anchor (("start") x) (("end") (- x w)) (else (- x (/ w 2)))))
  (define justify (case anchor (("start") "flex-start") (("end") "flex-end") (else "center")))
  `(foreignObject ((x ,(n2s x0)) (y ,(n2s (- y (/ h 2)))) (width ,(n2s w)) (height ,(n2s h)))
                  (div ((style ,(string-append
                                 "display: flex; align-items: center; height: 100%; white-space: nowrap; justify-content: "
                                 justify
                                 (if size (format "; font-size: ~apx" size) "")
                                 (if color (string-append "; color: " color) ""))))
                       . ,x*)))
(define (:seg x1 y1 x2 y2 #:arrow? [arrow? #f] #:both? [both? #f] #:dashed? [dashed? #f]
              #:color [color #f] #:width [width #f])
  `(line ((x1 ,(n2s x1)) (y1 ,(n2s y1)) (x2 ,(n2s x2)) (y2 ,(n2s y2))
          ,@(opt-attr* 'marker-end (and (or arrow? both?) (marker-url (or color "black")))
                       'marker-start (and both? (marker-url (or color "black")))
                       'stroke-dasharray (and dashed? "4 3")
                       'stroke color 'stroke-width width))))
(define (:path d #:arrow? [arrow? #f] #:dashed? [dashed? #f] #:color [color #f] #:width [width #f] #:fill [fill "none"])
  `(path ((d ,d) (fill ,fill)
          ,@(opt-attr* 'marker-end (and arrow? (marker-url (or color "black")))
                       'stroke-dasharray (and dashed? "4 3") 'stroke color 'stroke-width width))))
(define (:rect x y w h #:rx [rx 0] #:dashed? [dashed? #f] #:fill [fill "none"] #:color [color #f] #:width [width #f])
  `(rect ((x ,(n2s x)) (y ,(n2s y)) (width ,(n2s w)) (height ,(n2s h)) (rx ,(n2s rx)) (fill ,fill)
          ,@(opt-attr* 'stroke-dasharray (and dashed? "4 3") 'stroke color 'stroke-width width))))
(define (:oval x y rx [ry rx] #:fill [fill "none"] #:color [color #f] #:width [width #f] #:dashed? [dashed? #f])
  `(ellipse ((cx ,(n2s x)) (cy ,(n2s y)) (rx ,(n2s rx)) (ry ,(n2s ry)) (fill ,fill)
             ,@(opt-attr* 'stroke-dasharray (and dashed? "4 3") 'stroke color 'stroke-width width))))
(define (:dot x y #:r [r 3] #:color [color "black"])
  `(circle ((cx ,(n2s x)) (cy ,(n2s y)) (r ,(n2s r)) (fill ,color) (stroke ,color))))
;graphs as data: (graph width height (list node ...) (list edge ...) svg ...)
;<node> ::= (name x y opt ...)      the label is the name typeset by C, or #:label math; #:fill, #:color,
;                                   #:rx #:ry (default #:r of the graph), #:shape 'dot | 'oval | 'none | 'box,
;                                   #:at (dx dy) moves the label (for dots)
;<edge> ::= (a b opt ...)           #:label math, #:at (dx dy) label offset from the middle, #:color, #:width,
;                                   #:dashed? #t, #:arrow? overrides the graph, #:both? #t,
;                                   #:bend k bows the edge to its left by k pixels (negative: to its right)
;extra svg is drawn first, behind the graph
(define (opts->hash l)
  (let iter ((l l) (h (hash)))
    (if (null? l) h (iter (cddr l) (hash-set h (car l) (cadr l))))))
(define (graph* #:directed? [directed? #f] #:r [r 13] node* edge*)
  (define table
    (for/hash ((n node*)) (values (car n) (list* (cadr n) (caddr n) (opts->hash (cdddr n))))))
  (define (shape-of o) (hash-ref o '#:shape 'oval))
  (define (radii o)
    (case (shape-of o)
      ((dot) (values 4 4))
      (else (let ((rx (hash-ref o '#:rx r))) (values rx (hash-ref o '#:ry (if (hash-has-key? o '#:rx) r rx)))))))
  ;point where the ray from node o at (x, y) towards (tx, ty) leaves the node
  (define (border x y o tx ty)
    (define-values (rx ry) (radii o))
    (define dx (- tx x)) (define dy (- ty y))
    (define k
      (case (shape-of o)
        ((box) (min (if (zero? dx) 1e9 (/ rx (abs dx))) (if (zero? dy) 1e9 (/ ry (abs dy)))))
        (else (/ 1 (max 1e-6 (sqrt (+ (sqr (/ dx rx)) (sqr (/ dy ry)))))))))
    (values (+ x (* k dx)) (+ y (* k dy))))
  (define (node-ref a)
    (hash-ref table a (lambda () (error 'graph "unknown node ~s" a))))
  (define (edge e)
    (define o (opts->hash (cddr e)))
    (match-define (list* x1 y1 o1) (node-ref (car e)))
    (match-define (list* x2 y2 o2) (node-ref (cadr e)))
    (define arrow? (hash-ref o '#:arrow? directed?))
    (define both? (hash-ref o '#:both? #f))
    (define color (hash-ref o '#:color #f))
    (define width (hash-ref o '#:width #f))
    (define dashed? (hash-ref o '#:dashed? #f))
    (define bend (hash-ref o '#:bend 0))
    (define len (max 1e-6 (sqrt (+ (sqr (- x2 x1)) (sqr (- y2 y1))))))
    ;control point, on the left of the direction of travel as seen on the screen
    (define mx (+ (/ (+ x1 x2) 2) (* 2 bend (/ (- y2 y1) len))))
    (define my (- (/ (+ y1 y2) 2) (* 2 bend (/ (- x2 x1) len))))
    (define straight? (zero? bend))
    (define-values (sx sy) (if straight? (border x1 y1 o1 x2 y2) (border x1 y1 o1 mx my)))
    (define-values (ex ey) (if straight? (border x2 y2 o2 x1 y1) (border x2 y2 o2 mx my)))
    (define line
      (if straight?
          (:seg sx sy ex ey #:arrow? arrow? #:both? both? #:dashed? dashed? #:color color #:width width)
          (:path (format "M ~a ~a Q ~a ~a ~a ~a" (n2s sx) (n2s sy) (n2s mx) (n2s my) (n2s ex) (n2s ey))
                 #:arrow? arrow? #:dashed? dashed? #:color color #:width width)))
    (define label (hash-ref o '#:label #f))
    (define at (hash-ref o '#:at '(0 -9)))
    (define cx (+ (/ (+ (* 2 mx) x1 x2) 4) (car at)))
    (define cy (+ (/ (+ (* 2 my) y1 y2) 4) (cadr at)))
    (if label (list line (:math cx cy label)) (list line)))
  (define (node n)
    (match-define (list* x y o) (node-ref (car n)))
    (define-values (rx ry) (radii o))
    (define label (hash-ref o '#:label (lambda () (item (car n)))))
    (define at (hash-ref o '#:at (if (eq? (shape-of o) 'dot) '(0 -13) '(0 0))))
    (define fill (hash-ref o '#:fill "white"))
    (define color (hash-ref o '#:color #f))
    (define width (hash-ref o '#:width #f))
    (append
     (case (shape-of o)
       ((dot) (list (:dot x y #:r 4 #:color (or color "black"))))
       ((none) '())
       ((box) (list (:rect (- x rx) (- y ry) (* 2 rx) (* 2 ry) #:fill fill #:color color #:width width)))
       (else (list (:oval x y rx ry #:fill fill #:color color #:width width))))
     (if label
         (list (:math (+ x (car at)) (+ y (cadr at)) #:w (max 60 (* 2 rx)) label))
         '())))
  (apply G (append (append-map edge edge*) (append-map node node*))))
(define (graph width height #:directed? [directed? #f] #:r [r 13] node* edge* . svg*)
  (apply diagram width height
         (append svg* (list (graph* #:directed? directed? #:r r node* edge*)))))
