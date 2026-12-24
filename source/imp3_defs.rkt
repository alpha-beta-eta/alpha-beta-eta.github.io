#lang racket
(provide (all-defined-out)
         (all-from-out SMathML))
(require (except-in SMathML match))
;every part requires only this file
(define (hash-link prefix n . html*)
  (keyword-apply A '(#:attr*) `(((href ,(string-append "#" prefix n)))) html*))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (FigRef n) (Span "图" (hash-link "fig-" n n)))
;(SecRef "3") 第3章, (SecRef "3.1") 第3.1节, (SecRef "3.1.2") 第3.1.2小节, (SecRef "A") 附录A
(define (SecRef n)
  (define k (length (string-split n ".")))
  (define link (hash-link "sec-" n n))
  (cond ((equal? n "A") (Span "附录" link))
        ((= k 1) (Span "第" link "章"))
        ((= k 2) (Span "第" link "节"))
        (else (Span "第" link "小节"))))
;headings with the numbers of the dissertation
(define ((Heading H) n . html*)
  (define k (length (string-split n ".")))
  (keyword-apply
   H '(#:attr*) `(((id ,(string-append "sec-" n))))
   (cond ((equal? n "A") "附录A ")
         ((= k 1) (format "第~a章 " n))
         ((= k 2) (format "第~a节 " n))
         (else (format "第~a小节 " n)))
   html*))
(define Ch (Heading H2))
(define Sec (Heading H3))
(define SSec (Heading H4))
;bibliography, keyed as in the dissertation: (Cites "Sus75" "Ste78")
(define (Cites . key*)
  (apply Span
         `("[" ,@(add-between (map (lambda (key) (hash-link "bib-" key key)) key*) ", ") "]")))
(define (Bib key . html*)
  (Li #:attr* `((id ,(string-append "bib-" key))) "[" key "] " (apply Span html*)))
;html helpers
(define (Center . html*)
  (keyword-apply Div '(#:attr*) '(((style "text-align: center"))) html*))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (CTable
      (Tr (Td x) ...)
      ...))))
(define ((Fig n . caption*) . html*)
  (Div #:attr* `((id ,(string-append "fig-" n)) (style "margin: 1em 0"))
       (keyword-apply
        Div '(#:attr*) '(((style "border: 1px solid; padding: 0.5em; overflow-x: auto"))) html*)
       (apply Center (B "图" n ": ") caption*)))
;code with metavariables: (C '(set! var exp_1)) shows var and exp in italics;
;the head of a list is upright if it is in keyword*, strings are always upright,
;exp_1 is exp with a subscript, and #(...) is printed with brackets
;<c> ::= <symbol> | <number> | <string> | (<c> ...) | (quote <c>) | #(<c> ...)
(define keyword*
  '(quote lambda if set! call/cc begin let rec recur and or when unless record cond
    record-case define stream choose coroutine cons car cdr list append length
    set-car! set-cdr! make-vector vector-ref vector-set! vector-length box unbox set-box!
    integer? symbol? string? pair? list? null? map apply error eq? + - * / = < > <= >=
    halt refer constant close test assign conti nuate frame argument return shift
    refer-local refer-free indirect assign-local assign-free))
(define (escape str)
  (string-replace (string-replace str "&" "&amp;") "<" "&lt;"))
(define (var->html x)
  (match (string-split (symbol->string x) "_")
    ((list v) (list (I v)))
    ((list v i) (list (I v) (Sub i)))))
(define (C exp)
  (define (Tr* x*) (append* (add-between (map Tr x*) '(" "))))
  (define (Tr exp)
    (match exp
      ('... '("..."))
      ((? symbol? x) (var->html x))
      ((? number? n) (list (number->string n)))
      ((? string? s) (list (escape s)))
      ((vector x ...) `("[" ,@(Tr* x) "]"))
      ('() '("()"))
      ((cons (? symbol? op) x*) #:when (memq op keyword*)
       `("(" ,(escape (symbol->string op)) ,@(append* (map (lambda (x) (cons " " (Tr x))) x*)) ")"))
      ((list x ...) `("(" ,@(Tr* x) ")"))))
  (apply Code (Tr exp)))
;math layout helpers
(define (Tt s) (Mi s #:attr* '((mathvariant "monospace"))))
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Lines . x*)
  (apply Tab "left" (map list x*)))
(define (Ind k . x*)
  (apply : (Mspace #:attr* `((width ,(format "~aem" k)))) x*))
;FFP expressions
;<f> ::= (@ <f> <f>)         application, (f : x)
;     |  (seq <f> ...)       sequence, <x, y>
;     |  (str <f> ...)       symbols side by side in the L-array
;     |  (mu <f>) | (rho <f>)
;     |  (_ <f> <f>) | (_^ <f> <f> <f>) | (^ <f> <f>)
;     |  <symbol>            a primitive if it contains a capital letter, otherwise a variable
;     |  <number> | <string> literals
;     |  (math <mathml>)
(define $langle (Mo "&lt;" #:attr* '((stretchy "false") (lspace "0") (rspace "0"))))
(define $rangle (Mo "&gt;" #:attr* '((stretchy "false") (lspace "0") (rspace "0"))))
(define $colon (Mo ":" #:attr* '((lspace "0.3em") (rspace "0.3em"))))
(define (F exp)
  (match exp
    ('... $..h)
    ('bot $bottom)
    ('eol "")
    (`(@ ,f ,x) (: $lp0 (F f) $colon (F x) $rp0))
    (`(seq . ,x*) (: $langle (apply : (add-between (map F x*) $cm)) $rangle))
    (`(str . ,x*) (apply split4 (map F x*)))
    (`(mu ,x) (: $lp0 $mu $af (F x) $rp0))
    (`(rho ,x) (: $lp0 $rho $af (F x) $rp0))
    (`(_ ,x ,i) (_ (F x) (Fsub i)))
    (`(^ ,x ,i) (^ (F x) (Fsub i)))
    (`(_^ ,x ,i ,j) (_^ (F x) (Fsub i) (Fsub j)))
    (`(math ,x) x)
    ((? number? n) (Mn (number->string n) #:attr* '((mathvariant "monospace"))))
    ((? string? s) (Tt s))
    ((? symbol? x)
     (define s (symbol->string x))
     (if (regexp-match? #rx"[A-Z]" s) (Tt s) (Mi s)))))
(define (Fsub i)
  (if (number? i) (Mn (number->string i)) (F i)))
(define split4 (&split 4))
;reduction rules: lhs === rhs, with rhs on the next line
(define (Rl lhs rhs)
  (Lines (: lhs $equiv) (Ind 2 rhs)))
(define (Rl1 lhs rhs)
  (: lhs $equiv rhs))
(define FRule (compose MB Rl))
(define FRule1 (compose MB Rl1))
(define (FRules . rule*)
  (MB (apply Tab #:attr* '((rowspacing "0.8em")) "left" (map list rule*))))
(define (IfThenElse b x y)
  (define (kw s) (Mi s #:attr* '((mathvariant "bold"))))
  (split4 (kw "if") (F b) (kw "then") (F x) (kw "else") (F y)))
;svg helpers
(define (A* . kv)
  (let loop ((kv kv))
    (cond ((null? kv) '())
          ((not (cadr kv)) (loop (cddr kv)))
          (else (cons (list (car kv) (format "~a" (cadr kv))) (loop (cddr kv)))))))
(define (:math x y #:w [w 40] #:h [h 26] . x*)
  `(foreignObject ,(A* 'x (- x (/ w 2)) 'y (- y (/ h 2)) 'width w 'height h)
                  (div ((style "display: flex; align-items: center; height: 100%; white-space: nowrap; justify-content: center"))
                       . ,x*)))
(define (:path d #:arrow [arrow? #f])
  `(path ,(A* 'd d 'fill "none" 'stroke "black" 'stroke-width 1
              'marker-end (and arrow? "url(#imp3-arrow)"))))
(define (:rect x y w h)
  `(rect ,(A* 'x x 'y y 'width w 'height h 'fill "white" 'stroke "black")))
(define (:circle x y r)
  `(circle ,(A* 'cx x 'cy y 'r r 'fill "white" 'stroke "black")))
(define (figure w h . svg*)
  `(svg ,(A* 'viewBox (format "0 0 ~a ~a" w h) 'width w
             'style "display: block; margin: 1em auto; max-width: 100%; height: auto;")
        (defs ()
              (marker ,(A* 'id "imp3-arrow" 'viewBox "0 0 10 10" 'refX 10 'refY 5
                           'markerWidth 9 'markerHeight 9
                           'markerUnits "userSpaceOnUse" 'orient "auto")
                      (path ((d "M 0 1 L 10 5 L 0 9 z") (fill "black")))))
        . ,svg*))
;a display closure: a row of cells
(define (Cells . str*)
  (define w 64)
  (apply figure (+ 2 (* w (length str*))) 32
         (append*
          (for/list ((s (in-list str*)) (i (in-naturals)))
            (list (:rect (+ 1 (* i w)) 1 w 30)
                  (:math (+ 1 (* (+ i 1/2) w)) 16 #:w w (Tt s)))))))
