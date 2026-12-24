#lang racket
(provide (all-defined-out))
(require SMathML)
;numbering: entries share one counter per subsection (H3), printed as 2.1.N;
;entries directly under an H2 print as 3.0.N; figures are numbered globally
(define (format-num section index local?)
  (cond ((not index) #f)
        ((or (not local?) (eq? (car section) '*)) (format "~a" index))
        (else
         (let ((xsec (reverse section)))
           (format "~a.~a.~a" (cadr xsec)
                   (if (null? (cddr xsec)) 0 (caddr xsec)) index)))))
(define-Entry*
  (FigEntry "图" "figure"))
(define ((global E) #:id [id #f])
  (lambda html*
    (parameterize ([local-entry? #f]
                   [separate-class? #t])
      (apply (E #:id id) html*))))
(define Figure* (global FigEntry))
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
;numbered displays: equation numbers are hardcoded as in the book, e.g. (2.3);
;(EqL "2.3" body) is one numbered display, (EqRows (list "2.6" body) ...) several aligned ones;
;a row may also be (list #f body) for an unnumbered line; (EqRef "2.3") links to it
(define (eq-label n)
  (if n
      (Mtext (format "(~a)" n) #:attr* `((id ,(format "eq-~a" n))))
      (Mtext "")))
(define (EqRows #:align [align "center"] . row*)
  (MB (keyword-apply
       Mtable '(#:attr*)
       `(((columnalign ,(format "left ~a right" align))
          (displaystyle "true")
          (rowspacing "1.2ex")
          (width "100%")))
       (map (lambda (r)
              (define n (car r))
              (Mtr (Mtd (Mphantom (if n (Mtext (format "(~a)" n)) (Mtext ""))))
                   (apply Mtd (cdr r))
                   (Mtd (eq-label n))))
            row*))))
(define (EqL n . x*) (EqRows (cons n x*)))
(define (EqRef n . more)
  (A (format "(~a)" n) #:attr* `((href ,(format "#eq-~a" n)))))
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
(define split1 (&split 1))
(define split2 (&split 2))
(define split4 (&split 4))
(define split8 (&split 8))
;calculations: (Calc (list lhs rhs just) (list #f rhs just) ...); just may be #f or a string
(define (Calc #:rel [rel $=] . row*)
  (apply Tab #:attr* '((columnspacing "0.3em 0.3em 2em")) "right center left left"
         (map (lambda (r)
                (define l (car r))
                (define j (if (null? (cddr r)) #f (caddr r)))
                (list (or l "") (if l rel (if (pair? (cdr r)) rel "")) (cadr r)
                      (cond ((not j) "") ((string? j) (Txt j)) (else j))))
              row*)))
;fonts
(define (Sf s) (Mi s #:attr* '((mathvariant "sans-serif"))))
(define (Rm s) (Mi s #:attr* '((mathvariant "normal"))))
(define (It s) (Mi s #:attr* '((mathvariant "italic"))))
(define (Bf s) (Mi s #:attr* '((mathvariant "bold"))))
;the book's italic names: Sg, Th, var(Γ), Var, prop, Prop_C(X), ...
(define $Sg (It "Sg"))
(define $Th (It "Th"))
(define $var (It "var"))
(define $Var (It "Var"))
(define $prop (It "prop"))
(define $Prop (It "Prop"))
(define $id (It "id"))
(define (Id X) (_ $id X))
;categories: 𝒞, 𝒟, 𝒮et
(define $Cc $C:script)
(define $Dd $D:script)
(define $Set (: $S:script (It "et")))
(define $Sg_C (_ $Sg $Cc))
;the terminal object 1 (italic in the book)
(define $one (Mi "1" #:attr* '((mathvariant "italic"))))
;primes and Greek
(define Pr &prime)
(define Pr2 &Prime)
(define Γ^ (Pr Γ))
(define Γ^^ (Pr2 Γ))
(define Φ^ (Pr Φ))
(define $M^^ (Pr2 $M))
;semantic brackets ⟦-⟧
(define (Sem . x*) (&db0 (apply : x*)))
(define (SemB . x*) (&db (apply : x*)))
;lists and contexts: [x_1 : σ_1, ..., x_n : σ_n]
(define (Lst . x*) (bra0 (apply &cm x*)))
(define (Of x s) (&: x s))
;M : σ [Γ], M = M′ : σ [Γ], φ prop [Γ]; the context argument is already bracketed
(define (InCtx M s G) (split1 (Of M s) G))
(define (EqCtx M M^ s G) (split1 (Of (&= M M^) s) G))
(define (PropCtx phi G) (split1 (split1 phi $prop) G))
;morphisms f : X ⟶ Y
(define (Arr f X Y) (Of f (&--> X Y)))
(define (Hom C X Y) (appl C X Y))
;substitution N[M/x]
(define $sl (Mo "/" #:attr* '((lspace "0") (rspace "0"))))
(define (Subst N . Mx*)
  (let loop ((r N) (l Mx*))
    (if (null? l)
        r
        (loop (: r (bra0 (: (car l) $sl (cadr l)))) (cddr l)))))
;vectors x⃗, M⃗
(define (Vec x) (^^ x (Mo "&rarr;" #:attr* '((stretchy "false")))))
;inference rules: (Rule prem ... concl) and (Rule #:name "Cut" prem ... concl)
(define (Rule #:name [name #f] . j*)
  (define r (apply &rule (if (null? (cdr j*)) (cons $ j*) j*)))
  (if name (: r (Txt " ") (Mi (format "(~a)" name) #:attr* '((mathvariant "italic")))) r))
;svg diagrams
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
;math or text centred at (x, y)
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
;a node of a line (Hasse) diagram
(define (:node x y #:r [r 3])
  `(circle ((cx ,(n2s x)) (cy ,(n2s y)) (r ,(n2s r)) (fill "white"))))
(define (:dot x y #:r [r 2.5])
  `(circle ((cx ,(n2s x)) (cy ,(n2s y)) (r ,(n2s r)) (fill "black"))))
(define (:seg x1 y1 x2 y2 #:dashed? [dashed? #f])
  `(line ((x1 ,(n2s x1)) (y1 ,(n2s y1)) (x2 ,(n2s x2)) (y2 ,(n2s y2))
          ,@(if dashed? '((stroke-dasharray "4 3")) '()))))
(define (:rect x y w h #:rx [rx 0])
  `(rect ((x ,(n2s x)) (y ,(n2s y)) (width ,(n2s w)) (height ,(n2s h))
          (rx ,(n2s rx)) (fill "none"))))
(define (:path d #:arrow? [arrow? #f] #:dashed? [dashed? #f])
  `(path ((d ,d) (fill "none")
          ,@(if arrow? '((marker-end "url(#arrow-head)")) '())
          ,@(if dashed? '((stroke-dasharray "4 3")) '()))))
;edges are drawn first so that nodes cover their ends:
;(Hasse w h (list (x1 y1 x2 y2) ...) (list (x y) ...) label ...)
(define (Hasse w h edge* node* . label*)
  (apply diagram w h
         (append (map (lambda (e) (apply :seg e)) edge*)
                 (map (lambda (n) (apply :node n)) node*)
                 label*)))
;commutative diagrams (after cats_for_pl_defs.rkt)
(struct node (x y w h content))
(define (N x y content #:w [w 50] #:h [h 24]) (node x y w h content))
(define (box-gap nd u)
  (define ux (abs (vec-x u)))
  (define uy (abs (vec-y u)))
  (define hw (+ 4 (/ (node-w nd) 2)))
  (define hh (+ 4 (/ (node-h nd) 2)))
  (cond ((< ux 1e-9) hh)
        ((< uy 1e-9) hw)
        (else (min (/ hw ux) (/ hh uy)))))
;(E from to label): an arrow between two nodes; label may be #f
;side 1/-1 puts the label on the right/left hand of the direction of travel
;shift moves the arrow sideways (parallel arrows), bend curves it; both are positive to the right hand
;head? #f gives a plain line, tail? a mapsto bar, hook? an inclusion, mono? a tail, double? a => arrow
(define ((E from to [label #f] #:side [side -1] #:d [d 13] #:pos [pos 1/2] #:lw [lw 90]
            #:shift [shift 0] #:bend [bend 0]
            #:tail? [tail? #f] #:hook? [hook? #f] #:mono? [mono? #f]
            #:head? [head? #t] #:dashed? [dashed? #f] #:double? [double? #f]) tbl)
  (define a (hash-ref tbl from))
  (define b (hash-ref tbl to))
  (define p (pt (node-x a) (node-y a)))
  (define q (pt (node-x b) (node-y b)))
  (define u (vec-normalize (pt- q p)))
  (define n (vec (- (vec-y u)) (vec-x u)))
  (define off (vec* shift n))
  (define start (pt+ (pt+ p (vec* (box-gap a u) u)) off))
  (define end (pt+ (pt+ q (vec* (- (box-gap b u)) u)) off))
  (define mid (pt-lerp start end pos))
  (define lp (pt+ mid (vec* (+ (/ bend 2) (* side d)) n)))
  (define ctrl (pt+ (pt-lerp start end 1/2) (vec* bend n)))
  (define (seg s e)
    (cond ((not (= bend 0))
           (:path (format "M ~a ~a Q ~a ~a ~a ~a"
                          (n2s (pt-x s)) (n2s (pt-y s))
                          (n2s (pt-x ctrl)) (n2s (pt-y ctrl))
                          (n2s (pt-x e)) (n2s (pt-y e)))
                  #:arrow? head?))
          (head? (:arrow s e))
          (else (:line s e))))
  (define body
    (cond (double?
           (let ((e (pt+ end (vec* -4 u))))
             (G (:line (pt+ start (vec* 2 n)) (pt+ e (vec* 2 n)))
                (:line (pt+ start (vec* -2 n)) (pt+ e (vec* -2 n)))
                (:line (pt+ (pt+ end (vec* -7 u)) (vec* 5 n)) end)
                (:line (pt+ (pt+ end (vec* -7 u)) (vec* -5 n)) end))))
          (else (seg start end))))
  (G (if dashed? (G #:attr* '((stroke-dasharray "4 3")) body) body)
     (if tail? (:line (pt+ start (vec* 5 n)) (pt+ start (vec* -5 n))) (G))
     (if mono?
         (G (:line start (pt+ (pt+ start (vec* -5 u)) (vec* 4 n)))
            (:line start (pt+ (pt+ start (vec* -5 u)) (vec* -4 n))))
         (G))
     (if hook?
         (let ((h (pt+ start (vec* -6 n))))
           (:path (format "M ~a ~a A 3 3 0 0 1 ~a ~a"
                          (n2s (pt-x start)) (n2s (pt-y start))
                          (n2s (pt-x h)) (n2s (pt-y h)))))
         (G))
     (if label
         (:math (pt-x lp) (pt-y lp) #:w lw #:h 24 label)
         (G))))
;(Loop name label): a self-loop; dir is up, down, left or right
(define ((Loop name [label #f] #:dir [dir 'up] #:size [size 26] #:d [d 12] #:lw [lw 60]) tbl)
  (define a (hash-ref tbl name))
  (define u (case dir
              ((up) (vec 0 -1)) ((down) (vec 0 1)) ((left) (vec -1 0)) (else (vec 1 0))))
  (define n (vec (- (vec-y u)) (vec-x u)))
  (define c (pt+ (pt (node-x a) (node-y a)) (vec* (- (box-gap a u) 2) u)))
  (define s (pt+ c (vec* -6 n)))
  (define e (pt+ c (vec* 6 n)))
  (define spread (max 16 (* 3/4 size)))
  (define s^ (pt+ (pt+ c (vec* size u)) (vec* (- spread) n)))
  (define e^ (pt+ (pt+ c (vec* size u)) (vec* spread n)))
  (define lp (pt+ c (vec* (+ (* 3/4 size) d) u)))
  (G (:path (format "M ~a ~a C ~a ~a ~a ~a ~a ~a"
                    (n2s (pt-x s)) (n2s (pt-y s)) (n2s (pt-x s^)) (n2s (pt-y s^))
                    (n2s (pt-x e^)) (n2s (pt-y e^)) (n2s (pt-x e)) (n2s (pt-y e)))
            #:arrow? #t)
     (if label (:math (pt-x lp) (pt-y lp) #:w lw #:h 24 label) (G))))
;(Pullback x y): the corner mark, whose vertex is at (x, y)
(define ((Pullback x y #:size [s 8]) tbl)
  (:path (format "M ~a ~a h ~a v ~a" (n2s (- x s)) (n2s y) (n2s s) (n2s (- s)))))
;extra svg inside a CD
(define ((Draw . svg*) tbl) (apply G svg*))
;(CD w h `((name . ,(N x y content)) ...) (E 'a 'b label) ...)
(define (CD w h node-alist . edge*)
  (define tbl (make-hash node-alist))
  (apply diagram w h
         (append
          (for/list ((kv (in-list node-alist)))
            (define nd (cdr kv))
            (:math (node-x nd) (node-y nd) #:w (+ 20 (node-w nd)) #:h (node-h nd) (node-content nd)))
          (map (lambda (e) (e tbl)) edge*))))
;(Grid (dx dy) ((name content) #f ...) ...) lays nodes out on a grid and returns the alist for CD,
;starting at (x0, y0)
(define (grid dx dy #:x0 [x0 40] #:y0 [y0 24] #:w [w 50] . row*)
  (for*/list (((row j) (in-indexed row*))
              ((cell i) (in-indexed row))
              #:when cell)
    (cons (car cell)
          (N (+ x0 (* i dx)) (+ y0 (* j dy)) (cadr cell)
             #:w (if (null? (cddr cell)) w (caddr cell))))))
