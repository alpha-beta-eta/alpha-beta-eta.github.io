#lang racket
(provide coalgebra_tutorial.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define split1 (&split 1))
(define split8 (&split 8))
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Sf s) (Mi s #:attr* '((mathvariant "sans-serif"))))
(define-syntax-rule (define-sf* ($id &id str) ...)
  (begin
    (define $id (Sf str))
    ...
    (define (&id . x*) (apply appl $id x*))
    ...))
(define-sf*
  ($len &len "len")
  ($nil &nil "nil")
  ($cons &cons "cons")
  ($list &list "list")
  ($button &button "button")
  ($beh &beh "beh")
  ($value &value "value")
  ($next &next "next")
  ($first &first "first")
  ($second &second "second")
  ($move &move "move"))
(define $Tr (Mi "Tr"))
(define (&Tr x) (app $Tr x))
(define $BT (Mi "BT"))
(define (&BT x) (app $BT x))
(define $Star (Mo "&Star;"))
(define (&star A) (^ A $Star))
(define $A^* (&star $A))
(define $nil0 (ang0 $))
(define $NN-bar (OverBar $NN))
(define $RR>=0 (_ $RR (: $>= $0)))
(define $d1 (Mi "d1" #:attr* '((mathvariant "italic"))))
(define $d2 (Mi "d2" #:attr* '((mathvariant "italic"))))
(define $ell (Mi "&ell;"))
(define $ell^ (^ $ell $prime))
(define $dummy (Mi "&minus;"))
(define (&step s a t) (: s (^^ $-> a) t))
(define (P* . x*) (app $PPPP (apply : x*)))
(define $PPPP_f (_ $PPPP (Mi "f")))
(define (Box . html*)
  (keyword-apply
   Div '(#:attr*)
   '(((style "border: 1px solid; width: fit-content; margin: 0.5em auto; padding: 0.3em 1em; text-align: center")))
   html*))
(define-syntax-rule (Cases (x ...) ...)
  (Mrow $lc (Mtable #:attr* '((columnalign "left") (displaystyle "true"))
                    (Mtr (Mtd x) ...)
                    ...)))
(define-sf*
  ($head &head "head")
  ($tail &tail "tail")
  ($ext &ext "ext")
  ($odd &odd "odd")
  ($even &even "even")
  ($merge &merge "merge")
  ($empty? &empty? "empty?")
  ($map_list &map_list "map_list")
  ($Tree &Tree "Tree")
  ($node &node "node"))
(define (Iter f n) (^ f (@ n)))
(define $sigma^^ (^ $sigma $Prime))
(define $id (Mi "id"))
(define (id_ X) (_ $id X))
(define $ar (Mi "ar"))
(define (&ar x) (app $ar x))
(define $T_Σ (_ $T Σ))
(define $P_fin (_ $PPPP (Mi "fin")))
(define (Stack . x*)
  (pare (Mtable (Mtr (Mtd (Txt (car x*)))) (Mtr (Mtd (Txt (cadr x*)))))))
(define (Uniq left right)
  (Diagram (list (list (apply Stack left) (apply Stack right)))
           (:arr '(0 0) '(1 0) #:a (Txt "唯一") #:b (Txt "同态") #:style 'dashed)
           #:col-gap 100))
(define (DiagramL label d)
  (Span #:attr* '((style "display: flex; align-items: center"))
        (Span #:attr* '((style "flex: 1; visibility: hidden")) label)
        d
        (Span #:attr* '((style "flex: 1; text-align: right")) label)))
(define $rarr-s (Mo "&#10230;" #:attr* '((stretchy "true"))))
(define (hlab x #:w [w "+2em"]) (Mpadded #:attr* `((width ,w) (lspace "1em")) x))
(define (Ar f #:w [w "+2em"]) (^^ $rarr-s (hlab f #:w w)))
(define (cd . row*)
  (define (cell x) (if (and (pair? x) (eq? (car x) 'mtd)) x (Mtd x)))
  (keyword-apply Mtable '(#:attr*) '(((rowspacing "1ex") (columnspacing "0.2em")))
                 (map (lambda (r) (apply Mtr (map cell r))) row*)))
(define-syntax-rule (CD (x ...) ...) (cd (list x ...) ...))
(define $plus (Sf "plus"))
(define (&plus . x*) (apply appl $plus x*))
(define (Half x) (&i* (Mfrac $1 $2) x))
(define $a^-1 (^ $a $-1))
(define (T_ x) (app $T x))
(define-sf*
  ($pn &pn "pn")
  ($const &const "const")
  ($from &from "from")
  ($conc &conc "conc")
  ($conc_struct &conc_struct "conc_struct")
  ($list_incl &list_incl "list_incl")
  ($list_incl_struct &list_incl_struct "list_incl_struct")
  ($pred &pred "pred")
  ($bf &bf "bf")
  ($df &df "df")
  ($bfs &bfs "bfs")
  ($dfs &dfs "dfs")
  ($bfh &bfh "bfh")
  ($dfh &dfh "dfh"))
(define $A^inf (^ $A $inf))
(define $pn^-1 (^ $pn $-1))
(define $ht (tupa0 $head $tail))
(define $vn (tupa0 $value $next))
(define (Lines . s*)
  (apply Mtable (map (lambda (s) (Mtr (Mtd (Txt s)))) s*)))
(define (If . x*) (: (Mtext "若&nbsp;") (apply : x*)))
;<node> ::= (<x> <y> <mathml>)
;<edge> ::= (<x1> <y1> <x2> <y2> <mathml> [<fraction> [<distance>]])
;edge labels sit on the upper side of the edge, <distance> away from it (lower side if negative)
(define (tree-svg id nodes edges #:extra [extra '()] #:points [point* '()] #:pad [pad 20])
  (define marker (format "url(#~a)" id))
  (define (fo x y m)
    `(foreignObject ((x ,(n2s (- x 15))) (y ,(n2s (- y 11))) (width "30") (height "22"))
                    (div ((style "display: flex; align-items: center; justify-content: center; height: 100%; white-space: nowrap")) ,m)))
  (define (edge e)
    (apply
     (lambda (x1 y1 x2 y2 lab [f 1/2] [d 12])
       (define len (sqrt (+ (sqr (- x2 x1)) (sqr (- y2 y1)))))
       (define ux (/ (- x2 x1) len))
       (define uy (/ (- y2 y1) len))
       (define nx (if (> ux 0) uy (- uy)))
       (define ny (if (> ux 0) (- ux) ux))
       (define g 11)
       (list `(line ((x1 ,(n2s (+ x1 (* g ux)))) (y1 ,(n2s (+ y1 (* g uy))))
                     (x2 ,(n2s (- x2 (* g ux)))) (y2 ,(n2s (- y2 (* g uy))))
                     (stroke "currentColor") (marker-end ,marker)))
             (fo (+ x1 (* f (- x2 x1)) (* d nx)) (+ y1 (* f (- y2 y1)) (* d ny)) lab)))
     e))
  (define x* (append (map first nodes) (map first edges) (map third edges) (map first point*)))
  (define y* (append (map second nodes) (map second edges) (map fourth edges) (map second point*)))
  (define x0 (- (apply min x*) pad))
  (define y0 (- (apply min y*) pad))
  (define w (+ (- (apply max x*) x0) pad))
  (define h (+ (- (apply max y*) y0) pad))
  `(svg ((width ,(n2s w)) (height ,(n2s h))
         (viewBox ,(format "~a ~a ~a ~a" (n2s x0) (n2s y0) (n2s w) (n2s h)))
         (style "display: block; margin: auto"))
        (defs () (marker ((id ,id) (viewBox "0 0 10 10") (refX "10") (refY "5")
                          (markerWidth "7") (markerHeight "7") (orient "auto"))
                         (path ((d "M 0 0 L 10 5 L 0 10 z") (fill "currentColor")))))
        ,@(append-map edge edges)
        ,@extra
        ,@(map (lambda (n) (apply fo n)) nodes)))
(define (_a i) (_ $a (Mn (number->string i))))
(define infinite-tree.svg
  (let* ((dx 75) (dy 80)
         (pos (lambda (n) (list (- (* dx n)) (* dy n))))
         (end (list (- (* dx -3) 42) (+ (* dy 3) 45)))
         (tail (list (- (first end) 30) (+ (second end) 32)))
         (spine (for/list ((n 4))
                  (append (pos n) (if (= n 3) end (pos (+ n 1)))
                          (list (_a n) 1/2 14))))
         (leaves (for*/list ((n (in-range 1 4)) (j n))
                   (define x (car (pos n)))
                   (define y (cadr (pos n)))
                   (list x y (+ x (* dx (+ j 1))) (+ y dy) (_a (- n 1 j))
                         (if (= j (- n 1)) 0.6 0.55) (if (= j (- n 1)) 11 -11))))
         (nodes (append (for/list ((n 4)) (append (pos n) (list (Mn (number->string n)))))
                        (for/list ((l leaves)) (list (third l) (fourth l) $inf)))))
    (tree-svg "tree-arrow-1" nodes (append spine leaves)
              #:points (list tail)
              #:extra
              `((line ((x1 ,(n2s (first end))) (y1 ,(n2s (second end)))
                       (x2 ,(n2s (first tail))) (y2 ,(n2s (second tail)))
                       (stroke "currentColor") (stroke-dasharray "2 3")))))))
(define finite-tree.svg
  (tree-svg "tree-arrow-2"
            (list (list 200 20 $0) (list 115 85 $1) (list 285 85 $2)
                  (list 75 150 $3) (list 155 150 $3) (list 245 150 $3) (list 325 150 $3))
            (list (list 200 20 115 85 (_a 1))
                  (list 200 20 285 85 (_a 2))
                  (list 115 85 75 150 (_a 3))
                  (list 115 85 155 150 (_a 4))
                  (list 285 85 245 150 (_a 5))
                  (list 285 85 325 150 (_a 6)))))
;commutative diagrams
;<diagram> ::= (Diagram (<cell>*)* <arr>*)
;<cell> ::= <mathml> | #f
;<arr> ::= (:arr (<col> <row>) (<col> <row>) #:a <mathml> #:b <mathml> #:style <style> #:bend <number>)
;<style> ::= solid | dashed | mapsto | eq | loop
;label a sits above a horizontal arrow and left of a vertical one, label b on the other side
(struct cd-arr (from to a b style bend) #:transparent)
(define (:arr from to #:a [a #f] #:b [b #f] #:style [style 'solid] #:bend [bend 0])
  (cd-arr from to a b style bend))
(define cd-em 16)
(define cd-scale 0.85)
(define cd-id 0)
(define (em-width x)
  (define (chars s)
    (for/sum ((c (regexp-replace* #rx"&[^;]*;" s "x")))
      (if (> (char->integer c) #x2E7F) 1 0.62)))
  (define (w i) (em-width (list-ref x i)))
  (define tag (and (pair? x) (car x)))
  (cond ((string? x) (chars x))
        ((not (and (pair? x) (pair? (cdr x)) (list? (cadr x)))) 0)
        ((and (eq? tag 'mo) (= (length x) 3) (string? (caddr x)))
         (define s (caddr x))
         (cond ((member s '("&af;" "&it;" "&ApplyFunction;" "&InvisibleTimes;")) 0)
               ((member s '("(" ")" "[" "]" "{" "}" "|" "&lang;" "&rang;" "&#10216;" "&#10217;")) 0.45)
               ((member s '("," ".")) 0.5)
               (else (+ (chars s) 0.6))))
        ((memq tag '(msub msup)) (+ (w 2) (* 0.75 (w 3))))
        ((eq? tag 'msubsup) (+ (w 2) (* 0.75 (max (w 3) (w 4)))))
        ((memq tag '(mover munder)) (max (w 2) (* 0.7 (w 3))))
        ((eq? tag 'munderover) (max (w 2) (* 0.7 (max (w 3) (w 4)))))
        ((eq? tag 'mfrac) (+ 0.2 (* 0.7 (max (w 2) (w 3)))))
        ((eq? tag 'mtable) (apply max 0 (map em-width (cddr x))))
        ((eq? tag 'mspace) 0.5)
        (else (for/sum ((y (cddr x))) (em-width y)))))
(define (em-height x)
  (define tag (and (pair? x) (car x)))
  (cond ((not (and (pair? x) (pair? (cdr x)) (list? (cadr x)))) 1.2)
        ((eq? tag 'mfrac) (* 0.8 (+ (em-height (caddr x)) (em-height (cadddr x)))))
        ((eq? tag 'mtable) (for/sum ((r (cddr x))) (em-height r)))
        (else (apply max 1.2 (map em-height (cddr x))))))
(define (Diagram row* #:prefix [prefix #f] #:col-gap [col-gap 64] #:row-gap [row-gap 44] . arr*)
  (set! cd-id (+ cd-id 1))
  (define id (format "cd-arrow-~a" cd-id))
  (define marker (format "url(#~a)" id))
  (define nrow (length row*))
  (define ncol (apply max (map length row*)))
  (define (cell c r)
    (define row (list-ref row* r))
    (and (< c (length row)) (list-ref row c)))
  (define (label? x) (and x (not (equal? x $))))
  (define (nw c r) (if (cell c r) (* cd-em (em-width (cell c r))) 0))
  (define (nh c r) (if (cell c r) (* cd-em (em-height (cell c r))) 0))
  (define (lw x) (if (label? x) (* cd-scale cd-em (em-width x)) 0))
  (define (lh x) (if (label? x) (* cd-scale cd-em (em-height x)) 0))
  (define (col-w c) (apply max 0 (for/list ((r nrow)) (nw c r))))
  (define (row-h r) (apply max 0 (for/list ((c ncol)) (nh c r))))
  (define (from e) (cd-arr-from e))
  (define (to e) (cd-arr-to e))
  (define (straight? e) (and (zero? (cd-arr-bend e)) (not (eq? (cd-arr-style e) 'loop))))
  (define (between? e i j k)
    (and (straight? e)
         (= (list-ref (from e) k) (list-ref (to e) k))
         (= (min (list-ref (from e) (- 1 k)) (list-ref (to e) (- 1 k))) i)
         (= (max (list-ref (from e) (- 1 k)) (list-ref (to e) (- 1 k))) j)))
  (define (side-w c side)
    (apply max 0 (for/list ((e arr*) #:when (and (straight? e) (= (car (from e)) (car (to e)) c)))
                   (+ 8 (lw (side e))))))
  (define (side-h r side)
    (apply max 0 (for/list ((e arr*) #:when (and (straight? e) (= (cadr (from e)) (cadr (to e)) r)))
                   (lh (side e)))))
  (define (col-gap* c)
    (define base (+ (/ (col-w c) 2) (/ (col-w (+ c 1)) 2)))
    (apply max
           (+ base col-gap)
           (+ (side-w c cd-arr-b) (side-w (+ c 1) cd-arr-a) 16)
           (for/list ((e arr*) #:when (between? e c (+ c 1) 1))
             (+ base 30 (max (lw (cd-arr-a e)) (lw (cd-arr-b e)))))))
  (define (row-gap* r)
    (define base (+ (/ (row-h r) 2) (/ (row-h (+ r 1)) 2)))
    (apply max
           (+ base row-gap)
           (+ base 16 (side-h r cd-arr-b) (side-h (+ r 1) cd-arr-a))
           (for/list ((e arr*) #:when (between? e r (+ r 1) 0))
             (+ base 20 (max (lh (cd-arr-a e)) (lh (cd-arr-b e)))))))
  (define X* (for/fold ((x* '(0)) #:result (reverse x*)) ((c (- ncol 1)))
               (cons (+ (car x*) (col-gap* c)) x*)))
  (define Y* (for/fold ((y* '(0)) #:result (reverse y*)) ((r (- nrow 1)))
               (cons (+ (car y*) (row-gap* r)) y*)))
  (define (X c) (list-ref X* c))
  (define (Y r) (list-ref Y* r))
  (define box* '())
  (define (box! x0 y0 x1 y1) (set! box* (cons (list x0 y0 x1 y1) box*)))
  (define (fo x y w h m #:justify [justify "center"] #:small? [small? #f])
    `(foreignObject ((x ,(n2s x)) (y ,(n2s y)) (width ,(n2s w)) (height ,(n2s h)))
                    (div ((style ,(string-append
                                   "display: flex; align-items: center; height: 100%; white-space: nowrap; justify-content: "
                                   justify (if small? "; font-size: 85%" ""))))
                         ,m)))
  (define (label x mx my nx ny)
    (define w (lw x))
    (define h (lh x))
    (cond ((not (label? x)) '())
          ((> (abs nx) 0.3)
           (define ax (+ mx (* nx 7)))
           (define y0 (- (+ my (* ny (/ h 2))) (/ h 2)))
           (cond ((> nx 0)
                  (box! ax y0 (+ ax w) (+ y0 h))
                  (list (fo ax (- y0 6) (+ w 60) (+ h 12) x #:justify "flex-start" #:small? #t)))
                 (else
                  (box! (- ax w) y0 ax (+ y0 h))
                  (list (fo (- ax w 60) (- y0 6) (+ w 60) (+ h 12) x #:justify "flex-end" #:small? #t)))))
          (else
           (define cx (+ mx (* nx (+ 3 (/ w 2)))))
           (define cy (+ my (* ny (+ 3 (/ h 2)))))
           (box! (- cx (/ w 2)) (- cy (/ h 2)) (+ cx (/ w 2)) (+ cy (/ h 2)))
           (list (fo (- cx (/ w 2) 40) (- cy (/ h 2) 6) (+ w 80) (+ h 12) x #:small? #t)))))
  (define (line x1 y1 x2 y2 . attr*)
    `(line ((x1 ,(n2s x1)) (y1 ,(n2s y1)) (x2 ,(n2s x2)) (y2 ,(n2s y2))
            (stroke "currentColor") . ,attr*)))
  (define (head style)
    (if (eq? style 'eq) '() `((marker-end ,marker))))
  (define (dash style)
    (if (eq? style 'dashed) '((stroke-dasharray "5 3")) '()))
  (define (edge e)
    (match-define (cd-arr (list c1 r1) (list c2 r2) a b style bend) e)
    (define x1 (X c1))
    (define y1 (Y r1))
    (define x2 (X c2))
    (define y2 (Y r2))
    (cond
      ((eq? style 'loop)
       (define y0 (- y1 (/ (nh c1 r1) 2) 1))
       (box! (- x1 26) (- y0 40) (+ x1 26) y0)
       (cons `(path ((d ,(format "M ~a ~a C ~a ~a ~a ~a ~a ~a"
                                 (n2s (- x1 6)) (n2s y0) (n2s (- x1 40)) (n2s (- y0 52))
                                 (n2s (+ x1 40)) (n2s (- y0 52)) (n2s (+ x1 6)) (n2s y0)))
                     (fill "none") (stroke "currentColor") (marker-end ,marker)))
             (label (or a b) (+ x1 20) (- y0 32) 1 0)))
      ((and (not (zero? bend)) (= c1 c2))
       (define s (if (< bend 0) -1 1))
       (define px1 (+ x1 (* s (+ 4 (/ (nw c1 r1) 2)))))
       (define px2 (+ x2 (* s (+ 4 (/ (nw c2 r2) 2)))))
       (define px ((if (< bend 0) min max) px1 px2))
       (define apex (+ px (* 3/4 bend)))
       (box! px y1 apex y2)
       (cons `(path ((d ,(format "M ~a ~a C ~a ~a ~a ~a ~a ~a"
                                 (n2s px1) (n2s y1) (n2s (+ px bend)) (n2s y1)
                                 (n2s (+ px bend)) (n2s y2) (n2s px2) (n2s y2)))
                     (fill "none") (stroke "currentColor") ,@(head style) ,@(dash style)))
             (label (or a b) apex (/ (+ y1 y2) 2) s 0)))
      ((not (zero? bend))
       (define s (if (< bend 0) -1 1))
       (define py1 (+ y1 (* s (+ 3 (/ (nh c1 r1) 2)))))
       (define py2 (+ y2 (* s (+ 3 (/ (nh c2 r2) 2)))))
       (define apex (+ py1 bend))
       (box! x1 apex x2 py1)
       (cons `(path ((d ,(format "M ~a ~a Q ~a ~a ~a ~a"
                                 (n2s (+ x1 6)) (n2s py1) (n2s (/ (+ x1 x2) 2)) (n2s (+ py1 (* 2 bend)))
                                 (n2s (- x2 6)) (n2s py2)))
                     (fill "none") (stroke "currentColor") ,@(head style) ,@(dash style)))
             (label (or a b) (/ (+ x1 x2) 2) apex 0 s)))
      (else
       (define len (sqrt (+ (sqr (- x2 x1)) (sqr (- y2 y1)))))
       (define ux (/ (- x2 x1) len))
       (define uy (/ (- y2 y1) len))
       (define (clip c r)
         (min (if (zero? ux) +inf.0 (/ (+ 7 (/ (nw c r) 2)) (abs ux)))
              (if (zero? uy) +inf.0 (/ (+ 3 (/ (nh c r) 2)) (abs uy)))))
       (define s (clip c1 r1))
       (define t (clip c2 r2))
       (define px1 (+ x1 (* s ux)))
       (define py1 (+ y1 (* s uy)))
       (define px2 (- x2 (* t ux)))
       (define py2 (- y2 (* t uy)))
       (define up? (or (> ux 0) (and (zero? ux) (< uy 0))))
       (define nx (if up? uy (- uy)))
       (define ny (if up? (- ux) ux))
       (define mx (/ (+ px1 px2) 2))
       (define my (/ (+ py1 py2) 2))
       (append
        (if (eq? style 'eq)
            (list (line (+ px1 (* 2 nx)) (+ py1 (* 2 ny)) (+ px2 (* 2 nx)) (+ py2 (* 2 ny)))
                  (line (- px1 (* 2 nx)) (- py1 (* 2 ny)) (- px2 (* 2 nx)) (- py2 (* 2 ny))))
            (list (apply line px1 py1 px2 py2 (append (head style) (dash style)))))
        (if (eq? style 'mapsto)
            (list (line (+ px1 (* 4 nx)) (+ py1 (* 4 ny)) (- px1 (* 4 nx)) (- py1 (* 4 ny))))
            '())
        (label a mx my nx ny)
        (label b mx my (- nx) (- ny))))))
  (define node*
    (for*/list ((r nrow) (c ncol) #:when (cell c r))
      (define w (nw c r))
      (define h (nh c r))
      (box! (- (X c) (/ w 2)) (- (Y r) (/ h 2)) (+ (X c) (/ w 2)) (+ (Y r) (/ h 2)))
      (fo (- (X c) (/ w 2) 40) (- (Y r) (/ h 2) 6) (+ w 80) (+ h 12) (cell c r))))
  (define edge* (append-map edge arr*))
  (define (bound f k) (apply f (map (lambda (b) (list-ref b k)) box*)))
  (define x0 (bound min 0))
  (define y0 (bound min 1))
  (define x1 (bound max 2))
  (define y1 (bound max 3))
  (define ym (/ (+ y0 y1) 2))
  (define prefix*
    (if prefix
        (let ((w (* cd-em (em-width prefix))))
          (box! (- x0 26 w) y0 x0 y1)
          (list `(path ((d ,(format "M ~a ~a Q ~a ~a ~a ~a" (n2s (- x0 2)) (n2s (- y0 4))
                                    (n2s (- x0 16)) (n2s ym) (n2s (- x0 2)) (n2s (+ y1 4))))
                        (fill "none") (stroke "currentColor")))
                `(path ((d ,(format "M ~a ~a Q ~a ~a ~a ~a" (n2s (+ x1 2)) (n2s (- y0 4))
                                    (n2s (+ x1 16)) (n2s ym) (n2s (+ x1 2)) (n2s (+ y1 4))))
                        (fill "none") (stroke "currentColor")))
                (fo (- x0 22 w 60) (- ym 15) (+ w 60) 30 prefix #:justify "flex-end")))
        '()))
  (define pad 8)
  (define vx (- (bound min 0) pad))
  (define vy (- (- y0 (if prefix 4 0)) pad))
  (define vw (- (+ (bound max 2) (if prefix 20 0) pad) vx))
  (define vh (- (+ y1 (if prefix 4 0) pad) vy))
  `(svg ((width ,(n2s vw)) (height ,(n2s vh))
         (viewBox ,(format "~a ~a ~a ~a" (n2s vx) (n2s vy) (n2s vw) (n2s vh)))
         (style "display: block; margin: 0.8em auto"))
        (defs () (marker ((id ,id) (viewBox "0 0 10 10") (refX "10") (refY "5")
                          (markerWidth "7") (markerHeight "7") (orient "auto"))
                         (path ((d "M 0 1 L 10 5 L 0 9 z") (fill "currentColor")))))
        ,@edge* ,@prefix* ,@node*))
(define (Diagrams . x*)
  (keyword-apply
   Span '(#:attr*)
   '(((style "display: flex; justify-content: center; align-items: center; flex-wrap: wrap; column-gap: 2.5em")))
   x*))
(define (Square A f B g h C k D #:top [top 'solid] #:bot [bot 'solid] #:top2 [top2 #f] #:bot2 [bot2 #f])
  (Diagram (list (list A B) (list C D))
           (:arr '(0 0) '(1 0) #:a f #:b top2 #:style top)
           (:arr '(0 0) '(0 1) #:a g)
           (:arr '(1 0) '(1 1) #:b h)
           (:arr '(0 1) '(1 1) #:a bot2 #:b k #:style bot)))
(define $s_0^ (_^ $s $0 $prime))
(define $s_1^ (_^ $s $1 $prime))
(define (&trX s a X t) (: s (_ (^^ $-> a) X) t))
(define coalgebra_tutorial.html
  (TnTmPrelude
   #:title "(余)代数与(余)归纳教程"
   #:css "styles.css"
   (H1. "(余)代数与(余)归纳教程")
   (P "Bart Jacobs (Nijmegen大学计算机科学系), Jan Rutten (CWI). "
      "原文标题为" (Q "A Tutorial on (Co)Algebras and (Co)Induction")
      ", 发表于EATCS Bulletin 62 (1997), 第222&ndash;259页.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("coalgebra" "余代数")
     ("coinduction" "余归纳")
     ("constructor / destructor" "构造子 / 解构子")
     ("observer / accessor / mutator" "观察子 / 访问子 / 修改子")
     ("transition map / transition system" "转换映射 / 转换系统")
     ("initial algebra / initiality" "初始代数 / 初始性")
     ("final (terminal) coalgebra / finality" "终余代数 / 终性")
     ("bisimulation / bisimilarity" "双模拟 / 双模拟等价")
     ("congruence" "同余")
     ("non-well-founded set" "非良基集合")
     ("state space" "状态空间")
     ("trace" "迹")
     ("head normal form" "头范式")
     ("minimal realisation" "极小实现")
     ("symbolic dynamics" "符号动力学")
     ("hidden sorted algebra" "隐藏类别代数")
     ("signature / arity" "签名 / 元数")
     ("carrier" "载体")
     ("(co)tupling / (co)projection" "(余)元组化 / (余)投影")
     ("polynomial functor" "多项式函子")
     ("finitely branching" "有限分支的")
     ("invariant" "不变量")
     ("hybrid system" "混成系统")
     ("coinductive proof principle (cpp)" "余归纳证明原理 (cpp)"))
    'align "center")
   (H2 "摘要")
   (P "由一集构造子生成的代数结构" --
      "比如自然数 (由零和后继生成) 或有限列表与树" --
      "在计算机科学中的重要性早已确立. 形式上说, 它们是初始代数. "
      "对于这样的结构, 归纳既用作定义原理, 也用作证明原理. "
      "但也存在一些重要的对偶的" (Q "余代数")
      "结构, 它们并不配备构造子运算, 而是配备有时称为"
      (Q "解构子") "的运算 (也称为观察子, 访问子, 转换映射或修改子). "
      "无穷数据的空间 (例如包括无穷列表和非良基集合) 一般都属于这一类. "
      "一般而言, 具有隐藏的黑盒状态空间, "
      "而用户只能通过指定的(观察子或修改子)运算有限地访问的动态系统, "
      "都是各种各样的余代数. 这样的余代数系统在计算机科学中很常见. "
      "而" (Q "余归纳") "就是在这种余代数语境下的合适技术, "
      "同样既用作定义原理, 也用作证明原理. 后者涉及双模拟. "
      "本教程的目的是对余代数这一相对较新的领域作一简要介绍.")
   (H2. "引论" #:id "introduction")
   (P "代数是数学中一个成熟的部分, 它处理带有满足某些性质的运算的集合, "
      "例如群, 环, 向量空间等等. 它的结果在整个数学和其他科学中都是必不可少的. "
      (Em "泛") "代数是代数的一部分, 它在很高的抽象层次上研究代数结构, "
      "并就其本身研究同态, 子代数, 同余这样的一般概念, 见例如 [17, 48, 70]. "
      "当人们用范畴论的概念和工具来研究代数时, 就在抽象的阶梯上又上了一级. "
      "这一方法导出了关于什么是代数 (函子的代数或单子的代数) "
      "的特别简洁的概念, 见例如 [45]. "
      "我们即将进入的概念世界很大程度上得益于这一范畴论的观点, "
      "但它也从泛代数中汲取灵感, 见例如 [65].")
   (P "一般来说, 某种编程语言中的程序操纵数据. "
      "在过去几十年计算机科学的发展中, 人们逐渐清楚地认识到, "
      "对这些数据作抽象的描述是可取的, "
      "例如这可以确保程序不依赖于它所操作的数据的特定表示. "
      "此外, 这种抽象性也便于正确性证明. "
      "这种愿望导致了代数方法在计算机科学中的使用, 形成了一个称为"
      (Em "代数规约") "或" (Em "抽象数据类型理论")
      "的分支. 其研究对象是数据类型本身, "
      "所使用的是代数中熟知的技术概念. "
      "计算机科学家所使用的数据类型常常是由给定的一集(构造子)运算生成的, "
      "正是由于这个原因, 代数的" (Q "初始性")
      "扮演着如此重要的角色 (这最早在 [26] 中得到明确强调). "
      "更多信息见例如 [19, 71, 70].")
   (P "标准的代数技术已被证明对于捕获计算机科学中所使用的数据结构的各种本质方面是有用的. "
      "但事实证明, 要用代数描述计算中出现的某些本质上动态的结构是困难的. "
      "这样的结构通常涉及状态的概念, 而状态可以以各种方式变换. "
      "对这种基于状态的动态系统的形式化方法一般都使用自动机或转换系统, "
      "经典的早期文献见例如 [60, 53, 50]. "
      "在过去十年中, 人们逐渐认识到, 这种基于状态的系统不应被描述为代数, "
      "而应被描述为所谓的余代数. "
      "它们是代数的形式对偶, 其确切含义将在本教程中阐明. "
      "代数的初始性的对偶性质, 即终性, 对于这样的余代数是至关重要的. "
      "而这样的终余代数所需要的逻辑推理原理不是归纳, 而是余归纳. "
      "并没有某一篇文献把基于状态的动态系统与余代数之间的这一联系 "
      "(连同它的所有分支) 明确表述出来, 但重要的洞见可以在 [21, 69, 5, 25, "
      "40, 1, 2, 51, 15, 58, 63, 64, 61, 20, 37, 35, 34, 67, 65, 38] 中找到. "
      "这个列表并不完整, 也没有公正地对待这一领域的各位贡献者, "
      "但希望它能让读者对其中一些发展有一个印象.")
   (P "余代数和余归纳这些概念仍然相对不为人熟悉, "
      "我们在本教程中的目的是以初等的方式解释它们. "
      "目前可用的入门材料很少, 因为大部分文献已经假定读者对范畴论或"
      "(对偶的)余代数思维方式 (或两者) 有某种程度的熟悉. "
      "作者讲授余代数的经验是, 材料本身通常并不被视为困难, "
      "但需要一种微妙的视角转换 (相对于传统的代数方法), "
      "才能够领会, 识别并运用余代数的概念和技术.")
   (P "在开始之前, 我们应该强调本教程中没有新的(研究)材料. "
      "我们所呈现的一切要么在文献中已知, 要么属于民间传说, "
      "因此我们不声称有任何原创性 (也许除了材料的呈现方式之外). "
      "此外, 我们主要关心的是传达思想, "
      "而不是正确地呈现这些思想的历史发展. "
      "给出参考文献主要是为了提供更多(背景)信息的来源.")
   (P "此外, 我们应该强调, 我们不假定读者具备任何范畴论知识. "
      "我们会经常使用范畴论中典型的图表记号, "
      "但只是为了表达两个函数复合的相等, 这在其他语境中也常常使用. "
      "这只不过是呈现此类信息最高效, 信息量最大的方式. "
      "但是为了充分领会一方面代数与归纳, 另一方面余代数与余归纳之间潜在的对偶性, "
      "需要一些范畴论中的初等概念, 特别是" (Em "函子")
      " (范畴的同态) 的概念, 以及范畴中的" (Em "初始") "对象和"
      (Em "终") " (也称为" (Em "终端") ") 对象的概念. "
      "在这里我们将在我们所工作的具体的集合论背景中解释这些概念, "
      "但我们绝对鼓励有兴趣进一步钻研本教程主题的读者更详细地学习范畴论. "
      "在众多可用的范畴论教材中, 我们推荐 [57, 68, 4] 作为轻松的起点, "
      "[9, 18, 41] 作为更有分量的教材, [42, 13] 作为高级参考书.")
   (P "本教程以第2&ndash;4章中的一些引导性论述开始. "
      "后续各章中的技术材料组织如下."
      (Ol (Li "起点是通常的归纳, 既作为定义原理, 也作为证明原理. "
              "我们将假定读者熟悉归纳, 不仅是在自然数上, "
              "也包括在其他数据类型上, 比如列表, 树或(一般地)项. "
              "真正的第一步是以一种更为抽象的方式, 利用初始性来重新表述通常的归纳 "
              "(见第5章). 更确切地说, 是利用" (Q "函子的代数")
              "的初始性. 这是我们不假定读者熟悉的内容. "
              "因此我们解释运算的签名如何产生某些函子, "
              "以及这些函子的代数如何对应于签名的代数 (或模型) "
              "(由一个集合以及解释这些运算的某些函数构成). "
              "这种用(函子的)代数来描述归纳的方式的优点在于它高度一致, "
              "即它以同样的方式适用于各种(代数)数据类型. "
              "此外, 它可以很容易地对偶化, 从而产生余代数的理论.")
          (Li "(函子的)代数的对偶概念是(函子的)余代数. "
              "它也可以被理解为由一个集合以及其上某些运算构成的模型, "
              "但这些运算的方向与代数中的不同. "
              "初始性的对偶概念是终性, 而这种终性给予我们余归纳, "
              "既作为定义原理, 也作为推理原理. "
              "这一模式与上一点相同, 将在第6章中解释.")
          (Li "最后在第7章中, 我们给出(以终性的术语引入的)"
              "余归纳推理原理的另一种表述, 它利用了双模拟. "
              "双模拟是余代数上在(余代数)运算下适当封闭的关系; "
              "它们可以被理解为同余的对偶, "
              "而同余是在代数运算下封闭的关系. "
              "双模拟论证被用来证明终余代数的两个元素相等, "
              "这要求这两个元素处于某个双模拟关系之中. "
              "这样的论证在并发理论中被大量使用. "
              "我们最后简要讨论在代数和余代数中有意义的各种谓词和关系.")))
   (P "作为初步近似, 我们打算描述的归纳与余归纳之间的对偶性, "
      "可以被理解为(单调函数的)最小不动点与最大不动点之间的对偶性. "
      "这些概念可以推广到函子的最小不动点与最大不动点, "
      "而它们可以恰当地描述为初始代数与终余代数. "
      "上面第1点和第2点中提到的观点可以更明确地表述如下" --
      "暂且不深入技术细节. 我们将要描述的归纳的抽象重新表述是:"
      (Box "归纳 = 对代数使用初始性")
      "一个(某种类型的)代数是" (Em "初始") "的, "
      "如果对于任意(同一类型的)代数, 都存在唯一的代数同态 (保持结构的映射):"
      (DiagramL "(1)" (Uniq '("初始" "代数") '("任意" "代数")))
      "这个原理极其有用. 一旦我们知道某个代数是初始的, "
      "借助这一原理我们就可以定义作用于这个代数上的函数. "
      "初始性涉及唯一存在性, 它有两个方面:")
   (P (B "存在性. ") "这对应于(通常的)归纳" (Em "定义") ".")
   (P (B "唯一性. ") "这对应于归纳" (Em "证明")
      ". 在这样的唯一性证明中, 为了证明作用于初始代数上的两个函数是相同的, "
      "只需证明它们都是(到同一个代数的)同态.")
   (P "这一抽象重新表述的细节将在后文逐步展开.")
   (P "对偶地, 余归纳可以描述为:"
      (Box "余归纳 = 对余代数使用终性")
      "一个(某种类型的)余代数是" (Em "终") "的 (或" (Em "终端")
      "的), 如果对于任意(同一类型的)余代数, 都存在唯一的余代数同态, 如下所示:"
      (DiagramL "(2)" (Uniq '("任意" "余代数") '("终" "余代数")))
      "同样我们有相同的两个方面: 存在性和唯一性, "
      "这一次对应于余归纳定义和余归纳证明.")
   (P "在这一理论中扮演如此突出角色的初始代数和终余代数可以用一种典范的方式描述: "
      "初始代数可以从闭项 (即那些通过反复应用代数的构造子运算而生成的项) 得到, "
      "而终余代数可以从纯粹的观察得到. "
      "后者大概不太为人熟悉, 我们将在下一章中用几个例子加以说明.")
   (H2. "代数现象与余代数现象" #:id "phenomena")
   (P "代数与余代数之间的区别遍及计算机科学, "
      "许多人在许多场合都认识到了这一点, 通常是以数据与机器相对的方式. "
      "一种现代的, 数学上精确的表达这种区别的方式是用代数和余代数. "
      "基本的二分可以描述为" (Em "构造") "与" (Em "观察")
      "的对立. 它出现在进程理论 [50], 数据类型理论 [21, 25, 5, 40] "
      "(包括面向对象编程中的类与对象的理论 [61, 30, 37, 35]), "
      "编程语言的语义 [46] (指称语义与操作语义 [64, 67, 6]) 以及lambda演算 "
      "[58, 59, 20, 31], 自动机理论 [53], 系统理论 [65, 34], "
      "自然语言理论 [10, 62] 以及许多其他领域中.")
   (P "我们假定读者熟悉(通常的)归纳定义和归纳证明. "
      "作为一个典型的例子, 对于一个固定的数据集合" $A
      ", 考虑由" $A "的元素构成的有限序列 (列表) 的集合"
      (&= $A^* (&list $A))
      ". 我们可以通过以下两个子句归纳地定义一个长度函数"
      (func $len $A^* $NN) ":"
      (MB (split8 (&= (&len $nil0) $0)
                  (Txt "以及")
                  (&= (&len (&d* $a $sigma)) (&+ $1 (&len $sigma)))))
      "对所有" (∈ $a $A) "和" (∈ $sigma $A^*) "成立. 这里我们用记号"
      (∈ $nil0 $A^*) "表示空列表 (有时称为" $nil "), 用"
      (&d* $a $sigma) " (有时写作" (&cons $a $sigma) ") 表示在"
      (∈ $sigma $A^*) "前面加上" (∈ $a $A) "所得到的列表. "
      "正如我们后面将看到的, 这个长度函数" (func $len $A^* $NN)
      "的定义可以看作上面的初始性图表 (1) 的一个实例.")
   (P "要用一个典型的归纳证明来证明谓词" (&sube $P $A^*)
      "对所有列表成立, 需要我们证明归纳假设"
      (MB (split8 (app $P $nil0)
                  (Txt "以及")
                  (&=> (app $P $sigma) (app $P (&d* $a $sigma)))))
      "对所有" (∈ $a $A) "和" (∈ $sigma $A^*) "成立. "
      "例如, 用这种方式可以证明"
      (&= (&len (&d* $sigma $a)) (&+ $1 (&len $sigma)))
      ", 只需取"
      (&= $P (setI (∈ $sigma $A^*)
                   (: $forall (∈ $a $A) $. (&= (&len (&d* $sigma $a))
                                               (&+ $1 (&len $sigma)))))) ". "
      "(本质上, 这种归纳证明方法说的是" $A^* "没有真子代数.) "
      "在这种(代数的)背景下, 我们本质性地利用了这样一个事实: "
      $A "的元素构成的所有有限列表都可以由两个运算"
      (∈ $nil $A^*) "和" (func $cons (&c* $A $A^*) $A^*)
      "构造出来. 同上, 我们也把" $nil "写作" $nil0 ", 把"
      (&cons $a $sigma) "写作" (&d* $a $sigma) ".")
   (P "接下来我们通过勾勒一些相关的例子来描述一些典型的余代数现象. "
      "描述这些例子时出现的许多问题将在后面各章中更详细地解释.")
   (P "(i) 考虑一台带有一个(外部)按钮和一盏灯的黑盒机器 (或进程). "
      "仅当按钮被按下时, 机器才执行某个动作. "
      "而仅当机器停止运转 (即到达了某个终止状态) 时, 灯才会亮起; "
      "在那种情况下, 按下按钮就不再有任何效果. "
      "这样一台机器外部的客户无法直接观察机器的内部状态, "
      "而只能通过按钮和灯来观察它的行为. "
      "在这个简单(但典型)的情形下, 关于机器的某个特定状态, "
      "能被直接观察到的一切就是灯是否亮着. "
      "但用户可以反复进行这个实验, "
      "并记录下由按下按钮所引起的状态改变之后的观察结果"
      "{原注: 假定这种按下按钮的动作是瞬间发生的, 因此这些动作的发生总是有一个次序.}. "
      "在这种情形下, 用户可以观察到他(她)必须按多少次按钮才能让灯亮起. "
      "这可能是零次 (如果灯已经亮着), " (∈ $n $NN)
      "次, 或者无穷多次 (如果机器一直运转下去而灯永远不亮).")
   (P "从数学上说, 我们可以用一个集合" $X
      "来描述这样的机器, 我们把它理解为机器未知的状态空间, 其上有一个函数"
      (MB (func $button $X (&union (setE $*) $X)))
      "其中" $* "是一个不在" $X "中出现的新符号. 在一个特定的状态"
      (∈ $s $X) "下, 应用函数" $button -- "它对应于按下按钮" --
      "有两种可能的结果: 要么" (&= (&button $s) $*)
      ", 意味着机器停止运转并且灯亮起, 要么"
      (∈ (&button $s) $X) ". 在后一种情况下, "
      "机器由于按钮被按下而转移到了下一个状态. "
      "(而在这个下一状态中, 按钮可以再次被按下.) 上面的序对"
      (tu0 $X (func $button $X (&union (setE $*) $X)))
      "是余代数的一个例子.")
   (P "如上所述的反复观察所产生的可观察行为给出集合"
      (&= $NN-bar (&union $NN (setE $inf)))
      "的一个元素, 它描述了为了让灯亮起必须按下按钮的次数. "
      "实际上, 我们可以把这种行为描述为一个函数"
      (func $beh $X $NN-bar)
      ". 正如我们后面将看到的, 它可以作为终性图表 (2) 的一个实例得到.")
   (P "(ii) 让我们考虑一台稍有不同的机器, 它有两个按钮: "
      $value "和" $next ". 按下" $value
      "按钮会给出内部状态的某种可见的指示 (或属性) (例如在显示屏上), "
      "其取值于一个数据集合" $A ", 而不影响内部状态. "
      "(因此连续按两次" $value "会得到同样的结果.) 按下" $next
      "按钮, 机器会转移到另一个状态 (其值又可以被查看). "
      "抽象地说, 这台新机器可以描述为一个余代数"
      (MB (func (tupa0 $value $next) $X (&c* $A $X)))
      "其中状态空间为" $X ". 我们能观察到的这种机器的行为如下: "
      "在按下" $next "按钮" (∈ $n $NN) "次之后读取值. "
      "这得到数据集合" $A "的元素构成的无穷序列"
      (∈ (tu0 $a_0 $a_1 $a_2 $..h) (^ $A $NN))
      ", 其中元素" $a_i "描述了按下" $next "按钮" $i "次之后的" $value
      ". 对每个状态" (∈ $s $X) "观察这种行为, 就给出一个函数"
      (func $beh $X (^ $A $NN)) ", 它可以描述为 (2) 的一个实例.")
   (P "(iii) 上一个例子正把我们引向对面向对象语言中的类的余代数描述. "
      "假设我们想要捕获一个类的本质方面, 这个类由(实)平面上的点构成, "
      "这些点可以被客户四处移动. 在这种情形下, 我们当然需要两个属性按钮"
      (func $first $X $RR) "和" (func $second $X $RR)
      ", 当被按下时, 它们告诉我们属于这个类的一个点的第一个和第二个坐标. "
      "和以前一样, " $X "扮演隐藏的状态空间的角色, 而" $X
      "的元素被看作这个类的对象 (因此一个对象被等同于一个状态). "
      "此外我们还需要一个按钮 (或者用面向对象的术语来说, 方法) "
      (func $move (&c* $X (@c* $RR $RR)) $X)
      ", 它需要两个参数 (对应于第一个和第二个坐标的变化). 这个"
      $move "运算允许我们以某种方式改变状态, 方式取决于参数的值. "
      $move "方法可以等价地描述为一个函数"
      (func $move $X (^ $X (@c* $RR $RR)))
      ", 它以状态为唯一的参数, 并给出一个从参数到状态的函数"
      (&-> (@c* $RR $RR) $X) ".")
   (P "作为这样一个类的客户, 我们对实现的实际细节 "
      "(状态空间" $X "究竟是什么样子) 不感兴趣, "
      "只要行为是由以下两个方程决定的:"
      (eqn* ((&first (&move $s (tu0 $d1 $d2))) $= (&+ (&first $s) $d1))
            ((&second (&move $s (tu0 $d1 $d2))) $= (&+ (&second $s) $d2)))
      "它们用原来的坐标和移动的参数来描述移动之后的第一个和第二个坐标. "
      "这样的方程可以看作是对可观察行为的约束.")
   (P "面向对象方法的一个重要方面是, 类是围绕一个隐藏的状态空间构建的, "
      "这个状态空间只能通过某些指定的运算来观察和修改. "
      "用户对实际实现的细节不感兴趣, 而只对所实现的行为感兴趣. "
      "这就是为什么我们用未知的状态空间" $X "对类所作的黑盒描述是恰当的.")
   (P "这样一个类 (作为抽象机器) 的三个按钮可以合并为单个函数"
      (MB (func (tupa0 $first $second $move) $X
                  (&c* $RR $RR (^ $X (@c* $RR $RR)))))
      "它构成状态空间" $X "上的一个余代数. "
      "在这种情况下可观察行为非常简单. "
      "它由第一个和第二个坐标的值构成, 因为只要我们知道了这些值, "
      "也就知道了未来的可观察行为: 我们所能引起的唯一的状态改变是通过"
      $move "按钮; 但它的可观察效果由上面两个方程决定. "
      "因此我们关于一个状态能观察到的东西是由直接观察得到的, "
      "反复观察并不产生新的信息. 因此我们的行为函数具有形式"
      (func $beh $X (&c* $RR $RR))
      ", 并且又一次是 (2) 的一个实例. 用自动机理论的术语来说, 可以称空间"
      (&c* $RR $RR) "为所规定的行为的极小实现 (或实现).")
   (P "(iv) 我们回到有两个按钮的第二个例子"
      (func (tupa0 $value $next) $X (&c* $A $X))
      ". 这个例子也可以理解为一个确定性转换系统: 对于状态"
      (∈ $s $s^ $X) "以及可观察的值" (∈ $a $A) ", 记"
      (MB (split8 (&step $s $a $s^)
                  (Txt "当且仅当")
                  (: (&= (&value $s) $a) (Mtext "&nbsp;且&nbsp;")
                     (&= (&next $s) $s^)) "."))
      "我们把" (&step $s $a $s^) "读作: 在状态" $s "下我们可以观察到"
      $a ", 然后进入" $s^ ". 在这个转换系统中, 一个状态" (∈ $s $X)
      "的观察的迹" (&Tr $s) "为"
      (MB (split8 (&= (&Tr $s) (tu0 $a_1 $a_2 $..h))
                  (Txt "其中")
                  (: (&step $s $a_1 $s_1) (^^ $-> $a_2) $s_2 $..c)))
      "它就是 (ii) 中所确定的状态" (∈ $s $X) "的可观察行为"
      (∈ (&beh $s) (^ $A $NN)) "的序列. " $s "的后继状态" $s_i
      "是完全确定的, 因为我们有一台确定性的机器, 只允许一个下一状态.")
   (P "(v) 考虑一个一般的, 不一定确定的转换系统"
      (tu0 $X $A $->) ", 其中" $-> "是" (&c* $X $A $X)
      "的一个子集. 它可以利用幂集" $PPPP
      "等价地描述为余代数的形式, 即描述为一个函数"
      (MB (func $alpha $X (&cong (P* (&c* $A $X)) (^ (P* $X) $A))) ".")
      "这种等价性基于: "
      (&<=> (∈ (tu0 $a $t) (app $alpha $s)) (&step $s $a $t))
      ". 上一点中提到的(确定性)转换系统是每个" (Q "后继集")
      (app $alpha $s) "都是单元集的特例. 这样一个一般的转换系统"
      $alpha "也可以理解为以集合" $A
      "为输入字母表的非确定性自动机 (的转换函数).")
   (P "这样一个转换系统的标签" (∈ $a $A) "被看作是可观察的. "
      "那么, 什么是合适的观察域呢? 这是一个困难的问题. "
      "我们不会给出完整的回答, 而只是提及其中的一些困难, 勾勒解决方案, "
      "并给出参考文献以供了解进一步的细节. "
      "首先, 我们考虑上述转换系统的一种变体, 它由如下形式的映射给出:"
      (MB (func $alpha $X (&= (&star (@c* $A $X)) (&list (&c* $A $X)))))
      "在这种情况下, 我们可以从一个状态" (∈ $s $X)
      "转移到由标签和下一状态构成的有序序列"
      (∈ (app $alpha $s) (&star (@c* $A $X))) ", 比如说具有形式"
      (&= (app $alpha $s) (tupa0 (tu0 $a_1 $s_1) $..h (tu0 $a_n $s_n)))
      ". 而我们可以对所有这些" $s_i
      "继续这一过程. 由此产生的观察空间由所有可能无穷的, 以"
      $A "为标签的树构成, 树的每个结点有有限多个有序的分支. "
      "我们将在" (Ref "list-coalgebra") "中回到这样的余代数.")
   (P "下一步, 考虑如下形式的转换系统"
      (MB (func $alpha $X (app $PPPP_f (&c* $A $X))))
      "它们是有限非确定的, 意思是对于每个状态" (∈ $s $X)
      "{译注: 原文此处写作" (Q "each set") ", 应为" (Q "each state")
      "的笔误.}, 只有有限多个满足" (&step $s $a $t) "的序对" (tu0 $a $t)
      " (它们不再是有序的). 有人或许会认为现在观察空间就是所有(可能无穷的)"
      "以" $A "为标签且具有有限多个(无序)分支的树的集合, "
      "但情况更为微妙. 问题在于对于一个状态" $s
      ", 可能存在两个具有相同标签的转换" (&step $s $a $t_1) "和"
      (&step $s $a $t_2) ", 而它们是否导致相同的观察 "
      "(从而应该被等同) 尚不清楚. 在前一种情形下 (用"
      (&star (@c* $A $X)) "而非" (app $PPPP_f (&c* $A $X))
      "), 这个问题不会出现, 因为这样的转换是有序序列的不同分量. "
      "实际上, 对于形如" (&-> $X (app $PPPP_f (&c* $A $X)))
      "的转换系统, 合适的观察空间可以通过把转换系统"
      (&-> $X (&star (@c* $A $X)))
      "的观察空间关于双模拟作商来构造, 范畴论方面的细节见 [8], "
      "更多解释亦可见 [64]. 关于这个函子的双模拟将在"
      (Ref "bisim-finite-powerset") "中描述.")
   (P "剩下的是任意的, 不一定有限非确定的转换系统"
      (&-> $X (P* (&c* $A $X)))
      "这种一般情形. 正如我们将在下面看到的, 我们所描述的观察空间是终余代数. "
      "一般地将证明, 这样的余代数是同构" (&cong $X (P* (&c* $A $X)))
      ". 一个简单的基数论证表明这样的同构是不存在的 (对于非空集合"
      $A "). 因此在通常集合的世界中, 不存在这样的观察空间. "
      "然而, 在非良基集合和类的世界中, 这样的空间确实存在, "
      "并且它在赋予各种进程运算符意义的过程中扮演着重要的角色, "
      "见 [1, 2, 64, 67].")
   (P "(vi) 在第二个例子的另一种变体中, 我们可以考虑一台带有两个按钮"
      (func (tupa0 $value $next) $X (&c* $A $X))
      "的机器, 同上, 但它具有随时间的自主活动. "
      "我们的意思是, 随着时间的推移, 机器可以执行动作 (并因此改变其状态), "
      "而无需有人按下按钮. 因此, 如果在某个阶段机器处于状态"
      (∈ $s $X) ", 那么在经过长度为"
      (∈ $alpha (&= $RR>=0 (setI (∈ $x $RR) (&>= $x $0))))
      "的一段没有按下任何按钮的时间间隔之后, 机器可能处于一个不同的状态"
      (∈ $s^ $X) " (依赖于" $alpha
      "{原注: 描述对" $alpha "的函数依赖的典范方式是通过所谓的幺半群作用"
      (func $mu (&c* $X $RR>=0) $X) ", 它满足"
      (&= (appl $mu $s $0) $s) "以及"
      (&= (appl $mu $s (&+ $alpha $beta))
          (appl $mu (appl $mu $s $alpha) $beta))
      ", 见 [36].}). 这样一种时间对状态的作用, "
      "与作用于状态上的(余代数)运算" (&cm $value $next)
      "结合在一起, 可以用于混成系统的抽象描述, "
      "混成系统结合了离散行为和连续行为. "
      "在这种情形下我们能够进行的观察具有如下形式: 以长度为"
      (&cm $alpha_1 $..h $alpha_n) "的时间间隔按下" $next "按钮"
      (∈ $n $NN) "次之后, 再经过长度为" $beta
      "的时间间隔, 我们看到" $A "中的某个值. 这给出一个观察空间"
      (MB (&= (^ $A (&c* (&star (@ $RR>=0)) $RR>=0))
              (^ $A (^ (@ $RR>=0) $+))) ".")
      "而相应的行为函数" (func $beh $X (^ $A (^ (@ $RR>=0) $+)))
      "构成一个如 (2) 中那样的合适的同态.")
   (P "(vii) 由终性图表 (2) 给出的模式的另一个例子涉及 "
      "(无类型) lambda项的Böhm树的定义, 见 [7, 10.1.3和10.1.4]. "
      "简言之, 一个" $lambda "项" $M "的Böhm树" (&BT $M)
      "按如下方式得到. 首先查明" $M "是否具有头范式. 如果没有, 那么"
      (&BT $M) "由单个无标签的结点构成. 如果" $M
      "确实具有头范式{译注: 原文此处写作" (Q "normal form")
      ", 根据上下文应为head normal form.}, 比如说具有形式"
      (: $lambda (^^ $x $rarr) $. (split1 $y $M_1 $..c $M_n)) ", 则令"
      (MB (&= (&BT $M)
              (pare (Mtable #:attr* '((columnspacing "1em"))
                            (Mtr (Mtd) (Mtd (: $lambda (^^ $x $rarr) $. $y)) (Mtd))
                            (Mtr (Mtd (Mo "&#8601;")) (Mtd (Mo "&darr;")) (Mtd (Mo "&#8600;")))
                            (Mtr (Mtd (&BT $M_1)) (Mtd $..h) (Mtd (&BT $M_n)))))))
      "这样一棵树可以看作是由关于" $lambda "项" $M
      "的观察产生的. 关于这样一个项能观察到的是它的抽象变量和头变量 (如果有的话). "
      "于是取Böhm树的运算" (app $BT $dummy)
      "可以看作是一个如 (2) 中那样的函数, 从lambda项 (模"
      $beta "等价) 的集合到一个合适的观察空间 "
      "(由以变量序列为标签, 具有有限多个分支的可能无穷的树构成)"
      "{原注: 在私人交流中, [7] 的作者Henk Barendregt说, "
      "在写下Böhm树的这个定义的时候, 他对这个定义的本性感到有些不安. "
      "他把它看作一个可能无穷的过程, 而这个过程在每个有限阶段都是良定义的. "
      "他强调 (见" (I "loc. cit.") "第216页的评注 (ii)) "
      "这当然不是一个归纳定义. 确实, 它是一个余归纳定义!}.")
   (P "(viii) 有趣的余代数的其他例子可以通过给底层的状态集合配备额外的结构来得到. "
      "例如, 一个一维离散时间动力系统" (tu0 $X $f) "由一个完备度量空间"
      $X " (带有距离函数" (_ $d $X) ") 以及一个连续函数"
      (func $f $X $X) "构成, 后者描述了系统的动态行为. "
      "这样的系统出现在例如种群生物学和物理学中. "
      "动力系统理论的主题之一是对" (Em "轨道") "的系统研究: 如果"
      (∈ $x $X) ", 那么它的轨道是集合"
      (MB (&= (ang0 $x)
              (setE $x (app (^ $f (@ $1)) $x) (app (^ $f (@ $2)) $x)
                    (app (^ $f (@ $3)) $x) $..h)) ",")
      "其中" (&= (app (^ $f (@ (&+ $n $1))) $x)
                 (app $f (app (^ $f (@ $n)) $x)))
      ". 用余代数的术语来说, " $x "的轨道恰好是" (tu0 $X $f)
      "包含" $x "的最小子系统 (即子余代数). "
      "要处理的问题例如有: 一个点" $x "是否是周期的 (对某个"
      (&>= $n $0) "有" (&= $x (app (^ $f (@ $n)) $x))
      "); 是否存在许多这样的周期点, 它们在" $X
      "上是如何分布的 (例如, 它们是否构成一个稠密子集?); "
      "以及如果我们知道" $x "和" $y "是接近的, 即"
      (appl (_ $d $X) $x $y) "很小, 那么轨道" (ang0 $x) "和"
      (ang0 $y) "是否相似. 事实证明, "
      "动力系统领域中用来回答其中一些问题的至少一种重要技术, 即所谓的"
      (Em "符号动力学") " (参见 [11]), "
      "可以在余代数理论中得到优雅的描述, "
      "其中用到了来自度量domain理论 [3, 63] 的技术等. "
      "感兴趣的读者可以参考 [65] 了解进一步的细节, "
      "这些超出了本教程的范围.")
   (P "在这一系列余代数的例子中, 我们每次都看到一个状态空间" $X
      ", 我们对它不作任何假定. 在这个状态空间上定义了一个函数, "
      "它常常由不同的分量构成, 这些分量要么允许我们直接观察状态空间的某个方面, "
      "要么允许我们转移到下一个状态. "
      "我们对这个状态空间的访问是有限的, "
      "意思是我们只能通过这些指定的运算来观察或修改它. "
      "在这种情形下, 关于一个特定的状态我们所能描述的一切就是它的行为, "
      "而行为是通过进行相继的观察而产生的. "
      "这将导向状态的双模拟等价这一概念: "
      "它对两个状态所表达的是, 我们无法通过我们所掌握的运算区分它们, "
      "也就是说它们" (Q "就我们所能看到的而言是相等的")
      ". 但这并不意味着这些状态作为" $X
      "的元素也是相同的. 双模拟等价是一个重要的, 典型的余代数概念.")
   (P "上面的例子意在提示代数中的构造与余代数中的观察之间的区别. "
      "这种区别将在下面更形式地描述. "
      "在实践中, 区分代数方面与余代数方面并不总是直截了当的, "
      "原因有以下两个."
      (Ol (Li "某些抽象的运算, 比如" (&-> (&c* $X $A) $X)
              ", 既可以看作代数的, 也可以看作余代数的. "
              "从代数上说, 这样的运算允许我们从给定的" $X "中的元素和"
              $A "中的参数出发, 构建" $X "中新的元素. "
              "从余代数上说, 这个运算常常利用函数类型以等价的形式"
              (&-> $X (^ $X $A))
              "{译注: 原文此处写作" (Q "from") ", 应为"
              (Q "form") "的笔误.} 呈现. 此时它被看作作用于状态空间"
              $X "之上, 并对每个状态给出一个从" $A "到" $X
              "的函数, 该函数对" $A "中的每个参数元素产生一个下一状态. "
              "上下文应该能说明哪种观点占主导. 但是形如"
              (&-> $A $X) "的运算肯定是代数的 (因为它们告诉我们如何把元素放进"
              $X "), 而形如" (&-> $X $A)
              "的运算是余代数的 (因为它们给出对" $X
              "的元素成立的可观察的属性值). "
              "在这一点上更进一步的复杂之处在于, 在一个初始代数" $X
              "上, 可能存在形如" (&-> $X $A)
              "的, 借助初始性得到的运算. 一个例子是列表上的长度函数. "
              "这样的运算是导出的, 并不是代数(的定义)中不可分割的一部分. "
              "对偶地, 在一个终余代数" $X "上可能存在导出的运算"
              (&-> $A $X) ".")
          (Li "代数结构和余代数结构可能出现在不同的层次上. "
              "例如, 人们可以从描述其应用领域的某些代数开始. "
              "在这些代数之上, 可以有作为余代数的某些动态系统 (进程), "
              "它们涉及这些代数 (例如作为属性的陪域). "
              "而这样的余代数系统又可能存在于一个进程代数之中."))
      "这种把余代数层叠在代数之上的具体例子由Plotkin的所谓结构化操作语义 [60] 给出. "
      "它涉及一个描述某种语言的操作语义的转换系统 (一个余代数), "
      "其转换规则是通过对该语言的项的结构进行归纳给出的. "
      "后者意味着该语言的项的集合被用作(初始)代数. "
      "对这一视角的研究见 [64, 67]. 隐藏类别代数, 见 [23, 22, 14, 24, 44], "
      "可以看作是其他的例子: 它们涉及带有" (Q "不可见")
      "类别的" (Q "代数") ", 这些类别扮演着状态空间的(余代数)角色. "
      "余归纳被用来对这样的隐藏状态空间进行推理, 见 [24].")
   (H2. "归纳定义与余归纳定义" #:id "definitions")
   (P "在上一章中我们看到, " (Q "构造子") "运算和" (Q "解构子/观察子")
      "运算分别对代数和余代数扮演着重要的角色. "
      "构造子告诉我们如何生成我们的(代数的)数据元素: 空列表构造子"
      $nil "和前缀运算" $cons "生成所有的有限列表. "
      "而解构子 (或观察子, 或转换函数) 告诉我们关于我们的数据元素能观察到什么: "
      $head "和" $tail "运算告诉我们关于无穷列表的一切: " $head
      "给出一个直接的观察, 而" $tail "返回一个下一状态.")
   (P "一旦我们意识到构造与观察之间的这种对偶性, "
      "就很容易看出归纳定义与余归纳定义之间的区别 "
      "(相对于给定的构造子和解构子的集合):"
      (Box "在函数" $f "的" (Em "归纳定义") "中," (Br)
           "我们定义" $f "在所有构造子上的值.")
      "以及:"
      (Box "在函数" $f "的" (Em "余归纳定义") "中," (Br)
           "我们定义所有解构子在每个结果" (app $f $x) "上的值.")
      "这样的余归纳定义决定了每个" (app $f $x) "的可观察行为.")
   (P "我们将通过一些例子来说明归纳定义和余归纳定义, "
      "这些例子涉及固定的数据集合" $A "上的有限列表 (带有构造子" $nil "和"
      $cons ") 和无穷列表 (带有解构子" $head "和" $tail
      "), 同上一章. 我们假定归纳定义是众所周知的, "
      "因此只提两个平凡的例子: (前面提到过的) 从有限列表到自然数, 给出长度的函数"
      $len ", 以及从有限列表到布尔值" (setE $true $false)
      ", 告诉我们一个列表是否为空的函数" $empty? ":"
      (MB (split8 (Cases ((&= (&len $nil) $0))
                         ((: (&= (&len (&cons $a $sigma)) (&+ $1 (&len $sigma))) ".")))
                  (Cases ((&= (&empty? $nil) $true))
                         ((: (&= (&empty? (&cons $a $sigma)) $false) ".")))))
      "在这样的归纳定义中, 典型的情况是左边的构造子出现在我们所定义的函数的"
      (Q "里面") ".")
   (P "我们转向余归纳定义的例子 (在无穷列表上, 比如说类型为" $A
      "的无穷列表). 如果我们有一个函数" (func $f $A $A)
      ", 那么我们想要定义" $f "的一个扩张" (&ext $f)
      ", 它通过逐分量地应用" $f
      "把一个无穷列表映射为一个无穷列表. "
      "根据上面的余归纳定义模式, 我们必须给出解构子" $head "和" $tail
      "在序列" (app (&ext $f) $sigma) "上的值. 它们应该是:"
      (MB (Cases ((&= (&head (app (&ext $f) $sigma)) (app $f (&head $sigma))))
                 ((&= (&tail (app (&ext $f) $sigma)) (app (&ext $f) (&tail $sigma))))))
      "这里我们清楚地看到, 在左边, 我们所定义的函数出现在解构子的"
      (Q "里面") ". 在这个阶段还不清楚" (&ext $f)
      "是否是良定义的, 但这不是我们此刻所关心的.")
   (P "或者, 利用上一章例子 (iv) 中的转换关系记号, 我们可以把"
      (&ext $f) "的定义写作:"
      (MB (&rule (&step $sigma $a $sigma^)
                 (&step (app (&ext $f) $sigma) (app $f $a) (app (&ext $f) $sigma^)))))
   (P "接下来, 假设我们想要定义一个运算" $odd
      ", 它接受一个无穷列表, 产生一个新的无穷列表, "
      "后者(按顺序)包含原列表中所有出现在奇数编号位置上的元素. "
      "稍加思考就会得到以下的定义子句."
      (MB (Cases ((&= (&head (&odd $sigma)) (&head $sigma)))
                 ((&= (&tail (&odd $sigma)) (&odd (&tail (&tail $sigma)))))))
      "或者, 用转换关系记号:"
      (MB (&rule (: (&step $sigma $a $sigma^) (^^ $-> $a^) $sigma^^)
                 (&step (&odd $sigma) $a (&odd $sigma^^)))))
   (P "让我们确信这个定义给出了我们想要的东西. 第一个子句说列表"
      (&odd $sigma) "的第一个元素是" $sigma "的第一个元素. "
      (&odd $sigma) "中的下一个元素是"
      (&head (&tail (&odd $sigma))) ", 它可以如下计算:"
      (MB (&= (&head (&tail (&odd $sigma)))
              (&head (&odd (&tail (&tail $sigma))))
              (&head (&tail (&tail $sigma)))) ".")
      "因此" (&odd $sigma) "中的第二个元素是" $sigma
      "中的第三个元素. 不难证明, 对于" (∈ $n $NN) ", "
      (&head (app (Iter $tail $n) (&odd $sigma))) "与"
      (&head (app (Iter $tail (&i* $2 $n)) $sigma)) "相同.")
   (P "以类似的方式, 我们可以余归纳地定义一个函数" $even
      ", 它保留所有偶数位置上的元素. 但把" $even "定义为"
      (&= $even (&compose $odd $tail)) "要容易得多.")
   (P "作为另一个例子, 我们考虑把两个无穷列表" (&cm $sigma $tau)
      "合并为单个列表, 方法是轮流从" $sigma "和" $tau
      "中取元素, 比如说从" $sigma "开始. 这样一个函数" $merge
      "的余归纳定义需要解构子" $head "和" $tail "在"
      (&merge $sigma $tau) "上的结果. 它们给出如下:"
      (MB (Cases ((&= (&head (&merge $sigma $tau)) (&head $sigma)))
                 ((&= (&tail (&merge $sigma $tau)) (&merge $tau (&tail $sigma))))))
      "用转换系统记号, 这个定义看起来如下."
      (MB (&rule (&step $sigma $a $sigma^)
                 (&step (&merge $sigma $tau) $a (&merge $tau $sigma^)))))
   (P "现在可以证明, " $sigma "的第" $n "个元素作为" (&merge $sigma $tau)
      "中的第" (&i* $2 $n) "个元素出现, 而" $tau "的第" $n "个元素作为"
      (&merge $sigma $tau) "中的第" (@+ (&i* $2 $n) $1) "个元素出现:"
      (eqn* ((&head (app (Iter $tail (&i* $2 $n)) (&merge $sigma $tau)))
             $= (&head (app (Iter $tail $n) $sigma)))
            ((&head (app (Iter $tail (&+ (&i* $2 $n) $1)) (&merge $sigma $tau)))
             $= (&head (app (Iter $tail $n) $tau))))
      "{译注: 原文此处写作" (app (Iter $tail (&i* $2 $n)) (tu0 $sigma $tau))
      ", 漏掉了" $merge ".}")
   (P "我们也可以定义一个函数" (appl (_ $merge (&cm $2 $1)) $sigma $tau)
      ", 它对" $tau "的每个元素取" $sigma
      "的两个元素. 我们把这个函数留作给感兴趣的读者的练习"
      "{原注: 如果不想要提示, 就请在这里停止阅读... "
      "首先, 给出一个函数" (appl (Sf "merge3") $sigma $tau $rho)
      "的余归纳定义, 它以轮转的方式合并三个无穷列表.}.")
   (P "我们想要证明的一个显然的结果是: 把列表" $sigma
      "中奇数位置和偶数位置上的元素构成的列表合并, 就得到原列表" $sigma
      ". 也就是说: " (&= (&merge (&odd $sigma) (&even $sigma)) $sigma)
      ". 从上面所看到的, 我们可以容易地计算出两边的第" $n "个元素相等:"
      (eqn* ((&head (app (Iter $tail $n) (&merge (&odd $sigma) (&even $sigma))))
             $= (Cases ((&head (app (Iter $tail $m) (&odd $sigma)))
                        (If (&= $n (&i* $2 $m))))
                       ((&head (app (Iter $tail $m) (&even $sigma)))
                        (If (&= $n (&+ (&i* $2 $m) $1))))))
            ($ $= (Cases ((&head (app (Iter $tail (&i* $2 $m)) $sigma))
                          (If (&= $n (&i* $2 $m))))
                         ((&head (app (Iter $tail (&+ (&i* $2 $m) $1)) $sigma))
                          (If (&= $n (&+ (&i* $2 $m) $1))))))
            ($ $= (: (&head (app (Iter $tail $n) $sigma)) ".")))
      "然而, 有一种更优雅的余归纳证明技术, 后面将会介绍: 在"
      (Ref "odd-even-merge") "中使用唯一性" -- "基于终性图表 (2)" --
      ", 以及在" (Ref "bisimulation") "的开头使用双模拟.")
   (H2. "积, 余积与幂集的函子性" #:id "functoriality")
   (P "在本文余下的部分中, 我们将把到目前为止所讨论的东西放进一个一般的框架中. "
      "要恰当地做到这一点, 需要一定量的范畴论. "
      "我们并不打算在最高的抽象层次上, 充分利用范畴论来描述相关的内容. "
      "相反, 我们将主要使用通常的集合. "
      "也就是说, 我们将在由集合和函数构成的范畴所给出的论域中工作. "
      "我们确实需要的是, 集合上的许多运算是" (Q "函子性的")
      ". 这意味着它们不仅作用于集合, 也以一种恰当的方式作用于集合之间的函数. "
      "这在计算机科学文献中是熟悉的, 只不过不是用范畴论的术语, 而是用"
      (Q "map") "的术语. 例如, 如果" (&= (&list $A) $A^*)
      "描述集合" $A "的元素构成的有限列表的集合, 那么对于一个函数"
      (func $f $A $B) ", 我们可以定义相应的列表集合之间的一个函数"
      (&-> (&list $A) (&list $B)) ", 它通常被称为"
      (&map_list $f)
      "{原注: 在范畴论文献中, 人们对函子在对象上的作用和在态射上的作用使用同一个名字; "
      "这导致了对这个函数" (&map_list $f) "使用记号" (&list $f) "或"
      (&star $f) ".}. 它通过逐元素地应用" $f ", 把" $A "的元素构成的有限列表"
      (tu0 $a_1 $..h $a_n) "送到" $B "的元素构成的列表"
      (tu0 (app $f $a_1) $..h (app $f $a_n)) ". 不难证明这个" $map_list
      "运算保持恒等函数和复合函数, 即"
      (&= (&map_list (id_ $A)) (id_ (&list $A))) "以及"
      (&= (&map_list (&compose $g $f)) (&compose (&map_list $g) (&map_list $f)))
      ". 这种对恒等和复合的保持就是我们上面提到的" (Q "恰当")
      ". 在本章中, 我们集中讨论几个基本运算的这种函子性, "
      "比如积, 余积 (无交并) 和幂集. 后面各章将会用到它.")
   (P "我们回忆一下, 对于两个集合" (&cm $X $Y) ", 笛卡尔积"
      (&c* $X $Y) "是序对的集合"
      (MB (&= (&c* $X $Y)
              (setI (tu0 $x $y) (: (∈ $x $X) (Mtext "&nbsp;且&nbsp;") (∈ $y $Y)))) ".")
      "于是有显然的投影函数" (func $pi (&c* $X $Y) $X) "和"
      (func $pi^ (&c* $X $Y) $Y) ", 由" (&= (appl $pi $x $y) $x) "和"
      (&= (appl $pi^ $x $y) $y) "给出. 此外, 对于函数" (func $f $Z $X)
      "和" (func $g $Z $Y) ", 存在唯一的" (Q "序对函数")
      (func (tupa0 $f $g) $Z (&c* $X $Y)) "满足"
      (&= (&compose $pi (tupa0 $f $g)) $f) "和"
      (&= (&compose $pi^ (tupa0 $f $g)) $g) ", 即对于" (∈ $z $Z) "有"
      (∈ (&= (app (tupa0 $f $g) $z) (tu0 (app $f $z) (app $g $z))) (&c* $X $Y))
      ". 注意" (&= (tupa0 $pi $pi^) (func $id (&c* $X $Y) (&c* $X $Y)))
      ", 并且对于函数" (func $h $W $Z) "有"
      (&= (&compose (tupa0 $f $g) $h)
          (func (tupa0 (&compose $f $h) (&compose $g $h)) $W (&c* $X $Y))) ".")
   (P "有趣的是, 积运算" (&\|-> (tu0 $X $Y) (&c* $X $Y))
      "不仅适用于集合, 也适用于函数: 对于函数" (func $f $X $X^) "和"
      (func $g $Y $Y^) ", 我们可以由" (&\|-> (tu0 $x $y) (tu0 (app $f $x) (app $g $y)))
      "定义一个函数" (&-> (&c* $X $Y) (&c* $X^ $Y^))
      "{译注: 原文此处写作" (&-> (&c* $X $X^) (&c* $Y $Y^)) ", 应为笔误.}. "
      "人们把这个函数写作" (func (&c* $f $g) (&c* $X $Y) (&c* $X^ $Y^))
      ", 由此符号" $c* "被重载了: 它既用于集合, 也用于函数. 我们注意到"
      (&c* $f $g) "可以用投影和配对描述为"
      (&= (&c* $f $g) (tupa0 (&compose $f $pi) (&compose $g $pi^)))
      ". 容易验证函数上的运算" $c* "满足"
      (MB (split8 (&= (&c* (id_ $X) (id_ $Y)) (id_ (&c* $X $Y)))
                  (Txt "以及")
                  (&= (&c* (@compose $f $h) (@compose $g $k))
                      (&compose (@c* $f $g) (@c* $h $k)))) ".")
      "这表明积" $c* "是" (Em "函子性的")
      ": 它不仅适用于集合, 也适用于函数; 而且它是以保持恒等映射和复合的方式这样做的.")
   (P "还有许多运算是函子性的. 余积 (或无交并, 或和) " $+
      "也是. 对于集合" (&cm $X $Y) ", 我们把它们的无交并写作"
      (&+ $X $Y) ". 明确地说:"
      (MB (&= (&+ $X $Y)
              (&union (setI (tupa0 $0 $x) (∈ $x $X))
                      (setI (tupa0 $1 $y) (∈ $y $Y)))) ".")
      "第一个分量" $0 "和" $1 "用来迫使这个并是无交的. 这些"
      (Q "标签") "使我们能够在" (&+ $X $Y) "中认出" $X "的元素和" $Y
      "的元素. 现在我们不再有上面那样的投影, 而是有方向相反的"
      (Q "余投影") (func $kappa $X (&+ $X $Y)) "和"
      (func $kappa^ $Y (&+ $X $Y)) ". 令" (&= (app $kappa $x) (tupa0 $0 $x))
      "以及" (&= (app $kappa^ $y) (tupa0 $1 $y)) ". 现在我们不再有元组化, 而是有"
      (Q "余元组化") " (有时称为" (Q "源元组化") "): 对于函数"
      (func $f $X $Z) "和" (func $g $Y $Z) ", 存在唯一的函数"
      (func (li0 $f $g) (&+ $X $Y) $Z) "满足"
      (&= (&compose (li0 $f $g) $kappa) $f) "和"
      (&= (&compose (li0 $f $g) $kappa^) $g) ". 我们通过分情况定义"
      (li0 $f $g) ":"
      (MB (&= (app (li0 $f $g) $w)
              (Cases ((app $f $x) (If (&= $w (tupa0 $0 $x))))
                     ((app $g $y) (If (&= $w (tupa0 $1 $y)) "."))))))
   (P "注意" (&= (li0 $kappa $kappa^) $id) "以及"
      (&= (&compose $h (li0 $f $g)) (li0 (&compose $h $f) (&compose $h $g))) ".")
   (P "这就是集合上的余积" (&+ $X $Y) ". 我们可以按如下方式把它扩展到函数上. 对于"
      (func $f $X $X^) "和" (func $g $Y $Y^) ", 存在一个函数"
      (func (&+ $f $g) (&+ $X $Y) (&+ $X^ $Y^)) ", 由"
      (MB (&= (app (@+ $f $g) $w)
              (Cases ((tupa0 $0 (app $f $x)) (If (&= $w (tupa0 $0 $x))))
                     ((tupa0 $1 (app $g $y)) (If (&= $w (tupa0 $1 $y)) ".")))))
      "给出. 等价地, 我们可以定义: "
      (&= (&+ $f $g) (li0 (&compose $kappa $f) (&compose $kappa^ $g)))
      ". 函数上的这个运算" $+ "保持恒等和复合:"
      (MB (split8 (&= (&+ (id_ $X) (id_ $Y)) (id_ (&+ $X $Y)))
                  (Txt "以及")
                  (&= (&+ (@compose $f $h) (@compose $g $k))
                      (&compose (@+ $f $g) (@+ $h $k)))) "."))
   (P "我们应当强调, 这个余积" $+ "与通常的并" $union
      "非常不同. 例如, " $union "是幂等的: " (&= (&union $X $X) $X)
      ", 但在" (&+ $X $X) "与" $X "之间甚至不存在同构 (如果"
      (&!= $X $empty) ").")
   (P "对于一个固定的集合" $A ", 指派"
      (&\|-> $X (&= (^ $X $A) (setI $f (: $f (Mtext "&nbsp;是一个函数&nbsp;") (&-> $A $X)))))
      "是函子性的: 一个函数" (func $g $X $Y) "给出一个函数"
      (func (^ $g $A) (^ $X $A) (^ $Y $A)) ", 它把" (∈ $f (^ $X $A))
      "送到" (∈ (@compose $g $f) (^ $Y $A)) ". 显然, "
      (&= (^ $id $A) $id) "且" (&= (^ (@compose $h $g) $A) (&compose (^ $h $A) (^ $g $A))) ".")
   (P "函子性运算的另一个例子是幂集: " (&\|-> $X (powset $X))
      ". 对于一个函数" (func $f $X $X^) ", 我们定义"
      (func (powset $f) (powset $X) (powset $X^)) "为"
      (MB (&\|-> $U (setI (app $f $x) (∈ $x $U))) ".")
      "于是" (&= (powset (id_ $X)) (id_ (powset $X))) "且"
      (&= (powset (&compose $f $h)) (&compose (powset $f) (powset $h)))
      ". 我们将用" (app $P_fin $dummy) "表示把" $X "映射为它的" (Em "有限")
      "子集的集合的(函子性的)运算.")
   (P "下面是一些函子的平凡的例子. 恒等运算" (&\|-> $X $X)
      "是函子性的: 它在函数上的作用为" (&\|-> $f $f)
      ". 而对于一个常集合" $C ", 我们有一个常值函子性运算"
      (&\|-> $X $C) "; 一个函数" (func $f $X $X^) "被映射为恒等函数"
      (func (id_ $C) $C $C) ".")
   (P "一旦我们知道了这些在函数上的作用, 我们就可以仅仅通过给出函子性运算 (或者简称为"
      (Em "函子") ") 在集合上的作用来定义它们. 我们会经常这样说: 考虑函子"
      (MB (&= (app $T $X) (&+ $X (@c* $C $X))) ".")
      "于是它在集合上的作用是" (&\|-> $X (&+ $X (@c* $C $X)))
      ". 而对于一个函数" (func $f $X $X^) ", 我们有函子" $T "在" $f
      "上的作用" (app $T $f) ", 它是一个函数" (func (app $T $f) (app $T $X) (app $T $X^))
      ". 明确地说, " (app $T $f) "是函数"
      (MB (func (&+ $f (@c* (id_ $C) $f)) (&+ $X (@c* $C $X)) (&+ $X^ (@c* $C $X^))))
      "由下式给出:"
      (MB (&\|-> $w (Cases ((tupa0 $0 (app $f $x)) (If (&= $w (tupa0 $0 $x))))
                           ((tupa0 $1 (tu0 $c (app $f $x)))
                            (If (&= $w (tupa0 $1 (tu0 $c $x))) "."))))))
   (P "在后文中, 我们将只使用这样的由常量, 恒等函子, 积, 余积以及(有限)幂集构建起来的"
      (Q "多项式") "函子" $T ". 我们只给出这些函子在集合上的作用来描述它们.")
   (P "(存在一个更一般的" (Q "函子") "概念, 它是从一个" (Q "范畴")
      "到另一个范畴的映射. 这里我们只对这些多项式函子感兴趣, "
      "它们是从集合和函数构成的范畴到它自身的. "
      "但理论的大部分都适用于更一般的情形.)")
   (P "我们把单元集写作" (&= $1 (setE $*)) ", 其典型的居民是" $*
      ". 注意对于每个集合" $X ", 恰好存在一个函数" (&-> $X $1)
      ". 这说明" $1 "在集合和函数的范畴中是" (Em "终") "的 (或"
      (Em "终端") "的). 而函数" (&-> $1 $X) "对应于" $X
      "的元素. 通常我们会把两者等同起来. 我们把空集写作" $0
      ". 对于每个集合" $X ", 恰好存在一个函数" (&-> $0 $X)
      ", 即空函数. 这一性质就是" $0 "的" (Em "初始性")
      ". (这些集合" $1 "和" $0 "可以看作空积和空余积.)")
   (P "我们列出一些有用的同构."
      (MB (Mtable #:attr* '((columnalign "right center left right center left")
                            (columnspacing "0.3em 0.3em 3em 0.3em 0.3em"))
                  (Mtr (Mtd (&c* $X $Y)) (Mtd $cong) (Mtd (&c* $Y $X))
                       (Mtd (&+ $X $Y)) (Mtd $cong) (Mtd (&+ $Y $X)))
                  (Mtr (Mtd (&c* $1 $X)) (Mtd $cong) (Mtd $X)
                       (Mtd (&+ $0 $X)) (Mtd $cong) (Mtd $X))
                  (Mtr (Mtd (&c* $X (@c* $Y $Z))) (Mtd $cong) (Mtd (&c* (@c* $X $Y) $Z))
                       (Mtd (&+ $X (@+ $Y $Z))) (Mtd $cong) (Mtd (&+ (@+ $X $Y) $Z)))
                  (Mtr (Mtd (&c* $X $0)) (Mtd $cong) (Mtd $0)
                       (Mtd (&c* $X (@+ $Y $Z))) (Mtd $cong)
                       (Mtd (: (&+ (@c* $X $Y) (@c* $X $Z)) ".")))))
      "最后两个同构描述了积对有限余积的分配. 我们会经常在"
      (Q "相差") "上述同构的意义下工作, 因此可以简单地把" $n "元积写作"
      (&c* $X_1 $..c $X_n) ", 而不必为括号操心.")
   (H2. "代数与归纳" #:id "algebras")
   (P "在本章中, 我们首先展示多项式函子" -- "如上一章所介绍的" --
      "如何可以用来描述运算的签名. 这种函子的代数对应于这种签名的模型. "
      "它们由一个载体集合以及解释这些运算的某些函数构成. "
      "在一个函子的这种代数之间定义了一个一般的同态概念. "
      "这使我们能够通过如下性质来定义初始代数: "
      "对于任意代数, 恰好存在一个从初始代数到这个代数的同态. "
      "事实证明这是一个强有力的概念. "
      "它捕获了由构造子运算生成的代数结构, 这将在几个例子中展示. "
      "此外, 它产生了熟悉的归纳定义原理和归纳证明原理.")
   (P "我们从一个例子开始. 令" $T "为多项式函子"
      (&= (T_ $X) (&+ $1 $X (@c* $X $X))) ", 并对于一个集合" $U
      "考虑一个函数" (func $a (T_ $U) $U) ". 这样一个映射" $a
      "可以等同于由映射" (func $a_1 $1 $U) ", " (func $a_2 $U $U) "和"
      (func $a_3 (&c* $U $U) $U) "构成的3元余元组" (li0 $a_1 $a_2 $a_3)
      ", 它给出三个进入集合" $U "的单独的函数. "
      "它们构成一个(函子" $T "的)代数的例子: "
      "一个集合连同若干个进入该集合的(余元组化的)函数. "
      "例如, 如果有一个群" $G ", 它有单位元" (func $e $1 $G)
      ", 逆函数" (func $i $G $G) "以及乘法函数"
      (func $m (&c* $G $G) $G) ", 那么可以通过余元组化把这三个映射组织为一个代数"
      (func (li0 $e $i $m) (T_ $G) $G)
      "{原注: 这个映射" (&-> (T_ $G) $G)
      "只捕获了群的运算, 而没有捕获它的方程.}. 函子" $T
      "的形状决定了运算的某个签名. 假如我们取的是另一个函子"
      (&= (app $S $X) (&+ $1 (@c* $X $X))) ", 那么映射 (" $S "的代数) "
      (&-> (app $S $U) $U) "将捕获函数对" (&-> $1 $U) ", "
      (&-> (&c* $U $U) $U) " (例如幺半群的那些).")
   ((Definition #:id "algebra")
    "令" $T "为一个函子. " $T "的一个" (Em "代数") " (或者说一个"
    $T (Em "代数") ") 是由一个集合" $U "和一个函数"
    (func $a (T_ $U) $U) "构成的序对." (Br)
    "我们将称集合" $U "为该代数的" (Em "载体") ", 称函数" $a
    "为该代数的" (Em "代数结构") ", 或者也称为该代数的" (Em "运算") ".")
   (P "例如, 自然数上的零函数和后继函数" (func $0 $1 $NN) ", "
      (func $S $NN $NN) "构成函子" (&= (T_ $X) (&+ $1 $X)) "的一个代数"
      (func (li0 $0 $S) (&+ $1 $NN) $NN) ". 而以" $A
      "为标签的有限二叉树的集合" (&Tree $A) "带有表示空树的函数"
      (func $nil $1 (&Tree $A)) ", 以及从两棵(子)树和一个(结点)标签构造一棵树的函数"
      (func $node (&c* (&Tree $A) $A (&Tree $A)) (&Tree $A))
      ". 合在一起, " $nil "和" $node "构成函子"
      (&= (app $S $X) (&+ $1 (@c* $X $A $X))) "的一个代数"
      (&-> (&+ $1 (@c* (&Tree $A) $A (&Tree $A))) (&Tree $A)) ".")
   (P "我们用更多的细节来说明(运算的)签名与函子之间的联系. 令" Σ
      "为一个 (单类别的, 或者说单类型的) 签名, 它由运算" $sigma
      "的一个有限集合" Σ "给出, 每个运算都有一个元数" (∈ (&ar $sigma) $NN)
      ". 每个" (∈ $sigma Σ) "将被理解为一个运算"
      (MB (&: $sigma (&-> (__ (Munder (&c* $X $..c $X) (Mo "&UnderBrace;"))
                              (Txt (&ar $sigma) "次"))
                          $X)))
      "它接受" (&ar $sigma) "个某种类型" $X "的输入, 并产生一个类型为" $X
      "的输出. 对于这个签名" Σ ", 比如说其运算集合为"
      (setE $sigma_1 $..h $sigma_n) ", 我们关联一个函子"
      (MB (&= (app $T_Σ $X)
              (&+ (^ $X (&ar $sigma_1)) $..c (^ $X (&ar $sigma_n)))) ",")
      "其中对于" (∈ $m $NN) ", 集合" (^ $X $m) "是" $m "重积"
      (&c* $X $..c $X) ". 这个函子" $T_Σ "的一个代数"
      (func $a (app $T_Σ $U) $U) "可以等同于一个由函数"
      (func $a_i (^ $U (&ar $sigma_i)) $U) "构成的" $n "元余元组"
      (&: (&= $a (li0 $a_1 $..h $a_n))
          (&-> (&+ (^ $U (&ar $sigma_1)) $..c (^ $U (&ar $sigma_n))) $U))
      ", 后者把" Σ "中的运算" $sigma_i "解释为" $U
      "上的函数. 因此函子" $T_Σ "的代数对应于签名" Σ
      "的模型. 我们看到了签名" Σ "中的元数如何决定了相关联的函子"
      $T_Σ "的形状. 注意, 作为特殊情况, 当一个运算的元数为零时, 我们在"
      Σ "中有一个常量. 在一个" $T_Σ "代数" (&-> (app $T_Σ $U) $U)
      "中, 我们得到一个相关联的映射" (&-> (&= (^ $U $0) $1) $U)
      ", 它给出载体集合" $U "的一个元素作为该常量的解释. "
      "签名" Σ "是有限的这一假设, 对于" Σ "的模型与" $T_Σ
      "的代数之间的对应而言并不是本质的; 如果" Σ "是无穷的, 可以通过一个无穷余积来定义"
      $T_Σ ", 通常写作"
      (&= (app $T_Σ $X) (: (_ (Mo "&Coproduct;") (∈ $sigma Σ)) (^ $X (&ar $sigma)))) ".")
   (P "由恒等函子, 积和余积 (不含常量) 构建起来的多项式函子" $T
      ", 其代数是上面所描述的那种签名" Σ
      "的模型. 这是因为借助积对余积的分配, 我们总是可以把这样的函子写成"
      (Q "析取范式") (&= (T_ $X) (&+ (^ $X $m_1) $..c (^ $X $m_n)))
      ", 其中" $n "和" (&cm $m_1 $..h $m_n)
      "是某些自然数. 余积的本质作用在于把多个运算合并为单个运算.")
   (P "我们所使用的多项式函子不仅具有这种形式"
      (&= (T_ $X) (&+ (^ $X $m_1) $..c (^ $X $m_n)))
      ", 而且还可能涉及常集合. 这是非常有用的, 例如, "
      "可以用来对任意集合" $A "描述" $A "的列表的签名, 其中有表示空列表的函数符号"
      (func $nil $1 $X) ", 以及表示在列表前面加上一个类型为" $A
      "的元素的" (func $cons (&c* $A $X) $X)
      ". 这样一个签名的一个模型 (解释) 是与这个签名相关联的函子"
      (&= (T_ $X) (&+ $1 (@c* $A $X))) "的一个代数" (&-> (T_ $U) $U) ".")
   (P "我们转向" (Q "代数的同态")
      ", 它们应被理解为(同一签名或函子的)代数之间保持结构的函数. "
      "这样一个同态是代数的载体集合之间的一个与运算交换的函数. "
      "例如, 假设我们有上述列表签名的两个代数"
      (func $l_1 $1 $U_1) ", " (func $c_1 (&c* $A $U_1) $U_1) "以及"
      (func $l_2 $1 $U_2) ", " (func $c_2 (&c* $A $U_2) $U_2)
      ". 从第一个代数到第二个代数的代数同态由载体之间的一个函数"
      (func $f $U_1 $U_2) "构成, 它满足" (&= (&compose $f $l_1) $l_2) "以及"
      (&= (&compose $f $c_1) (&compose $c_2 (@c* $id $f))) ". 用两个图表表示:"
      (Diagrams (Square $1 $ $1 $l_1 $l_2 $U_1 $f $U_2 #:top 'eq)
                  "以及"
                  (Square (&c* $A $U_1) (&c* $id $f) (&c* $A $U_2)
                          $c_1 $c_2 $U_1 $f $U_2))
      "因此, 记" (&= $n_1 (app $l_1 $*)) "以及" (&= $n_2 (app $l_2 $*))
      ", 这些图表表达的是" (&= (app $f $n_1) $n_2) "以及"
      (&= (app $f (appl $c_1 $a $x)) (appl $c_2 $a (app $f $x)))
      ", 其中" (∈ $a $A) ", " (∈ $x $U_1) ".")
   (P "这两个图表可以合并为单个图表:"
      (Square (&+ $1 (@c* $A $U_1)) (&+ $id (@c* $id $f)) (&+ $1 (@c* $A $U_2))
                  (li0 $l_1 $c_1) (li0 $l_2 $c_2) $U_1 $f $U_2)
      "也就是说, 对于列表函子" (&= (T_ $X) (&+ $1 (@c* $A $X))) ","
      (Square (T_ $U_1) (T_ $f) (T_ $U_2)
                  (li0 $l_1 $c_1) (li0 $l_2 $c_2) $U_1 $f $U_2)
      "后一种表述完全是用所涉及的函子来表达的. 这启发了下面的定义.")
   ((Definition #:id "algebra-map")
    "令" $T "为一个函子, 带有代数" (func $a (T_ $U) $U) "和"
    (func $b (T_ $V) $V) ". 一个从" (tu0 $U $a) "到" (tu0 $V $b) "的"
    (Em "代数同态") " (也称为" (Em "代数的映射") ", 或者" (Em "代数映射")
    ") 是载体集合之间的一个与运算交换的函数" (func $f $U $V) ": 在"
    (Square (T_ $U) (T_ $f) (T_ $V) $a $b $U $f $V)
    "中有" (&= (&compose $f $a) (&compose $b (T_ $f))) ".")
   (P "作为一个平凡的事实, 我们注意到对于一个代数" (func $a (T_ $U) $U)
      ", 恒等函数" (&-> $U $U) "是一个代数映射" (&-> (tu0 $U $a) (tu0 $U $a))
      ". 而且我们可以像复合函数那样复合代数映射: 给定两个代数映射"
      (MB (: (par0 (&step (T_ $U) $a $U)) (Ar $f)
             (par0 (&step (T_ $V) $b $V)) (Ar $g)
             (par0 (&step (T_ $W) $c $W))))
      "则复合函数" (func (&compose $g $f) $U $W) "是一个从" (tu0 $U $a) "到"
      (tu0 $W $c) "的代数映射. 这是因为"
      (&= (&compose $g $f $a) (&compose $g $b (T_ $f))
          (&compose $c (T_ $g) (T_ $f)) (&compose $c (T_ (&compose $g $f))))
      ", 见下面的图表."
      (Diagram (list (list (T_ $U) (T_ $V) (T_ $W))
                     (list $U $V $W))
               (:arr '(0 0) '(1 0) #:b (T_ $f))
               (:arr '(1 0) '(2 0) #:b (T_ $g))
               (:arr '(0 0) '(2 0) #:a (T_ (&compose $g $f)) #:bend -20)
               (:arr '(0 0) '(0 1) #:a $a)
               (:arr '(1 0) '(1 1) #:a $b)
               (:arr '(2 0) '(2 1) #:b $c)
               (:arr '(0 1) '(1 1) #:a $f)
               (:arr '(1 1) '(2 1) #:a $g)
               (:arr '(0 1) '(2 1) #:b (&compose $g $f) #:bend 20))
      "(因此: 代数及其同态构成一个范畴.)")
   (P "既然我们有了代数同态的概念, 就可以表述代数的" (Q "初始性")
      "这一重要概念.")
   ((Definition #:id "initial-algebra")
    "函子" $T "的一个代数" (func $a (T_ $U) $U) "是" (Em "初始")
    "的, 如果对于每个代数" (func $b (T_ $V) $V) ", 都存在唯一的从"
    (tu0 $U $a) "到" (tu0 $V $b)
    "的代数同态. 在图表中, 我们用一个虚线箭头来表达这种唯一性, 把它称为" $f ", 在"
    (Square (T_ $U) (T_ $f) (T_ $V) $a $b $U $f $V #:top 'dashed #:bot 'dashed)
    "中. 我们有时会把这个" $f "称为" (Q "唯一的中介代数映射") ".")
   (P "我们强调, 唯一存在性有两个方面, 即从初始代数到另一个代数的代数映射的"
      (Em "存在性") ", 以及以从初始代数到某个其他代数的任意两个代数映射相等的形式出现的"
      (Em "唯一性") ". 存在性将被用作(归纳)定义原理, 唯一性将被用作(归纳)证明原理.")
   (P "作为第一个例子, 我们将把自然数集合" $NN "描述为初始代数.")
   ((Example #:id "nat-initial")
    "考虑自然数集合" $NN "及其零函数和后继函数" (func $0 $1 $NN) "以及"
    (func $S $NN $NN) ". 这些函数合并为单个函数"
    (func (li0 $0 $S) (&+ $1 $NN) $NN) ", 构成函子"
    (&= (T_ $X) (&+ $1 $X)) "的一个代数. 我们将证明这个映射"
    (func (li0 $0 $S) (&+ $1 $NN) $NN)
    "是这个函子的初始代数. 而根据下面的" (Ref "lambek") " (i)"
    "{译注: 原文此处写作 (ii), 应为笔误.}, 这就 (在相差同构的意义下) 刻画了自然数集合.")
   (P "为了证明初始性, 假设我们有一个任意的集合" $U ", 带有一个" $T "代数结构"
      (func (li0 $u $h) (&+ $1 $U) $U) ". 我们需要定义一个" (Q "中介")
      "同态" (func $f $NN $U) ". 我们尝试迭代:"
      (MB (&= (app $f $n) (app (Iter $h $n) $u)))
      "(其中我们简单地把" (app $u $*) "写作" $u "). 也就是说,"
      (MB (split8 (&= (app $f $0) $u)
                  (Txt "以及")
                  (&= (app $f (&+ $n $1)) (app $h (app $f $n)))) ".")
      "这两个方程表达的是, 我们有一个交换图表"
      (Square (&+ $1 $NN) (&+ $id $f) (&+ $1 $U)
                  (li0 $0 $S) (li0 $u $h) $NN $f $U)
      "它使得" $f "成为一个代数同态. 这可以很容易地验证: 对于左上角的任意元素"
      (∈ $x (&+ $1 $NN)) ", 区分两种情况"
      (&= $x (tupa0 $0 $*) (app $kappa $*)) "和"
      (&= $x (tupa0 $1 $n) (app $kappa^ $n)) ", 其中" (∈ $n $NN)
      ". 在第一种情况" (&= $x (app $kappa $*)) "下我们得到"
      (MB (&= (app $f (app (li0 $0 $S) (app $kappa $*)))
              (app $f $0) $u (app (li0 $u $h) (app $kappa $*))
              (app (li0 $u $h) (app (@+ $id $f) (app $kappa $*)))) ".")
      "在第二种情况" (&= $x (app $kappa^ $n)) "下我们类似地验证:"
      (MB (&= (app $f (app (li0 $0 $S) (app $kappa^ $n)))
              (app $f (app $S $n)) (app $h (app $f $n))
              (app (li0 $u $h) (app $kappa^ (app $f $n)))
              (app (li0 $u $h) (app (@+ $id $f) (app $kappa^ $n)))) ".")
      "因此我们可以得出结论, 对于所有" (∈ $x (&+ $1 $NN)) "有"
      (&= (app $f (app (li0 $0 $S) $x)) (app (li0 $u $h) (app (@+ $id $f) $x)))
      ", 即" (&= (&compose $f (li0 $0 $S)) (&compose (li0 $u $h) (@+ $id $f))) ".")
   (P "这看起来很有希望, 但我们还需要证明" $f
      "是唯一使图表交换的映射. 如果" (func $g $NN $U) "也满足"
      (&= (&compose $g (li0 $0 $S)) (&compose (li0 $u $h) (@+ $id $g)))
      ", 那么按照上面的同样推理, 有" (&= (app $g $0) $u) "以及"
      (&= (app $g (&+ $n $1)) (app $h (app $g $n))) ". 因此通过对" $n
      "归纳可得" (&= (app $g $n) (app $f $n)) ", 从而"
      (&= $g (func $f $NN $U)) ".")
   (P "我们将给出一个简单的例子来展示如何使用这种初始性来进行归纳定义. "
      "假设我们希望通过归纳定义从自然数" $NN "到有理数" $QQ "的函数"
      (&= (app $f $n) (^ $2 (&- $n))) ". 它的定义方程是:"
      (MB (split8 (&= (app $f $0) $1)
                  (Txt "以及")
                  (&= (app $f (&+ $n $1)) (Half (app $f $n)))) ".")
      "为了借助初始性定义这个函数" (func $f $NN $QQ)
      ", 我们需要在有理数集合" $QQ "上给出一个代数结构"
      (&-> (&+ $1 $QQ) $QQ) ", 见上面的定义. " $QQ
      "上的这个代数对应于" $f "的两个定义方程的右边, 它作为两个函数给出"
      (MB (split8 (CD ($1 (Ar $1) $QQ)
                      ($* (^^ (Mo "&#10236;" #:attr* '((stretchy "true"))) (hlab $)) $1))
                  (CD ($QQ (Ar (Half (@ $dummy))) $QQ)
                      ($x (^^ (Mo "&#10236;" #:attr* '((stretchy "true"))) (hlab $ #:w "+4em"))
                          (Half $x)))))
      "(其中我们用" (Q "1") "既表示单元集" (&= $1 (setE $*)) ", 也表示数"
      (∈ $1 $QQ) "), 它们合并为单个函数"
      (MB (: (&+ $1 $QQ) (Ar (li0 $1 (Half (@ $dummy)))) $QQ))
      "构成" $QQ "上的一个代数. 于是函数" (&= (app $f $n) (^ $2 (&- $n)))
      "由初始性确定为使下面图表交换的唯一函数."
      (Square (&+ $1 $NN) (&+ $id $f) (&+ $1 $QQ)
                  (li0 $0 $S) (li0 $1 (Half (@ $dummy))) $NN $f $QQ)
      "这展示了如何使用初始性来归纳地定义函数. "
      "它要求在所想要的函数的陪域 (即值域) 上给出一个合适的代数结构, "
      "这个代数结构对应于确定该函数的归纳子句.")
   (P "我们强调, 函子" $T "是" (Ref "algebra-map") "和" (Ref "initial-algebra")
      "中代数的" (Q "同态") "和" (Q "初始性") "的一个参数, 由此对所有函子"
      $T " (表示某些签名) 得到一致的概念. 事实证明, 初始代数具有某些性质, "
      "这些性质可以对所有的函子" $T "一次性地证明. "
      "图表便于表达和证明这些性质, 因为它们以简洁的方式展示信息. "
      "而且它们在存在性论证和唯一性论证中都很有用.")
   ((Lemma #:id "lambek")
    "令" $T "为一个函子." (Br)
    "(i) 初始" $T "代数如果存在, 那么在相差代数同构的意义下是唯一的. "
    "也就是说, 如果我们有" $T "的两个初始代数" (func $a (T_ $U) $U) "和"
    (func $a^ (T_ $U^) $U^) ", 那么存在唯一的代数同构"
    (&: $f (: $U (^^ $rarr-s $cong) $U^)) ":"
    (Square (T_ $U) (T_ $f) (T_ $U^) $a $a^ $U $f $U^
                #:top2 $cong #:bot2 $cong)
    "(ii) 初始代数的运算是一个同构: 如果" (func $a (T_ $U) $U)
    "是初始代数, 那么" $a "有一个逆" (func $a^-1 $U (T_ $U)) ".")
   (P "第一点告诉我们, 一个函子(本质上)至多有一个初始代数"
      "{原注: 这是范畴中初始对象的一个更一般的性质.}. "
      "因此, 我们经常说函子" $T "的" (Em "那个") "初始代数. "
      "而第二点" -- "它归功于Lambek" -- "说的是一个初始代数"
      (&-> (T_ $U) $U) "是函子" $T "的一个不动点" (&cong (T_ $U) $U)
      ". 初始代数可以看作单调函数的最小不动点的推广, "
      "因为它们有一个(唯一的)到任意代数的映射.")
   ((proof)
    "(i) 假设" (func $a (T_ $U) $U) "和" (func $a^ (T_ $U^) $U^)
    "都是函子" $T "的初始代数. 根据" $a "的初始性, 存在唯一的代数映射"
    (func $f $U $U^) ". 类似地, 根据" $a^ "的初始性, 存在唯一的反方向的代数映射"
    (func $f^ $U^ $U) ":"
    (Diagrams (Square (T_ $U) (T_ $f) (T_ $U^) $a $a^ $U $f $U^ #:top 'dashed #:bot 'dashed)
                (Square (T_ $U^) (T_ $f^) (T_ $U) $a^ $a $U^ $f^ $U #:top 'dashed #:bot 'dashed))
    "这里我们使用了初始性的存在性部分. 唯一性部分告诉我们, 所得到的两个代数映射"
    (&-> (tu0 $U $a) (tu0 $U $a)) ", 即"
    (Diagrams (Diagram (list (list (T_ $U) (T_ $U^) (T_ $U))
                             (list $U $U^ $U))
                       (:arr '(0 0) '(1 0) #:a (T_ $f))
                       (:arr '(1 0) '(2 0) #:a (T_ $f^))
                       (:arr '(0 0) '(0 1) #:a $a)
                       (:arr '(1 0) '(1 1) #:a $a^)
                       (:arr '(2 0) '(2 1) #:b $a)
                       (:arr '(0 1) '(1 1) #:b $f)
                       (:arr '(1 1) '(2 1) #:b $f^))
              "以及"
              (Square (T_ $U) (T_ $id) (T_ $U) $a $a $U $id $U))
    "中的" (&compose $f^ $f) "和" $id "{译注: 原文此处写作" (&compose $f $f^)
    ", 根据图表应为" (&compose $f^ $f) ".} 必定相等, 即" (&= (&compose $f^ $f) $id)
    ". 代数映射" (&-> (tu0 $U^ $a^) (tu0 $U^ $a^)) "的唯一性类似地给出"
    (&= (&compose $f $f^) $id) ". 因此" $f "是一个代数同构." (Br)
    "(ii) 令" (func $a (T_ $U) $U) "为初始" $T "代数. 为了证明函数" $a
    "是一个同构, 我们需要给出一个逆函数" (&-> $U (T_ $U)) ". "
    (tu0 $U $a) "的初始性可以用来定义从" $U "到任意代数的函数. 由于我们要找的是一个函数"
    (&-> $U (T_ $U)) ", 我们需要在集合" (T_ $U)
    "上给出一个代数结构. 稍加思考就得到一个候选, 即把函子" $T "应用于函数" $a
    "所得到的结果" (func (T_ $a) (T_ (T_ $U)) (T_ $U)) ". 根据" (func $a (T_ $U) $U)
    "的初始性, 这个函数" (T_ $a) "产生一个函数" (func $a^ $U (T_ $U))
    ", 满足" (&= (&compose (T_ $a) (T_ $a^)) (&compose $a^ $a)) ", 见"
    (Square (T_ $U) (T_ $a^) (T_ (T_ $U)) $a (T_ $a) $U $a^ (T_ $U)
                #:top 'dashed #:bot 'dashed)
    "函数" (func (&compose $a $a^) $U $U) "是一个代数映射"
    (&-> (tu0 $U $a) (tu0 $U $a)) ":"
    (Diagram (list (list (T_ $U) (T_ (T_ $U)) (T_ $U))
                   (list $U (T_ $U) $U))
             (:arr '(0 0) '(1 0) #:a (T_ $a^))
             (:arr '(1 0) '(2 0) #:a (T_ $a))
             (:arr '(0 0) '(0 1) #:a $a)
             (:arr '(1 0) '(1 1) #:a (T_ $a))
             (:arr '(2 0) '(2 1) #:b $a)
             (:arr '(0 1) '(1 1) #:b $a^)
             (:arr '(1 1) '(2 1) #:b $a))
    "因此根据代数映射" (&-> (tu0 $U $a) (tu0 $U $a)) "的唯一性有"
    (&= (&compose $a $a^) $id) ". 但这样一来"
    (MB (Mtable #:attr* '((displaystyle "true") (columnalign "right center left left")
                          (columnspacing "0.3em 0.3em 2em"))
                (Mtr (Mtd (&compose $a^ $a)) (Mtd $=) (Mtd (&compose (T_ $a) (T_ $a^)))
                     (Mtd (Txt "根据" $a^ "的定义")))
                (Mtr (Mtd $) (Mtd $=) (Mtd (T_ (&compose $a $a^)))
                     (Mtd (Txt "因为" $T "保持复合")))
                (Mtr (Mtd $) (Mtd $=) (Mtd (T_ $id))
                     (Mtd (Txt "正如我们刚刚看到的")))
                (Mtr (Mtd $) (Mtd $=) (Mtd $id)
                     (Mtd (Txt "因为" $T "保持恒等.")))))
    "因此" (func $a (T_ $U) $U) "是一个同构, 其逆为" $a^ ".")
   (P "从现在起, 我们经常把一个初始" $T "代数写作一个映射"
      (&: $a (: (T_ $U) (^^ $rarr-s $cong) $U)) ", 使这个同构明确地显示出来.")
   ((Example #:id "list-initial")
    "令" $A "为一个固定的集合, 考虑我们先前用来捕获列表签名"
    (&-> $1 $X) ", " (&-> (&c* $A $X) $X) "的模型的函子"
    (&= (T_ $X) (&+ $1 (@c* $A $X))) ". 我们断言, " $T "的初始代数是由" $A
    "的元素构成的有限序列的集合"
    (&= $A^* (&list $A) (: (_ (Mo "&Union;") (∈ $n $NN)) (^ $A $n)))
    ", 连同由空列表" (&= $nil (tu0 $)) "给出的函数 (或元素) "
    (&-> $1 $A^*) ", 以及函数" (&-> (&c* $A $A^*) $A^*) ", 后者通过在" $alpha
    "前面加上" $a ", 把一个元素" (∈ $a $A) "和一个列表"
    (∈ (&= $alpha (tu0 $a_1 $..h $a_n)) $A^*) "映射为列表"
    (∈ (&= (&cons $a $alpha) (tu0 $a $a_1 $..h $a_n)) $A^*)
    ". 这两个函数合并为单个函数"
    (func (li0 $nil $cons) (&+ $1 (@c* $A $A^*)) $A^*)
    ", 很容易验证, 它是一个同构. 但这并不意味着它就是初始代数. "
    "我们将明确地验证这一点." (Br)
    "对于列表函子" $T "的任意代数" (func (li0 $u $h) (&+ $1 (@c* $A $U)) $U)
    ", 我们有唯一的代数同态" (func $f $A^* $U) ":"
    (Square (&+ $1 (@c* $A $A^*)) (&+ $id (@c* $id $f)) (&+ $1 (@c* $A $U))
                (li0 $nil $cons) (li0 $u $h) $A^* $f $U)
    "即"
    (MB (&= (app $f $alpha)
            (Cases ($u (If (&= $alpha $nil)))
                   ((appl $h $a (app $f $beta))
                    (If (&= $alpha (&cons $a $beta)) ".")))))
    "我们把验证" $f "确实是使图表交换的唯一函数" (&-> $A^* $U) "留给读者.")
   (P "我们同样可以利用" $A^* "的这种初始性来(对列表)进行归纳定义. "
      "作为例子, 我们取已经在第2章开头描述过的长度函数" (func $len $A^* $NN)
      ". 为了借助初始性来定义它, 它必须源自自然数" $NN "上的一个列表代数结构"
      (&-> (&+ $1 (&c* $A $NN)) $NN) ". 这个代数结构是两个函数"
      (func $0 $1 $NN) "和" (func (&compose $S $pi^) (&c* $A $NN) $NN)
      "的余元组. 因此" $len "被确定为下面的初始性图表中的唯一函数."
      (Square (&+ $1 (@c* $A $A^*)) (&+ $id (@c* $id $len)) (&+ $1 (@c* $A $NN))
                  (: (li0 $nil $cons) $cong) (li0 $0 (&compose $S $pi^)) $A^* $len $NN)
      "我们在" $NN "上使用的代数结构对应于定义子句"
      (&= (&len $nil) $0) "以及"
      (&= (&len (&cons $a $alpha)) (app $S (&len $alpha))
          (app $S (&len (appl $pi^ $a $alpha)))
          (app $S (appl (app $pi^ (@c* $id $len)) $a $alpha))) ".")
   (P "我们继续给出一个例子, 展示归纳证明如何涉及使用从初始代数出发的映射的唯一性. "
      "因此考虑" (Q "加倍") "函数" (func $d $A^* $A^*) ", 它把列表" $alpha
      "中的每个元素" $a "替换为" (app $d $alpha) "中两个连续出现的" (&cm $a $a)
      ". 这个函数被定义为使下面图表交换的唯一函数."
      (Square (&+ $1 (@c* $A $A^*)) (&+ $id (@c* $id $d)) (&+ $1 (@c* $A $A^*))
                  (: (li0 $nil $cons) $cong)
                  (li0 $nil (: $lambda (tu0 $a $alpha) $. (&cons $a (&cons $a $alpha))))
                  $A^* $d $A^*)
      "也就是说, " $d "由归纳子句" (&= (app $d $nil) $nil) "以及"
      (&= (app $d (&cons $a $alpha)) (&cons $a (&cons $a (app $d $alpha))))
      "定义. 我们希望证明列表" (app $d $alpha) "的长度是" $alpha
      "的长度的两倍, 即"
      (MB (&= (&len (app $d $alpha)) (&d* $2 (&len $alpha))) ".")
      "通常的归纳证明由两步构成:"
      (MB (&= (&len (app $d $nil)) (&len $nil) $0 (&d* $2 $0) (&d* $2 (&len $nil))))
      "以及"
      (MB (Mtable #:attr* '((displaystyle "true") (columnalign "right center left"))
                  (Mtr (Mtd (&len (app $d (&cons $a $alpha)))) (Mtd $=)
                       (Mtd (&len (&cons $a (&cons $a (app $d $alpha))))))
                  (Mtr (Mtd $) (Mtd $=) (Mtd (&+ $1 $1 (&len (app $d $alpha)))))
                  (Mtr (Mtd $) (Mtd (^^ $= (Mtext "(IH)")))
                       (Mtd (&+ $2 (&d* $2 (&len $alpha)))))
                  (Mtr (Mtd $) (Mtd $=) (Mtd (&d* $2 (@+ $1 (&len $alpha)))))
                  (Mtr (Mtd $) (Mtd $=) (Mtd (: (&d* $2 (&len (&cons $a $alpha))) ".")))))
      "{译注: IH即归纳假设 (induction hypothesis).}")
   (P "对事实" (&= (&compose $len $d) (&compose (&d* $2 (@ $dummy)) $len))
      "的" (Q "初始性") "归纳证明以如下方式使用唯一性. "
      (&compose $len $d) "和" (&compose (&d* $2 (@ $dummy)) $len)
      "都是从(初始)代数" (tu0 $A^* (li0 $nil $cons)) "到代数"
      (tu0 $NN (li0 $0 (&compose $S $S $pi^))) "的同态, 因此根据初始性它们必定相等. "
      "首先我们通过考察下面的图表来验证" (&compose $len $d) "是一个合适的同态."
      (Diagram (list (list (&+ $1 (@c* $A $A^*)) (&+ $1 (@c* $A $A^*)) (&+ $1 (@c* $A $NN)))
                     (list $A^* $A^* $NN))
               (:arr '(0 0) '(1 0) #:a (&+ $id (@c* $id $d)))
               (:arr '(1 0) '(2 0) #:a (&+ $id (@c* $id $len)))
               (:arr '(0 0) '(0 1) #:a (li0 $nil $cons) #:b $cong)
               (:arr '(1 0) '(1 1) #:b (li0 $nil (: $lambda (tu0 $a $alpha) $. (&cons $a (&cons $a $alpha)))))
               (:arr '(2 0) '(2 1) #:b (li0 $0 (&compose $S $S $pi^)))
               (:arr '(0 1) '(1 1) #:b $d)
               (:arr '(1 1) '(2 1) #:b $len))
      "左边的矩形根据" $d "的定义交换. 而右边的矩形的交换性很容易从" $len
      "的定义得出. 接下来我们验证" (&compose (&d* $2 (@ $dummy)) $len)
      "也是一个代数同态:"
      (Diagram (list (list (&+ $1 (@c* $A $A^*)) (&+ $1 (@c* $A $NN)) (&+ $1 (@c* $A $NN)))
                     (list #f (&+ $1 $NN) (&+ $1 $NN))
                     (list $A^* $NN $NN))
               (:arr '(0 0) '(1 0) #:a (&+ $id (@c* $id $len)))
               (:arr '(1 0) '(2 0) #:a (&+ $id (@c* $id (&d* $2 (@ $dummy)))))
               (:arr '(1 1) '(2 1) #:a (&+ $id (&d* $2 (@ $dummy))))
               (:arr '(0 0) '(0 2) #:a (li0 $nil $cons) #:b $cong)
               (:arr '(1 0) '(1 1) #:a (&+ $id $pi^))
               (:arr '(1 1) '(1 2) #:a (li0 $0 $S) #:b $cong)
               (:arr '(2 0) '(2 1) #:b (&+ $id $pi^))
               (:arr '(2 1) '(2 2) #:b (li0 $0 (&compose $S $S)))
               (:arr '(2 0) '(2 2) #:b (li0 $0 (&compose $S $S $pi^)) #:bend 60)
               (:arr '(0 2) '(1 2) #:b $len)
               (:arr '(1 2) '(2 2) #:b (&d* $2 (@ $dummy)))))
   (P "左边的正方形根据" $len "的定义交换. 右边上方的正方形的交换性由一个简单的计算得出. "
      "而右边下方的正方形可以看作是通过子句" (&= (&d* $2 $0) $0) "以及"
      (&= (&d* $2 (@ (app $S $n))) (app $S (app $S (&d* $2 $n))))
      "定义了函数" (func (&d* $2 (@ $dummy)) $NN $NN) -- "在前面" (Q "通常的")
      "证明中我们把它视为理所当然.")
   (P "我们以几点评注来结束对代数和归纳的简短讨论."
      (Ol (Li "给定一些构造子, 可以把相关联的初始代数的载体集合构造为可以用这些构造子构成的"
              (Q "闭") "项 (或" (Q "基") "项, 不包含变量) 的集合. 例如, 零构造子和后继构造子"
              (func (Sf "0") $1 $X) "和" (func (Sf "S") $X $X) "产生闭项的集合"
              (MB (setE (Sf "0") (app (Sf "S") (Sf "0")) (app (Sf "S") (app (Sf "S") (Sf "0")))
                        $..h) ",")
              "它(同构于)自然数集合" $NN ". 类似地, 由" $A "列表的构造子"
              (func $nil $1 $X) ", " (func $cons (&c* $A $X) $X) "产生的闭项的集合是"
              "(" $A "的元素构成的)有限序列的集合" $A^* "." (Br)
              "尽管知道初始代数是什么样子是令人愉快的, 但在使用初始性时我们并不需要这一知识. "
              "我们所需要知道的只是存在一个初始代数. 它的定义性质就足以使用它了. "
              "存在一些抽象的结果, 保证了某些(连续)函子的初始代数的存在性, "
              "见例如 [43, 66], 其中初始代数被构造为合适的余极限, "
              "这推广了连续函数的最小不动点的构造.")
          (Li "归纳的初始性格式有一个重要的优点, 即它可以从自然数顺畅地推广到其他(代数)数据类型, "
              "比如列表或树. 一旦我们知道了包含这些数据类型的构造子运算的签名, "
              "我们就知道了相关联的函子是什么, 并且可以确定它的初始代数. "
              "初始性所提供的这种一致性最早由" (Q "ADT小组") " [26] 所强调, "
              "并构成了许多编程语言中归纳定义的类型的基础. 例如, 在(函数式)语言ML中, "
              "用户可以通过记号"
              (MB (: (split1 (Sf "datatype") $X $= $c_1 (Sf "of") (app $sigma_1 $X)
                             $\| $..c $\| $c_n (Sf "of") (app $sigma_n $X))
                     "."))
              "引入一个新的归纳类型" $X ". 其想法是, " $X "是与构造子"
              (func $c_1 (app $sigma_1 $X) $X) ", " $..h ", " (func $c_n (app $sigma_n $X) $X)
              "相关联的初始代数的载体. 也就是说, 与函子"
              (&= (T_ $X) (&+ (app $sigma_1 $X) $..c (app $sigma_n $X)))
              "相关联. 这些" $sigma_i "是已有的类型, 它们可以(正地)包含" $X
              "{原注: ML中的这一定义模式包含许多这里没有考察的方面, 例如它允许 (a) "
              (&= $X (app $X (^^ $alpha $rarr))) "包含类型变量" (^^ $alpha $rarr)
              ", (b) 这些定义之间的相互依赖, (c) 归纳定义的迭代 "
              "(从而, 例如, 通过这一模式得到的LIST运算可以在" $sigma_i "中使用).}. "
              "如果人们希望自动生成与(余)归纳定义的类型相关联的各种规则 "
              "(例如在像Charity [15, 16] 这样的编程语言中, 或者在像PVS [52], "
              "HOL/Isabelle [27, 49, 55, 56] 或Coq [54] 这样的证明工具中), "
              "那么初始代数格式 (以及对偶地, 终余代数格式) 所提供的一致性是非常有用的." (Br)
              "初始代数格式的另一个巨大优点是它与终余代数格式是对偶的, "
              "我们将在下一章中看到这一点. 这构成了归纳与余归纳之间的对偶性的基础.")
          (Li "我们只在一个例子中指出了从初始代数出发的映射的唯一性对应于归纳证明 "
              "(而非归纳定义). 为了进一步证实这一论断, "
              "我们展示如何从初始代数表述导出列表归纳的通常的谓词表述. "
              "这种谓词表述说的是, 一个谓词 (或子集) " (&sube $P $A^*)
              "等于" $A^* ", 只要" (∈ $nil $P) "并且"
              (&=> (∈ $alpha $P) (∈ (&cons $a $alpha) $P)) " (对所有" (∈ $a $A)
              "). 让我们把" $P "本身看作一个集合, 带有一个明确的包含函数"
              (func $i $P $A^*) " (由" (&= (app $i $x) $x) "给出). 关于" $P
              "的归纳假设本质上是说" $P "带有一个代数结构" (func $nil $1 $P) ", "
              (func $cons (&c* $A $P) $P) ", 使得包含映射" (func $i $P $A^*)
              "是一个代数映射:"
              (Square (&+ $1 (@c* $A $P)) (&+ $id (@c* $id $i)) (&+ $1 (@c* $A $A^*))
                          (li0 $nil $cons) (: $cong (li0 $nil $cons)) $P $i $A^*)
              "换言之: " $P "是" $A^* "的一个子代数. 根据初始性, 我们得到一个函数"
              (func $j $A^* $P) ", 如下面左边所示. 但这样一来根据唯一性有"
              (&= (&compose $i $j) $id) "."
              (Diagram (list (list (&+ $1 (@c* $A $A^*)) (&+ $1 (@c* $A $P)) (&+ $1 (@c* $A $A^*)))
                             (list $A^* $P $A^*))
                       (:arr '(0 0) '(1 0) #:b (&+ $id (@c* $id $j)))
                       (:arr '(1 0) '(2 0) #:b (&+ $id (@c* $id $i)))
                       (:arr '(0 0) '(2 0) #:a (&+ $id (@c* $id $id)) #:bend -20)
                       (:arr '(0 0) '(0 1) #:a (li0 $nil $cons) #:b $cong)
                       (:arr '(1 0) '(1 1) #:b (li0 $nil $cons))
                       (:arr '(2 0) '(2 1) #:a $cong #:b (li0 $nil $cons))
                       (:arr '(0 1) '(1 1) #:a $j)
                       (:arr '(1 1) '(2 1) #:a $i)
                       (:arr '(0 1) '(2 1) #:b $id #:bend 20))
              "这意味着" (&= $P $A^*) ", 正如我们希望导出的那样.")
          (Li (Ref "initial-algebra") "中的初始性性质使我们能够定义从初始代数(的载体)"
              $U "出发的函数" (func $f $U $V) ". 人们常常希望定义涉及一个取值于集合" $D
              "的额外参数的函数" (&-> (&c* $U $D) $V)
              ". 一个典型的例子是加法函数" (func $plus (&c* $NN $NN) $NN)
              ", 它通过对(比如说)第一个参数归纳来定义, 第二个参数作为参数. "
              "这样的函数" (&-> (&c* $U $D) $V) "可以通过Curry化来处理: 它们对应于函数"
              (&-> $U (^ $V $D)) ". 而后者可以通过初始性模式来定义. 例如, "
              "我们可以通过在" (^ $NN $NN) "上给出一个合适的代数结构"
              (&-> (&+ $1 (^ $NN $NN)) (^ $NN $NN)) "{译注: 原文此处写作"
              (Q "on " $NN) ", 应为" (Q "on " (^ $NN $NN)) "的笔误.}, "
              "借助初始性定义一个Curry化的加法函数" (func $plus $NN (^ $NN $NN))
              " (见" (Ref "nat-initial") "):"
              (Square (&+ $1 $NN) (&+ $id $plus) (&+ $1 (^ $NN $NN))
                          (: (li0 $0 $S) $cong)
                          (li0 (: $lambda $x $. $x)
                               (: $lambda $f $. $lambda $x $. (app $S (app $f $x))))
                          $NN $plus (^ $NN $NN))
              "{译注: 原图中上方的箭头标为" $plus ", 应为" (&+ $id $plus) ".}"
              "这说的是"
              (MB (split8 (&= (&plus $0) (: $lambda $x $. $x))
                          (Txt "以及")
                          (&= (&plus (&+ $n $1))
                              (: $lambda $x $. (app $S (app (&plus $n) $x))))) ".")
              "或者, 也可以" (Q "带参数") "地表述初始性, 见 [15, 33], "
              "从而可以直接处理这样的函数" (&-> (&c* $U $D) $V) ".")))
   (H2. "余代数与余归纳" #:id "coalgebras")
   (P "在第4章中我们已经看到, " (Q "余") "积" $+ "的表现就像积" $c*
      "一样, 只不过箭头指向相反的方向: 我们有余投影"
      (: $X $-> (&+ $X $Y) $<- $Y) "而非投影"
      (: $X $<- (&c* $X $Y) $-> $Y) ", 并且有余元组化而非元组化. "
      "人们说余积" $+ "是积" $c* "的对偶, 因为相关联的箭头是反转的. "
      "类似地, " (Q "余") "代数是代数的对偶.")
   ((Definition #:id "coalgebra")
    "对于一个函子" $T ", 一个" (Em "余代数") " (或者说一个" $T (Em "余代数")
    ") 是由一个集合" $U "和一个函数" (func $c $U (T_ $U)) "构成的序对"
    (tu0 $U $c) "." (Br)
    "同代数一样, 我们称集合" $U "为余代数" (tu0 $U $c) "的" (Em "载体")
    ", 称函数" $c "为它的" (Em "结构") "或" (Em "运算")
    ". 由于余代数常常描述(某种)动态系统, 载体集合" $U "也被称为"
    (Em "状态空间") ".")
   (P "那么, 代数" (&-> (T_ $U) $U) "与余代数" (&-> $U (T_ $U))
      "之间的区别是什么呢? 本质上, 它就是构造与观察之间的区别. "
      "一个代数由一个载体集合" $U "以及一个" (Em "进入") "这个载体" $U "的函数"
      (&-> (T_ $U) $U) "构成. 它告诉我们如何在" $U
      "中构造元素. 而一个余代数由一个载体集合" $U "以及一个方向相反的, 从" $U
      (Em "出发") "的函数" (&-> $U (T_ $U)) "构成. 在这种情况下, 我们不知道如何构成"
      $U "中的元素, 而只有作用于" $U "之上的运算, 它们可以给我们一些关于" $U
      "的信息. 一般而言, 这些余代数运算并不能告诉我们关于" $U
      "的元素的全部信息, 因此我们对" $U "只有" (Em "有限的访问")
      ". 余代数" -- "如同代数一样" -- "可以看作运算的签名的模型" --
      "不是构造子运算的签名, 而是解构子/观察子运算的签名.")
   (P "例如考虑函子" (&= (T_ $X) (&c* $A $X)) ", 其中" $A
      "是一个固定的集合. 一个余代数" (&-> $U (T_ $U)) "由两个函数"
      (&-> $U $A) "和" (&-> $U $U) "构成, 我们先前把它们称为"
      (func $value $U $A) "和" (func $next $U $U)
      ". 借助这些运算, 给定一个元素" (∈ $u $U) ", 我们可以做两件事:"
      (Ol (Li "产生" $A "中的一个元素, 即" (&value $u) ";")
          (Li "产生" $U "中的下一个元素, 即" (&next $u) "."))
      "现在我们可以重复1和2, 构成" $A "中的另一个元素, 即"
      (&value (&next $u)) ". 以这种方式进行下去, 对于每个元素" (∈ $u $U)
      ", 我们可以得到由" $A "的元素"
      (∈ (&= $a_i (&value (app (Iter $next $i) $u))) $A)
      "{译注: 原文此处写作" (&value (app (Iter $next $n) $u))
      ", 上标应与下标" $i "一致.}构成的无穷序列" (∈ (tu0 $a_1 $a_2 $..h) $A^NN)
      ". 由" $u "产生的这个元素序列就是我们关于" $u "所能" (Em "观察")
      "到的东西. 两个元素" (∈ $u_1 $u_2 $U) "很可能产生" $A
      "的元素的同一个序列, 而作为" $U "的元素它们实际上并不相等. "
      "在这种情况下, 人们称" $u_1 "和" $u_2 "是观察上不可区分的, 或者说是双模拟等价的.")
   (P "这里是另一个例子. 令函子" (&= (T_ $X) (&+ $1 (&c* $A $X))) "有一个余代数"
      (func $pn $U (&+ $1 (&c* $A $U))) ", 其中" (Q "pn") "代表" (Q "possible next")
      " (可能的下一个). 如果我们有一个元素" (∈ $u $U) ", 那么我们可以看到如下情况."
      (Ol (Li "要么" (∈ (&= (&pn $u) (app $kappa $*)) (&+ $1 (&c* $A $U)))
              "处于" $+ "的左分量中. 如果发生这种情况, 那么我们的实验就停止了, "
              "因为没有剩下可以继续的状态 (" $U "的元素).")
          (Li "要么" (∈ (&= (&pn $u) (app $kappa^ (tu0 $a $u^))) (&+ $1 (&c* $A $U)))
              "处于右边的" $+ "分量中. 这给我们一个元素" (∈ $a $A)
              "以及载体的下一个元素" (∈ $u^ $U) ", 我们可以用它继续进行下去."))
      "重复这一过程, 对于一个元素" (∈ $u $U) ", 我们可以观察到要么一个有限序列"
      (∈ (tu0 $a_1 $a_2 $..h $a_n) $A^*) ", 要么一个无穷序列"
      (∈ (tu0 $a_1 $a_2 $..h) $A^NN) ". 可观察的结果是由" $A
      "的元素构成的有限列表和无穷列表的集合" (&= $A^inf (&+ $A^* $A^NN))
      "的元素.")
   (P "这些观察结果将被证明是所涉及的函子的终余代数的元素, 见下面的"
      (Ref "odd-even-merge") "和" (Ref "possibly-finite-lists")
      ". 但为了对余代数表述终性这一概念, 我们首先需要知道什么是"
      (Q "余代数同态") ". 同代数中一样, 它是底层集合之间的一个与运算交换的函数. "
      "例如, 令" (&= (T_ $X) (&c* $A $X)) "为上面所用的" (Q "无穷列表")
      "函子, 带有余代数" (func (tupa0 $h_1 $t_1) $U_1 (&c* $A $U_1)) "和"
      (func (tupa0 $h_2 $t_2) $U_2 (&c* $A $U_2))
      ". 从第一个余代数到第二个余代数的余代数同态由载体集合 (状态空间) 之间的一个函数"
      (func $f $U_1 $U_2) "构成, 它满足" (&= (&compose $h_2 $f) $h_1) "以及"
      (&= (&compose $t_2 $f) (&compose $f $t_1)) ", 即在"
      (Diagrams (Square $U_1 $f $U_2 $h_1 $h_2 $A $ $A #:bot 'eq)
                  "以及"
                  (Square $U_1 $f $U_2 $t_1 $t_2 $U_1 $f $U_2))
      "中. 这两个图表可以合并为一个:"
      (Diagrams (Square $U_1 $f $U_2 (tupa0 $h_1 $t_1) (tupa0 $h_2 $t_2)
                          (&c* $A $U_1) (&c* $id $f) (&c* $A $U_2))
                  "即合并为"
                  (Square $U_1 $f $U_2 (tupa0 $h_1 $t_1) (tupa0 $h_2 $t_2)
                          (T_ $U_1) (T_ $f) (T_ $U_2))))
   ((Definition #:id "coalgebra-map")
    "令" $T "为一个函子." (Br)
    "(i) 一个从" $T "余代数" (&step $U_1 $c_1 (T_ $U_1)) "到另一个" $T "余代数"
    (&step $U_2 $c_2 (T_ $U_2)) "的" (Em "余代数同态") " (或者说"
    (Em "余代数的映射") ", 或" (Em "余代数映射") ") 由载体集合之间的一个与运算交换的函数"
    (func $f $U_1 $U_2) "构成: " (&= (&compose $c_2 $f) (&compose (T_ $f) $c_1))
    ", 如下面的图表所表达的."
    (Square $U_1 $f $U_2 $c_1 $c_2 (T_ $U_1) (T_ $f) (T_ $U_2))
    "(ii) 一个" (Em "终余代数") (func $d $W (T_ $W))
    "是这样一个余代数, 使得对于每个余代数" (func $c $U (T_ $U))
    ", 都存在唯一的余代数映射" (&-> (tu0 $U $c) (tu0 $W $d))
    "{译注: 原文此处写作" (tu0 $U $C) ", 应为笔误.}.")
   (P "注意, 代数的初始性性质使我们能够定义从初始代数" (Em "出发")
      "的函数, 而余代数的终性性质给予我们定义" (Em "进入")
      "终余代数的函数的手段. 前面我们已经强调, 余代数背景中的典型之处在于, "
      "没有用于构造(余代数的)状态空间的元素的运算, 因此状态空间应当被看作黑盒. "
      "然而, 如果我们知道某个余代数是终的, 那么借助这一终性原理, "
      "我们实际上就可以在它的状态空间中构成元素. 下一个例子包含一些说明. "
      "除了作为构造元素的手段, 终性还允许我们在终余代数上定义各种运算, "
      "这将在下面的一系列例子中展示. (事实上, 以这种方式, "
      "人们可以在余代数之上放置某些代数结构, 在进程代数背景下对此的系统研究见 [67].)")
   (P "既然我们已经看到了初始性 (对于代数, 见" (Ref "initial-algebra")
      ") 和终性 (对于余代数) 的定义, 我们就能够看出它们形式上的相似之处. "
      "在非形式的层面上, 我们可以如下解释这些相似之处. 一个典型的初始性图表可以画成:"
      (Square (T_ $U) $ (T_ $V) (: (Lines "初始" "代数") $cong)
                  (Lines "基础步骤" "加上" "下一步骤")
                  $U (Txt "&ldquo;如此等等&rdquo;") $V
                  #:top 'dashed #:bot 'dashed)
      "这个图表中所定义的映射" (Q "如此等等") "把" (Q "下一步骤")
      "运算反复应用于" (Q "基础步骤") ". 终性图表中的模式是类似的:"
      (Square $V (Txt "&ldquo;如此等等&rdquo;") $U
                  (Lines "观察" "加上" "下一步骤") (: $cong (Lines "终" "余代数"))
                  (T_ $V) $ (T_ $U)
                  #:top 'dashed #:bot 'dashed)
      "在这种情况下, " (Q "如此等等") "映射捕获了通过反复应用" (Q "下一步骤")
      "运算而产生的观察. 这捕获了可观察行为.")
   (P "因此, 借助终性定义一个函数" (func $f $V $U) "的技术是: 把直接的观察连同"
      $f "的单个下一步骤描述为" $V "上的一个余代数结构. 然后函数" $f
      "通过重复而产生. 因此" $f "的余归纳定义并不" (Q "一下子") "确定" $f ", 而是"
      (Q "一步一步地") "确定它. 在下一章中, 我们将描述使用双模拟的证明技术, "
      "它们充分利用了余归纳定义的这种一步一步的特征.")
   (P "但首先我们具体地确定一个简单的余代数, 并展示我们如何能够使用终性.")
   ((Example #:id "odd-even-merge")
    "对于一个固定的集合" $A ", 考虑函子" (&= (T_ $X) (&c* $A $X))
    ". 我们断言这个函子的终余代数是由" $A "中的元素构成的无穷列表的集合" $A^NN
    ", 带有余代数结构"
    (MB (func $ht $A^NN (&c* $A $A^NN)))
    "由"
    (MB (split8 (&= (&head $alpha) (app $alpha $0))
                (Txt "以及")
                (&= (&tail $alpha) (: $lambda $x $. (app $alpha (&+ $x $1))))) ".")
    "给出. 因此" $head "取" $A "的元素构成的无穷序列"
    (tu0 (app $alpha $0) (app $alpha $1) (app $alpha $2) $..h)
    "的第一个元素, 而" $tail "取剩余的列表. 我们注意到函数对"
    (func $ht $A^NN (&c* $A $A^NN)) "是一个同构." (Br)
    "我们断言, 对于任意余代数" (func $vn $U (&c* $A $U))
    ", 存在唯一的余代数同态" (func $f $U $A^NN) "; 对于" (∈ $u $U) "和"
    (∈ $n $NN) ", 它由"
    (MB (&= (app (app $f $u) $n) (&value (app (Iter $next $n) $u))))
    "给出. 于是确实有" (&= (&compose $head $f) $value) "以及"
    (&= (&compose $tail $f) (&compose $f $next)) ", 这使得" $f
    "成为一个余代数映射. 而且" $f "是满足这两个方程的唯一函数, 这很容易验证." (Br)
    "在本章前面我们看到, 关于一个元素" (∈ $u $U) "我们所能观察到的是由" $A
    "的元素构成的, 以" (&value $u) ", " (&value (&next $u)) ", "
    (&value (&next (&next $u))) ", " $..h "的形式出现的无穷列表. 现在我们看到, "
    $u "的这一可观察行为恰好是到终余代数的唯一映射" $f "在" $u "处的结果"
    (∈ (app $f $u) $A^NN) ". 因此终余代数的元素给出了可观察行为. "
    "这对于终余代数来说是典型的." (Br)
    "一旦我们知道" $A^NN "是一个终余代数" -- "或者更确切地说, 带有一个终余代数结构"
    -- ", 我们就可以利用这种终性来定义进入" $A^NN
    "的函数. 让我们从一个简单的例子开始, 它涉及通过余归纳定义常值序列"
    (∈ (&= (&const $a) (tu0 $a $a $a $..h)) $A^NN) " (对于某个元素" (∈ $a $A)
    "). 我们将把这个常量定义为一个函数" (func (&const $a) $1 $A^NN) ", 其中"
    (&= $1 (setE $*)) "是一个单元集. 按照上面的解释, 我们需要在" $1
    "上给出一个余代数结构" (&-> $1 (&= (T_ $1) (&c* $A $1))) ", 使得"
    (&const $a) "通过重复而产生. 在这种情况下, 我们唯一想观察的东西就是元素"
    (∈ $a $A) "本身, 因此我们简单地把函数" (&\|-> $* (tu0 $a $*))
    "定义为余代数结构" (&-> $1 (&c* $A $1)) ". 确实, " (&const $a)
    "在下面的终性图表中产生."
    (Square $1 (&const $a) $A^NN (&\|-> $* (tu0 $a $*)) (: $cong $ht)
                (&c* $A $1) (&c* $id (&const $a)) (&c* $A $A^NN))
    "它表达的是" (&= (&head (&const $a)) $a) "以及"
    (&= (&tail (&const $a)) (&const $a)) "." (Br)
    "我们考虑另一个例子, 针对" (&= $A $NN) "的特殊情况. 现在我们希望(余归纳地)定义函数"
    (func $from $NN (^ $NN $NN)) ", 它把自然数" (∈ $n $NN) "映射为序列"
    (∈ (tu0 $n (&+ $n $1) (&+ $n $2) (&+ $n $3) $..h) (^ $NN $NN))
    ". 这涉及在我们试图定义的函数" $from "的定义域" $NN "上定义一个余代数结构"
    (&-> $NN (&c* $NN $NN)) ". 我们关于一个" (Q "状态") (∈ $n $NN)
    "所能进行的直接观察是" $n "本身, 而下一个状态则是" (&+ $n $1)
    " (在其中我们可以直接观察到" (&+ $n $1) "). 然后重复就导出了" (&from $n)
    ". 因此我们在下面的图表中定义函数" $from "."
    (Square $NN $from (^ $NN $NN) (: $lambda $n $. (tu0 $n (&+ $n $1))) (: $cong $ht)
                (&c* $NN $NN) (&c* $id $from) (&c* $NN (^ $NN $NN)))
    "于是它由方程" (&= (&head (&from $n)) $n) "以及"
    (&= (&tail (&from $n)) (&from (&+ $n $1))) "确定." (Br)
    "现在我们能够为第3章中的余归纳定义和证明的例子提供形式化的背景了. 例如, "
    "把两个无穷列表合并为一个的函数" (func $merge (&c* $A^NN $A^NN) $A^NN)
    "作为到终余代数" $A^NN "的唯一函数在下面的图表中产生:"
    (Square (&c* $A^NN $A^NN) $merge $A^NN
                (: $lambda (tu0 $alpha $beta) $. (tu0 (&head $alpha) (tu0 $beta (&tail $alpha))))
                (: $cong $ht)
                (&c* $A (@c* $A^NN $A^NN)) (&c* $id $merge) (&c* $A $A^NN))
    "注意, 我们在左边给" $merge "的定义域" (&c* $A^NN $A^NN)
    "配备的余代数结构, 对应于第3章中所用的" $merge "的定义性的" (Q "余归纳")
    "子句. 它表达了合并之后的直接观察, 连同下一个状态 (我们对它进行下一次直接观察)." (Br)
    "从上面图表的交换性可以得出"
    (MB (split8 (&= (&head (&merge $alpha $beta)) (&head $alpha))
                (Txt "以及")
                (&= (&tail (&merge $alpha $beta)) (&merge $beta (&tail $alpha)))) ".")
    "函数" (func $odd $A^NN $A^NN) "可以类似地余归纳地定义, 也就是说, 借助" $A^NN
    "的终性, 如下:"
    (Square $A^NN $odd $A^NN
                (: $lambda $alpha $. (tu0 (&head $alpha) (&tail (&tail $alpha))))
                (: $cong $ht)
                (&c* $A $A^NN) (&c* $id $odd) (&c* $A $A^NN))
    "左边" $A^NN "上的余代数结构借助终性产生一个唯一的余代数同态, 称为" $odd
    ". 根据图表的交换性, 它满足:"
    (MB (split8 (&= (&head (&odd $alpha)) (&head $alpha))
                (Txt "以及")
                (&= (&tail (&odd $alpha)) (&odd (&tail (&tail $alpha))))) ".")
    "同以前一样, 我们定义"
    (MB (&= (&even $alpha) (&odd (&tail $alpha))) ".")
    "接下来我们对" $A^NN "中的所有" $alpha "证明: "
    (&= (&merge (&odd $alpha) (&even $alpha)) $alpha) ", 方法是证明"
    (&compose $merge (tupa0 $odd $even)) "是一个从" (tu0 $A^NN $ht) "到"
    (tu0 $A^NN $ht) "的余代数同态. 于是所需的等式由唯一性得出, 因为恒等函数"
    (func $id $A^NN $A^NN) "(平凡地)也是一个同态"
    (&-> (tu0 $A^NN $ht) (tu0 $A^NN $ht))
    ". 因此, 我们所需要证明的就是我们有一个同态, 即"
    (MB (&= (&compose $ht (@compose $merge (tupa0 $odd $even)))
            (&compose (@c* $id (@compose $merge (tupa0 $odd $even))) $ht)) ".")
    "这由以下两个计算得出."
    (eqn* ((&head (&merge (&odd $alpha) (&even $alpha))) $= (&head (&odd $alpha)))
          ($ $= (: (&head $alpha) ".")))
    "以及:"
    (eqn* ((&tail (&merge (&odd $alpha) (&even $alpha))) $= (&merge (&even $alpha) (&tail (&odd $alpha))))
          ($ $= (&merge (&even $alpha) (&odd (&tail (&tail $alpha)))))
          ($ $= (&merge (&odd (&tail $alpha)) (&even (&tail $alpha))))
          ($ $= (: (app (@compose $merge (tupa0 $odd $even)) (&tail $alpha)) ".")))
    "在第7章中, 将介绍证明上面这类事实的另一种方法, 它基于双模拟的概念.")
   (P "显然, 代数映射与余代数映射之间存在形式上的相似之处. "
      "我们把验证余代数映射可以像函数那样复合, 以及余代数的载体上的恒等函数是一个余代数映射, "
      "留给读者. 还有下面的结果, 它" -- "包括其证明" -- "与" (Ref "lambek") "对偶.")
   ((Lemma #:id "final-unique")
    "(i) 终余代数如果存在, 那么是唯一确定的 (在相差同构的意义下)." (Br)
    "(ii) 一个终余代数" (&-> $W (T_ $W)) "是函子" $T "的一个不动点"
    (: $W (^^ $rarr-s $cong) (T_ $W)) ". " $EmptySmallSquare)
   (P "终余代数是单调函数的最大不动点的推广. 同初始代数一样, "
      "终余代数的存在性比它们实际的(内部)结构更为重要. "
      "它们的使用完全由它们的终性性质决定, 而不是由它们的结构决定. "
      "通常, 终余代数的存在性由相关函子 (以及底层范畴) 的一般性质得出, 见例如 [43, 66].")
   (P "进入终余代数的余代数映射的唯一存在性有两个方面: 存在性, 它给予我们余归纳定义原理; "
      "以及唯一性, 它给予我们余归纳证明原理. "
      "这将在一系列例子中进一步说明, 这些例子将占据本章余下的部分.")
   ((Example #:id "possibly-finite-lists")
    "不难证明, 函子" (&= (T_ $X) (&+ $1 (@c* $A $X)))
    "的终余代数以" $A "的元素构成的有限列表和无穷列表的集合"
    (&= $A^inf (&+ $A^* $A^NN)) "为载体. 相关联的" (Q "可能的下一个") "余代数结构"
    (MB (split8 (func $pn $A^inf (&+ $1 (&c* $A $A^inf)))
                (Txt "是")
                (&\|-> $alpha (Cases ((app $kappa $*) (If (&= $alpha (tu0 $))))
                                     ((app $kappa^ (tu0 $a $alpha^)) (If (&= $alpha (&d* $a $alpha^))))))))
    "是终的: 对于函子" $T "的任意余代数" (func $g $U (&+ $1 (@c* $A $U)))
    ", 存在唯一的余代数同态" (func $f $U $A^inf)
    ". 在本章前面, 我们把" $A^inf "中这样的列表确定为那些其运算签名由" $T
    "描述的机器的可观察行为." (Br)
    "我们给出对这样的有限和无穷列表进行余归纳定义的一些例子. 首先是一个简单的例子, "
    "它把空列表" (func $nil $1 $A^inf) "描述为如下情形中的唯一余代数同态."
    (Square $1 $nil $A^inf $kappa (: $cong $pn)
                (&+ $1 (@c* $A $1)) (&+ $id (@c* $id $nil)) (&+ $1 (@c* $A $A^inf)))
    "这把" $nil "确定为" (&compose $pn^-1 $kappa) ". 我们把前缀运算"
    (func $cons (&c* $A $A^inf) $A^inf) "定义为" (&compose $pn^-1 $kappa^) "." (Br)
    "我们可以通过由"
    (MB (&\|-> $alpha (Cases ((app $kappa $*) (If (&= $alpha $nil)))
                             ((app $kappa^ (tu0 $a $beta)) (If (&= $alpha (&cons $a $beta)))))))
    "给出的余代数结构" (func $list_incl_struct $A^* (&+ $1 (@c* $A $A^*)))
    ", 余归纳地定义一个列表包含函数" (func $list_incl $A^* $A^inf)
    ". 我们把(余归纳地)定义无穷列表的包含" (&-> $A^NN $A^inf) "留给读者." (Br)
    "下一个更严肃的例子涉及连接函数" (func $conc (&c* $A^inf $A^inf) $A^inf)
    ", 它对于两个列表" (∈ $x $y $A^inf) "给出一个新列表"
    (∈ (&conc $x $y) $A^inf)
    "{译注: 原文此处写作" (&cons $x $y) ", 应为笔误.}, 后者包含" $x "的元素, 后面跟着"
    $y "的元素. 余归纳地, 我们通过规定在这个新列表" (&conc $x $y)
    "上可能的观察是什么来定义" (&conc $x $y) ". 具体地说, 这意味着我们应当定义"
    (&pn (&conc $x $y)) "是什么. 我们关于连接的直觉告诉我们, 如果" $x
    "不是空列表 (即如果" (∈ (&!= (&pn $x) (app $kappa $*)) $1)
    "), 那么可能的下一个" (&pn (&conc $x $y)) "就是" $x "的可能的下一个"
    (&pn $x) ", 否则就是" $y "的可能的下一个" (&pn $y)
    ". 这由余代数结构" (func $conc_struct (&c* $A^inf $A^inf) (&+ $1 (@c* $A (@c* $A^inf $A^inf))))
    "捕获, 它由下式给出:"
    (MB (&\|-> (tu0 $alpha $beta)
               (Cases ((app $kappa $*) (If (&= (&pn $alpha) (&pn $beta) (app $kappa $*))))
                      ((app $kappa^ (tu0 $a (tu0 $alpha^ $beta)))
                       (If (&= (&pn $alpha) (app $kappa^ (tu0 $a $alpha^)))))
                      ((app $kappa^ (tu0 $b (tu0 $alpha $beta^)))
                       (If (&= (&pn $alpha) (app $kappa $*)) (Mtext "&nbsp;且&nbsp;")
                           (&= (&pn $beta) (app $kappa^ (tu0 $b $beta^))) ".")))))
    "我们希望定义的连接函数" (func $conc (&c* $A^inf $A^inf) $A^inf)
    "作为由" $conc_struct "得到的唯一余代数映射而产生." (Br)
    "感兴趣的读者也许希望 (借助唯一性!) 证明:"
    (eqn* ((&conc $x $nil) $= (&= $x (&conc $nil $x)))
          ((&conc (&conc $x $y) $z) $= (: (&conc $x (&conc $y $z)) ".")))
    "人们也许还希望证明" (&= (&conc (&cons $a $x) $y) (&cons $a (&conc $x $y)))
    ". 最简单的方法是证明在两边应用" $pn "得到相同的结果. 这样我们就完成了, 因为"
    $pn "是一个同构.")
   ((Example #:id "extended-naturals")
    "考虑" (Ref "nat-initial") "中的函子" (&= (T_ $X) (&+ $1 $X))
    ". 回忆一下, 它的初始代数由自然数集合" (&= $NN (setE $0 $1 $2 $..h))
    "给出, 以零函数和后继函数的余元组作为代数结构"
    (&: (li0 $0 $S) (: (&+ $1 $NN) (^^ $rarr-s $cong) $NN)) "." (Br)
    $T "的终余代数" (: $NN-bar (^^ $rarr-s $cong) (&+ $1 $NN-bar)) "是集合"
    (MB (&= $NN-bar (&union (setE $0 $1 $2 $..h) (setE $inf))))
    "即添加了一个额外元素" $inf "的自然数. 终余代数结构" (&-> $NN-bar (&+ $1 $NN-bar))
    "最好称为前驱" $pred ", 因为它把"
    (MB (split8 (&\|-> $0 (app $kappa $*))
                (&\|-> (&+ $n $1) (app $kappa^ $n))
                (&\|-> $inf (app $kappa^ $inf))))
    "其中我们明确写出了余投影" (&cm $kappa $kappa^) ", 以便强调"
    (∈ (&pred $x) (&+ $1 $NN-bar)) "所属的" $+ "分量. 这个终余代数可以通过在前一个例子中, 对函子"
    (&\|-> $X (&+ $1 (@c* $A $X))) "取单元集" $1 "作为常集合" $A
    "而得到. 而且确实, 集合" (&= (^ $1 $inf) (&+ (&star $1) (^ $1 $NN)))
    "同构于" $NN-bar ". 于是" (Q "可能的下一个") "运算"
    (func $pn (^ $1 $inf) (&+ $1 (@c* $1 (^ $1 $inf)))) "确实就是前驱." (Br)
    "这个终余代数" (func $pred $NN-bar (&+ $1 $NN-bar)) "的定义性质说的是, "
    "对于每个带有函数" (func $f $U (&+ $1 $U)) "的集合" $U
    ", 在下面的图表中都存在唯一的函数" (func $g $U $NN-bar) "."
    (Square $U $g $NN-bar $f (: $cong $pred)
                (&+ $1 $U) (&+ $id $g) (&+ $1 $NN-bar) #:top 'dashed #:bot 'dashed)
    "这说的是, " $g "是满足"
    (MB (&= (&pred (app $g $x))
            (Cases ((app $kappa $*) (If (&= (app $f $x) (app $kappa $*))))
                   ((app $kappa^ (app $g $x^)) (If (&= (app $f $x) (app $kappa^ $x^)) ".")))))
    "的唯一函数. 这个函数" $g "给出了我们关于带有一个按钮" (&-> $X (&+ $1 $X))
    "的系统所能观察到的行为, 正如第2章中第一个(余代数)例子所提到的." (Br)
    "现在考虑由"
    (MB (&= (appl $f $x $y)
            (Cases ((app $kappa $*) (If (&= (&pred $x) (&pred $y) (app $kappa $*))))
                   ((app $kappa^ (tu0 $x^ $y)) (If (&= (&pred $x) (app $kappa^ $x^))))
                   ((app $kappa^ (tu0 $x $y^))
                    (If (&= (&pred $x) (app $kappa $*)) ", "
                        (&= (&pred $y) (app $kappa^ $y^)) ".")))))
    "定义的函数" (func $f (&c* $NN-bar $NN-bar) (&+ $1 (@c* $NN-bar $NN-bar)))
    ". 这个" $f "在" (&c* $NN-bar $NN-bar) "上给出了一个关于我们正在考虑的函子"
    (&\|-> $X (&+ $1 $X)) "的余代数结构. 因此它在如下情形中产生唯一的余代数同态"
    (func $oplus (&c* $NN-bar $NN-bar) $NN-bar) "."
    (Square (&c* $NN-bar $NN-bar) $oplus $NN-bar $f (: $cong $pred)
                (&+ $1 (@c* $NN-bar $NN-bar)) (&+ $id $oplus) (&+ $1 $NN-bar))
    "因此" $oplus "是满足"
    (MB (&= (&pred (&oplus $x $y))
            (Cases ((app $kappa $*) (If (&= (&pred $x) (app $kappa $*) (&pred $y))))
                   ((app $kappa^ (&oplus $x $y^))
                    (If (&= (&pred $x) (app $kappa $*)) ", " (&= (&pred $y) (app $kappa^ $y^))))
                   ((app $kappa^ (&oplus $x^ $y)) (If (&= (&pred $x) (app $kappa^ $x^)) ".")))))
    "的唯一函数" (&-> (&c* $NN-bar $NN-bar) $NN-bar) ". 不难看出, 对于" (∈ $n $m $NN)
    "有" (&= (&oplus $n $m) (&+ $n $m)) ", 并且" (&= (&oplus $n $inf) $inf (&oplus $inf $n))
    ", 因此" $oplus "的表现就像" $NN-bar "中" (Q "扩展的")
    "自然数上的加法. 很容易验证, 这个加法函数" (func $oplus (&c* $NN-bar $NN-bar) $NN-bar)
    "是我们在前一个例子中引入的连接函数" (func $conc (&c* $A^inf $A^inf) $A^inf)
    "的特殊情况 (对于" (&= $A $1) "). 这一特殊情况在一个重要的方面与众不同: "
    "可以证明, 扩展的自然数上的连接 (或者说加法) " (func $oplus (&c* $NN-bar $NN-bar) $NN-bar)
    "是可交换的" -- "例如借助唯一性, 或者借助双模拟 (细节见 [65])" --
    "而连接" (func $conc (&c* $A^inf $A^inf) $A^inf) "一般而言不是可交换的. 如果" $A
    "至少有两个元素, 那么" (&!= (&conc $x $y) (&conc $y $x))
    ", 因为它们产生不同的观察, 例如对于" (&cm $x $y)
    "都是包含不同元素的单元素序列的情况.")
   ((Example #:id "list-coalgebra")
    "我们考虑函子" (&= (T_ $X) (&list (&c* $A $X))) ", 其中" $A
    "是一个常集合. 对于一个函数" (func $f $X $Y) ", 它给出一个函数"
    (&-> (&list (&c* $A $X)) (&list (&c* $A $Y))) ", 后者把"
    (tupa0 (tu0 $a_1 $x_1) $..h (tu0 $a_n $x_n)) "送到"
    (tupa0 (tu0 $a_1 (app $f $x_1)) $..h (tu0 $a_n (app $f $x_n)))
    ". 这个函子的一个余代数" (&-> $X (&list (&c* $A $X)))
    "是这样一个函数, 它把一个状态" (∈ $x $X) "映射为由序对" (tu0 $a_i $x_i)
    "构成的有限列表, 每个序对由一个标签" (∈ $a_i $A) "和一个后继状态" (∈ $x_i $X)
    "构成. 由于这种向下一状态的转移可以重复, 这样一个余代数描述了一棵可能无穷深的树, "
    "它具有有限多个有序的分支, 每个分支都带有一个来自" $A "的标签." (Br)
    "例如, 下面这棵带有无穷的标签集合" (_ (@ $a_n) (∈ $n $NN)) "的树:"
    infinite-tree.svg
    "可以描述为状态空间" (&= $NN-bar (&union $NN (setE $inf))) "上的一个余代数"
    (func $t $NN-bar (&list (&c* $A $NN-bar))) ", 如下:"
    (MB (split8 (&= (app $t $inf) (tupa0 $) $nil)
                (Txt "以及")
                (&= (app $t $n) (tupa0 (tu0 $a_n (&+ $n $1)) (tu0 (_ $a (&- $n $1)) $inf)
                                       $..h (tu0 $a_0 $inf)))) ".")
    "我们在这个例子中的目标是, 对于任意" $T "余代数" (func $t $X (&list (&c* $A $X)))
    ", 定义两个经典的遍历" (Q "算法") (app $bf $dummy) "和" (app $df $dummy)
    ", 分别用于广度优先和深度优先遍历, 它们给出函数" (func (&bf $t) $X $A^inf) "和"
    (func (&df $t) $X $A^inf) ", 以广度优先或深度优先的顺序, "
    "把树" $t "中出现的元素描述为一个可能无穷的列表中的元素. 这些函数"
    (&bf $t) "和" (&df $t) "是利用" (&= $A^inf (&+ $A^* $A^NN))
    "的终性来定义的, 它是函子" (&\|-> $X (&+ $1 (@c* $A $X)))
    "的终余代数 (的载体) (见" (Ref "possibly-finite-lists")
    "). 这分两步完成: 我们首先在" (&list (&c* $A $X)) "上放置两个余代数结构"
    (func (&bfs $t) (&list (&c* $A $X)) (&+ $1 (@c* $A (&list (&c* $A $X))))) "和"
    (func (&dfs $t) (&list (&c* $A $X)) (&+ $1 (@c* $A (&list (&c* $A $X)))))
    ". 借助终性, 它们将产生两个余代数同态"
    (func (&bfh $t) (&list (&c* $A $X)) $A^inf) "和"
    (func (&dfh $t) (&list (&c* $A $X)) $A^inf) ". 然后我们定义:"
    (MB (split8 (&= (&bf $t) (func (&compose (&bfh $t) $t) $X $A^inf))
                (Txt "以及")
                (&= (&df $t) (func (&compose (&dfh $t) $t) $X $A^inf))) ".")
    "因此我们唯一应该做的就是在" (&list (&c* $A $X)) "上定义两个余代数结构"
    (&bfs $t) "和" (&dfs $t) ", 作为函数"
    (&-> (&list (&c* $A $X)) (&+ $1 (@c* $A (&list (&c* $A $X)))))
    ". 我们取:"
    (MB (split8 (: $ell (^^ $\|-> (&bfs $t))
                   (Cases ($* (If (&= $ell $nil)))
                          ((tu0 $a (&d* $ell^ (app $t $x))) (If (&= $ell (&cons (tu0 $a $x) $ell^))))))
                (: $ell (^^ $\|-> (&dfs $t))
                   (Cases ($* (If (&= $ell $nil)))
                          ((tu0 $a (&d* (app $t $x) $ell^)) (If (&= $ell (&cons (tu0 $a $x) $ell^))))))))
    "其中" $d* "是" (&list (&c* $A $X)) "上的连接." (Br)
    "我们在一个例子中说明所得到的函数" (func (&cm (&bf $t) (&df $t)) $X $A^inf)
    ". 因此考虑树"
    finite-tree.svg
    "它在状态空间" (&= $X (setE $0 $1 $2 $3)) "上, 余代数结构"
    (func $t $X (&list (&c* $A $X))) "给出为"
    (MB (&cm (&= (app $t $0) (tupa0 (tu0 $a_1 $1) (tu0 $a_2 $2)))
             (&= (app $t $1) (tupa0 (tu0 $a_3 $3) (tu0 $a_4 $3)))
             (&= (app $t $2) (tupa0 (tu0 $a_5 $3) (tu0 $a_6 $3)))
             (&= (app $t $3) (tupa0 $))) ".")
    "于是我们可以计算出树" $t "所得到的两个广度优先和深度优先遍历为:"
    (eqn* ((app (&bf $t) $0) $= (app (&bfh $t) (app $t $0)))
          ($ $= (app (&bfh $t) (tupa0 (tu0 $a_1 $1) (tu0 $a_2 $2))))
          ($ $= (&d* $a_1 (app (&bfh $t) (tupa0 (tu0 $a_2 $2) (tu0 $a_3 $3) (tu0 $a_4 $3)))))
          ($ $= (&d* $a_1 $a_2 (app (&bfh $t) (tupa0 (tu0 $a_3 $3) (tu0 $a_4 $3)
                                                     (tu0 $a_5 $3) (tu0 $a_6 $3)))))
          ($ $= (: (&d* $a_1 $a_2 $a_3 $a_4 $a_5 $a_6) "."))
          ((app (&df $t) $0) $= (app (&dfh $t) (tupa0 (tu0 $a_1 $1) (tu0 $a_2 $2))))
          ($ $= (&d* $a_1 (app (&dfh $t) (tupa0 (tu0 $a_3 $3) (tu0 $a_4 $3) (tu0 $a_2 $2)))))
          ($ $= (&d* $a_1 $a_3 $a_4 (app (&dfh $t) (tupa0 (tu0 $a_2 $2)))))
          ($ $= (&d* $a_1 $a_3 $a_4 $a_2 (app (&dfh $t) (tupa0 (tu0 $a_5 $3) (tu0 $a_6 $3)))))
          ($ $= (: (&d* $a_1 $a_3 $a_4 $a_2 $a_5 $a_6) ".")))
    "{译注: 原文第三行和第七行中的列表漏写了尖括号, 这里已补上.}" (Br)
    "这些计算依赖于映射" (&bfh $t) "和" (&dfh $t) "是(函子"
    (&\|-> $X (&+ $1 (@c* $A $X))) "的)余代数同态. 像这样借助初始性或终性来定义"
    (Q "算法") ", 就产生了某些典范的方程, 它们可以用于推理, 例如用于正确性证明. "
    "这已经被Bird和Meertens发展成为一种编程方法论, 更多信息 (大多涉及初始性) "
    "以及更多参考文献见最近的文献 [12]. 在这一背景下, 终性最早在 [47] 中被使用." (Br)
    "完全基于初始性和终性的实际编程可以在语言Charity中进行, 见 [15] 以及其中提到的参考文献.")
   (H2. "余归纳证明与双模拟" #:id "bisimulation")
   (P "在本章中, 我们将对前面的一个余归纳证明给出另一种表述. "
      "新的证明并不(直接)利用终性(的唯一性方面), 而是利用了"
      (Em "双模拟") "的概念. 我们还给出一个新的例子, "
      "然后表述一般的情形, 使我们能够借助双模拟来证明终余代数上的等式.")
   (P "我们从" (Ref "odd-even-merge") "回忆起, 函子" (&= (T_ $X) (&c* $A $X))
      "的终余代数是由" $A "的元素构成的无穷列表的集合" $A^NN ", 带有余代数结构"
      $ht ". 这个载体" $A^NN "上的一个" (Em "双模拟") "是" $A^NN "上满足"
      (MB (&=> (appl $R $alpha $beta)
               (Cases ((&= (&head $alpha) (&head $beta)) (Mtext ",&nbsp;并且"))
                      ((: (appl $R (&tail $alpha) (&tail $beta)) ".")))))
      "的一个关系" $R ".")
   (P "现在" $A^NN "满足如下的" (Em "余归纳证明原理")
      ", 简称为cpp: 对于" $A^NN "中的所有" $alpha "和" $beta ","
      (MBL "(cpp)" (Txt "若对于" $A^NN "上的某个双模拟" $R "有" (appl $R $alpha $beta)
                        ", 则" (&= $alpha $beta) "."))
      "在给出这一原理的证明 (它将基于" $A^NN "的终性) 之前, "
      "我们通过再一次证明对于" $A^NN "中的所有" $alpha "有"
      (MB (&= (&merge (&odd $alpha) (&even $alpha)) $alpha))
      "来说明它的用法. 为此, 在" $A^NN "上定义如下关系:"
      (MB (&= $R (setI (tu0 (&merge (&odd $alpha) (&even $alpha)) $alpha)
                       (∈ $alpha $A^NN))) ".")
      "为了证明上面的等式, 根据余归纳证明原理 (cpp), 只需证明" $R
      "是一个双模拟. 这通过证明上面提到的两个要求而得出. 首先, 对于" $R
      "中的每个序对" (tu0 (&merge (&odd $alpha) (&even $alpha)) $alpha)
      ", 我们有相等的" $head ":"
      (eqn* ((&head (&merge (&odd $alpha) (&even $alpha))) $= (&head (&odd $alpha)))
            ($ $= (: (&head $alpha) ".")))
      "其次, 如果我们有" $R "中的一个序对" (tu0 (&merge (&odd $alpha) (&even $alpha)) $alpha)
      ", 那么在两边应用" $tail "就得到" $R "中的一个新的序对, 因为利用"
      (&= $even (&compose $odd $tail)) ", 我们可以改写"
      (eqn* ((&tail (&merge (&odd $alpha) (&even $alpha))) $= (&merge (&even $alpha) (&tail (&odd $alpha))))
            ($ $= (&merge (&odd (&tail $alpha)) (&odd (&tail (&tail $alpha)))))
            ($ $= (: (&merge (&odd (&tail $alpha)) (&even (&tail $alpha))) "."))))
   (P "为了证明cpp, 令" $R "为" $A^NN "上的任意双模拟. 如果我们把" $R
      "看作一个(序对的)集合, 那么可以通过定义一个函数"
      (MB (split8 (func $gamma $R (&c* $A $R))
                  (Txt "为")
                  (&\|-> (tu0 $alpha $beta) (tu0 (&head $alpha) (tu0 (&tail $alpha) (&tail $beta))))) ".")
      "给它配备一个" (&c* $A (@ $dummy)) "余代数结构. 注意" $gamma "是良定义的, 因为"
      (tu0 (&tail $alpha) (&tail $beta)) "在" $R "中, 这是由于" $R
      "是一个双模拟. 现在很容易证明两个投影函数"
      (MB (split8 (func $pi_1 $R $A^NN) (Txt "以及") (func $pi_2 $R $A^NN)))
      "是从" (tu0 $R $gamma) "到" (tu0 $A^NN $ht) "的余代数同态. 因此由" $A^NN
      "的终性(的唯一性方面)得出" (&= $pi_1 $pi_2) ". 也就是说, 如果"
      (appl $R $alpha $beta) ", 那么" (&= $alpha $beta) ".")
   (P "我们继续考虑另一个函子的双模拟.")
   ((Example #:id "bisim-finite-powerset")
    "我们定义一个函子" $B "为"
    (MB (&= (app $B $X) (P* (&c* $A $X)) (setI $V (&sube $V (&c* $A $X)))))
    "正如我们在第2章的第五个余代数例子中看到的, 一个带标签的转换系统"
    (tu0 $X $A (_ $-> $X)) "可以等同于一个" $B "余代数"
    (func (_ $alpha $X) $X (app $B $X)) ", 其中"
    (∈ (tu0 $a $s^) (app (_ $alpha $X) $s)) "当且仅当" (&trX $s $a $X $s^)
    ". 换言之, 所有带标签的转换系统的类与所有" $B "余代数的类相同. 令"
    (tu0 $X $A (_ $-> $X)) "和" (tu0 $Y $A (_ $-> $Y))
    "为两个具有相同标签集合" $A "的带标签的转换系统. 一个有趣的问题是, "
    "就转换结构" (_ $-> $X) "和" (_ $-> $Y) "而言, 这两个转换系统 (作为余代数"
    (_ $alpha $X) "和" (_ $alpha $Y) ") 之间的余代数同态是什么. 根据定义, 一个"
    $B "同态" (&: $f (&-> (_ $alpha $X) (_ $alpha $Y))) "是一个函数"
    (func $f $X $Y) ", 满足" (&= (&compose (app $B $f) (_ $alpha $X))
                                (&compose (_ $alpha $Y) $f))
    ", 其中函数" (app $B $f) " (也记作" (P* (&c* $A $f)) ") 由"
    (MB (&= (app (app $B $f) $V) (app (P* (&c* $A $f)) $V)
            (setI (tupa0 $a (app $f $s)) (∈ (tupa0 $a $s) $V))) ".")
    "定义. 可以很容易地证明, 等式"
    (&= (&compose (app $B $f) (_ $alpha $X)) (&compose (_ $alpha $Y) $f))
    "等价于以下两个条件:"
    (Ol (Li "对于" $X "中的所有" $s^ ", 如果" (&trX $s $a $X $s^) ", 那么"
            (&trX (app $f $s) $a $Y (app $f $s^)) ";")
        (Li "对于" $Y "中的所有" $t ", 如果" (&trX (app $f $s) $a $Y $t)
            ", 那么存在" $X "中的" $s^ "满足" (&trX $s $a $X $s^) "且"
            (&= (app $f $s^) $t) "."))
    "因此一个同态就是一个保持并反映转换的函数. 这一概念是相当标准的, "
    "但有时只要求保持, 见例如 [39]." (Br)
    "对于转换系统, 有如下众所周知的双模拟概念 [50, 53]: 转换系统" $X "和" $Y
    " (同上) 之间的一个双模拟是一个关系" (&sube $R (&c* $X $Y)) ", 它对于所有"
    (∈ (tupa0 $s $t) $R) "满足"
    (Ol (Li "对于" $X "中的所有" $s^ ", 如果" (&trX $s $a $X $s^) ", 那么存在" $Y "中的"
            $t^ "满足" (&trX $t $a $Y $t^) "且" (∈ (tupa0 $s^ $t^) $R) ";")
        (Li "对于" $Y "中的所有" $t^ ", 如果" (&trX $t $a $Y $t^) ", 那么存在" $X "中的"
            $s^ "满足" (&trX $s $a $X $s^) "且" (∈ (tupa0 $s^ $t^) $R) "."))
    "两个转换系统" $X "和" $Y "之间的双模拟关系的一个具体例子如下. 考虑两个系统" $X "和" $Y ":"
    (Diagrams (Diagram (list (list $s_0 $s_1 $..h)
                             (list $s_0^ $s_1^))
                       #:prefix (: $X $=)
                       (:arr '(0 0) '(1 0) #:a $b)
                       (:arr '(1 0) '(2 0) #:a $b #:style 'dashed)
                       (:arr '(0 0) '(0 1) #:a $a)
                       (:arr '(1 0) '(1 1) #:a $a))
              (Diagram (list (list $t) (list $t^))
                       #:prefix (: $Y $=)
                       (:arr '(0 0) '(0 0) #:b $b #:style 'loop)
                       (:arr '(0 0) '(0 1) #:a $a)))
    "于是关系" (&union (setI (tupa0 $s_i $s_j) (&>= (&cm $i $j) $0))
                       (setI (tupa0 (_^ $s $i $prime) (_^ $s $j $prime)) (&>= (&cm $i $j) $0)))
    "是" $X "上的一个双模拟. 而" (&union (setI (tupa0 $s_i $t) (&>= $i $0))
                                       (setI (tupa0 (_^ $s $i $prime) $t^) (&>= $i $0)))
    "是" $X "与" $Y "之间的一个双模拟. 注意由" (&= (app $f $s_i) $t) "以及"
    (&= (app $f (_^ $s $i $prime)) $t^) "定义的函数" (func $f $X $Y)
    "是一个同态, 而不存在从" $Y "到" $X "的反方向的同态." (Br)
    "由于基数的原因, 终" $B "余代数不可能存在: 根据" (Ref "final-unique")
    " (ii), 任何终余代数都是一个不动点: " (&cong $X (P* (&c* $A $X)))
    ", 而这样的集合是不存在的, 因为后一个集合的基数严格大于" $X
    "的基数 (对于非平凡的标签集合" $A "). 因此我们限制于所谓的"
    (Em "有限分支") "的转换系统, 它们对于所有状态" $s "满足"
    (MB (setI (tupa0 $a $s^) (&trX $s $a $X $s^)) (Mtext "&nbsp;是有限的."))
    "{译注: 原文此处的集合写作" (setI (tupa0 $a $s) (&trX $s $a $X $s^))
    ", 应为笔误.} 这样的系统可以等同于函子"
    (MB (&= (app (_ $B (Mi "f")) $X) (app $PPPP_f (&c* $A $X))
            (setI (&sube $V (&c* $A $X)) (: $V (Mtext "&nbsp;是有限的")))) ".")
    "的余代数. 对于这个函子, 终余代数" (Em "确实") "存在. 其证明有些技术性, 归功于Barr [8] "
    "(亦见 [64, 65]), 这里略去 (参见第2章中的讨论)." (Br)
    "在下文中, 令" (tu0 $P $pi) "为一个终" (_ $B (Mi "f")) "余代数. "
    "借用并发理论的术语, 我们称" $P "的元素为" (Em "进程")
    ". 同以前一样, 令" (&<=> (&step $p $a $p^) (∈ (tupa0 $a $p^) (app $pi $p)))
    ". 我们证明, 同无穷列表的例子类似, " (tu0 $P $pi) "满足一个余归纳证明原理:"
    (MBL "(cpp)" (Txt "若对于" $P "上的某个双模拟" $R "有" (appl $R $p $p^)
                      ", 则" (&= $p $p^) "."))
    "这一原理的证明的本质同样是这样一个观察: 任何双模拟" (&sube $R (&c* $P $P))
    "都可以配备一个余代数结构: 只需对于" $R "中的" (tupa0 $p $q) ", 通过"
    (MB (&= (app $gamma (tupa0 $p $q))
            (setI (tupa0 $a (tupa0 $p^ $q^))
                  (: (&step $p $a $p^) (Mtext "&nbsp;且&nbsp;") (&step $q $a $q^)))) ".")
    "定义" (func $gamma $R (app $PPPP_f (&c* $A $R)))
    ". 由" $R "的双模拟性质可以得出, 两个投影函数" (func $pi_1 $R $P) "和"
    (func $pi_2 $R $P) "是余代数同态. 于是根据" $P
    "的终性, 这两个同态必定相等, 这就证明了cpp." (Br)
    "本例最后给出进程上的一个非确定性合并运算的余归纳定义, "
    "以及借助 (cpp) 对它的一些性质的证明. 为此, 我们给" (&c* $P $P)
    "配备如下的" (_ $B (Mi "f")) "余代数结构:"
    (MB (CD ((@c* $P $P) (Ar $beta #:w "+8em") (app $PPPP_f (&c* $A (@c* $P $P))))
            ((tupa0 $p $q) (^^ (Mo "&#10236;" #:attr* '((stretchy "true"))) (hlab $ #:w "+8em"))
             (&union (setI (tupa0 $a (tupa0 $p^ $q)) (&step $p $a $p^))
                     (setI (tupa0 $a (tupa0 $p $q^)) (&step $q $a $q^))))))
    "根据" $P "的终性, 存在唯一的" (_ $B (Mi "f")) "同态"
    (func $merge (&c* $P $P) $P) ". 由" $merge "是转换系统的同态 (即"
    (&= (&compose (P* (&c* $A $merge)) $beta) (&compose $pi $merge))
    ") 这一事实可以得出, 它满足如下规则:"
    (MB (split8 (&rule (&step $p $a $p^)
                       (&step (: $merge $af (tupa0 $p $q)) $a (: $merge $af (tupa0 $p^ $q))))
                (Txt "以及")
                (&rule (&step $q $a $q^)
                       (&step (: $merge $af (tupa0 $p $q)) $a (: $merge $af (tupa0 $p $q^))))) ".")
    "函数" $merge "满足许多熟悉的性质. 令" $p_0 "为" (Em "终止的")
    "进程: 形式上, " (&= $p_0 (app (^ $pi $-1) $empty)) ", 对于它不存在转换. "
    "以下等式"
    (Ol (Li (&= (: $merge $af (tupa0 $p_0 $p)) $p) ";")
        (Li (&= (: $merge $af (tupa0 $p $q)) (: $merge $af (tupa0 $q $p))) ";")
        (Li (&= (: $merge $af (tupa0 (: $merge $af (tupa0 $p $q)) $r))
                (: $merge $af (tupa0 $p (: $merge $af (tupa0 $q $r))))) ","))
    "是 (cpp) 以及如下事实的推论: 以下关系是" $P "上的双模拟:"
    (Ol (Li (setI (tu0 (: $merge $af (tupa0 $p_0 $p)) $p) (∈ $p $P)) ";")
        (Li (setI (tu0 (: $merge $af (tupa0 $p $q)) (: $merge $af (tupa0 $q $p))) (∈ $p $q $P)) ";")
        (Li (setI (tu0 (: $merge $af (tupa0 (: $merge $af (tupa0 $p $q)) $r))
                       (: $merge $af (tupa0 $p (: $merge $af (tupa0 $q $r)))))
                  (∈ $p $q $r $P)) "."))
    "例如, 第一个关系是一个双模拟, 因为对于" $P "中的任意" $p ", 我们有转换"
    (MB (split8 (&step (: $merge $af (tupa0 $p_0 $p)) $a (: $merge $af (tupa0 $p_0 $p^)))
                (Txt "当且仅当")
                (: (&step $p $a $p^) ",")))
    "并且" (tu0 (: $merge $af (tupa0 $p_0 $p^)) $p^)
    "又在这个关系中. 对于第二个关系, 考虑一对进程"
    (tu0 (: $merge $af (tupa0 $p $q)) (: $merge $af (tupa0 $q $p)))
    ", 并假设我们有一个转换步骤"
    (MB (: (&step (: $merge $af (tupa0 $p $q)) $a $r) ","))
    "其中" $r "是" $P "中的某个进程. (另一种情况, 即考虑" (: $merge $af (tupa0 $q $p))
    "的第一步的情况, 以完全相同的方式证明.) 由上面的两条规则可以得出, "
    "以下两种情形之一成立: 要么存在一个转换" (&step $p $a $p^) "并且"
    (&= $r (: $merge $af (tupa0 $p^ $q))) ", 要么存在一个转换" (&step $q $a $q^) "并且"
    (&= $r (: $merge $af (tupa0 $p $q^))) ". 让我们考虑第一种情形, 第二种情形是类似的. 如果"
    (&step $p $a $p^) ", 那么再次由上面的规则可以得出, 也存在一个转换"
    (MB (: (&step (: $merge $af (tupa0 $q $p)) $a (: $merge $af (tupa0 $q $p^))) "."))
    "但这样一来, 我们就用" (: $merge $af (tupa0 $q $p)) "的一个转换步骤模仿了"
    (: $merge $af (tupa0 $p $q)) "的转换步骤, 而且所得到的进程又在这个关系中:"
    (MB (tu0 (: $merge $af (tupa0 $p^ $q)) (: $merge $af (tupa0 $q $p^))))
    "又是关系2中的一个序对. 这表明关系2也是一个双模拟. "
    "对于3, 可以给出同样类型的论证.")
   (P "双模拟的概念最初是在并发的语义中引入的 [50, 53]. "
      "Aczel在他关于非良基集合理论的工作中把它用作终余代数的证明原理 [1]. "
      "后来在 [2] 中给出了双模拟的范畴论定义, 借助它, "
      "双模拟可以被看作代数上的" (Em "同余") "概念的余代数对偶, 见下一章. "
      "上面的双模拟定义 (在无穷序列" $A^NN "和有限分支的进程" $P
      "上) 是这一范畴论定义的特例, 下面复述这一定义.")
   ((Definition #:id "bisimulation-def")
    "令" $T "为一个函子, " (func $c $U (T_ $U)) "为一个" $T "余代数. " $U
    "上的一个" (Em "双模拟") "是" $U "上的一个关系" $R ", 使得存在一个" $T "余代数结构"
    (func $gamma $R (T_ $R)) ", 让两个投影函数" (func $pi_1 $R $U) "和"
    (func $pi_2 $R $U) "都是" $T "余代数的同态:"
    (Diagram (list (list $U $R $U)
                   (list (T_ $U) (T_ $R) (T_ $U)))
             (:arr '(1 0) '(0 0) #:a $pi_1)
             (:arr '(1 0) '(2 0) #:a $pi_2)
             (:arr '(0 0) '(0 1) #:a $c)
             (:arr '(1 0) '(1 1) #:b $gamma)
             (:arr '(2 0) '(2 1) #:b $c)
             (:arr '(1 1) '(0 1) #:b (T_ $pi_1))
             (:arr '(1 1) '(2 1) #:b (T_ $pi_2))))
   (P "于是余归纳证明原理的一般表述如下.")
   ((Theorem #:id "cpp")
    "令" (&: $c (: $Z (^^ $rarr-s $cong) (T_ $Z))) "为终" $T "余代数. 对于" $Z
    "中的所有" $z "和" $z^ "{译注: 原文此处写作" (Q "in " $P) ", 应为笔误.},"
    (MBL "(cpp)" (Txt "若对于" $Z "上的某个双模拟" $R "有" (appl $R $z $z^)
                      ", 则" (&= $z $z^) ".")))
   (P "同上面的例子中一样, 这一原理的证明可以由终性直接得出. "
      "关于余归纳定义和余归纳证明的更多例子, 读者可以参考 [65]. "
      "双模拟概念还存在其他的形式化. 在 [28, 29] 中, "
      "双模拟被描述为关系范畴中关于一个适当提升的函子 (与原来的函子" $T
      "相关联) 的余代数. 而在 [39] 中, 双模拟以适当的跨 (span) 的形式出现. "
      "但在集合论的背景中, 上面的定义似乎是最方便的.")
   (H2. "代数与余代数上的谓词和关系" #:id "predicates")
   (P "到目前为止, 我们所使用的逻辑论证涉及:"
      (Ul (Li "代数上的" (Q "归纳") "谓词, 用于归纳论证. 我们所说的" (Q "归纳")
              "是指这些谓词满足底层代数的归纳假设. 例如, 自然数上的一个归纳谓词"
              (&sube $P $NN) " (见" (Ref "nat-initial") ") 满足归纳论证的假设"
              (app $P $0) "以及" (&=> (app $P $x) (app $P (app $S $x)))
              ". 这样的归纳谓词在代数的构造子下是适当封闭的. "
              "也可以这样说: 这些谓词, 作为子集, 是子代数.")
          (Li "余代数上的双模拟关系. 它们是在余代数的解构子 (或转换) 下封闭的二元谓词. "
              "或者也可以说, 作为子集, 它们带有一个余代数结构, 如"
              (Ref "bisimulation-def") "中所指出的. 这样的关系用于如下类型的余归纳论证, 见"
              (Ref "cpp") ":"
              (Box "终余代数上的每个双模拟都包含于相等关系之中."))))
   (P "看到代数上的一元谓词和余代数上的二元谓词的这种用法, "
      "人们不禁要问, 代数上的二元谓词和余代数上的一元谓词是否也有用武之地. "
      "最后这一章的目的就是指出情况确实如此.")
   (P "代数上的一个" (Em "同余") "关系" $R "通常被定义为这样一个关系, 它既是 (1) "
      "一个等价关系, 又 (2) 在代数的构造子下封闭. 第二个条件等价于: " $R
      ", 作为子集, 带有一个使得两个投影函数都是代数同态的代数结构 (对偶于"
      (Ref "bisimulation-def") ", 亦见 [64, 65]). 在这里我们将把" (Q "同余")
      "用于满足要求 (2), 但不一定满足 (1) 的关系. 于是我们可以把"
      (Em "二元归纳原理") "表述为:"
      (Box "初始代数上的每个同余关系都包含相等关系.")
      "注意它与上面所表述的余归纳原理之间完美的对偶性. 我们注意到, 一个关系" $R
      "包含相等关系当且仅当" $R "是自反的, 即当且仅当对于所有" $x "有"
      (appl $R $x $x) "成立.")
   (P "例如, 自然数上的二元归纳原理说的是, 对于一个关系" (&sube $R (&c* $NN $NN))
      ", 如果" (appl $R $0 $0) "以及"
      (&=> (appl $R $x $y) (appl $R (app $S $x) (app $S $y)))
      "都成立 (对于所有" (∈ $x $y $NN) "), 那么" (appl $R $x $x)
      "成立. 很容易看出, 这一二元归纳原理等价于(自然数上的)通常的归纳原理. "
      "这最早在 [64] 中被注意到, 随后在 [29] 中在一个抽象的范畴论背景下, "
      "对更一般的数据类型给出了证明.")
   (P "余代数上的一元谓词的情况尚未完全确定. 有意义的是在余代数的解构子 (或转换) "
      "下封闭的谓词. 等价地说, 是 (作为子集) 带有一个子余代数结构的谓词. "
      "它们最初在 [32] 中被称为" (Q "mongruence") " (类比于同余){译注: mongruence是仿照congruence (同余) 造的词.}, 但"
      (Q "不变量") " [38] 似乎是一个更好的名字, 因为如果这样一个谓词对于一个状态"
      $x "成立, 那么它对于" $x "的所有后继也成立. 这样的谓词在 [65] 中被描述为"
      (Q "子系统") ".")
   (P "最大不变量似乎是有意义的: 如果" $P "是余代数上的一个合适的性质, 那么最大不变量"
      (&sube (app (Mi "inv") $P) $P) "是" $P "在其中成立的终子余代数. "
      "这给予我们某种证明原理: 如果" (&sube $Q $P) "并且" $Q "是一个不变量, 那么"
      (&sube $Q (app (Mi "inv") $P)) ". 这一原理的应用可以在 [32] 中找到, "
      "在那里满足某些约束" $C "的终余代数被刻画为" (app (Mi "inv") $C)
      " (其中" $C "在运算的终余代数中解释), 也可以在 [38] 中找到, "
      "在那里它被用于证明余代数规约之间的精化的正确性 (在面向对象的背景下).")
   (P "下表总结了代数和余代数上有意义的谓词."
      (CTable #:attr* '((border "1"))
              (Tr (Td "") (Td "代数") (Td "余代数"))
              (Tr (Td "一元") (Td "归纳谓词" (Br) "(子代数)") (Td "不变量" (Br) "(子余代数)"))
              (Tr (Td "二元") (Td "同余") (Td "双模拟"))))
   (P (B "致谢. ") "我们感谢Ulrich Hensel, Marieke Huisman和Horst Reichel"
      "对一个较早版本的评论.")
   (H2 "参考文献")
   (Ul
    (Li "[1] P. Aczel. Non-well-founded sets. CSLI Lecture Notes 14, Stanford, 1988.")
    (Li "[2] P. Aczel and N. Mendler. A final coalgebra theorem. In D.H. Pitt, A. Poigné, and D.E. Rydeheard, editors, Category Theory and Computer Science, number 389 in Lect. Notes Comp. Sci., pages 357&ndash;365. Springer, Berlin, 1989.")
    (Li "[3] P. America and J. Rutten. Solving reflexive domain equations in a category of complete metric spaces. Journ. Comp. Syst. Sci, 39(3):343&ndash;375, 1989.")
    (Li "[4] M.A. Arbib and E.G. Manes. Arrows, Structures and Functors. The Categorical Imperative. Academic Press, New York, 1975.")
    (Li "[5] M.A. Arbib and E.G. Manes. Parametrized data types do not need highly constrained parameters. Inf. &amp; Contr., 52:139&ndash;158, 1982.")
    (Li "[6] J.W. de Bakker and E. Vink. Control Flow Semantics. The MIT Press, Cambridge, MA, 1996.")
    (Li "[7] H.P. Barendregt. The Lambda Calculus. Its Syntax and Semantics. North-Holland, Amsterdam, 2nd rev. edition, 1984.")
    (Li "[8] M. Barr. Terminal coalgebras in well-founded set theory. Theor. Comp. Sci., 114(2):299&ndash;315, 1993. Corrigendum in Theor. Comp. Sci. 124:189&ndash;192, 1994.")
    (Li "[9] M. Barr and Ch. Wells. Category Theory for Computing Science. Prentice Hall, 1990.")
    (Li "[10] J. Barwise and L.S. Moss. Vicious Circles: On the Mathematics of Non-wellfounded Phenomena. CSLI Lecture Notes, Stanford, 1996.")
    (Li "[11] M.-P. Béal and D. Perrin. Symbolic dynamics and finite automata. Report IGM 96-18, Univ. de Marne-la-Vallée, 1996.")
    (Li "[12] R. Bird and O. de Moor. Algebra of Programming. Prentice Hall Int. Series in Comput. Sci., 1996.")
    (Li "[13] F. Borceux. Handbook of Categorical Algebra, volume 50, 51 and 52 of Encyclopedia of Mathematics. Cambridge Univ. Press, 1994.")
    (Li "[14] R. Burstall and R. Diaconescu. Hiding and behaviour: an institutional approach. In A.W. Roscoe, editor, A Classical Mind. Essays in honour of C.A.R. Hoare, pages 75&ndash;92. Prentice Hall, 1994.")
    (Li "[15] J.R.B. Cockett and D. Spencer. Strong categorical datatypes I. In R.A.G. Seely, editor, Category Theory 1991, number 13 in CMS Conference Proceedings, pages 141&ndash;169, 1992.")
    (Li "[16] J.R.B. Cockett and D. Spencer. Strong categorical datatypes II: A term logic for categorical programming. Theor. Comp. Sci., 139:69&ndash;113, 1995.")
    (Li "[17] P.M. Cohn. Universal Algebra, volume 6 of Mathematics and its Applications. D. Reidel Publ. Comp., 1981.")
    (Li "[18] R.L. Crole. Categories for Types. Cambridge Mathematical Textbooks. Cambridge Univ. Press, 1993.")
    (Li "[19] H. Ehrig and B. Mahr. Fundamentals of Algebraic Specification I: Equations and Initial Semantics. Number 6 in EATCS Monographs. Springer, Berlin, 1985.")
    (Li "[20] M.P. Fiore. A coinduction principle for recursive data types based on bisimulation. Inf. &amp; Comp., 127(2):186&ndash;198, 1996.")
    (Li "[21] V. Giarratana, F. Gimona, and U. Montanari. Observability concepts in abstract data specifications. In A. Mazurkiewicz, editor, Mathematical Foundations of Computer Science, number 45 in Lect. Notes Comp. Sci., pages 576&ndash;587. Springer, Berlin, 1976.")
    (Li "[22] J.A. Goguen and R. Diaconescu. Towards an algebraic semantics for the object paradigm. In H. Ehrig and F. Orejas, editors, Recent Trends in Data Type Specification, number 785 in Lect. Notes Comp. Sci., pages 1&ndash;29. Springer, Berlin, 1994.")
    (Li "[23] J.A. Goguen and G. Malcolm. Proof of correctness of object representations. In A.W. Roscoe, editor, A Classical Mind. Essays in honour of C.A.R. Hoare, pages 119&ndash;142. Prentice Hall, 1994.")
    (Li "[24] J.A. Goguen and G. Malcolm. An extended abstract of a hidden agenda. In J. Meystel, A. Meystel, and R. Quintero, editors, Proceedings of the Conference on Intelligent Systems: A Semiotic Perspective, pages 159&ndash;167. Nat. Inst. Stand. &amp; Techn., 1996.")
    (Li "[25] J.A Goguen and J. Meseguer. Universal realization, persistent interconnection and implementation of abstract modules. In M. Nielsen and E.M. Schmidt, editors, Automata, Languages and Programming (ICALP’82), number 140 in Lect. Notes Comp. Sci., pages 263&ndash;281. Springer, Berlin, 1982.")
    (Li "[26] J.A. Goguen, J. Thatcher, and E. Wagner. An initial algebra approach to the specification, correctness and implementation of abstract data types. In R. Yeh, editor, Current Trends in Programming Methodology, pages 80&ndash;149. Prentice Hall, 1978.")
    (Li "[27] M.J.C. Gordon and T.F. Melham. Introduction to HOL: A theorem proving environment for higher order logic. Cambridge Univ. Press, 1993.")
    (Li "[28] C. Hermida and B. Jacobs. An algebraic view of structural induction. In L. Pacholski and J. Tiuryn, editors, Computer Science Logic 1994, number 933 in Lect. Notes Comp. Sci., pages 412&ndash;426. Springer, Berlin, 1995.")
    (Li "[29] C. Hermida and B. Jacobs. Structural induction and coinduction in a fibrational setting. Full version of [28], 1996.")
    (Li "[30] M. Hofmann and B.C. Pierce. A unifying type-theoretic framework for objects. Journ. Funct. Progr., 5(4):593&ndash;635, 1995.")
    (Li "[31] F. Honsell and M. Lenisa. Final semantics for untyped λ-calculus. In M. Dezani-Ciancaglini and G. Plotkin, editors, Typed Lambda Calculi and Applications, number 902 in Lect. Notes Comp. Sci., pages 249&ndash;265. Springer, Berlin, 1995.")
    (Li "[32] B. Jacobs. Mongruences and cofree coalgebras. In V.S. Alagar and M. Nivat, editors, Algebraic Methods and Software Technology, number 936 in Lect. Notes Comp. Sci., pages 245&ndash;260. Springer, Berlin, 1995.")
    (Li "[33] B. Jacobs. Parameters and parametrization in specification using distributive categories. Fund. Informaticae, 24(3):209&ndash;250, 1995.")
    (Li "[34] B. Jacobs. Coalgebraic specifications and models of deterministic hybrid systems. In M. Wirsing and M. Nivat, editors, Algebraic Methods and Software Technology, number 1101 in Lect. Notes Comp. Sci., pages 520&ndash;535. Springer, Berlin, 1996.")
    (Li "[35] B. Jacobs. Inheritance and cofree constructions. In P. Cointe, editor, European Conference on Object-Oriented Programming, number 1098 in Lect. Notes Comp. Sci., pages 210&ndash;231. Springer, Berlin, 1996.")
    (Li "[36] B. Jacobs. Object-oriented hybrid systems of coalgebras plus monoid actions. Full version of [34]. Techn. Rep. CSI-R9614, Comput. Sci. Inst., Univ. of Nijmegen, 1996.")
    (Li "[37] B. Jacobs. Objects and classes, co-algebraically. In B. Freitag, C.B. Jones, C. Lengauer, and H.-J. Schek, editors, Object-Orientation with Parallelism and Persistence, pages 83&ndash;103. Kluwer Acad. Publ., 1996.")
    (Li "[38] B. Jacobs. Invariants, bisimulations and the correctness of coalgebraic refinements. Techn. Rep. CSI-R9704, Comput. Sci. Inst., Univ. of Nijmegen, 1997.")
    (Li "[39] A. Joyal, M. Nielsen, and G. Winskel. Bisimulation from open maps. Inf. &amp; Comp., 127(2):164&ndash;185, 1996.")
    (Li "[40] S. Kamin. Final data types and their specification. ACM Trans. on Progr. Lang. and Systems, 5(1):97&ndash;123, 1983.")
    (Li "[41] J. Lambek and P.J. Scott. Introduction to higher order Categorical Logic. Number 7 in Studies in Adv. Math. Cambridge Univ. Press, 1986.")
    (Li "[42] S. Mac Lane. Categories for the Working Mathematician. Springer, Berlin, 1971.")
    (Li "[43] D.J. Lehmann and M.B. Smyth. Algebraic specification of data types: A synthetic approach. Math. Systems Theory, 14:97&ndash;139, 1981.")
    (Li "[44] G. Malcolm. Behavioural equivalence, bisimulation and minimal realisation. In M. Haveraaen, O. Owe, and O.J. Dahl, editors, Recent Trends in Data Type Specification, number 1130 in Lect. Notes Comp. Sci., pages 359&ndash;378. Springer, Berlin, 1996.")
    (Li "[45] E.G. Manes. Algebraic Theories. Springer, Berlin, 1974.")
    (Li "[46] E.G. Manes and M.A. Arbib. Algebraic Approaches to Program Semantics. Texts and Monogr. in Comp. Sci. Springer, Berlin, 1986.")
    (Li "[47] E. Meijer, M. Fokkinga, and R. Paterson. Functional programming with bananas, lenses, envelopes and barbed wire. In J. Hughes, editor, Functional Programming Languages and Computer Architecture, number 523 in Lect. Notes Comp. Sci., pages 215&ndash;240. Springer, Berlin, 1991.")
    (Li "[48] K. Meinke and J.V. Tucker. Universal algebra. In S. Abramsky, Dov M. Gabbai, and T.S.E. Maibaum, editors, Handbook of Logic in Computer Science, volume 1, pages 189&ndash;411. Oxford Univ. Press, 1992.")
    (Li "[49] T.F. Melham. Automating recursive type definitions in higher order logic. In G. Birtwistle and P.A. Subrahmanyam, editors, Current Trends in Hardware Verification and Automated Theorem Proving, pages 341&ndash;386. Springer, 1989.")
    (Li "[50] R. Milner. A Calculus of Communicating Systems. Lect. Notes Comp. Sci. Springer, Berlin, 1989.")
    (Li "[51] R. Milner and M. Tofte. Co-induction in relational semantics. Theor. Comp. Sci., 87:209&ndash;220, 1991.")
    (Li "[52] S. Owre, S. Rajan, J.M. Rushby, N. Shankar, and M. Srivas. PVS: Combining specification, proof checking, and model checking. In R. Alur and T.A. Henzinger, editors, Computer Aided Verification, number 1102 in Lect. Notes Comp. Sci., pages 411&ndash;414. Springer, Berlin, 1996.")
    (Li "[53] D.M.R. Park. Concurrency and automata on infinite sequences. In P. Deussen, editor, Proceedings 5th GI Conference on Theoretical Computer Science, number 104 in Lect. Notes Comp. Sci., pages 15&ndash;32. Springer, Berlin, 1981.")
    (Li "[54] Ch. Paulin-Mohring. Inductive definitions in the system Coq. Rules and properties. In M. Bezem and J.F. Groote, editors, Typed Lambda Calculi and Applications, number 664 in Lect. Notes Comp. Sci., pages 328&ndash;345. Springer, Berlin, 1993.")
    (Li "[55] L.C. Paulson. Isabelle: The next 700 theorem provers. In P. Odifreddi, editor, Logic and computer science, pages 361&ndash;386. Academic Press, London, 1990. The APIC SERIES, vol. 31.")
    (Li "[56] L.C. Paulson. Mechanizing coinduction and corecursion in higher-order logic. Journ. of Logic and Computation, 1997, to appear.")
    (Li "[57] B.C. Pierce. Basic Category Theory for Computer Scientists. The MIT Press, Cambridge, MA, 1991.")
    (Li "[58] A.M. Pitts. A co-induction principle for recursively defined domains. Theor. Comp. Sci., 124(2):195&ndash;219, 1994.")
    (Li "[59] A.M. Pitts. Relational properties of domains. Inf. &amp; Comp., 127(2):66&ndash;90, 1996.")
    (Li "[60] G.D. Plotkin. A structural approach to operational semantics. Report DAIMI FN-19, Aarhus Univ., 1981.")
    (Li "[61] H. Reichel. An approach to object semantics based on terminal co-algebras. Math. Struct. Comp. Sci., 5:129&ndash;152, 1995.")
    (Li "[62] W.C. Rounds. Feature logics. In J. van Benthem and A. ter Meulen, editors, Handbook of Logic and Language. Elsevier, 1996.")
    (Li "[63] J. Rutten and D. Turi. On the foundations of final semantics: non-standard sets, metric spaces and partial orders. In J.W. de Bakker, W.P. de Roever, and G. Rozenberg, editors, Semantics: Foundations and Applications, number 666 in Lect. Notes Comp. Sci., pages 477&ndash;530. Springer, Berlin, 1993.")
    (Li "[64] J. Rutten and D. Turi. Initial algebra and final coalgebra semantics for concurrency. In J.W. de Bakker, W.P. de Roever, and G. Rozenberg, editors, A Decade of Concurrency, number 803 in Lect. Notes Comp. Sci., pages 530&ndash;582. Springer, Berlin, 1994.")
    (Li "[65] J.J.M.M. Rutten. Universal coalgebra: a theory of systems. CWI Report CS-R9652, 1996.")
    (Li "[66] M.B. Smyth and G.D. Plotkin. The category theoretic solution of recursive domain equations. SIAM Journ. Comput., 11:761&ndash;783, 1982.")
    (Li "[67] D. Turi. Functorial operational semantics and its denotational dual. PhD thesis, Free Univ. Amsterdam, 1996.")
    (Li "[68] R.F.C. Walters. Categories and Computer Science. Carslaw Publications, Sydney, 1991. Also available as: Cambridge Computer Science Text 28, 1992.")
    (Li "[69] M. Wand. Final algebra semantics and data type extension. Journ. Comp. Syst. Sci, 19:27&ndash;44, 1979.")
    (Li "[70] W. Wechler. Universal Algebra for Computer Scientists. Number 25 in EATCS Monographs. Springer, Berlin, 1992.")
    (Li "[71] M. Wirsing. Algebraic specification. In J. van Leeuwen, editor, Handbook of Theoretical Computer Science, volume B, pages 673&ndash;788. Elsevier/MIT Press, 1990."))
   ))
