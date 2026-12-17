#lang racket
(provide abstract.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Ind k . x*)
  (apply : (Mspace #:attr* `((width ,(format "~aem" k)))) x*))
(define (Prog . row*)
  (apply Tab "left" (map list row*)))
(define (Hyps . row*)
  (keyword-apply
   Tab '(#:attr*) '(((columnspacing "1.5em")))
   "left"
   (map (lambda (row) (cons (Mtext (car row)) (cdr row))) row*)))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Side . x*) (: $quad (apply Txt x*)))
(define sp (&split 1))
;names
(define-syntax-rule (define-mi* (id s) ...)
  (begin
    (define id (Mi s))
    ...))
(define-mi*
  ($Nodes "Nodes")
  ($Arcs "Arcs")
  ($Entries "Entries")
  ($Assignments "Assignments")
  ($Tests "Tests")
  ($Junctions "Junctions")
  ($Exits "Exits")
  ($Ident "Ident")
  ($Expr "Expr")
  ($Bexpr "Bexpr")
  ($Values "Values")
  ($Bool "Bool")
  ($Env "Env")
  ($States "States")
  ($I-states "I-states")
  ($Contexts "Contexts")
  ($Context-Vectors "Context-Vectors")
  ($A-Cont "A-Cont")
  ($C-Cont "C-Cont")
  ($Pred "Pred")
  ($B-vect "B-vect")
  ($W-arcs "W-arcs")
  ($n-succ "n-succ")
  ($n-pred "n-pred")
  ($expr "expr")
  ($id "id")
  ($n-succ-t "n-succ-t")
  ($n-succ-f "n-succ-f")
  ($test "test")
  ($origin "origin")
  ($end "end")
  ($a-succ "a-succ")
  ($a-pred "a-pred")
  ($a-succ-t "a-succ-t")
  ($a-succ-f "a-succ-f")
  ($val "val")
  ($cs "cs")
  ($env "env")
  ($cond "cond")
  ($n-state "n-state")
  ($n-context "n-context")
  ($env-on "env-on")
  ($F-cont "F-cont")
  ($Int "Int")
  ($avail "avail")
  ($generated "generated")
  ($transparent "transparent")
  ($Kir "Kir")
  ($Prob "Prob")
  ($A-int "A-int")
  ($D-int "D-int")
  ($SS "SS")
  ($DS "DS")
  ($CS "CS")
  ($CP "CP")
  ($RS "RS")
  ($lfp "&ell;fp")
  ($gfp "gfp")
  ($fp "fp"))
(define $ell (Mi "&ell;"))
;keywords
(define (Kw s) (Mo s #:attr* '((mathvariant "bold"))))
(define-syntax-rule (define-kw* (id s) ...)
  (begin
    (define id (Kw s))
    ...))
(define-kw*
  ($Let "let")
  ($Be "be")
  ($Within "within")
  ($Case "case")
  ($In "in")
  ($Esac "esac")
  ($If "if")
  ($Then "then")
  ($Else "else")
  ($Elsif "elsif")
  ($Fi "fi")
  ($And "and")
  ($Or "or")
  ($Not "not")
  ($Until "until")
  ($Do "do")
  ($Repeat "repeat")
  ($Begin "begin")
  ($End "end")
  ($While "while")
  ($Go "go")
  ($To "to"))
(define (Ap f . x*) (apply sp f x*))
(define (Not x) (: $Not (@ x)))
;accents: tilde for vectors, bar for abstract interpretations
(define $wtilde (Mo "&#x2DC;" #:attr* '((stretchy "true"))))
(define (Wt x) (Mover #:attr* '((accent "true")) x $wtilde))
(define $stilde (Mo "&#x2DC;" #:attr* '((stretchy "false"))))
(define (Tl x) (Mover #:attr* '((accent "true")) x $stilde))
(define (Bar x) (OverBar x))
(define (Vec x) (UnderBar x))
(define $Cv (Vec (Mi "Cv")))
(define $Bv (Vec (Mi "Bv")))
(define $Pv (Vec (Mi "Pv")))
(define $Ub (Vec (Mi "Ub")))
(define (Cv_ i) (Vec (_ (Mi "Cv") i)))
(define $Cv^ (Vec (&prime (Mi "Cv"))))
(define $Cv^^ (Vec (&Prime (Mi "Cv"))))
(define $Cv- (Bar $Cv))
(define $Cv-_ (Bar (Vec (Mi "Cv"))))
(define $Int~ (Wt $Int))
(define $Int- (Bar $Int))
(define $A-Cont~ (Wt $A-Cont))
(define $A-Cont- (Bar $A-Cont))
(define $A-Cont-~ (Wt (Bar $A-Cont)))
(define $C-Cont~ (Wt $C-Cont))
(define $A-int~ (Wt $A-int))
(define $D-int~ (Wt $D-int))
(define $avail~ (Wt $avail))
(define $Kir~ (Wt $Kir))
(define $Pred~ (Wt $Pred))
(define $max~ (Wt $max))
(define $top~ (Tl $top))
(define $bot~ (Tl $bottom))
(define $top- (Bar $top))
(define $bot- (Bar $bottom))
(define $alpha~ (Tl $alpha))
(define $gamma~ (Tl $gamma))
(define $I- (Bar $I))
(define $I^^ (&Prime $I))
(define $x^^ (&Prime $x))
(define $L- (Bar $L))
(define $F- (Bar $F))
(define $g- (Bar $g))
(define $ell- (Bar $ell))
(define $x- (Bar $x))
(define $o (Mo "&compfn;"))
(define $o~ (Tl $o))
(define $o- (Bar $o))
(define $le~ (Tl $<=))
(define $ge~ (Tl $>=))
(define $lt~ (Tl $<))
(define $gt~ (Tl $>))
(define $le- (Bar $<=))
(define $ge- (Bar $>=))
(define $cup~ (Tl $cup))
(define $cup- (Bar $cup))
(define $sube~ (Tl $sube))
(define $==>~ (Tl $==>))
(define $widen (Mo "&nabla;"))
(define $narrow (Mo "&Delta;"))
(define-infix*
  (&o $o)
  (&o~ $o~)
  (&o- $o-)
  (&le~ $le~)
  (&ge~ $ge~)
  (&lt~ $lt~)
  (&gt~ $gt~)
  (&le- $le-)
  (&ge- $ge-)
  (&cup~ $cup~)
  (&cup- $cup-)
  (&sube~ $sube~)
  (&widen $widen)
  (&narrow $narrow)
  (&ne $!=)
  (&And $And)
  (&Or $Or))
(define (∀ x) (: $forall x))
(define (∃ x) (: $exists x))
(define (Lam x . b) (: $lambda x $. (apply : b)))
(define (Tup . x*) (apply tupa0 x*))
(define (Pow X) (^ $2 X))
(define (S0 X) (^ X $0))
(define (Sem x) (&db0 x))
(define (Card x) (&abs x))
(define (Restr f X) (: f $\| X))
(define (Subst e v x) (: e (bra0 (&/ v x))))
(define $bot_Env (_ $bottom $Env))
(define $bot_Values (_ $bottom $Values))
(define $i_s (_ $i $s))
(define (I_ s) (_ $I s))
(define $I_SS (I_ $SS))
(define $I_DS (I_ $DS))
(define $top_I (_ $top $I:script))
(define (Le I a g J) (: I $<= (tu0 a g) J))
(define (Nn x)
  (if (< x 0)
      (: (Mo "&minus;") (Mn (number->string (- x))))
      (Mn (number->string x))))
(define (Iv a b) (li0 a b))
(define (Iv-open a b) (: $lb0 (&cm a b) $lb0))
(define $Iv0 (bra0 (Mo ",")))
(define $+inf (: (Mo "+") $inf))
(define $-inf (: (Mo "&minus;") $inf))
(define (C_ i) (_ $C (Nn i)))
(define $+:id (Mi "+"))
(define $-:id (Mi "&minus;"))
(define $+-:id (Mi "&plusmn;"))
(define (BigKw op sub body) (: (Munder op sub) body))
(define $star (Mi "&#x22C6;"))
(define (Trace . row*)
  (keyword-apply Tab '(#:attr*) '(((columnspacing "0.5em"))) "left" row*))
(define (Proof . row*)
  (keyword-apply Tab '(#:attr*) '(((columnspacing "2em"))) "left" row*))
(define (Equations zero?)
  (apply Tab "left"
         (append
          (if zero? (list (list (Mtext "(0)") (&= (C_ 0) $Iv0))) '())
          (list (list (Mtext "(1)") (&= (C_ 1) (Iv $1 $1)))
                (list (Mtext "(2)") (&= (C_ 2) (&cup (C_ 1) (C_ 4))))
                (list (Mtext "(3)") (&= (C_ 3) (&cap (C_ 2) (Iv $-inf (Nn 100)))))
                (list (Mtext "(4)") (&= (C_ 4) (&+ (C_ 3) (Iv $1 $1))))
                (list (Mtext "(5)") (&= (C_ 5) (&cap (C_ 2) (Iv (Nn 101) $+inf))))))))
;svg helpers
(define (num->str x) (if (number? x) (n2s x) x))
(define (A* . kv)
  (let loop ((kv kv))
    (cond ((null? kv) '())
          ((not (cadr kv)) (loop (cddr kv)))
          (else (cons (list (car kv) (num->str (cadr kv)))
                      (loop (cddr kv)))))))
(define (figure name w h . svg*)
  `(svg ,(A* 'viewBox (format "0 0 ~a ~a" w h) 'width w
             'font-family "serif" 'font-size 16
             'style "display: block; margin: 1em auto; max-width: 100%; height: auto;")
        (defs ()
              (marker ,(A* 'id (string-append name "-arrow") 'viewBox "0 0 10 10"
                           'refX 10 'refY 5 'markerWidth 9 'markerHeight 9
                           'markerUnits "userSpaceOnUse" 'orient "auto")
                      (path ((d "M 0 1 L 10 5 L 0 9 z") (fill "black")))))
        . ,svg*))
(define (:path name d #:arrow [arrow? #f] #:dash [dash #f] #:fill [fill "none"])
  `(path ,(A* 'd d 'fill fill 'stroke "black" 'stroke-width 1 'stroke-dasharray dash
              'marker-end (and arrow? (format "url(#~a-arrow)" name)))))
(define (:seg name x1 y1 x2 y2 #:arrow [arrow? #f] #:dash [dash #f])
  (:path name (format "M ~a ~a L ~a ~a" x1 y1 x2 y2) #:arrow arrow? #:dash dash))
(define (:rect x y w h #:rx [rx #f])
  `(rect ,(A* 'x x 'y y 'width w 'height h 'rx rx 'fill "white" 'stroke "black")))
(define (:circle cx cy r #:fill [fill "none"])
  `(circle ,(A* 'cx cx 'cy cy 'r r 'fill fill 'stroke "black")))
(define (:dot x y) (:circle x y 2.5 #:fill "black"))
(define (:math x y #:anchor [anchor "middle"] #:w [w 160] #:h [h 30]
               #:transform [transform #f] . x*)
  (define x0 (case anchor (("start") x) (("end") (- x w)) (else (- x (/ w 2)))))
  (define justify (case anchor (("start") "flex-start") (("end") "flex-end") (else "center")))
  `(foreignObject ,(A* 'x x0 'y (- y (/ h 2)) 'width w 'height h 'transform transform)
                  (div ((style ,(string-append
                                 "display: flex; align-items: center; height: 100%; "
                                 "white-space: nowrap; justify-content: "
                                 justify)))
                       . ,x*)))
;figures
(define (flowchart name labels?)
  (define (lab x y anchor . m) (if labels? (list (apply :math x y #:anchor anchor #:w 40 m)) '()))
  `(g ()
      ,(:path name "M 110 10 L 150 10 L 130 40 Z")
      ,(:seg name 130 40 130 60 #:arrow #t)
      ,@(lab 138 48 "start" (C_ 0))
      ,(:rect 95 60 70 28)
      ,(:math 130 74 #:w 70 (&:= $x $1))
      ,(:seg name 130 88 130 112 #:arrow #t)
      ,@(lab 138 100 "start" (C_ 1))
      ,(:circle 130 125 13)
      ,(:seg name 130 138 130 165 #:arrow #t)
      ,@(lab 138 152 "start" (C_ 2))
      ,(:rect 85 165 90 26 #:rx 13)
      ,(:math 130 178 #:w 90 (&<= $x (Nn 100)))
      ,(:seg name 175 178 222 178 #:arrow #t)
      ,(:path name "M 222 163 L 222 193 L 250 178 Z")
      ,(:math 198 (if labels? 192 165) #:w 50 (Mi "false"))
      ,@(lab 198 165 "middle" (C_ 5))
      ,(:seg name 130 191 130 225 #:arrow #t)
      ,(:math 108 208 #:w 50 (Mi "true"))
      ,@(lab 138 208 "start" (C_ 3))
      ,(:rect 88 225 84 28)
      ,(:math 130 239 #:w 84 (&:= $x (&+ $x $1)))
      ,(:path name "M 88 239 L 40 239 L 40 125 L 117 125" #:arrow #t)
      ,@(lab 32 182 "end" (C_ 4))))
(define flowchart.svg
  (figure "fc" 260 265 (flowchart "fc" #f)))
(define flowchart-C.svg
  (figure "fcc" 260 265 (flowchart "fcc" #t)))
(define cube.svg
  (let ()
    (define (V a b c) (tu0 a b c))
    (define A '(110 100)) (define B '(310 100)) (define C '(110 200)) (define D '(310 200))
    (define A^ '(200 30)) (define B^ '(400 30)) (define C^ '(200 130)) (define D^ '(400 130))
    (define (E p q) (:seg "cube" (car p) (cadr p) (car q) (cadr q)))
    (figure
     "cube" 510 225
     (E A B) (E C D) (E A C) (E B D)
     (E A^ B^) (E C^ D^) (E A^ C^) (E B^ D^)
     (E A A^) (E B B^) (E C C^) (E D D^)
     (:math 104 100 #:anchor "end" #:w 90 (V $cup $-> $uarr))
     (:math 104 200 #:anchor "end" #:w 90 (V $cup $<- $uarr))
     (:math 316 112 #:anchor "start" #:w 90 (V $cap $-> $uarr))
     (:math 316 212 #:anchor "start" #:w 90 (V $cap $<- $uarr))
     (:math 200 16 #:w 90 (V $cup $-> $darr))
     (:math 400 16 #:w 90 (V $cap $-> $darr))
     (:math 206 118 #:anchor "start" #:w 90 (V $cup $<- $darr))
     (:math 406 130 #:anchor "start" #:w 90 (V $cap $<- $darr)))))
(define simulation.svg
  (let ()
    (define CI~ (_ (Tl $C) $I))
    (define CI-~ (_ (Bar (Tl $C)) $I))
    (figure
     "sim" 330 215
     (:dot 80 50) (:dot 240 50) (:dot 80 170) (:dot 240 170) (:dot 240 120)
     (:seg "sim" 80 50 238 50 #:arrow #t)
     (:seg "sim" 80 170 238 170 #:arrow #t)
     (:seg "sim" 80 170 80 52 #:arrow #t #:dash "4 3")
     (:seg "sim" 240 50 240 118 #:arrow #t #:dash "4 3")
     (:math 160 30 #:w 140 (appl $Int- $a CI-~))
     (:math 160 192 #:w 140 (appl $Int $a CI~))
     (:math 70 45 #:anchor "end" #:w 40 CI-~)
     (:math 70 175 #:anchor "end" #:w 40 CI~)
     (:math 72 110 #:anchor "end" #:w 30 $alpha~)
     (:math 250 45 #:anchor "start" #:w 40 (Bar (C_ 0)))
     (:math 250 85 #:anchor "start" #:w 30 $gamma)
     (:math 250 120 #:anchor "start" #:w 40 (_^ $C $0 $prime))
     (:math 240 145 #:w 20 #:h 20 #:transform "rotate(90 240 145)" $>=)
     (:math 250 175 #:anchor "start" #:w 40 (C_ 0)))))
(define lattice-II.svg
  (let ()
    (define (X i j) (+ 230 (* 45 (+ i j))))
    (define (Y i j) (- 250 (* 45 (- j i))))
    (define (ok? i j) (and (<= -2 i) (<= i j) (<= j 2)))
    (define nodes (for*/list ((i (in-range -2 3)) (j (in-range i 3))) (list i j)))
    (figure
     "ii" 480 340
     (:math 40 70 #:w 60 (: (I_ $I) $=))
     `(g ()
         ,@(for*/list ((n nodes)
                       (m (list (list (car n) (+ (cadr n) 1))
                                (list (- (car n) 1) (cadr n))))
                       #:when (apply ok? m))
             (:seg "ii" (apply X n) (apply Y n) (apply X m) (apply Y m)))
         ,@(for/list ((j (in-range -2 3)))
             (:seg "ii" (X -2 j) (Y -2 j) (- (X -2 j) 25) (- (Y -2 j) 25) #:dash "3 3"))
         ,@(for/list ((i (in-range -2 3)))
             (:seg "ii" (X i 2) (Y i 2) (+ (X i 2) 25) (- (Y i 2) 25) #:dash "3 3"))
         ,@(for/list ((i (in-range -2 3)))
             (:seg "ii" 230 320 (X i i) (Y i i)))
         ,(:seg "ii" 230 320 80 285 #:dash "3 3")
         ,(:seg "ii" 230 320 380 285 #:dash "3 3")
         ,@(for/list ((n nodes)) (:dot (apply X n) (apply Y n)))
         ,@(for/list ((n nodes))
             (:math (+ (apply X n) 6) (apply Y n) #:anchor "start" #:w 60
                    (Iv (Nn (car n)) (Nn (cadr n))))))
     (:dot 230 320)
     (:math 230 332 #:w 20 $bottom))))
(define lattice-ICS.svg
  (let ()
    (define ks (range -4 5))
    (define (X k) (+ 250 (* 40 k)))
    (figure
     "ics" 500 270
     (:math 50 170 #:w 70 (: (I_ $CS) $=))
     (:math 250 22 #:w 20 $+-:id)
     (:math 170 85 #:w 20 $-:id)
     (:math 330 85 #:w 20 $+:id)
     (:seg "ics" 245 32 175 75) (:seg "ics" 255 32 325 75)
     `(g ()
         ,@(for/list ((k ks) #:when (<= k 0)) (:seg "ics" 170 95 (X k) 160))
         ,@(for/list ((k ks) #:when (>= k 0)) (:seg "ics" 330 95 (X k) 160))
         ,@(for/list ((k ks)) (:seg "ics" 250 240 (X k) 182))
         ,@(for/list ((k ks)) (:math (X k) 171 #:w 34 (Nn k))))
     (:seg "ics" 170 95 (X -5) 160 #:dash "3 3")
     (:seg "ics" 330 95 (X 5) 160 #:dash "3 3")
     (:seg "ics" 250 240 (X -5) 182 #:dash "3 3")
     (:seg "ics" 250 240 (X 5) 182 #:dash "3 3")
     (:math (X -5) 171 #:w 30 $..h)
     (:math (X 5) 171 #:w 30 $..h)
     (:math 250 252 #:w 20 $bottom))))
(define lattice-ICP-IRS.svg
  (let ()
    (define ks (range -3 4))
    (define (X k) (+ 220 (* 40 k)))
    (figure
     "icp" 600 230
     (:math 40 115 #:w 70 (: (I_ $CP) $=))
     (:math 220 22 #:w 20 $top)
     `(g ()
         ,@(for/list ((k ks)) (:seg "icp" 220 32 (X k) 104))
         ,@(for/list ((k ks)) (:seg "icp" 220 200 (X k) 126))
         ,@(for/list ((k ks)) (:math (X k) 115 #:w 34 (Nn k))))
     (:seg "icp" 220 32 (X -4) 104 #:dash "3 3")
     (:seg "icp" 220 32 (X 4) 104 #:dash "3 3")
     (:seg "icp" 220 200 (X -4) 126 #:dash "3 3")
     (:seg "icp" 220 200 (X 4) 126 #:dash "3 3")
     (:math (X -4) 115 #:w 30 $..h)
     (:math (X 4) 115 #:w 30 $..h)
     (:math 220 210 #:w 20 $bottom)
     (:math 440 90 #:anchor "end" #:w 70 (: (I_ $RS) $=))
     (:math 520 35 #:w 20 $+-:id)
     (:math 475 90 #:w 20 $-:id)
     (:math 565 90 #:w 20 $+:id)
     (:math 520 140 #:w 20 $0)
     (:math 520 200 #:w 20 $bottom)
     (:seg "icp" 515 45 482 80) (:seg "icp" 525 45 558 80)
     (:seg "icp" 482 100 515 130) (:seg "icp" 558 100 525 130)
     (:seg "icp" 520 150 520 190))))
(define lattice-IR.svg
  (figure
   "ir" 160 120
   (:math 70 60 #:anchor "end" #:w 60 (: (I_ $R) $=))
   (:math 100 15 #:w 20 $top)
   (:seg "ir" 100 25 100 95)
   (:math 100 105 #:w 20 $bottom)))
(define sublattice.svg
  (figure
   "sub" 470 140
   (:math 30 70 #:w 40 $top_I)
   (:seg "sub" 50 70 90 70)
   (:math 110 70 #:w 40 (I_ $R))
   (:seg "sub" 125 62 165 32) (:seg "sub" 125 78 165 108)
   (:math 185 25 #:w 40 (I_ $CP))
   (:math 185 115 #:w 40 (I_ $RS))
   (:seg "sub" 205 32 245 62) (:seg "sub" 205 108 245 78)
   (:math 265 70 #:w 40 (I_ $CS))
   (:seg "sub" 285 70 320 70)
   (:math 340 70 #:w 40 (I_ $I))
   (:seg "sub" 360 70 395 70)
   (:math 420 70 #:w 40 $I_SS)))
(define (venn name #:outer? [outer? #f] . svg*)
  (apply figure name 500 (if outer? 400 380)
         (append
          (if outer? (list (:circle 250 200 180)) '())
          (list (:circle 190 (if outer? 200 190) 120)
                (:circle 310 (if outer? 200 190) 120))
          svg*)))
(define (endpoints name y)
  (list (:dot 70 y) (:dot 430 y)
        (:math 58 y #:anchor "end" #:w 30 $bot~)
        (:math 442 y #:anchor "start" #:w 30 $top~)))
(define venn1.svg
  (apply
   venn "v1" #:outer? #t
   (:math 250 55 #:w 200 $X "与" (app $Int~ $X) "不可比较")
   (:math 185 105 #:w 120 (&lt~ $X (app $Int~ $X)))
   (:math 315 105 #:w 120 (&gt~ $X (app $Int~ $X)))
   (:math 250 150 #:w 120 (&= $X (app $Int~ $X)))
   (:dot 190 200) (:dot 310 200)
   (:math 196 200 #:anchor "start" #:w 40 $lfp)
   (:math 304 200 #:anchor "end" #:w 40 $gfp)
   (:seg "v1" 70 200 160 200 #:arrow #t)
   (:seg "v1" 160 200 188 200 #:dash "4 3")
   (:seg "v1" 430 200 340 200 #:arrow #t)
   (:seg "v1" 340 200 312 200 #:dash "4 3")
   (:math 120 218 #:w 50 (Mi "AKS"))
   (:math 380 218 #:w 50 (Mi "DKS"))
   (endpoints "v1" 200)))
(define venn2.svg
  (apply
   venn "v2"
   (:dot 190 190) (:dot 310 190) (:dot 395 95) (:dot 300 275)
   (:math 182 175 #:anchor "end" #:w 40 $lfp)
   (:math 316 190 #:anchor "start" #:w 40 $gfp)
   (:math 400 78 #:w 120 (&gt~ $S_m (app $Int~ $S_m)))
   (:math 312 290 #:w 30 $fp)
   (:path "v2" "M 70 190 C 110 30, 320 -10, 393 92" #:arrow #t)
   (:path "v2" "M 70 190 C 120 290, 240 280, 297 275" #:arrow #t)
   (:seg "v2" 70 190 150 190 #:arrow #t)
   (:seg "v2" 150 190 188 190 #:dash "4 3")
   (:seg "v2" 395 95 192 188 #:arrow #t #:dash "4 3")
   (:seg "v2" 300 275 192 192 #:arrow #t #:dash "4 3")
   (:seg "v2" 310 190 302 272 #:arrow #t #:dash "4 3")
   (:math 145 95 #:w 50 (Mi "AAS"))
   (:math 110 178 #:w 50 (Mi "AKS"))
   (:math 170 262 #:w 50 (Mi "AAS"))
   (endpoints "v2" 190)))
(define venn3.svg
  (apply
   venn "v3"
   (:dot 190 190) (:dot 310 190) (:dot 395 95) (:dot 255 160) (:dot 330 170)
   (:math 182 175 #:anchor "end" #:w 40 $lfp)
   (:math 316 205 #:anchor "start" #:w 40 $gfp)
   (:math 405 100 #:anchor "start" #:w 40 $S_m)
   (:math 250 145 #:anchor "end" #:w 40 (_^ $f $p $prime))
   (:math 328 156 #:anchor "end" #:w 40 (_^ $S $p $prime))
   (:path "v3" "M 70 190 C 110 30, 320 -10, 393 92" #:arrow #t)
   (:seg "v3" 395 95 257 159 #:arrow #t)
   (:path "v3" "M 395 95 C 390 140, 360 165, 332 170" #:arrow #t)
   (:seg "v3" 430 190 312 190 #:arrow #t)
   (:seg "v3" 255 160 192 188 #:arrow #t #:dash "4 3")
   (:seg "v3" 330 170 192 190 #:arrow #t #:dash "4 3")
   (:seg "v3" 310 190 257 162 #:arrow #t #:dash "2 3")
   (:math 145 95 #:w 50 (Mi "AAS"))
   (:math 335 105 #:w 50 (Mi "TDS"))
   (:math 382 165 #:anchor "start" #:w 50 (Mi "TDS"))
   (:math 380 205 #:w 50 (Mi "TDS"))
   (endpoints "v3" 190)))
(define venn4.svg
  (apply
   venn "v4"
   (:dot 190 190) (:dot 310 190) (:dot 330 150) (:dot 260 245)
   (:math 182 175 #:anchor "end" #:w 40 $lfp)
   (:math 316 175 #:anchor "start" #:w 40 $gfp)
   (:path "v4" "M 70 190 C 110 30, 330 -20, 370 70" #:arrow #t)
   (:path "v4" "M 370 70 C 380 110, 350 140, 332 149" #:arrow #t)
   (:seg "v4" 330 150 192 188 #:arrow #t #:dash "4 3")
   (:seg "v4" 70 190 150 190 #:arrow #t)
   (:seg "v4" 150 190 188 190 #:dash "4 3")
   (:seg "v4" 430 190 350 190 #:arrow #t)
   (:seg "v4" 350 190 312 190 #:dash "4 3")
   (:path "v4" "M 430 190 C 410 330, 220 360, 175 300" #:arrow #t)
   (:path "v4" "M 175 300 C 190 270, 230 250, 258 246" #:arrow #t)
   (:seg "v4" 260 245 308 192 #:arrow #t #:dash "4 3")
   (:math 205 75 #:w 50 (Mi "AAS"))
   (:math 380 100 #:w 50 (Mi "TDS"))
   (:math 115 205 #:w 50 (Mi "TAS"))
   (:math 385 205 #:w 50 (Mi "TDS"))
   (:math 215 285 #:w 50 (Mi "TAS"))
   (:math 360 300 #:w 50 (Mi "DAS"))
   (endpoints "v4" 190)))
(define abstract.html
  (TnTmPrelude
   #:title "抽象解释: 通过构造或近似不动点进行程序静态分析的统一格模型"
   #:css "styles.css"
   (H1. "抽象解释: 通过构造或近似不动点进行程序静态分析的统一格模型")
   (P "Patrick Cousot {原注: Attach&eacute; de Recherche au C.N.R.S., Laboratoire Associ&eacute; n&deg; 7.} "
      "和Radhia Cousot {原注: 本工作得到IRIA-SESORI的资助, 资助编号为75-035和76-160.} "
      "(Laboratoire d'Informatique, U.S.M.G., BP. 53, 38041 Grenoble cedex, France). "
      "原文标题为" (Q "Abstract Interpretation: A Unified Lattice Model for Static Analysis "
                    "of Programs by Construction or Approximation of Fixpoints")
      ", 发表于Conference Record of the Fourth ACM Symposium on Principles of "
      "Programming Languages (POPL 1977), 第238&ndash;252页.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("abstract interpretation" "抽象解释")
     ("static analysis" "静态分析")
     ("fixpoint (least / greatest / extreme)" "不动点 (最小 / 最大 / 极端)")
     ("complete (semi-)lattice" "完备(半)格")
     ("join / meet" "并 / 交")
     ("supremum / infimum" "上确界 / 下确界")
     ("order-preserving / isotone / monotone" "保序的 / 同序的 / 单调的")
     ("quasi-ordering / partial ordering" "拟序 / 偏序")
     ("flowchart" "流程图")
     ("entry / assignment / test / junction / exit node" "入口 / 赋值 / 测试 / 汇合 / 出口结点")
     ("arc / program point" "弧 / 程序点")
     ("context / context vector" "上下文 / 上下文向量")
     ("concrete / abstract" "具体的 / 抽象的")
     ("abstraction / concretization" "抽象化 / 具体化")
     ("refinement" "精化")
     ("consistent / consistency" "一致的 / 一致性")
     ("rule of signs" "符号规则")
     ("forward / backward (equations)" "前向 / 后向 (方程)")
     ("available expressions / very busy expressions" "可用表达式 / 非常忙表达式")
     ("live variables / back-dominators" "活跃变量 / 后必经结点")
     ("constant propagation" "常量传播")
     ("strongest postcondition" "最强后条件")
     ("deductive semantics" "演绎语义")
     ("complete morphism" "完全态射")
     ("ascending / descending chain condition" "升链 / 降链条件")
     ("Kleene's sequence" "Kleene序列")
     ("approximation sequence" "近似序列")
     ("truncated decreasing sequence" "截断递减序列")
     ("widening / narrowing" "加宽 / 变窄")
     ("interval header / reducible (graph)" "区间头 / 可归约的(图)")
     ("directed (subset) / continuous" "有向的(子集) / 连续的")
     ("separate steps / bound steps (methods)" "分离步骤 / 捆绑步骤 (方法)"))
    'align "center")
   (H2. "引言")
   (P "一个程序指称某个对象宇宙中的计算. 程序的抽象解释在于用这个指称来描述"
      "另一个由抽象对象构成的宇宙中的计算, 使得抽象执行的结果能够给出关于实际计算的一些信息. "
      "一个直觉性的例子 (我们借自Sintzoff [72]) 是符号规则. 文本"
      (&* (&- 1515) 17) "可以理解为指称抽象宇宙"
      (setE (@ $+:id) (@ $-:id) (@ $+-:id))
      "上的计算, 其中算术运算符的语义由符号规则定义. 抽象执行"
      (&==> (&* (&- 1515) 17)
            (&* (&- (@ $+:id)) (@ $+:id))
            (&* (@ $-:id) (@ $+:id))
            (@ $-:id))
      "证明了" (&* (&- 1515) 17) "是一个负数. "
      "抽象解释关心的是通常的计算宇宙的某个特定的底层结构 (在我们的例子中是符号). "
      "它给出了程序实际执行的某些侧面的一个总结. "
      "一般而言, 这个总结容易获得但并不精确 (例如"
      (&==> (&+ (&- 1515) 17)
            (&+ (&- (@ $+:id)) (@ $+:id))
            (&+ (@ $-:id) (@ $+:id))
            (@ $+-:id))
      "). 尽管其结果从根本上说是不完全的, 抽象解释仍然使得程序员或者编译器能够回答这样一些问题: "
      "它们不需要完全了解程序的执行, 或者能够容忍不精确的回答 "
      "(例如忽略终止问题的程序部分正确性证明, 类型检查, "
      "在不能确定其可行性时就不实施的程序优化, ...).")
   (H2. "概要")
   (P "第3章描述一个简单的流程图语言的句法和数学语义, Scott和Strachey [71]. "
      "第4章用这个数学语义构建一个更为抽象的程序语义模型, 抽象之处在于它忽略了控制流的先后顺序. "
      "这个模型被视为程序的各种抽象解释之中最为具体的一个. "
      "第5章给出程序的抽象解释的形式定义. "
      "抽象的程序性质由一个完备半格建模, Birkhoff [61]. "
      "基本的程序构造由保序函数局部地解释, 这些函数用来把一个递归方程组与程序联系起来. "
      "程序的全局性质于是被定义为该方程组的某个极端不动点, Tarski [55]. "
      "抽象化过程在第6章中定义. 我们证明, 由一个程序的抽象解释所得到的程序性质"
      "与由该程序的一个更精细的解释所得到的性质是一致的. "
      "特别地, 可以证明一个抽象解释与语言的形式语义一致. "
      "抽象的层次通过证明一致的抽象解释构成一个格 (第7章) 而得到形式化. "
      "第8章基于不动点的构造性定义, 给出程序抽象性质的一个构造性定义. "
      "它表明各种经典算法, 例如Kildall [73], Wegbreit [75], "
      "都是把程序性质作为有限的Kleene [52] 序列的极限来计算的. "
      "第9章介绍有限的不动点近似方法, 用于Kleene序列为无限的情形, Cousot [76]. "
      "我们证明这些方法与抽象化过程一致. 实际的例子说明了各章的内容. "
      "结论指出, 程序的抽象解释是对看上去互不相关的各种程序分析技术的一个统一的处理方法.")
   (H2. "程序的句法与语义")
   (P "我们将使用有限流程图作为一种与语言无关的程序表示.")
   (H3. "程序的句法")
   (P "一个程序由一个集合" $Nodes "构建而成. 每个结点都有后继结点和前驱结点:"
      (MB (: (&: (&cm $n-succ $n-pred) (&-> $Nodes (Pow $Nodes)))
             $quad $\| $quad
             (&<==> (@ (&in $m (app $n-succ $n)))
                    (@ (&in $n (app $n-pred $m)))))))
   (P "此后, 我们用" (Card $S) "记集合" $S "的基数. 当" (&= (Card $S) $1)
      "从而" (&= $S (setE $x)) "时, 我们有时用" $S "来表示" $x ".")
   (P "结点子集" $Entries ", " $Assignments ", " $Tests ", " $Junctions "和" $Exits
      "构成集合" $Nodes "的一个划分."
      (Ul (Li "入口结点 " (@ (&in $n $Entries)) " 没有前驱, 只有一个后继, "
              (@ (&And (@ (&= (app $n-pred $n) $empty))
                       (@ (&= (Card (app $n-succ $n)) $1)))) ".")
          (Li "赋值结点 " (@ (&in $n $Assignments)) " 有一个前驱和一个后继 "
              (@ (&And (@ (&= (Card (app $n-pred $n)) $1))
                       (@ (&= (Card (app $n-succ $n)) $1))))
              ". 令" $Ident "和" $Expr "分别为标识符和表达式这两个不同的句法范畴. "
              "赋值结点" $n "把右侧表达式" (app $expr $n) "的值赋给左侧标识符" (app $id $n) ":"
              (MB (Tab "left"
                       (list $expr (&: $ (&-> $Assignments $Expr)))
                       (list $id (&: $ (&-> $Assignments $Ident))))))
          (Li "测试结点 " (@ (&in $n $Tests)) " 有一个前驱和两个后继, "
              (@ (&And (@ (&= (Card (app $n-pred $n)) $1))
                       (@ (&= (Card (app $n-succ $n)) $2))))
              ". 真后继结点和假后继结点分别记为" (app $n-succ-t $n) "和" (app $n-succ-f $n) ":"
              (MB (: (&: (&cm $n-succ-t $n-succ-f) (&-> $Tests $Nodes))
                     $quad $\| $quad
                     (@ (&cm (∀ (&in $n $Tests))
                             (&= (app $n-succ $n)
                                 (setE (app $n-succ-t $n) (app $n-succ-f $n))))))
                  ".")
              "令" $Bexpr "为布尔表达式的句法范畴, 每个测试结点" $n "都包含一个布尔表达式"
              (app $test $n) ":"
              (MB (&: $test (&-> $Tests $Bexpr)))
              "{译注: 原文此处写作" (&= $test (&-> $Tests $Bexpr)) ", 应为笔误.}")
          (Li "汇合结点 " (@ (&in $n $Junctions)) " 有一个后继和多于一个前驱, "
              (@ (&And (@ (&= (Card (app $n-succ $n)) $1))
                       (@ (&> (Card (app $n-pred $n)) $1))))
              ". 汇合结点的直接前驱结点不是汇合结点, "
              (@ (&cm (∀ (&in $n $Junctions)) (∀ (&in $m (app $n-pred $n)))
                      (Not (&in $m $Junctions)))) ".")
          (Li "出口结点" $n "有一个前驱, 没有后继, "
              (@ (&And (@ (&= (Card (app $n-pred $n)) $1))
                       (@ (&= (app $n-succ $n) $empty)))) ".")))
   (P "程序的边构成的集合" $Arcs "是" (&c* $Nodes $Nodes) "的一个子集, 定义为:"
      (MB (&= $Arcs (setI (Tup $n $m) (&And (@ (&in $n $Nodes))
                                           (@ (&in $m (app $n-succ $n)))))))
      "它也可以等价地定义为:"
      (MB (&= $Arcs (setI (Tup $n $m) (&And (@ (&in $m $Nodes))
                                           (@ (&in $n (app $n-pred $m))))))
          "."))
   (P "我们将假设有向图" (Tup $Nodes $Arcs) "是连通的.")
   (P "我们将使用以下函数:"
      (MB (Tab "left"
               (list (: (&: (&cm $origin $end) (&-> $Arcs $Nodes)) $quad $\| $quad
                        (@ (&cm (∀ (&in $a $Arcs))
                                (&= $a (Tup (app $origin $a) (app $end $a)))))))
               (list (: (&: $a-succ (&-> $Nodes (Pow $Arcs))) $quad $\| $quad
                        (&= (app $a-succ $n) (setI (Tup $n $m) (&in $m (app $n-succ $n))))))
               (list (: (&: $a-pred (&-> $Nodes (Pow $Arcs))) $quad $\| $quad
                        (&= (app $a-pred $n) (setI (Tup $m $n) (&in $m (app $n-pred $n))))))
               (list (: (&: $a-succ-t (&-> $Tests $Arcs)) $quad $\| $quad
                        (&= (app $a-succ-t $n) (Tup $n (app $n-succ-t $n)))))
               (list (: (&: $a-succ-f (&-> $Tests $Arcs)) $quad $\| $quad
                        (&= (app $a-succ-f $n) (Tup $n (app $n-succ-f $n))))))))
   (P (Em "例子:") flowchart.svg)
   (H3. "程序的语义")
   (P "本节以Scott和Strachey [71] 的风格给出程序的一个简单的" (Q "数学语义") "."
      (Ul (Li "若" $S "是一个集合, 我们用" (S0 $S) "记这样得到的完备格: 向" $S "添加"
              (setE (_ $bottom $S) (_ $top $S)) ", 并规定对所有" (&in $x $S) "有"
              (&<= (_ $bottom $S) $x (_ $top $S)) ".")
          (Li "语义域" $Values "是一个完备格, 它是格" (&= $Bool (S0 (setE $true $false)))
              "与其他一些原始域的和.")
          (Li "环境用来保存标识符到其值的绑定:"
              (MB (&= $Env (&-> (S0 $Ident) $Values))))
          (Li "我们假设表达式" (&in $expr $Expr) "在环境" (&in $e $Env) "中的意义由"
              (ap (Ap $val (Sem $expr)) (@ $e)) "给出, 从而:"
              (MB (&: $val (&-> $Expr (bra0 (&-> $Env $Values)))) ".")
              "特别地, 函数" $val "在域" $Bexpr "上的投影" (Restr $val $Bexpr) "具有如下的函数类型:"
              (MB (&: (Restr $val $Bexpr) (&-> $Bexpr (bra0 (&-> $Env $Bool)))) "."))
          (Li "状态集合" $States "由计算过程中可能出现的所有信息格局构成:"
              (MB (&= $States (&c* (S0 $Arcs) $Env)) ".")
              "一个状态 " (@ (&in $s $States)) " 由一个控制状态 " (@ (app $cs $s))
              " 和一个环境 " (@ (app $env $s)) " 构成, 使得:"
              (MB (&cm (∀ (&in $s $States)) (&= $s (Tup (app $cs $s) (app $env $s)))) "."))
          (Li "我们使用一个连续的条件函数" (appl $cond $b $e_1 $e_2) ", 当" $b "的值分别为"
              $bottom ", " $true ", " $false "或" $top "时, 它分别等于" $bottom ", " $e_1 ", "
              $e_2 "或" $top ". 我们也用" (sp $If $b $Then $e_1 $Else $e_2 $Fi)
              "来表示" (appl $cond $b $e_1 $e_2) ".")
          (Li "若" (&cm (&in $e $Env) (&in $v $Values) (&in $x $Ident)) ", 则"
              (MB (&= (Subst $e $v $x) (Lam $y (appl $cond (&= $y $x) $v (app $e $y)))) "."))
          (Li "状态转移函数为每个状态定义下一个状态 (我们考虑确定性的程序):"
              (MB (&: $n-state (&-> $States $States)))
              (MB (Prog (&= (app $n-state $s) $)
                        (Ind 1 (sp $Let $n $Be (app $end (app $cs $s)) (Mo ",")
                                   $e $Be (app $env $s) $Within))
                        (Ind 2 (sp $Case $n $In))
                        (Ind 3 (sp $Assignments $==>))
                        (Ind 4 (Tup (app $a-succ $n)
                                    (Subst $e (ap (Ap $val (Sem (app $expr $n))) (@ $e))
                                           (app $id $n))))
                        (Ind 3 (sp $Tests $==>))
                        (Ind 4 (: (app $cond
                                       (&cm (Restr (ap (Ap $val (Sem (app $test $n))) (@ $e)) $Bexpr)
                                            (Tup (app $a-succ-t $n) $e)
                                            (Tup (app $a-succ-f $n) $e)))))
                        (Ind 3 (sp $Junctions $==> (Tup (app $a-succ $n) $e)))
                        (Ind 3 (sp $Exits $==> $s))
                        (Ind 2 $Esac)))
              "(集合" $S "上的每个偏函数" $f "都按如下方式扩展为对应的域" (S0 $S)
              "上的一个连续的全函数: " (&= (app $f $bottom) $bottom) ", "
              (&= (app $f $top) $top) ", 并且当该偏函数在" $x "处无定义时"
              (&= (app $f $x) $bottom) ".)")
          (Li "令" $bot_Env "为" $Env "上的底函数, 使得"
              (MB (@ (&cm (∀ (&in $x (S0 $Ident))) (&= (app $bot_Env $x) $bot_Values))) ".")
              "令" $I-states "为初始状态构成的子集:"
              (MB (&= $I-states (setI (Tup (app $a-succ $m) $bot_Env) (&in $m $Entries)))))
          (Li "初始状态为" (&in $i_s $I-states) "的" (Q "计算序列") "是序列:"
              (MB (: (&= $s_n (app (^ $n-state $n) $i_s))
                     (Side "对于&nbsp;" (&= $n (&cm $0 $1 $..h)))))
              "其中" (^ $f $0) "是恒等函数, 并且" (&= (^ $f (&+ $n $1)) (&compose $f (^ $f $n))) ".")
          (Li "从初始状态到最终状态的转移函数"
              (MB (&: (^ $n-state $inf) (&-> $States $States)))
              "是泛函" (Lam $F (@ (&compose $n-state $F))) "的最小不动点. 因此"
              (MB (&= (^ $n-state $inf)
                      (app (_ $Y (&-> $States $States)) (Lam $F (@ (&compose $n-state $F))))))
              "其中" (app (_ $Y $D) $f) "表示" (&: $f (&-> $D $D)) "的最小不动点, Tarski [55].")))
   (H2. "程序的静态语义")
   (P "第3章中定义的程序的构造性语义 (或者说操作语义) 考虑的是执行过程中状态出现的"
      (Em "序列") ". Floyd [67] 的基本见解在于, 为了证明程序的静态性质, "
      "通常只需考虑与每个程序点相关联的状态的" (Em "集合") ".")
   (P "因此, 我们把程序" $P "在某个程序点" (&in $q $Arcs) "处的上下文" (_ $C $q)
      "定义为在" $P "的所有可能的计算序列中可能与" $q "相关联的所有环境的集合:"
      (MB (Tab "left"
               (list (&in (_ $C $q) (&= $Contexts (Pow $Env))))
               (list (&= (_ $C $q)
                         (setI $e (@ (&cm (∃ (&>= $n $0)) (∃ (&in $i_s $I-states))
                                          (: $\| (&= (Tup $q $e) (app (^ $n-state $n) $i_s)))))))))))
   (P "上下文向量" $Cv "把一个上下文关联到程序的每个程序点上:"
      (MB (Tab "left"
               (list (&in $Cv (&= $Context-Vectors (&-> (S0 $Arcs) $Contexts))))
               (list (&= $Cv
                         (Lam $q (setI $e (@ (&cm (∃ (&>= $n $0)) (∃ (&in $i_s $I-states))
                                                  (: $\| (&= (Tup $q $e) (app (^ $n-state $n) $i_s))))))))))))
   (P "根据程序的语义, 与弧" $r "相关联的上下文" (app $Cv $r) "和与" $r
      "相邻的弧" $q "上的上下文" (app $Cv $q) "有关, "
      (@ (&cm (&= (app $end $q) (app $origin $r))
              (: (Mover (Mo "&rarr;") $q) (Mover (Mo "&rarr;") $r))))
      ". 由状态转移函数的定义, 我们可以证明方程:"
      (MB (&= (app $Cv $r) (appl $n-context $r $Cv)))
      "其中"
      (MB (&: $n-context (&-> (&c* (S0 $Arcs) $Context-Vectors) $Contexts)))
      "定义为:"
      (MB (Prog (&= (appl $n-context $r $Cv) $)
                (Ind 1 (sp $Case (app $origin $r) $In))
                (Ind 2 (sp $Entries $==> (setE $bot_Env)))
                (Ind 2 (sp (&cup $Assignments $Tests $Junctions) $==>))
                (Ind 3 (Cup (&in $q (app $a-pred (app $origin $r)))
                            (Cup (&in $e (app $Cv $q))
                                 (app (app $env-on $r) (app $n-state (Tup $q $e))))))
                (Ind 1 $Esac)))
      "(我们定义" (&: $env-on (&-> (S0 $Arcs) (bra0 (&-> $States (Pow $Env)))))
      "为" (Lam $r (@ (Lam $s (appl $cond (&= $r (app $cs $s)) (setE (app $env $s)) $empty))))
      ".)")
   (P "由于方程" (&= (app $Cv $r) (appl $n-context $r $Cv))
      "必须对每条弧都成立, " $Cv "是" (Q "前向") "方程组"
      (MB (&= $Cv (app $F-cont $Cv)))
      "的一个解, 其中"
      (MB (&: $F-cont (&-> $Context-Vectors $Context-Vectors)))
      "定义为:"
      (MB (&= (app $F-cont $Cv) (Lam $r (appl $n-context $r $Cv))))
      $Context-Vectors "是一个完备格, 其并" $cup~ "满足"
      (&= (&cup~ (Cv_ $1) (Cv_ $2)) (Lam $r (@ (&cup (app (Cv_ $1) $r) (app (Cv_ $2) $r)))))
      ". " $F-cont "对于" $Context-Vectors "上如下定义的序" $sube~ "是保序的:"
      (MB (&<==> (setE (&sube~ (Cv_ $1) (Cv_ $2)))
                 (setE (&cm (∀ (&in $r $Arcs)) (&sube (app (Cv_ $1) $r) (app (Cv_ $2) $r)))))))
   (P "因此, 已知" $F-cont "有不动点, Tarski [55]. 然而, 举出说明这些不动点并不总是唯一的例子是平凡的. "
      "幸运的是, 可以证明" $Cv "包含于方程组" (&= $X (app $F-cont $X)) "的任何解" (Vec $S) "之中, "
      (@ (&sube~ $Cv (Vec $S))) ". Tarski [55] 表明, 这一性质唯一地确定了" $Cv "是"
      $F-cont "的最小不动点. 因此" $Cv "可以等价地定义为:"
      (MB (Tab "left"
               (list (Mtext "D1") (Mo ":")
                     (&= $Cv
                         (Lam $q (setI $e (@ (&cm (∃ (&>= $n $0)) (∃ (&in $i_s $I-states))
                                                  (: $\| (&= (Tup $q $e) (app (^ $n-state $n) $i_s)))))))))
               (list (Mtext "或") $ $)
               (list (Mtext "D2") (Mo ":")
                     (&= $Cv (app (_ $Y $Context-Vectors) $F-cont))))))
   (P "具体的上下文向量" $Cv "满足: 对于程序" $P "的任何程序点" (&in $q $Arcs) ","
      (Ul (Li (@ $alpha) " " (app $Cv $q) (Em "至少") "包含" $P "的任何一次执行中可能与"
              $q "相关联的环境" $e ":"
              (MB (&==> (setE (&cm (∃ (&>= $i $0)) (∃ (&in $i_s $I-states))
                                   (: $\| (&= (Tup $q $e) (app (^ $n-state $i) $i_s)))))
                        (setE (&in $e (app $Cv $q)))))
              "{译注: 原文此处漏掉了" (&= (Tup $q $e) (app (^ $n-state $i) $i_s)) "中的等号.}")
          (Li (@ $beta) " " (app $Cv $q) (Em "只") "包含" $P "的某次执行中可能与"
              $q "相关联的环境" $e ":"
              (MB (&==> (setE (&in $e (app $Cv $q)))
                        (setE (&cm (∃ (&>= $i $0)) (∃ (&in $i_s $I-states))
                                   (: $\| (&= (Tup $q $e) (app (^ $n-state $i) $i_s)))))))))
      $Cv "不过是程序的可能执行的一个静态总结. 然而, 我们对" $Cv "的定义D1或D2不能在编译时使用, "
      "因为计算" $Cv "实际上就在于 (对所有可能的输入数据) 运行程序. "
      "在实践中, 编译器可能会考虑在程序执行中永远不会出现的状态 "
      "(例如, 有些编译器认为任何程序总是可能执行除以零的运算, 尽管对于大多数程序而言并非如此). "
      "因此编译器可以使用满足" (@ $alpha) "但不一定满足" (@ $beta) "的" (Q "抽象")
      "上下文, 从而它们是我们迄今为止所考虑的具体上下文的正确近似.")
   (H2. "程序的抽象解释")
   (H3. "形式定义")
   (P "程序" $P "的一个抽象解释" $I "是一个元组"
      (MB (&= $I (Tup $A-Cont $o $<= $top $bottom $Int)))
      "其中抽象上下文的集合是一个完备的" (: $o "-") "半格, 其序为" $<= ", "
      (@ (&<==> (setE (&<= $x $y)) (setE (&= (&o $x $y) $y))))
      ". 这蕴涵" $A-Cont "有一个上确界" $top ". 我们还假设" $A-Cont "有一个下确界" $bottom
      ". 这蕴涵" $A-Cont "实际上是一个完备格, 但并与交两种运算我们只需要其中之一. "
      "上下文向量的集合定义为" (&= $A-Cont~ (&-> (S0 $Arcs) $A-Cont)) ".")
   (P "对于任意" (&in (tu0 $Cv^ $Cv^^) (^ $A-Cont~ $2)) ", 我们定义:"
      (MB (Tab "left"
               (list (&= (&o~ $Cv^ $Cv^^) (Lam $r (&o (app $Cv^ $r) (app $Cv^^ $r)))))
               (list (&= (&le~ $Cv^ $Cv^^)
                         (setE (&cm (∀ (&in $r (S0 $Arcs))) (&<= (app $Cv^ $r) (app $Cv^^ $r))))))
               (list (: (&= $top~ (Lam $r $top)) $quad $And $quad (&= $bot~ (Lam $r $bottom))))))
      "可以证明" (Tup $A-Cont~ $o~ $le~ $top~ $bot~) "是一个完备格. 函数"
      (MB (&: $Int (&-> (&c* (S0 $Arcs) $A-Cont~) $A-Cont)))
      "定义了基本指令的解释. 若" (setI (app $C $q) (&in $q (app $a-pred $n)))
      "是结点" $n "的输入上下文的集合, 那么" $n "的出口弧" $r " " (@ (&in $r (app $a-succ $n)))
      " 上的输出上下文等于" (appl $Int $r $C) ". 我们假设" $Int "是保序的:"
      (MB (Tab "left"
               (list (&cm (∀ (&in $a $Arcs)) (∀ (&in (tu0 $Cv^ $Cv^^) (^ $A-Cont~ $2))) $))
               (list (Ind 2 (&==> (setE (&le~ $Cv^ $Cv^^))
                                  (setE (&<= (appl $Int $a $Cv^) (appl $Int $a $Cv^^)))))))))
   (P "由" $Int "所定义的基本程序构造的局部解释被用来把一个方程组与程序联系起来. 我们定义"
      (MB (: (&: $Int~ (&-> $A-Cont~ $A-Cont~)) $quad $\| $quad
             (&= (app $Int~ $Cv) (Lam $r (appl $Int $r $Cv)))))
      "容易证明" $Int~ "是保序的. 因此它有不动点, Tarski [55]. "
      "于是, 程序" $P "的抽象解释" $I "所得到的上下文向量 (它定义了" $P "的全局性质) "
      "可以选为方程组" (&= $Cv (app $Int~ $Cv)) "的极端解之一.")
   (H3. "抽象解释的分类")
   (P $A-Cont "必须是完备半格这一限制并不严苛, 因为Mac Neille [37] 证明了"
      "任何偏序集" $S "都可以嵌入一个完备格中, 使得包含关系得以保持, "
      "并且" $S "中存在的所有最大下界和最小上界也都得以保持. "
      "因此在实践中, 抽象上下文的集合会是一个格, 它既可以看作一个并 " (@ $cup)
      " 半格, 也可以看作一个交 " (@ $cap) " 半格, 由此产生两种对偶的抽象解释.")
   (P "在大多数例子中 (见5.3.2) " $cap "或" $cup "运算符表示的是路径汇合的效果, 这纯属巧合. "
      "真正需要这个运算符是为了定义完备性, 它确保" $Int~ "有极端不动点 (见8.4).")
   (P "抽象解释的结果被定义为前向 " (@ $->) " 方程的解: 结点" $n
      "的出口弧上的输出上下文被定义为" $n "的入口弧上的输入上下文的函数. "
      "同样可以考虑后向 " (@ $<-) " 方程组: 一个上下文可以与它的后继相关联. "
      "两种方程组 " (@ (&cm $<- $->)) " 也可以结合起来.")
   (P "最后, 我们通常考虑方程组的一个最大 " (@ $uarr) " 解或最小 " (@ $darr)
      " 解, (按照约定, 最大和最小是相对于由"
      (&<==> (@ (&<= $x $y)) (@ (&= (&cup $x $y) $y)) (@ (&= (&cap $x $y) $x)))
      "定义的序" $<= "而言的). 然而, 已知的例子, 例如Manna和Shamir [75], "
      "表明合适的解可能位于两个极端解之间的某处.")
   (P "这些选择产生了如下几种类型的抽象解释:" cube.svg)
   (P (Em "例子:") " Kildall [73] 使用" (tu0 $cap $-> $uarr) ", Wegbreit [75] 使用"
      (tu0 $cup $-> $darr) ". Tenenbaum [74] 同时使用" (tu0 $cup $-> $darr) "和"
      (tu0 $cap $<- $uarr) ".")
   (H3. "例子")
   (H4. "程序的静态语义")
   (P "我们在第4章中定义的程序的静态语义是一个抽象解释:"
      (MB (&= $I_SS (Tup $Contexts $cup $sube $Env $empty $n-context)))
      "其中" $Contexts ", " $cup ", " $sube ", " $Env ", " $empty ", " $n-context ", "
      $Context-Vectors ", " $cup~ ", " $sube~ ", " $F-cont "分别对应于"
      $A-Cont ", " $o ", " $<= ", " $top ", " $bottom ", " $Int ", "
      $A-Cont~ ", " $o~ ", " $le~ ", " $Int~ ".")
   (H4. "数据流分析")
   (P "数据流分析问题 (见Ullman [75] 中的参考文献) 可以形式化为程序的抽象解释.")
   (P (Q "可用表达式") "给出了一个经典的例子. 一个表达式在弧" $r "上是可用的, 如果每当控制到达"
      $r "时, 该表达式的值都已在此前计算过, 并且自该表达式最近一次计算以来, "
      "该表达式的任何参数的值都没有改变过.")
   (P "令" (_ $Expr $P) "为在程序" $P "中出现的表达式的集合. "
      "抽象上下文将是可用表达式的集合, 用布尔向量表示:"
      (MB (&: $B-vect (&-> (_ $Expr $P) (setE $true $false))))
      $B-vect "显然是一个完备布尔格. 基本结点的解释定义为:"
      (MB (Prog (appl $avail $r $Bv)
                (Ind 1 (sp $Let $n $Be (app $origin $r) $Within))
                (Ind 2 (sp $Case $n $In))
                (Ind 3 (sp $Entries $==> (Lam $e $false)))
                (Ind 3 (sp (&cup $Assignments $Tests $Junctions) $==>))
                (Ind 4 (Lam $e (@ (&Or (ap (app $generated $n) (@ $e))
                                       (@ (&And (@ (BigKw $And (&in $p (app $a-pred $n))
                                                          (ap (app $Bv $p) (@ $e))))
                                                (ap (app $transparent $n) (@ $e))))))))
                (Ind 2 $Esac)))
      "(在入口弧上没有任何东西是可用的. 表达式" $e "在弧" $r " (结点" $n "的出口) 上可用, "
      "如果或者表达式" $e "由" $n "生成, 或者对于" $n "的所有前驱" $p ", "
      $e "都在" $p "上可用并且" $n "不修改" $e "的参数.)")
   (P "可用表达式由方程组"
      (MB (&= $Bv (app $avail~ $Bv)))
      "的最大解 (相对于序" (&le~ (Lam $e $false) (Lam $e $true)) ") 确定.")
   (P "可用表达式, 后必经结点, 区间, ... 的确定需要一个前向方程组. "
      "某些全局流问题, 特别是活跃变量和非常忙表达式, 需要沿着程序图向后传播信息, "
      "它们是后向方程组的例子.")
   (H4. "评注")
   (P "我们的抽象解释的形式定义具有完备性, 因为该模型保证了方程组的某个特定解的存在, "
      "从而至少定义了程序的某个全局性质. 它还必须具有一致性, 也就是说只定义程序的正确性质.")
   (P "我们可以区分程序的句法抽象解释和语义抽象解释. 句法解释通过参照程序的句法来证明其正确性 "
      "(例如, 寻找可用表达式的算法是通过对程序图中的路径进行推理而得到证明的). "
      "相比之下, 语义抽象解释必须被证明与语言的形式语义一致 (例如常量传播).")
   (H2. "一致的抽象解释")
   (P "程序的一个" (Q "抽象") "解释" (&= $I- (Tup $A-Cont- $o- $le- $top- $bot- $Int-))
      "与一个" (Q "具体") "解释" (&= $I (Tup $C-Cont $o $<= $top $bottom $Int))
      "一致, 如果由" $I- "得到的上下文向量" $Cv- "是由更精细的解释" $I
      "得到的上下文向量" $Cv "的一个正确近似. 这可以严格地定义如下: "
      "在具体上下文向量与抽象上下文向量之间建立一个对应 " (@ (&: $alpha~ (Mtext "抽象化")))
      ", 以及反方向的对应 " (@ (&: $gamma~ (Mtext "具体化"))) ", 并要求:"
      (MB (Hyps (list "6.0" (: (setE (&le~ $Cv (app $gamma~ $Cv-))) $quad $And $quad
                               (setE (&le~ (app $alpha~ $Cv) $Cv-)))))))
   (P "换言之, 抽象的上下文向量必须至少包含具体的上下文向量 (但不只包含具体的那个).")
   (P "若" (&: $f (&-> $D $D^)) ", 我们记" (&= (Tl $D) (&-> (S0 $Arcs) $D)) "和"
      (&= (Tl $D^) (&-> (S0 $Arcs) $D^)) ", 以及"
      (&= (&: (Tl $f) (&-> (Tl $D) (Tl $D^))) (Lam $d (@ (Lam $r (app $f (app $d $r)))))) ".")
   (P "我们将假设" $alpha "和" $gamma "满足如下假设:"
      (MB (Hyps (list "6.1" (&cm (&: $alpha (&-> $C-Cont $A-Cont-)) (&: $gamma (&-> $A-Cont- $C-Cont))))
                (list "6.2" (: $alpha (Mtext "&nbsp;和&nbsp;") $gamma (Mtext "&nbsp;是保序的")))
                (list "6.3" (&cm (∀ (&in $x- $A-Cont-)) (&= $x- (app $alpha (app $gamma $x-)))))
                (list "6.4" (&cm (∀ (&in $x $C-Cont)) (&<= $x (app $gamma (app $alpha $x))))))))
   (P "直觉上, 假设6.2是必要的, 因为上下文的包含关系 (也就是性质的比较) "
      "必须在抽象化或具体化的过程中得以保持. 6.3要求具体化不引入信息损失. "
      "它蕴涵" $alpha "是满射而" $gamma "是单射. 6.4引入了近似的思想: "
      "具体上下文" $C "的抽象" (app $alpha $C) "可能会引入某些信息损失, 从而再次具体化"
      (app $gamma (app $alpha $C)) "时, 我们可能得到一个更大的上下文"
      (&>= (app $gamma (app $alpha $C)) $C) ". 注意, 容易证明" $alpha~ "和" $gamma~
      "具有与6.1&ndash;6.4相对应的性质.")
   (P "我们将不使用全局的假设6.0, 而使用如下关于原始语言构造的具体解释和抽象解释的局部假设:"
      (MB (Hyps (list "" (setE (&cm (∀ (&in (tu0 $a $x-) (&c* $Arcs $A-Cont-~)))
                                    (&>= (app $gamma (appl $Int- $a $x-))
                                         (appl $Int $a (app $gamma~ $x-))))))
                (list "6.5" $And)
                (list "" (setE (&cm (∀ (&in (tu0 $a $x) (&c* $Arcs $C-Cont~)))
                                    (&ge- (appl $Int- $a (app $alpha~ $x))
                                          (app $alpha (appl $Int $a $x)))))))))
   (P "这两个假设实际上是等价的 (附录12中的引理L2). 下面的示意图说明了6.5, "
      "即对具体计算进行抽象模拟的思想:" simulation.svg)
   (P "假设我们想要计算由具体的输入上下文" (_ (Tl $C) $I) "得到的 (与弧" $a "相关联的) 具体输出上下文"
      (C_ 0) ": " (&= (C_ 0) (appl $Int $a (_ (Tl $C) $I))) ". 我们同样可以在抽象宇宙中近似这一计算, 得到"
      (&= (_^ $C $0 $prime) (app $gamma (appl $Int- $a (app $alpha~ (_ (Tl $C) $I)))))
      ". 6.5要求" (_^ $C $0 $prime) "至少包含" (C_ 0) ", 即" (&<= (C_ 0) (_^ $C $0 $prime))
      ". 反之, 我们并不要求" (_^ $C $0 $prime) "至多包含" (C_ 0) ", 即"
      (&<= (_^ $C $0 $prime) (C_ 0)) "不是必须的.")
   (P "我们称" $I "是" $I- "的一个精化, 或者" $I- "是" $I "的一个抽象, 记作"
      (Le $I $alpha $gamma $I-) ", 当且仅当存在满足假设6.1到6.5的" $alpha "和" $gamma ".")
   (P "注意, " (Le $I $alpha $gamma $I-) "在原始语言构造的层次上要求解释" $I "与" $I-
      "的局部一致性 (6.5). 附录12中的定理T1和T2于是证明了6.0, 它定义了" $I "与" $I-
      "在程序层次上的全局一致性.")
   (P "特别地, 若我们取"
      (MB (&= $I_SS (Tup $Contexts $cup $sube $Env $empty $n-context)))
      "那么" $P "的任何与" $I_SS "一致 " (@ (Le $I_SS $alpha $gamma $I-)) " 的抽象解释" $I-
      "都与" $P "的语义一致, 这蕴涵:"
      (MB (Tab "left"
               (list (: (∀ (&in $q $Arcs)) (Mtext ", 令&nbsp;") $Cv- (Mtext "&nbsp;为&nbsp;") $I-
                        (Mtext "&nbsp;的结果,")))
               (list (Ind 1 (setE (&cm (∃ (&>= $n $0)) (∃ (&in $i_s $I-states))
                                       (: $\| (&= (Tup $q $e) (app (^ $n-state $n) $i_s)))))))
               (list (Ind 6 (&==> $ (setE (&in $e (app $gamma (app $Cv- $q)))))))))
      "{译注: 原文此处写作" (&in $n $0) ", 应为笔误.}")
   (P "如前所述, 抽象解释一般说来不足以强大到能够确立其逆命题.")
   (H3 "例子: 程序的演绎语义")
   (P "上下文将是诸如" (&in (appl $P $x_1 $..h $x_n) $Pred) "这样的谓词, 它们定义在程序变量"
      (&in (tu0 $x_1 $..h $x_n) (^ $Ident $n)) "之上, 这些变量是谓词中的自由变量. 抽象解释于是为:"
      (MB (&= $I_DS (Tup $Pred $Or $==> $true $false $n-pred)))
      "其中" $n-pred "定义了Floyd [67] 的最强后条件:"
      (MB (Prog (&= (appl $n-pred $r $Pv) $)
                (Ind 1 (sp $Let (@ (sp $n $Be (app $origin $r))) (Mo ",")
                           (@ (sp $p $Be (app $a-pred (app $origin $r)))) $Within))
                (Ind 2 (sp $Case $n $In))
                (Ind 3 (sp $Entries $==> (@ (&cm (∀ (&in $x $Ident)) (&= $x $bot_Values)))))
                (Ind 3 (sp $Junctions $==> (BigKw $Or (&in $q (app $a-pred $n)) (@ (app $Pv $q)))))
                (Ind 3 (sp $Tests $==> $Case $r $In))
                (Ind 5 (sp (setE (app $a-succ-t $n)) $==> (&And (app $Pv $p) (app $test $n))))
                (Ind 5 (sp (setE (app $a-succ-f $n)) $==> (&And (app $Pv $p) (: $Not (app $test $n)))))
                (Ind 4 $Esac)
                (Ind 3 (sp $Assignments $==>))
                (Ind 4 (sp $Let (@ (sp $P $Be (app $Pv $p))) (Mo ",") (@ (sp $x $Be (app $id $n))) (Mo ",")
                           (@ (sp $e $Be (app $expr $n))) $Within))
                (Ind 5 (@ (: (∃ (&in $v $Values)) $\|
                             (&And (Subst $P $v $x) (&= $x (Subst $e $v $x))))))
                (Ind 2 $Esac))))
   (P "程序的" (Q "不变式") "由" (Wt $n-pred) "的最小不动点定义 (相对于序" $le~ " "
      (@ $==>~) " 最小, 从而一个不变式蕴涵任何其他正确的断言).")
   (P "通过证明" (Le $I_SS $alpha $gamma $I_DS) ", 演绎语义很容易得到验证, 其中:"
      (MB (Tab "left"
               (list (&: $alpha (&-> $Contexts $Pred)))
               (list (Ind 1 (&= $ (Lam $C (@ (BigKw $Or (&in $e $C)
                                                    (@ (BigKw $And (&in $x $Ident)
                                                              (@ (&= $x (app $e $x)))))))))))
               (list (&: $gamma (&-> $Pred $Contexts)))
               (list (Ind 1 (&= $ (Lam $P (setI $e (: $P (bra0 (&cm (&/ (app $e $x) $x)
                                                                   (&in $x $Ident))))))))))))
   (P "要点在于通过证明如下命题来为Hoare [67] 的证明规则提供依据:"
      (MB (Tab "left"
               (list (: $lc0 (&cm (∀ (&in $a $Arcs)) (∀ (&in $Pv $Pred~)) $)))
               (list (Ind 2 (: (&==> (app $alpha (appl $n-context $a (app $gamma $Pv)))
                                     (appl $n-pred $a $Pv))
                               $rc0))))))
   (P "见Hoare和Lauer [74], Ligler [75]. 特别是, Ligler [75] 清楚地表明, "
      "只有在考虑可实现的上下文, 以及包含" (Q "干净的") "基本构造 "
      "(例如排除了不终止, 错误, 副作用, 标识符之间的共享等等的构造) 的程序时, 这一证明才能完成.")
   (P "一旦证明了" (Le $I_SS $alpha $gamma $I_DS)
      " {译注: 原文此处写作" (Le $I_SS $alpha $beta $I_DS) ", 应为笔误.} "
      "我们就知道演绎语义给出了一种有效的证明技术, 它永远不会允许推出一个错误的定理:"
      (MB (Tab "left"
               (list (: (∀ (&in $q $Arcs)) (Mtext ", 令&nbsp;") $Pv (Mtext "&nbsp;为&nbsp;") $I_DS
                        (Mtext "&nbsp;的结果,")))
               (list (Ind 1 (setE (&cm (∃ (&>= $n $0)) (∃ (&in $i_s $I-states))
                                       (: $\| (&= (Tup $q $e) (app (^ $n-state $n) $i_s)))))))
               (list (Ind 6 (&==> $ (setE (&==> (app $Pv $q) (app $alpha $e)))))))))
   (H2. "抽象解释的格")
   (P "比较两个解释的抽象层次的关系" $<= "是一个拟序, 因为它是:"
      (MB (Tab "left"
               (list (Mtext "自反的:") (: (@ (Le $I $iota $iota $I)) (Side "其中&nbsp;" (&= $iota (Lam $x $x))
                                                                       "&nbsp;是恒等函数,")))
               (list (Mtext "传递的:") (&And (@ (Le $I $alpha_1 $gamma_1 $I^))
                                             (@ (Le $I^ $alpha_2 $gamma_2 $I^^))))
               (list $ (: (Mtext "蕴涵&nbsp;")
                          (Le $I (&compose $alpha_1 $alpha_2) (&compose $gamma_2 $gamma_1) $I^^)
                          (Mo "."))))))
   (P "由"
      (MB (&<==> (setE (&equiv $I $I^)) (setE (&And (@ (&<= $I $I^)) (@ (&<= $I^ $I))))))
      "定义的抽象解释上的关系" $equiv "是一个等价关系. 我们有:"
      (MB (&<==> (setE (: $I $equiv (@ $beta) $I^))
                 (setE (: $beta (Mtext "&nbsp;是代数&nbsp;") $I (Mtext "&nbsp;与&nbsp;") $I^
                          (Mtext "&nbsp;之间的同构"))))))
   (P "证明给出了对抽象化过程的一些洞察:"
      (Ol (Li (&==> (setE (: $I $equiv (@ $beta) $I^))
                    (setE (&And (@ (Le $I $beta (inv $beta) $I^))
                                (@ (Le $I^ (inv $beta) $beta $I))))))
          (Li "反过来, 若" (Le $I $alpha_1 $gamma_1 $I^) ", 令" (: $equiv (@ $alpha_1))
              "为在" $I "上 (严格地说, 在" $I "的抽象上下文的集合上) 由"
              (MB (&<==> (setE (: $x $equiv (@ $alpha_1) $y))
                         (setE (&= (app $alpha_1 $x) (app $alpha_1 $y)))))
              "定义的等价关系. " (∀ (&in $x^ $I^)) ", 每个等价类"
              (&= (_ $C $x^) (setI (&in $x $I) (&= (app $alpha_1 $x) $x^)))
              "都有一个最小上界, 即" (app $gamma_1 $x^) ". 因此" $alpha_1 "在" (app $gamma_1 $I^)
              "上的投影" (Restr $alpha_1 (app $gamma_1 $I^)) "是一个从" $I
              "上的等价类的代表元的集合" (app $gamma_1 $I^) "出发的双射. "
              "现在我们来证明, 在假设" (Le $I $alpha_1 $gamma_1 $I^) "且"
              (Le $I^ $alpha_2 $gamma_2 $I) "之下, " $alpha_1 "是双射."
              (P (Restr $alpha_1 (app $gamma_1 $I^)) "与" (Restr $alpha_2 (app $gamma_2 $I))
                 "是双射, 因此" (∀ (&in $x^ $I^)) ", " (: (Mo "&exist;!") $x) " (唯一) "
                 (&in $ (app $gamma_1 $I^)) "使得" (&= $x^ (ap (@ (Restr $alpha_1 (app $gamma_1 $I^))) (@ $x)))
                 ". 类似地, "
                 (&==> (&in $x (app $gamma_1 $I^)) (&in $x $I)
                       (: (Mo "&exist;!") (&in $x^^ (app $gamma_2 $I)) $\|
                          (&= $x (ap (@ (Restr $alpha_2 (app $gamma_2 $I))) (@ $x^^)))))
                 ". 因此, " (∀ (&in $x^ $I^)) ", "
                 (: (Mo "&exist;!") (&in $x^^ (app $gamma_2 $I)) $\|
                    (&= $x^ (ap (&compose (@ (Restr $alpha_1 (app $gamma_1 $I^)))
                                          (@ (Restr $alpha_2 (app $gamma_2 $I))))
                                (@ $x^^))))
                 ". 于是" (&compose (@ (Restr $alpha_1 (app $gamma_1 $I^))) (@ (Restr $alpha_2 (app $gamma_2 $I))))
                 "是" (app $gamma_2 $I) "与" $I^ "之间的双射. 由于"
                 (inv (@ (Restr $alpha_2 (app $gamma_2 $I)))) "是" $I "与" (app $gamma_2 $I)
                 "之间的双射, 复合"
                 (MB (&= (&compose (@ (Restr $alpha_1 (app $gamma_1 $I^)))
                                   (@ (Restr $alpha_2 (app $gamma_2 $I)))
                                   (inv (@ (Restr $alpha_2 (app $gamma_2 $I)))))
                         (@ (Restr $alpha_1 (app $gamma_1 $I^)))))
                 "是" $I "与" $I^ "之间的双射, 因此" $alpha_1 "是" $I "与" $I^
                 "之间的双射, 并且它平凡地是一个代数态射. (" $alpha_1 "是同序的, 它的逆"
                 (&= (inv $alpha_1) $gamma_1) "是同序的, 并且"
                 (&= (app $alpha_1 (appl $Int $a $X)) (appl (&prime $Int) $a (app (Tl $alpha_1) $X)))
                 ") Q.E.D."))))
   (P "令" $I:script "为一个程序的抽象解释的集合, 如果把等价的解释视为同一个, 拟序" $<=
      "就成为一个偏序.")
   (P "特别地, 我们可以把" $I:script "限制为抽象" $I_SS "的解释的集合. " $I:script
      "于是是一个格 (其序为" $<= "), 它同构于" $Contexts "上的等价关系的格的一个子集.")
   (P (Em "例子:"))
   (P "令" $P "为一个只有单个整数变量的程序 (推广是显然的). 环境将是整数 (该变量的值). "
      "上下文是整数的集合 (在某个程序点处的值的集合).")
   (P "上下文" $S "可以用一个闭区间" (&= (app $alpha $S) (Iv (app $min $S) (app $max $S)))
      "来抽象. 当" $S "无限时, 边界最终将是" $-inf "或" $+inf ". "
      (&= (app $gamma (Iv $a $b)) (setI $x (&<= $a $x $b))) ". 抽象上下文于是为 (Cousot [76]):"
      lattice-II.svg)
   (P "进一步的抽象可以是:"
      (MB (Tab "left"
               (list (&= (app $alpha (Iv $a $b))
                         (sp $If (&= $a $b) $Then $a $Elsif (&>= $a $0) $Then $+:id)))
               (list (Ind 6 (sp $Elsif (&<= $b $0) $Then $-:id $Else $+-:id $Fi)))
               (list (&cm (&= (app $gamma $n) (Iv $n $n))
                          (&= (app $gamma $+:id) (Iv $0 $+inf))
                          (&= (app $gamma $-:id) (Iv $-inf $0))
                          (&= (app $gamma $+-:id) (Iv $-inf $+inf))))))
      "抽象上下文于是为:" lattice-ICS.svg)
   (P "这个解释可以被两个不可比较的抽象所抽象:" lattice-ICP-IRS.svg)
   (P (I_ $CP) "被Kildall [73] 用于常量传播. " (I_ $RS) "可以用来应用符号规则. "
      "这两个解释都可以被如下解释所抽象:" lattice-IR.svg
      "它可以用来检查程序图中的任何顶点是否都可以从入口结点到达. "
      "最后, 最抽象的解释是" $I:script "的上界:"
      (MB (&= $top_I (Tup (setE $I) (Lam (tu0 $x $y) $I) $t $I $I (Lam (tu0 $a $C) $I))))
      "其中" $t "是总为真的关系. 我们已经展示了" $I:script "的一个子格, 它是:"
      sublattice.svg)
   (H2. "程序的抽象求值")
   (P "由程序" $P "的一个解释" (&= $I (Tup $A-Cont $o $<= $top $bottom $Int)) "得到的方程组"
      (MB (&= $Cv (app $Int~ $Cv)))
      "{译注: 原文此处写作" (&: $Cv (app $Int~ $Cv)) ", 应为笔误.} "
      "可以用" (Q "消去") "方法求解 (例如Tarjan [75]). 否则, 可以使用一个" (Q "迭代")
      "算法, 它计算Kleene序列 (附录12中的L4):"
      (MB (&:= $Cv (@ (sp (&:= $C $bot~) (Mo ";") $Until (&= $C (app $Int~ $C)) $Do
                          (&:= $C (app $Int~ $C)) $Repeat (Mo ";") $C)))))
   (H3. "正确性")
   (P "若假设" $Int "是一个完全态射 (即对" $o "无限可分配), 则" $Cv "是" $Int~
      "的最小不动点 (例如Kildall [73], 因为在有限长度的半格中, 任何可分配的函数都是完全态射). "
      "在" $Int "连续这一较弱的假设之下, 也可以证明Kleene序列的极限" $Cv "是" $Int~
      "的最小不动点 (例如Wegbreit [75], 因为在良基半格中, 任何同序函数都是连续的). "
      "最后, 若只假设" $Int "是同序的, 则" $Cv "是最小不动点的一个近似 " (@ $le~)
      " (例如Kam和Ullman [75]).")
   (H3. "终止性")
   (P "抽象求值终止当且仅当Kleene序列是有限的. 这可能是因为" $A-Cont
      "是有限的 (例如ALGOL 60中的类型检查, Naur [65]), 或者对任何特定的程序都只需考虑一个有限子集 "
      "(例如ALGOL 68中的类型检查), 或者" $A-Cont "可以具有有限的长度" $m
      " (任何严格递增链的长度都以" $m "为界, Kildall [73], Wegbreit [75]), 或者"
      $A-Cont "可以满足升链条件 (每个严格递增链都是有限的, 尽管长度没有上界). "
      "一个格可以有无限的链, 尽管" $Int "被选得使Kleene序列是有限的. "
      "最后, 一个无限的Kleene序列可以被任意地截断 (以得到其极限的一个下界), "
      "也可以使用某种归纳原理 (Sintzoff [75]) 或启发式方法 (Katz和Manna [76]) "
      "来取极限, 或者近似这个极限 (Cousot [76]).")
   (H3. "效率")
   (P "在实践中使用的是Kleene序列的高效版本. 它们在于对程序进行一种符号执行, "
      "沿着程序的路径传播信息, 直到稳定为止. 对信息传播顺序的规定可以为特定的应用带来最优的算法 "
      "(参考文献见Tarjan [76]).")
   (H3. "例子: 程序的性能分析")
   (P "程序的性能可以这样分析: 对每个程序点推导出一个想象中的计数器的最终值, "
      "每当控制经过该点时, 这个计数器就加一.")
   (P "令" $A-Cont "为正实数格" (^ $RR $+) "再添上上界" $inf ", 其序为自然的序" $<= ". 抽象解释"
      (MB (&= (I_ $P) (Tup (^ $RR $+) $max $<= $0 $inf $Kir)))
      "可以利用Kirchhoff流量守恒定律来推导计数器的平均值:"
      (MB (Prog (&= (appl $Kir $r $Cv) $)
                (Ind 1 (sp $Let $n $Be (app $origin $r) $Within))
                (Ind 2 (sp $Case $n $In))
                (Ind 3 (sp $Entries $==> $1 (Side "{唯一的入口结点}")))
                (Ind 3 (sp (&cup $Junctions $Assignments) $==>
                           (sum (&in $p (app $a-pred $n)) (app $Cv $p))))
                (Ind 3 (sp $Tests $==>))
                (Ind 4 (sp $Case $r $In))
                (Ind 5 (sp (setE (app $a-succ-t $n)) $==>
                           (&* (app $Cv (app $a-pred $n)) (app $Prob (&= (app $test $n) $true)))))
                (Ind 5 (sp (setE (app $a-succ-f $n)) $==>
                           (&* (app $Cv (app $a-pred $n))
                               (@ (&- $1 (app $Prob (&= (app $test $n) $true)))))))
                (Ind 4 $Esac)
                (Ind 2 $Esac))))
   (P "主要的困难在于获得在测试结点" $n "处走真路径的概率" (app $Prob (&= (app $test $n) $true))
      ". 假设这些概率的值可以 (根据关于输入数据的假设) 确定. "
      "对于固定的概率, 函数" $Kir~ "显然是连续的 (尽管它不是完全态射), 因为"
      (MB (Tab "left"
               (list (Mtext "若") (&le~ (Cv_ $0) (Cv_ $1) $..h (Cv_ $n) $..h))
               (list (Mtext "则")
                     (&= (: (Munderover $max (&= $i $0) $inf)
                            (@ (sum (&in $p (app $a-pred $n)) (app (Cv_ $i) $p))))
                         (sum (&in $p (app $a-pred $n))
                              (ap (@ (app (Munderover $max~ (&= $i $0) $inf) (Cv_ $i))) (@ $p)))))
               (list (Mtext "并且")
                     (&= (: (Munder $max (&in $i Δ)) (@ (&* $n_i $q)))
                         (&* (@ (: (Munder $max (&in $i Δ)) (@ $n_i))) $q))))))
   (P $Kir~ "的最小不动点是Kleene序列的极限 (序列的长度一般是无限的):"
      (Ul (Li "令" $P "为程序" (Q (sp $Begin $L (Mo ":") $Go $To $L $End))
              ". 循环的迭代次数" $n "由方程" (&= $n (&+ $n $1)) "的最小解给出, 它是"
              (&+ $0 $1 $1 $1 $..h) "的极限" $inf ".")
          (Li "令" $P "为程序" (Q (sp $Begin $While $T $Do $I $End))
              ". 表达式" $T "被测试的次数" $n "由方程" (&= $n (&+ $1 (&* $q $n)))
              "的最小解给出, 其中" $q "是" $T "为真的概率. " $n "可以由Kleene序列的极限确定:"
              (MB (&+ $0 $1 $q (^ $q $2) $..h (^ $q $ell) $..h))
              "这是一个无穷级数. 它的和是" (~ $1 (&- $1 $q)) ".")))
   (P "这个抽象解释导出一个线性方程组. Kleene序列对应于 (对于数值系数的) Jacobi迭代法.")
   (H2. "不动点近似方法")
   (P "当为程序" $P "的一个抽象解释" $I "所建立的方程组的极端不动点无法在有限步内计算时, "
      "可以对它们进行近似. 可以为此使用一个更抽象的解释" $I- " " (@ (&<= $I $I-))
      " (例如Tenenbaum [74]). 在" $I "中进行近似往往更好, 例如通过"
      (Q "加速") "Kleene序列的" (Q "收敛") ".")
   (H3. "从下界出发对最小不动点进行有限迭代的递增近似")
   (P "令" (&= $I (Tup $A-Cont $o $<= $bottom $top $Int)) "为" $P "的一个解释. 当" $Int~
      "的最小不动点" $Cv "不可达时, 我们寻找" $Cv "的一个上界" (Bar $Ub)
      ", 因为根据正确性要求6.0, " (&le~ $Cv (app $gamma~ $Cv-)) "且" (&le~ $Cv- (Bar $Ub))
      "蕴涵" (&le~ $Cv (app $gamma~ (Bar $Ub))) ".")
   (H4. "递增近似序列")
   (P "令" (&: $A-int~ (&-> $A-Cont~ $A-Cont~)) "满足:"
      (MB (Hyps (list "9.1.1.1" (setE (&cm (∀ (&>= $n $0))
                                          (&And (&= $C (app (^ $A-int~ $n) $bot~))
                                                (Not (&le~ (app $Int~ $C) $C))))))
                (list "" (Ind 1 (&==> $ (setE (&le~ (&o~ $C (app $Int~ $C)) (app $A-int~ $C))))))
                (list "9.1.1.2" (: (Mtext "无穷序列&nbsp;")
                                   (&cm $bot~ (app $A-int~ $bot~) $..h (app (^ $A-int~ $n) $bot~) $..h)
                                   (Mtext "&nbsp;不是严格递增的."))))))
   (P "近似序列" (&cm $S_0 $..h $S_n $..h) "递归地定义为:"
      (MB (Hyps (list "9.1.1.3" (&= $S_0 $bot~))
                (list "" (&= (_ $S (&+ $n $1))
                             (sp $If (Not (&le~ (app $Int~ $S_n) $S_n)) $Then (app $A-int~ $S_n)
                                 $Else $S_n $Fi))))))
   (P "我们现在证明存在有限的" $m "使得:"
      (MB (&= (&lt~ $S_0 $S_1 $..h $S_m) (_ $S (&+ $m $1)) $..h)))
   (P "令" $m "为使得" (&= $S_m (_ $S (&+ $m $1))) "的最小自然数 (可能为无穷). "
      (∀ (&in $k (Iv-open $0 $m)))
      ", 由9.1.1.3我们知道" (Not (&le~ (app $Int~ (_ $S $k)) (_ $S $k)))
      ". 于是根据序" $le~ "的定义, " (&ne (_ $S $k) (&o~ (app $Int~ (_ $S $k)) (_ $S $k)))
      ". 由于" (&le~ (_ $S $k) (&o~ (app $Int~ (_ $S $k)) (_ $S $k)))
      "总是成立, 我们可以断言" (&lt~ (_ $S $k) (&o~ (app $Int~ (_ $S $k)) (_ $S $k)))
      ". 此外, " (Not (&le~ (app $Int~ (_ $S $k)) (_ $S $k))) "与9.1.1.1蕴涵:"
      (MB (&ge~ (&= (_ $S (&+ $k $1)) (app $A-int~ (_ $S $k)))
                (&o~ (app $Int~ (_ $S $k)) (_ $S $k))))
      "因此我们得出结论" (&cm (&gt~ (_ $S (&+ $k $1)) (_ $S $k))
                               (∀ (&in $k (Iv-open $1 $m))))
      ". 此外, 9.1.1.2蕴涵" $m "是有限的. Q.E.D.")
   (P "令" $Cv-_ "为" $Int~ "的最小不动点, 它是满足" (&le~ (app $Int~ $X) $X) "的"
      (&in $X $A-Cont~) "的集合的最大下界 (Tarski [55]), 因此:"
      (MB (&cm (∀ (&in $X $A-Cont~))
               (&==> (setE (&le~ (app $Int~ $X) $X)) (setE (&le~ $Cv-_ $X)))))
      "由于" (&= $S_m (_ $S (&+ $m $1))) ", 我们有" (&le~ (app $Int~ $S_m) $S_m) ", 因此"
      (&le~ $Cv-_ $S_m) ". " $S_m "是" $Cv-_ "的一个正确近似.")
   (H4. "Kleene递增序列的推广")
   (P "当" $A-Cont "满足升链条件时, 可以选择" $A-int~ "为" $Int~
      ", 于是近似序列推广了Kleene序列以及相关的方法.")
   (H4. "递增近似序列中的加宽")
   (P "9.1.1中近似解释" $A-int~ "的定义是全局的. 我们现在给出一种通过对" $Int
      "进行局部修改来构造" $A-int~ "的方法.")
   (P "令" (&in (tu0 $q $r) (^ $Arcs $2)) ", 我们说与" $q "相关联的上下文依赖于与" $r
      "相关联的上下文, 当且仅当:"
      (MB (setE (&cm (∃ (&in $Cv $A-Cont~))
                     (: (∃ (&in $C $A-Cont)) $\|
                        (&ne (appl $Int $q $Cv) (appl $Int $q (Subst $Cv $C $r)))))))
      "(例如, 在前向方程组中, 与" $q "相关联的上下文只可能依赖于与" $q
      "的直接前驱弧相关联的上下文.) 在方程组" (&= $Cv (app $Int~ $Cv))
      "中, 我们把一个环定义为弧的一个序列" (Tup $q_1 $..h $q_n) ", 使得"
      (∀ (&in $i (Iv-open $1 $n)))
      ", " (app $Cv (_ $q (&+ $i $1))) "依赖于" (app $Cv $q_i) ", 并且" (app $Cv $q_1)
      "依赖于" (app $Cv $q_n) ". (例如, 在前向解释中, 一个环对应于程序中的一个循环.)")
   (P "在任何无穷的严格递增Kleene序列" (&cm (Cv_ $1) $..h (Cv_ $m) $..h) "中, 由于" $Arcs
      "是有限的, 存在某条弧" $q ", 使得序列" (&cm (app (Cv_ $1) $q) $..h (app (Cv_ $m) $q) $..h)
      "永远不会稳定. 因此" $q "必定属于某个环, 或者与" $q "相关联的上下文传递地依赖于与某条其他弧"
      $r "相关联的上下文, 而" $r "本身属于某个环. 与该环中任何一条弧相关联的上下文的序列都永远不会稳定. "
      "为了避免这一现象, 我们引入:"
      (Ul (Li "称为加宽的二元运算" $widen ", 它定义为:"
              (MB (Hyps (list "9.1.3.1" (&: $widen (&-> (&c* $A-Cont $A-Cont) $A-Cont)))
                        (list "9.1.3.2" (&cm (∀ (&in (tu0 $C $C^) (^ $A-Cont $2)))
                                             (&<= (&o $C $C^) (&widen $C $C^))))
                        (list "9.1.3.3" (: (Mtext "每个形如&nbsp;")
                                           (&cm (&= $s_0 $C_0) $..h (&= $s_n (&widen (_ $s (&- $n $1)) $C_n)) $..h)
                                           (Mtext "&nbsp;的无穷序列&nbsp;")
                                           (&cm $s_0 $..h $s_n $..h)))
                        (list "" (: (Mtext "(其中&nbsp;") (&cm $C_0 $..h $C_n $..h)
                                    (Mtext "&nbsp;是任意的抽象上下文) 都不是严格递增的."))))))
          (Li "加宽弧的集合" $W-arcs ", 它是满足如下条件的极小弧集之一: 方程组"
              (&= $Cv (app $Int~ $Cv)) "的任何环" (Tup $q_1 $..h $q_n) "都至少包含一条加宽弧: "
              (: (∃ (&in $i (li0 $1 $n))) $\| (&in $q_i $W-arcs))
              ". (例如, 对于可归约程序图上的前向解释, " $W-arcs
              "可以选为作为区间头的汇合结点的出口弧的集合. 在不可归约的图上, 必须作出某种任意的选择, "
              "使得程序的任何循环都经过一条加宽弧.)")
          (Li "近似解释" (&: $A-int (&-> (&c* (S0 $Arcs) $A-Cont~) $A-Cont)) "定义为:"
              (MB (Hyps (list "9.1.3.4"
                              (&= $A-int (Lam (tu0 $q $Cv)
                                              (sp $If (&in $q $W-arcs) $Then
                                                  (&widen (app $Cv $q) (appl $Int $q $Cv))
                                                  $Else (appl $Int $q $Cv) $Fi))))))))
      "与前面一样, 我们定义:"
      (MB (Hyps (list "9.1.3.5" (&= $A-int~ (Lam $Cv (@ (Lam $q (appl $A-int $q $Cv)))))))))
   (P "现在我们必须证明" $A-int~ "的这一定义满足要求9.1.1.2和9.1.1.1.")
   (P "考虑序列" (&cm (&= $S_0 $bot~) $..h (&= (_ $S (&+ $n $1)) (app $A-int~ $S_n)) $..h)
      ". 我们证明这个序列是递增的, 也就是说:"
      (MB (Hyps (list "9.1.3.6" (&cm (&le~ $S_n (app $A-int~ $S_n)) (∀ (&>= $n $0))))))
      "对于" (&= $n $0) "平凡地成立, " (&le~ (&= $S_0 $bot~) (app $A-int~ $S_0))
      ". 对于归纳步骤, 假设结果对" (&<= $n $m) "成立. 我们来证明:"
      (MB (Tab "left"
               (list $ (&le~ (_ $S (&+ $m $1)) (app $A-int~ (_ $S (&+ $m $1)))))
               (list $<==> (&cm (&<= (app (_ $S (&+ $m $1)) $q) (appl $A-int $q (_ $S (&+ $m $1))))
                                (∀ (&in $q $Arcs)))))))
   (P "若" (&in $q $W-arcs) ", 则"
      (&>= (&= (appl $A-int $q (_ $S (&+ $m $1)))
               (&widen (app (_ $S (&+ $m $1)) $q) (appl $Int $q (_ $S (&+ $m $1)))))
           (&o (app (_ $S (&+ $m $1)) $q) (appl $Int $q (_ $S (&+ $m $1))))
           (app (_ $S (&+ $m $1)) $q))
      ".")
   (P "若" (&!in $q $W-arcs) ", 则"
      (MB (Tab "left"
               (list $ (&= (appl $A-int $q (_ $S (&+ $m $1))) (appl $Int $q (_ $S (&+ $m $1)))))
               (list $==> (&<= (appl $Int $q $S_m) (appl $A-int $q (_ $S (&+ $m $1)))))))
      "因为" (&le~ $S_m (_ $S (&+ $m $1))) "且" $Int "是保序的. 此外, 由" (&!in $q $W-arcs)
      "和9.1.3.4, 我们得到" (&= (appl $Int $q $S_m) (appl $A-int $q $S_m)) ", 因此"
      (&<= (&= (app (_ $S (&+ $m $1)) $q) (appl $A-int $q $S_m)) (appl $A-int $q (_ $S (&+ $m $1))))
      ".")
   (P "最后, " (&le~ (_ $S (&+ $m $1)) (app $A-int~ (_ $S (&+ $m $1)))) ", Q.E.D.")
   (P "无穷序列" (&cm (&= $S_0 $bot~) $..h (&= $S_n (app (^ $A-int~ $n) $bot~)) $..h)
      "不可能是严格递增的, 因为否则就会存在某条加宽弧" $q ", 使得序列"
      (&cm (app $S_0 $q) $..h (app $S_n $q) $..h) "永远不会稳定, 这与9.1.3.3矛盾.")
   (P "我们现在证明9.1.1.1, 也就是说:"
      (MB (Tab "left"
               (list $ (&cm (∀ (&>= $n $0)) (&= $S_n (app (^ $A-int~ $n) $bot~))))
               (list $ (Mtext "蕴涵"))
               (list $ (&le~ (&o~ $S_n (app $Int~ $S_n)) (app $A-int~ $S_n)))
               (list $<==> (&cm (&<= (ap (@ (&o~ $S_n (app $Int~ $S_n))) (@ $q))
                                     (ap (app $A-int~ $S_n) (@ $q)))
                                (∀ (&in $q $Arcs))))
               (list $<==> (: (&<= (&o (app $S_n $q) (appl $Int $q $S_n)) (appl $A-int $q $S_n))
                              (Side "(见9.1.3.5)"))))))
   (P "若" (&in $q $W-arcs) ", 由9.1.3.2我们有"
      (&>= (&= (appl $A-int $q $S_n) (&widen (app $S_n $q) (appl $Int $q $S_n)))
           (&o (app $S_n $q) (appl $Int $q $S_n)))
      ". 若" (&!in $q $W-arcs) ", 我们必须证明:"
      (MB (Tab "left"
               (list $ (&<= (&o (app $S_n $q) (appl $Int $q $S_n)) (appl $Int $q $S_n)))
               (list $<==> (&= (&o (app $S_n $q) (appl $Int $q $S_n)) (appl $Int $q $S_n)))
               (list $<==> (&<= (app $S_n $q) (appl $Int $q $S_n)))
               (list $<==> (: (&<= (app $S_n $q) (appl $A-int $q $S_n)) (Side "由9.1.3.4")))))
      "而由9.1.3.6, 这是成立的, Q.E.D.")
   (H3. "例子: 整数变量的界")
   (P "在一个操作数组的PASCAL程序中, 编译器应当确保数组只用界内的下标来访问. "
      "为此可以使用第7章的格" (I_ $I) ". 我们来看一个显然的例子:" flowchart-C.svg)
   (P "当" (&<= $a $b) "时, 我们用" (Iv $a $b) "记谓词" (&<= $a $x $b)
      ". 与该例子对应的方程组为:"
      (MB (Equations #t)))
   (P "赋值语句用区间算术来处理 (例如"
      (&= (&+ (Iv $i $j) (Iv $k $ell)) (Iv (&+ $i $k) (&+ $j $ell)))
      ", 自然地扩展到包含空区间的情形). 类似地, 测试用一种" (Q "区间逻辑")
      "来处理. 由于存在无穷的Kleene序列 (例如, 对于程序"
      (sp (&:= $x $0) (Mo ";") $While $true $Do (&:= $x (&+ $x $1))) ", 有"
      (&< $Iv0 (Iv $0 $0) (Iv $0 $1) $..h (Iv $0 $+inf))
      "), 我们必须使用一个近似序列. 因此结果会有些不精确, 但是在不能确定时, 可以插入运行时的下标检查.")
   (P "我们定义区间的加宽" $widen "如下:"
      (Ul (Li $Iv0 "是" $widen "的零元,")
          (Li (&= (&widen (Iv $i $j) (Iv $k $ell))
                  (brac (Tab "left"
                             (list (: (sp $If (&< $k $i) $Then $-inf $Else $i $Fi) (Mo ",")))
                             (list (sp $If (&> $ell $j) $Then $+inf $Else $j $Fi)))))
              ".")))
   (P $widen "满足9.1.3的要求. 根据9.1.3.4, 方程组修改为:"
      (MB (: (Mtext "(2)") $quad (&= (C_ 2) (&widen (C_ 2) (@ (&cup (C_ 1) (C_ 4))))))))
   (P "相应的近似序列为:"
      (MB (Trace
           (list $ (: (_ $C $i)) (: $= $Iv0 (Side "对于&nbsp;" (&in $i (li0 $0 $5)))))
           (list $star (C_ 1) (: $= (Iv $1 $1)))
           (list $ (C_ 2) (: $= (&widen (C_ 2) (@ (&cup (C_ 1) (C_ 4))))))
           (list $ $ (: $= (&widen $Iv0 (@ (&cup (Iv $1 $1) $Iv0)))))
           (list $ $ (: $= (&widen $Iv0 (Iv $1 $1))))
           (list $ $ (: $= (Iv $1 $1)))
           (list $ (C_ 3) (: $= (&cap (C_ 2) (Iv $-inf (Nn 100)))))
           (list $ $ (: $= (&cap (Iv $1 $1) (Iv $-inf (Nn 100)))))
           (list $ $ (: $= (Iv $1 $1)))
           (list $ (C_ 4) (: $= (&+ (C_ 3) (Iv $1 $1))))
           (list $ $ (: $= (&+ (Iv $1 $1) (Iv $1 $1))))
           (list $ $ (: $= (Iv $2 $2)))
           (list $ (C_ 2) (: $= (&widen (C_ 2) (@ (&cup (C_ 1) (C_ 4))))))
           (list $ $ (: $= (&widen (Iv $1 $1) (@ (&cup (Iv $1 $1) (Iv $2 $2))))))
           (list $ $ (: $= (&widen (Iv $1 $1) (Iv $1 $2))))
           (list $star (C_ 2) (: $= (Iv $1 $+inf)))
           (list $ (C_ 3) (: $= (&cap (C_ 2) (Iv $-inf (Nn 100)))))
           (list $ $ (: $= (&cap (Iv $1 $+inf) (Iv $-inf (Nn 100)))))
           (list $star (C_ 3) (: $= (Iv $1 (Nn 100))))
           (list $ (C_ 4) (: $= (&+ (C_ 3) (Iv $1 $1))))
           (list $ $ (: $= (&+ (Iv $1 (Nn 100)) (Iv $1 $1))))
           (list $star (C_ 4) (: $= (Iv $2 (Nn 101))))
           (list $ (Mtext "注:") (: (&<= (&= (&cup (C_ 1) (C_ 4)) (Iv $1 (Nn 101))) (&= (C_ 2) (Iv $1 $+inf)))
                                    (Side "在该路径上停止.")))
           (list $ (C_ 5) (: $= (&cap (C_ 2) (Iv (Nn 101) $+inf))))
           (list $ $ (: $= (&cap (Iv $1 $+inf) (Iv (Nn 101) $+inf))))
           (list $star (C_ 5) (: $= (Iv (Nn 101) $+inf)))
           (list $ (Mtext "出口, 停止.") $))))
   (P "每条弧上的最终上下文都用星号" $star "标出. 注意结果是近似的 (例如" (C_ 5) ").")
   (P "在这个例子中, 加宽是一个非常粗糙的运算, 它引入了大量的信息损失. "
      "不过从轨迹中可以看到, 测试的行为就像过滤器一样. 此外, 对于类PASCAL的语言, "
      "在加宽到无穷的界限之前, 可以先使用" $x "的声明中给出的界.")
   (H3. "从上界出发对最小不动点进行有限迭代的递减近似")
   (P "递增近似序列得到" (&: $Int~ $Cv-_) "的最小不动点的一个上界"
      (&= $S_m (app (^ $A-int~ $m) $bot~))
      " {译注: 原文此处写作" (app (^ $A-int~ $m) $top~) ", 应为笔误; 递增近似序列从"
      $bot~ "出发.}: " (&le~ $Cv-_ $S_m) ". 此外" (&le~ (app $Int~ $S_m) $S_m)
      ". 由于" $Int~ "是保序的, 这蕴涵:"
      (MB (&ge~ $S_m (app $Int~ $S_m) $..h (app (^ $Int~ $n) $S_m) $..h $Cv-_) ".")
      "如果" $S_m "不是" $Int~ "的不动点, 并且上面的递减序列是有限的 (例如格" $A-Cont
      "满足降链条件), 那么它的极限是" $Cv-_ "的一个比" $S_m "更好的近似. "
      "当序列是无限的或者收敛缓慢时, 除了其他解决办法之外, 还可以近似它的极限.")
   (H4. "递减近似序列")
   (P "在递减序列的第" $n "步, 我们有:"
      (MB (&gt~ (app (^ $Int~ (&- $n $1)) $S_m) (app (^ $Int~ $n) $S_m) $Cv-_))
      "为了加速收敛, 我们应当为下一步找到一个近似" $D ", 使得"
      (&ge~ (&gt~ (app (^ $Int~ (&+ $n $1)) $S_m) $D) $Cv-_)
      ". 但由于不知道" $Cv-_ ", 这一刻画非常弱, 因为" $D "可能被选错, 也就是说小于" $Cv-_
      "或者与" $Cv-_ "不可比较. " $Cv-_ "是满足" (&le~ (app $Int~ $X) $X) "的" (&in $X $A-Cont~)
      "的集合的最大下界, 这一事实在" $Cv-_ "未知时为" $D "的选择给出了一个正确性判据, 我们必须有:"
      (MB (&ge~ (&gt~ (app (^ $Int~ (&+ $n $1)) $S_m) $D) (app $Int~ $D)))
      "与9.1.1相反, 这一刻画并没有提供构造" $D "的有效方法.")
   (H4. "截断递减序列")
   (P "面对这些困难, 我们将通过如下方式选择" $D "来强制收敛:"
      (MB (: (∃ (&>= $n $0)) $\| (&ge~ (&gt~ (app $Int~ $S_m) $D) (app (^ $Int~ (&+ $n $1)) $S_m))))
      "(不过, 我们不会通过对" $n "施加任意的上界来人为地截断递减序列.)")
   (P "令" (&: $D-int~ (&-> $A-Cont~ $A-Cont~)) "满足:"
      (MB (Hyps (list "9.3.2.1" (: (setE (∀ (&in $C $A-Cont~))) $quad
                                   (&==> (setE (&gt~ $C (app $Int~ $C)))
                                         (setE (&ge~ $C (app $D-int~ $C) (app $Int~ $C))))))
                (list "9.3.2.2" (: (∀ (&in $C $A-Cont~)) (Mtext ", 无穷序列&nbsp;")
                                   (&cm $C (app $D-int~ $C) $..h (app (^ $D-int~ $n) $C) $..h)
                                   (Mtext "&nbsp;不是严格递减的."))))))
   (P "截断递减序列" (&cm (_^ $S $0 $prime) $..h (_^ $S $n $prime) $..h) "递归地定义为:"
      (MB (Hyps (list "9.3.2.3" (&= (_^ $S $0 $prime) $S_m))
                (list "" (&= (_^ $S (&+ $n $1) $prime)
                             (sp $If (&And (@ (&ne (_^ $S $n $prime) (app $Int~ (_^ $S $n $prime))))
                                           (@ (&ne (_^ $S $n $prime) (app $D-int~ (_^ $S $n $prime)))))
                                 $Then (app $D-int~ (_^ $S $n $prime))
                                 $Else (_^ $S $n $prime) $Fi))))))
   (P "现在我们来证明截断递减序列是一个有限的严格递减链, 其各项都大于" $Int~ "的最小不动点" $Cv-_ ".")
   (let ((S^ (lambda (i) (_^ $S i $prime))))
     (Blockquote
      (P "令" $p "为使得" (&= (S^ $p) (S^ (&+ $p $1))) "的最小自然数 (可能为无穷). 由9.1.1平凡地有:"
         (MB (&ge~ (&= (S^ $0) $S_m) (app $Int~ (S^ $0)) $Cv-_)))
      (P "若" (&> $p $0) ", 则" (&ne (S^ $0) (app $Int~ (S^ $0))) ", 因此"
         (&gt~ (S^ $0) (app $Int~ (S^ $0))) ". 于是应用9.3.2.1, 我们有:"
         (MB (&ge~ (S^ $0) (&= (app $D-int~ (S^ $0)) (S^ $1)) (app $Int~ (S^ $0)) $Cv-_))
         "但9.3.2.3蕴涵" (&ne (S^ $0) (app $D-int~ (S^ $0))) ", 因此:"
         (MB (&ge~ (&gt~ (S^ $0) (S^ $1)) (app $Int~ (S^ $0)) $Cv-_)))
      (P "对于归纳步骤, 假设对于" (&< $k $p) "我们有:"
         (MB (&ge~ (&gt~ (S^ (&- $k $1)) (S^ $k)) (app $Int~ (S^ (&- $k $1))) $Cv-_))
         "由于" $Int~ "是保序的, 我们有:"
         (MB (&= (&ge~ (app $Int~ (S^ (&- $k $1))) (app $Int~ (S^ $k))
                       (app (^ $Int~ $2) (S^ (&- $k $1))) (app $Int~ $Cv-_))
                 $Cv-_))
         "由传递性, " (&ge~ (S^ $k) (app $Int~ (S^ $k))) ", 又由于9.3.2.3蕴涵"
         (&ne (S^ $k) (app $Int~ (S^ $k))) ", 由9.3.2.1我们得到:"
         (MB (&ge~ (S^ $k) (&= (app $D-int~ (S^ $k)) (S^ (&+ $k $1))) (app $Int~ (S^ $k))))
         "由于9.3.2.3蕴涵" (&ne (S^ $k) (app $D-int~ (S^ $k))) ", 我们有:"
         (MB (&ge~ (&gt~ (S^ $k) (S^ (&+ $k $1))) (app $Int~ (S^ $k)) $Cv-_)))
      (P "对" $k "递推, 结果对于" (&<= $k $p) "成立. 此外, 9.3.2.2蕴涵" $p "是有限的. Q.E.D.")))
   (H4. "Kleene递减序列的推广")
   (P "当" $A-Cont "满足降链条件时, 可以选择" $D-int~ "为" $Int~ ", 此时最终结果"
      (&= (_^ $S $p $prime) (app (^ $Int~ $p) $S_m)) "是一个大于或等于" $Int~
      "的最小不动点" $Cv-_ "的不动点.")
   (P "递减序列" (&cm (&= (_^ $S $0 $prime) $top~) $..h
                      (&= (_^ $S $p $prime) (app (^ $D-int~ $p) $top~)) $..h)
      "的极限是" $Int~ "的最大不动点的一个上界.")
   (H4. "截断递减序列中的变窄")
   (P "与9.1.3类比, 我们现在定义变窄运算, 以便通过对" $Int "进行局部修改给出" $D-int~
      "的一种可能的构造:"
      (MB (Hyps (list "9.3.4.1" (&: $narrow (&-> (&c* $A-Cont $A-Cont) $A-Cont)))
                (list "9.3.4.2" (&cm (∀ (&in (tu0 $C $C^) (^ $A-Cont $2)))
                                     (&==> (setE (&>= $C $C^)) (setE (&>= $C (&narrow $C $C^) $C^)))))
                (list "9.3.4.3" (: (Mtext "每个形如&nbsp;")
                                   (&cm (&= $s_0 $C_0) (&= $s_1 (&narrow $s_0 $C_1)) $..h
                                        (&= $s_n (&narrow (_ $s (&- $n $1)) $C_n)) $..h)
                                   (Mtext "&nbsp;的无穷序列&nbsp;") (&cm $s_0 $..h $s_n $..h)))
                (list "" (: (Mtext "(其中&nbsp;") (&cm $C_0 $C_1 $..h $C_n $..h)
                            (Mtext "&nbsp;是任意的抽象上下文) 都不是严格递减的."))))))
   (P "近似解释" (&: $D-int (&-> (&c* (S0 $Arcs) $A-Cont~) $A-Cont)) "定义为:"
      (MB (Hyps (list "9.3.4.4"
                      (&= $D-int (Lam (tu0 $q $Cv)
                                      (sp $If (&in $q $W-arcs) $Then
                                          (&narrow (app $Cv $q) (appl $Int $q $Cv))
                                          $Else (appl $Int $q $Cv) $Fi))))
                (list "" $And)
                (list "" (&= $D-int~ (Lam $Cv (@ (Lam $q (appl $D-int $q $Cv)))))))))
   (P $D-int~ "的这一定义平凡地满足要求9.3.2.1, 因为" (∀ (&in $Cv $A-Cont~)) ", 性质"
      (&gt~ $Cv (app $Int~ $Cv)) "蕴涵" (&cm (&>= (app $Cv $q) (appl $Int $q $Cv)) (∀ (&in $q $Arcs)))
      ". 若" (&in $q $W-arcs) ", 则9.3.4.2蕴涵"
      (&>= (app $Cv $q) (&= (&narrow (app $Cv $q) (appl $Int $q $Cv)) (appl $D-int $q $Cv))
           (appl $Int $q $Cv))
      ". 否则, 若" (&!in $q $W-arcs) ", " (&>= (app $Cv $q) (&= (appl $Int $q $Cv) (appl $D-int $q $Cv)))
      ". 因此" (&ge~ $Cv (app $D-int~ $Cv) (app $Int~ $Cv)) ".")
   (P "终止性的证明 (要求9.3.2.2) 与9.1.3中为" $A-int~ "概述的证明非常相似.")
   (H3. "例子: 整数变量的界")
   (P "让我们回到例子9.2. 方程组为:"
      (MB (Equations #f))
      "递增近似序列得到了近似解:"
      (MB (Trace
           (list $star (C_ 1) (: $= (Iv $1 $1)))
           (list $ (C_ 2) (: $= (Iv $1 $+inf)))
           (list $ (C_ 3) (: $= (Iv $1 (Nn 100))))
           (list $star (C_ 4) (: $= (Iv $2 (Nn 101))))
           (list $ (C_ 5) (: $= (Iv (Nn 101) $+inf)))))
      "我们定义区间的变窄" $narrow "如下:"
      (Ul (Li $Iv0 "是" $narrow "的零元.")
          (Li (&= (&narrow (Iv $i $j) (Iv $k $ell))
                  (brac (Tab "left"
                             (list (: (sp $If (&= $i $-inf) $Then $k $Else (appl $min $i $k) $Fi) (Mo ",")))
                             (list (sp $If (&= $j $+inf) $Then $ell $Else (appl $max $j $ell) $Fi))))))))
   (P "因此变窄只是丢弃无穷的界, 而不改进有限的界, 它满足9.3.4的要求. 根据9.3.4.4, 方程组修改为:"
      (MB (: (Mtext "(2)") $quad (&= (C_ 2) (&narrow (C_ 2) (@ (&cup (C_ 1) (C_ 4)))))))
      "递减近似序列为:"
      (MB (Trace
           (list $ (C_ 2) (: $= (&narrow (C_ 2) (@ (&cup (C_ 1) (C_ 4))))))
           (list $ $ (: $= (&narrow (Iv $1 $+inf) (@ (&cup (Iv $1 $1) (Iv $2 (Nn 101)))))))
           (list $ $ (: $= (&narrow (Iv $1 $+inf) (Iv $1 (Nn 101)))))
           (list $star (C_ 2) (: $= (Iv $1 (Nn 101))))
           (list $ (C_ 3) (: $= (&cap (C_ 2) (Iv $-inf (Nn 100)))))
           (list $star (C_ 3) (: $= (&= (&cap (Iv $1 (Nn 101)) (Iv $-inf (Nn 100))) (Iv $1 (Nn 100)))))
           (list $ $ (Mtext "在该路径上停止."))
           (list $ (C_ 5) (: $= (&cap (C_ 2) (Iv (Nn 101) $+inf))))
           (list $star (C_ 5) (: $= (&= (&cap (Iv $1 (Nn 101)) (Iv (Nn 101) $+inf)) (Iv (Nn 101) (Nn 101)))))
           (list $ $ (Mtext "出口."))))
      "在这个例子上, 近似解得到了改进, 达到了最小不动点, 但一般情况下并非如此.")
   (H3. "对偶的近似方法")
   (P "格" $A-Cont~ "可以如下划分:" venn1.svg)
   (P $lfp "和" $gfp "是" $Int~ "的最小和最大不动点. 递增 (AKS) 和递减 (DKS) Kleene序列分别向"
      $lfp "和" $gfp "收敛. 当" $Int "连续时, 这些极限可以达到. 当AKS为无限时, "
      "我们提出用一个递增近似序列 (AAS) 来近似" $lfp ". 它的极限可能是某个不动点" $fp
      ", 或者某个满足" (&gt~ $S_m (app $Int~ $S_m)) "且" (&gt~ $S_m $lfp) "的" $S_m ","
      venn2.svg)
   (P "当" (&ge~ $X $Y) "时, 我们记作" (: $X (Mo "&#x2022;&#x2010;&#x2010;&#x2010;&#x25B8;&#x2022;") $Y) ".")
   (P "截断递减序列TDS与AAS有根本的不同, 因为它保证从" $S_m "出发的逐次近似停留在划分"
      (setI $X (&ge~ $X (app $Int~ $X))) "之中, 从而它们的极限" (_^ $S $p $prime) "大于" $lfp ":"
      venn3.svg)
   (P "显然, 递增近似序列AAS从" $bot~ "出发时得到最小不动点" $lfp "的一个" (Em "上")
      "界, 而截断递减序列TDS从" $top~ "出发时得到最大不动点" $gfp "的一个" (Em "上")
      "界. 因此AAS与TDS方法并不对偶, 于是考虑它们的对偶DAS和TAS, "
      "我们就得到了一种把" $Int~ "的两个极端不动点都包围起来的手段:" venn4.svg)
   (P "AAS, TDS, DAS, TAS方法中的任何一种都可能产生一个不动点" $fp ", 它不是我们感兴趣的不动点"
      $lfp "或" $gfp ". 这些方法都无法改进" $fp "使之达到" $lfp "或" $gfp ", 因此需要一种"
      (Q "不动点改进方法") ". 我们感到, 只有在考虑" $A-Cont
      "具有更丰富的结构时 (即针对特定的应用), 才能设计出这样的方法.")
   (P "此外, 在AAS, TDS, DAS, TAS序列中, 第" $n "项只作为第" (&- $n $1) "项的函数来计算, "
      "因此这些是" (Q "分离步骤") "方法. 同样可以设想使用" (Q "捆绑步骤") "方法, 其中第" $n
      "项作为第" (&cm (&- $n $1) (&- $n $2) $..h (&- $n $k)) "项的函数来计算. "
      "在后一种情形中, 可以用Kleene序列来计算前" $k "项. 经过" $k
      "步之后, 将会有更多关于程序的信息可用来启发式地加速收敛, 从而" $A-int "和" $D-int
      "的定义可以更加精细.")
   (P "最后, 深入地与数值分析方法相比较, 显然需要某种度量来控制结果的精度. "
      "它的定义无疑也需要抽象上下文的某些额外的性质.")
   (H2. "结论")
   (P "我们感到, 大多数程序分析技术都可以理解为程序的抽象解释. 我们举出: "
      "优化编译器中的全局数据流分析 (Kildall [73], Morel和Renvoise [76], Schwartz [75], "
      "Ullman [75], Wegbreit [75], ...), 类型验证 (Naur [65], ...), "
      "类型发现 (Cousot [76'], Sintzoff [72], Tenenbaum [74], ...), "
      "程序测试 (Henderson [75], ...), 程序的符号求值 (Hewitt et al. [73], Karr [76], ...), "
      "程序性能分析 (Wegbreit [76], ...), "
      "程序语义的形式化 (Hoare和Lauer [74], Ligler [75], Manna和Shamir [75], ...), "
      "程序正确性的验证 (Floyd [67], Park [69], Sintzoff [75], ...), "
      "归纳不变式的发现 (Katz和Manna [76], ...), 程序终止性的证明 (Sites [74], ...), "
      "程序变换 (Sintzoff [76], ...), ...")
   (P "所有这些看上去互不相关的程序分析技术之间存在一种根本的统一性: "
      "对程序文本给出一个新的解释, 它使得我们能够建立一个 (往往是隐式的) 方程组. "
      "问题要么是验证用户提供的一个解是正确的, 要么是发现或者近似这样一个解.")
   (P "我们在本文中研究的数学模型无疑是统一这些技术所必需的最弱的模型, "
      "因此应当具有非常广泛的适用范围. 对于特定的应用, 它可以被大大地丰富, 从而得到更强有力的结果.")
   (H2 "致谢")
   (P "我们感谢M. Sintzoff富有启发的讨论. 我们非常幸运, 有F. Blanc为我们打字.")
   (H2. "参考文献")
   (Ul (Li "Birkhoff [61]. Lattice theory. Amer. Math. Soc. Col. Pub., XXV, Rev. ed. "
           "{译注: 原文的参考文献列表中此处写作Birkhoff [6], 正文中均为Birkhoff [61].}")
       (Li "Cousot [76]. Static determination of dynamic properties of programs. "
           "Programming Symp. Paris. Springer-Verlag Lecture Notes in Comp. Sc. to appear (April).")
       (Li "Cousot [76']. Static determination of dynamic properties of generalized type unions. "
           "Submitted for publication. (Sept.)")
       (Li "Floyd [67]. Assigning meanings to programs. Proc. Symp. in Appl. Math. Vol. 19. "
           "Mathematical Aspects of Computer Science, (J. Schwartz, ed.) AMS, Providence, R.I., 19-32.")
       (Li "Henderson [75]. Finite state modelling in program development. "
           "Proc. Int. Conf. on Reliable Soft., Los Angeles, 221-227.")
       (Li "Hewitt et al. [73]. Actor induction and meta-evaluation. Conf. Rec. of the First ACM Symp. "
           "on Principles of Programming Languages, Boston, 153-168, (Oct.).")
       (Li "Hoare [67]. An axiomatic basis for computer programming. Comm. ACM 12, 10 (Oct.), 576-580.")
       (Li "Hoare and Lauer [74]. Consistent and Complementary formal theories of the semantics "
           "of programming languages. Acta Inf. 3, 135-153.")
       (Li "Kam and Ullman [75]. Monotone data flow analysis frameworks. TR.169, C.S. Lab., Princeton Univ.")
       (Li "Karr [76]. Affine relationships among variables of a program. Acta Inf. 6, 133-151.")
       (Li "Katz and Manna [76]. Logical analysis of programs. Comm. ACM 19, 4 (April), 188-206.")
       (Li "Kildall [73]. A unified approach to global program optimization. Conf. Rec. of the First "
           "ACM Symp. on Principles of Programming Languages, Boston, 194-206, (Oct.).")
       (Li "Kleene [52]. Introduction to metamathematics. Van Nostrand, New York.")
       (Li "Ligler [75]. Surface properties of programming language constructs. Int. Symp. on Proving "
           "and Improving Programs, (G. Huet and G. Kahn, eds.), IRIA, France.")
       (Li "Mac Neille [37]. Partially ordered sets. Trans. Amer. Math. Soc., 42, 416-460.")
       (Li "Manna and Shamir [75]. A new approach to recursive programs. Tech. Rep. CS-75-539, "
           "Comp. Sc. Dep., Stanford U.")
       (Li "Morel and Renvoise [76]. Une m&eacute;thode globale d'&eacute;limination des redondances "
           "partielles. Programming Symp. Paris. Springer-Verlag Lecture Notes in Comp. Sc. to appear. (April).")
       (Li "Naur [65]. Checking of operand types in ALGOL compilers, BIT 5, 151-163.")
       (Li "Park [69]. Fixpoint induction and proofs of program properties. Machine Intelligence 5, "
           "(B. Meltzer and D. Michie, eds.), Edinburgh U. Press, 59-78.")
       (Li "Schwartz [75]. Automatic data structure choice in a language of very high level. "
           "Comm. ACM 18, 12 (Dec.), 722-728.")
       (Li "Scott [71]. The lattice of flow diagrams. Symp. on Semantics of Programming Languages. "
           "Springer-Verlag Lecture Notes in Math. (E. Engeler, ed.), Vol. 188.")
       (Li "Scott and Strachey [71]. Towards a mathematical semantics for computer languages. "
           "Tech. Mon. PRG-6, Oxford U. Comp. Lab.")
       (Li "Sintzoff [72]. Calculating properties of programs by valuations on specific models. "
           "Proc. ACM conf. on Proving Assertions About Programs. SIGPLAN Notices 7, 1, 203-207.")
       (Li "Sintzoff [75]. V&eacute;rifications d'assertions pour les fonctions utilisables comme valeurs "
           "affectant des variables ext&eacute;rieures. Int. Symp. on Proving and Improving Programs, "
           "(G. Huet and G. Kahn, eds.). IRIA. France.")
       (Li "Sintzoff [76]. Eliminating blind alleys from backtrack programs. Proc. of the third Int. Coll. "
           "on Automata, Languages and Programming, Edinburgh, (July).")
       (Li "Sites [74]. Proving that computer programs terminate cleanly. Ph.D. Th., Comp. Sc. Dep., "
           "Stanford U., (May).")
       (Li "Tarjan [75]. Solving path problems on directed graphs. Tech. Rep. CS-75-528, Comp. Sc. Dep., "
           "Stanford U.")
       (Li "Tarjan [76]. Iterative algorithms for global flow analysis. Tech. Rep. CS-76-547, "
           "Comp. Sc. Dep., Stanford U.")
       (Li "Tarski [55]. A lattice theoretical fixpoint theorem and its applications. "
           "Pacific journal of Math. 5, 285-309.")
       (Li "Tenenbaum [74]. Type determination for very high level languages. NSO-3, Courant Inst. "
           "of Math. Sc., New York U., (Oct.).")
       (Li "Ullman [75]. Data flow analysis. Tech. Rep. 179, Dep. of Elec. Eng., Comp. Sc. Lab., "
           "Princeton U., (March).")
       (Li "Wegbreit [75]. Property extraction in well-founded property sets. IEEE trans. on Soft. Eng., "
           "Vol. SE-1, No. 3, (Sept.)")
       (Li "Wegbreit [76]. Verifying program performance, J.ACM, 23, 4, (Oct.), 691-699."))
   (H2. "附录")
   (P "我们用" (Tup $L $cup $<= $top $bottom) "记一个完备" (: $cup "-") "半格" $L
      ", 其偏序为" $<= ", 上确界为" $top ", 下确界为" $bottom ". 这些定义见Birkhoff [61].")
   (P (B "注:") " " $L "是一个完备格. (证明见Birkhoff [61], 第49页.)")
   (P "我们把" $f "是同序的, " $f "是保序的, " $f "是单调的视为同义, 意指:"
      (MB (Tab "left"
               (list $ (setE (&cm (∀ (&in (tu0 $x $y) (^ $L $2)))
                                  (&==> (setE (&<= $x $y)) (setE (&<= (app $f $x) (app $f $y)))))))
               (list $<==> (setE (&cm (∀ (&in (tu0 $x $y) (^ $L $2)))
                                      (setE (&>= (app $f (&cup $x $y)) (&cup (app $f $x) (app $f $y))))))))))
   (P (B "(H1)") ": 令" $F "为从完备半格" (Tup $L $cup $<= $top $bottom) "到其自身的保序函数.")
   (P (B "(" (Bar (Mtext "H1")) ")") ": 令" $F- "为从完备半格" (Tup $L- $cup- $le- $top- $bot-)
      "到其自身的保序函数.")
   (P (B "(L1)") ": " $F "的不动点构成一个非空的完备格, 其上确界为" $g ", 下确界为" $ell ", 使得:"
      (MB (Tab "left"
               (list (&= $g (: $Cup (setI $x (&conj (@ (&in $x $L)) (@ (&<= $x (app $F $x))))))))
               (list (&= $ell (: $Cap (setI $x (&conj (@ (&in $x $L)) (@ (&<= (app $F $x) $x)))))))))
      "(这一结果在Tarski [55] 第286&ndash;287页中证明.) 注意" $F "的不动点不一定构成" $L
      "的子格. 我们用" $g- "和" $ell- "记" $F- "的最大和最小不动点.")
   (P (B "(H2)") ": 令" $alpha "和" $gamma "满足"
      " {译注: 原文此处写作" (Q "Let " $alpha " and " $beta " be such that") ", 应为笔误.} :"
      (MB (Hyps (list "(H2.1)" (&: $alpha (&-> $L $L-)))
                (list "(H2.2)" (&: $gamma (&-> $L- $L)))
                (list "(H2.3)" (: $alpha (Mtext "&nbsp;是保序的")))
                (list "(H2.4)" (: $gamma (Mtext "&nbsp;是保序的")))
                (list "(H2.5)" (&cm (∀ (&in $x- $L-)) (&= $x- (app $alpha (app $gamma $x-)))))
                (list "(H2.6)" (&cm (∀ (&in $x $L)) (&<= $x (app $gamma (app $alpha $x))))))))
   (P (MB (Hyps (list "(H3.1)" (: (&cm (Mtext "(H1)") (@ (Bar (Mtext "H1"))) (Mtext "(H2)"))
                                  $And
                                  (setE (&cm (∀ (&in $x $L))
                                             (&ge- (app $F- (app $alpha $x)) (app $alpha (app $F $x)))))))
                (list "(H3.2)" (: (&cm (Mtext "(H1)") (@ (Bar (Mtext "H1"))) (Mtext "(H2)"))
                                  $And
                                  (setE (&cm (∀ (&in $x- $L-))
                                             (&>= (app $gamma (app $F- $x-)) (app $F (app $gamma $x-))))))))))
   (P (B "(L2)") ": " (&<==> (setE (Mtext "H3.1")) (setE (Mtext "H3.2"))))
   (Blockquote
    (P (Em "证明:")
       (MB (Proof
            (list (: (∀ (&in $x- $L-)) (Mo ",")) $)
            (list (Ind 1 (&ge- (app $F- (app $alpha (app $gamma $x-))) (app $alpha (app $F (app $gamma $x-)))))
                  (: (Mtext "在H3.1中取&nbsp;") (&= $x (app $gamma $x-))))
            (list (Ind 1 (&ge- (app $F- $x-) (app $alpha (app $F (app $gamma $x-))))) (Mtext "由H2.5"))
            (list (Ind 1 (&>= (app $gamma (app $F- $x-)) (app $gamma (app $alpha (app $F (app $gamma $x-))))))
                  (Mtext "由H2.4"))
            (list (Ind 1 (&>= (app $gamma (app $F- $x-)) (app $F (app $gamma $x-)))) (Mtext "H2.6及传递性."))
            (list (∀ (&in $x $L)) $)
            (list (Ind 1 (&>= (app $gamma (app $F- (app $alpha $x))) (app $F (app $gamma (app $alpha $x)))))
                  (: (Mtext "在H3.2中取&nbsp;") (&= $x- (app $alpha $x))))
            (list (Ind 1 (&>= (app $gamma (app $alpha $x)) $x)) (Mtext "H2.6"))
            (list (Ind 1 (&>= (app $F (app $gamma (app $alpha $x))) (app $F $x)))
                  (Mtext "(H1)中的F是保序的."))
            (list (Ind 1 (&>= (app $gamma (app $F- (app $alpha $x))) (app $F $x))) (Mtext "传递性"))
            (list (Ind 1 (&ge- (app $alpha (app $gamma (app $F- (app $alpha $x)))) (app $alpha (app $F $x))))
                  (Mtext "H2.3"))
            (list (Ind 1 (&ge- (app $F- (app $alpha $x)) (app $alpha (app $F $x)))) (Mtext "H2.5"))))
       "Q.E.D.")
    (P "由于L2证明了H3.1与H3.2是等价的, 我们选择:"))
   (P (B "(H3)") ": (H3.1) " (Kw "or") " (H3.2)")
   (P (B "(L3)") ": 令" (&: $F (&-> $L $L)) "为从半格" (Tup $L $cup $<= $top $bottom)
      "到其自身的保序函数, " $ell "和" $g "分别为" $F "的最小和最大不动点, 那么:"
      (MB (&cm (∀ (&in $x $L)) (&<==> (setE (&>= (&cup $g (app $F $x)) $x)) (setE (&>= $g $x)))))
      "(这一结果的对偶在Park [69] 第66页中证明.) 由对偶性:"
      (MB (&cm (∀ (&in $x $L)) (&<==> (setE (&<= (&cap $ell (app $F $x)) $x)) (setE (&<= $ell $x))))))
   (P (B "(T1)") ": H1, " (Bar (Mtext "H1")) ", H2, H3蕴涵" $F "和" $F- "的最大不动点" $g "与" $g-
      "有如下关系:"
      (MB (: (setE (&le- (app $alpha $g) $g-)) $quad $And $quad (setE (&<= $g (app $gamma $g-))))))
   (Blockquote
    (P (Em "证明:") " " $g "与" $g- "的存在性由 (L1) 给出."
       (MB (Proof
            (list (&ge- (&cup- $g- (app $alpha $g)) (app $alpha $g)) (Mtext "平凡"))
            (list (&ge- (&cup- $g- (app $alpha (app $F $g))) (app $alpha $g))
                  (: (Mtext "因为&nbsp;") (&= $g (app $F $g))))
            (list (&ge- (&cup- $g- (app $F- (app $alpha $g))) (app $alpha $g))
                  (: (Mtext "H3.1, ") $cup- (Mtext "&nbsp;同序, ") $ge- (Mtext "&nbsp;传递")))
            (list (&ge- $g- (app $alpha $g)) (Mtext "L3"))
            (list (&>= (app $gamma $g-) (app $gamma (app $alpha $g))) (Mtext "H2.4"))
            (list (&>= (app $gamma $g-) $g) (: (Mtext "H2.6, ") $>= (Mtext "&nbsp;传递.")))))
       "Q.E.D.")
    (P "在上面的证明中, 把"
       (Tup $g $g- $cup- $ge- $>= $F $F- $alpha $gamma (Mtext "H3.1") (Mtext "H2.4") (Mtext "H2.6"))
       "分别替换为"
       (Tup $ell- $ell $cap $<= $le- $F- $F $gamma $alpha (Mtext "H3.2") (Mtext "H2.3") (Mtext "H2.5"))
       ", 我们就得到" (Q "对偶") "定理:"))
   (P (B "(T2)") ": H1, " (Bar (Mtext "H1")) ", H2, H3蕴涵" $F "和" $F- "的最小不动点" $ell "与" $ell-
      "有如下关系:"
      (MB (: (setE (&>= (app $gamma $ell-) $ell)) $quad $And $quad (setE (&ge- $ell- (app $alpha $ell))))))
   (P "按照Scott [71], 一个子集" (&sube $X $L) "称为有向的, 如果" $X "的每个有限子集都有一个属于"
      $X "的上界 (在" $<= "的意义下). (有向子集的一个显然的例子是非空的递增链.) 函数"
      (&: $f (&-> $D $D)) "称为连续的, 如果每当" (&sube $X $L) "是有向的时, 都有"
      (&= (app $f (: $Cup (setI $x (&in $x $X)))) (: $Cup (setI (app $f $x) (&in $x $X)))) ".")
   (P (B "(H4)") ": 令" $F "为从完备半格" (Tup $L $cup $<= $top $bottom) "到其自身的连续函数.")
   (P (B "(" (Bar (Mtext "H4")) ")") ": 令" $F- "为从完备半格" (Tup $L- $cup- $le- $top- $bot-)
      "到其自身的连续函数.")
   (P "我们记" (&= (app (^ $F $0) $x) $x) "以及"
      (&= (app (^ $F (&+ $n $1)) $x) (app $F (app (^ $F $n) $x))) ".")
   (P (B "(L4)") ": H4 (" (Bar (Mtext "H4")) ") 蕴涵" $F " (" $F- ") 有最小不动点" $ell " (" $ell-
      "), 它是Kleene序列"
      (MB (&<= $bottom (app $F $bottom) $..h (app (^ $F $n) $bottom) $..h))
      "的极限" (Cup (&= $i $0) $+inf (app (^ $F $i) $bottom))
      ". (证明很容易从Kleene [52] 对第一递归定理的证明 (第348&ndash;349页) 改编而来.)")
   ))
