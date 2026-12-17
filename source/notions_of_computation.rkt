#lang racket
(provide thunk:notions_of_computation.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (Center . html*)
  (keyword-apply Div '(#:attr*) '(((style "text-align: center"))) html*))
(define (Cites . key*)
  (define (link k) `(a ((href ,(string-append "#ref-" k))) ,k))
  (apply Span
         (append (list "[")
                 (add-between (map link key*) ", ")
                 (list "]"))))
(define (Bib . bib*)
  (apply Ul
         (for/list ((bib (in-list bib*)))
           (keyword-apply Li '(#:attr*) `(((id ,(string-append "ref-" (car bib)))))
                          (string-append "[" (car bib) "] ") (cdr bib)))))
(define (format-num section index local?)
  (define path (reverse section))
  (cond ((or (eq? (car section) '*)
             (not local?)
             (null? (cdr path)))
         (if index (format "~a" index) #f))
        (else
         (format "~a.~a" (cadr path) (if index index "*")))))
(define-Entry*
  (TableE "表" "table"))
(define ((global E) #:id [id #f])
  (lambda html*
    (parameterize ([local-entry? #f]
                   [separate-class? #t])
      (apply (E #:id id) html*))))
(define Table* (global TableE))
(define (H3* #:id [id #f] . x*) (apply H3. #:switch? #f #:id id x*))
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (cell x) (if (string? x) (Txt x) x))
(define $quad (Mspace #:attr* '((width "1em"))))
(define (Side . x*) (: $quad (apply Txt x*)))
(define $sp (Mspace #:attr* '((width "0.3em"))))
(define split4 (&split 4))
(define split16 (&split 16))
(define (Up s) (Mi s #:attr* '((mathvariant "normal"))))
(define (It s) (Mi s #:attr* '((mathvariant "italic"))))
(define (Bf s) (Mi s #:attr* '((mathvariant "bold"))))
;inference rules
(define (Rules . row*)
  (apply Tab #:attr* '((columnspacing "1em") (rowspacing "1.2em")) "right center left"
         (map (lambda (r) (map cell r)) row*)))
(define (Rl name side . j*)
  (list name (apply &rule j*) side))
;interpretation tables
(define (SemRow syntax rel sem #:concl? [concl? #f])
  (list (Td #:attr* (if concl? '((style "border-top: 1px solid black; padding: 2px 8px")) '((style "padding: 2px 8px"))) syntax)
        (Td #:attr* '((style "padding: 2px 8px")) rel)
        (Td #:attr* '((style "padding: 2px 8px")) sem)))
(define (SR name . row*)
  (define n (length row*))
  (define cells
    (for/list ((row (in-list row*))
               (i (in-naturals 1)))
      (apply SemRow #:concl? (= i n) row)))
  (define head
    (Td #:attr* `((rowspan ,(number->string n))
                  (style "text-align: right; vertical-align: top; border-right: 1px solid black; padding: 2px 8px"))
        name))
  (cons (apply Tr #:attr* '((style "border-top: 1px solid black")) head (car cells))
        (map (lambda (c) (apply Tr c)) (cdr cells))))
(define (SemTable . group*)
  (apply Table #:attr* '((style "margin: auto; border-collapse: collapse; border: 1px solid black"))
         (Tr #:attr* '((style "border-bottom: 2px solid black"))
             (Td #:attr* '((style "text-align: right; border-right: 1px solid black; padding: 2px 8px")) "规则")
             (Td #:attr* '((style "padding: 2px 8px")) "句法")
             (Td "")
             (Td #:attr* '((style "padding: 2px 8px")) "语义"))
         (apply append group*)))
;categories and monads
(define $Cs $C:script)
(define $Ds $D:script)
(define $As $A:script)
(define $Ms $M:script)
(define $Ts $T:script)
(define $Fs $F:script)
(define $Ps $P:script)
(define $Cs_T (_ $Cs $T))
(define $Ts_C (_ $Ts $Cs))
(define $FT (app $Fs $Ts))
(define $FT_C (app $Fs $Ts_C))
(define (TT . x*) (apply : $T x*))
(define (T2 . x*) (apply : $T^2 x*))
(define $TA (TT $A))
(define $TB (TT $B))
(define $TC (TT $C))
(define $TD (TT $D))
(define $ast (Mo "*"))
(define (St x) (^ x $ast))
(define $hole (Mi "_"))
(define $hole* (St $hole))
(define $KT (tu0 $T $eta $hole*))
(define $tst (Up "t"))
(define $Mon (tu0 $T $eta $mu))
(define $SMon (tu0 $T $eta $mu $tst))
(define (Eta x) (_ $eta x))
(define (Mu x) (_ $mu x))
(define $id (Up "id"))
(define (Id x) (_ $id x))
(define $Obj (app (Up "Obj") $Cs))
(define-infix*
  (&sc $\;)
  (&vdash $vdash)
  (&rharu (Mo "&rharu;"))
  (&natto (Mover $-> (Mo "&centerdot;")))
  (&conc (Mo "&lowast;")))
(define $rharu (Mo "&rharu;"))
(define (Arr f A B) (: f $: (&-> A B)))
(define (PArr f A B) (: f $: (&rharu A B)))
(define (Hom C . x*) (apply appl C x*))
(define $Id_C (_ (Up "Id") $Cs))
(define $natto (Mover $-> (Mo "&centerdot;")))
(define $natcong (Mover $cong (Mo "&centerdot;")))
(define $conc (Mo "&lowast;"))
(define $Abar (^^ $A (Mo "&macr;")))
(define $A_bot (_ $A $bottom))
(define $B_bot (_ $B $bottom))
(define $Pfin (_ $Ps (It "fin")))
(define (Mapsto f) (^^ $\|-> f))
(define (MapRule . x*) (apply &rule x*))
(define (Tt . x*) (_ $tst (apply &cm x*)))
(define (Pair . x*) (ang0 (apply &cm x*)))
(define (Hat x) (^^ x (Mo "^")))
(define $Ch (Hat $Cs))
(define $Dh (Hat $Ds))
(define $Th (Hat $T))
(define $etah (Hat $eta))
(define $muh (Hat $mu))
(define $tth (Hat $tst))
(define $Sh (Hat $S))
(define $Yo (Up "Y"))
(define (Yo x) (: $Yo x))
(define $Cat (Bf "Cat"))
(define $CAT (Bf "CAT"))
(define $Set (Bf "Set"))
(define (Op x) (^ x (It "op")))
(define $Colim (Up "Colim"))
(define $approx (Mo "&asymp;"))
(define $deg (Mo "&#8728;"))
(define $box (Mi "&#9633;"))
(define $dia (Mi "&#9671;"))
(define $iff $<==>)
(define $exist! (: $exist $!))
(define $defeq (^^ $equiv (Mo "&Delta;" #:attr* '((mathsize "60%")))))
;terms
(define $klet (Mi "let"))
(define $kin (Mi "in"))
(define (Let x e1 e2) (: $klet $sp x $lArr e1 $sp $kin $sp e2))
(define (LetT x e1 e2) (: (_ $klet $T) $sp x $lArr e1 $sp $kin $sp e2))
(define (LetE p e1 e2) (: $klet $sp p $= e1 $sp $kin $sp e2))
(define (Br0 e) (bra0 e))
(define (BrT e) (_ (bra0 e) $T))
(define (Sem . x*)
  (: (Mo "&#10214;" #:attr* '((lspace "0") (rspace "0"))) (apply : x*)
     (Mo "&#10215;" #:attr* '((lspace "0") (rspace "0")))))
(define (Ty e t) (: e $: t))
(define $ml (It "ml"))
(define $pl (It "pl"))
(define $vdml (_ $vdash $ml))
(define $vdpl (_ $vdash $pl))
(define $type (Mtext "&nbsp;type"))
(define (Eq t a b) (: a (_ $= t) b))
(define (Eqv t a b) (: a (_ $equiv t) b))
(define (Ex e t) (: e (_ $darr t)))
(define (Subst e x phi) (: (bra0 (: e $/ x)) phi))
(define (Lam x t . e*) (: $lambda x $: t $. (apply : e*)))
(define (Lam* x . e*) (: $lambda x $. (apply : e*)))
(define $Th0 (It "Th"))
(define $Ax (It "Ax"))
(define $lam_c (_ $lambda (Up "c")))
(define $lam_v (_ $lambda (Up "v")))
(define $lam_p (_ $lambda (Up "p")))
(define $ML_T (_ (Up "ML") $T))
(define $lML_T (: $lambda $ML_T))
(define $HML_T (_ (Up "HML") $T))
(define $PL (Up "PL"))
(define $lcPL (: $lam_c $PL))
;base types and symbols of monadic logic
(define $rA (Up "A"))
(define $rA_1 (_ $rA $1))
(define $rA_2 (_ $rA $2))
(define $rA_3 (_ $rA $3))
(define $rf (Up "f"))
(define $cmdp (Up "p"))
(define (Rf e) (app $rf e))
(define (Cmd e) (app $cmdp e))
(define $x:A (Ty $x $rA))
(define $x:A_1 (Ty $x $rA_1))
(define $x:A_2 (Ty $x $rA_2))
(define $x:tau (Ty $x $tau))
(define $Ttau (TT $tau))
(define $Ttau_1 (TT $tau_1))
(define $Ttau_2 (TT $tau_2))
(define $Ttau_3 (TT $tau_3))
(define $Ttau^ (TT $tau^))
(define $e_1^ (&prime $e_1))
(define $e_2^ (&prime $e_2))
(define (rr x) (_ $r x))
(define (Alpha . x*) (_ $alpha (apply &cm x*)))
(define (Pi i . x*) (_^ $pi i (apply &cm x*)))
(define (Bang x) (_ $! x))
(define $psi~ (^^ $psi (Mo "~")))
(define $gamma* (: $mu $gamma $.))
(define $Bool (It "Bool"))
(define $lookup (It "lookup"))
(define $update (It "update"))
(define $kif (It "if"))
(define $while (It "while"))
(define $new (It "new"))
(define $read (It "read"))
(define $write (It "write"))
(define $may (It "may"))
(define $DV (Up "DV"))
(define (Lbl . x*) (apply Txt "(" (append x* (list ")"))))
(define (Jd vd ctx . body) (: ctx vd (apply : body)))
(define (Ax j) (~ #:attr* '((displaystyle "true")) (Mrow) j))
(define (Cls . x*) (_ (bra0 (apply : x*)) $Ts))
(define (Nm . x*) (apply Txt x*))
(define (Dot a b) (: a (Mtext ".") b))
(define $Hole (bra0 $hole))
(define $x^:tau_1 (Ty $x^ $tau_1))
(define $x_1:tau_1 (Ty $x_1 $tau_1))
(define $x_2:tau_2 (Ty $x_2 $tau_2))
(define $x:tau_1 (Ty $x $tau_1))
(define (Why . x*) (apply Txt "由" x*))
(define (Ctx . x*) (apply &cm x*))
(define $prodA (&c* $A_1 $..h $A_n))
(define $A_n+1 (_ $A (&+ $n $1)))
(define $A1..An (&cm $A_1 $..h $A_n))
(define $A1..An+1 (&cm $A_1 $..h $A_n+1))
(define $Gx1 (Ctx Γ $x_1:tau_1))
(define $Gx2 (Ctx Γ $x_2:tau_2))
(define $Gx (Ctx Γ $x:tau_1))
(define $tau1xtau2 (&c* $tau_1 $tau_2))
(define (Proj i e) (app (_ $pi i) e))
(define $xs:taus (Ctx $x_1:tau_1 $..h (Ty $x_n $tau_n)))
(define $Star (Mo "*" #:attr* '((lspace "0") (rspace "0"))))
(define (Proof-steps . row*)
  (apply Tab #:attr* '((columnspacing "3em")) "left right" row*))
;diagrams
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
(define (:math x y #:w [w 60] #:h [h 30] . x*)
  `(foreignObject ((x ,(n2s (- x (/ w 2))))
                   (y ,(n2s (- y (/ h 2))))
                   (width ,(n2s w))
                   (height ,(n2s h)))
                  (div ((style "display: flex; align-items: center; height: 100%; white-space: nowrap; justify-content: center"))
                       . ,x*)))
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
(define ((E from to label #:side [side -1] #:d [d 13] #:pos [pos 1/2] #:lw [lw 90] #:tail? [tail? #f]) tbl)
  (define a (hash-ref tbl from))
  (define b (hash-ref tbl to))
  (define p (pt (node-x a) (node-y a)))
  (define q (pt (node-x b) (node-y b)))
  (define u (vec-normalize (pt- q p)))
  (define n (vec (- (vec-y u)) (vec-x u)))
  (define start (pt+ p (vec* (box-gap a u) u)))
  (define end (pt+ q (vec* (- (box-gap b u)) u)))
  (define mid (pt-lerp start end pos))
  (define lp (pt+ mid (vec* (* side d) n)))
  (G (:arrow start end)
     (if tail?
         (:line (pt+ start (vec* 5 n)) (pt+ start (vec* -5 n)))
         (G))
     (if label
         (:math (pt-x lp) (pt-y lp) #:w lw #:h 24 label)
         (G))))
(define (CD w h node-alist . edge*)
  (define tbl (make-hash node-alist))
  (apply diagram w h
         (append
          (for/list ((kv (in-list node-alist)))
            (define nd (cdr kv))
            (:math (node-x nd) (node-y nd) #:w (+ 20 (node-w nd)) #:h (node-h nd) (node-content nd)))
          (map (lambda (e) (e tbl)) edge*))))
(define (sm . x*) (Mstyle #:attr* '((scriptlevel "1")) (apply : x*)))
(define monad.svg
  (CD 620 200
      `((t3 . ,(N 60 30 (: (^ $T $3) $A)))
        (t2a . ,(N 230 30 (T2 $A)))
        (t2b . ,(N 60 170 (T2 $A)))
        (ta . ,(N 230 170 $TA))
        (l . ,(N 360 30 $TA))
        (m . ,(N 480 30 (T2 $A)))
        (r . ,(N 600 30 $TA))
        (b . ,(N 480 170 $TA)))
      (E 't3 't2a (sm (Mu $TA)))
      (E 't3 't2b (sm (: $T (Mu $A))) #:side 1 #:d 24)
      (E 't2a 'ta (sm (Mu $A)) #:side -1 #:d 18)
      (E 't2b 'ta (sm (Mu $A)) #:side 1)
      (E 'l 'm (sm (Eta $TA)))
      (E 'r 'm (sm (: $T (Eta $A))) #:side 1)
      (E 'm 'b (sm (Mu $A)) #:side -1 #:d 14)
      (E 'l 'b (sm (Id $TA)) #:side 1 #:d 18 #:pos 0.5)
      (E 'r 'b (sm (Id $TA)) #:side -1 #:d 18 #:pos 0.5)))
(define strong1.svg
  (CD 300 170
      `((ta . ,(N 80 25 $TA))
        (s . ,(N 80 145 (&c* $1 $TA) #:w 60))
        (t . ,(N 240 145 (TT (@ (&c* $1 $A))) #:w 70)))
      (E 's 'ta (sm (rr $TA)) #:side -1 #:d 20)
      (E 's 't (sm (Tt $1 $A)))
      (E 't 'ta (sm (: $T (rr $A))) #:side 1 #:d 18)))
(define strong2.svg
  (CD 700 170
      `((a . ,(N 90 30 (&c* (@ (&c* $A $B)) $TC) #:w 100))
        (b . ,(N 370 30 (TT (@ (&c* (@ (&c* $A $B)) $C))) #:w 110))
        (c . ,(N 90 140 (&c* $A (@ (&c* $B $TC))) #:w 100))
        (d . ,(N 370 140 (&c* $A (TT (@ (&c* $B $C)))) #:w 100))
        (e . ,(N 610 140 (TT (@ (&c* $A (@ (&c* $B $C))))) #:w 110)))
      (E 'a 'b (sm (Tt (&c* $A $B) $C)))
      (E 'a 'c (sm (Alpha $A $B $TC)) #:side 1 #:d 34)
      (E 'c 'd (sm (&c* (Id $A) (Tt $B $C))))
      (E 'd 'e (sm (Tt $A (&c* $B $C))))
      (E 'b 'e (sm (: $T (Alpha $A $B $C))) #:side -1 #:d 24)))
(define strong3.svg
  (CD 560 290
      `((ab . ,(N 110 25 (&c* $A $B) #:w 50))
        (atb . ,(N 110 145 (&c* $A $TB) #:w 60))
        (tab . ,(N 330 145 (TT (@ (&c* $A $B))) #:w 70))
        (at2b . ,(N 110 265 (&c* $A (T2 $B)) #:w 60))
        (tatb . ,(N 300 265 (TT (@ (&c* $A $TB))) #:w 80))
        (t2ab . ,(N 480 265 (T2 (@ (&c* $A $B))) #:w 70)))
      (E 'ab 'atb (sm (&c* (Id $A) (Eta $B))) #:side 1 #:d 34)
      (E 'ab 'tab (sm (Eta (&c* $A $B))) #:side -1 #:d 22)
      (E 'atb 'tab (sm (Tt $A $B)))
      (E 'at2b 'atb (sm (&c* (Id $A) (Mu $B))) #:side -1 #:d 34)
      (E 'at2b 'tatb (sm (Tt $A $TB)))
      (E 'tatb 't2ab (sm (: $T (Tt $A $B))))
      (E 't2ab 'tab (sm (Mu (&c* $A $B))) #:side 1 #:d 26)))
(define uniqueness.svg
  (CD 520 300
      `((one . ,(N 40 30 $1 #:w 14))
        (atb . ,(N 220 30 (&c* $A $TB) #:w 60))
        (tab . ,(N 420 30 (TT (@ (&c* $A $B))) #:w 70))
        (otb . ,(N 220 150 (&c* $1 $TB) #:w 60))
        (tob . ,(N 420 150 (TT (@ (&c* $1 $B))) #:w 70))
        (tb . ,(N 420 270 $TB)))
      (E 'one 'atb (sm (Pair $a $b)))
      (E 'atb 'tab (sm (Tt $A $B)))
      (E 'one 'otb (sm (Pair (Id $1) $b)) #:side -1 #:d 26)
      (E 'otb 'atb (sm (&c* $a (Id $TB))) #:side -1 #:d 30)
      (E 'otb 'tob (sm (Tt $1 $B)))
      (E 'tob 'tab (sm (: $T (@ (&c* $a (Id $B))))) #:side -1 #:d 40)
      (E 'otb 'tb (sm (rr $TB)) #:side -1 #:d 16)
      (E 'tob 'tb (sm (: $T (rr $B))) #:side -1 #:d 20)))
(define modal.svg
  (CD 360 180
      `((t2 . ,(N 50 30 (T2 Ω)))
        (to . ,(N 200 30 (TT Ω)))
        (o . ,(N 330 30 Ω #:w 20))
        (tob . ,(N 50 150 (TT Ω)))
        (ob . ,(N 200 150 Ω #:w 20)))
      (E 't2 'to (sm (Mu Ω)))
      (E 'o 'to (sm (Eta Ω)) #:side 1)
      (E 't2 'tob (sm (: $T $gamma)) #:side 1 #:d 18)
      (E 'to 'ob (sm $gamma) #:side -1 #:d 12)
      (E 'o 'ob (sm (Id Ω)) #:side -1 #:d 18)
      (E 'tob 'ob (sm $gamma) #:side 1)))
(define yoneda.svg
  (CD 220 170
      `((c1 . ,(N 40 25 $Cs #:w 16))
        (c2 . ,(N 180 25 $Cs #:w 16))
        (h1 . ,(N 40 145 $Ch #:w 16))
        (h2 . ,(N 180 145 $Ch #:w 16)))
      (E 'c1 'c2 (sm $T))
      (E 'c1 'h1 (sm $Yo) #:side 1)
      (E 'c2 'h2 (sm $Yo) #:side -1)
      (E 'h1 'h2 (sm $Th) #:side 1)))
(define products.svg
  (CD 340 170
      `((one . ,(N 30 25 $1 #:w 14))
        (c . ,(N 170 25 $Cs #:w 16))
        (cc . ,(N 300 25 (&c* $Cs $Cs) #:w 50))
        (h . ,(N 170 145 $Ch #:w 16))
        (hh . ,(N 300 145 (&c* $Ch $Ch) #:w 50)))
      (E 'one 'c (sm $1))
      (E 'cc 'c (sm $c*) #:side 1)
      (E 'c 'h (sm $Yo) #:side 1)
      (E 'cc 'hh (sm (&c* $Yo $Yo)) #:side -1 #:d 20)
      (E 'one 'h (sm $1) #:side 1)
      (E 'hh 'h (sm $c*) #:side -1)))
(define lifting.svg
  (CD 520 180
      `((a . ,(N 90 30 (Hom $Ch $F (&sc (Op $T) (: $Th $F))) #:w 130))
        (b . ,(N 420 30 (Hom $Dh (: $Th $F) (: $Th $F)) #:w 110))
        (c . ,(N 90 150 (Hom $Ch $F (&sc (Op $S) (: $Th $F))) #:w 130))
        (d . ,(N 420 150 (Hom $Dh (: $Sh $F) (: $Th $F)) #:w 110)))
      (E 'b 'a (sm (Mo "~")) #:side 1 #:tail? #t)
      (E 'a 'c (sm (Hom $Ch $F (&sc (Op $sigma) (: $Th $F)))) #:side -1 #:d 60 #:lw 110 #:tail? #t)
      (E 'c 'd (sm (Mo "~")) #:tail? #t)))
(define lifting-strength.svg
  (CD 420 180
      `((a . ,(N 80 30 (&c* (Yo $i) (: $Th (@ (Yo $j)))) #:w 90))
        (b . ,(N 330 30 (: $Th (@ (&c* (Yo $i) (Yo $j)))) #:w 90))
        (c . ,(N 80 150 (&c* $F (: $Th (@ $G))) #:w 80))
        (d . ,(N 330 150 (: $Th (@ (&c* $F $G))) #:w 80)))
      (E 'a 'b (sm (app $Yo (Tt $i $j))))
      (E 'a 'c (sm (&c* $f (: $Th $g))) #:side 1 #:d 30)
      (E 'b 'd (sm (: $Th (@ (&c* $f $g)))) #:side -1 #:d 34)
      (E 'c 'd (sm (_ $tth (&cm $F $G))) #:side 1)))
(define (thunk:notions_of_computation.html)
  (parameterize ([parameter:format-num format-num])
  (TnTmPrelude
   #:title "计算的概念与单子"
   #:css "styles.css"
   (H1. "计算的概念与单子")
   (P "Eugenio Moggi. 原文标题为" (Q "Notions of computation and monads")
      ", 发表于Information and Computation, 93(1) (1991年).")
   (P "{原注: 研究部分地受到EEC联合协作合同 # ST2J-0374-C(EDB) 的资助.}")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("notion of computation" "计算概念")
     ("monad / strong monad / computational monad" "单子 / 强单子 / 计算单子")
     ("Kleisli triple / Kleisli category" "Kleisli三元组 / Kleisli范畴")
     ("tensorial strength / strength" "张量强度 / 强度")
     ("mono requirement / equalising requirement" "单态要求 / 等化要求")
     ("many sorted (monadic) equational logic" "多种类(一元)等式逻辑")
     ("metalanguage / simple metalanguage" "元语言 / 简单元语言")
     ("existence predicate / existence assertion" "存在谓词 / 存在断言")
     ("equivalence assertion" "等价断言")
     ("consequence relation" "后承关系")
     ("intended model / possible model" "预期模型 / 可能模型")
     ("operational equivalence" "操作等价")
     ("canonical interpretation" "典范解释")
     ("raw program" "原始程序")
     ("dominion / lifting" "支配域 / 提升")
     ("partial cartesian closed category (pccc)" "部分笛卡尔闭范畴")
     ("p-exponential / T-exponential" "p-指数对象 / T-指数对象")
     ("conservative extension" "保守扩张")
     ("topos / presheaf" "topos / 预层")
     ("subobject classifier / power object" "子对象分类子 / 幂对象")
     ("natural number object" "自然数对象")
     ("enriched / indexed category" "充实 / 索引范畴")
     ("display map" "显示映射")
     ("comma category / left Kan extension" "逗号范畴 / 左Kan扩张")
     ("cocomplete" "余完备")
     ("on the nose" "严格地")
     ("T-modal operator" "T-模态算子")
     ("calling mechanism / call-by-need" "调用机制 / 按需调用")
     ("monad-constructor" "单子构造子")
     ("phase distinction" "阶段区分"))
    'align "center")
   (H2 "摘要")
   (P $lambda "演算被认为是研究编程语言的一种有用的数学工具, 因为程序可以"
      (Em "等同") "于" $lambda "项. 然而, 如果再进一步, 用" (: $beta $eta)
      "转换来证明程序的等价性, 那就引入了一种粗糙的简化 (程序被等同于从"
      (Em "值") "到" (Em "值") "的全函数), 这可能危及理论结果的适用性. "
      "在本文中, 我们引入一些基于" (Em "计算") "的范畴语义的演算, "
      "它们为证明程序的等价性提供了一个正确的基础, 适用于范围广泛的"
      (Em "计算概念") ".")
   (H2 "引论")
   (P "本文关于推理程序的逻辑, 特别是证明程序等价性的逻辑. "
      "遵循理论计算机科学中一个稳固的传统, 我们把程序等同于闭" $lambda
      "项, 其中可能含有额外的常量, 对应于所考虑的编程语言的某些特性. "
      "证明程序的等价性有三种基于语义的方法:")
   (Ul (Li (B "操作") "方法从一个" (B "操作语义") "出发, 例如一个偏函数, "
           "它把每个程序 (即闭项) 映射到其结果值 (如果有的话), 这在开项上诱导出一个称为"
           (B "操作等价") "的同余关系 (参见例如" (Cites "Plo75") "). "
           "于是问题就是要证明两个项是操作等价的.")
       (Li (B "指称") "方法在一个数学结构, 即" (B "预期模型")
           "中给出(编程)语言的一个解释. 于是问题就是要证明两个项在预期模型中指称同一个对象.")
       (Li (B "逻辑") "方法为(编程)语言给出一类" (B "可能模型")
           ". 于是问题就是要证明两个项在所有可能模型中都指称同一个对象."))
   (P "操作方法和指称方法都只给出一个理论: 分别是操作等价" $approx
      "或在预期模型中有效的公式的集合" $Th0 ". 另一方面, 逻辑方法给出一个后承关系"
      $vdash ", 即" (&vdash $Ax $A) "当且仅当公式" $A "在公式集合" $Ax
      "的所有模型中为真, 它能以一种相当" (Em "一致") "的方式处理不同的编程语言 "
      "(例如函数式的, 命令式的, 非确定性的), 只需改变公理集合" $Ax
      ", 并且可能用新的常量扩展语言. 此外, 关系" $vdash
      "往往是半可判定的, 所以有可能为它给出一个可靠且完全的形式系统, 而" $Th0 "和"
      $approx "只在过度简化的情形下才是半可判定的.")
   (P "我们不把" (: $beta $eta) "转换的理论作为证明程序等价性的出发点, "
      "它把一个类型为" (&-> $A $B) "的程序 (过程) 的指称等同于一个从" $A "到" $B
      "的全函数, 因为这种等同完全抹去了真实程序可能表现出的不终止, 非确定性或副作用这样的行为. "
      "相反, 我们这样进行:")
   (Ol (Li "我们把范畴论当作一般的函数理论, 并在其上发展一种基于单子的"
           (B "计算的范畴语义") ".")
       (Li "我们考虑与计算的范畴语义相匹配的简单形式系统.")
       (Li "我们逐步扩展范畴语义和形式系统, 以便解释更丰富的语言, 特别是"
           $lambda "演算.")
       (Li "我们证明不失一般性, 可以只考虑topos (上的单子), 并利用这一事实建立保守扩张的结果."))
   (P "上面概述的方法论受到了" (Cites "Sco80")
      " {原注: " (Q "我试图弄清楚" $lambda "演算" (Em "应该")
      "从何而来, 而笛卡尔闭范畴的概念是一个发展较晚的概念 (Eilenberg &amp; Kelly (1966)) 这一事实, "
      "与论证无关: 我将在下一节中试着用我自己的话解释为什么我们应该" (Em "首先")
      "关注它") ".} 的启发, " (Cites "Ros86" "Mog86") "中沿用了它, 得到了"
      $lam_p "演算. " (Q "范畴论在逻辑上先于" $lambda "演算")
      "的观点促使我们首先考虑计算的范畴语义, 而不是直接修改" (: $beta $eta)
      "转换的规则来得到一个" (Em "正确") "的演算.")
   (H3 "相关工作")
   (P "寻找相对于操作等价" (Em "正确") "的" $lambda "演算的操作方法, 最早由"
      (Cites "Plo75") "针对按值调用和按名调用的操作等价提出. 这一方法后来按照类似的方法论得到了扩展, "
      "以考虑计算的其他特性, 如非确定性 (参见" (Cites "Sha84") "), 副作用和延续 (参见"
      (Cites "FFKD86" "FF89") "). 仅基于操作上的考虑的演算, 如" $lam_v
      "演算, 相对于操作语义是可靠且完全的, 即根据操作语义, 一个程序" $M
      "有值当且仅当在演算中它可证明地等价于一个值 (不一定是同一个), 但是它们对于证明程序的等价性来说太弱了.")
   (P "先前关于证明带副作用的程序等价性的公理系统的工作, 已经表明了" (Em "let")
      "构造子的重要性 (参见" (Cites "Mas88" "MT89a" "MT89b") "). 在计算lambda演算的框架中, "
      (Em "let") "的重要性变得更加明显.")
   (P "指称方法可能会提示一些重要的原理, 例如不动点归纳 (参见" (Cites "Sco69" "GMW79")
      "), 它们只有在发展了基于数学结构而非项模型的语义之后才能被发现, "
      "但是它并不给出清楚的准则, 来从模型满足的性质中挑出一般的原理. "
      "此外, 指称语义的核心理论, 即Domain理论 (参见" (Cites "GS89" "Mos89")
      "), 一直专注于为类型和函数的递归定义给出语义的数学结构 (参见" (Cites "SP82")
      "), 而其他可能有助于更好地理解编程语言的结构却被忽视了. 本文识别出了这样的结构之一, 即"
      (Em "单子") ", 不过很可能还有别的结构正等待着被发现.")
   (P "本文给出的计算的范畴语义深受以下工作的影响: 基于cpo (可能没有底元) 和偏连续函数的范畴对指称语义的重新表述 (参见"
      (Cites "Plo85") "), 以及" (Cites "Ros86" "Mog86")
      "中关于偏态射范畴的工作. 我们的工作把部分性的范畴解释推广到了其他计算概念, 事实上"
      (Em "部分笛卡尔闭范畴") "原来是" (Em (: $lam_c "模型")) "的一种特殊情形 (见"
      (Ref "def:lc-model") ").")
   (P (Cites "CS87" "CS88") "中提出了一种处理偏函数和计算的类型论方法, 它引入一个类型构造子"
      $Abar ", 其直觉含义是类型为" $A "的" (Em "计算")
      "的集合. 我们的范畴语义基于类似的想法. 然而, Constable和Smith没有充分刻画计算的一般公理 "
      "(而我们做到了), 因为他们的模型概念基于一个无类型的偏应用结构, 只能解释偏计算.")
   (H2. "计算的范畴语义" #:id "sec:categorical")
   (P "下面的范畴语义背后的基本想法是, 为了在一个范畴" $Cs
      "中解释一个编程语言, 我们区分(类型" $A "的)值的对象" $A "和(类型" $A
      "的)计算的对象" $TA ", 并把(类型" $A "的)程序的指称取为" $TA "的"
      (Em "元素") ". 具体来说, 我们把类型" $A "等同于(类型" $A
      "的)值的对象, 并通过对" $A "应用一个一元类型构造子" $T "得到(类型" $A
      "的)计算的对象. 我们称" $T "为一个" (Em "计算概念")
      ", 因为它从计算可能产生的值的类型中抽象了出来. 对应于不同的计算概念, " $TA
      "有许多选择.")
   ((Example #:id "ex:notions")
    "我们在集合范畴中给出几个计算概念."
    (Ul (Li (B "部分性") " " (&= $TA $A_bot) " (即" (&+ $A (cur0 $bottom))
            "), 其中" $bottom "是" (Em "发散的计算"))
        (Li (B "非确定性") " " (&= $TA (app $Pfin $A)))
        (Li (B "副作用") " " (&= $TA (^ (@ (&c* $A $S)) $S)) ", 其中" $S
            "是状态的集合, 例如存储的集合" (^ $U $L) "或者输入/输出序列的集合" (^ $U $ast))
        (Li (B "异常") " " (&= $TA (@ (&+ $A $E))) ", 其中" $E "是异常的集合")
        (Li (B "延续") " " (&= $TA (^ $R (@ (^ $R $A)))) ", 其中" $R "是结果的集合")
        (Li (B "交互式输入") " " (&= $TA (@ (: $gamma* (&+ $A (^ $gamma $U)))))
            ", 其中" $U "是字符的集合." (Br)
            "更明确地说, " $TA "是有穷分支, 叶子以" $A "标记的" $U "分叉树的集合")
        (Li (B "交互式输出") " " (&= $TA (@ (: $gamma* (&+ $A (@ (&c* $U $gamma)))))) "." (Br)
            "更明确地说, " $TA "是 (同构于) " (&c* (^ $U $ast) $A) ".")))
   (P "基于各种编程语言的指称语义, 还可以 (在cpo的范畴中) 给出更多的例子 (参见"
      (Cites "Sch86" "GS89" "Mos89") ").")
   (P "我们不专注于某个具体的" $T ", 而是想找到所有计算概念共有的一般性质, "
      "因此我们只施加唯一的要求: " (Em "程序") "应当构成一个范畴. "
      "本章的目的是通过一系列非形式化的论证使读者相信, 这样的要求相当于说" $T
      "是一个Kleisli三元组" $KT "的一部分, 并且程序的范畴就是这样一个三元组的Kleisli范畴.")
   ((Definition #:id "def:kleisli")
    (B "(" (Cites "Man76") ")") " 范畴" $Cs "上的一个" (B "Kleisli三元组")
    "是一个三元组" $KT ", 其中" (: $T $: (&-> $Obj $Obj)) ", 对于" (&in $A $Obj) "有"
    (Arr (Eta $A) $A $TA) ", 对于" (Arr $f $A $TB) "有" (Arr (St $f) $TA $TB)
    ", 并且以下等式成立:"
    (Ul (Li (&= (_^ $eta $A $ast) (Id $TA)))
        (Li (&= (&sc (Eta $A) (St $f)) $f) ", 对于" (Arr $f $A $TB))
        (Li (&= (&sc (St $f) (St $g)) (St (@ (&sc $f (St $g))))) ", 对于"
            (Arr $f $A $TB) "和" (Arr $g $B $TC) "."))
    "如果对于" (&in $A $Cs) ", " (Eta $A) "是单态射, 那么就说该Kleisli三元组满足"
    (B "单态要求") ".")
   (P "直觉上, " (Eta $A) "是值到计算的" (Em "包含") " (在一些情形下" (Eta $A)
      "确实是单态射), 而" (St $f) "是把一个从值到计算的函数" $f "向一个从计算到计算的函数的"
      (Em "扩展") ", 后者先对一个计算求值, 然后把" $f "应用于结果值. 总结起来就是"
      (MB (Tab "left center left"
               (list (Ty $a $A) (Mapsto (sm (Eta $A))) (Ty (Br0 $a) $TA))))
      (MB (MapRule (: (Ty $a $A) $sp (Mapsto (sm $f)) $sp (Ty (app $f $a) $TB))
                   (: (Ty $c $TA) $sp (Mapsto (sm (St $f))) $sp
                      (Ty (@ (Let $x $c (app $f $x))) $TB)))))
   (P "为了论证Kleisli三元组的公理是合理的, 我们首先必须引入一个范畴" $Cs_T
      ", 其态射对应于程序. 我们类比项的范畴语义来进行, 在那里类型由对象解释, 带有一个类型为"
      $A "的参数 (自由变量) 的类型为" $B "的项由从" $A "到" $B
      "的态射解释. 既然类型为" $B "的程序的指称应当是" $TB "的元素, "
      "那么带有一个类型为" $A "的参数的类型为" $B "的程序就应当由陪域为" $TB
      "的态射解释, 但对于它们的定义域有两种选择, " $A "或者" $TA
      ", 取决于类型为" $A "的参数被等同于类型为" $A "的值还是计算. "
      "我们选择第一种, 因为它蕴含了第二种. 事实上, 类型为" $A "的计算就是类型为" $TA
      "的值. 所以我们取" (Hom $Cs_T $A $B) "为" (Hom $Cs $A $TB)
      ". 剩下的就是定义" $Cs_T "中的复合与恒等 (并证明它们满足范畴的单位律和结合律).")
   ((Definition #:id "def:kleisli-cat")
    "给定" $Cs "上的一个Kleisli三元组" $KT ", " (B "Kleisli范畴") $Cs_T "定义如下:"
    (Ul (Li $Cs_T "的对象就是" $Cs "的对象")
        (Li $Cs_T "中从" $A "到" $B "的态射的集合" (Hom $Cs_T $A $B) "是" (Hom $Cs $A $TB))
        (Li $Cs_T "中" $A "上的恒等是" (Arr (Eta $A) $A $TA))
        (Li $Cs_T "中" (&in $f (Hom $Cs_T $A $B)) "后接" (&in $g (Hom $Cs_T $B $C)) "是"
            (Arr (&sc $f (St $g)) $A $TC) ".")))
   (P "把" (Eta $A) "取作范畴" $Cs_T "中" $A "上的恒等是自然的, 因为它把参数" $x
      "映射到" (Br0 $x) ", 即映射到被视为一个计算的" $x ". 类似地, " $Cs_T
      "中的复合可以借助" (St $f) "的直觉含义给出一个简单的解释, 事实上"
      (MB (MapRule (: (Ty $x $A) $sp (Mapsto (sm $f)) $sp (Ty (app $f $x) $TB))
                   (: (Ty $y $B) $sp (Mapsto (sm $g)) $sp (Ty (app $g $y) $TC))
                   (: (Ty $x $A) $sp (Mapsto (sm (&sc $f (St $g)))) $sp
                      (Ty (@ (Let $y (app $f $x) (app $g $y))) $TC))))
      "即, " $Cs_T "中以" $x "为参数的" $f "后接" $g "是这样的程序: 它先对程序"
      (app $f $x) "求值, 然后把结果值作为参数传给" $g
      ". 此时我们也可以为Kleisli三元组的三条公理给出一个简单的论证, 即它们等价于"
      $Cs_T "的单位律和结合律:"
      (Ul (Li (&= (&sc $f (_^ $eta $B $ast)) $f) ", 对于" (Arr $f $A $TB))
          (Li (&= (&sc (Eta $A) (St $f)) $f) ", 对于" (Arr $f $A $TB))
          (Li (&= (&sc (@ (&sc $f (St $g))) (St $h)) (&sc $f (St (@ (&sc $g (St $h))))))
              ", 对于" (Arr $f $A $TB) ", " (Arr $g $B $TC) "和" (Arr $h $C $TD) ".")))
   ((Example #:id "ex:kleisli")
    "我们逐一考察" (Ref "ex:notions") "中给出的计算概念, 并证明它们确实是适当的Kleisli三元组的一部分."
    (Ul (Li (B "部分性") " " (&= $TA $A_bot) (@ (: $= (&+ $A (cur0 $bottom)))) (Br)
            (Eta $A) "是" $A "到" $A_bot "的包含" (Br)
            "如果" (Arr $f $A $TB) ", 那么" (&= (app (St $f) $bottom) $bottom) "且"
            (&= (app (St $f) $a) (app $f $a)) " (当" (&in $a $A) "时)")
        (Li (B "非确定性") " " (&= $TA (app $Pfin $A)) (Br)
            (Eta $A) "是单元素集映射" (&\|-> $a (cur0 $a)) (Br)
            "如果" (Arr $f $A $TB) "且" (&in $c $TA) ", 那么"
            (&= (app (St $f) $c) (: (_ $cup (&in $x $c)) (app $f $x))))
        (Li (B "副作用") " " (&= $TA (^ (@ (&c* $A $S)) $S)) (Br)
            (Eta $A) "是映射" (&\|-> $a (@ (Lam $s $S (Pair $a $s)))) (Br)
            "如果" (Arr $f $A $TB) "且" (&in $c $TA) ", 那么"
            (&= (app (St $f) $c)
                (Lam $s $S (@ (LetE (Pair $a $s^) (app $c $s) (: (app $f $a) (@ $s^)))))))
        (Li (B "异常") " " (&= $TA (@ (&+ $A $E))) (Br)
            (Eta $A) "是内射映射" (&\|-> $a (app (Up "inl") $a)) (Br)
            "如果" (Arr $f $A $TB) ", 那么" (&= (app (St $f) (app (Up "inr") $e)) $e)
            " (当" (&in $e $E) "时) 且" (&= (app (St $f) (app (Up "inl") $a)) (app $f $a))
            " (当" (&in $a $A) "时)")
        (Li (B "延续") " " (&= $TA (^ $R (@ (^ $R $A)))) (Br)
            (Eta $A) "是映射" (&\|-> $a (@ (Lam $k (^ $R $A) (app $k $a)))) (Br)
            "如果" (Arr $f $A $TB) "且" (&in $c $TA) ", 那么"
            (&= (app (St $f) $c)
                (@ (Lam $k (^ $R $B) (app $c (@ (Lam $a $A (: (app $f $a) (@ $k)))))))))
        (Li (B "交互式输入") " " (&= $TA (@ (: $gamma* (&+ $A (^ $gamma $U))))) (Br)
            (Eta $A) "把" $a "映射到只由一片以" $a "标记的叶子构成的树" (Br)
            "如果" (Arr $f $A $TB) "且" (&in $c $TA) ", 那么" (app (St $f) $c)
            "是把" $c "中以" $a "标记的叶子替换为树" (app $f $a) "而得到的树")
        (Li (B "交互式输出") " " (&= $TA (@ (: $gamma* (&+ $A (@ (&c* $U $gamma)))))) (Br)
            (Eta $A) "是映射" (&\|-> $a (Pair $epsilon $a)) (Br)
            "如果" (Arr $f $A $TB) ", 那么"
            (&= (app (St $f) (Pair $s $a)) (Pair (&conc $s $s^) $b)) ", 其中"
            (&= (app $f $a) (Pair $s^ $b)) ", 而" (&conc $s $s^) "是" $s "后接" $s^
            "的连接.")))
   (P "Kleisli三元组只是单子的另一种描述. 尽管前者从计算的角度容易论证其合理性, "
      "后者在范畴论文献中用得更广泛, 并且具有只借助函子和自然变换来定义的优点, "
      "这使得它们更适合抽象的操作.")
   ((Definition #:id "def:monad")
    (B "(" (Cites "Mac71") ")") " 范畴" $Cs "上的一个" (B "单子") "是一个三元组" $Mon
    ", 其中" (Arr $T $Cs $Cs) "是一个函子, " (: $eta $: (&natto $Id_C $T)) "和"
    (: $mu $: (&natto $T^2 $T)) "是自然变换, 并且下面的图交换:"
    monad.svg)
   ((Proposition #:id "prop:kleisli-monad")
    (B "(" (Cites "Man76") ")") " Kleisli三元组与单子之间存在一一对应.")
   ((proof)
    "给定一个Kleisli三元组" $KT ", 对应的单子是" $Mon ", 其中" $T
    "是通过取" (&= (app $T $f) (St (@ (&sc $f (Eta $B))))) " (对于" (Arr $f $A $B)
    ") 把函数" $T "扩展为一个自函子而得到的, 而" (&= (Mu $A) (_^ $id $TA $ast))
    ". 反过来, 给定一个单子" $Mon ", 对应的Kleisli三元组是" $KT ", 其中" $T
    "是函子" $T "在对象上的限制, 而" (&= (St $f) (&sc (@ (: $T $f)) (Mu $B)))
    " (对于" (Arr $f $A $TB) ").")
   ((Remark #:id "rem:dominion")
    "一般来说, 基于一个配备了" (Em "支配域") $Ms " (参见" (Cites "Ros86")
    ") 的范畴" $Cs "的偏映射的范畴语义, 不能被重新表述为借助" $Cs
    "上满足某些附加性质的一个Kleisli三元组的语义, 除非" $Cs "有" (Em "提升")
    ", 即从" $Cs "到偏映射范畴" (appl (Up "P") $Cs $Ms) "的包含函子有一个右伴随"
    (_ $hole $bottom) ", 它由自然同构"
    (MB (: (Hom $Cs $A $B_bot) $natcong (: (appl (Up "P") $Cs $Ms) (tu0 $A $B))))
    "刻画. 当考虑部分笛卡尔闭范畴时, 这种不匹配就消失了.")
   (H2. "单子的简单语言" #:id "sec:simple")
   (P "在本章中, 我们考虑两个由不同目标所驱动的形式系统: 推理编程语言, 以及推理一个固定编程语言中的程序. "
      "当推理编程语言时, 人们有不同的单子 (为简单起见, 我们假定它们在同一个范畴上), "
      "每个编程语言一个, 主要目标是研究它们彼此之间有何关系. 所以很自然地, "
      "要把一个形式系统建立在一个范畴的" (Em "元语言")
      "之上, 并把单子当作一元类型构造子. 当推理程序时, 人们只有一个单子, "
      "因为编程语言是固定的, 主要目标是证明程序的性质. 在这种情况下, 项语言的显然选择就是"
      (Em "编程语言") "本身, 它更自然地在Kleisli范畴中得到解释.")
   ((Remark #:id "rem:metalanguage")
    "我们把元语言视为更基本的. 事实上, 它的模型更一般, 因为它们不必满足单态要求, "
    "而(某个给定编程语言的)程序的解释可以简单地通过翻译到元语言 (的一个适当扩展) 来定义. "
    "应当指出, 单态要求不能在元语言中公理化, 因为我们需要条件等式"
    (&-> (Eq $T (Br0 $x) (Br0 $y)) (&= $x $y))
    ", 而且存在断言不能被翻译成元语言的公式, 因为我们需要存在量化的公式"
    (&equiv (^ (@ (Ex $e $sigma)) $deg)
            (@ (: $exist! $x $: $sigma $. (&= (^ $e $deg) (BrT $x)))))
    ". {原注: 满足" (&= (^ $e $deg) (BrT $x)) "的" $x "的唯一性由单态要求得出.}"
    (P "在" (Ref "sec:pl") "中, 我们将一劳永逸地解释一个简单编程语言的理论与带有满足单态要求的单子的范畴之间的对应. "
       "对于其他编程语言, 我们只给出它们到元语言的一个适当扩展的翻译. "
       "这样一来, 像按值调用与按名调用这样的问题影响的是翻译, 而不是元语言."))
   (P "在范畴逻辑中, 常见的做法是把一个" (Em "理论") $Ts "等同于一个带有附加结构的范畴"
      $FT ", 使得在一个带有附加结构的范畴" $Cs "中" $Ts "的" (Em "模型")
      "与从" $FT "到" $Cs "的保结构函子之间存在一一对应 (参见" (Cites "KR77")
      ") {原注: " (Cites "LS86") "中寻求的是理论与带有附加结构的范畴之间的一种更强的关系, "
      "即理论和翻译的范畴与带有附加结构的小范畴和保结构函子的范畴之间的一个等价. "
      "例如, 在有类型" $lambda "演算的情形, " $lambda "理论与笛卡尔闭范畴之间的这样一个等价要求修改"
      $lambda "理论的定义, 使之不仅允许" $lambda "项之间的等式, 也允许类型表达式之间的等式.}"
      ". 这种等同最初由Lawvere提出, 他还证明了代数理论可以被视为具有有穷积的范畴.")
   (P "在" (Ref "sec:simple-ml") "中, 我们给出一类可以被视为带有单子的范畴的理论, "
      "使得任何带有单子的范畴, 在 (带有单子的范畴的) " (Em "等价")
      "的意义下, 都是这样的理论之一. 这样借助理论的重新表述更适合形式化的操作, "
      "对于不熟悉范畴论的人也更有吸引力. 然而, 对单子有另一种表示还有其他好处. "
      "例如, 句法的自然扩展可能提示范畴结构的扩展, 而这些扩展用别的方式也许不容易引出和论证 "
      "(我们将在" (Ref "sec:extending") "中利用这一点). 在" (Ref "sec:pl")
      "中, 我们采取编程语言的视角, 为一个简单编程语言的 (带有等价断言和存在断言的) "
      "理论与带有满足单态要求 (即对每个" $A ", " (Eta $A) "都是单态射) 的单子的范畴建立一个对应.")
   (P "我们把" (Em "多种类一元等式逻辑")
      "作为出发点, 因为它比多种类等式逻辑更原始, 事实上一元理论等价于没有任何附加结构的范畴.")
   (H3* "多种类一元等式逻辑" #:id "sec:monadic")
   (P "多种类一元等式逻辑的语言和形式系统以一个签名为参数, 签名即一个基本类型" $rA
      "的集合和一元函数符号" (Arr $rf $rA_1 $rA_2) ". 该语言由类型" (: $vdash $rA $type)
      ", 项" (Jd $vdash $x:A_1 (Ty $e $rA_2)) "和等式" (Jd $vdash $x:A_1 (Eq $rA_2 $e_1 $e_2))
      "构成, 它们由以下构成规则定义:"
      (MB (Rules (list $rA (Ax (: $vdash $rA $type)) (Txt $rA " 基本类型"))
                 (Rl "var" "" (: $vdash $rA $type) (Jd $vdash $x:A $x:A))
                 (Rl $rf (Arr $rf $rA_1 $rA_2)
                     (Jd $vdash $x:A (Ty $e_1 $rA_1))
                     (Jd $vdash $x:A (Ty (Rf $e_1) $rA_2)))
                 (Rl "eq" ""
                     (Jd $vdash $x:A_1 (Ty $e_1 $rA_2))
                     (Jd $vdash $x:A_1 (Ty $e_2 $rA_2))
                     (Jd $vdash $x:A_1 (Eq $rA_2 $e_1 $e_2))))))
   ((Table* #:id "tab:monadic-sem")
    "多种类一元等式语言的解释"
    (SemTable
     (SR $rA
         (list "" "" "")
         (list (: $vdash $rA $type) $= (Sem $rA)))
     (SR "var"
         (list (: $vdash $rA $type) $= $c)
         (list (Jd $vdash $x:A $x:A) $= (Id $c)))
     (SR (Arr $rf $rA_1 $rA_2)
         (list (Jd $vdash $x:A (Ty $e_1 $rA_1)) $= $g)
         (list (Jd $vdash $x:A (Ty (Rf $e_1) $rA_2)) $= (&sc $g (Sem $rf))))
     (SR "eq"
         (list (Jd $vdash $x:A_1 (Ty $e_1 $rA_2)) $= $g_1)
         (list (Jd $vdash $x:A_1 (Ty $e_2 $rA_2)) $= $g_2)
         (list (Jd $vdash $x:A_1 (Eq $rA_2 $e_1 $e_2)) $iff (&= $g_1 $g_2)))))
   ((Remark #:id "rem:monadic-terms")
    "(多种类)一元等式逻辑的项恰好有一个自由变量 (即上下文中声明的那个), 它恰好出现一次, "
    "而等式是在具有相同自由变量的项之间的.")
   (P "该语言在一个范畴" $Cs "中的一个解释" (Sem $hole)
      "以签名中符号的一个解释为参数, 并按照以下一般模式, 对(类型,)项和等式的良构性推导归纳地定义 (见"
      (Ref "tab:monadic-sem") "):"
      (Ul (Li "基本类型" $rA "的解释" (Sem $rA) "是" $Cs "的一个对象")
          (Li "一元函数" (Arr $rf $rA_1 $rA_2) "的解释" (Sem $rf) "是" $Cs "中从"
              (Sem $rA_1) "到" (Sem $rA_2) "的一个态射; 项" (Jd $vdash $x:A (Ty $e $rA_2))
              "的解释也类似")
          (Li "断言" (Jd $vdash $x:A $phi) " (在这种情形下只是一个等式) 的解释要么为真要么为假.")))
   ((Remark #:id "rem:subobjects")
    "等式的解释是标准的. 然而, 如果想考虑更复杂的断言, 例如一阶逻辑的公式, "
    "那么它们应当由子对象解释; 特别地, 等式" (: (&= $hole $hole) $: $rA)
    "应当由对角线" (_ Δ (Sem $rA)) "解释.")
   (P "等式集合上的形式后承关系由等价关系的推理规则 ((refl), (simm)和(trans)), "
      "同余性和可代换性 (见" (Ref "tab:monadic-rules") ") 生成. "
      "这个形式后承关系相对于语言在范畴中的解释是" (Em "可靠且完全")
      "的, 即一个等式可以从一个等式公理集合形式地推导出来, 当且仅当满足这些公理的所有解释都满足该等式. "
      "可靠性由推理规则在任何解释中的可容许性得出, 而完全性由以下事实得出: 任何理论" $Ts
      " (即一个对推理规则封闭的等式集合) 都是在范畴" $FT "中的" (Em "典范解释") "所满足的等式的集合, "
      $FT "即被视为一个范畴的" $Ts ".")
   ((Table* #:id "tab:monadic-rules")
    "多种类一元等式逻辑的推理规则"
    (MB (Rules (Rl "refl" ""
                   (Jd $vdash $x:A (Ty $e $rA_1))
                   (Jd $vdash $x:A (Eq $rA_1 $e $e)))
               (Rl "symm" ""
                   (Jd $vdash $x:A (Eq $rA_1 $e_1 $e_2))
                   (Jd $vdash $x:A (Eq $rA_1 $e_2 $e_1)))
               (Rl "trans" ""
                   (Jd $vdash $x:A (Eq $rA_1 $e_1 $e_2))
                   (Jd $vdash $x:A (Eq $rA_1 $e_2 $e_3))
                   (Jd $vdash $x:A (Eq $rA_1 $e_1 $e_3)))
               (Rl "congr" (Arr $rf $rA_1 $rA_2)
                   (Jd $vdash $x:A (Eq $rA_1 $e_1 $e_2))
                   (Jd $vdash $x:A (Eq $rA_2 (Rf $e_1) (Rf $e_2))))
               (Rl "subst" ""
                   (Jd $vdash $x:A (Ty $e $rA_1))
                   (Jd $vdash $x:A_1 $phi)
                   (Jd $vdash $x:A (Subst $e $x $phi))))))
   (P "{译注: 原文表2 (以及表6和表10) 中trans规则的结论写作" (Eq $rA_1 $e_2 $e_3)
      ", 应为笔误, 这里改为" (Eq $rA_1 $e_1 $e_3) ".}")
   ((Definition #:id "def:monadic-cat")
    "给定一个一元等式理论" $Ts ", 范畴" $FT "定义如下:"
    (Ul (Li "对象是(基本)类型" $rA ",")
        (Li "从" $rA_1 "到" $rA_2 "的态射是项相对于理论" $Ts "所诱导的等价关系的等价类"
            (Cls $x:A_1 $vdash (Ty $e $rA_2)) ", 即"
            (MB (: (@ (Jd $vdash $x:A_1 (Ty $e_1 $rA_2))) $equiv
                   (@ (Jd $vdash $x:A_1 (Ty $e_2 $rA_2))) $iff
                   (&in (@ (Jd $vdash $x:A_1 (Eq $rA_2 $e_1 $e_2))) $Ts))))
        (Li "复合就是代换, 即"
            (MB (&= (&sc (Cls $x:A_1 $vdash (Ty $e_1 $rA_2)) (Cls (Ty $x $rA_2) $vdash (Ty $e_2 $rA_3)))
                    (Cls $x:A_1 $vdash (Ty (Subst $e_1 $x $e_2) $rA_3)))))
        (Li $rA "上的恒等是" (Cls $x:A $vdash $x:A) ".")))
   (P "反方向也有一个对应, 即每个 (带有附加结构的) 范畴" $Cs "都可以被视为一个理论" $T_C
      " (即" $Cs "在" $Cs "的语言上的" (Em "理论") "), 使得" $Cs "和" $FT_C
      "作为 (带有附加结构的) 范畴是等价的. 实际上, 在一元等式理论和范畴的情形, " $Cs "和" $FT_C
      "是同构的.")
   (P "接下来我们考虑其他的等式理论. 它们可以按照上面对一元理论所描述的同样方式被视为范畴; "
      "此外, 这些范畴配备了附加结构, 取决于所考虑理论的具体性质.")
   (H3* "简单元语言" #:id "sec:simple-ml")
   (P "我们扩展多种类一元等式逻辑, 以匹配配备了一个单子 (或者等价地, 一个Kleisli三元组) 的范畴. "
      "尽管我们只考虑一个单子, 但同时拥有多个单子在概念上是直接的.")
   (P "第一步是扩展语言. 这可以用若干种方式完成而不影响理论与单子之间的对应, "
      "我们选择一种受Kleisli三元组启发的表示, 更具体地说, 我们引入一个一元类型构造子" $T
      "和两个项构造子, 即" (Ref "sec:categorical") "中非形式地使用过的" $Hole "和let. "
      "签名的定义稍作修改, 因为一元函数符号" (Arr $rf $tau_1 $tau_2)
      "的定义域和陪域可以是任意类型, 而不只是基本类型 (事实上, 在多种类一元逻辑中唯一的类型就是基本类型). "
      "该语言在一个带有Kleisli三元组" $KT "的范畴" $Cs "中的一个解释" (Sem $hole)
      "以签名中符号的一个解释为参数, 并对类型, 项和等式的良构性推导归纳地定义 (见"
      (Ref "tab:ml-sem") "). 最后, 我们向多种类一元逻辑添加适当的推理规则, "
      "以公理化的方式刻画新的类型构造子和项构造子在解释之后的性质 (见" (Ref "tab:ml-rules") ").")
   ((Table* #:id "tab:ml-sem")
    "简单元语言的解释"
    (SemTable
     (SR $rA
         (list "" "" "")
         (list (: $vdml $rA $type) $= (Sem $rA)))
     (SR $T
         (list (: $vdml $tau $type) $= $c)
         (list (: $vdml $Ttau $type) $= (TT $c)))
     (SR "var"
         (list (: $vdml $tau $type) $= $c)
         (list (Jd $vdml $x:tau $x:tau) $= (Id $c)))
     (SR (Arr $rf $tau_1 $tau_2)
         (list (Jd $vdml $x:tau (Ty $e_1 $tau_1)) $= $g)
         (list (Jd $vdml $x:tau (Ty (Rf $e_1) $tau_2)) $= (&sc $g (Sem $rf))))
     (SR (_ $Hole $T)
         (list (Jd $vdml $x:tau (Ty $e $tau^)) $= $g)
         (list (Jd $vdml $x:tau (Ty (BrT $e) $Ttau^)) $= (&sc $g (_ $eta (Sem $tau^)))))
     (SR "let"
         (list (Jd $vdml $x:tau (Ty $e_1 $Ttau_1)) $= $g_1)
         (list (Jd $vdml $x_1:tau_1 (Ty $e_2 $Ttau_2)) $= $g_2)
         (list (Jd $vdml $x:tau (Ty (@ (LetT $x_1 $e_1 $e_2)) $Ttau_2)) $= (&sc $g_1 (St $g_2))))
     (SR "eq"
         (list (Jd $vdml $x:tau_1 (Ty $e_1 $tau_2)) $= $g_1)
         (list (Jd $vdml $x:tau_1 (Ty $e_2 $tau_2)) $= $g_2)
         (list (Jd $vdml $x:tau_1 (Eq $tau_2 $e_1 $e_2)) $iff (&= $g_1 $g_2)))))
   ((Table* #:id "tab:ml-rules")
    "简单元语言的推理规则"
    (MB (Rules (Rl (Dot $Hole $xi) ""
                   (Jd $vdml $x:tau (Eq $tau_1 $e_1 $e_2))
                   (Jd $vdml $x:tau (Eq $Ttau_1 (BrT $e_1) (BrT $e_2))))
               (Rl (Nm "let." $xi) ""
                   (Jd $vdml $x:tau (Eq $Ttau_1 $e_1 $e_2))
                   (Jd $vdml $x^:tau_1 (Eq $Ttau_2 $e_1^ $e_2^))
                   (Jd $vdml $x:tau (Eq $Ttau_2 (@ (LetT $x^ $e_1 $e_1^)) (@ (LetT $x^ $e_2 $e_2^)))))
               (Rl "ass" ""
                   (Jd $vdml $x:tau (Ty $e_1 $Ttau_1))
                   (Jd $vdml $x_1:tau_1 (Ty $e_2 $Ttau_2))
                   (Jd $vdml $x_2:tau_2 (Ty $e_3 $Ttau_3))
                   (Jd $vdml $x:tau (Eq $Ttau_3 (@ (LetT $x_2 (@ (LetT $x_1 $e_1 $e_2)) $e_3))
                                        (@ (LetT $x_1 $e_1 (@ (LetT $x_2 $e_2 $e_3)))))))
               (Rl (Nm "T." $beta) ""
                   (Jd $vdml $x:tau (Ty $e_1 $tau_1))
                   (Jd $vdml $x_1:tau_1 (Ty $e_2 $Ttau_2))
                   (Jd $vdml $x:tau (Eq $Ttau_2 (@ (LetT $x_1 (BrT $e_1) $e_2)) (Subst $e_1 $x_1 $e_2))))
               (Rl (Nm "T." $eta) ""
                   (Jd $vdml $x:tau (Ty $e_1 $Ttau_1))
                   (Jd $vdml $x:tau (Eq $Ttau_1 (@ (LetT $x_1 $e_1 (BrT $x_1))) $e_1))))))
   ((Proposition #:id "prop:ml-kleisli")
    "简单元语言的每个理论" $Ts ", 被视为一个范畴" $FT "时, 都配备了一个Kleisli三元组" $KT ":"
    (Ul (Li (&= (app $T $tau) $Ttau) ",")
        (Li (&= (Eta $tau) (Cls $x:tau $vdml (Ty (BrT $x) $Ttau))) ",")
        (Li (&= (St (@ (Cls $x:tau_1 $vdml (Ty $e $Ttau_2))))
                (Cls (Ty $x^ $Ttau_1) $vdml (Ty (@ (LetT $x $x^ $e)) $Ttau_2))) ".")))
   ((proof)
    "我们必须证明Kleisli三元组的三条公理是有效的. 每条公理的有效性相当于一个等式的可推导性. 例如, "
    (&= (_^ $eta $tau $ast) (Id $Ttau)) "有效, 只要"
    (Jd $vdml (Ty $x^ $Ttau) (Eq $Ttau (@ (LetT $x $x^ (BrT $x))) $x^))
    "可推导, 而它确实由" (Lbl "T." $eta) "得出. 读者可以验证, 对应于公理"
    (&= (&sc (Eta $tau) (St $f)) $f) "和" (&= (&sc (St $f) (St $g)) (St (@ (&sc $f (St $g)))))
    "的等式分别由" (Lbl "T." $beta) "和(ass)得出.")
   (H3* "一个简单的编程语言" #:id "sec:pl")
   (P "在本节中, 我们采取编程语言的视角, 引入一个简单的编程语言, 其项由一个单子的Kleisli范畴的态射解释. "
      "与" (Ref "sec:simple-ml") "的元语言不同, 这个编程语言不允许同时考虑多于一个单子.")
   (P "Kleisli范畴中的解释也可以间接地通过翻译到" (Ref "sec:simple-ml")
      "的简单元语言来给出, 这个翻译把类型为" $tau "的" (Em "程序") "映射为类型为" $Ttau "的"
      (Em "项") ". 如果我们试图在简单编程语言的" (Em "等式理论")
      "与带有一个单子的范畴之间建立一个对应 (就像对元语言所做的那样), 就会遇到问题, "
      "因为 (一般来说) 无法从" $Cs_T "复原出" $Cs ". 我们转而建立的是带有" (Em "等价")
      "断言和" (Em "存在") "断言的理论与带有一个满足" (Em "单态要求")
      "的单子的范畴之间的对应, 单态要求即对每个对象" $A ", " (Eta $A) "都是单态射 (注意"
      (Eta $TA) "总是单态射, 因为" (&= (&sc (Eta $TA) (Mu $A)) (Id $TA))
      "). 类型为" $A "的计算上的存在谓词的预期外延, 是对于某个类型为" $A "的值" $v
      "形如" (Br0 $v) "的计算的集合, 所以很自然地要求" (Eta $A)
      "是单态射, 并把存在谓词解释为对应于" (Eta $A) "的" (Em "子对象") ".")
   (P "这个简单编程语言以一个签名为参数, 签名即一个基本类型的集合和一元命令符号. "
      "为了强调解释是在" $Cs_T "而不是" $Cs "中进行的, 我们使用一元命令符号"
      (PArr $cmdp $tau_1 $tau_2) " (而不是一元函数符号" (Arr $rf $tau_1 $tau_2) "), 我们把"
      (Jd $vdpl $x:tau_1 (Ty $e $tau_2)) "称为一个程序 (而不是一个项), 并写"
      (Eqv $tau $hole $hole) " (而不是" (Eq $Ttau $hole $hole) ") 表示类型为" $tau
      "的计算的相等. 给定一个带有满足单态要求的Kleisli三元组" $KT "的范畴" $Cs
      ", 该编程语言的一个解释" (Sem $hole)
      "以签名中符号的一个解释为参数, 并对类型, 项和等式的良构性推导归纳地定义 (见"
      (Ref "tab:pl-sem") "), 遵循与多种类一元等式逻辑相同的模式, 只是把" $Cs "换成了"
      $Cs_T ", 即:"
      (Ul (Li "(基本)类型" $tau "的解释" (Sem $tau) "是" $Cs_T "的一个对象, 或者等价地, "
              $Cs "的一个对象")
          (Li "一元命令" (PArr $cmdp $tau_1 $tau_2) "的解释" (Sem $cmdp) "是" $Cs_T "中从"
              (Sem $tau_1) "到" (Sem $tau_2) "的一个态射, 或者等价地, " $Cs "中从"
              (Sem $tau_1) "到" (TT (Sem $tau_2)) "的一个态射; 程序"
              (Jd $vdpl $x:tau_1 (Ty $e $tau_2)) "的解释也类似")
          (Li "等价断言或存在断言的解释是一个真值.")))
   ((Table* #:id "tab:pl-sem")
    "简单编程语言的解释"
    (SemTable
     (SR $rA
         (list "" "" "")
         (list (: $vdpl $rA $type) $= (Sem $rA)))
     (SR $T
         (list (: $vdpl $tau $type) $= $c)
         (list (: $vdpl $Ttau $type) $= (TT $c)))
     (SR "var"
         (list (: $vdpl $tau $type) $= $c)
         (list (Jd $vdpl $x:tau $x:tau) $= (Eta $c)))
     (SR (PArr $cmdp $tau_1 $tau_2)
         (list (Jd $vdpl $x:tau (Ty $e_1 $tau_1)) $= $g)
         (list (Jd $vdpl $x:tau (Ty (Cmd $e_1) $tau_2)) $= (&sc $g (St (Sem $cmdp)))))
     (SR $Hole
         (list (Jd $vdpl $x:tau (Ty $e $tau^)) $= $g)
         (list (Jd $vdpl $x:tau (Ty (Br0 $e) $Ttau^)) $= (&sc $g (_ $eta (TT (Sem $tau^))))))
     (SR $mu
         (list (Jd $vdpl $x:tau (Ty $e $Ttau^)) $= $g)
         (list (Jd $vdpl $x:tau (Ty (app $mu $e) $tau^)) $= (&sc $g (_ $mu (Sem $tau^)))))
     (SR "let"
         (list (Jd $vdpl $x:tau (Ty $e_1 $tau_1)) $= $g_1)
         (list (Jd $vdpl $x_1:tau_1 (Ty $e_2 $tau_2)) $= $g_2)
         (list (Jd $vdpl $x:tau (Ty (@ (Let $x_1 $e_1 $e_2)) $tau_2)) $= (&sc $g_1 (St $g_2))))
     (SR "eq"
         (list (Jd $vdpl $x:tau_1 (Ty $e_1 $tau_2)) $= $g_1)
         (list (Jd $vdpl $x:tau_1 (Ty $e_2 $tau_2)) $= $g_2)
         (list (Jd $vdpl $x:tau_1 (Eqv $tau_2 $e_1 $e_2)) $iff (&= $g_1 $g_2)))
     (SR "ex"
         (list (Jd $vdpl $x:tau_1 (Ty $e $tau_2)) $= $g)
         (list (Jd $vdpl $x:tau_1 (Ex $e $tau_2)) $iff
               (: $exist! $h $: (&-> (Sem $tau_1) (Sem $tau_2)) (Txt "&nbsp;使得&nbsp;")
                  (&= $g (&sc $h (_ $eta (Sem $tau_2)))))))))
   ((Remark #:id "rem:let")
    "let构造子扮演着基本的角色: 在操作上它对应于程序的顺序求值, 在范畴上它对应于Kleisli范畴"
    $Cs_T "中的复合 (而代换对应于" $Cs "中的复合). 在" $lam_v "演算中, "
    (@ (Let $x $e $e^)) "被当作" (: (@ (Lam* $x $e^)) $e)
    "的语法糖. 我们认为这不是正确的做法, 因为它借助只在函数式语言中可用的构造子来解释let构造子 "
    "(即程序的顺序求值). 另一方面, " (@ (Let $x $e $e^)) "不能被当作" (Subst $e $x $e^)
    " (只涉及更原始的代换) 的语法糖, 否则就会把计算坍缩为值."
    (P "存在谓词" (Ex $e "") "受到了部分项/部分元素的逻辑 (参见" (Cites "Fou77" "Sco79" "Mog88")
       ") 的启发; 然而, 二者有重要的区别, 例如"
       (MB (Rules (Rl "strict" (PArr $cmdp $tau_1 $tau_2)
                      (Jd $vdpl $x:tau (Ex (Cmd $e) $tau_2))
                      (Jd $vdpl $x:tau (Ex $e $tau_1)))))
       "对于偏计算是可容许的, 但一般而言并不可容许. 对于某些计算概念, "
       "可能还有其他值得考虑的计算上的谓词, 或者存在谓词本身可能有更专门的含义, 例如:"
       (Ul (Li "一个偏计算存在当且仅当它终止;")
           (Li "一个非确定性计算存在当且仅当它恰好给出一个结果;")
           (Li "一个带副作用的计算存在当且仅当它不改变存储."))))
   ((Table* #:id "tab:general-rules")
    "一般推理规则"
    (MB (Rules (Rl "refl" ""
                   (Jd $vdpl $x:tau (Ty $e $tau_1))
                   (Jd $vdpl $x:tau (Eqv $tau_1 $e $e)))
               (Rl "symm" ""
                   (Jd $vdpl $x:tau (Eqv $tau_1 $e_1 $e_2))
                   (Jd $vdpl $x:tau (Eqv $tau_1 $e_2 $e_1)))
               (Rl "trans" ""
                   (Jd $vdpl $x:tau (Eqv $tau_1 $e_1 $e_2))
                   (Jd $vdpl $x:tau (Eqv $tau_1 $e_2 $e_3))
                   (Jd $vdpl $x:tau (Eqv $tau_1 $e_1 $e_3)))
               (Rl "congr" (PArr $cmdp $tau_1 $tau_2)
                   (Jd $vdpl $x:tau (Eqv $tau_1 $e_1 $e_2))
                   (Jd $vdpl $x:tau (Eqv $tau_2 (Cmd $e_1) (Cmd $e_2))))
               (Rl (Nm "E." $x) ""
                   (: $vdpl $tau $type)
                   (Jd $vdpl $x:tau (Ex $x $tau)))
               (Rl (Nm "E.congr") ""
                   (Jd $vdpl $x:tau (Eqv $tau_1 $e_1 $e_2))
                   (Jd $vdpl $x:tau (Ex $e_1 $tau_1))
                   (Jd $vdpl $x:tau (Ex $e_2 $tau_1)))
               (Rl "subst" ""
                   (Jd $vdpl $x:tau (Ex $e $tau_1))
                   (Jd $vdpl $x:tau_1 $phi)
                   (Jd $vdpl $x:tau (Subst $e $x $phi))))))
   (P "程序可以经由一个翻译" (^ $hole $deg) "翻译成元语言的项, 使得对于每个良构的程序"
      (Jd $vdpl $x:tau_1 (Ty $e $tau_2)) ", 项" (Jd $vdml $x:tau_1 (Ty (^ $e $deg) $Ttau_2))
      "是良构的, 并且" (&= (Sem (Jd $vdpl $x:tau_1 (Ty $e $tau_2)))
                          (Sem (Jd $vdml $x:tau_1 (Ty (^ $e $deg) $Ttau_2))))
      " (这些性质的证明留给读者).")
   ((Definition #:id "def:translation")
    "给定编程语言的一个签名" Σ ", 令" (^ Σ $deg) "为元语言的这样一个签名: "
    "它有相同的基本类型, 并且对于" Σ "中的每个命令" (PArr $cmdp $tau_1 $tau_2)
    "有一个函数" (Arr $cmdp $tau_1 $Ttau_2) ". 从" Σ "上的程序到" (^ Σ $deg)
    "上的项的翻译" (^ $hole $deg) "通过对原始程序归纳来定义:"
    (Ul (Li (: (^ $x $deg) $defeq (BrT $x)))
        (Li (: (^ (@ (Let $x_1 $e_1 $e_2)) $deg) $defeq
               (@ (LetT $x_1 (^ $e_1 $deg) (^ $e_2 $deg)))))
        (Li (: (^ (Cmd $e_1) $deg) $defeq (@ (LetT $x (^ $e_1 $deg) (Cmd $x)))))
        (Li (: (^ (Br0 $e) $deg) $defeq (BrT (^ $e $deg))))
        (Li (: (^ (app $mu $e) $deg) $defeq (@ (LetT $x (^ $e $deg) $x))))))
   (P "推导简单编程语言的等价断言和存在断言的推理规则可以划分如下:"
      (Ul (Li "一般规则 (见" (Ref "tab:general-rules")
              "), 针对指称计算的项, 但其变量取值于值; 这些规则取代了多种类一元等式逻辑的"
              (Ref "tab:monadic-rules") "中的规则")
          (Li "刻画类型构造子和项构造子在编程语言解释之后的性质的规则 (见" (Ref "tab:pl-rules")
              "); 这些规则取代了" (Ref "tab:ml-rules") "中给出的元语言的附加规则.")))
   ((Table* #:id "tab:pl-rules")
    "简单编程语言的推理规则"
    (MB (Rules (Rl (Dot $Hole $xi) ""
                   (Jd $vdpl $x:tau (Eqv $tau_1 $e_1 $e_2))
                   (Jd $vdpl $x:tau (Eqv $Ttau_1 (Br0 $e_1) (Br0 $e_2))))
               (Rl (Nm "E." $Hole) ""
                   (Jd $vdpl $x:tau (Ty $e_1 $tau_1))
                   (Jd $vdpl $x:tau (Ex (Br0 $e_1) $Ttau_1)))
               (Rl (Dot $mu $xi) ""
                   (Jd $vdpl $x:tau (Eqv $Ttau_1 $e_1 $e_2))
                   (Jd $vdpl $x:tau (Eqv $tau_1 (app $mu $e_1) (app $mu $e_2))))
               (Rl (Dot $mu $beta) ""
                   (Jd $vdpl $x:tau (Ty $e_1 $tau_1))
                   (Jd $vdash $x:tau (Eqv $tau_1 (app $mu (Br0 $e_1)) $e_1)))
               (Rl (Dot $mu $eta) ""
                   (Jd $vdpl $x:tau (Ex $e_1 $Ttau_1))
                   (Jd $vdash $x:tau (Eqv $Ttau_1 (Br0 (app $mu $e_1)) $e_1)))
               (Rl (Nm "let." $xi) ""
                   (Jd $vdpl $x:tau (Eqv $tau_1 $e_1 $e_2))
                   (Jd $vdpl $x^:tau_1 (Eqv $tau_2 $e_1^ $e_2^))
                   (Jd $vdpl $x:tau (Eqv $tau_2 (@ (Let $x^ $e_1 $e_1^)) (@ (Let $x^ $e_2 $e_2^)))))
               (Rl "unit" ""
                   (Jd $vdpl $x:tau (Ty $e_1 $tau_1))
                   (Jd $vdpl $x:tau (Eqv $tau_1 (@ (Let $x_1 $e_1 $x_1)) $e_1)))
               (Rl "ass" ""
                   (Jd $vdpl $x:tau (Ty $e_1 $tau_1))
                   (Jd $vdpl $x_1:tau_1 (Ty $e_2 $tau_2))
                   (Jd $vdpl $x_2:tau_2 (Ty $e_3 $tau_3))
                   (Jd $vdpl $x:tau (Eqv $tau_3 (@ (Let $x_2 (@ (Let $x_1 $e_1 $e_2)) $e_3))
                                         (@ (Let $x_1 $e_1 (@ (Let $x_2 $e_2 $e_3)))))))
               (Rl (Nm "let." $beta) ""
                   (Jd $vdpl $x:tau (Ex $e_1 $tau_1))
                   (Jd $vdpl $x_1:tau_1 (Ty $e_2 $tau_2))
                   (Jd $vdpl $x:tau (Eqv $tau_2 (@ (Let $x_1 $e_1 $e_2)) (Subst $e_1 $x_1 $e_2))))
               (Rl (Nm "let.p") (PArr $cmdp $tau_1 $tau_2)
                   (Jd $vdpl $x:tau (Ty $e_1 $tau_1))
                   (Jd $vdpl $x:tau (Eqv $tau_2 (Cmd $e_1) (@ (Let $x_1 $e_1 (Cmd $x_1)))))))))
   (P "{译注: 原文表7中let.p规则的结论写作" (Eqv $tau_1 (Cmd $e_1) (@ (Let $x_1 $e_1 (Cmd $x_1))))
      ", 但" (Cmd $e_1) "的类型是" $tau_2 ", 应为笔误.}")
   (P "简单编程语言的形式后承关系相对于在带有满足单态要求的单子的范畴中的解释的可靠性和完全性, "
      "以通常的方式建立 (见" (Ref "sec:monadic") "). 唯一不同的一步是如何把简单编程语言的一个理论"
      $Ts " (即一个对推理规则封闭的等价断言和存在断言的集合) 视为一个具有所需结构的范畴" $FT ".")
   ((Definition #:id "def:pl-cat")
    "给定简单编程语言的一个理论" $Ts ", 范畴" $FT "定义如下:"
    (Ul (Li "对象是类型" $tau ",")
        (Li "从" $tau_1 "到" $tau_2 "的态射是存在的程序"
            (&in (Jd $vdpl $x:tau_1 (Ex $e $tau_2)) $Ts) "相对于理论" $Ts "所诱导的等价关系的等价类"
            (Cls $x:tau_1 $vdpl (Ty $e $tau_2)) ", 即"
            (MB (: (@ (Jd $vdpl $x:tau_1 (Ty $e_1 $tau_2))) $equiv
                   (@ (Jd $vdpl $x:tau_1 (Ty $e_2 $tau_2))) $iff
                   (&in (@ (Jd $vdpl $x:tau_1 (Eqv $tau_2 $e_1 $e_2))) $Ts))))
        (Li "复合就是代换, 即"
            (MB (&= (&sc (Cls $x:tau_1 $vdpl (Ty $e_1 $tau_2)) (Cls (Ty $x $tau_2) $vdpl (Ty $e_2 $tau_3)))
                    (Cls $x:tau_1 $vdpl (Ty (Subst $e_1 $x $e_2) $tau_3)))))
        (Li $tau "上的恒等是" (Cls $x:tau $vdpl $x:tau) ".")))
   (P "为了使" $FT "中的复合是良定义的, 只考虑存在的程序的等价类是至关重要的, "
      "因为简单编程语言只满足一种受限形式的可代换性.")
   ((Proposition #:id "prop:pl-kleisli")
    "简单编程语言的每个理论" $Ts ", 被视为一个范畴" $FT "时, 都配备了一个满足单态要求的Kleisli三元组" $KT ":"
    (Ul (Li (&= (app $T $tau) $Ttau) ",")
        (Li (&= (Eta $tau) (Cls $x:tau $vdpl (Ty (Br0 $x) $Ttau))) ",")
        (Li (&= (St (@ (Cls $x:tau_1 $vdpl (Ty $e $Ttau_2))))
                (Cls (Ty $x^ $Ttau_1) $vdpl (Ty (Br0 (@ (Let $x (app $mu $x^) (app $mu $e)))) $Ttau_2))) ".")))
   ((proof)
    "我们必须证明Kleisli三元组的三条公理是有效的. 每条公理的有效性相当于一个存在断言和等价断言的可推导性. 例如, "
    (&= (_^ $eta $tau $ast) (Id $Ttau)) "有效, 只要" (Jd $vdpl (Ty $x^ $Ttau) (Ex $x^ $Ttau)) "和"
    (Jd $vdpl (Ty $x^ $Ttau) (Eqv $Ttau (Br0 (@ (Let $x (app $mu $x^) (app $mu (Br0 $x))))) $x^))
    "可推导. 存在断言直接由" (Lbl "E." $x) "得出, 而等价断言推导如下:"
    (MB (Proof-steps
         (list (Jd $vdpl (Ty $x^ $Ttau) (Eqv $Ttau (Br0 (@ (Let $x (app $mu $x^) (app $mu (Br0 $x)))))
                                            (Br0 (@ (Let $x (app $mu $x^) $x)))))
               (Why (Lbl $mu "." $beta) ", (refl)和" (Lbl "let." $xi)))
         (list (Jd $vdpl (Ty $x^ $Ttau) (Eqv $Ttau (Br0 (@ (Let $x (app $mu $x^) $x))) (Br0 (app $mu $x^))))
               (Why "(unit)和" (Lbl "let." $xi)))
         (list (Jd $vdpl (Ty $x^ $Ttau) (Eqv $Ttau (Br0 (app $mu $x^)) $x^))
               (Why (Lbl "E." $x) "和" (Lbl $mu "." $eta)))
         (list (Jd $vdpl (Ty $x^ $Ttau) (Eqv $Ttau (Br0 (@ (Let $x (app $mu $x^) (app $mu (Br0 $x))))) $x^))
               (Why "(trans)"))))
    "我们把对应于Kleisli三元组其他公理的存在断言和等价断言的推导留给读者, 转而证明单态要求, 即"
    (&= (&sc $f_1 (Eta $tau)) (&sc $f_2 (Eta $tau))) "蕴含" (&= $f_1 $f_2) ". 令" $f_i "为"
    (Cls (Ty $x $tau^) $vdpl (Ty $e_i $tau)) ", 我们必须从"
    (Jd $vdpl (Ty $x $tau^) (Eqv $Ttau (Br0 $e_1) (Br0 $e_2))) " (以及"
    (Jd $vdpl (Ty $x $tau^) (Ex $e_i $tau)) ") 推导出" (Jd $vdpl (Ty $x $tau^) (Eqv $tau $e_1 $e_2)) ":"
    (MB (Proof-steps
         (list (Jd $vdpl (Ty $x $tau^) (Eqv $tau (app $mu (Br0 $e_1)) (app $mu (Br0 $e_2))))
               (Why "第一个假设和" (Lbl $mu "." $xi)))
         (list (Jd $vdpl (Ty $x $tau^) (Eqv $tau (app $mu (Br0 $e_i)) $e_i))
               (Why (Lbl $mu "." $beta)))
         (list (Jd $vdpl (Ty $x $tau^) (Eqv $tau $e_1 $e_2))
               (Why "(trans)")))))
   ((Remark #:id "rem:canonical")
    "可以证明, 程序" (Jd $vdpl $x:tau_1 (Ty $e $tau_2)) "在范畴" $FT "中的典范解释是态射"
    (Cls $x:tau_1 $vdpl (Ty (Br0 $e) $Ttau_2)) ". 这个解释在" $FT "中从" $tau_1 "到" $Ttau_2
    "的态射 (即Kleisli范畴中从" $tau_1 "到" $tau_2 "的态射) 与程序"
    (Jd $vdpl $x:tau_1 (Ty $e $tau_2)) " (不一定存在) 的等价类之间建立了一一对应. "
    "逆对应把一个态射" (Cls $x:tau_1 $vdpl (Ty $e^ $Ttau_2)) "映射为"
    (Jd $vdpl $x:tau_1 (Ty (app $mu $e^) $tau_2)) "的等价类. 事实上, 只要"
    (Jd $vdpl $x:tau_1 (Ex $e^ $Ttau_2)) ", "
    (Jd $vdpl $x:tau_1 (Eqv $tau_2 $e (app $mu (Br0 $e)))) "和"
    (Jd $vdpl $x:tau_1 (Eqv $tau_2 $e^ (Br0 (app $mu $e^)))) "就都是可推导的.")
   (H2. "扩展简单元语言" #:id "sec:extending")
   (P "到目前为止, 我们只考虑了针对" (Em "一元项") (Jd $vdash $x:tau_1 (Ty $e $tau_2))
      "的语言和形式系统, 它们恰好有一个自由变量 (出现一次). 在本章中, 我们想通过允许"
      (Em "代数项") (Jd $vdash $xs:taus (Ty $e $tau))
      "来扩展这些语言 (和形式系统), 代数项有有穷多个自由变量 (出现有穷多次), "
      "并研究这如何影响解释以及被视为范畴的理论上的结构. 为了方便将理论与带有附加结构的范畴联系起来, "
      "我们还允许类型对有穷积封闭 {原注: 如果元语言没有有穷积, 我们猜想它的理论将不再对应于具有有穷积和一个强单子的范畴 "
      "(即使把上下文和/或" (Cites "Sco80") "中用于把一个笛卡尔闭范畴关联到一个无类型" $lambda
      "理论的Karoubi包络取作对象也不行), 而是对应于带有一个Kleisli三元组的" (Em "多范畴")
      ". 我们觉得 (在元语言中没有积所带来的) 更大的一般性不值得那些数学上的复杂化.}"
      ", 特别地, 一个类型上下文" $xs:taus "可以被等同于一个类型. 一般来说, 代数项"
      (Jd $vdash $xs:taus (Ty $e $tau)) "在一个 (具有有穷积的) 范畴中的解释是一个从"
      (@ (&c* (Sem $tau_1) $..h (Sem $tau_n))) "到" (Sem $tau) "的态射.")
   (P "一元等式逻辑到代数项的扩展就是等式逻辑, 其理论对应于具有有穷积的范畴. 我们将引入"
      (Em "元语言") ", 即" (Ref "sec:simple-ml") "中描述的简单元语言到代数项的扩展, "
      "并证明它的理论对应于具有有穷积和一个" (Em "强单子") "的范畴, 强单子即一个单子加上一个自然变换"
      (Arr (Tt $A $B) (&c* $A $TB) (TT (@ (&c* $A $B))))
      ". 直觉上, " (Tt $A $B) "把一个值-计算对变换为一个值对的计算, 如下所示"
      (MB (: (Ctx (Ty $a $A) (Ty $c $TB)) $sp (Mapsto (sm (Tt $A $B))) $sp
             (Ty (@ (Let $y $c (Br0 (Pair $a $y)))) (TT (@ (&c* $A $B)))))))
   ((Remark #:id "rem:why-strength")
    "为了理解为什么一个具有有穷积和一个单子的范畴不足以解释元语言 (以及在哪里需要自然变换"
    $tst "), 我们必须考察一个let表达式的解释"
    (MB (Rules (Rl "let" ""
                   (Jd $vdml Γ (Ty $e_1 $Ttau_1))
                   (Jd $vdml $Gx (Ty $e_2 $Ttau_2))
                   (Jd $vdml Γ (Ty (@ (LetT $x $e_1 $e_2)) $Ttau_2)))))
    "其中" Γ "是一个类型上下文. 令" (Arr $g_1 $c (TT $c_1)) "和" (Arr $g_2 (&c* $c $c_1) (TT $c_2))
    "分别为" (Jd $vdml Γ (Ty $e_1 $Ttau_1)) "和" (Jd $vdml $Gx (Ty $e_2 $Ttau_2))
    "的解释, 其中" $c "是类型上下文" Γ "的解释, 而" $c_i "是类型" $tau_i "的解释, 那么"
    (Jd $vdml Γ (Ty (@ (LetT $x $e_1 $e_2)) $Ttau_2)) "的解释应当是一个态射"
    (Arr $g $c (TT $c_2)) ". 如果" $Mon "是" (Em "恒等单子") ", 即" $T "是" $Cs
    "上的恒等函子, 而" $eta "和" $mu "是" $T "上的恒等自然变换, 那么计算就被等同于值. 在这种情形下, "
    (@ (LetT $x $e_1 $e_2)) "可以被替换为" (Subst $e_1 $x $e_2) ", 所以" $g "就是"
    (Arr (&sc (Pair (Id $c) $g_1) $g_2) $c $c_2) ". 在一般情形下, "
    (Ref "tab:ml-sem") "表明上面的" (&sc $hole $hole) "确实是Kleisli范畴中的复合, 因此"
    (&sc (Pair (Id $c) $g_1) $g_2) "应当被替换为" (&sc (Pair (Id $c) $g_1) (St $g_2))
    ". 但是在" (&sc (Pair (Id $c) $g_1) (St $g_2)) "中有一个类型不匹配, 因为"
    (Pair (Id $c) $g_1) "的陪域是" (&c* $c (TT $c_1)) ", 而" (St $g_2) "的定义域是"
    (TT (@ (&c* $c $c_1))) ". 自然变换" (Arr (Tt $A $B) (&c* $A $TB) (TT (@ (&c* $A $B))))
    "在这两个对象之间起中介作用, 使得" $g "可以被定义为"
    (&sc (Pair (Id $c) $g_1) (Tt $c $c_1) (St $g_2)) ".")
   ((Definition #:id "def:strong-monad")
    "具有 (显式给出的) 有穷积的范畴" $Cs "上的一个" (B "强单子") "是一个单子" $Mon
    "加上一个从" (&c* $A $TB) "到" (TT (@ (&c* $A $B))) "的自然变换" (Tt $A $B) ", 使得"
    strong1.svg strong2.svg strong3.svg
    "其中" $r "和" $alpha "是自然同构"
    (MB (: (Arr (rr $A) (@ (&c* $1 $A)) $A) (Txt "&nbsp;,&nbsp;")
           (Arr (Alpha $A $B $C) (&c* (@ (&c* $A $B)) $C) (&c* $A (@ (&c* $B $C)))))))
   ((Remark #:id "rem:kock")
    "上面的图取自" (Cites "Koc72") ", 其中借助" $Cs "-充实范畴 (参见" (Cites "Kel82")
    ") 给出了强单子的一个刻画. Kock固定一个交换幺半闭范畴" $Cs
    " (特别地, 一个笛卡尔闭范畴), 在这一设定下, 他为" $Cs "上的一个自函子" $T "在"
    (Em "强度") (Arr (_ (Up "st") (&cm $A $B)) (^ $B $A) (^ (@ $TB) $TA)) "和"
    (Em "张量强度") (Arr (Tt $A $B) (&t* $A $TB) (TT (@ (&t* $A $B))))
    "之间建立了一个一一对应 (参见" (Cites "Koc72") "中的定理1.3). 直觉上, 强度"
    (_ (Up "st") (&cm $A $B)) (Em "内化") "了" $T "在从" $A "到" $B
    "的态射上的作用, 更精确地说, 它使得" (tu0 $T (Up "st")) "成为" $Cs "上的一个" $Cs
    "-充实自函子, 其中" $Cs "在自身上充实 (即hom对象" (Hom $Cs $A $B) "是" (^ $B $A)
    "). 在这一设定下, " (Ref "def:strong-monad") "的图有以下含义:"
    (Ul (Li "前两个图是" (Cites "Koc72") "中的 (1.7) 和 (1.8), 说的是" $tst "是" $T
            "的一个张量强度. 所以" $T "可以被做成一个" $Cs "-充实自函子.")
        (Li "后两个图说的是" (: $eta $: (&natto $Id_C $T)) "和" (: $mu $: (&natto $T^2 $T))
            "是" $Cs "-充实自然变换, 其中" $Id_C ", " $T "和" $T^2
            "以显然的方式充实 (参见" (Cites "Koc72") "中的注记1.4)."))
    (P "强单子还有另一个纯范畴论的刻画, 由G. Plotkin向我们建议, 它借助" $Cs
       "-索引范畴 (参见" (Cites "JP78") "). 两个刻画都是范畴论地研究编程语言 (或逻辑) 的一个一般方法论原则的实例 (参见"
       (Cites "Mog89b") "):")
    (Blockquote
     (P "在研究一个复杂的语言时, 由小范畴, 函子和自然变换构成的2-范畴" $Cat
        "可能并不合适; 然而, 人们可以把" $Cat "换成一个不同的2-范畴, 其对象能更好地刻画语言的某种"
        (Em "基本结构") ", 而" (Em "不那么基本的结构") "可以由" (Em "2-范畴概念") "来建模."))
    (P "单子是一个2-范畴概念, 所以我们期望一个复杂语言的计算概念由一个适当的2-范畴中的单子来建模.")
    (P "第一个刻画在" $Cs "上取一个交换幺半闭结构 (" (Cites "Laf88" "See87") "中用它来建模"
       (Em "线性逻辑") "的一个片段), 使得" $Cs "可以在自身上充实. 于是一个笛卡尔闭范畴" $Cs
       "上的强单子就是" $Cs "-充实范畴的2-范畴中" $Cs "上的一个单子.")
    (P "第二个刻画取" $Cs "上的一类显示映射" $Ds " (" (Cites "HP87") "中用它来建模" (Em "依赖类型")
       "), 并定义一个" $Cs "-索引范畴" (: $Cs (_ (Mo "/") (_ $Ds $hole))) ". 于是一个具有有穷积的范畴"
       $Cs "上的强单子相当于" $Cs "-索引范畴的2-范畴中" (: $Cs (_ (Mo "/") (_ $Ds $hole)))
       "上的一个单子, 其中" $Ds "是第一投影 (对应于常类型依赖) 的类."))
   (P "一般来说, 自然变换" $tst "必须作为附加结构的一部分显式地给出. 然而, 当" $Cs "有足够多的点时, "
      $tst "由" $T "和" $Cs "上的笛卡尔结构唯一确定 (但它可能不存在).")
   ((Proposition #:id "prop:uniqueness")
    (B "(唯一性)") " 如果" $Mon "是具有有穷积和足够多的点 (即对于任意" (Arr (: $f $cm $g) $A $B)
    ", " (: $forall $h $: (&-> $1 $A) $. (&= (&sc $h $f) (&sc $h $g))) "蕴含" (&= $f $g)
    ") 的范畴" $Cs "上的一个单子, 那么" $SMon "是" $Cs "上的一个强单子, 当且仅当" (Tt $A $B)
    "是满足以下条件的唯一一族态射: 对于所有的点" (Arr $a $1 $A) "和" (Arr $b $1 $TB) ","
    (MB (&= (&sc (Pair $a $b) (Tt $A $B)) (&sc $b (TT (@ (Pair (&sc (Bang $B) $a) (Id $B)))))))
    "其中" (Arr (Bang $B) $B $1) "是从" $B "到终对象的唯一态射.")
   ((proof)
    "注意, 至多存在一个" (Tt $A $B) "使得对于所有的点" (Arr $a $1 $A) "和" (Arr $b $1 $TB) "有"
    (&= (&sc (Pair $a $b) (Tt $A $B)) (&sc $b (TT (@ (Pair (&sc (Bang $B) $a) (Id $B))))))
    ", 因为" $Cs "有足够多的点."
    (P "首先我们证明, 如果" $SMon "是一个强单子, 那么" (Tt $A $B) "满足上面的等式. 由"
       $tst "的自然性和" (Ref "def:strong-monad") "中的第一个图, 下面的图交换"
       uniqueness.svg
       "由于" (rr $B) "是一个同构 (其逆为" (Pair (Bang $B) (Id $B)) "), 从" $1 "到"
       (TT (@ (&c* $A $B))) "的两个复合态射" (&sc (Pair $a $b) (Tt $A $B)) "和"
       (&sc (Pair (Id $1) $b) (rr $TB) (TT (@ (^ (rr $B) (&- $1)))) (TT (@ (&c* $a (Id $B)))))
       "必然重合. 而第二个复合可以改写为" (&sc $b (TT (@ (Pair (&sc (Bang $B) $a) (Id $B))))) ".")
    (P "其次我们必须证明, 如果" $tst "是满足上面等式的唯一一族态射, 那么" $SMon
       "是一个强单子. 这相当于证明" $tst "是一个自然变换, 并且" (Ref "def:strong-monad")
       "中的三个图交换. 证明是一个冗长的图追踪, 它依赖于" $Cs "有足够多的点. 例如, 为了证明"
       (&= (&sc (Tt $1 $A) (: $T (rr $A))) (rr $TA)) ", 只需证明对于所有的点" (Arr $a $1 $A)
       "有" (&= (&sc (Pair (Id $1) $a) (Tt $1 $A) (: $T (rr $A))) (&sc (Pair (Id $1) $a) (rr $TA))) "."))
   ((Example #:id "ex:strength")
    "我们逐一考察" (Ref "ex:kleisli") "中给出的单子, 并证明它们有一个张量强度."
    (Ul (Li (B "部分性") " " (&= $TA $A_bot) (@ (: $= (&+ $A (cur0 $bottom)))) (Br)
            (&= (appl (Tt $A $B) $a $bottom) $bottom) "且" (&= (appl (Tt $A $B) $a $b) (Pair $a $b))
            " (当" (&in $b $B) "时)")
        (Li (B "非确定性") " " (&= $TA (app $Pfin $A)) (Br)
            (&= (appl (Tt $A $B) $a $c) (setI (Pair $a $b) (&in $b $c))))
        (Li (B "副作用") " " (&= $TA (^ (@ (&c* $A $S)) $S)) (Br)
            (&= (appl (Tt $A $B) $a $c)
                (@ (Lam $s $S (@ (LetE (Pair $b $s^) (app $c $s) (Pair (Pair $a $b) $s^)))))))
        (Li (B "异常") " " (&= $TA (@ (&+ $A $E))) (Br)
            (&= (appl (Tt $A $B) $a (app (Up "inr") $e)) (app (Up "inr") $e)) " (当" (&in $e $E) "时) 且" (Br)
            (&= (appl (Tt $A $B) $a (app (Up "inl") $b)) (app (Up "inl") (Pair $a $b))) " (当" (&in $b $B) "时)")
        (Li (B "延续") " " (&= $TA (^ $R (@ (^ $R $A)))) (Br)
            (&= (appl (Tt $A $B) $a $c)
                (@ (Lam $k (^ $R (&c* $A $B)) (app $c (@ (Lam $b $B (app $k (Pair $a $b)))))))))
        (Li (B "交互式输入") " " (&= $TA (@ (: $gamma* (&+ $A (^ $gamma $U))))) (Br)
            (appl (Tt $A $B) $a $c) "是把" $c "中以" $b "标记的叶子替换为以" (Pair $a $b)
            "标记的叶子而得到的树")
        (Li (B "交互式输出") " " (&= $TA (@ (: $gamma* (&+ $A (@ (&c* $U $gamma)))))) (Br)
            (&= (appl (Tt $A $B) $a (Pair $s $b)) (Pair $s (Pair $a $b))) ".")))
   ((Remark #:id "rem:pairing")
    "张量强度" $tst "诱导出一个从" (&c* $TA $TB) "到" (TT (@ (&c* $A $B))) "的自然变换"
    (_ $psi (&cm $A $B)) ", 即"
    (MB (&= (_ $psi (&cm $A $B))
            (&sc (_ $c (&cm $TA $TB)) (Tt $TB $A) (St (@ (&sc (_ $c (&cm $TB $A)) (Tt $A $B)))))))
    "其中" $c "是自然同构" (Arr (_ $c (&cm $A $B)) (&c* $A $B) (&c* $B $A)) "."
    (P "态射" (_ $psi (&cm $A $B)) "具有正确的定义域和陪域, 可以用来解释一个类型为" $A
       "的计算与一个类型为" $B "的计算的配对, 这种配对先对第一个参数求值, 然后对第二个参数求值, 即"
       (MB (: (Ctx (Ty $c_1 $TA) (Ty $c_2 $TB)) $sp (Mapsto (sm (_ $psi (&cm $A $B)))) $sp
              (Ty (@ (Let $x $c_1 (@ (Let $y $c_2 (Br0 (Pair $x $y)))))) (TT (@ (&c* $A $B))))))
       "还有一个对偶的配对概念, "
       (&= (_ $psi~ (&cm $A $B)) (&sc (_ $c (&cm $TA $TB)) (_ $psi (&cm $B $A)) (: $T (_ $c (&cm $B $A)))))
       " (参见" (Cites "Koc72") "), 它相当于先对第二个参数求值, 然后对第一个参数求值."))
   (H3* "解释与形式系统" #:id "sec:interpretation")
   (P "现在我们可以给出代数项的元语言, 它的解释和推理规则了.")
   ((Definition #:id "def:metalanguage")
    (B "(元语言)") " 元语言在一个具有终对象" (Arr (Bang $A) $A $1) ", 二元积"
    (Arr (Pi $i $A_1 $A_2) (&c* $A_1 $A_2) $A_i) "和一个强单子" $SMon "的范畴" $Cs
    "中的一个解释" (Sem $hole) "以签名中符号的一个解释为参数, 并对类型 (见" (Ref "tab:types")
    "), 项和等式 (见" (Ref "tab:terms") ") 的良构性推导归纳地定义."
    (P "用于解释上下文和变量的有穷积" (Arr (Pi $i $A_1 $..h $A_n) $prodA $A_i) "通过对" $n "归纳来定义:"
       (MB (Tab "right left"
                (list $0 (: (&c* $A_1 $..h $A_0) $defeq $1))
                (list (&+ $n $1) (: (&c* $A_1 $..h $A_n+1) $defeq (&c* (@ $prodA) $A_n+1)))
                (list "" (: $- $quad (&= (_^ $pi (&+ $n $1) $A1..An+1)
                                         (_^ $pi $2 (&cm (@ $prodA) $A_n+1)))))
                (list "" (: $- $quad (&= (_^ $pi $i $A1..An+1)
                                         (&sc (_^ $pi $1 (&cm (@ $prodA) $A_n+1)) (_^ $pi $i $A1..An))))))))
    (P "元语言的推理规则 (见" (Ref "tab:ml-full-rules") ") 分为三组:"
       (Ul (Li "多种类等式逻辑的一般规则")
           (Li "有穷积的规则")
           (Li $T "的规则"))))
   ((Table* #:id "tab:types")
    "元语言中类型的解释"
    (SemTable
     (SR $rA
         (list "" "" "")
         (list (: $vdml $rA $type) $= (Sem $rA)))
     (SR $T
         (list (: $vdml $tau $type) $= $c)
         (list (: $vdml $Ttau $type) $= (TT $c)))
     (SR $1
         (list "" "" "")
         (list (: $vdml $1 $type) $= $1))
     (SR $c*
         (list (: $vdml $tau_1 $type) $= $c_1)
         (list (: $vdml $tau_2 $type) $= $c_2)
         (list (: $vdml $tau1xtau2 $type) $= (&c* $c_1 $c_2)))
     (SR $empty
         (list (: $vdml $tau_i $type $quad (@ (&<= $1 $i $n))) $= $c_i)
         (list (: $xs:taus $vdash) $= (&c* $c_1 $..h $c_n)))))
   ((Table* #:id "tab:terms")
    "元语言中项的解释"
    (SemTable
     (SR (Nm "var" (_ (Mtext "") (Up "i")))
         (list (: $vdml $tau_i $type $quad (@ (&<= $1 $i $n))) $= $c_i)
         (list (Jd $vdash $xs:taus (Ty $x_i $tau_i)) $= (_^ $pi $i (&cm $c_1 $..h $c_n))))
     (SR $Star
         (list "" "" "")
         (list (Jd $vdash Γ (Ty $Star $1)) $= (_ $! (Sem Γ))))
     (SR (ang0 (Mrow))
         (list (Jd $vdash Γ (Ty $e_1 $tau_1)) $= $g_1)
         (list (Jd $vdash Γ (Ty $e_2 $tau_2)) $= $g_2)
         (list (Jd $vdash Γ (Ty (Pair $e_1 $e_2) $tau1xtau2)) $= (Pair $g_1 $g_2)))
     (SR (_ $pi (Up "i"))
         (list (Jd $vdash Γ (Ty $e $tau1xtau2)) $= $g)
         (list (Jd $vdash Γ (Ty (Proj $i $e) $tau_i)) $= (&sc $g (_^ $pi $i (&cm (Sem $tau_1) (Sem $tau_2))))))
     (SR (Arr $rf $tau_1 $tau_2)
         (list (Jd $vdml Γ (Ty $e_1 $tau_1)) $= $g)
         (list (Jd $vdml Γ (Ty (Rf $e_1) $tau_2)) $= (&sc $g (Sem $rf))))
     (SR (_ $Hole $T)
         (list (Jd $vdml Γ (Ty $e $tau)) $= $g)
         (list (Jd $vdml Γ (Ty (BrT $e) $Ttau)) $= (&sc $g (_ $eta (Sem $tau)))))
     (SR "let"
         (list (Jd $vdml Γ (Ty $e_1 $Ttau_1)) $= $g_1)
         (list (Jd $vdml $Gx (Ty $e_2 $Ttau_2)) $= $g_2)
         (list (Jd $vdml Γ (Ty (@ (LetT $x $e_1 $e_2)) $Ttau_2))
               $= (&sc (Pair (Id (Sem Γ)) $g_1) (Tt (Sem Γ) (Sem $tau_1)) (St $g_2))))
     (SR "eq"
         (list (Jd $vdml Γ (Ty $e_1 $tau)) $= $g_1)
         (list (Jd $vdml Γ (Ty $e_2 $tau)) $= $g_2)
         (list (Jd $vdml Γ (Eq $tau $e_1 $e_2)) $iff (&= $g_1 $g_2)))))
   (P "{译注: 原文表9中" (Proj $i $e) "的类型写作" $tau_1 ", 应为笔误, 这里改为" $tau_i ".}")
   ((Proposition #:id "prop:ml-strong")
    "元语言的每个理论" $Ts ", 被视为一个范畴" $FT "时, 都配备了有穷积和一个强单子, 其张量强度为"
    (MB (&= (Tt $tau_1 $tau_2)
            (Cls (Ty $x (&c* $tau_1 $Ttau_2)) $vdml
                 (Ty (@ (LetT $x_2 (: (_ $pi $2) $x) (BrT (Pair (: (_ $pi $1) $x) $x_2))))
                     (TT (@ $tau1xtau2)))))))
   ((proof) "与" (Ref "prop:ml-kleisli") "的证明类似.")
   (P "一旦我们有了代数项的元语言, 就可以直接地添加由" (Em "泛性质")
      "刻画的数据类型, 并相应地扩展范畴语义 {原注: 扩展元语言的下一个困难步骤是依赖类型与计算的结合, 这目前正在研究之中.}"
      ". 例如, 如果我们想要函数空间, 只需要求 (解释元语言的) 范畴" $Cs "有指数对象" (^ $B $A)
      ", 并把简单类型" $lambda "演算的推理规则 (见" (Ref "tab:function-rules")
      ") 添加到元语言的推理规则中. 从编程语言的角度看, 情况更加微妙. 例如, 函数类型的语义应当反映"
      (Em "调用机制") "的选择 {原注: 按需调用没有简单的范畴语义, 因为对一个表达式求值的环境本身可能也要经历求值.}"
      ":"
      (Ul (Li "在按值调用中, 一个类型为" (&-> $A $B) "的过程期待一个类型为" $A
              "的值, 并计算一个类型为" $B "的结果, 所以" (&-> $A $B) "的解释是" (^ (@ $TB) $A) ";")
          (Li "在按名调用中, 一个类型为" (&-> $A $B) "的过程期待一个类型为" $A
              "的计算, 它只在需要时才被求值, 并计算一个类型为" $B "的结果, 所以" (&-> $A $B)
              "的解释是" (^ (@ $TB) $TA) "."))
      "在这两种情形中, 解释编程语言的函数类型所需要的指数对象都只有" (^ (@ $TB) $A)
      "这种形式. 类比于只要求" (Em "p-指数对象") "存在的部分笛卡尔闭范畴 (pccc) (参见"
      (Cites "Mog86" "Ros86") "), 我们采用如下" (: $lam_c "模型") "的定义:")
   ((Table* #:id "tab:ml-full-rules")
    "元语言的推理规则"
    (MB (Rules (Rl "refl" ""
                   (Jd $vdash Γ (Ty $e $tau))
                   (Jd $vdash Γ (Eq $tau $e $e)))
               (Rl "symm" ""
                   (Jd $vdash Γ (Eq $tau $e_1 $e_2))
                   (Jd $vdash Γ (Eq $tau $e_2 $e_1)))
               (Rl "trans" ""
                   (Jd $vdash Γ (Eq $tau $e_1 $e_2))
                   (Jd $vdash Γ (Eq $tau $e_2 $e_3))
                   (Jd $vdash Γ (Eq $tau $e_1 $e_3)))
               (Rl "congr" (Arr $rf $tau_1 $tau_2)
                   (Jd $vdash Γ (Eq $tau_1 $e_1 $e_2))
                   (Jd $vdash Γ (Eq $tau_2 (Rf $e_1) (Rf $e_2))))
               (Rl "subst" ""
                   (Jd $vdash Γ (Ty $e $tau))
                   (Jd $vdash (Ctx Γ $x:tau) $phi)
                   (Jd $vdash Γ (Subst $e $x $phi)))))
    (Center (Em "多种类等式逻辑的推理规则"))
    (MB (Rules (list (Nm "1." $eta) (Jd $vdash Γ (Eq $1 $Star $x)) "")
               (Rl (Dot (ang0 (Mrow)) $xi) ""
                   (Jd $vdash Γ (Eq $tau_1 $e_1 $e_1^))
                   (Jd $vdash Γ (Eq $tau_2 $e_2 $e_2^))
                   (Jd $vdash Γ (Eq $tau1xtau2 (Pair $e_1 $e_2) (Pair $e_1^ $e_2^))))
               (Rl (Dot $c* $beta) ""
                   (Jd $vdash Γ (Ty $e_1 $tau_1))
                   (Jd $vdash Γ (Ty $e_2 $tau_2))
                   (Jd $vdash Γ (Eq $tau_i (Proj $i (Pair $e_1 $e_2)) $e_i)))
               (Rl (Dot $c* $eta) ""
                   (Jd $vdash Γ (Ty $e $tau1xtau2))
                   (Jd $vdash Γ (Eq $tau1xtau2 (Pair (Proj $1 $e) (Proj $2 $e)) $e)))))
    (Center (Em "积类型的规则"))
    (MB (Rules (Rl (Dot $Hole $xi) ""
                   (Jd $vdml Γ (Eq $tau $e_1 $e_2))
                   (Jd $vdml Γ (Eq $Ttau (BrT $e_1) (BrT $e_2))))
               (Rl (Nm "let." $xi) ""
                   (Jd $vdml Γ (Eq $Ttau_1 $e_1 $e_2))
                   (Jd $vdml $Gx (Eq $Ttau_2 $e_1^ $e_2^))
                   (Jd $vdml Γ (Eq $Ttau_2 (@ (LetT $x $e_1 $e_1^)) (@ (LetT $x $e_2 $e_2^)))))
               (Rl "ass" ""
                   (Jd $vdml Γ (Ty $e_1 $Ttau_1))
                   (Jd $vdml $Gx1 (Ty $e_2 $Ttau_2))
                   (Jd $vdml $Gx2 (Ty $e_3 $Ttau_3))
                   (Jd $vdml Γ (Eq $Ttau_3 (@ (LetT $x_2 (@ (LetT $x_1 $e_1 $e_2)) $e_3))
                                   (@ (LetT $x_1 $e_1 (@ (LetT $x_2 $e_2 $e_3)))))))
               (Rl (Nm "T." $beta) ""
                   (Jd $vdml Γ (Ty $e_1 $tau_1))
                   (Jd $vdml $Gx1 (Ty $e_2 $Ttau_2))
                   (Jd $vdml Γ (Eq $Ttau_2 (@ (LetT $x_1 (BrT $e_1) $e_2)) (Subst $e_1 $x_1 $e_2))))
               (Rl (Nm "T." $eta) ""
                   (Jd $vdml Γ (Ty $e_1 $Ttau_1))
                   (Jd $vdml Γ (Eq $Ttau_1 (@ (LetT $x_1 $e_1 (BrT $x_1))) $e_1))))))
   ((Table* #:id "tab:function-rules")
    "函数空间的规则"
    (MB (Rules (Rl (Nm "app." $xi) ""
                   (Jd $vdash Γ (Eq $tau_1 $e_1 $e_1^))
                   (Jd $vdash Γ (Eq (&-> $tau_1 $tau_2) $e $e^))
                   (Jd $vdash Γ (Eq $tau_2 (: $e $e_1) (: $e^ $e_1^))))
               (Rl (Dot $lambda $xi) ""
                   (Jd $vdash $Gx (Eq $tau_2 $e_1 $e_2))
                   (Jd $vdash Γ (Eq (&-> $tau_1 $tau_2) (@ (Lam $x $tau_1 $e_1)) (@ (Lam $x $tau_1 $e_2)))))
               (Rl (Dot $-> $beta) ""
                   (Jd $vdash Γ (Ty $e_1 $tau_1))
                   (Jd $vdash $Gx (Ty $e_2 $tau_2))
                   (Jd $vdash Γ (Eq $tau_2 (: (@ (Lam $x $tau_1 $e_2)) $e_1) (Subst $e_1 $x $e_2))))
               (Rl (Dot $-> $eta) (&!in $x (app $DV Γ))
                   (Jd $vdash Γ (Ty $e (&-> $tau_1 $tau_2)))
                   (Jd $vdash Γ (Eq (&-> $tau_1 $tau_2) (@ (Lam $x $tau_1 $e $x)) $e))))))
   ((Definition #:id "def:lc-model")
    "一个" (B (: $lam_c "模型")) "是一个具有有穷积, 一个满足单态要求 (即对每个" (&in $A $Cs) ", "
    (Eta $A) "都是单态射) 的强单子" $SMon ", 并且对每个" (&in (: $A $cm $B) $Cs) "都有"
    (B (: $T "-指数对象")) (^ (@ $TB) $A) "的范畴" $Cs ".")
   ((Remark #:id "rem:pccc")
    (: $lam_c "模型") "的定义推广了pccc的定义, 意思是每个pccc都可以被视为一个" (: $lam_c "模型")
    ". 类比于p-指数对象, 一个" $T "-指数对象可以通过给出一个对" (&in $C $Cs) "自然的同构"
    (&cong (Hom $Cs_T (&c* $C $A) $B) (Hom $Cs $C (^ (@ $TB) $A)))
    "来定义. 关于按值调用的编程语言在" (: $lam_c "模型") "中的解释以及相应的形式系统, 即"
    (: $lam_c "演算") ", 我们请读者参阅" (Cites "Mog89c") ".")
   (H2. "topos上的强单子" #:id "sec:topos")
   (P "在本章中, 我们证明, 就单子或强单子而言, 我们可以不失一般性地假定它们是在一个topos上的 (见"
      (Ref "thm:lifting") "). " (Ref "thm:lifting")
      "的证明涉及范畴论中的非初等概念, 我们把它推迟到讨论一些应用之后, 特别侧重于元语言的进一步扩展和保守扩张的结果.")
   (P "让我们把" (Cites "LS86") "中描述的类型论作为topos的形式系统, "
      "这是一个带有等词的多种类直觉主义高阶逻辑, 它有一个满足以下封闭性质的类型集合 "
      "{原注: Lambek和Scott不要求对函数空间和子集" (setI $x (&in $x $A) $\| (app $phi $x)) "封闭.}:"
      (Ul (Li "终对象" $1 ", 自然数对象" $N "和子对象分类子" Ω "是类型")
          (Li "如果" $A "是一个类型, 那么幂对象" (: $P $A) "是一个类型")
          (Li "如果" $A "和" $B "是类型, 那么二元积" (&c* $A $B) "和函数空间" (&-> $A $B) "是类型")
          (Li "如果" $A "是一个类型, 而" (Arr $phi $A Ω) "是一个谓词, 那么"
              (setI $x (&in $x $A) $\| (app $phi $x)) "是一个类型.")))
   ((Notation #:id "not:systems")
    "我们为形式系统引入一些记号约定:"
    (Ul (Li $ML_T "是代数项的元语言, 它的类型集合对终对象, 二元积和" $TA "封闭;")
        (Li $lML_T "是" $ML_T "带有函数空间" (&-> $A $B) " (解释为指数对象) 的扩展;")
        (Li $HML_T "是上面描述的类型论 (参见" (Cites "LS86") ") 带有计算的对象" $TA "的扩展;")
        (Li $PL "是代数项的编程语言 (参见" (Cites "Mog89c") ");")
        (Li $lcPL "是" $PL "带有函数空间" (&rharu $A $B) " (解释为" $T "-指数对象) 的扩展, 在"
            (Cites "Mog89c") "中称为" (: $lam_c "演算") ".")))
   ((Definition #:id "def:conservative")
    "我们说一个形式系统" (tu0 $L_2 (_ $vdash $2)) ", 其中" (&sube (_ $vdash $2) (&c* (app $Ps $L_2) $L_2))
    "是" $L_2 "上的一个形式后承关系 {原注: 例如, 在" $ML_T "的情形, " $L
    "的元素是良构的相等判断" (Jd $vdml Γ (Eq $tau $e_1 $e_2)) ", 而" (&vdash $P $C)
    "当且仅当存在" $C "的一个推导, 其所有假设都在" $P "中.}, 是" (tu0 $L_1 (_ $vdash $1))
    "的一个" (B "保守扩张") ", 如果" (&sube $L_1 $L_2) "并且" (_ $vdash $1) "是" (_ $vdash $2)
    "在" (&c* (app $Ps $L_1) $L_1) "上的限制.")
   ((Theorem #:id "thm:conservative")
    $HML_T "是" $ML_T "和" $lML_T "的保守扩张. 特别地, " $lML_T "是" $ML_T "的保守扩张.")
   ((proof)
    "第一个结果由" (Ref "thm:lifting") "以及Yoneda嵌入的忠实性得出: 前者蕴含对于" $ML_T
    "的每个模型" $Cs ", Yoneda嵌入把一个" $ML_T "项在" $Cs "中的解释映射为它在" $Ch
    "中的解释; 后者蕴含两个" $ML_T "项在" $Cs "中有相同的解释当且仅当它们在" $Ch
    "中有相同的解释. 第二个结果成立, 因为Yoneda嵌入保持函数空间. 第三个保守扩张结果直接由前两个得出.")
   (P "上面的结果意味着, 只要我们直觉主义地对待计算, 就可以朴素地借助集合和函数来思考计算, "
      "并且可以使用高阶 (直觉主义) 逻辑的全套工具, 而不是表达力较弱的多种类等式逻辑.")
   (P "在给出编程语言的一个保守扩张结果之前, 我们必须在" $HML_T
      "中表达单态要求, 等价和存在. 想法是扩展" (Ref "def:translation") "中给出的从" $PL "项到"
      $ML_T "项的翻译, 并利用" $HML_T "相对于" $ML_T
      "增强的表达力, 来公理化单态要求以及翻译存在断言和等价断言 (见" (Ref "rem:metalanguage") "):"
      (Ul (Li $tau "的" (B "单态要求") ", 即" (Eta $tau) "是单态射, 由下式公理化"
              (MB (: (Txt "mono." $tau) $quad
                     (@ (: $forall (Ctx $x $y) $: $tau $.
                           (&-> (Eq $Ttau (BrT $x) (BrT $y)) (Eq $tau $x $y)))))))
          (Li $tau "的" (B "等化要求") ", 即" (Eta $tau) "是" (app $T (Eta $tau)) "和"
              (Eta $Ttau) "的等化子, 由" (Lbl "mono." $tau) "和公理"
              (MB (: (Txt "eqls." $tau) $quad
                     (@ (: $forall $x $: $Ttau $.
                           (&-> (Eq (: $T^2 $tau) (BrT $x) (@ (LetT $y $x (BrT (BrT $y)))))
                                (@ (: $exist! $y $: $tau $. (Eq $Ttau $x (BrT $y)))))))))
              "公理化")
          (Li (B "翻译") (^ $hole $deg) "被扩展到断言和函数类型如下:"
              (Ul (Li (: (^ (@ (Eqv $tau $e_1 $e_2)) $deg) $defeq (Eq $Ttau (^ $e_1 $deg) (^ $e_2 $deg))))
                  (Li (: (^ (@ (Ex $e_1 $tau)) $deg) $defeq
                         (@ (: $exist! $x $: $tau $. (Eq $Ttau (^ $e_1 $deg) (BrT $x))))))
                  (Li (: (^ (@ (&rharu $tau_1 $tau_2)) $deg) $defeq
                         (&-> (^ $tau_1 $deg) (TT (^ $tau_2 $deg)))))))))
   ((Theorem #:id "thm:pl-conservative")
    (: $HML_T $+ (setI (Lbl "mono." $tau) $tau (Txt "&nbsp;是&nbsp;") $PL (Txt "&nbsp;的类型")))
    " (即" $tau "只用基本类型, " $1 ", " $TA "和" (&c* $A $B) "构建) 是" $PL
    "的一个保守扩张 (在翻译之后). 类似地, "
    (: $HML_T $+ (setI (Lbl "mono." $tau) $tau (Txt "&nbsp;是&nbsp;") $lcPL (Txt "&nbsp;的类型")))
    " (即" $tau "只用基本类型, " $1 ", " $TA ", " (&c* $A $B) "和" (&-> $A $B) "构建) 是"
    $lcPL "的一个保守扩张 (在翻译之后).")
   ((proof)
    "证明像上一个定理那样进行. 唯一额外的一步是证明, 在" $Cs "满足单态要求的假设下, 对于" $PL
    " (或" $lcPL ") 的每个类型" $tau ", 公理" (Lbl "mono." $tau) "在" $Ch "中成立. 令" $c
    "为" $tau "在" $Cs "中的解释 (因此" (Yo $c) "是" $tau "在" $Ch "中的解释), 那么只要"
    (_ $etah (Yo $c)) "是单态射, 公理" (Lbl "mono." $tau) "就在" $Ch "中成立. " (Eta $c)
    "是单态射 (由单态要求), 所以" (&= (_ $etah (Yo $c)) (app $Yo (Eta $c)))
    "是单态射 (因为" $Yo "保持单态射).")
   (P "在上面的定理中, 只有来自编程语言的类型必须满足单态要求. 事实上, "
      (: $HML_T $+ (setI (Lbl "mono." $tau) $tau (Txt "&nbsp;是&nbsp;") $HML_T (Txt "&nbsp;的类型")))
      "不是" $PL " (或" $lcPL ") 的保守扩张.")
   ((Lemma #:id "lem:equalising")
    "如果" $Mon "是一个topos" $Cs "上满足单态要求的单子, 那么它也满足等化要求.")
   ((proof) "见" (Cites "BW85") "第110页的引理6.")
   (P "换言之, 对于任意类型" $tau ", 公理" (Lbl "eqls." $tau) "在" $HML_T "中可以从公理集合"
      (setI (Lbl "mono." $tau) $tau (Txt "&nbsp;是&nbsp;") $HML_T (Txt "&nbsp;的类型"))
      "推导出来. 一般来说, 当" $Cs "不是一个topos时, 单态要求并不蕴含等化要求; "
      "人们可以容易地定义满足单态要求但不满足等化要求的 (Heyting代数上的) 强单子 (只需对Heyting代数的某个元素"
      (&!= $B $bottom) "取" (&= (app $T $A) (&disj $A $B)) "). 用形式后承关系的话来说, 这意味着在"
      (: $HML_T $+ (Txt "单态要求")) "中, 存在断言" (Jd $vdpl Γ (Ex $e $tau)) "可以从"
      (Jd $vdpl Γ (Eqv $Ttau (Br0 $e) (@ (Let $x $e (Br0 $x))))) "推导出来, 而这样的推导在"
      $lcPL "中是不可能的. 我们不知道" (: $HML_T $+ (Txt "等化要求")) "是否是"
      (: $PL $+ (Txt "等化要求")) "的保守扩张, 也不知道" $lcPL "是否是" $PL "的保守扩张.")
   (P "一个结合了计算与高阶逻辑的语言, 如" $HML_T
      ", 似乎是那些超越证明程序等价性的程序逻辑 (如命令式语言的部分正确性的Hoare逻辑) 的理想框架. 在"
      $HML_T " (以及" $ML_T "和" $PL ") 中, 人们可以通过引入额外的常量和公理来描述一个编程语言. 在"
      $lML_T "或" $lcPL "中, 这样的常量对应于程序构造子, 例如:"
      (Ul (Li (Arr $lookup $L (TT $U)) ", 给定一个位置" (&in $l $L)
              ", 它产生该位置在当前存储中的值; 以及" (Arr $update (&c* $L $U) (TT $1))
              ", 它通过把值" (&in $u $U) "赋给" (&in $l $L) "来改变当前存储;")
          (Li (Arr $kif (&c* $Bool $TA $TA) $TA) "和" (Arr $while (&c* (app $T $Bool) (TT $1)) (TT $1)) ";")
          (Li (Arr $new $1 (TT $L)) ", 它返回一个新创建的位置;")
          (Li (Arr $read $1 (TT $U)) ", 它通过从输入读取来计算一个值; 以及" (Arr $write $U (TT $1))
              ", 它把一个值" (&in $u $U) "写到输出上."))
      "在" $HML_T "中, 人们还可以描述一个程序逻辑, 方法是添加对应于计算性质的常量" (Arr $p $TA Ω) ".")
   ((Example #:id "ex:may")
    "令" $T "为非确定性计算的单子 (见" (Ref "ex:kleisli") "), 那么我们可以定义一个谓词"
    (Arr $may (&c* $A $TA) Ω) ", 使得" (appl $may $a $c) "为真当且仅当值" $a "是计算" $c
    "的一个可能结果 (即" (&in $a $c) "). 然而, 有一种对任何类型定义" $may "谓词的更一致的方式. 令"
    (Arr $dia (TT Ω) Ω) "为满足" (&= (app $dia $X) $top) "当且仅当" (&in $top $X) "的谓词, 其中"
    Ω "是集合" (cur0 (&cm $bottom $top)) " (注意" (&= (app $dia $hole) (appl $may $top $hole))
    "). 于是, " (appl $may $a $c) "可以定义为" (app $dia (LetT $x $c (BrT (Eq $tau $a $x)))) ".")
   (P "上一个例子表明, 在任意类型的计算上" (Em "一致地")
      "定义的谓词, 可以更好地借助" (Em "模态算子") (Arr $gamma (TT Ω) Ω)
      "来描述, 它把一个真值的计算关联到一个真值. 这种可能性还没有被深入研究, 所以我们只给出一个尝试性的定义.")
   ((Definition #:id "def:modal")
    "如果" $Mon "是一个topos" $Cs "上的单子, 那么一个" (B (: $T "-模态算子")) "是一个" $T "-代数"
    (Arr $gamma (TT Ω) Ω) ", 即"
    modal.svg
    "其中" Ω "是" $Cs "中的子对象分类子.")
   (P "{译注: 原文图中斜边的标签写作" (Id (TT Ω)) ", 但该态射是从" Ω "到" Ω "的, 应为" (Id Ω) ".}")
   (P "上面两个图的交换性可以在元语言中表达:"
      (Ul (Li (Jd $vdash (Ty $x Ω) (&<--> (app $gamma (BrT $x)) $x)))
          (Li (Jd $vdash (Ty $c (T2 Ω)) (&<--> (app $gamma (Let $x $c $x))
                                              (app $gamma (Let $x $c (BrT (app $gamma $x)))))))))
   (P "我们考虑模态算子的一些例子和" (Em "反例") ".")
   ((Example #:id "ex:modal")
    "对于非确定性计算的单子" $T " (见" (Ref "ex:kleisli") "), 恰好只有两个模态算子" $box "和" $dia ":"
    (Ul (Li (&= (app $box $X) $bottom) "当且仅当" (&in $bottom $X) ";")
        (Li (&= (app $dia $X) $top) "当且仅当" (&in $top $X) "."))
    "给定一个类型为" $tau "的非确定性计算" $e "和" $tau "上的一个谓词" (app $A $x) ", 即一个类型为"
    Ω "的项, 那么" (app $box (LetT $x $e (BrT (app $A $x)))) "为真当且仅当" $e
    "的所有可能结果都满足" (app $A $x) "."
    (P "对于带副作用的计算的单子" $T " (见" (Ref "ex:kleisli") "), 有一个算子"
       (Arr $box (^ (@ (&c* Ω $S)) $S) Ω) "可以用来表达Hoare三元组:"
       (Ul (Li (&= (: $box $f) $top) "当且仅当对于所有" (&in $s $S) ", 存在" (&in $s^ $S) "使得"
               (&= (: $f $s) (Pair $top $s^)) (Br)
               "这个算子不满足第二个等价, 因为只有一个方向是有效的, 即"
               (MB (Jd $vdash (Ty $c (T2 Ω)) (&-> (app $gamma (Let $x $c (BrT (app $gamma $x))))
                                                 (app $gamma (Let $x $c $x))))))))
    (P "令" (Arr $P $U Ω) "和" (Arr $Q (&c* $U $U) Ω) "为可存储值上的谓词, " (&in $e (TT $1))
       "为一个类型为" $1 "的计算, 而" (&in (: $x $cm $y) $L) "为位置. 三元组"
       (: (cur0 (app $P $x)) $e (cur0 (appl $Q $x $y))) "的预期含义是"
       (Q "如果在初始状态中" $x "的内容" $u "满足" (app $P $u) ", 那么在最终状态 (即执行" $e
          "之后) 中" $y "的内容" $v "满足" (appl $Q $u $v))
       ". 这一预期含义可以借助模态算子" $box "以及程序构造子" $lookup "和" $update "形式地表达如下:"
       (MB (: $forall $u $: $U $. (&-> (app $P $u)
                                      (app $box (LetT $v (@ (&sc (appl $update $x $u) $e (app $lookup $y)))
                                                      (BrT (appl $Q $u $v)))))))
       "其中" (Arr (&sc $hole $hole) (&c* $TA $TB) $TB) "是导出运算"
       (: (&sc $e_1 $e_2) $defeq (@ (LetT $x $e_1 $e_2))) ", 其中" $x "不在" $e_2 "中自由出现."))
   (P "最后, 我们陈述主定理并概述其证明. 在这样做时, 我们假定读者熟悉范畴论中的非初等概念.")
   ((Theorem #:id "thm:lifting")
    "令" $Cs "为一个小范畴, " $Ch "为" $Cs "上的预层topos, " $Yo "为" $Cs "到" $Ch
    "中的Yoneda嵌入. 那么对于" $Cs "上的每个单子" $Mon ", 存在" $Ch "上的一个单子"
    (tu0 $Th $etah $muh) ", 使得下面的图交换 {原注: 这是一个简化的假设. 就我们的目的而言, "
    "有一个自然同构" (: $sigma $: (&natto (&sc $T $Yo) (&sc $Yo $Th)))
    "就足够了, 但这样一来, 其余的等式就必须修补. 例如, 联系" $eta "和" $etah "的等式将变成"
    (&= (_ $etah (Yo $a)) (&sc (app $Yo (Eta $a)) (_ $sigma $a))) ".}"
    yoneda.svg
    "并且对于所有" (&in $a $Cs) ", 以下等式成立"
    (MB (: (&= (_ $etah (Yo $a)) (app $Yo (Eta $a))) (Txt "&nbsp;,&nbsp;")
           (&= (_ $muh (Yo $a)) (app $Yo (Mu $a)))))
    "此外, 对于" $Cs "上的每个强单子" $SMon ", 存在一个自然变换" $tth ", 使得"
    (tu0 $Th $etah $muh $tth) "是" $Ch "上的一个强单子, 并且对于所有" (&in (: $a $cm $b) $Cs)
    ", 以下等式成立"
    (MB (&= (_ $tth (&cm (Yo $a) (Yo $b))) (app $Yo (Tt $a $b))))
    "其中我们隐含地假定了Yoneda嵌入严格地保持有穷积, 即下面的图交换"
    products.svg
    "并且对于所有" (&in (: $a $cm $b) $Cs) ", 以下等式成立"
    (MB (: (&= (_ $! (Yo $a)) (app $Yo (_ $! $a))) (Txt "&nbsp;,&nbsp;")
           (&= (_^ $pi $i (&cm (Yo $a) (Yo $b))) (app $Yo (_^ $pi $i (&cm $a $b)))))))
   ((Definition #:id "def:kan")
    (B "(" (Cites "Mac71") ")") " 令" (Arr $T $Cs $Ds) "为两个小范畴之间的一个函子, " $As
    "为一个余完备范畴. 那么, " (B "左Kan扩张") (Arr (_^ (Up "L") $T $As) (^ $As $Cs) (^ $As $Ds))
    "是" (^ $As $T) "的左伴随, 并且可以定义如下:"
    (MB (&= (app (app (_^ (Up "L") $T $As) $F) $d) (app (_^ $Colim (: $T $darr $d) $As) (&sc $pi $F))))
    "其中" (Arr $F $Cs $As) ", " (&in $d $Ds) ", " (: $T $darr $d) "是逗号范畴, 其对象是序对"
    (Pair (&in $c $Cs) (Arr $f (: $T $c) $d)) ", " (Arr $pi (: $T $darr $d) $Cs)
    "是投影函子 (把序对" (Pair $c $f) "映射为" $c "), 而" (Arr (_^ $Colim $I $As) (^ $As $I) $As)
    " (其中" $I "是一个小范畴) 是把" $As "中的一个" $I "-图映射为其余极限的函子.")
   (P "下面的命题是" (Cites "MR77") "中定理1.3.10的一个2-范畴的重新表述. "
      "为简单起见, 我们使用2-函子和2-自然变换的严格概念, 尽管我们本应使用伪函子和伪自然变换.")
   ((Proposition #:id "prop:hat")
    "令" $Cat "为小范畴的2-范畴, " $CAT "为局部小范畴的2-范畴, " (Arr $hole $Cat $CAT)
    "为包含2-函子. 那么, 下面的" (Arr (Hat $hole) $Cat $CAT) "是一个2-函子"
    (Ul (Li "如果" $Cs "是一个小范畴, 那么" $Ch "是预层topos" (^ $Set (Op $Cs)))
        (Li "如果" (Arr $T $Cs $Ds) "是一个函子, 那么" $Th "是左Kan扩张" (_^ (Up "L") (Op $T) $Set))
        (Li "如果" (: $sigma $: (&natto $S $T) $: (&-> $Cs $Ds)) "是一个自然变换, 而" (&in $F $Ch)
            ", 那么" (_ (Hat $sigma) $F) "是经由以下一系列步骤对应于" (Id (: $Th $F)) "的自然变换"
            lifting.svg))
    "此外, " (: $Yo $: (&natto $hole (Hat $hole))) "是一个2-自然变换.")
   (P "由于单子是一个2-范畴概念 (参见" (Cites "Str72") "), 2-函子" (Hat $hole) "把" $Cat
      "中的单子映射为" $CAT "中的单子. 于是, " (Ref "thm:lifting") "中关于单子提升的陈述直接由"
      (Ref "prop:hat") "得出. 剩下的就是为小范畴" $Cs "上的一个单子" $Mon "定义张量强度" $tst
      "的提升" $tth ".")
   ((Proposition #:id "prop:lift-strength")
    "如果" $Cs "是一个具有有穷积的小范畴, 而" $T "是" $Cs "上的一个自函子, 那么对于每个自然变换"
    (Arr (Tt $a $b) (&c* $a (: $T $b)) (TT (@ (&c* $a $b)))) ", 存在唯一的自然变换"
    (Arr (_ $tth (&cm $F $G)) (&c* $F (: $Th $G)) (: $Th (@ (&c* $F $G))))
    ", 使得对于所有" (&in (: $a $cm $b) $Cs) "有" (&= (_ $tth (&cm (Yo $a) (Yo $b))) (app $Yo (Tt $a $b))) ".")
   ((proof)
    "每个" (&in $F $Ch) "都同构于余极限" (app (_^ $Colim (: $Yo $darr $F) $Ch) (&sc $pi $Yo))
    " (简记为" (: (_ $Colim $i) $Yo $i) "), 其中" $Yo "是" $Cs "到" $Ch "中的Yoneda嵌入. 类似地, "
    $G "同构于" (: (_ $Colim $j) $Yo $j) ". 两个从" (&c* $Ch $Ch) "到" $Ch "的函子"
    (@ (&c* $hole (: $Th $hole))) "和" (: $Th (@ (&c* $hole $hole)))
    "都保持余极限 (因为" $Th "和" (&c* $hole $F) "都是左伴随), 并且与Yoneda嵌入交换 (因为"
    (&= (app $Yo (&c* $a $b)) (&c* (Yo $a) (Yo $b))) "且" (&= (app $Th (Yo $a)) (app $Yo (: $T $a)))
    "). 因此, " (&c* $F (: $Th $G)) "和" (: $Th (@ (&c* $F $G))) "分别同构于余极限"
    (: (_ $Colim (&cm $i $j)) (&c* (Yo $i) (app $Th (Yo $j)))) "和"
    (: (_ $Colim (&cm $i $j)) (app $Th (&c* (Yo $i) (Yo $j)))) ". 令" $tth
    "为我们要找的自然变换, 那么"
    lifting-strength.svg
    "对于所有" (Arr $f (Yo $i) $F) "和" (Arr $g (Yo $j) $G) " (由" $tth "的自然性和"
    (&= (_ $tth (&cm (Yo $i) (Yo $j))) (app $Yo (Tt $i $j))) ") 交换. {译注: 原文此处写作"
    (Arr $g (Yo $j) $g) ", 应为笔误.} 而恰好存在一个使上面的图交换的态射" (_ $tth (&cm $F $G))
    ", 因为" (setI (Tt $i $j) (&cm $i $j)) "是" $Ch "中同一形状的图之间的一个态射, 而这些图分别有余极限锥"
    (ang0 (: (&c* $f (: $Th $g)) $\| (&cm $f $g))) "和" (ang0 (: (app $Th (&c* $f $g)) $\| (&cm $f $g))) ".")
   ((Remark #:id "rem:lifting")
    "如果" $T "是一个偏计算的单子, 即它由" $Cs "上的一个支配域" $Ms "诱导, 使得"
    (&cong (: (appl (Up "P") $Cs $Ms) (tu0 $a $b)) (Hom $Cs $a (: $T $b))) ", 那么提升" $Th
    "是由" $Ch "上的支配域" (Hat $Ms) "诱导的偏计算的单子, " (Hat $Ms) "是通过把" $Ms
    "提升到预层topos而得到的, 如" (Cites "Ros86") "中所描述的那样. 然而, 对于其他单子, 提升不是"
    (Em "预期") "的那一个. 例如, 如果" $T "是副作用的单子" (^ (@ (&c* $hole $S)) $S) ", 那么" $Th
    " (一般来说) 不是预层topos上的自函子" (^ (@ (&c* $hole (: $Yo $S))) (: $Yo $S)) ".")
   (H2 "结论与进一步的研究")
   (P "本文的主要贡献是计算的范畴论语义, 以及把它扩展到更复杂语言的一般原则 (见"
      (Ref "rem:kock") "和" (Ref "sec:topos") "), 而所给出的形式系统是一个直接的副产品, 容易理解, 也容易与其他演算联系起来.")
   (P "我们的工作只是通过使用范畴论方法论在编程语言研究中所能达到的成果的一个例子, "
      "这种方法论避开无关的句法细节, 转而专注于编程语言背后的重要结构. "
      "我们相信这里有很大的潜力有待开发. 事实上, 在" (Cites "Mog89b")
      "中, 我们给出了阶段区分和程序模块的一个范畴解释, 它可能导致在ADA或ML这样的编程语言中引入高阶模块 (参见"
      (Cites "HMM90") "), 而在" (Cites "Mog89a") "中, 我们基于单子构造子 (即一个范畴" $Cs
      "上的单子的范畴上的自函子) 的想法, 为指称语义提出了一种" (Q "模块化方法") ".")
   (P "元语言还开启了这样的可能性: 发展一种新的可计算函数的逻辑 (参见" (Cites "Sco69")
      "), 它基于计算的抽象语义而不是Domain理论, 以公理化地研究不同的计算概念及其关系. "
      "Crole和Pitts最近的一些工作 (参见" (Cites "CP90")
      ") 考虑了元语言的一种扩展, 它配备了一个针对归纳谓词的逻辑, 超出了等式推理的范围. "
      "一个更有雄心的目标是尝试利用高阶逻辑所提供的能力, 以便基于" (Q (: $T "-模态算子"))
      "的想法 (见" (Ref "def:modal") ") 给出各种程序逻辑的一个一致的解释.")
   (P "计算的语义佐证了这样的观点: (构造性的) 证明和程序相当不相关, "
      "尽管它们都可以借助函数来理解. 事实上, 用于建模逻辑模态的单子 (和余单子), "
      "例如模态逻辑中的可能性和必然性, 或者线性逻辑中的" (Em "why not") "和" (Em "of course")
      ", 通常没有张量强度. 一般来说, 人们应当期望由逻辑提示的类型提供一个更细粒度的类型系统, 而不改变计算的"
      (Em "本性") ".")
   (P "我们已经识别出单子对于建模计算概念是重要的, 但是" (Em "计算单子")
      "似乎有额外的性质, 例如它们有一个张量强度, 并且可能满足单态要求. "
      "很可能还有其他尚待识别的计算单子的性质, 而且没有理由相信这样的性质必须在关于单子的文献中找到.")
   (H3 "致谢")
   (P "我要感谢许多人的建议, 意见和批评, 特别是: R. Amadio, R. Burstall, M. Felleisen, R. Harper, "
      "F. Honsell, M. Hyland, B. Jay, A. Kock, Y. Lafont, G. Longo, R. Milner, A. Pitts, "
      "G. Plotkin, J. Power和C. Talcott.")
   (H2 "参考文献")
   (Bib
    (list "BW85" "M. Barr and C. Wells. Toposes, Triples and Theories. Springer Verlag, 1985.")
    (list "CP90" "R.L. Crole and A.M. Pitts. New foundations for fixpoint computations. In 4th LICS Conf. IEEE, 1990.")
    (list "CS87" "R.L. Constable and S.F. Smith. Partial objects in constructive type theory. In 2nd LICS Conf. IEEE, 1987.")
    (list "CS88" "R.L. Constable and S.F. Smith. Computational foundations of basic recursive function theory. In 3rd LICS Conf. IEEE, 1988.")
    (list "FF89" "M. Felleisen and D.P. Friedman. A syntactic theory of sequential state. Theoretical Computer Science, 69(3), 1989.")
    (list "FFKD86" "M. Felleisen, D.P. Friedman, E. Kohlbecker, and B. Duba. Reasoning with continuations. In 1st LICS Conf. IEEE, 1986.")
    (list "Fou77" "M.P. Fourman. The logic of topoi. In J. Barwise, editor, Handbook of Mathematical Logic, volume 90 of Studies in Logic. North Holland, 1977.")
    (list "GMW79" "M.J.C. Gordon, R. Milner, and C.P. Wadsworth. Edinburgh LCF: A Mechanized Logic of Computation, volume 78 of Lecture Notes in Computer Science. Springer Verlag, 1979.")
    (list "GS89" "C. Gunter and S. Scott. Semantic domains. Technical Report MS-CIS-89-16, Dept. of Comp. and Inf. Science, Univ. of Pennsylvania, 1989. to appear in North Holland Handbook of Theoretical Computer Science.")
    (list "HMM90" "R. Harper, J. Mitchell, and E. Moggi. Higher-order modules and the phase distinction. In 17th POPL. ACM, 1990.")
    (list "HP87" "J.M.E. Hyland and A.M. Pitts. The theory of constructions: Categorical semantics and topos-theoretic models. In Proc. AMS Conf. on Categories in Comp. Sci. and Logic (Boulder 1987), 1987.")
    (list "JP78" "P.T. Johnstone and R. Par&eacute;, editors. Indexed Categories and their Applications, volume 661 of Lecture Notes in Mathematics. Springer Verlag, 1978.")
    (list "Kel82" "G.M. Kelly. Basic Concepts of Enriched Category Theory. Cambridge University Press, 1982.")
    (list "Koc72" "A. Kock. Strong functors and monoidal monads. Archiv der Mathematik, 23, 1972.")
    (list "KR77" "A. Kock and G.E. Reyes. Doctrines in categorical logic. In J. Barwise, editor, Handbook of Mathematical Logic, volume 90 of Studies in Logic. North Holland, 1977.")
    (list "Laf88" "Y. Lafont. The linear abstract machine. Theoretical Computer Science, 59, 1988.")
    (list "LS86" "J. Lambek and P.J. Scott. Introduction to Higher-Order Categorical Logic, volume 7 of Cambridge Studies in Advanced Mathematics. Cambridge University Press, 1986.")
    (list "Mac71" "S. MacLane. Categories for the Working Mathematician. Springer Verlag, 1971.")
    (list "Man76" "E. Manes. Algebraic Theories, volume 26 of Graduate Texts in Mathematics. Springer Verlag, 1976.")
    (list "Mas88" "I.A. Mason. Verification of programs that destructively manipulate data. Science of Computer Programming, 10, 1988.")
    (list "Mog86" "E. Moggi. Categories of partial morphisms and the partial lambda-calculus. In Proceedings Workshop on Category Theory and Computer Programming, Guildford 1985, volume 240 of Lecture Notes in Computer Science. Springer Verlag, 1986.")
    (list "Mog88" "E. Moggi. The Partial Lambda-Calculus. PhD thesis, University of Edinburgh, 1988.")
    (list "Mog89a" "E. Moggi. An abstract view of programming languages. Technical Report ECS-LFCS-90-113, Edinburgh Univ., Dept. of Comp. Sci., 1989. Lecture Notes for course CS 359, Stanford Univ.")
    (list "Mog89b" "E. Moggi. A category-theoretic account of program modules. In Proceedings of the Conference on Category Theory and Computer Science, Manchester, UK, Sept. 1989, volume 389 of Lecture Notes in Computer Science. Springer Verlag, 1989.")
    (list "Mog89c" "E. Moggi. Computational lambda-calculus and monads. In 4th LICS Conf. IEEE, 1989.")
    (list "Mos89" "P. Mosses. Denotational semantics. Technical Report MS-CIS-89-16, Dept. of Comp. and Inf. Science, Univ. of Pennsylvania, 1989. to appear in North Holland Handbook of Theoretical Computer Science.")
    (list "MR77" "M. Makkai and G. Reyes. First Order Categorical Logic. Springer Verlag, 1977.")
    (list "MT89a" "I. Mason and C. Talcott. Programming, transforming, and proving with function abstractions and memories. In 16th Colloquium on Automata, Languages and Programming. EATCS, 1989.")
    (list "MT89b" "I. Mason and C. Talcott. A sound and complete axiomatization of operational equivalence of programs with memory. In POPL 89. ACM, 1989.")
    (list "Plo75" "G.D. Plotkin. Call-by-name, call-by-value and the " $lambda "-calculus. Theoretical Computer Science, 1, 1975.")
    (list "Plo85" "G.D. Plotkin. Denotational semantics with partial functions. Lecture Notes at C.S.L.I. Summer School, 1985.")
    (list "Ros86" "G. Rosolini. Continuity and Effectiveness in Topoi. PhD thesis, University of Oxford, 1986.")
    (list "Sch86" "D.A. Schmidt. Denotational Semantics: a Methodology for Language Development. Allyn &amp; Bacon, 1986.")
    (list "Sco69" "D.S. Scott. A type-theoretic alternative to CUCH, ISWIM, OWHY. Oxford notes, 1969.")
    (list "Sco79" "D.S. Scott. Identity and existence in intuitionistic logic. In M.P. Fourman, C.J. Mulvey, and D.S. Scott, editors, Applications of Sheaves, volume 753 of Lecture Notes in Mathematics. Springer Verlag, 1979.")
    (list "Sco80" "D.S. Scott. Relating theories of the " $lambda "-calculus. In R. Hindley and J. Seldin, editors, To H.B. Curry: essays in Combinarory Logic, lambda calculus and Formalisms. Academic Press, 1980.")
    (list "See87" "R.A.G. Seely. Linear logic, *-autonomous categories and cofree coalgebras. In Proc. AMS Conf. on Categories in Comp. Sci. and Logic (Boulder 1987), 1987.")
    (list "Sha84" "K. Sharma. Syntactic aspects of the non-deterministic lambda calculus. Master's thesis, Washington State University, September 1984. available as internal report CS-84-127 of the comp. sci. dept.")
    (list "SP82" "M. Smith and G. Plotkin. The category-theoretic solution of recursive domain equations. SIAM Journal of Computing, 11, 1982.")
    (list "Str72" "R. Street. The formal theory of monads. Journal of Pure and Applied Algebra, 2, 1972."))
   )))
