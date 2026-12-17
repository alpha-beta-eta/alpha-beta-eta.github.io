#lang racket
(provide iris_gu_p3)
(require SMathML "iris_gu_defs.rkt")
;local notation
(define $Res (It "Res"))
(define $UPred (It "UPred"))
(define $M:ty (Sf "M"))
(define $0:ty (Mn "0"))
(define $1:ty (Mn "1"))
(define $tau_1 (_ $tau $1))
(define $tau_2 (_ $tau $2))
(define $tau^ (&prime $tau))
(define $t_1 (_ $t $1))
(define $t_2 (_ $t $2))
(define $b_1 (_ $b $1))
(define $b_2 (_ $b $2))
(define $P_1 (_ $P $1))
(define $P_2 (_ $P $2))
(define $Q_1 (_ $Q $1))
(define $Q_2 (_ $Q $2))
(define $Phi $Phi:normal)
(define $Gamma:ctx Γ)
(define $models (Mo "&#x22A8;"))
(define (=n n) (^^ $= n))
(define (Eqn n a b) (: a (=n n) b))
(define (EqT t a b) (: a (_ $= t) b))
(define (LamT x t e) (: $lambda (&: x t) $. e))
(define (MuT x t e) (: $mu (&: x t) $. e))
(define (Mu x e) (: $mu x $. e))
(define (∀T x t P) (: $forall (&: x t) $. P))
(define (∃T x t P) (: $exists (&: x t) $. P))
(define (Sem t ty) (DenR (&: t ty) $rho))
(define (SemX t ty x v) (_ (Den (&: t ty)) (: $rho (bra0 (&<- x v)))))
(define (SemP P) (Sem P $iProp))
(define (SemPX P x v) (SemX P $iProp x v))
(define (Lam_ e) (Lam $blank e))
(define (SetN . x*) (curb (: $n $\| (apply : x*))))
(define (SetN2 l1 l2) (curb (: $n $\| (Tab "left" (list l1) (list (Ind 4 l2))))))
(define $bigcap (Mo "&bigcap;" #:attr* '((movablelimits "false"))))
(define $bigcup (Mo "&bigcup;" #:attr* '((movablelimits "false"))))
(define (BigOp op v ty e) (: (Munder op (&in v (Den ty))) e))
(define $fix (It "fix"))
(define (Pi_ i x) (app (_ $pi i) x))
(define (Hdr s) (P (B s)))
;Figure 10
(define fig10-types
  (Tab "right left right left" #:attr* '((columnspacing "0.3em 5em 0.3em") (rowspacing "0.4em"))
       (list (Den $iProp) (: $defeq $iProp:sem) (Den (LaterT $tau)) (: $defeq (LaterT (Den $tau))))
       (list (Den $M:ty) (: $defeq $Res) (Den (&c* $tau_1 $tau_2)) (: $defeq (&c* (Den $tau_1) (Den $tau_2))))
       (list (Den $1:ty) (: $defeq (: Δ (SetE $unit)))
             (Den (&-> $tau $sigma)) (: $defeq (&ne (Den $tau) (Den $sigma))))))
(define fig10-props
  (Tab "right left" #:attr* '((columnspacing "0.3em") (rowspacing "0.5em"))
       (list (SemP $False) (: $defeq (Lam_ $empty)))
       (list (SemP $True) (: $defeq (Lam_ $NN)))
       (list (SemP (EqT $tau $t $u)) (: $defeq (Lam_ (SetN (Eqn $n (Sem $t $tau) (Sem $u $tau))))))
       (list (SemP (&conj $P $Q)) (: $defeq (Lam $a (&cap (app (SemP $P) $a) (app (SemP $Q) $a)))))
       (list (SemP (&disj $P $Q)) (: $defeq (Lam $a (&union (app (SemP $P) $a) (app (SemP $Q) $a)))))
       (list (SemP (&=> $P $Q))
             (: $defeq (Lam $a (SetN2 (: $forall (&cm (&<= $m $n) $b) $.
                                         (&conj (&incl $a $b) (&in $m (Valid $b))) $=>)
                                      (&=> (&in $m (app (SemP $P) $b)) (&in $m (app (SemP $Q) $b)))))))
       (list (SemP (∀T $x $tau $P)) (: $defeq (Lam $a (BigOp $bigcap $v $tau (app (SemPX $P $x $v) $a)))))
       (list (SemP (∃T $x $tau $P)) (: $defeq (Lam $a (BigOp $bigcup $v $tau (app (SemPX $P $x $v) $a)))))
       (list (SemP (&* $P $Q))
             (: $defeq (Lam $a (SetN (: $exists (&cm $b_1 $b_2) $.
                                        (&conj (Eqn $n $a (&d* $b_1 $b_2))
                                               (&in $n (app (SemP $P) $b_1))
                                               (&in $n (app (SemP $Q) $b_2))))))))
       (list (SemP (&wand $P $Q))
             (: $defeq (Lam $a (SetN2 (: $forall (&cm (&<= $m $n) $b) $. (&in $m (Valid (&d* $a $b))) $=>)
                                      (&=> (&in $m (app (SemP $P) $b)) (&in $m (app (SemP $Q) (&d* $a $b))))))))
       (list (SemP (OwnG $t)) (: $defeq (Lam $b (SetN (&incln $n (Sem $t $M:ty) $b)))))
       (list (SemP (Valid $t)) (: $defeq (Lam_ (Valid (Sem $t $M:ty)))))
       (list (SemP (Pers $P)) (: $defeq (Lam $a (app (SemP $P) (Core $a)))))
       (list (SemP (BUpd $P))
             (: $defeq (Lam $a (SetN2 (: $forall (&cm (&<= $m $n) $c) $. (&in $m (Valid (&d* $a $c))) $=>)
                                      (: $exists $b $. (&conj (&in $m (Valid (&d* $b $c))) (&in $m (app (SemP $P) $b))))))))
       (list (SemP (Mu $x $t)) (: $defeq (app (_ $fix (Den $tau)) (Lam $u (SemX $t $iProp $x $u)))))
       (list (SemP (Later $P)) (: $defeq (Lam $a (SetN (&disj (&= $n $0) (&in (&- $n $1) (app (SemP $P) $a)))))))))
(define fig10-terms
  (Tab "right left" #:attr* '((columnspacing "0.3em") (rowspacing "0.4em"))
       (list (Sem $x $tau) (: $defeq (app $rho $x)))
       (list (Sem (LamT $x $tau $t) (&-> $tau $sigma)) (: $defeq (Lam $u (SemX $t $sigma $x $u))))
       (list (Sem (app $t $u) $sigma) (: $defeq (app (Sem $t (&-> $tau $sigma)) (Sem $u $tau))))
       (list (Sem $unit $1:ty) (: $defeq $unit))
       (list (Sem (Next $t) (LaterT $tau)) (: $defeq (Next (Sem $t $tau))))
       (list (Sem (tu0 $t_1 $t_2) (&c* $tau_1 $tau_2)) (: $defeq (tu0 (Sem $t_1 $tau_1) (Sem $t_2 $tau_2))))
       (list (Sem (Pi_ $i $t) (_ $tau $i)) (: $defeq (Pi_ $i (Sem $t (&c* $tau_1 $tau_2)))))
       (list (Sem $a $M:ty) (: $defeq $a))
       (list (Sem (Core $t) $M:ty) (: $defeq (Core (Sem $t $M:ty))))
       (list (Sem (&d* $t $u) $M:ty) (: $defeq (&d* (Sem $t $M:ty) (Sem $u $M:ty))))))
;Figure 11
(define (Ax label . x) (apply Rule label x))
(define fig11
  (list
   (Hdr "等词的定律.")
   (MB (Rules
        (list (Ax "eq-refl" (&vdash $True (EqT $tau $x $x)))
              (Ax "eq-leibniz" (&vdash (EqT $tau $x $y) (&=> (app $Phi $x) (app $Phi $y)))))
        (list (Ax "eq-next" (&dashvdash (EqT (LaterT $tau) (Next $x) (Next $y)) (Later (@ (EqT $tau $x $y))))))))
   (Hdr "(仿射)成束蕴涵的定律.")
   (MB (Rules
        (list (Lines (&dashvdash (&* $True $P) $P)
                     (&vdash (&* $P $Q) (&* $Q $P))
                     (&vdash (&* (@ (&* $P $Q)) $R) (&* $P (@ (&* $Q $R)))))
              (Ax (RLabel $* "-mono") (&vdash $P_1 $Q_1) (&vdash $P_2 $Q_2) (&vdash (&* $P_1 $P_2) (&* $Q_1 $Q_2))))
        (list (Ax (RLabel $wand "-intro") (&vdash (&* $P $Q) $R) (&vdash $P (&wand $Q $R)))
              (Ax (RLabel $wand "-elim") (&vdash $P (&wand $Q $R)) (&vdash (&* $P $Q) $R)))))
   (Hdr "资源与有效性的定律.")
   (MB (Rules
        (list (Ax "own-op" (&dashvdash (&* (OwnG $a) (OwnG $b)) (OwnG (&d* $a $b))))
              (Ax "own-unit" (&vdash $True (OwnG $varepsilon))))
        (list (Ax "own-core" (&vdash (OwnG $a) (Pers (OwnG (Core $a)))))
              (Ax "own-valid" (&vdash (OwnG $a) (Valid $a))))
        (list (Ax "valid-op" (&vdash (Valid (&d* $a $b)) (Valid $a)))
              (Ax "valid-persistent" (&vdash (Valid $a) (Pers (Valid $a)))))))
   (Hdr "基本更新模态的定律.")
   (MB (Rules
        (list (Ax "upd-mono" (&vdash $P $Q) (&vdash (BUpd $P) (BUpd $Q)))
              (Ax "upd-intro" (&vdash $P (BUpd $P))))
        (list (Ax "upd-trans" (&vdash (BUpd (BUpd $P)) (BUpd $P)))
              (Ax "upd-frame" (&vdash (&* $Q (BUpd $P)) (BUpd (@ (&* $Q $P))))))
        (list (Ax "upd-update" (&fpu $a $B) (&vdash (OwnG $a) (BUpd (: $exists (&in $b $B) $. (OwnG $b))))))))
   (Hdr "持续模态的定律.")
   (MB (Rules
        (list (Ax (RLabel $pers "-mono") (&vdash $P $Q) (&vdash (Pers $P) (Pers $Q)))
              (Ax (RLabel $pers "-idemp") (&vdash (Pers $P) (Pers (Pers $P)))))
        (list (Ax (RLabel $pers "-elim") (&vdash (Pers $P) $P))
              (Ax (RLabel $pers "-conj") (&vdash (&conj (Pers $P) $Q) (&* (Pers $P) $Q))))
        (list (Lines (&vdash (: $forall $x $. (Pers $P)) (Pers (: $forall $x $. $P)))
                     (&vdash (Pers (: $exists $x $. $P)) (: $exists $x $. (Pers $P)))))))
   (Hdr "later模态的定律.")
   (MB (Rules
        (list (Ax (RLabel $later "-mono") (&vdash $P $Q) (&vdash (Later $P) (Later $Q)))
              (Ax "L&ouml;b" (&vdash (@ (&=> (Later $P) $P)) $P)))
        (list (Lines (&dashvdash (Later (@ (&* $P $Q))) (&* (Later $P) (Later $Q)))
                     (&dashvdash (Pers (Later $P)) (Later (Pers $P))))
              (Lines (&vdash (: $forall $x $. (Later $P)) (Later (: $forall $x $. $P)))
                     (&vdash (Later (: $exists $x $. $P)) (&disj (Later $False) (: $exists $x $. (Later $P))))))))
   (Hdr "永恒命题的定律.")
   (MB (Rules
        (list (Ax (RLabel $later "-timeless") (&vdash (Later $P) (&disj (Later $False) (@ (&=> (Later $False) $P))))))
        (list (Ax (RLabel $later "-own") (&vdash (Later (OwnG $a))
                                                 (: $exists $b $. (&conj (OwnG $b) (Later (@ (EqT $M:ty $a $b))))))))))))
(define $T:ofe (It "T"))
(define $ag (Ctor "ag"))
(define (Ag x) (app $ag x))
(define $nvdash (Mo "&#x22AC;"))
(define (&nvdash a b) (: a $nvdash b))
(define $bvs (Mover $vs (Mo "&#x2D9;")))
(define (BVS P Q) (: P $bvs Q))
(define $inhabited (Sf "inhabited"))
(define (FixT f) (: (_ $fix $T:ofe) f))
(define $phi:fo (Mi "&phi;"))
(define (&iff a b) (: a (Mo "&Longleftrightarrow;") b))
(define (UpdLaterN φ) (: (^ (@ (: $bupd $later)) $n) φ))
;local notation
(define $sigma^ (&prime $sigma))
(define $sigma_2 (_ $sigma $2))
(define $sigma_n (_ $sigma $n))
(define $e^ (&prime $e))
(define $e_n (_ $e $n))
(define $v^ (&prime $v))
(define $T_1 (_ $T $1))
(define $T_2 (_ $T $2))
(define $T^ (&prime $T))
(define (Vec x) (Mover x (Mo "&rarr;")))
(define $ef (_ (Vec $e) $f))
(define (Arr s) (_ (Mo "&rarr;") (Sf s)))
(define $->h (Arr "h"))
(define $->t (Arr "t"))
(define $->tp (Arr "tp"))
(define (Red cfg arr res) (: cfg arr res))
(define (Cfg . x*) (apply tu0 x*))
(define (HeapUpd s l v) (: s (bra0 (&<- l v))))
(define (Red. e s) (appl $red e s))
(define $semi (Mo ";"))
(define $cdots (Mo "&ctdot;"))
(define (WpV e v Q) (Wp e (Bind v Q)))
(define (HtPhi P e Phi) (split2 (cur0 P) e (cur0 Phi)))
(define (Law f l) (list f "" "" (RLabel l)))
(define (If . x*) (apply : (Mtext "若&nbsp;") x*))
(define $unitv (Mrow $lp0 $rp0))
(define (AppU f) (: f $af $unitv))
(define (RNx . x*)
  (keyword-apply Span '(#:attr*) '(((class "small-caps"))) x*))
;a derivation step: premise over conclusion, labelled on the right
(define (Step label prem concl)
  (Mtable #:attr* '((columnalign "center left") (columnspacing "0.3em"))
          (Mtr (Mtd (~ #:attr* '((displaystyle "true")) prem concl))
               (Mtd (RLabel label)))))
(define $goalQ (&* (&= $unitv $unitv) (&\|-> $ell $w) $Q))
;the syntax of the language (repeated from section 2)
(define syntax-table
  (Tab "left"
       (list (&in $v $Val) $::=
             (: (&\| $unitv $z $true:k $false:k $ell (Lam $x $e) $..h) $quad (@ (&in $z $ZZ))))
       (list (&in $e $Expr) $::=
             (&\| $v $x (app $e_1 $e_2) (Fork $e) (Assert $e)))
       (list "" "" (: $\| (&\| (Alloc $e) (Deref $e) (Store $e_1 $e_2) (CAS $e $e_1 $e_2) $..h)))
       (list (&in $K $Ctx) $::=
             (&\| $bullet (app $K $e) (app $v $K) (Assert $K) (Alloc $K) (Deref $K)
                  (Store $K $e) (Store $v $K)))
       (list "" "" (: $\| (&\| (CAS $K $e_1 $e_2) (CAS $v $K $e_2) (CAS $v $v_1 $K) $..h)))))
;Figure 12
(define fig12
  (list
   (P (B "头归约."))
   (MB (Tab "right left left" #:attr* '((columnspacing "0.3em 3em") (rowspacing "0.3em"))
            (list (Cfg (app (@ (Lam $x $e)) $v) $sigma) (: $->h (Cfg (Subst $e $v $x) $sigma $varepsilon)) "")
            (list (Cfg (Fork $e) $sigma) (: $->h (Cfg $unitv $sigma $e)) "")
            (list (Cfg (Assert $true:k) $sigma) (: $->h (Cfg $unitv $sigma $varepsilon)) "")
            (list (Cfg (Alloc $v) $sigma) (: $->h (Cfg $ell (HeapUpd $sigma $ell $v) $varepsilon))
                  (If (&= (app $sigma $ell) $bottom)))
            (list (Cfg (Deref $ell) $sigma) (: $->h (Cfg $v $sigma $varepsilon))
                  (If (&= (app $sigma $ell) $v)))
            (list (Cfg (Store $ell $w) $sigma) (: $->h (Cfg $unitv (HeapUpd $sigma $ell $w) $varepsilon))
                  (If (&= (app $sigma $ell) $v)))
            (list (Cfg (CAS $ell $v $w) $sigma) (: $->h (Cfg $true:k (HeapUpd $sigma $ell $w) $varepsilon))
                  (If (&= (app $sigma $ell) $v)))
            (list (Cfg (CAS $ell $v $w) $sigma) (: $->h (Cfg $false:k $sigma $varepsilon))
                  (If (&!= (app $sigma $ell) $bottom) (Mtext "&nbsp;且&nbsp;") (&!= (app $sigma $ell) $v)))))
   (P (B "线程局部归约与线程池归约."))
   (MB (Rules
        (list (Rule #f (Red (Cfg $e $sigma) $->h (Cfg $e^ $sigma^ $ef))
                    (Red (Cfg (Plug $K $e) $sigma) $->t (Cfg (Plug $K $e^) $sigma^ $ef)))
              (Rule #f (Red (Cfg $e $sigma) $->t (Cfg $e^ $sigma^ $ef))
                    (Red (Cfg (: $T_1 $semi $e $semi $T_2) $sigma) $->tp
                         (Cfg (: $T_1 $semi $e^ $semi $T_2 $semi $ef) $sigma^))))))))
;Figure 13
(define fig13
  (Laws
   (Law (&vdash (&* (@ (: $forall $v $. (&wand (app Φ $v) (app Ψ $v)))) (Wp $e Φ)) (Wp $e Ψ)) "(wp-wand)")
   (Law (&vdash (app Φ $v) (Wp $v Φ)) "(wp-val)")
   (Law (&vdash (WpV $e $v (Wp (Plug $K $v) Φ)) (Wp (Plug $K $e) Φ)) "(wp-bind)")
   (Law (&vdash (&* (Later (AppU Φ)) (Later (WpV $e $v $True))) (Wp (Fork $e) Φ)) "(wp-fork)")
   (Law (&vdash (Later (AppU Φ)) (Wp (Assert $true:k) Φ)) "(wp-assert)")
   (Law (&vdash (Later (Wp (Subst $e $v $x) Φ)) (Wp (: (@ (Lam $x $e)) $v) Φ)) (: "(wp-" $lambda ")"))
   (Law (&vdash (Later (@ (: $forall $ell $. (&wand (&\|-> $ell $v) (app Φ $ell))))) (Wp (Alloc $v) Φ)) "(wp-alloc)")
   (Law (&vdash (&* (&\|-> $ell $v) (Later (@ (&wand (&\|-> $ell $v) (app Φ $v))))) (Wp (Deref $ell) Φ)) "(wp-load)")
   (Law (&vdash (&* (&\|-> $ell $v) (Later (@ (&wand (&\|-> $ell $w) (AppU Φ))))) (Wp (@ (Store $ell $w)) Φ)) "(wp-store)")
   (Law (&vdash (&* (&\|-> $ell $v) (Later (@ (&wand (&\|-> $ell $w) (app Φ $true:k))))) (Wp (CAS $ell $v $w) Φ)) "(wp-cas-suc)")
   (Law (&vdash (&conj (&!= $v $v^) (&* (&\|-> $ell $v) (Later (@ (&wand (&\|-> $ell $v) (app Φ $false:k))))))
                (Wp (CAS $ell $v^ $w) Φ)) "(wp-cas-fail)")))
(define derivation
  (Step "wp-store"
        (Step (: (RLabel $* "-mono") ", " (RLabel $later "-intro"))
              (Step (RLabel $wand "-intro")
                    (Step (RLabel $* "-mono")
                          (&vdash $P $Q)
                          (&vdash (&* $P (&\|-> $ell $w)) $goalQ))
                    (&vdash $P (&wand (&\|-> $ell $w) $goalQ)))
              (&vdash (&* (&\|-> $ell $v) $P) (&* (&\|-> $ell $v) (Later (@ (&wand (&\|-> $ell $w) $goalQ))))))
        (&vdash (&* (&\|-> $ell $v) $P) (WpV (@ (Store $ell $w)) $r (&* (&= $r $unitv) (&\|-> $ell $w) $Q)))))
;the first-stage definition of weakest preconditions
(define wp-def1
  (Tab "right left left" #:attr* '((columnspacing "0.3em 3em"))
       (list (Wp $e Φ) (: $defeq (@ (&conj (&in $e $Val) (app Φ $e)))) (Mtext "(返回值)"))
       (list ""
             (Ind 1 (: $disj
                       (pare (Tab "left left" #:attr* '((columnspacing "3em"))
                                  (list (&conj (&notin $e $Val) (: $forall $sigma $. (Red. $e $sigma)))
                                        (Mtext "(安全性)"))
                                  (list (: $conj (Later (: $forall (&cm $e_2 $sigma_2) $.
                                                           (&wand (pare (Red (Cfg $e $sigma) $->t (Cfg $e_2 $sigma_2 $varepsilon)))
                                                                  (Wp $e_2 Φ)))))
                                        (Mtext "(保持性)"))))))
             "")))
(define (E^ i) (_^ $e i $prime))
(define $e^_1 (E^ $1))
(define $e^_2 (E^ $2))
(define $e^_i (E^ $i))
(define $e^_j (E^ $j))
(define $e^_n (E^ $n))
(define $e^_m (E^ $m))
(define (->tp^ k) (_^ (Mo "&rarr;") (Sf "tp") k))
(define (Sing l v) (bra0 (&<- l v)))
(define $Loc:it (It "Loc"))
(define $Ex:ra (Sc "Ex"))
(define $Auth:ra (Sc "Auth"))
(define $Auth:sf (Sf "Auth"))
(define $ex (Ctor "ex"))
(define (Ex x) (app $ex x))
(define $heapfm (&fin $Loc:it (app $Ex:ra $Val)))
(define $gHEAP (_ $gamma (Sc "heap")))
(define $auth:o (Mo "&#x25CF;" #:attr* '((lspace "0") (rspace "0.15em"))))
(define $frag:o (Mo "&#x25CB;" #:attr* '((lspace "0") (rspace "0.15em"))))
(define (Auth a) (: $auth:o a))
(define (Frag a) (: $frag:o a))
(define (OwnH a) (Own a $gHEAP))
(define (Blue x) `(mstyle ((mathcolor "#2a6fdb")) ,x))
(define (BlueT . x*) `(span ((style "color: #2a6fdb")) ,@x*))
(define $Dom (Rm "dom"))
(define $bigsep (Mo "&#x2217;" #:attr* '((largeop "true") (stretchy "false") (mathsize "1.6em"))))
(define (BigSep under body) (: (_ $bigsep under) body))
(define (UpdLater k) (^ (@ (: $bupd $later)) k))
(define $x_1 (_ $x $1))
(define $x_2 (_ $x $2))
(define $P^ (&prime $P))
(define $Q^ (&prime $Q))
(define $pointsto-def (OwnH (Frag (Sing $ell $v))))
;the definitions of wp in stages 2 and 3 (changes w.r.t. the previous stage in blue)
(define (wp-def stage)
  (define st3? (>= stage 3))
  (define (B? x) (if (= stage 2) (Blue x) x))
  (define (F? x) (if st3? (Blue x) x))
  (define step
    (pare (Red (Cfg $e $sigma) $->t (Cfg $e_2 $sigma_2 (if st3? (F? $ef) $varepsilon)))))
  (define post
    (pare (apply &* (B? (OwnH (Auth $sigma_2))) (Wp $e_2 Φ)
                 (if st3? (list (F? (BigSep (&in $e^ $ef) (WpV $e^ $v $True)))) '()))))
  (define binders (apply &cm $e_2 $sigma_2 (if st3? (list (F? $ef)) '())))
  (define pres-rows
    (list (list (: $conj (Later (: $forall binders $. step $wand (B? $bupd)))))
          (list (Ind 2 post))))
  (Tab "right left" #:attr* '((columnspacing "0.3em"))
       (list (Wp $e Φ) (: $defeq (@ (&conj (&in $e $Val) (: (B? $bupd) (app Φ $e))))))
       (list ""
             (Ind 1 (: $disj
                       (pare (&conj (&notin $e $Val)
                                    (: $forall $sigma $.
                                       (B? (: (OwnH (Auth $sigma)) $wand $bupd))
                                       (pare (apply Tab "left" (list (Red. $e $sigma)) pres-rows))))))))
       (list (&\|-> $ell $v) (: $defeq $pointsto-def))))
(define iris_gu_p3
  (list
   (H2. "Iris基础逻辑" #:id "sec-5")
   (P "既然我们已经掌握了命题的语义域" $iProp:sem ", 我们就可以把逻辑的原始联结词定义为该域的元素. "
      "如前所述, Iris试图使基础逻辑尽可能地小. 特别地, 基础逻辑没有程序的概念, 也不提供任何用来推理程序的原始联结词 -- "
      (Ref "sec-2") "中介绍的许多联结词在基础逻辑中都是缺失的. 在" (Ref "sec-6") "和" (Ref "sec-7")
      "中, 我们将展示如何仅用基础逻辑的命题, 在逻辑之内定义这些缺失的联结词.")
   (P "正如高阶逻辑的文法通常的那样, Iris的文法本质上是简单类型" $lambda "演算, 配备了一些原始类型 (其中最有意思的当然是逻辑命题的类型"
      $iProp ") 以及作用于这些类型之上的原始项. "
      "{原注: 注意, 我们用" $iProp "表示Iris中命题的" (Em "类型") ", 而用" $iProp:sem
      "表示用来解释它们的语义域.} "
      "下面的文法既定义了逻辑的有效类型, 也定义了它的项. "
      "{原注: 注意, 我们分别用相似的记号" (LamT $x $tau $t) "和" (Lam $x $e)
      "表示Iris逻辑的项和我们的编程语言中的" $lambda "抽象. 从上下文中总是应该能看清所使用的是哪一种概念.} "
      "我们用" (&cm $P $Q $..h) "作为命题项的元变量, 用" (&cm $t $u $..h) "作为任意类型的一般项的元变量."
      (MB (Tab "right center left" #:attr* '((rowspacing "0.4em"))
               (list $tau $::= (&\| $M:ty $iProp $0:ty $1:ty (LaterT $tau) (&c* $tau $tau) (&+ $tau $tau) (&-> $tau $tau) $..h))
               (list (&cm $t $u $P $Q) $::=
                     (&\| $x (Next $t) (LamT $x $tau $t) (app $t $u) $a (Core $t) (&d* $t $u) (MuT $x $tau $t)))
               (list "" "" (: $\| (&\| $False $True (EqT $tau $t $u) (&=> $P $Q) (&conj $P $Q) (&disj $P $Q) (&* $P $Q) (&wand $P $Q))))
               (list "" "" (: $\| (&\| (∃T $x $tau $P) (∀T $x $tau $P) (OwnG $t) (Valid $t) (Pers $P) (Later $P) (BUpd $P) $..h))))))
   (P "我们省略了和类型, 积类型, 单位类型与空类型的通常的引入项 (如果适用的话) 和消去项. "
      "我们也不展示良类型判断" (&vdash $Gamma:ctx (&: $t $tau)) "的定义, 其中" $Gamma:ctx
      "为自由变量指派类型. 它大体上是标准的, 唯一的例外是对递归谓词的一个限制: 它们必须是" (Em "受守卫的") ". 在"
      (Mu $x $t) "中, 变量" $x "只能在later (" $later ") 模态之下出现在" $t "中.")
   (P "类型" $M:ty "是用来参数化Iris的那个有单位元的相机的元素的类型, 而项" $a
      "让我们可以在逻辑之内使用任何有单位元的相机元素.")
   (P "上面的省略号暗示着使用者可以用额外的类型和项来扩展逻辑. 形式地说, 使用者挑选一个由他们想要添加到逻辑中的类型, 项和证明规则构成的"
      (Em "签名") ", 例如为了能够谈论列表并推理它们的性质. 技术附录中形式地阐明了这一点. "
      "在下文中, 我们假定像集合, 列表等这样的标准类型以及它们的运算和性质都被恰当地反映到了逻辑之中.")
   (P "类型的语义解释函数" (Den $hole) "以及变量指派" $rho "下类型为" $tau "的项的语义解释函数"
      (DenR (&: $hole $tau) $rho) "在" (Ref "fig-10") "中给出. 注意, 每个逻辑联结词的解释都伴随着一个证明义务: 即验证"
      $UPred "的附加条件, 如" (Ref "sec-4.5") "中所阐明的那样.")
   ((Figure* #:id "fig-10")
    "Iris基础逻辑的语义解释."
    (MB fig10-types)
    (MB fig10-props)
    (MB fig10-terms))
   (P "重要的是要注意, 函数" (&-> $tau $tau^) "被解释为非扩张函数" (&ne (Den $tau) (Den $tau^))
      ". 特别地, 这意味着规则" (RN "eq-leibniz") " (它让我们可以以等量代换等量) 中的谓词" $Phi
      "被解释为一个非扩张函数" (&ne (Den $tau) $iProp:sem) ". 非扩张性对于论证这条规则的合理性是至关重要的. "
      "此外, 由于函数被解释为非扩张函数, 有必要确立映射" (SemP $P) "关于变量指派" $rho "是非扩张的.")
   (apply (Figure* #:id "fig-11")
          "Iris基础逻辑的证明规则."
          fig11)
   (P "逻辑可证性判断" (&vdash $P $Q)
      "{原注: 完整的判断形如" (: $Gamma:ctx $\| (&vdash $P $Q)) ". 不过, 由于" $Gamma:ctx
      "只在关于量词的规则中起作用, 我们把它省略了.} 的规则展示在" (Ref "fig-11") "中. 这里, "
      (&dashvdash $P $Q) "是同时有" (&vdash $P $Q) "和" (&vdash $Q $P)
      "的简写. 模型的定义与逻辑之间的联系由下面这个关键定理建立:")
   ((Theorem* #:id "thm-3")
    (B "(语义模型的可靠性)")
    (MB (&=> (@ (&vdash $P $Q)) (: (Den $P) $models (Den $Q)))))
   (P "这个定理说的是, 如果一个判断可以用规则导出, 那么所涉及的命题的语义解释在语义模型中由蕴涵 (如"
      (Ref "sec-4.5") "中所定义的那样) 联系起来.")
   (P "现在我们将更详细地考察基本联结词的证明规则和模型. 我们不讨论直觉主义高阶逻辑的普通联结词, "
      "它们的模型 (在" (Ref "fig-10") "中给出) 和规则 (展示在技术附录中) 都是标准的. "
      "余下的联结词和证明原理大致分为两类: 处理资源所有权的 (" (Ref "sec-5.1") "至" (Ref "sec-5.4")
      ") 以及与步索引相关的 (" (Ref "sec-5.5") "至" (Ref "sec-5.7") ").")
   (H3. "分离逻辑" #:id "sec-5.1")
   (P "成束蕴涵 (O&rsquo;Hearn &amp; Pym, 1999) 的联结词" $* "和" $wand
      "使我们的基础逻辑成为一个分离逻辑: 它们使我们能够推理" (Em "资源的所有权") ". 关键之处在于, " (&* $P $Q)
      "描述的是对这样一个资源的所有权: 它可以被" (Em "分离") "为两个不相交的部分, 一个满足" $P ", 另一个满足" $Q
      ". 这与" (&conj $P $Q) "形成对比, 后者描述的是对一个同时满足" $P "和" $Q "的资源的所有权.")
   (P "例如, 考虑一个并发程序中由不同线程所拥有的资源. 由于这些线程是并发运行的, 它们的所有权" (Em "不相交") "是至关重要的. "
      "因此, 分离合取是组合并发线程的所有权的自然运算符.")
   (P "然而, 注意基础逻辑并没有" (Q "线程") "或" (Q "程序") "的概念, 而只有" (Em "分离") "的概念. 归根结底, 逻辑并不在乎"
      (Q "谁") "拥有所考虑的资源; 它只关心推理所有权的后果, 以及所有权如何能够不相交地合并和拆分. "
      "与线程的联系将在我们在基础逻辑中编码Hoare三元组时建立 (见" (Ref "sec-6.3") "和" (Ref "sec-7.3") ").")
   (P "与分离合取一起, 我们还有第二种形式的蕴涵: " (Em "魔杖") (&wand $P $Q) ". 它描述的是对" (Q $Q "减去" $P)
      "的所有权, 即它描述的是这样的资源: 如果你 (不相交地) 加上满足" $P "的资源, 你就得到满足" $Q "的资源.")
   (P "这与蕴涵" (&=> $P $Q) "形成对比, 在那里, 我们不是加上一个满足" $P "的不相交的资源, 而是要求同一个资源额外地 (在"
      (Q "普通") "合取的意义上) 满足" $P ". 换言之, 为了消去一个蕴涵, 我们使用规则"
      (&vdash (&conj $P (@ (&=> $P $Q))) $Q) ", 但为了消去一个魔杖, 我们需要要求分离合取, 如"
      (&vdash (&* $P (@ (&wand $P $Q))) $Q) ".")
   (P "分离合取的模型是直觉主义分离逻辑通常的那一个 (Reynolds, 2000), 只是为了步索引的设定稍作了调整. "
      "正如在Kripke语义 (Kripke, 1965) 中通常的那样, 蕴涵和魔杖都必须关于更小的步索引和更大的资源是封闭的.")
   (H3. "资源所有权" #:id "sec-5.2")
   (P (OwnG $a) "联结词的目的是断言对资源" (&: $a $M:ty) "的所有权. 回想一下, " $M:ty
      "被解释为一个有单位元的相机" $Res ", 即用来参数化Iris的资源, 因此使用者可以决定他们想要拥有何种幽灵所有权.")
   (P "由于" $Res "是一个有单位元的相机, 我们可以使用步索引的包含" (^^ $incl $n) " (" (RN "camera-incln")
      ") 来把" (OwnG $a) "的模型定义为" (Q "当前的资源至少是" $a) ":"
      (MB (&defeq (SemP (OwnG $t)) (Lam $b (SetN (&incln $n (Sem $t $M:ty) $b)))))
      "注意, 资源应该" (Em "至少") "是" $a ", 而不是" (Em "恰好") "是" $a "; 正是这一点使我们的逻辑是仿射的, 另见"
      (Ref "sec-9.5") ".")
   (P "命题" (OwnG $a) "构成了我们的逻辑中" (Q "原始") "形式的所有权, 之后可以用前面描述的联结词把它组合成更有意思的命题. "
      "关于所有权最重要的事实是, 分离合取把RA的复合运算符" (Q "反映") "到了逻辑之中 (" (RN "own-op") ").")
   (P "除了" (OwnG $a) "联结词之外, 我们还有原始联结词" (Valid $a)
      ", 它把相机元素的步索引有效性反映到逻辑之中. 注意, 所有权与有效性是有联系的: 规则" (RN "own-valid")
      "说的是只有有效的元素才能被拥有.")
   (H3. "持续模态与持续资源" #:id "sec-5.3")
   (P "在" (Ref "sec-2.3") "中, 我们解释了有些命题是" (Em "持续的")
      ", 意思是它们永远成立, 并且可以被任意地复制. 例如, 有效性, 相等以及对一个核的所有权都是持续的命题. "
      "这种持续的概念在Iris中是借助" (Em "持续") "模态" $pers "来表达的.")
   (P (Em "持续") "模态" (Pers $P) "的目的是说" $P "成立而" (Em "不断言任何独占的所有权") ". 其建模方式是, 定义" (Pers $P)
      "对某个资源" $a "成立, 如果" $P "对" (Core $a) ", 即" $a "的核, 成立:"
      "{原注: 记住" $Res "有一个单位元, 因此" (Core $hole) "是一个全函数.}"
      (MB (&defeq (SemP (Pers $P)) (Lam $a (app (SemP $P) (Core $a)))))
      "因此, 假设" (Pers $P) "可以被任意多次地使用, 即不能被" (Q "用光") " -- 它是持续的. 现在我们可以" (Em "定义") "一个命题是持续的是什么意思了:"
      (MB (&defeq (Persistent $P) (&vdash $P (Pers $P)))))
   (P "只使用" (Ref "fig-11") "中的规则, 很容易验证有效性" (Valid $a) ", 相等" (&= $t $u) ", 对一个核的所有权"
      (OwnG (Core $a)) "以及持续模态" (Pers $P) "本身都是持续的. 此外, 很容易验证任何持续命题" $P "都享有: "
      (&<=> (&* $P $P) $P (Pers $P)) "以及" (&<=> (&* $P $Q) (&conj $P $Q)) ".")
   (P "持续模态比仅仅有一个持续命题的概念提供了更多的灵活性: 我们利用这种灵活性来定义视图转移 (" (Ref "sec-7.2")
      ") 和Hoare三元组 (" (Ref "sec-6") "), 使得它们是持续的. 目前, 我们先给出一个简单的预告.")
   (P "考虑命题" (&wand $P $Q) ". 一般而言, 这个命题只能被应用 (以产生结果" $Q
      ") 一次, 因为它的证明可能依赖于某个被独占地拥有的资源. 然而, 我们可以使用持续模态来" (Q "标记")
      (&wand $P $Q) "的证明不依赖于任何独占的所有权. 这就产生了" (Pers (@ (&wand $P $Q)))
      ", 它是一个持续的" (Q "事实") ", 可以被复制并重复地应用.")
   (P "显然, 这样做的代价是, 在证明" (Pers (@ (&wand $P $Q)))
      "时, 我们不能利用周围上下文中任何非持续的假设. 下面这条导出的" $pers
      "引入规则见证了这一点, 它只允许在上下文是持续的时候引入持续模态" $pers ":"
      (MB (Rule (RLabel $pers "-intro") (&vdash (Pers $P) $Q) (&vdash (Pers $P) (Pers $Q))))
      "事实上, 这恰好就是线性逻辑中" (Mo "!") "的通常的引入规则. (对于Iris, 我们挑选的是使用"
      (RN "&#x25A1;-mono") "和" (RN "&#x25A1;-idemp") "的等价表述, 但二者是等价的.) 换言之, 持续模态非常像"
      (Mo "!") ", 只不过它支持更多的运算 (" (RN "&#x25A1;-conj") "以及与量词交换).")

   (H3. "基本更新模态" #:id "sec-5.4")
   (P "到目前为止, 资源都是" (Em "静态的") ": 基础逻辑提供了命题, 用来推理你所拥有的资源, 这种所有权的后果, 以及所有权如何能够被不相交地分离. "
      "所缺少的是一种" (Em "改变") "当前资源的方式. 正如" (Ref "sec-2.1") "中所讨论的, 资源更新的自然概念就是" (Em "保框更新") ".")
   (P (Em "(基本)更新模态") (BUpd $P) "的目的是把保框更新反映到逻辑之中. 因此, 命题" (BUpd $P) "对某个资源" $a
      "成立, 如果从" $a "出发我们可以进行一个保框更新, 到达某个满足" $P "的" $b ":"
      (MB (&defeq (SemP (BUpd $P))
                  (Lam $a (SetN2 (: $forall (&cm (&<= $m $n) $c) $. (&in $m (Valid (&d* $a $c))) $=>)
                                 (: $exists $b $. (&conj (&in $m (Valid (&d* $b $c))) (&in $m (app (SemP $P) $b))))))))
      "更新模态" (BUpd $P) "在逻辑之内提供了一种方式, 用来谈论在对我们" (Em "确实拥有") "的东西进行一次更新之后我们" (Em "可能拥有") "的资源.")
   (P "规则" (RN "upd-update") "见证了" $bupd "模态与保框更新之间的关系, 而" $bupd "其余的证明规则本质上说的是"
      $bupd "是一个关于分离合取的" (Em "强单子") " (Kock, 1970, 1972).")
   (P "这引出了对基本更新模态的另一种解释: 我们可以把" (BUpd $P) "看作一个" (Em "thunk") " (或者说" (Q "挂起的计算")
      "), 它在其环境中捕获了一些资源, 而当它被执行时, 它会" (Q "返回") "满足" $P
      "的资源. 于是各条证明规则让我们可以对thunk的结果进行额外的推理 (" (RN "upd-mono")
      "), 创建一个什么也不做的thunk (" (RN "upd-intro") "), 把两个thunk复合为一个 (" (RN "upd-trans")
      "), 以及往thunk所捕获的资源中添加资源 (" (RN "upd-frame") ").")
   (P "在" (Ref "sec-2") "中, 我们把视图转移" (VS $P $E:cal $Q) "介绍为Iris的" (Q "幽灵移动")
      ". 视图转移与更新模态显然是密切相关的: 二者都描述幽灵状态的更新. 事实上, 在" (Ref "sec-7.2")
      "中, 我们将看到如何用更新模态来编码视图转移. 我们还没有引入足够的机制来给出完整的定义, 但这里我们用下面这个简化的定义, 即"
      (Em "基本视图转移") ", 给出一个预告:"
      (MB (&defeq (BVS $P $Q) (Pers (@ (&wand $P (BUpd $Q))))))
      "视图转移有一个前条件" $P ", 它对何时可以应用视图转移施加了一些限制; 这是用魔杖来表达的. "
      "结论中插入了更新模态, 以便在基本视图转移被" (Q "执行") "时允许幽灵状态发生更新. 最后, 我们使用持续模态"
      $pers "来使视图转移是持续的. 很容易证明基本视图转移享有" (Ref "fig-4") "中给出的大多数规则, 涉及不变式的那些除外.")
   (H3. "later模态" #:id "sec-5.5")
   (P "正如我们在" (Ref "sec-4") "中所见, Iris使用" (Em "步索引")
      "来获得定义命题语义域的递归域方程的一个解. 模型的这一步索引方面通过添加" (Em "later模态") (Later $P)
      " (Nakano, 2000; Appel et al., 2007) 而被内化到逻辑之中. 这个模态的建模方式如下: " (Later $P)
      "在某个步索引处对某个资源成立, 如果" $P (Em "在下一个(更低的)步索引处") "对同一个资源成立. 在"
      (Ref "sec-6") "中Hoare三元组的定义里, 我们将把" $later "与程序的步骤联系起来, 使得我们可以把" (Later $P)
      "看作是在说" $P "在" (Q "计算的下一步") "成立.")
   (P "在步索引模型中工作的一个有意思的方面是, 像" (&= $x $y) "和" (Valid $a) "这样的命题" (Em "隐式地")
      "指涉当前的步索引. 例如, " (RN "ag-agree-step") "可以在Iris之内表达为"
      (: $forall (&cm $x $y) $. (&=> (Valid (&d* (Ag $x) (Ag $y))) (&= $x $y)))
      ". 结合" (Ref "fig-11") "中的规则" (RN "eq-next") ", 我们就可以导出" (RN "sprop-agree")
      ", 正如我们在上一节中已经暗示过的那样:"
      (MB (&=> (Valid (&d* (Ag (Next $x)) (Ag (Next $y)))) (Later (@ (&= $x $y)))))
      "重要的是要理解, 这个陈述" (Em "不") "只是在谈论" (&d* (Ag (Next $x)) (Ag (Next $y)))
      (Q "完全") "有效 (即在所有步索引处都有效) 的情况; 它断言的是, 这个相机元素在" $n "步内的有效性蕴涵"
      (Eqn (&- $n $1) $x $y) ".")
   (P "注意, later的许多通常的规则, 例如下面展示的这些, 都可以由" (Ref "fig-11") "中的规则导出."
      (MB (Rules
           (list (Rule (RLabel $later "-intro") (&vdash $P (Later $P)))
                 (Rule (RLabel $later "-and") (&dashvdash (Later (@ (&conj $P $Q))) (&conj (Later $P) (Later $Q)))))
           (list (Rule (RLabel $later "-exist")
                       (app $inhabited $x)
                       (&dashvdash (Later (@ (: $exists $x $. $P))) (: $exists $x $. (Later $P))))))))
   (H3. "守卫不动点" #:id "sec-5.6")
   (P "步索引不仅为我们提供了一种构建Iris命题模型的方式. 它也是一个递归地定义命题的强大工具: 在某些条件下, "
      "我们可以把命题定义为某个命题上的函数的唯一不动点. 在逻辑中, 这由" (Em "守卫不动点") "算子"
      (: $mu $x $. $t) "内化. 这个不动点算子可以用来定义递归谓词, 而" (Em "对" $t "中" $x "的递归出现的型变没有任何限制")
      ". 取而代之的是, " $x "的所有递归出现都必须是" (Em "受守卫的") ": 它们必须出现在一个later模态" $later "之下.")
   (P "在" (Ref "sec-6") "中, 我们将展示如何使用守卫递归来定义最弱前条件. 此外, 正如Svendsen &amp; Birkedal (2014) "
      "所表明的, 守卫递归对于定义高阶并发数据结构的规约是有用的.")
   (P "在模型中, 这样一个唯一不动点的存在性由Banach不动点定理保证:")
   ((Theorem* #:id "thm-4")
    (B "(Banach不动点)") " 给定一个非空的COFE " $T:ofe "和一个压缩函数" (&: $f (&-> $T:ofe $T:ofe))
    ", 存在唯一的不动点" (FixT $f) "使得" (&= (app $f (@ (FixT $f))) (FixT $f)) ".")
   (P "我们已经在" (Ref "sec-4.5") "中看到" (&= $iProp:sem (app $UPred $Res))
      "是完备的. 事实证明, 句法上的守卫条件足以保证谓词的压缩性. 其原因在于, " $later
      "的解释是压缩的, 而所有其他逻辑联结词的解释都是非扩张的, 正如我们早先在" (Ref "sec-5")
      "中所见. 可以很容易地验证, 把一个压缩函数与一个非扩张函数复合保持压缩性.")
   (P "关于" $later "的一条至关重要的证明规则是" (RN "L&ouml;b") ", 它允许我们假定当前的目标" (Em "在later") "成立. "
      (RN "L&ouml;b") "规则的证明是通过对步索引进行归纳来完成的. " (RN "L&ouml;b")
      "便于证明关于不动点的性质: 我们本质上可以假定那些递归出现 (它们位于一个later之下) 已经被证明是正确的. 我们将在"
      (Ref "sec-6") "中看到L&ouml;b归纳的实际运用, 在那里我们用一个守卫不动点来定义Hoare三元组.")
   (H3. "永恒命题" #:id "sec-5.7")
   (P "在某些场合, 我们不可避免地会得到位于一个later之下的假设. 最典型的例子是访问不变式的规则 ("
      (Ref "sec-2") "中的" (RN "hoare-inv") "). 尽管我们总是可以引入一个later (" (RN "&#x25B7;-intro")
      "), 却不能随便消去一个later, 所以later可能会使某些推理步骤变得不可能.")
   (P "正如我们将在" (Ref "sec-8.2") "中证明的, 对于逻辑的可靠性而言, 至关重要的是, 当打开" (Em "非直谓的") "不变式" $P
      "时, 我们是在一个later模态之下获得对" $P "的访问. 然而, 如果" $P "不指涉其他不变式, 那么立即获得" $P
      " (即不带later模态) 一般是安全的. 在Iris程序逻辑中, 这由下面的规则来实现:"
      (MB (Rule "vs-timeless" (Timeless $P) (VS (Later $P) $E:cal $P)))
      (Timeless $P) " (读作" (Q $P "是" (Em "永恒的")) ") 的直觉含义是, " $P
      "是一个不指涉其他不变式的一阶谓词. 当我们把这条规则与" (RN "hoare-inv") "和" (RN "hoare-vs")
      "复合时, 我们就可以导出下面这条不带later地打开不变式的规则:"
      (MB (Rule "hoare-inv-timeless"
                (HtE (&* $P $Q_1) $e $v (&* $P $Q_2) (&setminus $E:cal $N:cal))
                (Timeless $P)
                (Atomic $e)
                (&sube $N:cal $E:cal)
                (HtE (&* (Inv $P $N:cal) $Q_1) $e $v (&* (Inv $P $N:cal) $Q_2) $E:cal))))
   (P "那么, 一个命题是永恒的到底是什么意思? 从语义上说, 一个命题" $P "是永恒的, 如果只要它在步索引0处成立, "
      "它就在所有步索引处都成立. 更精确地说, 和通常一样, 我们把注意力限制在所考虑的资源有效的那些步索引上:"
      (MB (: $forall (&cm $n $a) $. (&=> (&conj (&in $n (Valid $a)) (&in $0 (app (Den $P) $a)))
                                         (&in $n (app (Den $P) $a)))))
      "有了这个定义, 我们就可以在逻辑的模型中证明关于永恒命题的合适的规则. 这就是我们先前在Iris 1.0和Iris 2.0中所做的.")
   (P "在Iris 3.x中, 我们以一种不同的方式进行: 我们希望在逻辑" (Em "之内") "定义一个命题是永恒的是什么意思. "
      "朴素地, 人们可能会期望一个命题" $P "是永恒的, 如果它满足" (&vdash (Later $P) $P) ". 然而, 在有"
      (RN "L&ouml;b") "的情况下, 这个蕴涵会给出" (&= $P $True) "! 其原因在于" (Later $P)
      "在步索引0处总是为真. 因此, 为了定义永恒性, 我们必须排除步索引0.")
   (P "排除步索引0是通过使用下面定义的except-0模态" $except0
      "来实现的, 其语义是给定的命题在所有大于0的步索引处成立. 这利用了" (Later $False)
      "只在步索引0处成立这一事实. 使用这个模态, 我们接着在逻辑中如下定义永恒性:"
      (MB (Lines (&defeq (Except0 $P) (&disj $P (Later $False)))
                 (&defeq (Timeless $P) (&vdash (Later $P) (Except0 $P))))))
   (P "只使用" (Ref "fig-11") "中的规则, 我们就可以证明我们的逻辑中的大多数联结词都保持永恒性: 当" $P "和" $Q
      "是永恒的时, 命题" (&cm (&conj $P $Q) (&disj $P $Q) (&=> $P $Q) (: $forall $x $. $P) (: $exists $x $. $P)
                               (&* $P $Q) (&wand $P $Q)) "以及" (Pers $P) "都是永恒的. 这些证明大多是直接的, 但对于"
      (&cm (&=> $P $Q) (&wand $P $Q)) "和" (: $forall $x $. $P) "我们必须利用规则" (RN "&#x25B7;-timeless")
      ". 这条看起来有些奇怪的规则本质上允许我们对步索引是否为0进行分情况讨论. 事实上, 命题"
      (&disj (Later $False) (@ (&=> (Later $False) $P)))
      "恰好在下面的情况下成立: 要么步索引为零 (左析取支), 要么" $P
      "在步索引零处成立 (右析取支). 因此, 对于永恒的命题 (如果它们在零处成立, 就在所有步索引处成立), "
      "我们可以把整条规则读作是在说: 如果" (Later $P) "成立, 那么要么步索引为零, 要么" $P "成立.")
   (P "注意, 即使" $P "是永恒的, " (Later $P) "一般也不是. 事实上, L&ouml;b归纳表明, 如果" (Later $P)
      "是永恒的, 那么" (&vdash $True (Later $P)) ".")
   (P "此外, 我们可以证明, 如果一个相机" $M "是" (Em "离散的")
      " -- 即它退化为一个带有离散相等和离散有效性的普通RA -- 那么关于元素" (&: (&cm $a $b) $M) "的相等命题"
      (&= $a $b) "和有效性命题" (Valid $a) "都是永恒的. 然后, 利用规则" (RN "&#x25B7;-own")
      ", 我们可以导出对离散相机" $M "的元素的所有权" (Own (&: $a $M) $gamma) "是永恒的.")
   (P "这些性质使永恒命题成为一个强大的概念. 许多常见类型的资源的相机都是离散的 -- 例如, 我们的一次性RA, "
      "以及传统分离逻辑中带有不相交并的堆的RA. 因此, 当我们只把涉及离散资源所有权的一阶命题放进不变式时, "
      "我们就可以不带later地打开这些不变式. 这样, 利用永恒性的概念, 我们可以恢复只支持一阶, 直谓不变式的逻辑的一些便利, "
      "同时在需要时保留构造和使用高阶不变式的能力.")
   (P "重要的是要注意, except-0模态" $except0 "的用处不止于定义一个命题是永恒的是什么意思. "
      "它最重要的性质是, 当我们有一个位于" $except0 "模态之后的目标时, 我们就可以剥去永恒假设上的later, "
      "如下面这条导出规则" (RN "&#x25C7;-timeless") "所示."
      (MB (Rules
           (list (Rule (RLabel $except0 "-mono") (&vdash $P $Q) (&vdash (Except0 $P) (Except0 $Q)))
                 (Rule (RLabel $except0 "-elim") (&vdash $P (Except0 $P))))
           (list (Rule (RLabel $except0 "-elim") (&vdash (Except0 (Except0 $P)) (Except0 $P)))
                 (Rule (RLabel $except0 "-timeless")
                       (&vdash $P (Except0 $Q))
                       (Timeless $P)
                       (&vdash (Later $P) (Except0 $Q))))))
      "{译注: 原文中第二条和第三条规则都名为" (RN "&#x25C7;-elim") ", 这里照录.} 在" (Ref "sec-7.2")
      "中我们将看到, " $except0 "模态可以用来在基础逻辑中定义视图转移, 并且它将使我们能够从基础逻辑的原始规则导出规则"
      (RN "vs-timeless") ".")
   (H3. "一致性" #:id "sec-5.8")
   (P "逻辑一致性通常被陈述为" (&nvdash $True $False) ": 从一个封闭的上下文中无法证明矛盾. 这个定理对Iris成立, 但我们将在两个方面加强它."
      (Ul (Li "如果我们把这个陈述稍微展开一点, 就得到" (&=> (@ (&vdash $True $False)) $False)
              ", 其中蕴涵和第二个" $False "都是在元层次上的. 在某种意义上, 这个定理说的是, 我们可以把在逻辑之内, 在空上下文中进行的关于"
              $False "的证明" (Q "移动") "到" (Q "外部世界") ". 如果我们想要把我们的逻辑用于不仅仅是陈述可证性 "
              "(特别地, 我们想要证明一个Hoare三元组, 并表明它的后条件确实反映了程序的行为, 如" (Ref "sec-7.4")
              "中那样), 我们就需要一个更强的陈述, 在其中我们可以把更有意思的命题移动到" (Q "外部") ".")
          (Li "此外, 我们必须考虑到Iris有各种模态这一事实. 当然, " (&nvdash $True (Pers $False))
              "被上面的陈述所涵盖 (因为持续模态可以直接被消去, " (RN "&#x25A1;-elim") "), 但"
              (&nvdash $True (Later $False)) "或" (&nvdash $True (BUpd $False))
              "又如何呢? 我们当然希望这些陈述成立, 但它们并不能由上面所示的通常的一致性概念得出."))
      "这些考虑引导我们得到下面的定理:")
   ((Theorem* #:id "thm-5")
    (B "(一阶解释的可靠性)") " 给定一个一阶命题" $phi:fo " (不涉及所有权, 高阶量化或者任何模态), 并且"
    (&vdash $True (UpdLaterN $phi:fo)) ", 那么" $phi:fo "的" (Q "标准") " (元逻辑) 解释成立. 这里, " (^ (@ (: $bupd $later)) $n)
    "是把模态" $bupd "和" $later "嵌套" $n "次的记号.")
   (P "命题" $phi:fo "应当是一个一阶谓词, 以确保它在我们的逻辑之内和在元层次上可以等价地使用 (即它享有"
      (&iff $phi:fo (: $forall (&cm $a $n) $. (&in $n (app (Den $phi:fo) $a)))) "). 有了这一点, "
      (Ref "thm-5") "是模型的可靠性 (" (Ref "thm-3") ") 的一个直接推论. 通常的一致性概念, 即"
      (&nvdash $True $False) ", 平凡地由" (Ref "thm-5") "得出: 只需挑选" (&= $phi:fo $False) "以及" (&= $n $0) ".")
   (P "此外, 尽管我们的可靠性定理被限制在" $later "和" $bupd
      "的交替序列上, 它实际上蕴涵了在模态的组合之下的一致性: 我们已经讨论过持续模态可以直接被去掉. 除此之外, "
      $later "和" $bupd (Q "不均匀地") "嵌套的出现可以很容易地被化为" (^ (@ (: $bupd $later)) $n)
      "的形状, 方法是合并相邻出现的" $bupd " (" (RN "upd-trans") "), 并在相邻出现的" $later "之间插入" $bupd
      " (" (RN "upd-intro") ").")

   (H2. "最弱前条件" #:id "sec-6")
   (P "作为" (Ref "sec-7") "的热身 (在那里我们将描述如何用Iris基础逻辑来编码整个Iris程序逻辑), "
      "在本章中我们首先展示如何编码一个精简版的并发程序逻辑. 这个精简版的程序逻辑具有Hoare三元组, "
      "但它还不支持 (非直谓的) 不变式. 因此, 我们将暂时忽略标注在Hoare三元组 (以及下面描述的最弱前条件模态) 上的掩码. "
      "此外, 为简单起见, 我们将使用" (Ref "sec-2") "中的类ML编程语言, 而实际的Iris程序逻辑可以用任意编程语言来实例化.")
   (P "程序逻辑通常以Hoare三元组为中心. 然而, 我们并不直接在Iris基础逻辑中定义Hoare三元组, "
      "而是首先定义" (Em "最弱前条件") "的概念. 利用最弱前条件, Hoare三元组就可以定义为:"
      (MB (: (&defeq (HtPhi $P $e Φ) (Pers (@ (&wand $P (Wp $e Φ))))) "."))
      "注意, Hoare三元组与最弱前条件的关系, 恰如基本视图转移 (" (Ref "sec-5.4")
      ") 与基本更新的关系: 前条件" $P "所施加的限制用魔杖来表达, 而持续模态" $pers
      "被用来使Hoare三元组成为持续的.")
   (P "给定一个后条件" (&: Φ (&-> $Val $iProp)) ", 联结词" (Wp $e Φ) "给出这样一个最弱的前条件: 在它之下, "
      $e "的所有执行都是安全的, 并且所有返回值" $v "都满足" (app Φ $v)
      ". 一次执行是安全的, 是指它不会卡住. 对于我们的类ML编程语言, 这特别意味着程序绝不能访问无效的位置, "
      "并且对于所有的" (Assert $e) "语句, 如果" $e "终止, 那么它应当求值为" $true:k ".")
   (P "在" (Ref "sec-6.1") "中, 我们首先定义我们在" (Ref "sec-2") "中引入的编程语言的操作语义. 然后在"
      (Ref "sec-6.2") "中, 我们给出关于最弱前条件以及如何使用它们的一些直觉. 之后, 在" (Ref "sec-6.3")
      "中, 我们分三个阶段给出最弱前条件的编码, 逐步加入对推理状态和并发的支持. 最后, 在" (Ref "sec-6.4")
      "中, 我们证明最弱前条件的充分性.")
   (H3. "操作语义" #:id "sec-6.1")
   (P (Ref "fig-12") "展示了我们在" (Ref "sec-2") "中引入, 并将在本章中考虑的类ML语言的操作语义. "
      "为清楚起见, 我们在下面重复一下句法:"
      (MB syntax-table))
   (P "头归约" (Red (Cfg $e $sigma) $->h (Cfg $e^ $sigma^ $ef)) "定义在序对" (Cfg $e $sigma)
      "上, 序对由一个表达式" $e "和一个共享堆" $sigma " (一个从位置到值的有限部分映射) 构成. 此外, " $ef
      "是一个由分叉出的表达式构成的列表, 它被用来定义" (Fork $e) "的语义.")
   (P "借助求值上下文, 头归约被提升为逐线程的归约" (Red (Cfg $e $sigma) $->t (Cfg $e^ $sigma^ $ef))
      ". 如果表达式" $e "在共享堆" $sigma "中可以进行一个线程局部的步骤, 我们就称它在" $sigma "中是"
      (Em "可归约的") ", 记作" (Red. $e $sigma) ". 线程池归约" (Red (Cfg $T $sigma) $->tp (Cfg $T^ $sigma^))
      "是一种交错语义, 其中线程池" $T "把现存的线程表示为一个表达式列表.")
   (P "注意, 在这个语言中, 比较并设置可以用于任何类型的值, 包括和与积, 这是不现实的. 这只是为了简单: "
      "Iris的其他实例使用了更为现实的比较并设置语义 (Jung et al., 2018).")
   (apply (Figure* #:id "fig-12") "操作语义." fig12)
   ((Figure* #:id "fig-13")
    "最弱前条件的规则."
    (MB fig13))
   (H3. "证明规则" #:id "sec-6.2")
   (P "为了对最弱前条件给出更多的直觉, 我们讨论其中一些证明规则, 并指出如何用它们来证明" (Ref "fig-1")
      "中的Hoare规则. 已经熟悉最弱前条件的读者可以直接跳到" (Ref "sec-6.3") ".")
   (P (Ref "fig-13") "展示了联结词" (Wp $e Φ) "最重要的规则. 这些规则受到了Ishtiaq &amp; O&rsquo;Hearn (2001) 的"
      (Q "向后") "风格的Hoare规则的启发, 但以最弱前条件的风格呈现. 正如最弱前条件风格的系统中通常的那样 (Dijkstra, 1975), "
      "每条规则的结论的后条件都涉及一个任意的谓词" Φ ".")
   (P "例如, 设想我们已知" (&vdash $P $Q) ", 并且想要证明:"
      (MB (: (&vdash (&* (&\|-> $ell $v) $P) (WpV (@ (Store $ell $w)) $r (&* (&= $r $unitv) (&\|-> $ell $w) $Q))) ","))
      "这等价于Hoare三元组" (Ht (&* (&\|-> $ell $v) $P) (Store $ell $w) $r (&* (&= $r $unitv) (&\|-> $ell $w) $Q))
      ". 规则" (RN "wp-store") "告诉我们必须提供哪些资源, 以及作为回报我们会得到哪些资源. 这在下面的推导中一目了然:"
      (MB derivation)
      "这里, 我们使用" (RN "&lowast;-mono") "来证明我们拥有位置" $ell
      " -- 这不应该令人意外; 在分离逻辑中, 我们必须证明对一个位置的所有权才能访问它. 然后, 我们必须用余下的资源" $P
      "来证明" (&wand (&\|-> $ell $w) $goalQ) ". 我们通过引入魔杖来做到这一点, 这给了我们带着更新后的值的位置" $ell ".")
   (P "注意应用这个小推导的端到端的效果: 我们交出了" (&\|-> $ell $v) ", 而在我们的上下文中它被替换成了" (&\|-> $ell $w)
      ". 然而, 这一切都是在" (RN "wp-store") "的" (Em "前提") "中表达的 (其他规则也类似), 而结论适用于一个"
      (Em "任意的") "后条件" Φ ".")
   (P "记住上面的推导, 就可以直接导出" (Ref "fig-1") "中所示的Hoare三元组的规则. 以" (RN "hoare-store")
      "为例: 展开Hoare三元组的定义, 我们最终得到" (Pers (@ (&wand (&\|-> $ell $v) (Wp (@ (Store $ell $w)) (&\|-> $ell $w)))))
      ", 这可以用与上面大致相同的推导来证明.")
   (P "注意, " (Ref "fig-13") "中关于最弱前条件的规则实际上比" (Ref "fig-1")
      "中关于Hoare三元组的规则更强, 这是因为前提中有later, 它使我们可以剥去周围上下文中任何假设上的一个later. "
      "当我们使用L&ouml;b归纳来推理不动点计算时, 这一功能至关重要 -- 它使得由L&ouml;b归纳引入的 (位于later之下的) 假设, "
      "在程序进行了某个物理的计算步骤之后, 变得可用 (通过剥去later).")
   (P "也许令人意外的是, " (Ref "fig-13") "中没有框架规则. 原来, " (RN "wp-wand") "蕴涵框化. 事实上, "
      (RN "wp-wand") "等价于下面两条更为传统的规则:"
      (MB (Rules
           (list (Rule "wp-mono"
                       (: $forall $v $. (&vdash (app Φ $v) (app Ψ $v)))
                       (&vdash (Wp $e Φ) (Wp $e Ψ)))
                 (Rule "wp-frame"
                       (&vdash (&* $P (Wp $e Φ)) (Wp $e (&* $P Φ))))))))
   (P "值得一提的是, 最弱前条件更便于用Iris进行交互式证明 (Krebbers et al., 2017b). "
      "为了使用关于Hoare三元组的规则 (例如关于原始指令的那些, 如" (RN "hoare-load") "和" (RN "hoare-store")
      "), 我们首先需要把前条件和后条件变为一种特定的形状, 这要借助框化和推论规则来完成. 与此相对, 关于最弱前条件的规则 (例如"
      (RN "wp-load") "和" (RN "wp-store") ") 适用于任何后条件, 并且隐式地内建了框化和推论, "
      "这使得交互式证明要容易得多, 正如我们在上面的示例证明中所看到的那样.")
   (H3. "最弱前条件的定义" #:id "sec-6.3")
   (P "现在我们讨论如何用Iris基础逻辑来" (Em "定义") "最弱前条件, 分三个复杂性递增的阶段进行. "
      "作为定义最弱前条件的一部分, 我们还必须定义指向联结词.")
   (H4. "第一阶段" #:id "sec-6.3.1")
   (P "首先, 让我们假设要验证的程序既不使用fork, 也不访问共享堆. " (Wp $e Φ)
      "的想法是确保: 对于任何归约" (: (Cfg $e $sigma) $->t $cdots $->t (Cfg $e_n $sigma_n)) ", 要么"
      (Cfg $e_n $sigma_n) "是可归约的, 要么程序已经终止, 即" $e_n "是一个值" $v ", 并且我们有" (app Φ $v)
      ". 编码这一点的自然候选是使用我们的逻辑的不动点算子" (: $mu $x $. $t) ". 考虑下面的定义:"
      (MB wp-def1))
   (P "最弱前条件是通过分情况讨论来定义的: 要么程序已经终止 (" $e "是一个值), 在这种情况下后条件应当成立; "
      "要么程序" (Em "不") "是一个值, 在这种情况下有两个要求. 首先, 对于任何可能的堆" $sigma ", 程序都应当是可归约的 (称为"
      (Em "程序安全性") "). 其次, " (Em "如果") "程序进行了一步, 那么归约后的程序" $e_2 "的最弱前条件必须成立 (称为"
      (Em "保持性") ").")
   (P "注意, 递归出现" (Wp $e_2 Φ) "位于一个" $later "模态之下, 所以上面的定义确实可以用不动点算子" $mu
      "来定义. 在某种意义上, 这通过为每个程序步骤添加另一个" $later ", 把程序的步骤与逻辑中隐含的步索引" (Q "绑")
      "在了一起.")
   (P "那么, 这个定义有多大用处呢? 规则" (RN "wp-val") "和" (RNx "wp-" $lambda) "几乎是平凡的, 而使用"
      (RN "L&ouml;b") "归纳我们可以证明" (RN "wp-wand") "和" (RN "wp-bind")
      ". 因此, 我们可以推理那些既不fork也不使用堆的程序.")
   (P "但不幸的是, 这个定义不能用来验证涉及堆访问的程序: 状态" $sigma "和" $sigma_2
      "是被全称量化的, 而且与任何东西都没有联系. 程序必须总是能够在" (Em "任何")
      "堆之下继续进行, 所以我们不可能证明读取, 存储和分配构造的规则.")
   (P "构造分离逻辑的通常做法是把前条件和后条件定义为状态上的" (Em "谓词")
      ", 但我们不走这个方向. 毕竟, 我们的基础逻辑" (Em "已经") "在其命题模型中内建了"
      (Q "可以被更新的资源") "的概念 -- 也就是一种状态的概念. 我们当然希望在构建程序逻辑时利用这种能力.")

   (H4. "第二阶段: 加入状态" #:id "sec-6.3.2")
   (P "现在我们来考虑那些访问共享堆但仍然不fork的程序. 为了使用Iris基础逻辑所提供的资源, 我们必须首先考虑, "
      "用哪个相机来编码指向联结词" (&\|-> $ell $v) "并把它与当前的共享堆联系起来才合适. 一个明显的候选是使用" $heapfm
      " {原注: 这个相机同构于以不相交并为复合的有限部分函数.} 并把" (&\|-> $ell $v) "定义为"
      (OwnH (Sing $ell (Ex $v))) ", 其中" $gHEAP "是一个固定的幽灵位置的名字. 然而, 这给我们留下了一个问题: "
      "我们如何把资源" (&\|-> $ell $v) "与程序在其上执行的实际的堆绑在一起? 我们必须确保, 从" (Em "拥有")
      (&\|-> $ell $v) "我们确实可以推出位置" $ell "在堆" $sigma "中已被分配并且具有值" $v ".")
   (P "为此, 我们的资源中实际上将有" (Em "两个") "堆, " (Em "二者") "都由" $heapfm "的元素构成. "
      (Em "权威堆") (Auth $sigma) "由最弱前条件管理, 并与程序归约中出现的物理状态绑在一起. "
      "权威堆资源永远只会有一个, 即我们希望" (&d* (Auth $sigma) (Auth $sigma^)) "是无效的. 与此同时, "
      (Em "堆片段") (Frag $sigma) "将由程序本身拥有, 并被用来赋予" (&\|-> $ell $v) "含义. 具体来说, "
      (&\|-> $ell $v) "将被编码为" (OwnH (Frag (Sing $ell $v))) ", 即对掌管" $ell
      "的单点堆片段的所有权. 这些片段可以按通常的方式复合, 即"
      (&= (&d* (Frag $sigma) (Frag $sigma^)) (Frag (@ (&uplus $sigma $sigma^))))
      ". 最后, 我们需要把这两块绑在一起, 确保片段总是权威状态的" (Q "一部分") ": 如果"
      (&d* (Auth $sigma) (Frag $sigma^)) "是有效的, 那么" (&incl $sigma^ $sigma) "应当成立.")
   (P "上面的推理模式可以形式化为一个更一般的Iris构造的实例" (app $Auth:ra $heapfm) ", 这个构造称为"
      (Em "权威相机") ", 我们将在" (Ref "sec-6.3.3") "中介绍它. 在解释如何定义权威相机之前, "
      "让我们先看一看它为什么在最弱前条件的定义中有用. 新的定义是 (变化之处用" (BlueT "蓝色") "标出):"
      (MB (wp-def 2)))
   (P "与第一个定义的区别在于, 第二个析取支 (涵盖程序仍然可以归约的情况的那一个) 要求在权威堆" (Auth $sigma)
      (Em "与物理堆相符") "的假设下证明安全性和保持性. 此外, 当程序进行一步到达某个新状态" $sigma_2
      "时, 证明必须能够" (Em "产生") "一个相符的权威堆. 最后, 基本更新模态允许证明进行保框更新.")
   (P "为了看出这为什么有用, 考虑证明" (RN "wp-load") ", 即操作" (Deref $ell)
      "的最弱前条件. 在挑选最弱前条件定义的右析取支并引入所有假设之后, 我们可以把规则所做的假设" (&\|-> $ell $v)
      "与最弱前条件的定义所提供的假设结合起来, 得到" (OwnH (&d* (Auth $sigma) (Frag (Sing $ell $v))))
      ". 由" (RN "own-valid") ", 我们得知这个相机元素是有效的, 而这 (如上所述) 蕴涵" (&incl (Sing $ell $v) $sigma)
      ", 因此" (&= (app $sigma $ell) $v) ". 换言之, 相机把权威堆和堆片段绑在了一起, 最弱前条件又把权威堆和程序归约中所使用的物理堆绑在了一起, "
      "因此我们可以在" (&\|-> $ell $v) "与物理堆之间建立联系. 这是" (Q "虚构分离") "的又一个例子: "
      "最弱前条件把堆当作一个不可分割的单一实体来对待, 但通过使用权威相机, 我们仍然可以把状态的各个部分的逻辑所有权分发给程序的不同部分.")
   (P "现在, 完成安全性和保持性的证明是直接的. 由于" (Deref $ell) "的所有可能的归约都不改变堆, 我们只需"
      (Q "转发") "证明中早先得到的那个权威堆, 就能产生权威堆" (Auth $sigma_2)
      ". 在这种情况下, 我们甚至没有用到允许进行保框更新这一事实. 然而, 为了证明那些实际" (Em "改变")
      "状态的操作 (如分配" (Alloc $e) "或存储" (Store $e_1 $e_2) ") 的最弱前条件, 这样的更新是必要的, "
      "因为在那些情况下权威堆也需要相应地改变.")
   (H4. "权威相机" #:id "sec-6.3.3")
   (P "为了完成定义, 我们需要定义" (Em "权威相机") " (Jung et al., 2015), 并且我们将以一般的方式来定义它, "
      "因为这个构造中没有任何东西特定于堆的所有权, 而非其他种类的资源. 假设我们给定了某个有单位元的相机" $M ", 并令:"
      (MB (Tab "right left" #:attr* '((columnspacing "0.3em") (rowspacing "0.4em"))
               (list (app $Auth:ra $M) (: $defeq (&c* (Opt (app $Ex:ra $M)) $M)))
               (list (appl $V:cal $x $b)
                     (: $defeq (SetB $n (&disj (@ (&conj (&= $x $bottom) (&in $n (Valid $b))))
                                               (@ (: $exists $a $. (&conj (&= $x (Ex $a)) (&in $n (Valid $a)) (&incln $n $b $a))))))))
               (list (&d* (tu0 $x_1 $b_1) (tu0 $x_2 $b_2)) (: $defeq (tu0 (&d* $x_1 $x_2) (&d* $b_1 $b_2))))
               (list (Core (tu0 $x $b)) (: $defeq (tu0 $bottom (Core $b))))))
      "对于" (&in $a $M) ", 我们把" (Auth $a) "写作" (tu0 (Ex $a) $varepsilon) ", 表示对" $a "的"
      (Em "权威") "所有权, 把" (Frag $a) "写作" (tu0 $bottom $a) ", 表示对" $a "的" (Em "片段") "所有权.")
   (P "很容易验证这个相机具有上面讨论过的三个关键性质: 对" (Auth $a) "的所有权是独占的, 对" (Frag $a)
      "的所有权与对" $a "的所有权以同样的方式复合, 并且二者在这样的意义上绑在一起: " (&d* (Auth $a) (Frag $b))
      "的有效性蕴涵" (&incl $b $a) ". 此外, 正如我们将在" (Ref "sec-7.1.1") "中展示的, 我们可以对" $M
      "的不同选择使用权威相机" (app $Auth:sf $M) ", 而根据" $M "的选择, 我们会得到" (app $Auth:sf $M)
      "的不同的保框更新. 特别地, 像上面那样选择" $M "为" $heapfm ", 我们可以证明下面这些"
      (RN "wp-store") "和" (RN "wp-alloc") "所需要的保框更新:"
      (MB (Tab "right left" #:attr* '((columnspacing "2em"))
               (list (&fpu (&d* (Auth $sigma) (Frag (Sing $ell $v))) (&d* (Auth (HeapUpd $sigma $ell $w)) (Frag (Sing $ell $w)))) "")
               (list (&fpu (Auth $sigma) (&d* (Auth (HeapUpd $sigma $ell $w)) (Frag (Sing $ell $w))))
                     (If (&notin $ell (app $Dom $sigma)))))))
   (P "在我们的附录 (Iris Team, 2017) 和Coq形式化中, 我们提供了一种以可复合的方式导出这类更新的泛型机制.")
   (H4. "第三阶段: 加入fork" #:id "sec-6.3.4")
   (P "我们先前对" (Wp $e Φ) "的定义只谈论了" (Em "不") "分叉出线程的归约"
      (Red (Cfg $e $sigma) $->t (Cfg $e_2 $sigma_2 $varepsilon)) ", 因此我们无法证明" (RN "wp-fork")
      ". 下面的新定义解除了这一限制:"
      (MB (wp-def 3))
      "我们不只要求对所考虑的线程" $e "的最弱前条件的证明, 还借助迭代的分离合取" $bigsep
      "要求证明所有分叉出的线程" $ef "都是安全的. 我们不关心它们的返回值, 所以后条件是平凡的.")
   (P "这个编码表明, 建立在Iris基础逻辑之上让我们获益良多. 由于这个逻辑支持所有权和步索引, "
      "我们可以避免在最弱前条件的定义中显式地管理资源和步索引. 资源如何在当前线程与分叉出的线程之间划分, "
      "我们不必显式地说明. 我们所要做的只是精确地放置一些更新模态, 单独一个" $later
      ", 以及一些标准的分离逻辑联结词. 这使得最弱前条件的定义以及对它的推理都保持得简洁紧凑.")
   (H4. "消去基本视图转移" #:id "sec-6.3.5")
   (P "Iris中Hoare三元组的一个重要性质是, 我们可以在它们周围进行幽灵状态的更新. 在Iris程序逻辑中, 这是通过规则"
      (RN "hoare-vs") "实现的, 它使我们可以消去前条件和后条件中的视图转移. 对于本章中Hoare三元组和最弱前条件的定义, "
      "我们还无法证明那条规则. 然而, 我们已经可以证明一条关于基本视图转移"
      (&defeq (BVS $P $Q) (Pers (@ (&wand $P (BUpd $Q)))))
      " (见" (Ref "sec-5.4") ") 的类似规则. 这条规则以及相应的关于最弱前条件的规则如下:"
      (MB (Rules
           (list (Rule #f
                       (BVS $P $P^)
                       (Ht $P^ $e $v $Q^)
                       (: $forall $v $. (BVS $Q^ $Q))
                       (Ht $P $e $v $Q))
                 (Rule #f
                       (: $bupd (Wp $e (Bind $v (BUpd (app Φ $v)))))
                       (Wp $e Φ))))))
   (P "回想一下, 我们定义了" (&defeq (HtPhi $P $e Φ) (Pers (@ (&wand $P (Wp $e Φ)))))
      ". 因此, 左边的规则平凡地由右边的规则得出. 给定" (Ref "sec-6.3.2") "和" (Ref "sec-6.3.4")
      "中最弱前条件的定义, 右边的规则可以用" (RN "L&ouml;b") "来证明. 注意, 要使这些规则成立, "
      "关键在于在最弱前条件定义的值的情况中放置一个更新模态" $bupd ".")
   (H3. "充分性" #:id "sec-6.4")
   (P "为了说明我们的最弱前条件确实对程序执行做出了预期的陈述, 我们证明下面的" (Em "充分性定理") ".")
   ((Theorem* #:id "thm-6")
    (B "(最弱前条件的充分性)") " 令" $phi:fo "为一个一阶谓词. 如果" (&vdash $True (Wp $e $phi:fo)) "并且"
    (Red (Cfg $e $sigma) (->tp^ $*) (Cfg (: $e^_1 $..h $e^_n) $sigma^)) ", 那么:"
    (Ol (Li "对于任何满足" (&<= $1 $i $n) "的" $i ", 要么" $e^_i "是一个值, 要么" (Red. $e^_i $sigma^) ";")
        (Li "如果" $e^_1 " (主线程) 是一个值" $v ", 那么" (app $phi:fo $v) ".")))
   ((proof)
    (P "为了证明这个定理, 我们首先证明归约步骤保持最弱前条件. 由于我们的语言具有线程池语义, "
       "这意味着我们必须证明归约步骤保持所有线程的最弱前条件. 于是, 对于任何由" $k "步构成的归约序列"
       (Red (Cfg (&cm $e_1 (: $e_2 $..h $e_n)) $sigma) (->tp^ $k) (Cfg (&cm $e^_1 (: $e^_2 $..h $e^_m)) $sigma^))
       ", 我们证明:"
       (MB (Rule #f
                 (&* (OwnH (Auth $sigma)) (Wp $e_1 $phi:fo) (BigSep (&<= $2 $i $n) (Wp $e_i $True)))
                 (: (UpdLater $k)
                    (pare (&* (OwnH (Auth $sigma^)) (Wp $e^_1 $phi:fo) (BigSep (&<= $2 $j $m) (Wp $e^_j $True)))))))
       "这个结果完全是在Iris基础逻辑中证明的. 证明对" $k "进行归纳, 并在归纳证明的每一步中展开最弱前条件的定义.")
    (P "有了上面的结果, 现在很容易证明, 对于任何由" $k "步构成的归约序列"
       (Red (Cfg $e $sigma) (->tp^ $k) (Cfg (: $e^_1 $..h $e^_n) $sigma^)) ", 我们有:"
       (MB (Tab "left left" #:attr* '((columnspacing "3em"))
                (list (&vdash (&* (OwnH (Auth $sigma)) (Wp $e $phi:fo))
                              (: (UpdLater (&+ $k $1)) (pare (&disj (&in $e^_i $Val) (Red. $e^_i $sigma^)))))
                      (: (Mtext "对于&nbsp;") (&<= $1 $i $n)))
                (list (&vdash (&* (OwnH (Auth $sigma)) (Wp $e $phi:fo))
                              (: (UpdLater (&+ $k $1)) (app $phi:fo $e^_1)))
                      (If (&in $e^_1 $Val)))))
       "这两个证明同样是在基础逻辑之内完成的, 也是通过再一次展开最弱前条件的定义来进行的. 现在, 如果我们把这些结果与假设"
       (&vdash $True (Wp $e $phi:fo)) "以及用于分配幽灵变量" (OwnH (Auth $sigma)) "的规则" (RN "ghost-alloc")
       "结合起来, 我们就得到" (&vdash $True (: (UpdLater (&+ $k $1)) (pare (&disj (&in $e^_i $Val) (Red. $e^_i $sigma^)))))
       "以及" (&vdash $True (: (UpdLater (&+ $k $1)) (pare (&=> (&in $e^_1 $Val) (app $phi:fo $e^_1))))) ".")
    (P "由于" (pare (&disj (&in $e^_i $Val) (Red. $e^_i $sigma^))) "和" (pare (&=> (&in $e^_1 $Val) (app $phi:fo $e^_1)))
       "都是一阶命题, 因而既可以在基础逻辑之内使用, 也可以在元层次上使用, 所以我们可以应用" (Ref "thm-5")
       ", 即基础逻辑的可靠性结果. 这就完成了证明."))
   ))
