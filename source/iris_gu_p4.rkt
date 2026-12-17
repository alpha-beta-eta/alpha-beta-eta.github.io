#lang racket
(provide iris_gu_p4)
(require SMathML "iris_gu_defs.rkt")
;local notation
(define $W:ws (It "W"))
(define $I:reg (It "I"))
(define (Reg i) (app $I:reg i))
(define $gINV (_ $gamma (Sc "inv")))
(define $gEN (_ $gamma (Sc "En")))
(define $gDIS (_ $gamma (Sc "Dis")))
(define $Inv:ra (Sc "Inv"))
(define $En:ra (Sc "En"))
(define $Dis:ra (Sc "Dis"))
(define $Auth:ra (Sc "Auth"))
(define $Ag:ra (Sc "Ag"))
(define $Ex:ra (Sc "Ex"))
(define $ag (Ctor "ag"))
(define (Ag x) (app $ag x))
(define $weierp (Mi "&weierp;"))
(define $Pfin (^ $weierp (Mtext "fin")))
(define $Loc:it (It "Loc"))
(define $invmap (&fin $NN (app $Ag:ra (LaterT $iProp))))
(define $auth:o (Mo "&#x25CF;" #:attr* '((lspace "0") (rspace "0.15em"))))
(define $frag:o (Mo "&#x25CB;" #:attr* '((lspace "0") (rspace "0.15em"))))
(define (Auth a) (: $auth:o a))
(define (Frag a) (: $frag:o a))
(define (Sing l v) (bra0 (&<- l v)))
(define (InvI P) (Inv P $iota))
(define (TokEN s) (Own s $gEN))
(define (TokDIS s) (Own s $gDIS))
(define $iotaS (SetE $iota))
(define $AgNextI (Ag (Next $I:reg)))
(define (AgNext P) (Ag (Next P)))
(define $bigsep (Mo "&#x2217;" #:attr* '((largeop "true") (stretchy "false") (mathsize "1.6em"))))
(define (BigSep under body) (: (_ $bigsep under) body))
(define $Dom (Rm "dom"))
(define (Dom x) (app $Dom x))
(define (Up N) (^ N (Mo "&uarr;")))
(define $N:cal_1 (_ $N:cal $1))
(define $N:cal_2 (_ $N:cal $2))
(define $N:cal^ (&prime $N:cal))
(define $S:si (It "S"))
(define (S. x) (app $S:si x))
(define (WpSE E e Phi [red? #f])
  (split2 (_^ $wp E (if red? (Red* $S:si) $S:si)) e (cur0 Phi)))
(define (HtSE P e Phi E) (_^ (split2 (cur0 P) e (cur0 Phi)) E $S:si))
(define (FUpdOp E1 E2) (Mmultiscripts $fupd '(none ()) E2 (Mprescripts) '(none ()) E1))
(define (Vec x) (Mover x (Mo "&rarr;")))
(define $ef (_ (Vec $e) $f))
(define $e^ (&prime $e))
(define $sigma_2 (_ $sigma $2))
(define (Arr s) (_ (Mo "&rarr;") (Sf s)))
(define $->t (Arr "t"))
(define (Cfg . x*) (apply tu0 x*))
(define (Red. e s) (appl $red e s))
(define $Q_1 (_ $Q $1))
(define $Q_2 (_ $Q $2))
(define $F_INV (_ (It "F") (Sc "inv")))
(define $List (It "List"))
(define (If . x*) (apply : (Mtext "若&nbsp;") x*))
;world satisfaction, written on two lines; dom is the domain of the registry
(define (W-def dom)
  (list (list $W:ws
              (: $defeq (: $exists (&: $I:reg dom) $. (Own (Auth $AgNextI) $gINV))))
        (list ""
              (Ind 1 (: $* (BigSep (&in $iota (Dom $I:reg))
                                   (pare (&disj (@ (&* (Later (Reg $iota)) (TokDIS $iotaS))) (TokEN $iotaS)))))))))
(define inv-def
  (list (InvI $P) (: $defeq (Own (Frag (Sing $iota (AgNext $P))) $gINV))))
;the full definition of weakest preconditions
(define wp-step
  (: $conj (Later (: $forall (&cm $e_2 $sigma_2 $ef) $.
                     (pare (: (Cfg $e $sigma) $->t (Cfg $e_2 $sigma_2 $ef)))
                     $wand (FUpdOp $empty $E:cal)))))
(define wp-post
  (pare (&* (S. $sigma_2) (WpSE $E:cal $e_2 Φ)
            (BigSep (&in $e^ $ef) (WpSE $top $e^ (Bind $v $True))))))
(define wp-full
  (Tab "right left" #:attr* '((columnspacing "0.3em") (rowspacing "0.4em"))
       (list (WpSE $E:cal $e Φ) (: $defeq (@ (&conj (&in $e $Val) (FUpd1 $E:cal (app Φ $e))))))
       (list ""
             (Ind 1 (: $disj
                       (pare (&conj (&notin $e $Val)
                                    (: $forall $sigma $. (S. $sigma) $wand (FUpdOp $E:cal $empty)
                                       (pare (Tab "left"
                                                  (list (Red. $e $sigma))
                                                  (list wp-step)
                                                  (list (Ind 2 wp-post))))))))))
       (list (HtSE $P $e Φ $E:cal) (: $defeq (Pers (@ (&wand $P (WpSE $E:cal $e Φ))))))))
;Figure 14
(define fig14
  (list
   (P (B "幽灵变量/相机"))
   (MB (Tab "left left left" #:attr* '((columnspacing "2em"))
            (list $gINV (Mtext "其元素属于") (&defeq $Inv:ra (app $Auth:ra $invmap)))
            (list $gEN (Mtext "其元素属于") (&defeq $En:ra (&\| (app $weierp $NN) $invalid)))
            (list $gDIS (Mtext "其元素属于") (&defeq $Dis:ra (&\| (app $Pfin $NN) $invalid)))))
   (P (B "定义"))
   (MB (apply Tab "right left" #:attr* '((columnspacing "0.3em") (rowspacing "0.4em"))
              (append
               (W-def (&fin $NN $iProp))
               (list (list "" (Txt "(上面的" $ag "和" (Sf "next") "被隐式地逐点作用于" $I:reg ".)"))
                     inv-def
                     (list (Inv $P $N:cal) (: $defeq (: $exists (&in $iota (Up $N:cal)) $. (InvI $P))))
                     (list (FUpd $E:cal_1 $E:cal_2 $P)
                           (: $defeq (&wand (&* $W:ws (TokEN $E:cal_1))
                                            (: $bupd $except0 (pare (&* $W:ws (TokEN $E:cal_2) $P))))))
                     (list (VS2 $P $E:cal_1 $E:cal_2 $Q)
                           (: $defeq (Pers (@ (&wand $P (FUpd $E:cal_1 $E:cal_2 $Q))))))))))
   (MB wp-full)))
(define $E:cal_f (_ $E:script $f))
(define $E-N (&setminus $E:cal $N:cal))
(define $E-i (&setminus $E:cal $iotaS))
(define (FU E1 E2 P) (FUpd E1 E2 P))
(define (FUm E1 E2) (FUpd E1 E2 (Mrow)))
(define $LP (Later $P))
;the conclusion of inv-access
(define (AccBody) (&* $LP (@ (&wand $LP (FU $E-N $E:cal $True)))))
;a linear derivation: rows (hyp goal label) from top to bottom,
;each horizontal line labelled at the judgment below it
(define (Deriv . row*)
  (apply Mtable
         #:attr* '((columnalign "right center left left")
                   (columnspacing "0.3em 0.3em 1.5em")
                   (rowspacing "0.7em")
                   (rowlines "solid"))
         (map (lambda (r)
                (Mtr (Mtd (car r)) (Mtd $vdash) (Mtd (cadr r))
                     (if (null? (cddr r)) (Mtd) (Mtd (caddr r)))))
              row*)))
(define $ctx (&* (InvI $P) $LP (TokDIS $iotaS)))
;Figure 15
(define fig15
  (Rules
   (list (Rule "fup-mono" (&vdash $P $Q) (&vdash (FU $E:cal_1 $E:cal_2 $P) (FU $E:cal_1 $E:cal_2 $Q)))
         (Rule "fup-intro-mask" (&sube $E:cal_2 $E:cal_1)
               (&vdash $True (FU $E:cal_1 $E:cal_2 (FU $E:cal_2 $E:cal_1 $True)))))
   (list (Rule "fup-trans" (&vdash (FU $E:cal_1 $E:cal_2 (FU $E:cal_2 $E:cal_3 $P)) (FU $E:cal_1 $E:cal_3 $P)))
         (Rule "fup-frame" (&vdash (&* $Q (FU $E:cal_1 $E:cal_2 $P))
                                   (FU (&uplus $E:cal_1 $E:cal_f) (&uplus $E:cal_2 $E:cal_f) (@ (&* $Q $P))))))
   (list (Rule "fup-upd" (&vdash (BUpd $P) (FUpd1 $E:cal $P)))
         (Rule "fup-timeless" (Timeless $P) (&vdash $LP (FUpd1 $E:cal $P))))
   (list (Rule "inv-persist" (&vdash (Inv $P $N:cal) (Pers (Inv $P $N:cal))))
         (Rule "inv-alloc" (&vdash $LP (FUpd1 $E:cal (Inv $P $N:cal)))))
   (list (Rule "inv-access" (&sube $N:cal $E:cal)
               (&vdash (Inv $P $N:cal) (FU $E:cal $E-N (AccBody)))))))
;Figure 16
(define fig16
  (Deriv
   (list (FU $E-i $E:cal $True) (FU $E-i $E:cal $True))
   (list (&* $ctx $True) (FU $E-i $E:cal $True) (Mtext "(7)"))
   (list (&* $ctx (FU $E-N $E-i $True)) (FU $E-N $E:cal $True) (Mtext "(6)"))
   (list (&* $ctx (FU $E-N $E-i $True)) (AccBody) (Mtext "(5)"))
   (list (&* $ctx (pare (FU $E-i $E-N (FU $E-N $E-i $True)))) (FU $E-i $E-N (AccBody)) (Mtext "(4)"))
   (list $ctx (FU $E-i $E-N (AccBody)) (Mtext "(3)"))
   (list (&* (InvI $P) (pare (FU $E:cal $E-i (&* $LP (TokDIS $iotaS))))) (FU $E:cal $E-N (AccBody)) (Mtext "(2)"))
   (list (Inv $P $N:cal) (FU $E:cal $E-N (AccBody)) (Mtext "(1)"))))
(define (Red* x) `(mstyle ((mathcolor "#c0392b")) ,x))
(define $sigma^ (&prime $sigma))
(define $->tp* (_^ (Mo "&rarr;") (Sf "tp") $*))
(define (Pr x i) (_^ x i (Mo "&prime;")))
(define $e^_1 (Pr $e $1))
(define $e^_i (Pr $e $i))
(define $e^_n (Pr $e $n))
(define $Expr:it (It "Expr"))
(define $State:it (It "State"))
(define $gHEAP (_ $gamma (Sc "Heap")))
(define $closeT (&wand $LP (FUpd $E-N $E:cal $True)))
(define $Sdef (&defeq (S. $sigma) (Own (: $auth:o (pare (&: $sigma (&fin $Loc:it (app $Ex:ra $Val))))) $gHEAP)))
;the full wp, state interpretation in red
(define wp-full*
  (let* ((inner (pare (&* (Red* (S. $sigma_2)) (WpSE $E:cal $e_2 Φ #t)
                          (BigSep (&in $e^ $ef) (WpSE $top $e^ (Bind $v $True) #t)))))
         (step (: $conj (Later (: $forall (&cm $e_2 $sigma_2 $ef) $.
                                  (&wand (@ (: (Cfg $e $sigma) $->t (Cfg $e_2 $sigma_2 $ef)))
                                         (FUm $empty $E:cal))))))
         (body (pare (Tab "left"
                          (list (Red. $e $sigma))
                          (list step)
                          (list (Ind 1 inner)))))
         (right (pare (Tab "left"
                           (list (&conj (&notin $e $Val)
                                        (: $forall $sigma $. (&wand (Red* (S. $sigma)) (FUm $E:cal $empty)))))
                           (list (Ind 1 body))))))
    (Tab "left"
         (list (&defeq (WpSE $E:cal $e Φ #t) (@ (&conj (&in $e $Val) (FUpd1 $E:cal (app Φ $e))))))
         (list (Ind 2 (: $disj right))))))
;Figure 17
(define fig17
  (Rules
   (list (Rule "wp-vup"
               (&vdash (FUpd1 $E:cal (WpE $E:cal $e (Bind $v (FUpd1 $E:cal (app Φ $v))))) (WpE $E:cal $e Φ))))
   (list (Rule "wp-atomic"
               (Atomic $e)
               (&vdash (FU $E:cal_1 $E:cal_2 (WpE $E:cal_2 $e (Bind $v (FU $E:cal_2 $E:cal_1 (app Φ $v)))))
                       (WpE $E:cal_1 $e Φ))))))
;derivation of wp-inv
(define wp-inv-deriv
  (let ((hyp (&* $LP (@ $closeT))))
    (Deriv
     (list $LP (WpE $E-N $e (Bind $v (&* $LP (app Φ $v)))))
     (list hyp (WpE $E-N $e (Bind $v (&* $LP (app Φ $v) (@ $closeT)))) (RLabel "wp-frame"))
     (list hyp (WpE $E-N $e (Bind $v (&* (app Φ $v) (FU $E-N $E:cal $True)))) (RLabel "wp-mono"))
     (list hyp (WpE $E-N $e (Bind $v (FU $E-N $E:cal (app Φ $v)))) (RLabel "fup-frame"))
     (list (Inv $P $N:cal) (FU $E:cal $E-N (WpE $E-N $e (Bind $v (FU $E-N $E:cal (app Φ $v))))) (RLabel "inv-access"))
     (list (Inv $P $N:cal) (WpE $E:cal $e Φ) (RLabel "wp-atomic")))))
(define iris_gu_p4
  (list
   (H2. "恢复Iris程序逻辑" #:id "sec-7")
   (P "在本章中, 我们将展示如何在基础逻辑之内编码" (Em "完整的") "Iris程序逻辑 (Jung et al., 2015, 2016) 的推理原理. "
      "最重要的是, 我们将导出访问不变式的核心证明规则" (RN "hoare-inv") " (" (Ref "sec-2.2")
      "), 它允许在一个原子表达式周围打开一个不变式:"
      (MB (Rule #f
                (HtE (&* (Later $P) $Q_1) $e $v (&* (Later $P) $Q_2) (&setminus $E:cal $N:cal))
                (Atomic $e)
                (&sube $N:cal $E:cal)
                (HtE (&* (Inv $P $N:cal) $Q_1) $e $v (&* (Inv $P $N:cal) $Q_2) $E:cal)))
      "我们也可以直接针对最弱前条件来陈述这条规则. 很容易证明下面这条最弱前条件规则蕴涵上面的规则:"
      (MB (Rule "wp-inv"
                (&vdash (Later $P) (WpE (&setminus $E:cal $N:cal) $e (Bind $v (&* (Later $P) (app Φ $v)))))
                (Atomic $e)
                (&sube $N:cal $E:cal)
                (&vdash (Inv $P $N:cal) (WpE $E:cal $e Φ)))))
   (P "在证明这些规则之前, 我们首先在" (Ref "sec-7.1") "中建立编码不变式所需的基础设施. 然后在" (Ref "sec-7.2")
      "中, 我们定义" (Em "花式更新模态") ", 它在基本更新模态的基础上增加了对访问不变式, 以及从永恒的命题上去掉later ("
      $later ") 的支持. 花式更新模态被用来恢复视图转移的概念. 在" (Ref "sec-7.3")
      "中, 我们接着给出最弱前条件的完整定义, 它扩展了" (Ref "sec-6.3.4")
      "中的定义, 增加了对打开不变式的支持, 并且还以程序表达式的语言为参数. 特别地, 我们将证明" (RN "wp-inv") ". 在"
      (Ref "sec-7.4") "中, 我们以完整的Iris程序逻辑的一个泛型充分性结果来结束本章.")
   (P "Iris程序逻辑的所有定义都列在" (Ref "fig-14") "中. 我们将在接下来的几节中详细解释它们.")
   (apply (Figure* #:id "fig-14") "Iris程序逻辑." fig14)
   (H3. "不变式" #:id "sec-7.1")
   (P "本节描述支配不变式的分配和访问的协议, 我们称之为" (Em "世界满足") ". " (Q "世界满足")
      "这个名字源于早先关于高阶有状态语言的Kripke逻辑关系模型的工作, 例如 (Dreyer et al., 2010); "
      "在那里, 它指的是这样一个全局不变式: 在每一步计算之后, 物理状态 (即堆) 都应当遵守到那时为止在逻辑关系证明中已经确立的任何不变式, "
      "这些不变式被编纂在逻辑关系的一个" (Q "可能世界") "参数之中. 在Iris中, 世界满足的含义与之相似, "
      "但它被推广为关于任意资源 (而不仅仅是物理资源) 的一个性质, 并直接表达为Iris基础逻辑中的一个公式; "
      "我们最终只需把它贯穿到视图转移和最弱前条件的定义之中, 就能把它作为一个全局不变式强制执行 (见" (Ref "sec-7.2") ").")
   (P "在" (Ref "sec-7.1.1") "中, 我们定义世界满足. 然而, 世界满足并不像" (RN "wp-inv") "那样使用命名空间" $N:cal
      "来标识不变式, 而是使用一种更简单的机制: 每个不变式都有一个动态选择的名字" (&in $iota $NN) ". 在" (Ref "sec-7.1.2")
      "中, 我们展示动态选择的名字的局限, 并引入命名空间的概念来克服这些局限.")
   (H4. "世界满足" #:id "sec-7.1.1")
   (P "在Iris基础逻辑中定义不变式的关键想法是定义单独一个全局不变式" $W:ws ", 称为" (Em "世界满足") ", 它记录了"
      (Em "所有") "现存的不变式. 世界满足的定义如下:"
      (MB (apply Tab "right left" #:attr* '((columnspacing "0.3em") (rowspacing "0.4em"))
                 (append (W-def (&-> $NN $iProp)) (list inv-def)))))
   (P "这里, " (&: $I:reg (&-> $NN $iProp)) "是所有现存不变式的一个登记表. 迭代的分离合取" $bigsep
      "确保那些尚未被打开的不变式确实成立. 我们使用两个令牌 (" (TokDIS $iotaS) "和" (TokEN $iotaS)
      ") 来记录不变式是否已被打开; 这一机制将在下面更详细地解释.")
   (P "世界满足不仅确保现存的不变式成立, 还确保这些不变式与联结词" (InvI $P) "的出现绑在一起, 这些出现见证了" $P
      "已经在" $I:reg "中被登记为名为" $iota "的不变式. 实现这一点的机制, 与" (Ref "sec-6.3.2") "中把堆" $sigma
      "与指向联结词" (&\|-> $ell $v) "绑在一起的机制相似: 即权威相机. 对于堆, 我们使用的是相机"
      (app $Auth:ra (&fin $Loc:it (app $Ex:ra $Val))) ", 而对于不变式, 我们将使用" (app $Auth:ra $invmap)
      ". 这两个相机在下面这些关键方面有所不同:"
      (Ul (Li "我们在这里所维护的映射存储的不是值, 而是命题 (类型为" $iProp "). 这是借助高阶幽灵状态实现的, "
              "这意味着我们必须用一个later " $Later "来守卫" $iProp "的出现. 形式地, 我们用下面的函数来实例化Iris:"
              (MB (&defeq (app $F_INV $X) (app $Auth:ra (&fin $NN (app $Ag:ra (LaterT $X)))))))
          (Li "我们并不想像对堆位置那样表达对不变式的独占所有权. 相反, 不变式的全部意义在于" (Em "共享")
              ", 所以我们需要确保对于给定名字的不变式是什么, 每个人都" (Em "一致同意") ". 为此, 我们使用一致相机" $Ag:ra
              ", 而不是独占相机" $Ex:ra ".")))
   (P "在世界满足" $W:ws "和不变式联结词" (InvI $P) "的定义中, 我们以如下方式使用相机" (app $Auth:ra $invmap) "的元素:"
      (Ul (Li "对片段" (Frag (Sing $iota (AgNext $P))) "的所有权陈述" $P "被登记为名为" $iota "的不变式, 以及")
          (Li "对权威元素" (Auth $AgNextI) "的所有权陈述" $I:reg "是所有已登记不变式的完整映射.")))
   (P "这个相机享有下面这些性质:"
      (MB (Tab "right left" #:attr* '((columnspacing "1em") (rowspacing "0.4em"))
               (list "" (&= (Core (Frag (Sing $iota (AgNext $P)))) (Frag (Sing $iota (AgNext $P)))))
               (list "" (&=> (Valid (&d* (Auth $AgNextI) (Frag (Sing $iota (AgNext $P)))))
                             (@ (&<=> (Later (Reg $iota)) (Later $P)))))
               (list (If (&notin $iota (Dom $I:reg)))
                     (&fpu (Auth $AgNextI)
                           (&d* (Auth (AgNext (: $I:reg (bra0 (&<- $iota $P))))) (Frag (Sing $iota (AgNext $P))))))))
      "这些性质进而产生了下面的规则:"
      (MB (Laws
           (list "" "" (&vdash (InvI $P) (Pers (InvI $P))) (RLabel "(invreg-persist)"))
           (list "" "" (&vdash (&* (Own (Auth $AgNextI) $gINV) (InvI $P)) (&<=> (Later (Reg $iota)) (Later $P)))
                 (RLabel "(invreg-agree)"))
           (list "" "" (&vdash (&conj (&notin $iota (Dom $I:reg)) (Own (Auth $AgNextI) $gINV))
                               (BUpd (pare (&* (Own (Auth (AgNext (: $I:reg (bra0 (&<- $iota $P))))) $gINV) (InvI $P)))))
                 (RLabel "(invreg-alloc)")))))
   (P "规则" (RN "invreg-persist") "由片段的核" (Core $hole) "的定义得出. 规则" (RN "invreg-agree")
      "见证了登记表与片段在某个特定名字所管理的命题上" (Em "一致") ". 注意, 我们只得到带一个later " $later
      "的双向蕴涵, 因为" $iProp "在" (app $Auth:ra $invmap) "中的出现必然由一个later " $Later
      "守卫. 这条规则由复合权威元素和片段元素的有效性性质得出. 最后, " (RN "invreg-alloc")
      "可以用来创建一个新的不变式, 前提是新的名字尚未被使用. 这条规则由上面的保框更新得出.")
   (P "朴素地, 我们可能会认为世界满足应当总是要求所有不变式都成立. 然而, 这行不通: 毕竟, 在单独一个原子执行步骤之内, "
      "线程被允许" (Em "暂时破坏") "不变式, 只要它们在该步骤结束时恢复这些不变式即可. 为了支持这一点, 世界满足把不变式保持在两种状态之一: "
      "要么它们是" (Em "启用的") " (当前被强制执行), 要么它们是" (Em "禁用的")
      " (当前被某个线程破坏). 于是, 最弱前条件联结词的定义将确保不变式被禁用的时间永远不会超过一个原子步骤. "
      "也就是说, 在物理计算步骤之间, 没有任何不变式被留在禁用状态.")
   (P "打开 (即禁用) 和关闭 (即重新启用) 一个不变式的协议使用两个" (Em "独占令牌") ": 一个" (Em "启用") "令牌"
      (TokEN $iotaS) ", 它见证该不变式当前是启用的, 并给予禁用它的权利; 以及对偶地, 一个" (Em "禁用") "令牌"
      (TokDIS $iotaS) ". 这些令牌由下面两个简单的RA控制:"
      (MB (split16 (&defeq $En:ra (&\| (app $weierp $NN) $invalid))
                   (&defeq $Dis:ra (&\| (app $Pfin $NN) $invalid))))
      "这两个RA的复合都是不相交并. " (Em "无效") "元素" $invalid "负责处理重叠集合的复合.")
   (P "让我们再看一看世界满足" $W:ws "的定义, 看看这些令牌是如何使用的. 对于每个不变式" $iota
      ", 要么它是启用的并被维护着 -- 在这种情况下世界满足" (Em "拥有") (Later (Reg $iota))
      " -- 要么该不变式是禁用的. 此外, 与人们朴素地可能期望的相反, 世界满足在" $iota "启用时拥有禁用令牌"
      (TokDIS $iotaS) ", 而在" $iota "禁用时拥有启用令牌" (TokEN $iotaS)
      ". 我们很快就会看到为什么这样能实现启用/禁用令牌的预期语义. 需要注意的是, " (InvI $P) "仅仅意味着登记表把"
      $iota "映射到" $P "; 它并没有说" $iota "是否启用.")
   (P (B "世界满足的性质.") " 有了这个编码, 我们就可以证明下面这些为不变式的分配, 打开和关闭建模的关键性质:"
      (MB (Rules
           (list (Rule "wsat-alloc"
                       (Txt $E:cal "是无穷的")
                       (&wand (&* $W:ws (Later $P)) (BUpd (pare (&* $W:ws (: $exists (&in $iota $E:cal) $. (InvI $P))))))))
           (list (Rule "wsat-openclose"
                       (&vdash (InvI $P) (&<=> (&* $W:ws (TokEN $iotaS)) (&* $W:ws (Later $P) (TokDIS $iotaS)))))))))
   (P "让我们更详细地看一看" (RN "wsat-openclose") "的方向"
      (&vdash (InvI $P) (&=> (&* $W:ws (TokEN $iotaS)) (&* $W:ws (Later $P) (TokDIS $iotaS))))
      "的证明. 我们首先使用" (RN "invreg-agree") "得知世界满足所维护的权威登记表" $I:reg "在索引" $iota
      "处包含我们的不变式" $P ". 于是我们从大分离合取中得到" (&disj (@ (&* (Later $P) (TokDIS $iotaS))) (TokEN $iotaS))
      ". 由于我们还拥有启用令牌" (TokEN $iotaS) ", 我们可以排除右析取支, 并推出该不变式当前是启用的. "
      "于是我们取出" (Later $P) "和禁用令牌, 转而把启用令牌放进" $W:ws ", 从而禁用该不变式. 这就完成了证明.")
   (P (RN "wsat-alloc") "的证明稍微更微妙一些. 特别地, 我们必须小心地挑选新的不变式名字, 使得: (a) 它在" $E:cal
      "中, (b) 它尚未在" $I:reg "中被使用, 以及 (c) 我们可以为该名字创建一个禁用令牌, 并把它与" (Later $P)
      "一起放进" $W:ws ". 由于禁用令牌是用" (Em "有限") "集合建模的, 只有有限多个禁用令牌能够被分配, "
      "所以总是有可能挑选一个合适的新鲜名字.")
   (H4. "不变式命名空间" #:id "sec-7.1.2")
   (P "我们已经定义了命题" (InvI $P) ", 它表达的是" $P "作为一个名为" $iota "的不变式被维护着这一知识. 这种命名不变式的方式有两个局限:"
      (Ol (Li "不变式的名字是无结构的. 在一个使用" $n "个不变式的证明中, 我们会有" $n "个名字. "
              "如果我们希望同时打开这些不变式的任意组合, 我们就必须记录" (^ $n $2) "个相互之间的不等关系, 以确保所有名字都是不同的.")
          (Li "更糟的是, 不变式的具体名字是在不变式被分配时挑选的, 所以它们不可能是静态已知的 (见"
              (RN "wsat-alloc") "中的存在量词).")))
   (P "为了解决这些问题, 我们把不变式组织在" (Em "命名空间") (&in $N:cal (app $List $NN))
      "中. 命名空间可以被看作是完全限定的类名, 因而具有树状的结构. 例如, " (Code "org.iris") "有像"
      (Code "org.iris.lock") "和" (Code "org.iris.barrier") "这样的子命名空间.")
   (P "解决 (2) 的关键在于, 每个命名空间" $N:cal (Em "包含") "无穷多个名字, 它们由" $N:cal "的闭包"
      (&sube (Up $N:cal) $NN) "给出:"
      (MB (&defeq (Up $N:cal) (SetB (app $f $N:cal^) (Txt $N:cal^ "是" $N:cal "的子命名空间"))))
      "这里, " $f "是一个从" (app $List $NN) "到" $NN "的单射, 它是存在的, 因为" (app $List $NN)
      "是可数无穷的. 现在我们定义:"
      (MB (&defeq (Inv $P $N:cal) (: $exists (&in $iota (Up $N:cal)) $. (InvI $P)))))
   (P "让我们看看这个定义如何解决前面提到的问题:"
      (Ol (Li "只要命名空间" $N:cal_1 "和" $N:cal_2 "互不为对方的子命名空间, 我们就知道"
              (&= (&cap (Up $N:cal_1) (Up $N:cal_2)) $empty) ", 因此它们可以被同时打开. 例如, 无论" $N:cal
              "如何选择, 命名空间" (: $N:cal (Tt ".lock")) "和" (: $N:cal (Tt ".barrier"))
              "都代表不相交的不变式名字集合.")
          (Li "由于每个命名空间" $N:cal "代表一个无穷集合" (Up $N:cal) ", 一旦我们分配了一个不变式, 就可以使用任何"
              (&in $iota (Up $N:cal)) ". 这产生了下面的规则:"
              (MB (Rule "wsat-alloc-namesp"
                        (&wand (&* $W:ws (Later $P)) (BUpd (pare (&* $W:ws (Inv $P $N:cal))))))))))
   (P "特别地, 存在量词不见了 (或者更确切地说, 它被隐藏了起来). 从现在起, 在没有歧义的时候, 我们将用" $N:cal
      "代替" (Up $N:cal) " -- 特别是当" $N:cal "被用在期望一个掩码" $E:cal "的地方时.")
   (H4. "可取消的不变式" #:id "sec-7.1.3")
   (P "上面所描述的不变式是持续的: 一旦被分配, 它们就必须永远被满足. 乍一看, 这似乎会在推理执行内存释放的代码时导致问题. "
      "例如, 一个可以被释放的锁在被销毁时必须" (Q "拆除") "它的不变式. 然而, Iris的幽灵状态足够强大, 可以编码这样的"
      (Em "可取消的不变式") " -- 即附带一种额外机制的不变式, 这种机制可以拆除不变式, 并重新获得对该不变式所保护的资源的完全所有权. "
      "事实上, 在处理支持内存释放的语言的Iris工作 (Jung et al., 2018; Kaiser et al., 2017) 中, 可取消的不变式已经被证明是至关重要的. "
      "它们的编码在我们的附录 (Iris Team, 2017) 中有形式的描述.")

   (H3. "视图转移与花式更新模态" #:id "sec-7.2")
   (P "在定义最弱前条件并证明关于不变式的规则之前, 我们还需要讲一讲Iris程序逻辑的另一个部分: 视图转移 (" $vs
      "). 它们扮演三种角色:"
      (Ol (Li "它们允许保框更新, 这由规则" (RN "ghost-update") "实现:"
              (MB (Rule #f (&fpu $a $B) (VS (Own $a $gamma) $E:cal (: $exists (&in $b $B) $. (Own $b $gamma))))))
          (Li "它们允许从一个永恒的命题上剥去later模态, 这由规则" (RN "vs-timeless") "实现:"
              (MB (Rule #f (Timeless $P) (VS $LP $E:cal $P))))
          (Li "它们允许访问不变式, 这由下面这条我们之前没有展示过的规则实现:"
              (MB (Rule #f
                        (VS (&* $LP $Q_1) $E-N (&* $LP $Q_2))
                        (&sube $N:cal $E:cal)
                        (VS (&* (Inv $P $N:cal) $Q_1) $E:cal (&* (Inv $P $N:cal) $Q_2)))))))
   (P "我们已经见过两个联结词, 分别可以承担视图转移的第一种" (Em "或") "第二种角色: 基本更新模态" $bupd
      ", 它可以用来进行保框更新 (" (RN "upd-update") "); 以及except-0模态" $except0
      ", 它可以用来剥去永恒命题上的later (" (RN "&#x25C7;-timeless") ").")
   (P "现在我们来定义一个新的模态, 它涵盖了基本更新模态" $bupd "和except-0模态" $except0
      ", 并且还能承担最后一种角色: 访问不变式. 这个模态称为" (Em "花式更新模态") (FUm $E:cal_1 $E:cal_2)
      ", 定义如下:"
      (MB (Lines
           (&defeq (FU $E:cal_1 $E:cal_2 $P)
                   (&wand (&* $W:ws (TokEN $E:cal_1))
                          (: $bupd $except0 (@ (&* $W:ws (TokEN $E:cal_2) $P)))))
           (&defeq (FUpd1 $E:cal $P) (FU $E:cal $E:cal $P)))))
   (P "在深入讨论这个模态的定义或证明规则 (见" (Ref "fig-15")
      ") 之前, 我们先提一下: 正如Hoare三元组是用最弱前条件定义的, 视图转移是用花式更新定义的:"
      (MB (Lines
           (&defeq (VS2 $P $E:cal_1 $E:cal_2 $Q) (Pers (@ (&wand $P (FU $E:cal_1 $E:cal_2 $Q)))))
           (&defeq (VS $P $E:cal $Q) (VS2 $P $E:cal $E:cal $Q))))
      "利用" (Ref "fig-15") "中花式更新模态的规则, 很容易确立本文中见过的那些关于视图转移的规则.")
   ((Figure* #:id "fig-15")
    "花式更新模态与不变式的规则."
    (MB fig15))
   (P (FU $E:cal_1 $E:cal_2 $P) "背后的直觉是表达对这样一些资源的所有权: 如果我们进一步假定" $E:cal_1
      "中的不变式是启用的, 那么我们就可以进行一次" (Em "保框更新") ", 使得最终我们拥有" $P ", 并且" $E:cal_2
      "中的不变式是启用的. 观察" (FU $E:cal_1 $E:cal_2 $P) "的定义, 就可以看出它如何支持视图转移的所有花式角色:"
      (Ol (Li "花式更新模态的核心是一个基本更新模态, 它允许进行保框更新 (见" (Ref "fig-15") "中的规则" (RN "fup-upd") ").")
          (Li "这个模态纳入了except-0模态" $except0 ", 因而能够从永恒的命题上去掉later (见" (Ref "sec-5.7")
              "和" (RN "fup-timeless") ").")
          (Li "最后, 这个模态" (Q "贯穿") "世界满足, 意思是" (FU $E:cal_1 $E:cal_2 $P) "的证明可以使用" $W:ws
              ", 但也必须重新确立它. 此外, 在两个掩码" $E:cal_1 "和" $E:cal_2 "的控制下, 这个模态提供并消耗"
              (Q "启用") "令牌. 第一个掩码控制哪些不变式对该模态可用, 第二个掩码控制之后哪些不变式仍然可用 (见"
              (RN "inv-access") "). 也可以分配新的不变式 (" (RN "inv-alloc")
              "). 注意, 这主要是为了方便: 把令牌当作掩码, 而不是当作底层的幽灵资源来处理, "
              "这样在证明中大部分不关心它们的地方, 它们就不会碍事.")))
   (P "规则" (RN "fup-mono") ", " (RN "fup-trans") "和" (RN "fup-frame") "对应于" (Ref "fig-11")
      "中基本更新模态的相关规则. 我们还可以导出一条对应于" (RN "upd-intro") "的规则:"
      (MB (Rule "fup-intro" (&vdash $P (FUpd1 $E:cal $P))))
      "它由" (RN "fup-intro-mask") ", " (RN "fup-trans") "和" (RN "fup-frame") "得出 (或者, 也可以由"
      (RN "fup-upd") "得出).")
   (P "需要特别注意的是, " (Em "没有") "像" (&vdash $P (FU $E:cal_1 $E:cal_2 $P))
      "这样的规则能让我们引入任意的" (Em "改变掩码的") "花式更新. 对于形如" (FUm $E:cal_1 $E:cal_2)
      "的目标, 两个掩码不同这一事实实际上构成了一项我们必须解除的" (Em "义务")
      " -- 通常的做法是消去花式更新模态, 直到掩码" (Em "确实") "相同为止. "
      "这之所以行得通, 是因为消去一个改变掩码的花式更新只会改变目标中两个掩码里的"
      (Em "第一个") ":"
      (MB (Rule "fup-change-mask"
                (&vdash (&* $R $P) (FU $E:cal_2 $E:cal_3 $Q))
                (&vdash (&* $R (FU $E:cal_1 $E:cal_2 $P)) (FU $E:cal_1 $E:cal_3 $Q))))
      "可以看到, 消去一个掩码为" $E:cal_1 "和" $E:cal_2 "的更新, 效果是把结论中的第一个掩码从" $E:cal_1 "变为" $E:cal_2
      ", 而第二个掩码 (" $E:cal_3 ") 不受影响. " (RN "fup-change-mask") "由" (RN "fup-frame") ", " (RN "fup-mono")
      "和" (RN "fup-trans") "得出.")
   (P "作为处理改变掩码的更新的一个更具体的例子, 我们来证明" (Ref "fig-15") "中的规则" (RN "inv-access")
      ". 这条规则看起来可能相当晦涩; 我们将在下一节中看到如何用它导出" (RN "wp-inv")
      ". 它的证明依赖于下面两个改变掩码的更新, 二者都以" (RN "wsat-openclose") "为核心:"
      (MB (Rules
           (list (Rule "inv-open" (&in $iota $E:cal)
                       (VS2 (InvI $P) $E:cal $E-i (&* $LP (TokDIS $iotaS))))
                 (Rule "inv-close" (&in $iota $E:cal)
                       (VS2 (&* (InvI $P) $LP (TokDIS $iotaS)) $E-i $E:cal $True))))))
   (P "我们较详细地讨论" (RN "inv-open") "的证明; " (RN "inv-close") "的证明与之非常相似."
      (Ul (Li "为了证明" (RN "inv-open") ", 我们首先展开花式更新模态的定义. 于是可以假定" (InvI $P) ", " $W:ws
              "以及启用令牌" (TokEN $E:cal) ". 从这些假设出发, 我们现在要证明"
              (BUpd (&* $W:ws (TokEN (&setminus $E:cal $iota)) $LP (TokDIS $iotaS))) ".")
          (Li "我们把启用令牌" (TokEN $E:cal) "拆分为" (TokEN $iotaS) "和" (TokEN $E-i) ".")
          (Li "我们实际上不需要进行任何保框更新, 所以只需应用" (RN "upd-intro") ". 此外, 我们拥有使用"
              (RN "wsat-openclose") "所需的假设, 它给出" $W:ws ", 禁用令牌" (TokDIS $iotaS) "以及" $LP
              ". 于是可以轻松地解除目标.")))
   (P "现在, 只用规则" (RN "inv-open") ", " (RN "inv-close") "以及" (Ref "fig-15") "中的一些规则, 就可以证明"
      (RN "inv-access") ". 下面我们给出详细的说明, 与" (Ref "fig-16") "中的推导对照阅读. "
      "{译注: 原文的" (Ref "fig-16") "是一棵每步只有一个前提的推导树. 为了排版紧凑, 这里把它改写成自上而下的一列判断, "
      "每条横线下方的判断由该行右侧编号的那一步得到.} ")
   ((Figure* #:id "fig-16")
    (Span (RN "inv-access") "的推导.")
    (MB fig16))
   (Ol (Li "我们从假定" (Inv $P $N:cal) "开始, 由它出发要证明" (FU $E:cal $E-N (AccBody))
           ". 根据" (Inv $P $N:cal) "的定义, 这意味着存在" (&in $iota $N:cal) "使得" (InvI $P) ". 于是, 利用"
           (RN "inv-open") "和" (InvI $P) ", 我们可以把" (FU $E:cal $E-i (&* $LP (TokDIS $iotaS)))
           "添加到假设中. 我们可以保留" (InvI $P) ", 因为它是持续的.")
       (Li "现在应用" (RN "fup-change-mask") ", 这意味着新假设上的更新模态被去掉, 而目标变为"
           (FUm $E-i $E-N) $..h ". 请注意, 由于应用了有两个" (Em "不同") "掩码的视图转移" (RN "inv-open")
           ", 目标中的第一个掩码从" $E:cal "变成了" $E-i ".")
       (Li "我们没有别的不变式要打开了, 但目标仍然是一个改变掩码的更新. 这时就要用到" (RN "fup-intro-mask")
           ". 做法与上一步应用" (RN "inv-open") "时大致相同: 首先, 我们得到一个新的假设"
           (FU $E-i $E-N (FU $E-N $E-i $True)) ".")
       (Li "接下来应用" (RN "fup-change-mask") ", 它消去新假设中两个更新模态里外层的那个, 并把目标变为"
           (FUm $E-N $E-N) $..h ". 由于两个掩码相同, 现在可以用" (RN "fup-intro") "去掉目标中的花式更新.")
       (Li "由于我们有假设" $LP ", 现在可以解除目标的左半部分. 对于右半部分, 我们立即再次假定" $LP ", 目标变为"
           (FU $E-N $E:cal $True) ".")
       (Li "利用" (RN "fup-change-mask") "和假设" (FU $E-N $E-i $True) " (它来自通过" (RN "fup-intro-mask")
           "得到的那个更新), 目标变为" (FU $E-i $E:cal $True) ".")
       (Li "现在目标直接由" (RN "inv-close") "和余下的假设得出."))

   (H3. "最弱前条件" #:id "sec-7.3")
   (P "现在我们来定义最弱前条件, 使它不仅支持" (Ref "fig-13") "中的规则, 也支持" (Ref "fig-17")
      "中的规则. 我们还将展示如何从" (RN "wp-atomic") "和" (RN "inv-access") "导出引出了这一整章的那条规则"
      (RN "wp-inv") ".")
   (P "与" (Ref "sec-6") "中给出的定义相比, 有两个关键的区别: 首先, 我们使用花式更新模态而不是基本更新模态. "
      "其次, 我们不想把最弱前条件的定义绑定在某个特定的语言上, 而是泛型地适用于任何表达式和状态的概念, 以及任何归约关系.")
   (P "因此, 本节中的定义以一个语言为参数, 一个语言由以下部分组成:"
      (Ul (Li "一个表达式的集合" $Expr:it ",")
          (Li "一个值的集合" (&sube $Val $Expr:it) ",")
          (Li "一个状态的集合" $State:it ", 以及")
          (Li "一个逐线程的步进关系"
              (&sube (@ $->t) (&c* (@ (&c* $Expr:it $State:it)) (@ (&c* $Expr:it $State:it (app $List $Expr:it)))))
              "."))
      "它们应当满足: 如果" (: (Cfg $e $sigma) $->t (Cfg $e^ $sigma^ $ef)) ", 那么" (&notin $e $Val) ".")
   (P "以语言为参数的一个后果是, 我们不能再假定物理状态是一个以不交并为复合的值的堆. 因此, 我们不使用"
      (Ref "sec-6.3") "中定义的权威堆, 而是让最弱前条件再以一个谓词" (&: $S:si (&-> $State:it $iProp:sem))
      "为参数, 这个谓词称为" (Em "状态解释") ". 在" (&= $State:it (&fin $Loc:it $Val)) "的情形下, 取"
      (MB $Sdef)
      "就可以恢复" (Ref "sec-6.3") "中的定义和规则. 更复杂的分离形式, 如分数许可 (Boyland, 2003; Bornat et al., 2005), "
      "可以通过使用合适的相机并相应地定义" $S:si "得到.")
   (P "给定状态解释" (&: $S:si (&-> $State:it $iProp:sem)) ", 我们的最弱前条件定义如下 (与"
      (Ref "sec-6.3.4") "相比改动之处用红色标出):"
      (MB wp-full*))
   (P "状态解释" $S:si "通常从上下文中就能看清, 所以我们常常略去它, 只写作" (WpE $E:cal $e Φ) ". "
      (WpE $E:cal $e Φ) "的掩码" $E:cal "用在花式更新模态的" (Q "外侧") ", 使它们可以访问这些不变式. "
      (Q "内侧") "的掩码是" $empty ", 表示关于安全性和进展的推理可以暂时打开/禁用" (Em "所有")
      "不变式. 分叉出的线程" $ef "可以访问完整的掩码" $top ", 因为它们要到" (Em "下一条")
      "指令才开始运行, 所以不受此刻有哪些不变式可用的限制. 注意, 这个定义要求" $E:cal
      "中的所有不变式在每个物理步骤之后都重新启用: 这对应于不变式只能被原子地打开这一事实.")
   ((Figure* #:id "fig-17")
    "带不变式的最弱前条件的新规则."
    (MB fig17))
   (P "除了" (Ref "sec-6") "中已经介绍过的规则, 这一版本的最弱前条件联结词还让我们能够证明 (除其他规则外) "
      (Ref "fig-17") "中的新规则. 规则" (RN "wp-vup")
      "表明整个联结词及其后条件都处在花式更新模态之下, 所以我们可以自由地添加/去掉这个模态.")
   (P "最后, 我们来看" (RN "wp-atomic") ", 它用来在原子表达式周围打开不变式. 这条规则与" (RN "wp-vup")
      "相似, 关键的区别在于它可以" (Em "改变掩码") ". 在十字转门的左边, 我们可以先打开一些不变式, 然后推理" $e
      ", 再关闭这些不变式. 这是可靠的, 因为" $e "是原子的. 导出" (RN "wp-inv") "需要用到规则" (RN "wp-atomic") ":"
      (MB wp-inv-deriv)
      "{译注: 原文推导中" (RN "inv-access") "那一行的后条件把约束变量写作" $x ", 应为" $v
      "的笔误, 这里已改正. 推导的排法同" (Ref "fig-16") ", 每条横线由其下方一行右侧的规则得到.} ")
   (H3. "充分性" #:id "sec-7.4")
   (P "为了说明" (Wp $e $phi) "确实对程序的执行做出了预期的陈述, 我们证明下面的" (Em "充分性定理") ".")
   ((Theorem* #:id "thm-7")
    (B "(最弱前条件的充分性)") " 令" $phi "为一个一阶谓词. 如果"
    (&vdash $True (FUpd1 $top (: $exists (&: $S:si (&-> $State:it $iProp)) $. (&* (S. $sigma) (WpSE $top $e $phi)))))
    ", 其中" $S:si "是状态解释谓词, 并且" (: (Cfg $e $sigma) $->tp* (Cfg (: $e^_1 $..h $e^_n) $sigma^)) ", 那么:"
    (Ol (Li "对任何" $e^_i ", 要么" $e^_i "是一个值, 要么" (Red. $e^_i $sigma^) ";")
        (Li "如果" $e^_1 " (主线程) 是一个值" $v ", 那么" (app $phi $v) ".")))
   (P "这个定理的证明与" (Ref "thm-6") "的证明相似. 一个值得注意的区别是, 现在定理的使用者必须选定状态解释谓词" $S:si
      ", 它在定理中是在更新模态之下被存在量化的. 原因在于, 通常必须先分配一些幽灵变量, 然后才能定义这个谓词. "
      "例如, 只有在名为" $gHEAP "的幽灵变量分配之后, 才能定义下面这个谓词 -- 也就是我们为简单的类ML语言所用的谓词:"
      (MB $Sdef))
   ))
