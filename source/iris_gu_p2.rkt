#lang racket
(provide iris_gu_p2)
(require SMathML "iris_gu_defs.rkt")
;local notation: constructors of RA elements (sans-serif, unlike program values)
(define $inl:ra (Ctor "inl"))
(define $inr:ra (Ctor "inr"))
(define $ex (Ctor "ex"))
(define $ag0 (_ (Ctor "ag") $0))
(define $ag (Ctor "ag"))
(define (InlR a) (app $inl:ra a))
(define (InrR a) (app $inr:ra a))
(define (Ex x) (app $ex x))
(define $ex0 (: $ex $af $unit))
(define (Ag0 x) (app $ag0 x))
(define (Ag x) (app $ag x))
;names of RAs (small caps)
(define $Ex:ra (Sc "Ex"))
(define $Ag0:ra (_ (Sc "Ag") $0))
(define $Ag:ra (Sc "Ag"))
(define $Oneshot:ra (Sc "Oneshot"))
(define (SumRA A B) (: A (_ $+ $invalid) B))
(define (ValidSub k a) (app (_ $V:bar k) a))
(define $exclusive (Sf "exclusive"))
(define (Exclusive a) (app $exclusive a))
(define $dom (Rm "dom"))
(define (Dom f) (app $dom f))
(define (Upd f i a) (: f (bra0 (&<- i a))))
(define $weierp (Mi "&weierp;"))
(define $M_i (_ $M $i))
(define $M_j (_ $M $j))
(define $P_1 (_ $P $1))
(define $P_2 (_ $P $2))
(define (OwnI a) (Own a $gamma))
(define (A. g) (app $A g))
(define (Q. g) (app $Q g))
(define $A:g (A. $gamma))
(define $Q:g (Q. $gamma))
(define (If . x*) (apply Txt "若" $quad x*))
;Figure 6
(define fig6
  (Rules
   (list (Rule "own-op"
               (&<=> (OwnG (&d* $a $b)) (&* (OwnG $a) (OwnG $b))))
         (Rule "own-unit"
               (&=> $True (OwnG $varepsilon)))
         "")
   (list (Rule "own-core"
               (&<=> (OwnG (Core $a)) (Pers (OwnG (Core $a)))))
         (Rule "own-valid"
               (&=> (OwnG $a) (ValidM $a))))
   (list (Rule "own-update"
               (&fpu $a $B)
               (VS0 (OwnG $a) (: $exists (&in $b $B) $. (OwnG $b))))
         "")))
;local notation
(define $Res (It "Res"))
(define $SProp (It "SProp"))
(define $F:fn (It "F"))
(define (F. x) (app $F:fn x))
(define $mon (Mtext "mon"))
(define (&mon A B) (: A (^^ $-> $mon) B))
(define (&nex A B) (: A (^^ $-> $ne) B))
(define $Delta:ofe (Mo "&Delta;" #:attr* '((rspace "0"))))
(define (Discrete X) (: $Delta:ofe X))
(define (=n n) (^^ $= n))
(define (Eqn n a b) (: a (=n n) b))
(define (RelN n) (@ (=n n)))
(define (SubN n A B) (: A (^^ $sube n) B))
(define $c_inf (_ $c $inf))
(define $c_n (_ $c $n))
(define $c_m (_ $c $m))
(define (Chain c) (_ (@ c) (&in $n $NN)))
(define $T:ofe (It "T"))
(define $U:ofe (It "U"))
(define (Law f l) (list f "" "" (RLabel l)))
(define (SetN . p) (SetB $n (apply : p)))
;Figure 7
(define fig7
  (list
   (P "一个" (Em "有序等价族") " (OFE) 是一个元组"
      (tu0 $T:ofe (_ (@ (&sube (=n $n) (&c* $T:ofe $T:ofe))) (&in $n $NN)))
      ", 满足:"
      (MB (Laws
           (Law (: $forall $n $. (Txt (RelN $n) "是一个等价关系")) "(ofe-equiv)")
           (Law (: $forall (&cm $n $m) $. (&=> (&>= $n $m) (&sube (RelN $n) (RelN $m)))) "(ofe-mono)")
           (Law (: $forall (&cm $x $y) $. (&<=> (&= $x $y) (@ (: $forall $n $. (Eqn $n $x $y))))) "(ofe-limit)"))))
   (P "一个" (Em "完备OFE") " (COFE) 是一个满足下面条件的OFE " $T:ofe ":"
      (MB (Laws
           (Law (: $forall (Chain $c_n) $.
                   (&=> (@ (: $forall (&cm $n $m) $. (&=> (&<= $n $m) (Eqn $n $c_m $c_n))))
                        (: $exists $c_inf $. $forall $n $. (Eqn $n $c_n $c_inf))))
                "(ofe-compl)"))))
   (P "一个函数" (&: $f (&-> $T:ofe $U:ofe)) "是" (Em "非扩张的") ", 如果:"
      (MB (Laws
           (Law (: $forall (&cm $n $x $y) $. (&=> (Eqn $n $x $y) (Eqn $n (app $f $x) (app $f $y))))
                "(ofe-nonexp)"))))
   (P "一个函数" (&: $f (&-> $T:ofe $U:ofe)) "是" (Em "压缩的") ", 如果:"
      (MB (Laws
           (Law (: $forall (&cm $n $x $y) $.
                   (&=> (@ (: $forall (&< $m $n) $. (Eqn $m $x $y))) (Eqn $n (app $f $x) (app $f $y))))
                "(ofe-contr)"))))))
;Figure 8
(define fig8
  (Tab "left right center left" #:attr* '((columnspacing "1em 0.5em 1em") (rowspacing "0.4em"))
       (list (Mtext "步索引命题:") (: $SProp $defeq)
             "" (SetB (&in $X (app $weierp $NN))
                      (: $forall (&>= $n $m) $. (&=> (&in $n $X) (&in $m $X)))))
       (list "" (: (Eqn $n $X $Y) $defeq) ""
             (: $forall (&<= $m $n) $. (&<=> (&in $m $X) (&in $m $Y))))
       (list "" (: (SubN $n $X $Y) $defeq) ""
             (: $forall (&<= $m $n) $. (&=> (&in $m $X) (&in $m $Y))))
       (list (Mtext "离散:") (: (Discrete $X) $defeq) "" $X)
       (list "" (: (Eqn $n $x $y) $defeq) "" (&= $x $y))
       (list (Mtext "Later:") (: (LaterT $T:ofe) $defeq) "" (SetB (Next $x) (&in $x $T:ofe)))
       (list "" (: (Eqn $n (Next $x) (Next $y)) $defeq) ""
             (&disj (&= $n $0) (Eqn (&- $n $1) $x $y)))))
(define $OFE (Mi "OFE" #:attr* '((mathvariant "bold"))))
(define (AgT) (app $Ag:ra $T:ofe))
(define $Pfin (^ $weierp (Mtext "fin")))
(define $neqn (^^ $!= $n))
(define (ValidSubN k a) (app (_ $V:cal k) a))
(define $a_1 (_ $a $1))
(define $a_2 (_ $a $2))
(define $b_1 (_ $b $1))
(define $b_2 (_ $b $2))
(define $c_1 (_ $c $1))
(define $c_2 (_ $c $2))
(define (InN n a) (&in n a))
;Figure 9
(define fig9
  (list
   (P "一个" (Em "相机") "是一个元组"
      (tu0 (&: $M $OFE) (&: $V:cal (&ne $M $SProp)) (&: (Core $hole) (&ne $M (Opt $M)))
           (&: (@ $d*) (&ne (&c* $M $M) $M)))
      ", 满足:"
      (MB (Laws
           (Law (∀ $a $b $c (&= (&d* (@ (&d* $a $b)) $c) (&d* $a (@ (&d* $b $c))))) "(camera-assoc)")
           (Law (∀ $a $b (&= (&d* $a $b) (&d* $b $a))) "(camera-comm)")
           (Law (∀ $a (&=> (&in (Core $a) $M) (&= (&d* (Core $a) $a) $a))) "(camera-core-id)")
           (Law (∀ $a (&=> (&in (Core $a) $M) (&= (Core (Core $a)) (Core $a)))) "(camera-core-idem)")
           (Law (∀ $a $b (&=> (&conj (&in (Core $a) $M) (&incl $a $b))
                               (&conj (&in (Core $b) $M) (&incl (Core $a) (Core $b)))))
                "(camera-core-mono)")
           (Law (∀ $a $b (&sube (Valid (&d* $a $b)) (Valid $a))) "(camera-valid-op)")
           (Law (Tab "left"
                     (list (: $forall (&cm $n $a $b_1 $b_2) $.
                              (&conj (InN $n (Valid $a)) (Eqn $n $a (&d* $b_1 $b_2))) $=>))
                     (list (Ind 4 (: $exists (&cm $c_1 $c_2) $.
                                     (&conj (&= $a (&d* $c_1 $c_2)) (Eqn $n $c_1 $b_1) (Eqn $n $c_2 $b_2))))))
                "(camera-extend)")))
      "其中"
      (MB (Laws
           (Law (&defeq (&incl $a $b) (: $exists $c $. (&= $b (&d* $a $c)))) "(camera-incl)")
           (Law (&defeq (&incln $n $a $b) (: $exists $c $. (Eqn $n $b (&d* $a $c)))) "(camera-incln)")
           (list (&defeq (&fpu $a $B)
                         (: $forall (&cm $n (&in $c? (Opt $M))) $.
                            (&=> (InN $n (Valid (&d* $a $c?)))
                                 (: $exists (&in $b $B) $. (InN $n (Valid (&d* $b $c?)))))))
                 "" "" "")
           (list (&defeq (&fpu $a $b) (&fpu $a (SetE $b))) "" "" ""))))))
(define $UPred (It "UPred"))
(define (UPred M) (app $UPred M))
(define $F_i (_ $F:fn $i))
(define $G:fn (It "G"))
(define (G. . x*) (if (null? (cdr x*)) (app $G:fn (car x*)) (apply appl $G:fn x*)))
(define (Bf s) (Mi s #:attr* '((mathvariant "normal") (style "font-weight: bold"))))
(define $OFE:cat (Bf "OFE"))
(define $COFE:cat (Bf "COFE"))
(define $Camera:cat (Bf "Camera"))
(define $A:cat (Bf "A"))
(define $B:cat (Bf "B"))
(define $C:cat (Bf "C"))
(define (Op x) (^ x (Mtext "op")))
(define $one (Mn "1"))
(define (&monne A B) (: A (^^ $-> (Mtext "mon,ne")) B))
(define $Phi $Phi:normal)
(define $Psi $Psi:normal)
(define $models (Mo "&#x22A8;"))
(define $iff (Mo "&Longleftrightarrow;"))
(define (&iff a b) (: a $iff b))
(define $compose (Mo "&#x2218;"))
(define (Comp f g) (: f $compose g))
(define $T_1 (_ $T:ofe $1))
(define $T_2 (_ $T:ofe $2))
(define $T_1^ (&prime $T_1))
(define $T_2^ (&prime $T_2))
(define $X^op (Op $X))
(define $Mpred (&monne $M $SProp))
(define iris_gu_p2
  (list
   (H2. "高级幽灵状态构造" #:id "sec-3")
   (P "在上一章中我们已经看到, 用户定义的幽灵状态在Iris中扮演着重要的角色. "
      "在本章中, 我们将更为透彻地考察幽灵状态. 首先, 在" (Ref "sec-3.1")
      "中, 我们表明许多经常需要的RA都可以通过复合较小的, 可复用的部件构造出来. 接着在"
      (Ref "sec-3.2") "中, 我们表明所有权联结词" (OwnI $a)
      "实际上可以用一个更加原始的" (Q "全局") "幽灵所有权概念来定义. 在" (Ref "sec-3.3")
      "中, 我们引入更为高级的高阶幽灵状态概念, 并表明它的朴素形式是不一致的.")
   (H3. "RA构造" #:id "sec-3.1")
   (P "Iris的关键特性之一是, 它把幽灵状态的结构完全交给逻辑的使用者决定. "
      "如果需要某个专门用途的RA, 使用者可以自由地直接使用它. 然而, "
      "事实证明许多经常需要的RA都可以通过复合较小的, 可复用的部件构造出来 -- "
      "所以尽管在需要的时候整个RA的空间都可供我们使用, 我们也不必为每个新的证明都构造定制的RA.")
   (P "例如, 看一看" (Ref "sec-2.1") "中的一次性RA, 它实际上做了三件事:"
      (Ol (Li "它把RA元素的分配与在那里存储什么值的决定分离开来 (" (RN "oneshot-shoot") ").")
          (Li "当一次性位置尚未初始化时, 所有权是独占的, 即至多一个线程可以拥有该位置.")
          (Li "一旦值被决定下来, 它就确保每个人都一致同意那个值."))
      "因此, 我们可以如下所述把一次性RA分解为和RA, 独占RA以及一致RA. "
      "(在所有这些RA的定义中, 复合与核所省略的情况都是" $invalid ".)")
   (P (B "和.") " 对于任意的RA " $M_1 "和" $M_2 ", " (Em "和RA") (SumRA $M_1 $M_2) "为:"
      (MB (Tab "right left"
               (list (SumRA $M_1 $M_2)
                     (: $defeq (&\| (InlR (&: $a_1 $M_1)) (InrR (&: $a_2 $M_2)) $invalid)))
               (list (ValidM $a)
                     (: $defeq (pare (: $exists (&in $a_1 $M_1) $.
                                        (&conj (&= $a (InlR $a_1)) (ValidSub $1 $a_1))))))
               (list "" (: $disj (pare (: $exists (&in $a_2 $M_2) $.
                                          (&conj (&= $a (InrR $a_2)) (ValidSub $2 $a_2))))))))
      (MB (Tab "left" #:attr* '((columnspacing "3em") (rowspacing "1em"))
               (list (&defeq (&d* (InlR $a_1) (InlR $a_2)) (InlR (&d* $a_1 $a_2)))
                     (&defeq (&d* (InrR $a_1) (InrR $a_2)) (InrR (&d* $a_1 $a_2))))
               (list (&defeq (Core (InlR $a_1))
                             (Choice0 ($noCore (If (&= (Core $a_1) $noCore)))
                                      ((InlR (Core $a_1)) (Mtext "否则"))))
                     (&defeq (Core (InrR $a_2))
                             (Choice0 ($noCore (If (&= (Core $a_2) $noCore)))
                                      ((InrR (Core $a_2)) (Mtext "否则"))))))))
   (P (B "独占.") " 给定一个集合" $X ", " (Em "独占RA") (app $Ex:ra $X) "的任务是确保某一方"
      (Em "独占地") "拥有一个值" (&in $x $X) ". 我们如下定义" $Ex:ra ":"
      (MB (Lines
           (&defeq (app $Ex:ra $X) (&\| (Ex (&: $x $X)) $invalid))
           (&defeq (ValidM $a) (&!= $a $invalid))
           (&defeq (Core (Ex $x)) $noCore)))
      "复合总是" $invalid ", 以确保所有权是独占的 -- 正如" $pending "与任何其他东西的复合都是"
      $invalid "一样 (" (RN "pending-excl") ").")
   (P (B "一致.") " 给定一个集合" $X ", " (Em "一致RA") (app $Ag0:ra $X)
      "的任务是确保多方可以" (Em "一致同意") "挑选出了哪个值" (&in $x $X) ". (我们称之为"
      $Ag0:ra ", 因为我们将在" (Ref "sec-4.3") "中改进这个定义, 以得到最终的版本" $Ag:ra
      ".) 我们如下定义" $Ag0:ra ":"
      (MB (Lines
           (&defeq (app $Ag0:ra $X) (&\| (Ag0 (&: $x $X)) $invalid))
           (&defeq (ValidM $a) (: $exists (&in $x $X) $. (&= $a (Ag0 $x))))
           (&defeq (&d* (Ag0 $x) (Ag0 $y))
                   (Choice0 ((Ag0 $x) (If (&= $x $y)))
                            ($invalid (Mtext "否则"))))
           (&defeq (Core (Ag0 $x)) (Ag0 $x))))
      "特别地, 一致RA满足下面这个对应于" (RN "shot-agree") "的性质:"
      (MB (Laws (list (ValidM (&d* (Ag0 $x) (Ag0 $y))) $=> (&= $x $y) (RLabel "(ag0-agree)")))))
   (P (B "一次性.") " 现在我们可以把一次性RA的一般想法定义为"
      (&defeq (app $Oneshot:ra $X) (SumRA (app $Ex:ra $1) (app $Ag0:ra $X)))
      ", 并把例子所用的RA恢复为" (app $Oneshot:ra $ZZ) ".")
   (P (B "保框更新.") " 把RA分解为单独部件的另一个好处是, 对于这些部件我们可以证明泛型的保框更新. "
      "对于和与独占, 我们有下面这些泛型的保框更新:"
      (MB (Rules
           (list (Rule "inl-update"
                       (&fpu $a $B)
                       (&fpu (InlR $a) (SetB (InlR $b) (&in $b $B))))
                 (Rule "inr-update"
                       (&fpu $a $B)
                       (&fpu (InrR $a) (SetB (InrR $b) (&in $b $B)))))
           (list (Rule "ex-update"
                       (&fpu (Ex $x) (Ex $y)))
                 "")))
      "一致RA不允许任何非平凡的保框更新.")
   (P "考虑一次性RA, 上面这些规则还不够用. 为了证明保框更新" (RN "oneshot-shoot")
      "的一个变体 (这是我们的运行例子所需要的), 我们需要把左边的被加项变为右边的:"
      (MB (&fpu (InlR $ex0) (InrR (Ag0 $x))))
      "这个保框更新之所以能够得到证明, 是因为" (InlR $ex0) (Em "没有框")
      ", 即不存在使得" (ValidM (&d* (InlR $ex0) $c)) "的" $c
      ". 框的缺失允许我们在右边挑选任何有效的RA元素. 事实证明, 我们可以很容易地把这一想法推广到任意的RA: "
      "我们称一个RA元素" $a "是" (Em "独占的") " (或者说" (Em "没有框") "), 如果:"
      (MB (&defeq (Exclusive $a) (∀ $c (: $neg (ValidM (&d* $a $c))))))
      "对于独占元素, 我们有下面这个泛型的保框更新:"
      (MB (Rule "exclusive-update"
                (Exclusive $a)
                (ValidM $b)
                (&fpu $a $b))))
   (P "注意, 上面这个保框更新只对带有部分核的RA才有用: 对于任何满足"
      (&!= (Core $a) $noCore) "的有效RA元素" $a ", " (Exclusive $a)
      "总是假的. 获得用于切换和的" (Q "边") "的保框更新, 是我们把核定义为部分函数而非全函数的主要动机之一.")
   (H3. "导出形式和全局幽灵状态" #:id "sec-3.2")
   (P "Iris非常强调只提供一个" (Em "最小的") "核心逻辑, 并尽可能多地在逻辑" (Em "之内")
      "导出东西, 而不是把它作为原始概念内建进去. 例如, Hoare三元组和形如" (&\|-> $l $v)
      "的命题实际上都是导出形式. 正如我们将在" (Ref "sec-4") "和" (Ref "sec-5")
      "中看到的, 这样做的好处是模型可以保持得更简单, 因为它只需要为一个最小的核心逻辑的可靠性提供论证.")
   (P "在本节中, 我们讨论幽灵所有权的命题" (OwnI $a)
      "的编码, 它也不是一个内建的概念. 如我们所见, 这个命题允许我们拥有" (Em "多个")
      "幽灵位置" $gamma ", 而它们都可以取遍" (Em "不同的") "RA. 作为原始概念, Iris只提供了"
      (Em "单独一个") "全局幽灵位置, 其结构由使用者所挑选的" (Em "单独一个")
      "全局RA来描述. 然而, 通过挑选一个合适的RA, 我们可以在Iris之内" (Em "定义") "命题"
      (OwnI $a) ", 并在逻辑之内" (Em "导出") "其在" (Ref "fig-4") "中给出的规则.")
   ((Figure* #:id "fig-6")
    "幽灵状态的原始规则."
    (MB fig6))
   (P "Iris用于幽灵所有权的原始构造是" (OwnG $a) ", 其规则在" (Ref "fig-6")
      "中给出. 值得注意的是, 全局RA必须是有单位元的, 这意味着它应该有一个单位元" $varepsilon
      " (" (Ref "fig-3") "). 其原因有二. 首先, 它使我们能够拥有规则" (RN "own-unit")
      ", 这条规则被用于证明" (RN "ghost-alloc") ". 其次, 有单位元的RA享有这样的性质: 扩张序"
      $incl "是自反的, 并且" (Core $hole) "函数是全的, 这简化了" (Ref "sec-4") "和" (Ref "sec-5")
      "中的模型构造. 注意, 我们总是可以通过添加一个单位元把一个RA变为有单位元的RA, 并且这保持所有的保框更新.")
   (P "为了定义" (Own $hole $hole) "联结词, 我们需要用一个由幽灵单元构成的堆来实例化那唯一的全局幽灵状态RA. "
      "为此, 我们假定给定了一族RA " (_ (@ $M_i) (&in $i $I:script)) ", 其中" $I:script
      "是某个指标集, 然后我们把全局幽灵状态的RA " $M "定义为在" (Q (: $M_i "的堆"))
      "上的带指标 (依赖) 积, 如下所示:"
      (MB (&defeq $M (: (Munder $prod (&in $i $I:script)) (&fin $NN $M_i)))))
   (P "在这个构造中, 我们使用RA运算的自然的逐点提升, 把它们从每个" $M_i
      "经由有限映射和积一路提升到" $M ", 使得" $M "本身是一个RA. 事实上, 它是一个uRA, 其单位元是所有空映射的积:"
      (MB (&defeq $varepsilon (Lam $j $empty))))
   (P "可以直接证明, 保框更新可以在积中逐点地进行, 并且对于有限映射中的保框更新, 下面的定律成立:"
      (MB (Rules
           (list (Rule "fmap-update"
                       (&fpu $a $B)
                       (&fpu (Upd $f $i $a) (SetB (Upd $f $i $b) (&in $b $B))))
                 (Rule "fmap-alloc"
                       (&in $a $V:bar)
                       (&fpu $f (SetB (Upd $f $i $a) (&notin $i (Dom $f))))))))
      "注意, " (RN "fmap-alloc") "是一个" (Em "非确定性的") "保框更新: 我们不能预先挑选新元素的指标"
      $i ", 因为它依赖于框. 相反, 我们得到的保证是会获得一个新的单点映射, 其中" (Em "某个")
      "新鲜的指标" $i "被映射到" $a ". 规则" (RN "fmap-update") "表达的是把更新逐点提升到有限映射上.")
   (P "使用" $M "作为实例化Iris的uRA, 使我们能够 (a) 在证明中使用所有的" $M_i
      ", 以及 (b) 把幽灵状态当作一个堆来对待, 我们可以在任何时候在其中分配任意一个" $M_i
      "的新实例. 我们把单个位置的幽灵所有权的联结词定义为:"
      (MB (&defeq (Own (&: $a $M_i) $gamma)
                  (Ap $Own:k
                      (pare (Lam $j (Choice0 ((bra0 (&\|-> $gamma $a)) (If (&= $i $j)))
                                             ($empty (Mtext "否则")))))))))
   (P "换言之, " (Own (&: $a $M_i) $gamma) "断言的是对积中位置" $i "处的单点堆"
      (bra0 (&\|-> $gamma $a)) "的所有权. 我们通常让具体的" $M_i "保持隐式, 只写作"
      (OwnI $a) ". 现在, " (Ref "fig-4") "中给出的关于" (Own $hole $hole) "的规则都可以从"
      (Ref "fig-6") "中所示的关于" (OwnG $hole) "的规则导出.")
   (P (B "获得模块化的证明.") " 即便有多个RA可供我们使用, 看起来似乎仍然存在一个模块化的问题: "
      "每个证明都是在用某一特定的RA族实例化的Iris中完成的. 结果是, 如果两个证明对RA做出了不同的选择, "
      "它们就是在完全不同的逻辑中进行的, 因而无法复合.")
   (P "为了解决这一问题, 我们把证明关于用来实例化Iris的RA族" (Em "推广") ". 所有的证明都是在用某个未知的"
      (_ (@ $M_i) (&in $i $I:script)) "实例化的Iris中进行的. 如果证明需要一个特定的RA, 它就进一步假定存在某个"
      $j "使得" $M_j "就是所需要的RA. 于是, 复合两个证明是直接的; 所得到的证明在任何包含了两个证明各自所需的全部特定RA的RA族中都成立. "
      "最后, 如果我们想要在Iris的一个具体实例中获得某个特定证明的" (Q "封闭形式")
      ", 只需构造一个仅包含该证明所需的那些RA的RA族即可.")
   (P "注意, 这里对资源代数的推广是在" (Em "元层次") "上进行的, 所以可用的资源代数的集合必须在证明开始之前就固定下来. "
      "例如, 如果幽灵状态的类型应该依赖于某个只在运行时才确定的程序值, 那就会涉及某种形式的依赖类型. "
      "我们尚未探究我们的方法在多大程度上与这种情况相容, 因为它在实践中似乎并不出现.")
   (H3. "朴素高阶幽灵状态悖论" #:id "sec-3.3")
   (P "如我们所见, Iris的设定是, 由使用者提供一个资源代数" $M
      ", 逻辑以它为参数. 这带来了很大的灵活性, 因为使用者可以自由地决定使用何种幽灵状态. "
      "现在我们来讨论能否把这种灵活性进一步扩展, 即允许资源代数" $M "的构造依赖于Iris命题的类型"
      $iProp ". 在Jung等人 (2016) 中, 我们把这一现象称为" (Em "高阶幽灵状态")
      ", 并展示了它在程序验证中的有用应用. 在Krebbers等人 (2017a) 中, 我们随后又表明高阶幽灵状态在程序验证之外也有应用: "
      "它可以用来以普通的幽灵状态编码不变式.")
   (P "我们为高阶幽灵状态建模的方式, 对" $iProp
      "在用户提供的资源代数的构造中可以如何使用施加了一定的限制. 在Jung等人 (2016) 中, "
      "这些限制是作为为逻辑建模所带来的语义上的人为产物而出现的. 然而, 在本节中我们表明, "
      "某种限制事实上是必要的: 以一种朴素的或者不受限制的方式允许高阶幽灵状态会导致悖论 (即一个不可靠的逻辑). "
      "为了展示这个悖论, 我们使用高阶幽灵状态最简单的实例, 即" (Em "命名命题") " (也被称为"
      (Q "存储的") "或" (Q "保存的") "命题) (Dodds et al., 2016).")
   (P "为了解释命名命题, 让我们再看一看一致资源代数" (app $Ag0:ra $X)
      ". 作为把一次性RA分解为小的, 可复用的部件的一部分, 我们也把证明可以从中挑选的值的集合 (即"
      $Ag0:ra "的参数) 从" $ZZ "推广到了任意给定的集合" $X ". 与其选择" $X "为像" $ZZ "或"
      (app $weierp $NN) "这样的" (Q "简单") "集合, 我们可以尝试选择它为Iris命题的类型" $iProp
      ". 那么RA " (app $Ag0:ra $iProp) "就允许我们把一个幽灵位置 (或者说" (Q "名字") ") " $gamma
      "与一个命题" $P "关联起来. 然而, 这种为命题" (Q "命名") "的能力会导致悖论.")
   ((Theorem* #:id "thm-1")
    (B "(高阶幽灵状态悖论)") " 假设我们可以用一个包含" (app $Ag0:ra $iProp) "的RA族来实例化"
    (Ref "sec-3.2") "中的构造. 那么我们有:"
    (MB (VS $True $E:cal $False)))
   (P "在证明这个悖论之前, 让我们先看一看对于证明该悖论至关重要的Iris证明规则:"
      (MB (Laws
           (list $True $vs (∃ $gamma (OwnI (Ag0 $A:g))) (RLabel "(sprop0-alloc)"))
           (list (&* (OwnI (Ag0 $P_1)) (OwnI (Ag0 $P_2))) $=> (&= $P_1 $P_2) (RLabel "(sprop0-agree)"))))
      "规则" (RN "sprop0-agree") "说的是名字相同的命名命题是相同的, 它很容易由" (RN "ag0-agree")
      "得出. 规则" (RN "sprop0-alloc") "允许我们为一个命题分配一个名字, 它看起来很像" (RN "ghost-alloc")
      "的一个实例, 只不过新的幽灵位置的初始状态可以依赖于新鲜的" $gamma " (这里, " $A
      "是一个把幽灵名字映射到" $iProp "的函数, 它使我们能够表达上述依赖). 事实上, 规则"
      (RN "sprop0-alloc") "可以由下面这条推广了的幽灵状态分配规则得出:"
      (MB (Rule "ghost-alloc-dep"
                (∀ $gamma (ValidM (app $g $gamma)))
                (VS $True $E:cal (∃ $gamma (OwnI (app $g $gamma))))))
      "这条规则允许新分配的幽灵位置的初始状态 (由函数" $g "描述) 依赖于所挑选出的位置" $gamma
      ". 规则" (RN "ghost-alloc-dep") "可以从" (Ref "fig-6") "中所示的关于" (OwnG $hole)
      "联结词的基本规则, 以及下面这个有限映射上的保框更新证明出来:"
      (MB (Rule "fmap-alloc-dep"
                (∀ $i (ValidM (app $g $i)))
                (&fpu $f (SetB (Upd $f $i (app $g $i)) (&notin $i (Dom $f))))))
      "这就完成了" (RN "sprop0-alloc") "的证明.")
   (P "现在我们转向" (Ref "thm-1") "的证明. 首先, 我们定义"
      (MB (Lines
           (&defeq $A:g (∃ $P (&* (Pers (@ (&=> $P $False))) (OwnI (Ag0 $P)))))
           (&defeq $Q:g (OwnI (Ag0 $A:g)))))
      "直觉上, " $A:g "断言幽灵位置" $gamma "命名了某个不成立的命题" $P ". (由于我们的幽灵位置由RA "
      (app $Ag0:ra $iProp) "描述, 我们知道每个人都一致同意一个幽灵位置" $gamma
      "命名的是哪个命题, 所以谈论" (Q (: "名字为" $gamma "的命题")) "是有意义的.)")
   (P "命题" $Q:g "说的是名字为" $gamma "的命题是" $A:g ". 展开" $A "的定义之后, 我们可以看到"
      $Q:g "的意思是, 名字为" $gamma "的命题说的是名字为" $gamma "的命题不成立 -- 即名字为" $gamma
      "的命题陈述的是它自身的反面. 这是经典的" (Q "说谎者悖论")
      "的一个实例, 所以它导致矛盾也就不足为奇了. 具体来说, 我们证明下面的引理, "
      (Ref "thm-1") "是它的一个平凡推论.")
   ((Lemma* #:id "lem-1")
    "我们有下面这些性质:"
    (Ol (Li (&=> $Q:g (Pers (@ (&=> $A:g $False)))) ",")
        (Li (&=> $Q:g $A:g) ", 以及")
        (Li (VS $True $E:cal (∃ $gamma $Q:g)) ".")))
   ((proof)
    (P "注意, 我们在这个悖论中所使用的所有命题, 除了" $A:g "的定义中被存在量化的" $P
       "之外, 都是持续的, 所以在这个证明中我们大体上可以忽略Iris的子结构方面.")
    (P "对于第1条, 我们可以假定" $Q:g "和" $A:g ", 而我们必须证明" $False
       ". 把二者都展开之后, 我们得到某个" $P "使得:"
       (MB (&* (OwnI (Ag0 $A:g)) (Pers (@ (&=> $P $False))) (OwnI (Ag0 $P))))
       "由" (RN "sprop0-agree") ", 我们现在可以得到" (&= $A:g $P) ". 由于我们有" $A:g
       "的一个证明, 又有" (Pers (@ (&=> $P $False))) ", 这就产生了所需的矛盾.")
    (P "对于第2条, {译注: 原文此处以及下一段的条目编号在排版中都错误地显示为1, 这里按上下文更正.} "
       "我们可以假定" $Q:g ". 我们的目标是" $A:g ", 所以我们先挑选" (&defeq $P $A:g)
       ". 现在我们必须证明" (Pers (@ (&=> $A:g $False))) ", 这很容易由第1条和我们的" $Q:g
       "得出. {译注: 原文写作" (Q "(a)") ", 指的是第1条.} 我们还必须证明" (OwnI (Ag0 $A:g))
       ", 而这恰好就是" $Q:g ". 于是我们就完成了.")
    (P "最后, 对于第3条, 我们使用" (RN "sprop0-alloc") "."))
   (P "那么, 这里出了什么问题? 这个矛盾源自何处? 问题在于, 高阶幽灵状态, 特别是命名命题, 允许我们表达诸如"
      (Q (: "名字为" $gamma "的命题")) "这样的概念. 这使我们能够把一个命题定义为它自身的否定. "
      "通常, 这样的胡言乱语是被阻止的, 因为一个命题的定义不能以循环的方式回过头来指涉这个命题自身; "
      "而高阶幽灵状态让我们能够给命题起名字, 这一事实使我们得以绕过这一限制, 从而闭合这个循环. "
      "在某种意义上, 这与Landin之结非常相似, 在那里, 一个递归函数是通过把该函数对自身的递归引用经由 (高阶) 堆上的一个位置间接化而创建出来的.")
   (P "这个悖论表明, 如果想要支持高阶幽灵状态, 就必须非常小心. 特别地, 我们不能允许用像"
      (app $Ag0:ra $iProp) "这样的资源代数来实例化Iris逻辑. 在本文后续的章节中, 我们表明如果"
      $iProp "的递归出现被适当地" (Em "守卫") ", 那么高阶幽灵状态就是可靠的. 为了给命名命题建模, 应当使用"
      (app $Ag:ra (LaterT $iProp)) ". 这里, " $Ag:ra "是一致RA的一个改进了的定义, 而" (Q "later")
      $Later "扮演守卫的角色. 由于" $Later "守卫 (其构造子为" (Sf "next")
      ") 的存在, 我们只能得到规则" (RN "sprop0-agree") "的一个较弱的版本:"
      (MB (&=> (&* (OwnI (Ag (Next $P_1))) (OwnI (Ag (Next $P_2)))) (Later (@ (&= $P_1 $P_2)))))
      "这条规则给出的是在执行的一步" (Q "之后") "的相等, 这阻止了本节中的悖论. "
      "在接下来的几章中, 我们将展示如何用运算符" $Later "和" $later "来扩展逻辑及其模型.")

   (H2. "Iris的一个模型" #:id "sec-4")
   (P "在前面几章中, 我们对Iris进行了一次高层次的游览. 在本文余下的部分中, "
      "我们将把Iris的定义变得更加精确, 并证明它是可靠的.")
   (P "与许多先前关于分离逻辑的工作一样, 我们通过给出一个" (Em "语义模型")
      "来证明Iris的可靠性. 从根本上说, 这样的证明分三步进行:"
      (Ol (Li "定义一个命题的" (Em "语义域") ", 并配备一个合适的蕴涵概念.")
          (Li "定义一个" (Em "解释函数") ", 它把逻辑中的所有陈述映射到语义域的元素.")
          (Li "对于逻辑的每一条证明规则, 证明前提的语义解释蕴涵结论的语义解释.")))
   (P "在本章中, 我们处理第 (1) 步: 定义Iris命题的语义域. 这看起来似乎有些困难, "
      "因为我们还没有确切地敲定Iris的命题到底是什么. 然而, 在" (Ref "sec-2")
      "中, 我们已经对想要在Iris中做出的陈述的种类给出了直觉. 这足以用来讨论Iris命题的语义域的构造. "
      "然后我们将自底向上地进行: 首先在" (Ref "sec-5") "中在这个语义域之上构建Iris的基础逻辑, 然后在"
      (Ref "sec-6") "和" (Ref "sec-7") "中在基础逻辑之上构建我们在" (Ref "sec-2")
      "中看到的较高层次的程序逻辑联结词.")
   (P "正如" (Ref "sec-2") "中所展示的, Iris的主要特性之一是资源所有权, 对于一个分离逻辑来说, 这并不令人意外. "
      "为分离逻辑的命题建模的通常方式 (O&rsquo;Hearn et al., 2001) 是把它们作为资源上的" (Em "谓词")
      ". 传统上" (Q "资源") "指的是堆的一个片段, 而在我们的情形下, " (Q "资源")
      "是使用者可以用自己所选择的RA来定义的东西. 此外, 由于Iris是一个仿射的分离逻辑 (另见"
      (Ref "sec-9.5") "), 这些谓词必须是单调的: 如果一个谓词对某个资源成立, 那么它对任何更大的资源也应该成立. "
      "{原注: RA按照扩张序" $incl " (定义见" (Ref "fig-3") ") 排序, 而" $Prop "按照蕴涵排序.}")
   (P "这引导我们对Iris命题的语义域做出如下尝试:"
      (MB (&defeq $iProp:sem (&mon $Res $Prop)))
      "这里, " $Res "是由使用者选择的全局资源代数, 而" $Prop "是外围元逻辑的命题域.")
   (P "然而, 回想一下, 我们在" (Ref "sec-3.3") "中提到过, 我们将需要" (Em "高阶幽灵状态")
      "来编码Iris的像不变式这样的高级特性. 这意味着我们希望资源" $Res "依赖于" $iProp:sem ", 而与此同时"
      $iProp:sem "又依赖于" $Res "!")
   (P "为了形式地刻画这种依赖, 我们把对" $Res "的固定选择替换为一个可以依赖于" $iProp:sem "的函数" $F:fn
      ". 于是使用者可以挑选" $F:fn " (而不是挑选" $Res "), 而" $Res "被定义为" (F. $iProp:sem)
      ". 因此, 定义变为如下形式:"
      (MB (Laws (list (&= $iProp:sem (&mon $Res $Prop)) (Mtext "其中") (&defeq $Res (F. $iProp:sem))
                      (RLabel "(pre-iris)")))))
   (P "不幸的是, 这不再仅仅是一个定义 -- 这个方程是否存在一个解" $iProp:sem
      "是一点也不显然的. 事实上, 对于某些" $F:fn "的选择, 例如取" (&defeq (F. $X) (app $Ag0:ra $X))
      ", 我们最终会得到" (&= $iProp:sem (&mon (app $Ag0:ra $iProp:sem) $Prop))
      ", 而用一个基数论证可以证明它没有解. 这并不令人意外; 毕竟, 在" (Ref "sec-3.3")
      "中我们表明了以" (app $Ag0:ra $iProp:sem) "作为我们的资源类型会导致逻辑中的矛盾, 这意味着不可能存在以"
      (app $Ag0:ra $iProp:sem) "作为资源类型的模型!")
   (P "为了绕过这一问题, 我们使用" (Em "步索引") " (Appel &amp; McAllester, 2001). "
      "粗略地说, 步索引的想法是使" $iProp:sem "的元素成为一个命题的" (Em "序列") ": 这样一个序列中的第"
      $n "个命题只在只考虑接下来的" $n "步计算的意义下成立. 这个" (Em "步索引") "可以用来对"
      (RN "pre-iris") "中的递归进行分层. 在下文中, 我们在" (Ref "sec-4.1")
      "中给出模型以及步索引的使用的一个概念性概览. 随后, 在" (Ref "sec-4.2") "至" (Ref "sec-4.4")
      "中, 我们引入以模块化的方式处理步索引的实际基础设施. 最后, 在" (Ref "sec-4.5") "至" (Ref "sec-4.7")
      "中, 我们使用这一基础设施来获得Iris命题的一个语义域.")
   (H3. "模型构造的非形式概念性概览" #:id "sec-4.1")
   (P "接下来几节中的精确定义多少有些技术性, 可能会在某种程度上掩盖模型核心处概念上的简单性. "
      "因此, 我们首先非形式地概述一下应当如何理解这个模型, 以及接下来几节中所使用的技术性定义如何确实是我们已经见过的概念的系统而自然的推广.")
   (P "自 (Birkedal et al., 2011) 以来, 人们已经知道步索引可以用一种抽象的, 范畴论的方式来处理. "
      "粗略地说, 这意味着我们可以应用下面的术语翻译, 从通常的集合论设定转到步索引的设定:"
      (CTable #:attr* '((style "margin: auto; text-align: left"))
              (Tr (Th "集合论设定") (Th "步索引设定"))
              (Row "集合" "OFE (有序等价族)")
              (Row (: $Prop " (命题)") (: $SProp " (步索引的向下封闭集)"))
              (Row "函数" "非扩张函数")))
   (P "表格右边的概念将在" (Ref "sec-4.2") "中解释. 目前, 重要的是要知道, " $Prop
      "上的通常运算 (例如相等, 合取, 蕴涵和量化) 以及集合上的构造 (例如积和和) 在" $SProp
      "和OFE上也分别是可用的. 此外, 这些运算和构造还享有许多我们从集合论中熟知的相同定律, "
      "这意味着在大多数时候, 我们可以完全忽略我们是在这两种设定中的哪一种里工作.")
   (P "注意, 改变的不只是命题和集合的概念, 还有函数空间: 在步索引的设定中, 我们被限制在非扩张函数上. "
      "这些函数与OFE施加在其定义域和陪域上的结构是" (Q "相容") "的. 通过限制函数空间, 我们得到命题"
      (: $forall (&cm $x $y) $. (&=> (&= $x $y) (&= (app $f $x) (app $f $y)))) "在" $SProp
      "中 (即在翻译到步索引设定之后) 总是成立 -- 事实上, 这恰恰就是" $f "的非扩张性的定义.")
   (P "如果集合论和步索引设定的行为大致相同, 那么在步索引设定中工作有什么好处呢? 事实证明, "
      "与集合论设定不同, 在步索引设定中我们可以获得我们之前见过的方程" (RN "pre-iris")
      "的一个 (同构意义下的) 解:"
      (MB (Laws (list (&cong $iProp:sem (&mon $Res $SProp)) (Mtext "其中") (&defeq $Res (F. $iProp:sem)) "")))
      "在步索引设定中求解这个方程的要点在于, " $F:fn "必须在某种意义上是" (Q "受守卫的")
      " (正如我们将在本章中看到的, 由一个" (Q "later") $Later "来守卫).")
   (P "尽管本章所给出的Iris模型可能看起来很随意, 读者也许会有这样的印象: 一切只是在最后" (Q "侥幸")
      "成功了, 但事实并非如此. 这些定义是通过把成束蕴涵逻辑 (O&rsquo;Hearn &amp; Pym, 1999) "
      "的一个标准的集合论模型翻译到步索引世界而产生的. 由于集合论设定与步索引设定之间的紧密对应, "
      "这种翻译以预期的方式成立. 然而, 要证明人们可以在步索引设定中工作而甚至察觉不到自己在这样做, "
      "需要相当多的范畴论. 在本文中, 我们将避免深入范畴论, 因而以初等的方式而非范畴论的方式来呈现模型. "
      "本质上, 我们把步索引的定义" (Q "展开") ", 使得我们可以停留在集合论中, 把它作为我们的外围框架.")
   (P "以初等的方式呈现模型不仅使构造更容易理解, 也简化了在Coq中的形式化. "
      "因此, Iris模型在Coq中的形式化与本章中的呈现非常接近.")
   ((Figure* #:id "fig-7")
    "(C)OFE以及非扩张/压缩函数."
    (car fig7) (cadr fig7) (caddr fig7) (cadddr fig7))
   (H3. "有序等价族" #:id "sec-4.2")
   (P (Em "有序等价族") " (OFE) 由Di Gianantonio &amp; Miculan (2002) 提出, 其定义见" (Ref "fig-7")
      ", 它是带有某种基本代数结构的集合, 这种结构为它们配备了一种形式的步索引. OFE背后的关键直觉是, 元素"
      $x "和" $y "是" (Em (: $n "-等价的")) ", 记作" (Eqn $n $x $y) ", 如果它们" (Em (: "在" $n "步计算之内是等价的"))
      ", 即如果它们无法被一个运行不超过" $n "步的程序区分开来. 由此可知, 随着" $n "增大, " (=n $n)
      "变得越来越精细 (" (RN "ofe-mono") "). 在极限处, 它与普通的相等一致 (" (RN "ofe-limit") ").")
   (P "两个OFE之间的一个函数" (&: $f (&nex $T:ofe $U:ofe)) "是" (Em "非扩张的")
      ", 如果它保持由" (RelN $n) "定义的结构 (" (RN "ofe-nonexp")
      "). 换言之, 把这样一个函数应用于某些数据, 不会在看起来相等的数据之间突然引入差异. "
      "那些无法被程序在" $n "步之内区分开来的元素, 在应用" $f "之后仍然无法区分.")
   (P "在步索引的世界中, 我们总是在相差某个" $n "的意义下处理相等. 为了使这些相等有任何用处, "
      "所有函数都尊重等价关系" (=n $n) "就是至关重要的. 这就是我们要求所有函数都是非扩张的原因.")
   (P "如果" $f "不只是保持" $n "-相等, 而是实际上使东西变得" (Q "更加相等") ", 那么我们说" $f "是"
      (Em "压缩的") " (" (RN "ofe-contr") "). 注意, " (Ref "fig-7") "中给出的定义等价于要求"
      (Eqn $0 (app $f $x) (app $f $y)) "以及" (&=> (Eqn $n $x $y) (Eqn (&+ $n $1) (app $f $x) (app $f $y))) ".")
   ((Figure* #:id "fig-8")
    "构造Iris模型所使用的OFE."
    (MB fig8))
   (P "对于Iris模型至关重要的OFE定义在" (Ref "fig-8") "中. " (Em "离散OFE") (Discrete $X)
      "通过指派退化的步索引等价, 把任意集合" $X "变为一个OFE. " (Em "later OFE") (LaterT $T:ofe)
      "把OFE " $T:ofe "的步索引等价向上移动一级, 从而使得一切都比在" $T:ofe "中" (Q "更相等一级") ".")
   (P (Em "步索引命题") "的OFE " $SProp "表示那些在若干步内为真, 或者永远为真的命题 ("
      (Q "真值") "). (" $SProp "对应于直到并包括" $omega "的序数的集合.) 至关重要的是, " $SProp "的元素是"
      (Em "向下封闭的") ", 这意味着如果一个陈述在" $n "步内有效, 那么它在" (&<= $m $n)
      "步内也有效. " $SProp "不是只处理事物要么为真要么不为真的绝对观念, 而是提供了一种更加近似的方式. "
      "完全有效的陈述由" $NN "表示, 假的陈述由" $empty "表示; 但在这两个极端之间还有无穷多种"
      (Q "真的程度") ". 两个步索引命题在步索引" $n "处相等, 如果它们在直到并包括" $n
      "的所有步索引处都一致. 类似地, 我们把步索引的包含 (" (^^ $sube $n) ") 定义为忽略大于" $n "的元素的包含.")
   (P "一类重要的步索引命题是OFE的元素之间的相等. 事实上, 使得" $x "与" $y "相等的步索引的集合"
      (SetN (Eqn $n $x $y)) "是一个" $SProp ": 由" (RN "ofe-mono") "可知, " $SProp
      "的封闭性要求得到满足. 现在, 如果" $f "是一个非扩张函数, 那么"
      (&sube (SetN (Eqn $n $x $y)) (SetN (Eqn $n (app $f $x) (app $f $y))))
      ", 这意味着" $f "的非扩张性使我们能够在" $f "之下进行步索引相等的重写.")
   (P (B "链与完备OFE.") " OFE的步索引相等产生了" (Em "链") "的概念, 链是一个由变得" (Q "越来越相等")
      "的元素构成的序列" (Chain $c_n) ":"
      (MB (: $forall (&cm $n $m) $. (&=> (&<= $n $m) (Eqn $n $c_m $c_n))))
      "一条链有一个" (Em "极限") ", 如果存在一个元素" $c_inf ", 它随着" $n "增大而与" $c_n
      (Q "越来越相等") ":"
      (MB (: $forall $n $. (Eqn $n $c_n $c_inf)))
      "一个OFE " $T:ofe "被称为" (Em "完备的") " (它是一个" (Em "COFE")
      "), 如果" $T:ofe "中的每条链都有一个极限 (" (RN "ofe-compl")
      "). 有极限的链之所以有意思, 是因为它们可以用来把一个对象定义为一个近似序列的极限, 而不是直接定义这个对象. "
      "例如, 我们将在" (Ref "sec-5.5") "中看到如何用这一点来取一个函数的不动点. 到目前为止所讨论的所有OFE都是完备的.")

   (H3. "高阶一致" #:id "sec-4.3")
   (P "有了模型的框架 -- 特别是OFE的概念 -- 之后, 现在让我们再来看一看" (Ref "sec-3.1")
      "中定义的一致RA " $Ag0:ra ". 在" (Ref "sec-3.3") "中, 我们解释了我们想要获得" $iProp:sem
      "上的一个一致构造, 以编码高阶幽灵状态; 而在本章的开头我们又解释了, 朴素地这样做会导致循环. "
      "不过, 让我们暂且忽略这一问题, 转而更仔细地看一看对于任意OFE " $T:ofe "的" (app $Ag0:ra $T:ofe)
      ". 我们的目标是使它作为一个OFE能够" (Q "运转") ", 即" (app $Ag0:ra $T:ofe) "本身应该是一个性质良好的OFE.")
   (P "为" (app $Ag0:ra $T:ofe) "配备一个步索引的相等是直接的 (我们只需从" $T:ofe
      "提升相等). 然而, 这里有一个问题: 复合运算符" (@ $d*) "不是非扩张的. 也就是说, 给定在" $n
      "步之内相等但并非在所有步数下都相等的" $P "和" $Q ", 即对某个" $n "有" (Eqn $n $P $Q) "而" (&!= $P $Q)
      ", 我们有:"
      (MB (: (&= (&d* (Ag $P) (Ag $Q)) $invalid) $neqn (&= (Ag $P) (&d* (Ag $P) (Ag $P)))))
      "为了使" (@ $d*) "是非扩张的, 我们应该有" (Eqn $n (&d* (Ag $P) (Ag $P)) (&d* (Ag $P) (Ag $Q)))
      ", 而这显然不成立. 这并不完全令人意外: 一致的复合是用普通的 (绝对的) 相等而非步索引的相等来定义的.")
   (P "为了维持" (Ref "sec-4.1") "中阐述的对应, 我们希望复合是非扩张的. 这意味着我们必须找到另一种构造. "
      "给定任意OFE " $T:ofe ", 我们要寻找一个带有非扩张复合的OFE兼RA " (AgT)
      ". 正如先前的构造一样, " $Ag:ra "必须提供一个非扩张函数" (&in $ag (&ne $T:ofe (AgT)))
      ", 并且它们应该享有下面这些性质:"
      (MB (Laws
           (Law (: $forall (&in $a (AgT)) $. (&= (Core $a) $a)) "(ag-core)")
           (Law (: $forall $x $. (ValidM (Ag $x))) "(ag-valid)")
           (Law (: $forall (&cm $x $y) $. (&=> (ValidM (&d* (Ag $x) (Ag $y))) (&= $x $y))) "(ag-agree)")))
      "这些性质蕴涵" (&= (&d* $a $a) $a) "以及" $ag "的单射性.")
   (P "任何满足这些定律的构造都足以完成" (Ref "sec-2.4")
      "中的证明. 然而, 这还不够. 我们的目标是得到一个与步索引良好交互的构造. "
      "如前所述, 在步索引的世界里, 我们放弃了诸如元素" (Em "(严格地)相等") "或陈述"
      (Em "(完全地)有效") "这样的绝对用语. 取而代之, 我们使用这些用语的" (Em "步索引") "版本. "
      "所以我们要寻找的是" (RN "ag-core") ", " (RN "ag-valid") "和" (RN "ag-agree")
      "的步索引版本. 为此, 我们首先把有效性变为一个类型为" (&-> (AgT) $SProp) "的步索引谓词" $V:cal
      ". (这也解释了为什么我们到目前为止一直使用" $V:bar ": 我们把标识符" $V:cal
      "留给更一般的步索引有效性.) 现在我们可以表述下面这些性质:"
      (MB (Laws
           (Law (: $forall (&cm (&in $a (AgT)) $n) $. (Eqn $n (Core $a) $a)) "(ag-core-step)")
           (Law (: $forall (&cm $x $n) $. (InN $n (Valid (Ag $x)))) "(ag-valid-step)")
           (Law (: $forall (&cm $x $y $n) $. (&=> (InN $n (Valid (&d* (Ag $x) (Ag $y)))) (Eqn $n $x $y)))
                "(ag-agree-step)")))
      "新的" $V:cal "以及这些性质, 是通过把" (Ref "sec-4.1") "中概述的翻译应用于"
      (RN "ag-core") ", " (RN "ag-valid") "和" (RN "ag-agree") "而产生的.")
   (P "首先, 我们提一下几个关键的观察:"
      (Ul (Li "规则" (RN "ag-core-step") "等价于" (RN "ag-core") " (由" (RN "ofe-limit") ").")
          (Li "如果我们定义" (&defeq (ValidM $a) (: $forall $n $. (InN $n (Valid $a)))) ", 那么"
              (RN "ag-valid") "与" (RN "ag-valid-step")
              "是等价的. 这是一个自然的定义, 因为它说的是一个元素是 (完全) 有效的, 如果它在所有步索引处都有效.")
          (Li "规则" (RN "ag-agree-step") "蕴涵" (RN "ag-agree") ", 但反之不然. 事实上, "
              (RN "ag-agree-step") "要强得多, 因为它使我们能够从" (Q "近似的") "有效性导出" $x "与" $y
              "的" (Q "近似的") "相等.")))
   (P "为了满足这些要求, 我们不能再把复合定义为关于两个运算数是否完全相等的分情况讨论. "
      "这种分情况讨论完全忽略了运算数近似相等的情况, 引入了一种" (Q "非连续性") ", 而这正是破坏"
      $Ag0:ra "中复合的非扩张性的东西.")
   (P "因此, 我们转而使用一个完全不同的想法: " (AgT) "的一个元素是" $T:ofe
      "的元素构成的一个非空有限集合. 复合就是集合的并. 我们可以把这个集合看作是在记录到目前为止有哪些元素被复合在一起. "
      "对于该复合是否有任何意义的" (Q "求值") "被" (Q "推迟") "到有效性检查的时候: " (AgT)
      "的一个元素在" $n "步之内有效, 如果该集合中的所有元素都" (Em (: "在相差" (RelN $n) "的意义下")) "相等, "
      "即如果只看" $n "步的话, 该集合是一个单元素集. 更形式地说, 对于任意OFE " $T:ofe ", 我们定义" (AgT) ":"
      (MB (Tab "right left"
               (list (AgT) (: $defeq (SetB (&in $a (app $Pfin $T:ofe)) (&!= $a $empty))))
               (list (Core $a) (: $defeq $a))
               (list (Eqn $n $a $b)
                     (: $defeq (&conj (@ (: $forall (&in $x $a) $. $exists (&in $y $b) $. (Eqn $n $x $y)))
                                      (@ (: $forall (&in $y $b) $. $exists (&in $x $a) $. (Eqn $n $x $y))))))
               (list (&d* $a $b) (: $defeq (&union $a $b)))
               (list (Valid $a) (: $defeq (SetN (: $forall (&in (&cm $x $y) $a) $. (Eqn $n $x $y)))))
               (list (Ag $x) (: $defeq (SetE $x))))))
   (P (AgT) "上的步索引相等的定义使得我们有" (Eqn $n $a $b) ", 如果在" $T:ofe "上的步索引相等" (RelN $n)
      "的意义下, " $a "和" $b "包含相同的元素. 这个定义使复合 (定义为并) 成为一个非扩张的运算: 对于"
      (Eqn $n $a_1 $a_2) ", 很容易看出" (Eqn $n (&d* $a_1 $b) (&d* $a_2 $b)) "以及"
      (Eqn $n (&d* $b $a_1) (&d* $b $a_2)) ". (注意: 如果" (Eqn $n $a $b) "被定义为"
      (: $forall (&in $x $a) $. $forall (&in $y $b) $. (Eqn $n $x $y))
      ", 那么复合就不会是非扩张的.) 其他性质 (" (RN "ag-core-step") ", " (RN "ag-valid-step") "和"
      (RN "ag-agree-step") ") 也很容易验证.")
   (H3. "相机" #:id "sec-4.4")
   (P "上一节中所定义的" (AgT) "构造不再仅仅是一个RA -- 我们必须把" $V:cal
      "定义为一个步索引谓词, 并且必须证明运算的非扩张性. 在本节中, 我们引入" (Em "相机")
      "这一代数结构, 来抽象地刻画这样的" (Q "步索引RA") ". "
      "{原注: 读者可能会奇怪我们到底为什么把它们叫做" (Q "相机")
      ". 原因 (也许并不完全令人信服) 是, " (Q "camera") "原本只是" (Q "CMRA")
      "的一种顺口的读法, 而CMRA是早先的Iris论文中所使用的名字. CMRA原本应该是" (Q "complete metric resource algebras")
      " (完备度量资源代数, 或者诸如此类的东西) 的首字母缩写, 但我们对它从来都不是很满意, 因而最终从未把它拼写出来. "
      "更糟的是, CMRA中" (Q "完备") "的部分现在完全是误导性的, 因为先前要求CMRA的载体是一个COFE (完备OFE), "
      "而在本文中我们放宽了这一限制, 允许它是一个 (不完备的) OFE (" (Ref "sec-8.1")
      "对这一变化有更详细的讨论). 出于这些原因, 为了连续性, 我们决定沿用" (Q "相机")
      "这个名字, 但不再假装它代表着什么.} "
      "本质上, 相机是通过把" (Ref "sec-4.1") "中给出的翻译应用于RA而产生的. 其定义见" (Ref "fig-9")
      ". 与RA的区别如下:"
      (Ul (Li "载体需要是一个OFE, 并且核与复合运算必须是非扩张的.")
          (Li "定义有效元素的谓词" $V:bar "被替换为步索引的变体" $V:cal ". 谓词" $V:cal
              "必须是非扩张的 (因此在步索引" $n "处, 它不能区分" $M "中" $n "-相等的元素). 此外, "
              (Valid $a) "是一个" $SProp "这一点强制了: 在更小的步索引处, 只会有更多的元素变为有效. 规则"
              (RN "camera-valid-op") "表达的是我们需要分解在" (Em "每个") "步索引处都保持有效性."
              (P "我们可以通过" (&defeq (ValidM $a) (: $forall $n $. (InN $n (Valid $a))))
                 "恢复较简单的RA有效性. 于是" (RN "ra-valid-op") "就可以由" (RN "camera-valid-op")
                 "得出. 保框更新" (&fpu $a $B) "的定义也受到这一变化的影响, 同样地, 相机版本的保框更新蕴涵RA版本.")
              (P "正如RA的有效性谓词" $V:bar "编码了复合是部分的这一事实, 相机的步索引有效性谓词" $V:cal
                 "编码的是" (Q "步索引的部分性") ". 这比使用部分函数更为一般, 后者只能是"
                 (Q "完全有定义的") "或" (Q "完全无定义的") "."))
          (Li "包含的概念有两个版本: 步索引的版本" (@ (^^ $incl $n)) "和基于相等的版本" (@ $incl)
              ". 值得注意的是, 一般而言, 只有当核" (Core $hole)
              "是一个全函数时, 这些关系才是自反的. 然而, 这些关系作为序关系的主要用途出现在" (Ref "sec-4.5")
              "中均匀谓词的定义中, 而在那里我们假定核是全的, "
              "{原注: 这是由存在一个单位元这一事实得出的.} 所以这在实践中不成问题.")
          (Li (Em "扩张") "公理" (RN "camera-extend") "粗略地说的是, 分解必须与步索引等价交换. "
              "这一性质是证明规则" (&dashvdash (Later (@ (&* $P $Q))) (&* (Later $P) (Later $Q)))
              "的有效性所需要的. 我们的技术附录 (Iris Team, 2017) 对这一问题有更深入的讨论.")))
   ((Figure* #:id "fig-9")
    "相机的运算和公理."
    (car fig9))
   (P "注意, 每个RA都可以平凡地变为一个相机, 方法是为它配备离散OFE " (Mo "&Delta;") ", 并令"
      (&defeq (Valid $a) (SetN (ValidM $a))) ", 即" $a
      "要么在所有步索引处都有效, 要么在任何步索引处都无效. 此外, 离散OFE之间的函数平凡地是非扩张的. "
      "这意味着不需要高阶幽灵状态的使用者可以放心地忽略这一新的构造, 也不必证明他们的函数是非扩张的.")
   (P "我们可以通过提升步索引有效性, 轻松地把现有的RA构造推广为相机构造. 例如, 对于" (Ref "sec-3.1")
      "中的" (_ $+ $invalid) ", 这是如下完成的:"
      (MB (&defeq (Valid $a)
                  (curb (Tab "left"
                             (list (: $n $\| (@ (: $exists (&in $a_1 $M_1) $.
                                                   (&conj (&= $a (app $inl:ra $a_1)) (InN $n (ValidSubN $1 $a_1)))))))
                             (list (Ind 1 (: $disj (@ (: $exists (&in $a_2 $M_2) $.
                                                         (&conj (&= $a (app $inr:ra $a_2)) (InN $n (ValidSubN $2 $a_2)))))))))))))

   (H3. "作为分离逻辑模型的均匀谓词" #:id "sec-4.5")
   (P "现在我们已经建立了足够的基础设施, 可以回到我们最初的目标, 即以步索引的方式为分离逻辑的命题建模. "
      "在这一设定中, 一个命题将是任意一个有单位元的相机 (即带有单位元的相机) 上的步索引谓词. "
      "我们把这样的谓词称为" (Em "均匀谓词") ". 某个相机" $M "上的均匀谓词的OFE的形式定义基于单调的, 非扩张的"
      $SProp "谓词:"
      (MB (Lines
           (&defeq $Mpred
                   (curb (: (&: $Phi (&ne $M $SProp)) $\|
                            (: $forall (&cm $n $a $b) $. (&=> (&incln $n $a $b) (SubN $n (app $Phi $a) (app $Phi $b)))))))
           (&defeq (Eqn $n $Phi $Psi) (: $forall $a $. (Eqn $n (app $Phi $a) (app $Psi $a)))))))
   (P "也就是说, " $Mpred "是非扩张的步索引谓词的OFE, 这些谓词" (Em "在每个步索引处")
      "都关于相机包含" (^^ $incl $n) "和" $SProp "包含" (^^ $sube $n)
      "是单调的. 这种单调性要求在仿射分离逻辑的模型中很常见.")
   (P "为了得到均匀谓词, 我们对上面定义的单调步索引谓词取一个商. 取商的目的是把只在无效元素上有所不同的谓词等同起来. "
      "就逻辑的目的而言, 我们只关心有效元素 -- 当两个谓词在所有有效元素上都相符时, 我们想要把它们等同起来. "
      "由于有效性是一个步索引的概念, 得到这个商不仅需要在载体集上取商, 还需要一个修改过的步索引相等" (RelN $n) ":"
      (MB (Lines
           (&defeq (UPred $M) (: $Mpred (Mo "/") $equiv))
           (&defeq (&equiv $Phi $Psi)
                   (: $forall (&cm $m $a) $. (&=> (&in $m (Valid $a))
                                                  (@ (&iff (&in $m (app $Phi $a)) (&in $m (app $Psi $a)))))))
           (&defeq (Eqn $n $Phi $Psi)
                   (: $forall (&cm (&<= $m $n) $a) $. (&=> (&in $m (Valid $a))
                                                            (@ (&iff (&in $m (app $Phi $a)) (&in $m (app $Psi $a))))))))))
   (P (UPred $M) "的一个重要性质是它是" (Em "完备的") ". 完备性对于求解递归域方程 (" (Ref "sec-4.6")
      ") 以及在逻辑中为不动点算子建模 (" (Ref "sec-5.6") ") 是至关重要的. 注意, 即使" $M "不完备, "
      (UPred $M) "也是完备的. 事实上, 正如我们将在" (Ref "sec-8.1") "中进一步讨论的, 事实证明"
      (UPred $M) "是我们唯一需要其完备的OFE.")
   (P "把" $UPred "定义为命题的语义域之后, 我们现在就可以定义" (UPred $M) "的两个元素之间的"
      (Em "语义蕴涵") ": " $Phi "蕴涵" $Psi ", 如果" $Psi "在有效元素上" (Q "更经常地") "成立, 形式地说:"
      (MB (&defeq (: $Phi $models $Psi)
                  (: $forall (&cm $n $a) $. (&=> (&conj (&in $n (Valid $a)) (&in $n (app $Phi $a)))
                                                 (&in $n (app $Psi $a)))))))
   (H3. "Iris模型" #:id "sec-4.6")
   (P "现在一切都已就绪, 我们可以构造一个支持高阶幽灵状态的Iris模型了. 为了得到这样一个模型, 我们将求解下面的方程:"
      (MB (Laws (list (&cong $iProp:sem (UPred $Res)) (Mtext "其中") (&defeq $Res (F. $iProp:sem))
                      (RLabel "(iris)"))))
      "这看起来非常像本章开头的" (RN "pre-iris") ", 只不过我们现在使用的是均匀谓词" (UPred $Res)
      " (即涉及步索引的谓词), 而不是普通的单调谓词" (&mon $Res $Prop) ".")
   (P "我们可以把这个方程改写为关于某个" $G:fn "的不动点问题, 如下所示:"
      (MB (&defeq (G. $T:ofe) (UPred (F. $T:ofe))))
      "很容易验证, " $G:fn "的一个不动点" $iProp:sem "足以满足" (RN "iris") ".")
   (P "我们使用America和Rutten的定理 (America &amp; Rutten, 1989; Birkedal et al., 2010) 来求解这个不动点. "
      "为了陈述这个定理, 我们无法完全避开范畴论. 不熟悉范畴论的读者可以直接跳过本节余下的部分, 转到"
      (Ref "sec-4.7") ". 具体来说, 如果" $G:fn "是一个从COFE的范畴到其自身的" (Em "局部压缩双函子")
      ", 那么它就有一个不动点. 为了理解这意味着什么, 我们将定义COFE的范畴, 然后定义" $G:fn
      "是一个局部压缩双函子是什么意思.")
   (P (B "America和Rutten定理的范畴论预备知识.") " 我们需要定义的第一件事是OFE的范畴" $OFE:cat
      " (相应地, COFE的范畴" $COFE:cat "): 这个范畴的对象就是OFE (相应地, COFE), 而箭头是非扩张函数.")
   (P "接下来我们需要双函子的概念: 一个从范畴" $A:cat "到范畴" $B:cat "的" (Em "双函子") "是一个从"
      (&c* (Op $A:cat) $A:cat) "到" $B:cat "的函子. 函子和反变函子 (即从" (Op $A:cat) "到" $B:cat
      "的函子) 都可以通过忽略第一个或第二个参数而被看作双函子的特殊情况. 因此, 我们到目前为止所见过的许多OFE和COFE构造都可以被看作相应范畴之间的双函子: "
      "例如, " $UPred ", 非扩张箭头" (&ne (Mo "&middot;") (Mo "&middot;")) "以及later OFE " $Later "都是这样.")
   (P "双函子可以复合: 如果" $F:fn "是一个从" $B:cat "到" $C:cat "的双函子, 而" $G:fn "是一个从" $A:cat
      "到" $B:cat "的双函子, 那么由"
      (&= (appl (@ (Comp $F:fn $G:fn)) $X^op $X)
          (appl $F:fn (appl (Op $G:fn) $X $X^op) (appl $G:fn $X^op $X)))
      "定义的复合" (Comp $F:fn $G:fn) "也是一个双函子. 为简单起见, 我们滥用记号, 不再重复写出协变和反变的参数. 因此, 为了定义"
      (Comp $F:fn $G:fn) ", 我们只需写作" (&= (app (@ (Comp $F:fn $G:fn)) $X) (F. (G. $X))) ".")
   (P "现在我们把非扩张性和压缩性的概念从OFE之间的函数提升到双函子上. 一个从" $COFE:cat "到" $COFE:cat
      "的双函子" $G:fn "被称为是" (Em "局部非扩张的") ", 如果它在箭头上的作用"
      (&: $G:fn (&-> (&c* (@ (&ne $T_2 $T_1)) (@ (&ne $T_1^ $T_2^)))
                     (@ (&ne (G. $T_1 $T_1^) (G. $T_2 $T_2^)))))
      "本身是一个非扩张的映射. 这里, 非扩张函数配备了一个带有通常的步索引相等的OFE:"
      (MB (&defeq (Eqn $n $f $g) (: $forall $u $. (Eqn $n (app $f $u) (app $g $u)))))
      "在类似的精神下, 一个双函子" $G:fn "是" (Em "局部压缩的") ", 如果它在箭头上的作用是压缩的. 函子"
      $Later " (见" (Ref "fig-8") ") 是局部压缩双函子的典型例子.")
   (P "现在我们可以陈述America和Rutten的定理了:")
   ((Theorem* #:id "thm-2")
    (B "(America和Rutten)") " 令" $one "为单位类型上的离散COFE: "
    (&defeq $one (: Δ (SetE $unit)))
    ". 给定一个局部压缩双函子" (&: $G:fn (&-> (&c* (Op $COFE:cat) $COFE:cat) $COFE:cat))
    ", 并且假设" (G. $one $one) "非空, 那么存在唯一的COFE " $T:ofe "使得"
    (&cong (G. (Op $T:ofe) $T:ofe) $T:ofe) " (即二者在" $COFE:cat "中是同构的).")
   (P (B "使用America和Rutten的定理.") " 为了应用America和Rutten的定理, 我们必须证明"
      (&defeq (G. $T:ofe) (UPred (F. $T:ofe))) "确实是一个局部压缩双函子. " $G:fn "是由" $F:fn "和"
      $UPred "复合而成的, 类似地, 我们将分解局部压缩性的证明. 为了做到这一点, 我们定义相机的范畴"
      $Camera:cat ": 我们说" $f "是这个范畴中的一个箭头, 如果它是一个非扩张函数, 并且还满足下面这些保持结构的性质 (使得"
      $f "成为一个相机同态):"
      (MB (Tab "left" #:attr* '((columnspacing "3em") (rowspacing "0.5em"))
               (list (: $forall $a $. (&=> (&in (Core $a) $M) (&= (Core (app $f $a)) (app $f (Core $a)))))
                     (: $forall $a $. (&=> (&= (Core $a) $noCore) (&= (Core (app $f $a)) $noCore))))
               (list (: $forall (&cm $a $b) $. (&= (app $f (&d* $a $b)) (&d* (app $f $a) (app $f $b))))
                     (: $forall (&cm $n $a) $. (&=> (&in $n (Valid $a)) (&in $n (Valid (app $f $a))))))))
      "定义了这些范畴之后, 就很容易证明这些范畴上的各种构造, 如" $UPred ", " $Ag:ra
      "等, 都是局部非扩张的, " $Later "是局部压缩的, 并且复合局部非扩张的函子与压缩的函子保持局部压缩性.")
   (H3. "实例化Iris模型" #:id "sec-4.7")
   (P "如我们所见, 命题的模型" $iProp:sem "是方程" (RN "iris") "的一个解:"
      (MB (Laws (list (&cong $iProp:sem (UPred $Res)) (Mtext "其中") (&defeq $Res (F. $iProp:sem)) "")))
      "在这个方程中, " $F:fn "是一个由使用者选择的从OFE到有单位元的相机的函数, 它描述了用来实例化Iris的幽灵状态的类型. "
      "为了求解这个方程, 函数" $F:fn "必须满足一些限制 (正如" (Ref "sec-4.6")
      "中所讨论的, 它必须是一个局部压缩双函子). 然而, 重要的是要注意, Iris的使用者并不需要理解这些限制究竟是什么; "
      "只需确保:"
      (Ol (Li $F:fn "是由通常的类型构造子 (如函数和积), 任意但固定的OFE和相机, 以及本章中给出的OFE和相机构造 (如"
              $Later "和" $Ag:ra ") 复合而成的, 并且")
          (Li (F. $X) "中" $X "的递归出现都由一个" $Later "守卫.")))
   (P "如果使用者需要由不同的函数" $F:fn "描述的多个不同的相机, 我们可以应用" (Ref "sec-3.2")
      "中已经描述过的构造: 给定一整族函数" (_ (@ $F_i) (&in $i $I:script)) ", 我们可以用下面所示的"
      (Q "全局函数") $F:fn "来实例化Iris:"
      (MB (&defeq (F. $X) (: (Munder $prod (&in $i $I:script)) (&fin $NN (app $F_i $X)))))
      "很容易证明这个构造保持" (Ref "sec-4.6") "中的限制.")
   (P "现在, 如果想要得到一个带有命名命题的Iris版本, 可以选取" (&defeq (F. $T:ofe) (app $Ag:ra (LaterT $T:ofe)))
      ". 这样, 我们就得到了类型为" (app $Ag:ra (LaterT $iProp:sem))
      "的幽灵状态 -- 即我们可以拿任何逻辑命题并把它放进一个资源中. 与我们在" (Ref "sec-3.3")
      "中见过的朴素版本的命名命题不同, 这样做之所以是可靠的, 关键原因在于有效性只在一个更低的步索引处给出相等, 即给定"
      (&> $n $0) ", 我们有:"
      (MB (&=> (&in $n (Valid (&d* (Ag (Next $x)) (Ag (Next $y))))) (Eqn (&- $n $1) $x $y)))
      "正如我们将在下一章中展示的, 这个相等将在逻辑中被内化为:"
      (MB (Laws (list (Valid (&d* (Ag (Next $x)) (Ag (Next $y)))) $=> (Later (@ (&= $x $y)))
                      (RLabel "(sprop-agree)"))))
      "与" (Ref "sec-3.3") "中导致不一致的规则" (RN "sprop0-agree") "不同, 这条规则右边的相等现在由later模态"
      $later "守卫, 这反映了它只在下一个步索引处成立. 这个结论比我们可能希望的要弱, "
      "但它的好处是恢复了一致性, 而且正如我们将会看到的, 它仍然相当强大.")
   ))
