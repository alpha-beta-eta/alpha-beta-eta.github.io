#lang racket
(provide sts_p6)
(require "sts_defs.rkt")
;local notation
(define $c..h (Mo "&ctdot;"))
(define $list (Rm "list"))
(define (List v xs) (appl $list v xs))
(define $xs (It "xs"))
(define $ys (It "ys"))
(define $xr (It "xr"))
(define $nil (Sf "nil"))
(define (&++ a b) (: a (Mo "++" #:attr* '((lspace "0.2em") (rspace "0.2em"))) b))
(define (Cons a b) (: a (Mo "::" #:attr* '((lspace "0.2em") (rspace "0.2em"))) b))
(define $None (Sf "None"))
(define $Some (Sf "Some"))
(define (Some x) (Ap $Some x))
(define $app (Rm "app"))
(define (App x y) (appl $app x y))
(define (LetM x e1 e2) (split2 $let:k (&:= x e1) $in:k e2))
(define (LetIn x e1) (split2 $let:k (&= x e1) $in:k))
(define (Call f . x*) (if (null? x*) (: f $unit) (apply appl f x*)))
(define (Pt l v) (&\|-> l v))
(define (Arm p e) (Ind 0.4 (split2 $\| p $=> e)))
(define (MatchL e . arm*)
  (apply Lines (split2 $match:k e $with:k) (append arm* (list $end:k))))
(define (tup2 a b) (tu0 a b))
(define $_ $blank)
(define $top:m (Mo "&top;" #:attr* '((form "prefix") (lspace "0") (rspace "0"))))
(define $T-N (&setminus $top:m $N:ns))
(define $E-N (&setminus $E:mask $N:ns))
(define (PP x) (app $P x))
(define (QQ . x*) (apply appl $Q x*))
(define $Q^ (&prime $Q))
(define $xX (&: $x $X))
(define (Ex P) (: $exists $xX $. P))
(define (All P) (: $forall $xX $. P))
(define $MUTBIT (Rm "MUTBIT"))
(define $MyMutBit (Rm "MyMutBit"))
(define $MutBit (Rm "MutBit"))
(define (MutBit v) (app $MutBit v))
(define $flip (Rm "flip"))
(define $get (Rm "get"))
(define (Fld v f) (: v (Mo "." #:attr* '((lspace "0") (rspace "0"))) f $unit))
(define (Rcd . f*) (curb (apply Lines f*)))
(define (Rcd1 . f*) (cur0 (apply &cm f*)))
(define $B $BB)
(define $I_MutBit (_ $I $MutBit))
(define $bit (It "bit"))
(define $m^:n (Num $m))
(define $z:n (Num $z))
(define $01 (SetE $0 $1))
(define (flip-body l) (Lam $y (Store l (&- $1:n (Deref l)))))
(define (get-body l) (Lam $y (&> (Deref l) $0)))
(define (bits l) (Rcd1 (&:= $flip (flip-body l)) (&:= $get (get-body l))))
(define $w=unit (&= $w $unit))
(define $w:B (&in $w $B))
(define (Pt01 l) (&disj (Pt l $0:n) (Pt l $1:n)))
(define $ext (Sf "ext"))
(define $PV (Ht $P $e $v (QQ $v)))
(define $WPV (Wp $e $v (QQ $v)))
(define $nctx (&sep (&in $n $01) (Pt $ell $n:n)))
(define (exm P) (&sep (@ (∃ (&in $m $01) (Pt $ell $m:n))) P))
;step-indexing
(define $fixe (Fix $f $x $e))
(define $fixe:p (@ $fixe))
(define (HtFix v) (Ht (PP v) (Ap $fixe:p v) $w (QQ v $w)))
(define $allu (∀ $u (HtFix $u)))
(define $WpFixv (Wp (Ap $fixe:p $v) $w (QQ $v $w)))
(define $WpBody (Wp (Subst $e $fixe:p $f $v $x) $w (QQ $v $w)))
(define $inf (Rm "inf"))
(define $Omega:n (Mi "&Omega;" #:attr* '((mathvariant "normal"))))
(define $knot (Rm "knot"))
(define $diverge (Rm "diverge"))
(define $dl (: (@ (Deref $ell)) $unit))
(define (WpF e) (Wp e $_ $False))
(define $wandF (&wand (Pt $ell $g) (WpF $dl)))
(define $P->Q (&-> $P $Q))
;lazy integers
(define $LazyInt (Rm "LazyInt"))
(define (Lazy f n) (appl $LazyInt f n))
(define $cache (Rm "cache"))
(define $cachebody (Rm "cachebody"))
(define $retrieve (Rm "retrieve"))
(define $unused (Sf "unused"))
(define $pending (Sf "pending"))
(define $result (Sf "result"))
(define (Unused x) (app $unused x))
(define (Result x) (app $result x))
(define (Inj1 x) (app (_ $inj:k $1) x))
(define (Inj2 x) (app (_ $inj:k $2) x))
(define $body (appl $cachebody $f $c))
(define $ret (app $retrieve $c))
(define $hLazy (Pers (Lazy $h $n)))
(define $I_c:n (_ $I $c))
(define $Inv_c (Inv $I_c:n $N:ns))
(define $M_r:n (_ $M $r))
(define $timeless (Sf "timeless"))
(define (Tl P) (app $timeless P))
(define $res (&disj (&sep (&= $w (Inj1 $f)) (Lazy $f $n)) (&= $w (Inj2 $n:n))))
(define $vn (&= $v $n:n))
(define $inj1arm (Arm (Inj1 $f) (Let $y (Call $f) (Seq (Store $c (Result $y)) $y))))
(define $inj2arm (Arm (Inj2 $y) $y))
(define $lazyint_two (Rm "lazyint_two"))
(define $f_1:n (_ $f $1))
(define $f_2:n (_ $f $2))
(define (state s) (CodeB s))
(define (LTR a b) (&dashvdash a b))
(define $two-states-style '((cellpadding "12")))
(define sts_p6
  (list
   (H2. "Iris" #:id "sec-6")
   (P "我们已经看到了如何用程序逻辑来验证简单的程序. 不幸的是, 上一章中的分离逻辑相当受限: "
      "(1) 我们不支持 (可能的) 无限循环, (2) 我们不支持共享所有权, (3) 我们必须手工完成每一个证明步骤, "
      "以及 (4) 我们不支持并发. 为了验证更大, 更复杂的程序, 现在我们转向一个强大得多也易用得多的分离逻辑: Iris "
      (Cites 6) ".")
   (P "Iris用若干联结词扩展了" (Ref "sec-5.2") "的分离逻辑:"
      (MB (Gram (list "命题" (&cm $P $Q $R)
                      (Alt $c..h (&wand $P $Q) (Wp $e $v (PP $v)) (Pers $P) (Inv $P $N:ns)
                           (Later $P) (Mu $x $P)))))
      "现在我们将一步一步地引入这些联结词, Iris的自动化, 以及这些联结词如何帮助我们验证越来越复杂的程序.")
   (H3. "魔杖" #:id "sec-6.1")
   (P "我们从魔杖" (&wand $P $Q) "开始. 从分离逻辑中, 我们已经了解了分离合取" (&sep $P_1 $P_2)
      ", 它在许多方面表现得像通常的合取" (&conj $P_1 $P_2) " {译注: 原文此处写作" (&conj $P_1 (_ $Q $2))
      ", 应为笔误}. 例如, 与通常的合取一样, 分离合取是交换且结合的, 而且可以证明"
      (&vdash (&sep $P_1 $P_2) (&conj $P_1 $P_2)) ". 但是, 它们还有另一个相似的方面: 正如通常的合取"
      (&conj $P_1 $P_2) "在命题逻辑中有一个与之关联的蕴涵概念" (&=> $P $Q) ", 分离合取"
      (&sep $P_1 $P_2) "在分离逻辑中也有一个与之关联的蕴涵概念" -- (Em "魔杖") (&wand $P $Q) ".")
   (P "直觉上, 魔杖" (&wand $P $Q) "表达了在假设" $P "之下" $Q "成立. 也就是说, 在拥有" $P
      "所描述的堆片段的" (Em "所有权") "这一假设之下, " $Q "成立. " (&wand $P $Q)
      "只有两条证明规则, 而且它们都相当简单:"
      (Rules
       (Rule "WandIntro" (&vdash (&sep $P $Q) $R) (&vdash $P (&wand $Q $R)))
       (Rule "WandElim" (&vdash $P (&wand $Q $R)) (&vdash (&sep $P $Q) $R)))
      "有了魔杖, 我们就可以证明我们在" (Ref "sec-5") "中作为公理引入的分离合取规则之一, 即规则"
      (RN "ExistsSep") ".")
   ((Lemma* #:id "e-84")
    (Rules (Rule "ExistsSep" (&vdash (&sep (@ (Ex (PP $x))) $Q) (Ex (&sep (PP $x) $Q))))))
   ((proof)
    "使用" (RN "WandElim") ", 我们可以将假设" $Q "从我们的上下文中移回目标, 于是剩下要证明"
    (&vdash (@ (Ex (PP $x))) (&wand $Q (Ex (&sep (PP $x) $Q)))) ". 我们使用" (RN "ExistElim")
    "来消去我们的假设中的存在量词. 我们必须对于任意的" $xX "证明"
    (&vdash (PP $x) (&wand $Q (Ex (&sep (PP $x) $Q)))) ". 根据" (RN "WandIntro") ", 我们必须证明"
    (&vdash (&sep (PP $x) $Q) (Ex (&sep (PP $x) $Q))) ", 而这可由" (RN "ExistIntro") "得出.")
   ((Exercise* #:id "ex-74")
    "不使用IPM, 证明以下导出规则:"
    (Rules
     (Rule "CarryRes" (&vdash $P (&wand $Q (&sep $P $Q))))
     (Rule "CommPremise" (&vdash (&wand $Q $P $R) (&wand $P $Q $R)))
     (Rule "SepOrDisj2" (&vdash (&sep (@ (&disj $P $R)) (@ (&disj $Q $R))) (&disj (@ (&sep $P $Q)) $R)))))
   (H3. "Iris证明模式" #:id "sec-6.2")
   (P "为了对于蕴涵" (&vdash $P $Q) "进行推理, 我们目前使用一个不断增长的关于" (&vdash $P $Q)
      "的规则集合. 特别地, 我们必须使用规则来拆解假设, 实例化存在量词, 使用分离合取的结合性 (和交换性), 等等. "
      "这与Rocq和其他交互式定理证明器向其用户所提供的形成了鲜明的对比: 在Rocq中, 我们有一个证明上下文 (而不仅仅是单个命题), "
      "并且我们可以使用策略来操纵我们的证明上下文和我们的目标.")
   (P "借助于Iris证明模式 (IPM) " (Cites 7) ", 现在我们转向针对Iris的类似机制, 其简化了对" (&vdash $P $Q)
      "的证明. IPM为分离逻辑命题引入了一个额外的上下文, 以及用来操纵其中的假设的策略支持. "
      "为了理解这是什么样子的, 让我们看一个例子, 证明"
      (&vdash (&sep (@ (&disj $P $Q)) $R) (&disj (@ (&sep $P $R)) (@ (&sep $Q $R))))
      ". 在IPM中, 我们如下开始证明:"
      (CodeB "Lemma or_sep P Q R: (P ∨ Q) ∗ R ⊢ (P ∗ R) ∨ (Q ∗ R).
Proof.
    iIntros \"[HPQ HR]\".")
      "此后, 证明状态看起来如下:"
      (CodeB "P, Q, R : iProp
-------------------------
\"HPQ\": P ∨ Q
\"HR\": R
-------------------------*
(P ∗ R) ∨ (Q ∗ R)")
      "第一条线之上是通常的Rocq上下文, 其包含命题" $P "和" $Q ". 第一条线之下, 第二条线之上是"
      (Em "空间") "上下文. 它包含两个假设, " (Code "HPQ") "和" (Code "HR") ", 它们表达了对于"
      (&disj $P $Q) "和" $R "的所有权. 第二条线之下是我们剩余的目标"
      (&disj (@ (&sep $P $R)) (@ (&sep $Q $R))) ". 与通常的Rocq证明类似, 我们可以拆解" (&disj $P $Q) ":"
      (CodeB "Lemma or_sep P Q R: (P ∨ Q) ∗ R ⊢ (P ∗ R) ∨ (Q ∗ R).
Proof.
    iIntros \"[HPQ HR]\". iDestruct \"HPQ\" as \"[HP|HQ]\".")
      "正如人们所预期的, 现在我们有两个子目标需要证明:"
      (CTable #:attr* $two-states-style
       (Row (CodeB "P, Q, R : iProp
-------------------------
\"HP\": P
\"HR\": R
-------------------------*
(P ∗ R) ∨ (Q ∗ R)")
            (CodeB "P, Q, R : iProp
-------------------------
\"HQ\": Q
\"HR\": R
-------------------------*
(P ∗ R) ∨ (Q ∗ R)")))
      "在第一种情况下, 我们想要选取析取的左侧, 而在第二种情况下选取右侧. 我们用策略" (Code "iLeft") "和"
      (Code "iRight") "来做到这一点, 于是剩下要证明:"
      (CTable #:attr* $two-states-style
       (Row (CodeB "P, Q, R : iProp
-------------------------
\"HP\": P
\"HR\": R
-------------------------*
P ∗ R")
            (CodeB "P, Q, R : iProp
-------------------------
\"HQ\": Q
\"HR\": R
-------------------------*
Q ∗ R")))
      "在两种情况下, 我们都可以用策略" (Code "iFrame") "来完成证明. " (Code "iFrame")
      "会遍历空间上下文, 并搜索任何出现在目标中的命题. 然后, 它会尝试使用这些命题来解决目标中的证明义务.")
   (P (RI "空间上下文") "我们可以将IPM的线性上下文看成是所有假设的一个大的分离合取. 也就是说, "
      "因为分离合取是交换且结合的, 所以我们可以将假设展示为一个无序列表:"
      (MB (: (&:= (@ (&vdash Δ $Q)) (&vdash (&sep $P_1 $c..h $P_n) $Q))
             (Side "其中&nbsp;" (&= Δ (li0 $P_1 $..h $P_n))))))
   (P "Rocq证明上下文和空间上下文之间的一个重要区别在于, 空间上下文中的假设是" (Em "线性的")
      ", 意思是我们只能使用它们一次. 也就是说, 如果我们的Rocq上下文中有假设" (&> $n $5) ", 那么它是"
      (Em "持续的") -- "随着证明的进行, 它不会改变, 并且仍然为真. 与之相对, 如果我们的空间上下文中有假设"
      (Pt $ell (Num 42)) ", 那么它仅仅现在为真" -- "为了修改" $ell
      ", 我们必须放弃它, 并取回一个新的指向假设. 空间上下文是线性的, 其原因在于如果我们将" $0:n "赋给位置"
      $ell ", 那么" (Pt $ell (Num 42)) "就会为假. 换句话说, 只有当我们在某些地方被要求放弃所有权时, "
      "分离逻辑的所有权推理才奏效. 像分离逻辑这样在使用命题时必须放弃它们的逻辑称为" (Em "线性逻辑") ".")
   (P (RI "使用蕴涵") "当然, 我们也可以将已经证明的蕴涵用作其他证明的一部分. 例如, 让我们回到"
      (&vdash (&sep (@ (&disj $P $Q)) $R) (&disj (@ (&sep $P $R)) (@ (&sep $Q $R))))
      "的证明. 为了便于讨论, 假设我们想要直接使用规则" (RN "OrIntroL") "而不是策略" (Code "iLeft")
      ". 为了使用" (RN "OrIntroL") ", 我们使用策略" (Code "iPoseProof") ". 具体来说, 在证明状态"
      (CodeB "P, Q, R : iProp
-------------------------
\"HP\": P
\"HR\": R
-------------------------*
(P ∗ R) ∨ (Q ∗ R)")
      "中, 策略" (Code "iPoseProof (or_intro_l (P ∗ R) (Q ∗ R)) as \"-#Hor\"") "将我们带到证明状态:"
      (CodeB "P, Q, R : iProp
-------------------------
\"HP\": P
\"HR\": R
\"Hor\": P ∗ R -* (P ∗ R) ∨ (Q ∗ R)
-------------------------*
(P ∗ R) ∨ (Q ∗ R)")
      "蕴涵在我们的证明上下文中变成了一个魔杖. (读者可以忽略" (Code "as") "后面的" (Code "-#")
      ".) 既然魔杖类似于蕴涵式 (implication), 那么我们就可以用" (Code "iApply \"Hor\"") "将其应用于我们的目标.")
   (P (RI "Rocq命题") "回忆一下, 我们将任意的Rocq命题作为" $phi "嵌入到我们的目标中. 如果我们想要用IPM证明一个纯命题, "
      "我们可以使用策略" (Code "iPureIntro") ", 它会改变目标, 使我们得以证明该纯命题 (受到" (RN "Pure")
      "的启发). 为了访问我们的假设中的纯命题 (如果它们在线性上下文中而不在Rocq上下文中), 我们可以将它们从线性上下文中提升出来 (受到"
      (RN "FromPure") "的启发). 为此, 我们拆解假设, 而这就是我们接下来要考察的.")
   (P (RI "拆解假设") "回忆一下, 为了拆解假设, IPM提供了策略" (Code "iDestruct") ". 使用" (Code "iDestruct")
      ", 我们可以将一个假设" (Code "H") ", 比如说" (&sep (@ (&disj $P $Q)) $R)
      ", 拆解为其各个组成部分. 具体来说, 这里我们会使用受Rocq的拆解模式启发的"
      (Code "iDestruct \"H\" as \"[[HP|HQ] HR]\"") ". 如果我们想要拆解一个存在量词" (Ex (PP $x))
      ", 那么模式就变成" (Code "\"[%w HP]\"") ", 其中" (Code "w") "是见证将会得到的Rocq名字, 而" (Code "HP")
      "是将被添加到上下文中的假设" (PP $w) "的标识符. 如果我们想要访问一个本身是纯命题 (例如" (&< $n $5)
      ") 的假设的内容, 那么拆解模式就变成" (Code "\"%Hn\"") ", 其中" (Code "Hn") "是假设" (&< $n $5)
      "将会得到的Rocq名字. 策略" (Code "iIntros") "也可以被给予一个拆解模式.")
   (P (RI "特化假设") "回忆一下, 我们可以使用策略" (Code "iPoseProof") "将蕴涵添加为假设. 如果我们已经用它将"
      (Code "\"Hor\": P * R -* (P * R) \\/ (Q * R)")
      "添加到我们的空间上下文中, 那么我们就可以特化该魔杖的假设. 通过"
      (Code "iSpecialize (\"Hor\" with \"[HR HP]\")") ", 我们创建了一个新的证明义务:"
      (CodeB "P, Q, R : iProp
-------------------------
\"HP\": P
\"HR\": R
-------------------------*
P ∗ R")
      "我们必须从我们带过来的假设" (Code "HR") "和" (Code "HP") "证明前提" (Code "P ∗ R")
      ". 我们可以使用" (Code "iFrame") "背后的机制, 在特化魔杖时直接框入" (Code "HR") "和" (Code "HP")
      ". 为此, 我们执行" (Code "iSpecialize (\"Hor\" with \"[$HR $HP]\")") ".")
   (P "关于IPM的策略的一个更为详尽的概览可以在以下网址找到:" (Br)
      (Href "https://gitlab.mpi-sws.org/iris/iris/-/blob/master/docs/proof_mode.md"
            "https://gitlab.mpi-sws.org/iris/iris/-/blob/master/docs/proof_mode.md"))
   ((Exercise* #:id "ex-75")
    "在使用和不使用IPM的情况下, 分别证明" (Vd (&wand $P $Q (&sep $P $Q))) ", "
    (&vdash (&sep $P (@ (&wand $P $Q))) $Q) ", 以及"
    (&vdash (&disj $P $Q) (&wand $R (&disj (@ (&sep $P $R)) (@ (&sep $Q $R))))) ".")
   (H3. "最弱前条件" #:id "sec-6.3")
   (P "IPM对于蕴涵" (&vdash $P $Q) "的推理非常方便. 但是, 为了证明Hoare三元组, 我们仍然必须离开IPM, "
      "并手工使用我们的引理集合. 借助于" (Em "最弱前条件")
      ", 现在我们将看到如何复用IPM来证明Hoare三元组. 在Iris中, 我们将Hoare三元组" $PV "定义为一个蕴涵:"
      (MB (&vdash $P $WPV))
      "其中" $WPV "是我们为了使得" $e "从不卡住, 并且 (如果它终止) 产生一个满足后条件" (QQ $v)
      "的值而必须施加的最弱前条件.")
   (P "通过证明" $P "蕴涵" $e "的最弱前条件来证明一个Hoare三元组" $PV
      ", 这并不是Iris所特有的. 然而, 就Iris而言, 重要的是注意到我们证明的是两个" (Em "分离逻辑命题")
      "之间的蕴涵" -- "最弱前条件是一个分离逻辑断言! 因此, 我们可以复用Iris证明模式.")
   (JHead "最弱前条件规则" $WPV)
   (Center (B "结构规则"))
   (Rules
    (Rule "Value" (&vdash (QQ $v) (Wp $v $w (QQ $w))))
    (Rule "Wand" (&vdash (&sep (@ (∀ $v (&wand (QQ $v) (app $Q^ $v)))) (Wp $e $w (QQ $w)))
                         (Wp $e $w (app $Q^ $w))))
    (Rule "WpBind" (&vdash (Wp $e $v (Wp (Plug $K $v) $w (QQ $w))) (Wp (Plug $K $e) $w (QQ $w))))
    (Rule "PureStep" (&->pure $e $e^) (&vdash (Wp $e^ $v (QQ $v)) $WPV)))
   (Center (B "堆命令规则"))
   (Rules
    (Rule "New" (&vdash (@ (∀ $ell (&wand (Pt $ell $v) (QQ $ell)))) (Wp (app $new:k $v) $w (QQ $w))))
    (Rule "Load" (&vdash (&sep (Pt $ell $v) (@ (&wand (Pt $ell $v) (QQ $v)))) (Wp (Deref $ell) $w (QQ $w))))
    (Rule "Store" (&vdash (&sep (Pt $ell $v) (@ (&wand (Pt $ell $w) (Call $Q))))
                          (Wp (Store $ell $w) $u (QQ $u)))))
   (P "这些结构规则应该不会太出人意料. 让我们看一看一般的规则. 规则" (RN "Wand") "对应于"
      (RN "Consequence") ", 而规则" (RN "WpBind") "对应于规则" (RN "Bind")
      ". 但是, Hoare三元组的所有其他规则 (例如" (RN "Exists") ", " (RN "Pure") "和" (RN "Frame")
      ") 又如何呢? 它们可以由以上规则推导出来.")
   ((Exercise* #:id "ex-76")
    (B "[框架规则] ") "使用最弱前条件的规则, 证明" (RN "Frame") "规则."
    (Rules (Rule "Frame" (Ht $P $e $v $Q) (Ht (&sep $P $R) $e $v (&sep $Q $R))))
    (B "提示:") " 你可能会发现" (&vdash $R (&wand $Q (&sep $Q $R))) "有用.")
   ((Exercise* #:id "ex-77")
    (B "[堆规则] ") "使用最弱前条件的规则, 在不使用IPM的情况下重新证明操纵状态的表达式的结构规则 (即"
    (RN "New") ", " (RN "Load") "和" (RN "Store") ").")
   (P (RI "Iris证明模式") "在IPM中, 我们有若干专门的策略来使用最弱前条件规则: 第一个是" (Code "wp_bind e")
      ", 其中" (Code "e") "是我们想要对其使用规则" (RN "WpBind") "的位于求值上下文之中的表达式. 第二个是"
      (Code "wp_pure e") ", 其中" (Code "e")
      "是我们想要对其执行一个纯步骤的表达式 (可能位于一个求值上下文之内). 我们可以省略" (Code "e") "而只写"
      (Code "_") ", 或者直接使用策略" (Code "wp_pures")
      ", 它会执行尽可能多的纯步骤. 最后, 对于非纯的归约规则 (即" (RN "New") ", " (RN "Load") "和" (RN "Store")
      "), 我们有策略" (Code "wp_alloc l as \"H\"") ", 它分配一个新鲜的引用" (Code "l") "并带有新的断言"
      (Code "H") ", " (Code "wp_load") ", 它执行一次加载, 以及" (Code "wp_store") ", 它执行一次存储.")
   (P (RI "案例研究: 链表") "我们回到" (Ref "sec-5") "的链表例子. 回忆一下拼接函数的定义:"
      (MB (&:= (App $x $y)
               (MatchL $x (Arm $None $y)
                       (Arm (Some $r)
                            (LetM (tup2 $a $x) (Deref $r)
                                  (Seq (Store $r (tup2 $a (App $x $y))) (Some $r)))))))
      "我们再次证明其正确性" -- "这次是在Iris中!")
   ((Lemma* #:id "e-85")
    (Ht (&sep (List $v $xs) (List $w $ys)) (App $v $w) $u (List $u (&++ $xs $ys))) ".")
   ((proof)
    "通过对于" $xs "进行归纳."
    (Abc
     (Li "令" (&= $xs $nil) ". 我们证明"
         (Ht (&sep (List $v $nil) (List $w $ys)) (App $v $w) $u (List $u (&++ $nil $ys)))
         ". 我们一步一步地在Iris中证明这个三元组 (如果最弱前条件的后条件没有改变, 只有代码改变, 我们就将其省略):"
         (Outline
          (G "上下文:" "目标:")
          (G- (&sep (List $v $nil) (List $w $ys)) (Wp (App $v $w) $u (List $u (&++ $nil $ys))))
          (G- (&sep (&= $v $None) (List $w $ys)) (App $v $w))
          (G- (List $w $ys) (App $None $w))
          (G- (List $w $ys)
              (MatchL $None (Arm $None $w)
                      (Arm (Some $r)
                           (LetM (tup2 $a $x) (Deref $r)
                                 (Seq (Store $r (tup2 $a (App $x $w))) (Some $r))))))
          (G- (List $w $ys) $w)
          (N "由" (List $w $ys) ", 我们可以推出我们的后条件" (List $w (&++ $nil $ys))
             ". {译注: 原文在上面的" $Some "分支中写作" (App $x $y) ", 应为笔误, 因为此时" $y "已被代换为" $w ".}")))
     (Li "令" (&= $xs (Cons $x $xr)) ". 我们证明"
         (Ht (&sep (List $v (Cons $x $xr)) (List $w $ys)) (App $v $w) $u
             (List $u (&++ (@ (Cons $x $xr)) $ys)))
         ". 我们一步一步地在Iris中证明这个三元组:"
         (let ((c (&sep (Pt $r (tup2 $x $n)) (List $n $xr) (List $w $ys))))
           (Outline
            (G "上下文:" "目标:")
            (G- (&sep (List $v (Cons $x $xr)) (List $w $ys))
                (Wp (App $v $w) $u (List $u (&++ (@ (Cons $x $xr)) $ys))))
            (G- (&sep (@ (∃ $r $n (&sep (&= $v (app $Some $r)) (Pt $r (tup2 $x $n)) (List $n $xr))))
                      (List $w $ys))
                (App $v $w))
            (G- c (App (app $Some $r) $w))
            (G- c (LetM (tup2 $x $n) (Deref $r) (Seq (Store $r (tup2 $x (App $n $w))) (Some $r))))
            (G- c (Seq (Store $r (tup2 $x (App $n $w))) (Some $r)))
            (N "根据对于" $xs "的归纳, 绑定" (App $n $w) ", 并框入" (Pt $r (tup2 $x $n)) ":")
            (G- (&sep (Pt $r (tup2 $x $n)) (List $u (&++ $xr $ys)))
                (Seq (Store $r (tup2 $x $u)) (Some $r)))
            (G- (&sep (Pt $r (tup2 $x $u)) (List $u (&++ $xr $ys))) (Some $r))
            (G- (List (Some $r) (Cons $x (@ (&++ $xr $ys)))) (Some $r))
            (N "由" (List (Some $r) (Cons $x (@ (&++ $xr $ys)))) ", 我们可以推出"
               (List (Some $r) (&++ (@ (Cons $x $xr)) $ys)) "."))))))
   ((Exercise* #:id "ex-78")
    "在Iris中验证其余的链表函数:"
    (Rules
     (Ht $True (Call (Rm "new")) $v (List $v $nil))
     (Ht (List $v $xs) (appl (Rm "cons") $x $v) $u (List $u (Cons $x $xs)))
     (Ht (List $v (Cons $x $xs)) (app (Rm "head") $v) $w (&= $w $x))
     (Ht (List $v (Cons $x $xs)) (app (Rm "tail") $v) $w (List $w $xs))
     (Ht (List $v $xs) (app (Rm "len") $v) $w (&sep (&= $w (Num (&abs $xs))) (List $v $xs)))))
   ((Exercise* #:id "ex-79")
    "我们可以写下一个针对链表的函数" (Rm "lookup") ", 其返回对列表中给定下标处链节的引用:"
    (MB (&:= (appl (Rm "lookup") $l $i)
             (MatchL $l (Arm $None $None)
                     (Arm (Some $l)
                          (If (&== $i $0:n) (Some $l)
                              (appl (Rm "lookup") (Proj $2 (Deref $l)) (&- $i $1:n)))))))
    "我们可以使用一种通常称为" (Em "魔杖编码") "的规约模式 (它常被用来给予对数据结构的各个部分的访问) 来给出一个规约 "
    "(针对下标在范围内的情况), 其允许对链表的该链节进行修改."
    (MB (Lines
         (cur0 (&sep (List $v $xs) (&< $i (&abs $xs))))
         (Ind 1 (appl (Rm "lookup") $v (Num $i)))
         (cur0 (Bind $w (∃ $ell $n
                           (&sep (&= $w (Some $ell)) (Pt $ell (tup2 (Look $xs $i) $n))
                                 (@ (∀ $u (&wand (Pt $ell (tup2 $u $n))
                                                 (List $v (Upd $xs $i $u)))))))))))
    "后条件给予了对函数所返回的位置" $ell "的所有权, 而且一旦再次放弃" $ell
    "的所有权, 对整个链表的所有权在逻辑上就可以得到恢复."
    (P "验证这个规约."))
   (H3. "不变量与持续性" #:id "sec-6.4")
   (P "回忆一下" $MUTBIT "的例子:"
      (MB (Defs
           (list $MUTBIT $:= (Rcd1 (&: $flip (&-> $One $One)) (&: $get (&-> $One $bool))))
           (list $MyMutBit $:= (split2 $let:k (&= $x (New $0:n))))
           (list $ $ (split2 $in:k (Rcd (: (&:= $flip (flip-body $x)) (Mo ","))
                                        (&:= $get (get-body $x)))))))
      "在" (Ref "sec-4") "中, 我们证明了" $MyMutBit "是语义上安全的 (即" (: $vDash (&: $MyMutBit $MUTBIT))
      "). 让我们试着在Iris中验证" $MyMutBit
      " (记录本质上只是带有命名投影的序对). 在Iris中, 我们不使用类型来规定函数, 而是通过证明一个Hoare三元组来验证" $MyMutBit ":"
      (MB (Ht $True $MyMutBit $v (MutBit $v))))
   (P "我们只需要确定一个谓词" $MutBit ". 直觉上, 为了与类型规约相匹配, 我们想要说类似这样的东西:"
      (MB (&:= (MutBit $v) (&sep (Ht $True (Fld $v $flip) $w $w=unit) (Ht $True (Fld $v $get) $w $w:B))))
      "对于" $flip "分量, 我们希望结果是单位值, 而对于" $get
      ", 我们希望得到某个布尔值. 类型没有规定任何输入, 所以我们为两者都选取前条件" $True ".")
   (P "规约" $MutBit "引出了两个问题: 首先, Hoare三元组被定义为蕴涵" (&vdash $P $WPV)
      ", 而它本身不是一个Iris命题. 所以, 如果我们将它们作为元层次的命题嵌入到我们的规约中, 我们就会失去关于当前程序状态的所有信息 (例如位置"
      $x "). 其次, 前条件没有使得位置" $x "可供" $flip "和" $get "使用. 我们如何才能在没有" $x
      "的所有权的情况下证明这两个三元组呢?")
   (P (RI "内化Hoare三元组") "让我们专注于第一个问题" -- "Hoare三元组不是Iris命题. 既然它们是使用蕴涵 (entailment) 定义的, 而且是某种类似于蕴涵式 (implication) 的东西, 我们可以试着将" (&:= $PV (&wand $P $WPV))
      "定义为一个Iris命题. 那么, 当我们证明" $PV "时, 我们就可以保留我们当前所拥有的全部所有权 (例如, 分配之后" $x
      "的所有权). 不幸的是, 按照这个定义, 对一个三元组" $PV "的所有权将意味着我们只能使用它一次! 所以, 就" $flip
      "而言, 我们只能进行一次翻转, 而对于任何后续的对" $flip "的调用, 我们都会遇到问题.")
   (P "我们真正想要的是Hoare三元组是可复制的:"
      (MB (&vdash $PV (&sep $PV $PV)))
      "那么, 就像Rocq命题一样, 每当我们想要使用Hoare三元组时, 我们总可以保留一个副本. 在Iris中, 我们将可以被复制的命题 (即"
      (&vdash $P (&sep $P $P)) ") 称为" (Em "持续的") ", 并且我们有一个模态" (Pers $P) ", 其" (Q "使得")
      "命题成为持续的:"
      (Rules
       (Rule "PersDup" (&vdash (Pers $P) (&sep (@ (Pers $P)) (@ (Pers $P)))))
       (Rule "PersElim" (&vdash (Pers $P) $P)))
      "因此, 我们将Hoare三元组定义为" (&:= $PV (Pers (@ (&wand $P $WPV)))) ".")
   (P (RI "证明持续命题") "给定Hoare三元组的这一可复制的定义, 一个新的问题出现了: 我们如何" (Em "证明") "一个持续命题"
      (Pers $P) "? 到目前为止我们所见过的两条规则允许我们消去" (Pers $P) ", 但还没有规则允许我们引入"
      (Pers $P) ". 为此, 我们使用以下与持续命题打交道的规则:"
      (Rules
       (Rule "PersMono" (&vdash $P $Q) (&vdash (Pers $P) (Pers $Q)))
       (Rule "PersPure" (&vdash $phi (Pers $phi)))
       (Rule "PersAndSep" (&vdash (&conj (@ (Pers $P)) $Q) (&sep (@ (Pers $P)) $Q)))
       (Rule "PersIdemp" (&vdash (Pers $P) (Pers (Pers $P))))
       (Rule "PersAll" (&vdash (All (Pers (PP $x))) (Pers (All (PP $x)))))
       (Rule "PersExists" (&vdash (Pers (Ex (PP $x))) (Ex (Pers (PP $x)))))))
   (P "在IPM中, 持续命题扮演着特殊的角色: 它们有自己的上下文. 也就是说, 因为持续命题是可复制的, "
      "所以在使用它们时不必放弃它们. 因此, 它们驻留在自己的上下文中. 例如, 如果我们以此开始一个证明:"
      (CodeB "Lemma double_int f :
    {True} f () {v, ∃ z: Z, v = #z } ⊢ {True} f () + f () {v, ∃ z: Z, v = #z }
Proof.
    iIntros \"#Hf\".")
      "那么得到的证明状态是:"
      (CodeB "f: val
-------------------------
\"Hf\": {True} f () {v, ∃ z: Z, v = #z }
-------------------------□
-------------------------*
{True} f () + f () {v, ∃ z: Z, v = #z }")
      (Code "#") "将假设移入" (Em "持续上下文") ", 它就在空间上下文的上方. 持续上下文中的所有命题都必须位于一个"
      $pers "之下. 然后, 我们可以用策略" (Code "iModIntro") "去掉我们的目标中 (隐藏在Hoare三元组的定义背后) 的"
      $pers ", 于是剩下要证明"
      (CodeB "True -* WP f () {v, ∃ z: Z, v = #z }")
      "注意当我们去掉目标中的" $pers "时, 证明模式会隐式地应用" (RN "PersMono") ". " (RN "PersMono")
      "要求我们想要带走的所有假设都位于一个" $pers "之下, 所以我们可以保留持续上下文, 但会失去空间上下文.")
   ((Exercise* #:id "ex-80")
    "规则" (RN "PersDup") "可以由更一般 (且更不直觉) 的规则" (RN "PersAndSep") "推导出来. 在不使用IPM的情况下, 从"
    (RN "PersAndSep") "推导出" (RN "PersDup") ".")
   ((Exercise* #:id "ex-81")
    "给定定义为Iris命题的Hoare三元组" (&:= $PV (Pers (@ (&wand $P $WPV)))) ", 假设我们定义"
    (&:= (_ $PV $ext) (@ (Vd $PV))) ". 针对" (_ $PV $ext) "重新证明我们迄今为止讨论过的所有Hoare规则.")
   (P (RI "不变量") "既然我们已经内化了Hoare三元组, 那么让我们回到" $MyMutBit "的验证. 在分配引用" $x
      "之后, 我们必须证明:"
      (MB (&vdash (Pt $x $0:n)
                  (&sep (Ht $True (Fld $bit $flip) $w $w=unit) (Ht $True (Fld $bit $get) $w $w:B))))
      "其中" (&= $bit (bits $x)) ".")
   (P "我们该如何决定将" (Pt $x $0:n) "的所有权给予" $flip "还是" $get
      "呢? 此外, 如果我们选定了一边, 那么我们随后必须证明一个持续命题, 但是命题" (Pt $x $0:n)
      "不是持续的, 所以我们无法保留它!")
   (P "这就是不变量" (Inv $P $N:ns) "登场的地方. 有了不变量, 我们就可以使" $x
      "的所有权成为可复制的. 我们 (为了保持逻辑的可靠性) 必须付出的代价是, 我们必须就如何使用" $x "约定一个"
      (Q "协议") ". 具体来说, 在" $MyMutBit "的情况下, 我们知道" $x "总会是" $0 "或者" $1
      ". 这就是我们选取作为不变量的东西:"
      (MB (&:= (_ $I $MyMutBit) (Inv (∃ (&in $n $01) (Pt $x $n:n)) $N:ns)) ".")
      "{译注: 原文在下文中将这个不变量写作" $I_MutBit ".} 为了理解不变量如何运作以及它们为何在这里帮助了我们, 我们考虑它们的规则:"
      (Rules
       (Rule "InvPers" (&vdash (Inv $F $N:ns) (Pers (Inv $F $N:ns))))
       (Rule "InvAlloc" (&vdash (&sep $P (Inv $F $N:ns)) (WpE $E:mask $e $v (QQ $v)))
             (&vdash (&sep $P $F) (WpE $E:mask $e $v (QQ $v))))
       (Rule "InvOpen" (&vdash (&sep $P $F) (WpE $E-N $e $v (&sep $F (QQ $v))))
             (&sube $N:ns $E:mask)
             (&vdash (&sep $P (Inv $F $N:ns)) (WpE $E:mask $e $v (QQ $v)))))
      "规则" (RN "InvPers") "是说不变量是持续的, 因此我们可以复制它们, 并将它们与我们的证明的各个独立部分共享. "
      "我们可以放入不变量的命题来自" (Em "状态命题") "这一受限的片段:"
      (MB (Gram (list "状态命题" (&cm $F $G)
                      (Alt $phi (Pt $ell $v) (Ex (app $F $x)) (All (app $F $x)) (&disj $F $G) (&sep $F $G)))))
      "最重要的是, 状态命题既不能包含不变量本身, 也不能包含最弱前条件. (我们将在" (Ref "sec-6.5")
      "中看到一个加强的版本, 称为非直谓不变量.)")
   (P "规则" (RN "InvAlloc") "是说, 如果我们愿意放弃" $F "的所有权, 那么我们可以分配不变量" $F
      ". 此后, 我们可以通过共享不变量" (Inv $F $N:ns) "来自由地共享" $F "的所有权.")
   (P "规则" (RN "InvOpen") "是最有趣的规则. 它是说, 如果我们拥有不变量" (Inv $F $N:ns)
      ", 那么我们就可以获得对" $F "的访问权. 作为交换, 我们必须在我们的后条件中再次证明" $F
      ". 其原因在于, 其他的程序部分可能依赖于不变量在它们被执行时为真. 例如, " $flip "和" $get
      "都将依赖于不变量" $I_MutBit ", 因此它们必须确保在它们执行之后该不变量再次成立.")
   (P "规则" (RN "InvOpen") "还展示了一点额外的簿记: 我们不可以多次打开同一个不变量. 例如, 如果我们有不变量" $MutBit
      ", 那么将其打开两次将会是致命的: 我们可以使用" (RN "PointstoSep")
      "来证明任何东西. 为了确保我们不会多次打开同一个不变量, 不变量" (Inv $F $N:ns)
      "有一个与之关联的所谓的命名空间" $N:ns ", 而最弱前条件有掩码" $E:mask
      ". 每当我们打开一个不变量时, 我们必须通过证明命名空间" $N:ns
      "仍然包含在掩码中来确保它尚未被打开. 随后, 该命名空间就从掩码中被移除, 直到不变量再次关闭 (即在后条件中). "
      "如果我们在一个最弱前条件中省略掩码 (就像我们在上面所做的那样), 我们指的就是完全掩码" $top:m
      ". 到目前为止我们所见过的最弱前条件的所有规则对于任意的掩码都成立.")
   (P "那么, 让我们回到" $MyMutBit "的证明:")
   ((Lemma* #:id "e-86")
    (MB (Ht $True $MyMutBit $v (MutBit $v)) "."))
   ((proof)
    (Outline
     (G "上下文:" "目标:")
     (G- "" (Wp $MyMutBit $v (MutBit $v)))
     (G- "" (Lines (LetIn $x (New $0:n)) (bits $x)))
     (G- (Pt $ell $0:n) (bits $ell))
     (G- (Pt01 $ell) (bits $ell))
     (N "我们将" (Pt01 $ell) "分配为一个不变量.")
     (G- $I_MutBit (bits $ell))
     (N "令" (&:= $bit (bits $ell)) ".")
     (G $I_MutBit (MutBit $bit))
     (Sub (Span "情形" $flip ".")
          (G- $I_MutBit (Wp (Fld $bit $flip) $w $w=unit))
          (G- $I_MutBit (Store $ell (&- $1:n (Deref $ell))))
          (N "我们打开不变量" $I_MutBit ".")
          (G- $nctx (WpE $T-N (Store $ell (&- $1:n (Deref $ell))) $w (exm $w=unit)))
          (G- $nctx (Store $ell (&- $1:n $n:n)))
          (G- $nctx (Store $ell (Num (&- $1 $n))))
          (G- (&sep (&in $n $01) (Pt $ell (Num (&- $1 $n)))) $unit)
          (N "因为" (&disj (&= $n $0) (&= $n $1)) ", 所以我们有"
             (&disj (&= (&- $1 $n) $0) (&= (&- $1 $n) $1)) ". 因此, "
             (∃ (&in $m $01) (Pt $ell $m:n)) "."))
     (Sub (Span "情形" $get ".")
          (G- $I_MutBit (Wp (Fld $bit $get) $w $w:B))
          (G- $I_MutBit (&> (Deref $ell) $0))
          (N "我们打开不变量" $I_MutBit ".")
          (G- $nctx (WpE $T-N (&> (Deref $ell) $0) $w (exm $w:B)))
          (G- $nctx (&> $n:n $0))
          (G- (&sep $nctx (&in $b $B)) $b)
          (N "后条件对于" $b "成立."))))
   ((Exercise* #:id "ex-82")
    (B "[抽象整数] ") "我们定义一个将整数表示为两个非负数的ADT:"
    (MB (Defs
         (list (app (Rm "MyInt") $z) $:=
               (split2 $let:k (&= $x (New (If (&< $0:n $z) (tup2 $0:n $z) (tup2 (&- $z) $0:n))))))
         (list $ $
               (split2 $in:k
                       (Rcd (: (&:= $get
                                    (Lam $y (Let $z (Deref $x)
                                                 (Seq (Assert (&<= $0:n (Proj $1 $z)))
                                                      (Assert (&<= $0:n (Proj $2 $z)))
                                                      (&- (Proj $2 $z) (Proj $1 $z))))))
                               (Mo ","))
                            (&:= $flip
                                 (Lam $y (Let $z (Deref $x)
                                              (Store $x (tup2 (Proj $2 $z) (Proj $1 $z)))))))))))
    "{译注: 原文中" $flip "的函数体写作" (Store $z (tup2 (Proj $2 $z) (Proj $1 $z)))
    ", 应为笔误, 因为" $z "是一个序对而非位置.} "
    (P "证明以下规约:"
       (MB (Ht $True (app (Rm "MyInt") $z:n) $v (app (Rm "FlipInt") $v)))
       "其中"
       (MB (&:= (app (Rm "FlipInt") $v)
                (&sep (Ht $True (Fld $v $get) $w (∃ $z (&= $w $z:n)))
                      (Ht $True (Fld $v $flip) $w $w=unit)))
           ".")))
   (H3. "步索引" #:id "sec-6.5")
   (P "到目前为止, 我们讨论过的所有例子都是终止的. 但是, 如果我们想要验证一个可能不终止的程序 (例如一个参数化的函数, "
      "一个可能发散的循环, 或者" (Ref "sec-3") "中的" $Z "组合子), 又该如何呢? 现在我们要讨论" (Em "步索引") "如何能够帮助我们" --
      "就像对" $Z "组合子那样" -- "证明可能发散的程序的性质.")
   (P "具体起见, 我们将专注于一个特定的例子: 为我们内置的递归函数" $fixe
      "推导一条递归规则. 我们已经有了" (RN "PureStep") "这条规则来执行我们的递归函数的单个步骤. 然而, 如果我们对"
      (Ap $fixe:p $v) "使用那条规则, 那么我们不会得到关于" $f "在" $e
      "中的递归出现的任何假设. 不过, 在像Iris这样的" (Em "部分正确性逻辑") "中, 我们不证明终止性 {原注: 取而代之的是, "
      "我们只证明程序不会卡住, 以及" (Em "如果它终止") ", 那么后条件成立}, 所以我们可以假设对于任何递归调用规约都已经为真:"
      (Rules
       (Rule "Rec" (&vdash (&sep (PP $v) $allu) $WpBody) (&vdash (PP $v) $WpFixv))))
   (P (RI "逻辑步索引") "在" (Ref "sec-3") "中, 我们已经遇到过步索引, 它是一种定义逻辑关系的技术, 也是一种为关系中的程序给出循环证明的方式. "
      "现在我们将讨论步索引的" (Em "逻辑") "版本, 其中所有对步索引的操纵都隐藏在一个模态背后, 即" (Em "later模态")
      (Later $P) ". 正如我们将在后续各节中看到的, 我们的命题的模型是步索引的, 也就是说它们被建模为自然数上的谓词, 而later模态确保步索引减小."
      (Rules
       (Rule "LaterIntro" (&vdash $P (Later $P)))
       (Rule "LaterMono" (&vdash $P $Q) (&vdash (Later $P) (Later $Q)))
       (Rule "Loeb" (&vdash (Later $P) $P) (Vd $P))
       (Rule "LaterSep" (LTR (Later (@ (&sep $P $Q))) (&sep (Later $P) (Later $Q))))
       (Rule "LaterExists" (: $X (Mtext "&nbsp;非空"))
             (LTR (Later (@ (Ex (PP $x)))) (Ex (Later (PP $x)))))
       (Rule "LaterAll" (LTR (Later (@ (All (PP $x)))) (All (Later (PP $x)))))
       (Rule "LaterPers" (LTR (Later (Pers $P)) (Pers (Later $P))))
       (Rule "LaterPureStep" (&->pure $e $e^)
             (&vdash (Later (Wp $e^ $v (PP $v))) (Wp $e $v (PP $v))))
       (Rule "LaterNew" (&vdash (Later (@ (∀ $ell (&wand (Pt $ell $v) (QQ $ell)))))
                                (Wp (app $new:k $v) $w (QQ $w))))
       (Rule "LaterLoad" (&vdash (&sep (Pt $ell $v) (Later (@ (&wand (Pt $ell $v) (QQ $v)))))
                                 (Wp (Deref $ell) $w (QQ $w))))
       (Rule "LaterStore" (&vdash (&sep (Pt $ell $v) (Later (@ (&wand (Pt $ell $w) (Call $Q)))))
                                  (Wp (Store $ell $w) $w (QQ $w)))))
      "引入规则" (RN "LaterIntro") "对应于" (Em "向下封闭性") -- "我们总可以减小我们的假设的步索引, 而不会出任何问题. 单调性规则"
      (RN "LaterMono") "迫使我们在想要减小我们的假设中的步索引时总是减小目标中的步索引" --
      "它确保我们的假设中的步索引与目标中的步索引相匹配. 归纳规则" (RN "Loeb") "对应于Löb归纳. 它是说, 如果我们想要证明" $P
      ", 那么我们可以假设" $P "已经在" (Em "稍后") "成立 (即对于更小的步索引, 也就是在我们走了若干步之后).")
   (P "规则" (RN "LaterPureStep") ", " (RN "LaterNew") ", " (RN "LaterLoad") "和" (RN "LaterStore")
      "都执行程序的一个步骤. 对于步索引的逻辑关系, 执行一个步骤会减小步索引. 对于逻辑步索引, 执行一个步骤允许我们在我们的目标前面添加一个later "
      "(如果我们考虑传递地应用这些规则的话). 因此, 我们可以从我们的假设中消去later. 本质上, 我们在各处减小了步索引.")
   ((Exercise* #:id "ex-83")
    "我们已有的程序执行规则严格弱于涉及later的新规则. 从新规则推导出" (RN "PureStep") ", " (RN "New") ", "
    (RN "Load") "和" (RN "Store") ".")
   ((Exercise* #:id "ex-84")
    "证明以下交换规则:"
    (Rules
     (Rule "LaterAnd" (LTR (Later (@ (&conj $P $Q))) (&conj (Later $P) (Later $Q))))
     (Rule "LaterOr" (LTR (Later (@ (&disj $P $Q))) (&disj (Later $P) (Later $Q)))))
    (B "提示:") " 析取可以表示为存在量化, 而合取可以表示为全称量化.")
   (P (RI "递归函数与递归定义") "让我们回到我们在开头打算证明的递归规则. 现在我们已经具备了证明该规则所需的一切.")
   ((Lemma* #:id "e-87")
    (Rules
     (Rule "Rec" (∀ $v (&vdash (&sep (PP $v) $allu) $WpBody)) (&vdash (PP $v) $WpFixv))))
   ((proof)
    "只需证明" (Vd (∀ $v (HtFix $v))) "."
    (Outline
     (G "上下文:" "目标:")
     (G- "" (∀ $v (HtFix $v)))
     (N "根据" (RN "Loeb") "归纳:")
     (G- (Later $allu) (∀ $v (HtFix $v)))
     (N "我们引入" $pers "和前条件.")
     (G- (&sep (PP $v) (Later $allu)) $WpFixv)
     (N "根据" (RN "LaterIntro") "和" (RN "LaterSep") ".")
     (G- (Later (@ (&sep (PP $v) $allu))) $WpFixv)
     (N "使用" (RN "LaterPureStep") ".")
     (G- (Later (@ (&sep (PP $v) $allu))) (Later $WpBody))
     (N "根据" (RN "LaterMono") ".")
     (G (&sep (PP $v) $allu) $WpBody)
     (N "由我们的假设得出.")))
   (P "逻辑步索引中的Löb归纳" -- "与显式步索引的模型类似" -- "对应于步索引上的强归纳. 而且, 正如我们在显式步索引的模型中 (额外地) 可以在步索引上递归地引入定义, "
      "我们也可以在逻辑步索引中引入递归定义. 为此, 我们使用Iris的不动点组合子" (Mu $x $P)
      ". 例如, 我们可以将一个表达式具有无限的纯执行定义为谓词:"
      (MB (&:= $inf (Mu $inf (Lam $e (∃ $e^ (&sep (&->pure $e $e^) (Later (Ap $inf $e^))))))))
      "一个递归定义" (Mu $x $P) "是良形式的, 如果" $x "的所有出现都由一个later模态守卫 (就像" $inf "的情况一样).")
   (P "我们可以通过验证" (app $inf $Omega:n) "来说服自己" $inf "的定义是合理的: 证明是通过Löb归纳进行的.")
   ((Exercise* #:id "ex-85")
    "证明" (&vdash (app $inf $e) (WpF $e)) ".")
   (P (RI "IPM中的步索引") "在Iris证明模式中, 我们不必手工完成以上所有的证明步骤. 取而代之的是, 我们可以按以下方式与步索引打交道:"
      (Abc
       (Li "如果我们的某些假设由later守卫, 那么当我们拆解假设时, 策略" (Code "iDestruct")
           "会自动应用later模态的交换性质 (例如" (RN "LaterSep") ", " (RN "LaterOr") "和" (RN "LaterExists") ").")
       (Li "如果我们的目标位于一个later之下, 那么策略" (Code "iNext")
           "会引入该later, 并从Iris上下文中的所有假设剥离一个later. 严格来说, 它会以一种非常规的方式来做到这一点: "
           "与以上不动点组合子的证明类似, 它会在当前没有被later守卫的所有假设前面添加一个later (使用" (RN "LaterIntro")
           "). 随后, 它 (隐式地) 将later移动到作为空间上下文的分离合取的最外面. 最后, 它使用单调性 (即" (RN "LaterMono")
           ") 去掉环绕着空间上下文的later以及目标中的later.")
       (Li "Löb归纳可以通过策略" (Code "iLöb as \"IH\"") "来使用, 它会使当前目标可作为由later守卫的" (Code "IH")
           "来使用. IPM会自动将空间上下文中的所有命题移回目标, 使得 (一个变体的) " (RN "Loeb") "规则变得可应用.")))
   ((Exercise* #:id "ex-86")
    "为" $Z "组合子证明同样的规约. 回忆一下: 对于一个固定的表达式" $e ", " $Z "组合子定义为"
    (MB (Defs
         (list $Z $:= (Lam $x (Ap $g $g $x)))
         (list $g $:= (Lam $r (Let $f (Lam $x (Ap $r $r $x)) (Lam $x $e))))))
    "形式化地, 证明:"
    (Rules
     (Rule #f
           (∀ $v (&vdash (&sep (PP $v) (∀ $u (Ht (PP $u) (Ap $Z $u) $w (QQ $u $w))))
                         (Wp (Subst $e $Z $f $v $x) $w (QQ $v $w))))
           (&vdash (PP $v) (Wp (Ap $Z $v) $w (QQ $v $w))))))
   (P (RI "高阶状态") "让我们回到" (Ref "sec-4") "中的那个具有挑战性的例子, " (Em "Landin之结") " " (Cites 8)
      ", 它代表了一种使用状态来编码递归的可靠方式, 但是由于使用了高阶状态, 它不在我们的步索引逻辑关系之中:"
      (MB (Defs
           (list $knot $:= (: $lambda $f $. (Ind 0.2 (LetIn $x (New (Lam $x $0:n))))))
           (list $ $ (Ind 1.6 (LetIn $g (Lam $z (Ap $f (@ (Lam $y (Ap (@ (Deref $x)) $y))) $z)))))
           (list $ $ (Ind 1.6 (Seq (Store $x $g) $g)))))
      "使用Iris, 我们可以验证Landin之结. 我们将" $knot "的完整验证留给读者 (见" (Ref "ex-87")
      "), 而在下文中专注于一个简化的变体, 即一个具有类似结构的, 使用高阶状态来发散的程序:"
      (MB (Defs
           (list $diverge $:= (LetIn $d (New (@ (Lam $x $x)))))
           (list $ $ (: (Store $d (Lam $x (Ap (@ (Deref $d)) $x))) (Mo ";")))
           (list $ $ (: (@ (Deref $d)) $unit)))))
   ((Lemma* #:id "e-88") (MB (Ht $True $diverge $_ $False) "."))
   ((proof)
    (Outline
     (G "上下文:" "目标:")
     (G- "" (WpF $diverge))
     (N "我们将" $d "分配为某个位置" $ell ".")
     (G- (Pt $ell (Lam $x $x)) (WpF (Seq (Store $ell (@ (Lam $x (Ap (@ (Deref $ell)) $x)))) $dl)))
     (N "我们执行存储. 令" (&:= $g (Lam $x (Ap (@ (Deref $ell)) $x))) ".")
     (G- (Pt $ell $g) (WpF $dl))
     (N "根据Löb.")
     (G- (&sep (Later (@ $wandF)) (Pt $ell $g)) (WpF $dl))
     (N "在解引用" $ell "之后.")
     (G- (&sep (@ $wandF) (Pt $ell $g)) (WpF (Ap $g $unit)))
     (N "将" $g "执行一步.")
     (G (&sep (@ $wandF) (Pt $ell $g)) (WpF $dl))))
   ((Exercise* #:id "ex-87")
    "我们用" (&: $f $P->Q) "来记" (∀ $v (Ht (PP $v) (Ap $f $v) $w (QQ $w)))
    ". 在Iris中通过证明以下内容来验证Landin之结:"
    (Rules
     (Rule #f (∀ $f (Ht (&: $f $P->Q) (Ap $t $f) $g (&: $g $P->Q)))
           (Ht $True (Ap $knot $t) $g (&: $g $P->Q))))
    "注意前提可以改写为"
    (&: $t (&-> (@ (Lam $f (&: $f $P->Q))) (@ (Lam $g (&: $g $P->Q))))) ".")
   (P (RI "非直谓不变量") "现在让我们转向步索引的另一个长处: " (Em "非直谓不变量")
      ". 为了给出非直谓不变量的动机, 我们考虑一个例子, 即缓存惰性整数.")
   ((Example* #:id "e-89")
    (B "[惰性整数] ") "惰性整数是一个延迟的计算 (即一个函数" (&: $f (&-> $One $int))
    "), 它只有在被执行时才计算实际的整数. 例如, 以下是惰性整数上的一个加法函数:"
    (MB (&:= (appl (Rm "add") $f $g) (Lam $_ (&+ (Call $f) (Call $g)))))
    (P "惰性整数的想法是, 产生整数的计算可能是耗时的或者冗余的 (即其结果并不需要), 因此我们不急切地对其求值. "
       "取而代之的是, 我们用函数来屏蔽计算. 相应地, 我们定义:"
       (MB (&:= (Lazy $f $n) (Wp (Call $f) $w (&= $w $n:n))) ".")
       "在这个定义中, 我们使用最弱前条件而非Hoare三元组, 因为我们的惰性整数不应该是可复制的. 也就是说, 如果我们通过多次执行" $f
       "来一遍又一遍地重新计算同样的结果, 那么通过延迟执行来提高效率的想法就落空了. 当然, 可能存在我们想要多次使用同一个惰性整数的情形.")
    (P "对于这些情形, 我们引入一个额外的函数来缓存惰性整数. 因为我们希望得到的惰性整数是可复制的, 所以" $cache
       "函数的规约应该是:"
       (MB (Ht (Lazy $f $n) (app $cache $f) $h $hLazy) "."))
    (P "为了定义" $cache ", 我们使用一个指向具有三种元素的数据类型的引用: (1) 最初, 我们处于状态" (Unused $f)
       ", 其表明我们尚未执行函数" $f ", (2) 当我们正在执行" $f "时, 我们处于状态" $pending
       ", 以及 (3) 最后, 在执行之后, 我们将缓存的结果存储为" (Result $y) ". (数据类型构造子" (Unused $f) ", "
       $pending "和" (Result $y) "可以使用原始的注入" (_ $inj:k $i) "来编码.)"
       (MB (Defs
            (list (app $cache $f) $:= (Let $c (app $new:k (Unused $f)) $body))
            (list $body $:= (: $lambda $_ $. (Ind 0.2 (LetIn $r $ret))))
            (list $ $ (Ind 1.6 (MatchL $r $inj1arm $inj2arm)))
            (list $ret $:= (split2 $match:k (Deref $c) $with:k))
            (list $ $ (Arm (Unused $f) (Seq (Store $c $pending) (Inj1 $f))))
            (list $ $ (Arm (Result $y) (Inj2 $y)))
            (list $ $ (Arm $pending (Call $diverge)))
            (list $ $ $end:k))))
    (P "在" $f "的执行期间, 缓存引用" $c "的状态是" $pending ". 如果在" $pending "状态期间再次调用" $body
       ", 那么执行将会发散. 在缓存正在进行时调用惰性整数是非法的."))
   (P "让我们试着验证" $cache " (验证" (Rm "add") "是直接的). 在分配引用" $c "之后, 我们到达以下的证明状态:"
      (MB (&vdash (&sep (Pt $c (Unused $f)) (Lazy $f $n)) (Wp $body $h $hLazy))))
   (P "现在我们卡住了! 我们需要证明" $body "是一个持续的惰性整数, 但我们有非持续的资源: " (Pt $c (Unused $f)) "和"
      (Lazy $f $n) ". 我们知道我们可以将" (Pt $c (Unused $f)) "放入一个不变量, 但是" (Lazy $f $n)
      "呢? 它并不对应于一个状态命题" $F ". 在这里, " (Em "非直谓不变量") "前来救援!")
   (P "非直谓不变量允许我们将" (Em "任意的") "命题" $R "放入不变量:"
      (Rules
       (Rule "InvPers" (&vdash (Inv $R $N:ns) (Pers (Inv $R $N:ns))))
       (Rule "InvAlloc" (&vdash (&sep $P (Inv $R $N:ns)) (WpE $E:mask $e $v (QQ $v)))
             (&vdash (&sep $P $R) (WpE $E:mask $e $v (QQ $v))))
       (Rule "InvOpen" (&vdash (&sep $P (Later $R)) (WpE $E-N $e $v (&sep (Later $R) (QQ $v))))
             (&sube $N:ns $E:mask)
             (&vdash (&sep $P (Inv $R $N:ns)) (WpE $E:mask $e $v (QQ $v)))))
      "我们必须为这一额外的表达力付出的代价是, 命题" $R "由一个later模态守卫" -- "我们不能直接访问它.")
   (P "later模态之所以出现, 其原因在于步索引: 不变量的直觉模型是循环的, 而步索引可以用来将其分层. "
      "我们稍后将更详细地讨论这一点. 目前, 只需知道Iris的命题的模型大致看起来如下:"
      (let ((iProp (Sf "iProp")) (Inv: (Sf "Inv")))
        (MB (split16 (&= iProp (&-> Inv: (Sf "Heap") (Sf "Prop")))
                     (&= Inv: (&fin $NN iProp)))))
      "Iris命题是不变量和程序堆上的谓词. 而不变量则是Iris命题的有限映射. 显然, 这个定义是递归的: 为了定义Iris命题, "
      "我们在不变量的定义中需要Iris命题. 不幸的是, 这个定义不仅是递归的, 而且还具有一个负出现. 本质上, 我们将"
      (Sf "iProp") "定义为" (Sf "iProp") "上的谓词, 而这在集合论或类型论中没有解. 因此, 为了使这个定义有意义, 在幕后, "
      "步索引被用来定义" (Sf "iProp") ", 这类似于我们之前使用步索引来将循环定义分层的方式.")
   (P "事实上, 我们之前所见的状态不变量只是一般的非直谓不变量的一个特例: 状态命题属于所谓的" (Em "永恒的")
      "Iris命题这一类. 如果一个命题" $P "是永恒的, 那么我们在证明一个最弱前条件时可以直接消去它前面的later模态. 因此, 对于永恒命题, "
      "旧的不变量打开规则可以由新的规则推导出来! 具体来说, 永恒命题满足以下规则:"
      (Rules
       (Rule "TimelessPure" (Tl $phi))
       (Rule "TimelessPers" (Tl $P) (Tl (Pers $P)))
       (Rule "TimelessSep" (Tl $P) (Tl $Q) (Tl (&sep $P $Q)))
       (Rule "TimelessWand" (Tl $Q) (Tl (&wand $P $Q)))
       (Rule "TimelessOr" (Tl $P) (Tl $Q) (Tl (&disj $P $Q)))
       (Rule "TimelessAnd" (Tl $P) (Tl $Q) (Tl (&conj $P $Q)))
       (Rule "TimelessAll" (∀ $x (Tl (PP $x))) (Tl (∀ $x (PP $x))))
       (Rule "TimelessExists" (∀ $x (Tl (PP $x))) (Tl (∃ $x (PP $x))))
       (Rule "TimelessPointsto" (Tl (Pt $ell $v)))
       (Rule "TimelessStrip" (Tl $P) (&vdash (&sep $P $Q) (WpE $E:mask $e $v (app $R $v)))
             (&vdash (&sep (@ (Later $P)) $Q) (WpE $E:mask $e $v (app $R $v)))))
      "{译注: 原文中" (RN "TimelessAll") "和" (RN "TimelessExists") "的结论写作" (Tl (∀ $x $P)) "和" (Tl (∃ $x $P)) ", 漏掉了" $P "的参数" $x ".} "
      "注意即便" $P "是永恒的, " (Later $P) "一般而言也不是永恒的. 因此, 当一个永恒命题之上有多个later时, 不能使用"
      (RN "TimelessStrip") "来剥离later.")
   ((Exercise* #:id "ex-88")
    "假定不变量的内容是永恒的, 从带有later的新的不变量打开规则推导出不带later的不变量打开规则.")
   ((Lemma* #:id "e-90") (MB (Ht (Lazy $f $n) (app $cache $f) $h $hLazy) "."))
   ((proof)
    "我们将证明分解为两步: (1) 证明" $retrieve "的一个规约, 以及 (2) 证明" $cache "的规约. 在证明过程中, 我们将建立一个不变量"
    $Inv_c ", 而" $retrieve "将作用于打开的不变量. 对于不变量 (的内容) " $I_c:n ", 我们编码" $c "可以处于的三种不同状态:"
    (MB (&:= $I_c:n (&disj (@ (&sep (Pt $c (Unused $f)) (Lazy $f $n))) (Pt $c $pending) (Pt $c (Result $n:n)))) ".")
    (P "让我们从" $retrieve "开始. 对于" $retrieve ", 我们对于任意的位置" $c "证明, 如果我们在执行之前拥有" $I_c:n
       " (并且不变量" $N:ns "当前是打开的), 那么此后" $I_c:n "再次成立, 并且我们或者得到了" $f ", 或者得到了结果" $n ":"
       (MB (&vdash (Later $I_c:n) (WpE $T-N $ret $w (&sep $I_c:n (@ $res)))) "."))
    (let ((goal (lambda (x)
                  (&sep $I_c:n (@ (&disj (&sep (&= x (Inj1 $f)) (Lazy $f $n)) (&= x (Inj2 $n:n))))))))
      (Outline
       (G "上下文:" "目标:")
       (G- (Later $I_c:n) (WpE $T-N $ret $w (goal $w)))
       (G- (Lines (&sep (Pt $c (Unused $f)) (Lazy $f $n))
                  (: $disj (Pt $c $pending))
                  (: $disj (Pt $c (Result $n:n))))
           (MatchL (Deref $c)
                   (Arm (Unused $f) (Seq (Store $c $pending) (Inj1 $f)))
                   (Arm (Result $y) (Inj2 $y))
                   (Arm $pending (Call $diverge))))
       (Sub (Span "情形" (Result $n:n) ".")
            (G- (Pt $c (Result $n:n)) (Inj2 $n:n))
            (G (Pt $c (Result $n:n)) (goal (Inj2 $n:n)))
            (N "通过选取" $I_c:n "中的" (Result $n:n) "情形完成. {译注: 原文此处写作" (Result $n) ", 漏掉了上划线.}"))
       (Sub (Span "情形" (Unused $f) ".")
            (G- (&sep (Pt $c (Unused $f)) (Lazy $f $n)) (Seq (Store $c $pending) (Inj1 $f)))
            (G (&sep (Pt $c $pending) (Lazy $f $n)) (goal (Inj1 $f)))
            (N "通过选取" $pending "情形完成."))
       (Sub (Span "情形" $pending ".")
            (G (Pt $c $pending) (Call $diverge))
            (N "通过Löb归纳完成."))))
    (P "给定" $retrieve "的规约, 现在让我们转向更有趣的部分: " $cache "自身的规约的证明.")
    (let ((letr (lambda (e) (Let $r e $M_r:n))))
      (Outline
       (G "上下文:" "目标:")
       (G- (Lazy $f $n) (Wp (app $cache $f) $h $hLazy))
       (G- (&sep (Lazy $f $n) (Pt $c (Unused $f))) (Wp $body $h $hLazy))
       (N "我们分配不变量" $I_c:n ".")
       (G- $Inv_c (Wp $body $h $hLazy))
       (N "令" (&:= $t (Lam $_ (letr $ret))) "以及"
          (MB (&:= $M_r:n (MatchL $r $inj1arm $inj2arm))))
       (G- $Inv_c (Wp $t $v (Pers (Lazy $v $n))))
       (G- $Inv_c (Pers (Lazy $t $n)))
       (G- $Inv_c (Lazy $t $n))
       (G- $Inv_c (Wp (letr $ret) $v $vn))
       (G- $Inv_c (Wp $ret $w (Wp (letr $w) $v $vn)))
       (G- (&sep $Inv_c (Later $I_c:n))
           (WpE $T-N $ret $w (&sep (Later $I_c:n) (Wp (letr $w) $v $vn))))
       (N "通过应用我们关于" $retrieve "的规约.")
       (G- (&sep $Inv_c $I_c:n (@ $res)) (&sep (Later $I_c:n) (Wp (letr $w) $v $vn)))
       (N "通过消去" $I_c:n ".")
       (G (&sep $Inv_c (@ $res)) (Wp (letr $w) $v $vn))
       (Sub (Span "情形" (&= $w (Inj2 $n:n)) ".")
            (G $Inv_c (Wp $n:n $v $vn)))
       (Sub (Span "情形" (&= $w (Inj1 $f)) ".")
            (G- (&sep $Inv_c (Lazy $f $n)) (Let $y (Call $f) (Seq (Store $c (Result $y)) $y)))
            (N "通过绑定" (Call $f) "并使用" (Lazy $f $n) ".")
            (G- $Inv_c (Let $y $n:n (Seq (Store $c (Result $y)) $y)))
            (G- $Inv_c (Seq (Store $c (Result $n:n)) $n:n))
            (N "在更新不变量之后.")
            (G "" (Wp $n:n $v $vn))))))
   (P "在这个证明中, 我们使用了一种常见的模式来处理我们在打开不变量时所得到的later: 为了提取出我们在打开不变量之后立即 "
      "(即在采取另一步以剥离later之前) 就需要的永恒成分 (例如" (Pt $ell $v) "), 我们首先应用later交换规则 (例如"
      (RN "LaterSep") ", " (RN "LaterOr") "和" (RN "LaterExists")
      ") 将later向下交换, 使其直接位于我们需要访问的永恒部分之前. 然后, 我们使用永恒性来移除later. 在拆解一个假设时, "
      "IPM会自动应用交换规则, 而later可以通过在引入模式前加上前缀" (Code "&gt;")
      "来剥离. 因此, 为了打开以上证明中的不变量, 我们会使用引入模式"
      (Code "\"[[(&gt;Hl &amp; Hlazy) | &gt;Hl] | &gt;Hl]\"") ", 其中" (Code "Hl") "是各个情形中的指向事实.")
   ((Exercise* #:id "ex-89")
    "我们定义以下函数:"
    (MB (&:= $lazyint_two
             (: $lambda (Ap $f_1:n $f_2:n $i) $.
                (Let $c (app $cache $i) (&+ (app $f_1:n $c) (app $f_2:n $c))))))
    "证明以下规约:"
    (let ((pre (lambda (f)
                 (@ (∀ $h $n (Ht (Lazy $h $n) (app f $h) $v (∃ $m (&= $v $m:n))))))))
      (Rules
       (Rule #f (pre $f_1:n) (pre $f_2:n)
             (Ht (Lazy $i $n) (appl $lazyint_two $f_1:n $f_2:n $i) $v (∃ $m (&= $v $m:n)))))))))
