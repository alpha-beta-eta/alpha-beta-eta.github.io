#lang racket
(provide hott_rijke_p10)
(require SMathML "hott_rijke_defs.rkt")
;local notation
(define-sf*
  ($equiv-eq "equiv-eq")
  ($eq-equiv "eq-equiv")
  ($iff-eq "iff-eq")
  ($htpy-eq "htpy-eq")
  ($is-small "is-small")
  ($is-finite "is-finite")
  ($is-decidable "is-decidable")
  ($is-trunc "is-trunc")
  ($is-function "is-function")
  ($is-isolated "is-isolated")
  ($count "count")
  ($Prop "Prop")
  ($Set "Set")
  ($DProp "DProp")
  ($AC "AC")
  ($LEM "LEM")
  ($Retr "Retr")
  ($Aut "Aut")
  ($op "op")
  ($d:sf "d"))
(define $Prop_U (_ $Prop $Universe))
(define $Set_U (_ $Set $Universe))
(define $DProp_U (_ $DProp $Universe))
(define $U^<=k (^ $Universe (: $<= $k)))
(define (U_ A) (_ $Universe A))
(define (is-small A) (app (_ $is-small $Universe) A))
(define (BS k) (_ (It "BS") k))
(define (Fin_ n) (_ $Fin n))
(define $Fin_2 (Fin_ $2))
(define $succ_2 (_ $succ $2))
(define $id_A (_ $id $A))
(define $hole (Mi "&ndash;"))
(define $embed (Mo "&hookrightarrow;"))
(define $embed_d (_ $embed $d:sf))
(define $surj (Mo "&twoheadrightarrow;"))
(define $setminus (Mo "&setminus;"))
(define-infix*
  (&embed $embed)
  (&embed_d $embed_d)
  (&surj $surj)
  (&setminus $setminus))
;f(stretchy argument)
(define (appe f . x*) (: f $af (pare (apply &cm x*))))
(define (Norm x) (dver x))
(define (Binom a b) (comb a b))
(define (BinomU a b) (_ (comb a b) $Universe))
;labelled arrow in a horizontal diagram
(define (Arr l) (^^ $--> (sm l)))
(define (fib_ f) (_ $fib f))
(define (tr_ B) (_ $trp B))
(define (Sum B) (Sigma (Ty $a $A) (app B $a)))
(define $D~ (^^ $D (Mo "~")))
(define $BxPi (Pi (Ty $x $A) (app $B $x)))
(define $BxSigma (Sigma (Ty $x $A) (app $B $x)))
(define hott_rijke_p10
  (list
   (H2. "泛等公理" #:id "ch-17")
   (P "泛等公理刻画了宇宙的相等类型. 粗略地说, 它断言等价的类型是相等的. "
      "因此, 泛等公理把将等价的对象等同起来这一数学中常见的习惯确立为公设, "
      "例如等价的类型, 同构的群, 同构的环, 逻辑等价的命题, 具有相同元素的子集, 等等. "
      "泛等公理归功于Voevodsky, 他还证明了它在单纯集中有模型. "
      "他还在泛等公理最早的应用之一中证明了泛等公理蕴涵函数外延性, "
      "这一点我们在这里也会证明.")
   (P "理解泛等公理的一种方式是, 它" (Em "扩展")
      "了相等的概念, 使之涵盖等价的概念. 它断言, 对于宇宙" $Universe
      "中两个类型" $X "和" $Y "之间的每个等价" $e ", 宇宙" $Universe
      "中都有唯一的identification " (Ty (_ $p $e) (&= $X $Y))
      ", 使得在" $Universe "上的泛类型族中沿着" (_ $p $e)
      "传送同伦于原来的等价" (Ty $e (&simeq $X $Y)) ".")
   (P "由于两个类型" $X "和" $Y "之间可能有许多不同的等价, "
      "这两个类型之间也就会有同样多的identification. "
      "因此, 泛等公理与一条通常假定的公理不相容: 所有相等类型都是命题, 即所有类型都是集合. "
      "事实上, 有两个等价" (&simeq $bool $bool) ", 所以泛等的宇宙不可能是集合.")
   (H3. "泛等公理的等价形式" #:id "sec-17.1")
   (P "由相等类型的基本定理, 即" (Ref "e-11.2.2")
      ", 立即可知泛等公理有三种等价的形式.")
   ((Theorem #:id "e-17.1.1")
    "考虑一个宇宙" $Universe ". 以下各条是等价的:"
    (Enum "i"
          (Li "宇宙" $Universe "是" (B "泛等的") ": 对于任意两个类型"
              (Ty (&cm $A $B) $Universe) ", 由" (&:= (app $equiv-eq $refl) $id)
              "给出的映射"
              (MB (Ty $equiv-eq (&-> (@ (&= $A $B)) (@ (&simeq $A $B)))))
              "是一个等价.")
          (Li "对于每个" (Ty $A $Universe) ", 类型"
              (MB (Sigma (Ty $B $Universe) (&simeq $A $B)))
              "都是可缩的.")
          (Li "对于任意类型" (Ty $A $Universe) ", 以" (Ty $X $Universe)
              "为指标的类型族" (&simeq $A $X) "是" $Universe
              "上的一个相等系统. 换言之, 宇宙" $Universe "满足"
              (B "等价归纳") "原理: 对于每个" (Ty $A $Universe)
              ", 以及每个以" (Ty $X $Universe) "和" (Ty $e (&simeq $A $X))
              "为指标的类型族" (appl $P $X $e) ", 由" (&\|-> $f (appl $f $A $id))
              "给出的映射"
              (MB (&-> (pare (Pi (Ty $X $Universe) (Pi (Ty $e (&simeq $A $X)) (appl $P $X $e))))
                       (appl $P $A $id)))
              "有一个截面.")))
   ((proof)
    "这一断言是" (Ref "e-11.2.2") " (相等类型的基本定理) 的一个特殊情形.")
   (P "看出泛等公理是合理的一种方式是, 注意到所有类型构造子都保持等价. "
      "例如, 在" (Ref "e-11.1.6") "中我们证明了, 对于" $A "上的任意类型族" $B
      "以及" $A^ "上的任意类型族" $B^ ", 如果我们有一个等价"
      (Ty $e (&simeq $A $A^)) "以及一族等价"
      (Ty $f (Pi (Ty $x $A) (&simeq (app $B $x) (app $B^ (app $e $x)))))
      ", 那么我们就得到一个等价"
      (MB (&simeq (pare (Sigma (Ty $x $A) (app $B $x)))
                  (pare (Sigma (Ty $x^ $A^) (app $B^ $x^)))) ".")
      "在同样的假设下, 我们在" (ExRef "13.12") "中证明了我们得到一个等价"
      (MB (&simeq (pare (Pi (Ty $x $A) (app $B $x)))
                  (pare (Pi (Ty $x^ $A^) (app $B^ $x^)))) ".")
      "此外, 由" (Ref "e-11.4.2") ", 对于任意两个元素" (Ty (&cm $x $y) $A)
      ", 任何等价" (Ty $e (&simeq $A $A^)) "都诱导出一个等价"
      (&simeq (@ (&= $x $y)) (@ (&= (app $e $x) (app $e $y))))
      ". 换言之, 宇宙" $Universe "中的所有标准类型形成子都是" (Em "等价不变的")
      ". 由于我们并没有假定相等类型都是命题, 我们就有可能把泛等公理作为公设.")
   ((Axiom #:id "e-17.1.2")
    (B "[泛等公理]") " 我们将假定由" (Ref "e-6.2.1")
    "生成的所有宇宙都是泛等的. 给定一个泛等的宇宙" $Universe ", 我们把"
    $equiv-eq "的逆记作" $eq-equiv ".")
   (P "作为泛等公理的第一个应用, 我们来证明, 对于任意类型" $A
      ", 泛等宇宙" $Universe "中与" $A "等价的类型所构成的类型是一个命题.")
   ((Definition #:id "e-17.1.3")
    "考虑一个泛等的宇宙" $Universe ". 如果一个类型" $A
    "配备了一个类型为"
    (MB (&:= (is-small $A) (Sigma (Ty $X $Universe) (&simeq $A $X))))
    "的元素, 我们就说它是" (B $Universe "-小的")
    ". {译注: 原文此处写作" (Q "A type " $X " is said to be " $Universe "-small")
    ", 与下面的定义式不符, 应为笔误.} 类似地, 如果一个映射"
    (Ty $f (&-> $A $B)) "的所有纤维都是" $Universe "-小的, 我们就说它是"
    (B $Universe "-小的") ".")
   ((Example #:id "e-17.1.4")
    (Enum "i"
          (Li $Universe "中的任何类型都是" $Universe "-小的.")
          (Li "对于任何宇宙" $Universe ", 任何可缩类型都是" $Universe "-小的.")
          (Li "对于" $Universe "-小的类型" $A "上的任何由" $Universe
              "-小的类型构成的族" $B ", 依赖积" $BxPi "是" $Universe
              "-小的. {译注: 原文此处把这个族称为" $P ", 但随后的依赖积里写的是"
              $B ", 应为笔误.}")
          (Li $V:script "中" $Universe "-小的类型所构成的类型等价于" $Universe "中"
              $V:script "-小的类型所构成的类型. 这由等价"
              (MB (&simeq (pare (Sigma (Ty $Y $V:script) (Sigma (Ty $X $Universe) (&simeq $Y $X))))
                          (pare (Sigma (Ty $X $Universe) (Sigma (Ty $Y $V:script) (&simeq $X $Y))))) ".")
              "得出.")
          (Li "对于任何宇宙" $Universe ", 任何有限类型都是" $Universe
              "-小的. 因此, 对于任意两个泛等的宇宙" $Universe "和" $V:script ", 我们得到等价"
              (MB (&simeq (pare (Sigma (Ty $X $Universe) (app $is-finite $X)))
                          (pare (Sigma (Ty $Y $V:script) (app $is-finite $Y)))) ".")
              "这一观察就是我们通常把(" $Universe "中的)有限类型的类型记作" $FF
              "而不提及其宇宙的原因.")
          (Li "在" (Ref "e-20.6.10") "中我们将证明" $Universe "不可能是"
              $Universe "-小的, 即不可能有一个类型" (Ty $U $Universe)
              "配备一个等价" (&simeq $U $Universe) ".")))
   ((Proposition #:id "e-17.1.5")
    "对于任意泛等的宇宙" $Universe "和任意类型" $A ", 类型" (is-small $A) "是一个命题.")
   ((proof)
    "由" (Ref "e-12.1.3") ", 只需证明"
    (MB (&-> (is-small $A) (app $is-contr (is-small $A))) ".")
    "设" (Ty $X $Universe) "是一个配备了" (Ty $e (&simeq $A $X)) "的类型. 那么我们有一个等价"
    (MB (&simeq (pare (Sigma (Ty $Y $Universe) (&simeq $A $Y)))
                (pare (Sigma (Ty $Y $Universe) (&simeq $X $Y)))) ".")
    "由" (Ref "e-17.1.1") ", 后一个类型是可缩的.")
   ((Corollary #:id "e-17.1.6")
    "考虑一个泛等的宇宙" $Universe ", 以及一个包含" $Universe
    "中所有类型的泛等的宇宙" $V:script ". 那么宇宙包含映射"
    (Ty $i (&-> $Universe $V:script)) "是一个嵌入.")
   ((proof)
    "由于假定了" $V:script "是泛等的, 对于任意类型" (Ty $A $V:script) "都有"
    (MB (&simeq (app (fib_ $i) $A) (is-small $A)) ".")
    "由于" $Universe "是泛等的, 类型" (is-small $A) "是一个命题. 因此由"
    (Ref "e-12.2.3") ", 断言成立.")
   (H3. "命题外延性" #:id "sec-17.2")
   (P "泛等公理的一个重要的直接推论是" (Em "命题外延性")
      "原理. 这一原理断言, 任意两个逻辑等价的命题" $P "和" $Q
      "都可以被identify. 命题外延性本身就是一个重要的原理, "
      "有时在没有泛等公理的形式系统中也会假定它.")
   (P "为了证明命题外延性, 我们首先注意到, 泛等公理也刻画了任何子宇宙的相等类型.")
   ((Proposition #:id "e-17.2.1")
    "考虑一个宇宙" $Universe ", 并设" $P "是" $Universe
    "上的一族命题. 那么以" (Ty (&cm $A $B) (Sigma (Ty $X $Universe) (app $P $X)))
    "为指标, 由" (&:= (app $equiv-eq $refl) $id) "给出的映射族"
    (MB (Ty $equiv-eq (&-> (@ (&= $A $B)) (@ (&simeq (app $pr_1 $A) (app $pr_1 $B))))))
    "是一个等价.")
   ((proof)
    "由于" $P "是一个子宇宙, 由" (Ref "e-12.2.4")
    "可知投影映射是一个嵌入. 因此我们看到, 所断言的映射是如下等价的复合:"
    (MB (: (@ (&= $A $B))
           (Arr (_ $ap $pr_1))
           (@ (&= (app $pr_1 $A) (app $pr_1 $B)))
           (Arr $equiv-eq)
           (@ (&simeq (app $pr_1 $A) (app $pr_1 $B)))) "."))
   ((Remark #:id "e-17.2.2")
    "当" $P "是一个子宇宙, 即宇宙" $Universe "的一个子类型时, 如果"
    (Ty $A (Sigma (Ty $X $Universe) (app $P $X))) ", 我们也常把类型"
    (app $pr_1 $A) "记作" $A ". 用这一简写记号, " (Ref "e-17.2.1")
    "中的等价就写成"
    (MB (&simeq (@ (&= $A $B)) (@ (&simeq $A $B))) "."))
   (P "子宇宙的重要例子包括" $Universe "中命题的子宇宙" $Prop_U ", "
      $Universe "中集合的子宇宙" $Set_U ", 以及" $Universe "中" $k
      "-截断类型的子宇宙" $U^<=k ". " (_ $Universe $0) "中有限类型的子宇宙" $FF
      ", 以及" $k "-元素类型的子宇宙" (BS $k) ", 是" (Ref "e-17.2.1")
      "所适用的另外一些重要的子宇宙. 注意, 由泛等公理, 任何子宇宙都自动地对等价封闭. "
      "事实上, 如果我们有" (&simeq $X $Y) ", 那么沿着由泛等诱导出的相等"
      (&= $X $Y) "传送, 就得到" (&-> (app $P $X) (app $P $Y)) ".")
   ((Theorem #:id "e-17.2.3")
    "命题满足" (B "命题外延性") ": 对于任意两个命题" $P "和" $Q
    ", 由" (&:= (app $iff-eq $refl) (tu0 $id $id)) "定义的典范映射"
    (MB (Ty $iff-eq (&-> (@ (&= $P $Q)) (@ (&<-> $P $Q)))))
    "是一个等价. 由此可知, " $Universe "中命题的类型" $Prop_U "是一个集合.")
   ((proof)
    "回忆" (ExRef "13.3") ", 对于任意类型" $X ", " (app $is-prop $X)
    "都是一个命题. 因此" (Ref "e-17.2.1") "适用, 它给出"
    (MB (&simeq (@ (&= $P $Q)) (@ (&simeq $P $Q)) (@ (&<-> $P $Q))) ".")
    "最后一个等价由" (Ref "e-12.1.4") "得出, 这里用到的事实是: 由" (ExRef "13.4")
    ", " (@ (&simeq $P $Q)) "是一个命题.")
   ((Corollary #:id "e-17.2.4")
    "任何宇宙" $Universe "中可判定命题的类型"
    (MB (&:= $DProp_U (Sigma (Ty $P $Prop_U) (app $is-decidable $P))))
    "等价于" $bool ".")
   ((proof)
    "注意" Σ "从左边对余积分配, 所以我们有一个等价"
    (MB (&simeq (pare (Sigma (Ty $P $Prop_U) (&+ $P (&neg $P))))
                (&+ (pare (Sigma (Ty $P $Prop_U) $P))
                    (pare (Sigma (Ty $Q $Prop_U) (&neg $Q))))) ".")
    "因此只需证明" (Sigma (Ty $P $Prop_U) $P) "和" (Sigma (Ty $Q $Prop_U) (&neg $Q))
    "都是可缩的. 它们的收缩中心分别是" (tu0 $unit $star) "和" (tu0 $emptyT $id)
    ". 对于收缩, 注意这两个类型都是命题的类型的子类型. 因此只需证明, 对于任何配备了"
    (Ty $p $P) "的命题" $P ", 有" (&= $unit $P) ", 以及对于任何配备了"
    (Ty $q (&neg $Q)) "的命题" $Q ", 有" (&= $emptyT $Q)
    ". 这两个identification都可以由命题外延性立即得到.")
   (H3. "泛等蕴涵函数外延性" #:id "sec-17.3")
   (P "泛等公理最早的应用之一是Voevodsky的定理: 宇宙" $Universe
      "上的泛等公理蕴涵" $Universe "中类型的函数外延性. "
      "证明用到了弱函数外延性蕴涵函数外延性这一事实. 我们还将用到下面的引理.")
   ((Lemma #:id "e-17.3.1")
    "对于泛等宇宙" $Universe "中的任意等价" (Ty $e (&simeq $X $Y))
    "以及任意类型" $A ", 后复合映射"
    (MB (Ty (&circ $e $hole) (&-> (@ (&-> $A $X)) (@ (&-> $A $Y)))))
    "是一个等价.")
   (P "注意, 这一陈述也是" (ExRef "13.12" "(d)")
      "的一部分. 那道习题是用函数外延性解决的. 然而, "
      "由于我们现在的目标是从泛等公理推导出函数外延性, "
      "我们不能利用那道习题. 因此我们用泛等公理给出一个新的证明.")
   ((proof)
    "由于假定了" $Universe "是一个泛等的宇宙, 由" (Ref "e-17.1.1")
    ", 它满足等价归纳原理. 因此只需证明后复合映射"
    (MB (Ty (&circ $id $hole) (&-> (@ (&-> $A $X)) (@ (&-> $A $X)))))
    "是一个等价. 这个后复合映射当然就是" (&-> $A $X)
    "上的恒等映射, 所以它确实是一个等价.")
   ((Theorem #:id "e-17.3.2")
    "对于任意宇宙" $Universe ", " $Universe "上的泛等公理蕴涵"
    $Universe "上的函数外延性.")
   ((proof)
    "注意, 由" (Ref "e-13.1.2") ", 只需证明泛等蕴涵弱函数外延性. "
    "我们注意到, " (Ref "e-13.1.2") "的证明在限制到" $Universe
    "中的类型时也同样成立."
    (Br)
    "假设" (Ty $B (&-> $A $Universe)) "是一族可缩类型. 我们的目标是证明积"
    $BxPi "是可缩的. 由于每个" (app $B $x) "都是可缩的, 由" (ExRef "10.7")
    ", 投影映射" (Ty $pr_1 (&-> (@ $BxSigma) $A)) "是一个等价."
    (Br)
    "现在由" (Ref "e-17.3.1") "可知, " (&circ $pr_1 $hole)
    "是一个等价. 因此, 由" (Ref "e-10.4.6") "可知,"
    (MB (Ty (&circ $pr_1 $hole) (&-> (pare (&-> $A $BxSigma)) (@ (&-> $A $A)))))
    "的纤维都是可缩的. 特别地, 在" $id_A "处的纤维是可缩的. 因此只需证明"
    $BxPi "是" (Sigma (Ty $f (&-> $A $BxSigma)) (&= (&circ $pr_1 $f) $id_A))
    "的一个收缩核. 换言之, 我们将构造一个截面-收缩对"
    (MB (: (pare $BxPi)
           (Arr $i)
           (pare (Sigma (Ty $f (&-> $A $BxSigma)) (&= (&circ $pr_1 $f) $id_A)))
           (Arr $r)
           (pare $BxPi)) ",")
    "以及" (Ty $H (&htpy (&circ $r $i) $id)) "."
    (Br)
    "我们用"
    (MB (&:= (app $i $f) (tu0 (Lam $x (tu0 $x (app $f $x))) (_ $refl $id))))
    "定义函数" $i ". 要看出这个定义是正确的, 我们需要知道"
    (MB (&jeq (Lam $x (appl $pr_1 $x (app $f $x))) $id) ".")
    "根据" Π "-类型的规则" (RN $lambda "-eq") " (见" (Ref "sec-2.1")
    "), 事实确实如此."
    (Br)
    "接下来, 我们定义函数" $r ". 考虑一个配备了identification "
    (Ty $p (&= (&circ $pr_1 $h) $id)) "的函数" (Ty $h (&-> $A $BxSigma))
    ". 那么我们有同伦" (Ty (app $htpy-eq $p) (&htpy (&circ $pr_1 $h) $id))
    ". 此外, 我们得到" (Ty (app $pr_2 (app $h $x)) (app $B (app $pr_1 (app $h $x))))
    ". 用这些材料, 我们定义" $r "为"
    (MB (&:= (appl $r (tu0 $h $p) $x)
             (appl (tr_ $B) (appl $htpy-eq $p $x) (app $pr_2 (app $h $x)))) ".")
    "剩下的是构造一个同伦" (Ty $H (&htpy (&circ $r $i) $id)) ". 我们只需计算"
    (MB (deriv0 (app $r (app $i $f))
                $jeq (appl $r (Lam $x (tu0 $x (app $f $x))) $refl)
                $jeq (appl (tr_ $B) (appl $htpy-eq $refl $x) (appl $pr_2 $x (app $f $x)))
                $jeq (appl (tr_ $B) $refl (app $f $x))
                $jeq (app $f $x)))
    "于是, 应用" Π "-类型的" $eta "-规则, 我们看到" (&jeq (&circ $r $i) $id)
    ". 因此我们直接定义" (&:= (app $H $f) $refl) ".")
   (H3. "映射与类型族" #:id "sec-17.4")
   (P "利用泛等公理, 我们可以在到一个类型" $A "中的映射与以" $A
      "为指标的类型族之间建立一个基本的关系. 这一关系的一个特殊情形断言, "
      "由一个类型" $X "和一个嵌入" (Ty $e (&embed $X $A)) "组成的所有序对"
      (tu0 $X $e) "所构成的类型, 等价于" $A "的所有子类型所构成的类型, 即以"
      $A "为指标的所有命题族" $P "所构成的类型.")
   ((Theorem #:id "e-17.4.1")
    "对于任意类型" $A "和任意包含" $A "的泛等宇宙" $Universe ", 由"
    (&\|-> (tu0 $X $f) (fib_ $f)) "给出的映射"
    (MB (&-> (pare (Sigma (Ty $X $Universe) (&-> $X $A))) (@ (&-> $A $Universe))))
    "是一个等价.")
   ((proof)
    "反方向的映射由"
    (MB (&\|-> $B (tup $BxSigma $pr_1)))
    "给出. 要验证这个映射是所断言的映射的一个截面, 我们必须对任意"
    (Ty $B (&-> $A $Universe)) "证明"
    (MB (&= (fib_ $pr_1) $B) ".")
    "由函数外延性和泛等公理, 这等价于"
    (MB (Pi (Ty $x $A) (&simeq (app (fib_ $pr_1) $x) (app $B $x))) ".")
    "这样一族等价已在" (ExRef "10.7") "中构造过了."
    (Br)
    "剩下要验证的是"
    (MB (&= (tu0 $X $f) (tup (Sigma (Ty $x $A) (app (fib_ $f) $x)) $pr_1)) ".")
    "在此之前, 我们断言类型" (Sigma (Ty $X $Universe) (&-> $X $A)) "中的相等类型"
    (MB (&= (tu0 $X $f) (tu0 $Y $g)))
    "等价于由一个等价" (Ty $e (&simeq $X $Y)) "及其配备的一个同伦"
    (Ty $H (&htpy $f (&circ $g $e))) "组成的序对" (tu0 $e $H)
    "的类型. {译注: 原文把这个序对写作" (tu0 $e $f) ", 与映射" $f "重名, 应为笔误.} 这一事实由" (Ref "e-11.2.2") "得出, 因为由结构相等原理, 即"
    (Ref "e-11.6.2") ", 类型"
    (MB (Sigma (Ty $Y $Universe) (Sigma (Ty $g (&-> $Y $A))
                                        (Sigma (Ty $e (&simeq $X $Y)) (&htpy $f (&circ $g $e))))))
    "是可缩的."
    (Br)
    "因此, 要完成证明, 只需构造一个配备了同伦" (&htpy $f (&circ $pr_1 $e)) "的等价"
    (MB (Ty $e (&simeq $X (Sigma (Ty $a $A) (app (fib_ $f) $a)))) ".")
    "这样一个配备了同伦的等价" $e "已在" (ExRef "10.8") "中构造过了.")
   (P "下面这个推论非常重要, 所以我们仍然称之为定理.")
   ((Theorem #:id "e-17.4.2")
    "考虑一个类型" $A "和一个包含" $A "的泛等宇宙" $Universe
    ". 此外, 设" $P "是一个以" $Universe "为指标的类型族, 并记"
    (MB (&:= (U_ $P) (Sigma (Ty $X $Universe) (app $P $X))) ".")
    "那么由" (&\|-> (tu0 $X $f $p) (Lam $a (tu0 (app (fib_ $f) $a) (app $p $a))))
    "给出的映射"
    (MB (&-> (pare (Sigma (Ty $X $Universe)
                          (Sigma (Ty $f (&-> $X $A))
                                 (Pi (Ty $a $A) (app $P (app (fib_ $f) $a))))))
             (@ (&-> $A (U_ $P)))))
    "是一个等价.")
   ((proof)
    "所断言的映射同伦于以下等价的复合"
    (MB (Lines
         (Sigma (Ty $X $Universe) (Sigma (Ty $f (&-> $X $A)) (Pi (Ty $a $A) (app $P (app (fib_ $f) $a)))))
         (: $simeq (Sigma (Ty (tu0 $X $f) (Sigma (Ty $X $Universe) (&-> $X $A)))
                          (Pi (Ty $a $A) (app $P (app (fib_ $f) $a)))))
         (: $simeq (Sigma (Ty $B (&-> $A $Universe)) (Pi (Ty $a $A) (app $P (app $B $a)))))
         (: $simeq (&-> $A (Sigma (Ty $X $Universe) (app $P $X)))))))
   (P (Ref "e-17.4.2") "适用于任何子宇宙. 例子包括: 对于任何截断层级" $k
      ", " $k "-类型的子宇宙, 可判定命题的子宇宙, 有限类型的子宇宙, "
      "有居留元的类型的子宇宙, 等等. 它也适用于" $Universe
      "上不是命题族的类型族. 族" (&:= $P $is-decidable) "和" (&:= $P $count)
      "就是例子.")
   ((Corollary #:id "e-17.4.3")
    "考虑一个类型" $A "和一个包含" $A "的泛等宇宙" $Universe ". 那么由"
    (&\|-> (tu0 $X $f) (fib_ $f)) "给出的映射"
    (MB (&-> (pare (Sigma (Ty $X $Universe) (&embed $X $A))) (@ (&-> $A $Prop_U))))
    "是一个等价.")
   (P "换言之, 类型" $A "的一个子类型可以等价地描述为一个配备了嵌入"
      (Ty $e (&embed $X $A)) "的类型" $X ". 这就把我们带到了关于子类型的相等的一个要点.")
   ((Remark #:id "e-17.4.4")
    "由函数外延性和命题外延性可知, 两个子类型" (Ty (&cm $P $Q) (&-> $A $Prop_U))
    "相同当且仅当"
    (MB (&<-> (app $P $a) (app $Q $a)))
    "对所有" (Ty $a $A) "成立. 换言之, " $A "的两个子类型相同当且仅当它们包含"
    $A "的相同的元素."
    (Br)
    "另一方面, 由" (Ref "e-17.4.3") ", 我们也可以把配备了嵌入" (Ty $f (&embed $X $A))
    "和" (Ty $g (&embed $Y $A)) "的两个类型" $X "和" $Y "看作" $A
    "的子类型. 利用结构相等原理, 即" (Ref "e-11.6.2") ", 我们看到类型"
    (Sigma (Ty $X $Universe) (&embed $X $A)) "中的相等类型"
    (&= (tu0 $X $f) (tu0 $Y $g)) "等价于类型"
    (MB (Sigma (Ty $e (&simeq $X $Y)) (&htpy $f (&circ $g $e))) ".")
    "换言之, " $A "的两个子类型" (tu0 $X $f) "和" (tu0 $Y $g)
    "相等当且仅当有一个与嵌入" (Ty $f (&embed $X $A)) "和"
    (Ty $g (&embed $Y $A)) "相容的等价" (&simeq $X $Y)
    ". {译注: 原文此处写作" (Ty $g (&embed $Y $X)) ", 应为笔误.} "
    "事实上, 这个条件等价于前面那个条件, 即两个子类型相同当且仅当它们具有相同的元素."
    (Br)
    "我们看到, 结构相等原理和泛等公理结合起来, "
    "自动地以最自然的方式刻画了子类型的相等. "
    "在本书的余下部分中, 我们还会看到许多类似的对相等类型的自然刻画.")
   (H3. "带泛等公理的经典数学" #:id "sec-17.5")
   (P "在经典数学中, 选择公理断言, 对于任何一集非空集合" $X
      ", 都有一个选择函数" $f ", 使得对于每个" (&in $x $X) "都有"
      (&in (app $f $x) $x) ". 泛等公理与选择公理是一致的, "
      "但我们在表述选择公理时必须小心, 要使它是关于集合的. "
      "一种适用于所有类型的朴素解释, 例如断言每个由有居留元的类型构成的族" $B
      "都有一个截面, 与泛等是不一致的. 我们将用2-元素类型的类型" (BS $2)
      "给出一个反例.")
   ((Proposition #:id "e-17.5.1")
    "带点的2-元素类型的类型"
    (MB (Sigma (Ty $X (BS $2)) $X))
    "是可缩的. 因此, 以" (Ty $X (BS $2)) "为指标的典范映射族"
    (MB (&-> (@ (&= $Fin_2 $X)) $X))
    "是一个等价族.")
   ((proof)
    "由泛等公理可知, 类型" (Sigma (Ty $X (BS $2)) (&simeq $Fin_2 $X))
    "是可缩的. 因此, 要证明" (Sigma (Ty $X (BS $2)) $X)
    "是可缩的, 只需证明由" (&:= (app $f $e) (app $e $star)) "给出的映射"
    (MB (Ty $f (&-> (@ (&simeq $Fin_2 $X)) $X)))
    "是一个等价. 由于由" (ExRef "13.4") ", 是等价是一个命题, 我们可以假定一个等价"
    (Ty $alpha (&simeq $Fin_2 $X)) ", 并对" $alpha
    "进行等价归纳. 因此只需证明由" (&:= (app $f $e) (app $e $star)) "给出的映射"
    (MB (Ty $f (&-> (@ (&simeq $Fin_2 $Fin_2)) $Fin_2)))
    "是一个等价. 使用" (Ref "sec-7.3") "中的记号, 我们用"
    (MB (Lines (&:= (app $g $star) $id)
               (&:= (app $g (app $i $star)) $succ_2)))
    "定义逆映射" $g ", 而验证" $f "和" $g "互为逆是直接的.")
   ((Corollary #:id "e-17.5.2")
    "不存在依赖函数"
    (MB (Pi (Ty $X (BS $2)) $X) "."))
   ((proof)
    "由" (Ref "e-17.5.1") "和" (ExRef "13.12") ", 我们有一个等价"
    (MB (&simeq (pare (Pi (Ty $X (BS $2)) (&= $Fin_2 $X)))
                (pare (Pi (Ty $X (BS $2)) $X))) ".")
    "注意, 以" $Fin_2 "为收缩中心时, " (Pi (Ty $X (BS $2)) (&= $Fin_2 $X))
    "是" (BS $2) "的收缩的类型. 因此只需证明" (BS $2) "不是可缩的. 回忆"
    (ExRef "10.1") ", 可缩类型的相等类型是可缩的. 另一方面, 由"
    (Ref "e-17.5.1") "可知, " (BS $2) "中的相等类型" (&= $Fin_2 $Fin_2)
    "等价于" $Fin_2 ". 由" (ExRef "10.4") ", 这个类型不是可缩的. 我们得出结论: "
    (BS $2) "不是可缩的.")
   (P "因此, " (BS $2) "上的族" (&\|-> $X $X)
      "是一个可以证明没有截面的非空类型族的例子. "
      "在下面的推论中, 我们更一般地得出结论: "
      "没有办法构造任意的有居留元的类型的元素.")
   ((Corollary #:id "e-17.5.3")
    "如果" $Universe "是一个泛等的宇宙, 那么不存在" (B "全局选择") "函数"
    (MB (Pi (Ty $A $Universe) (&-> (&norm $A) $A)) "."))
   ((proof)
    "假设" (Ty $f (Pi (Ty $A $Universe) (&-> (&norm $A) $A)))
    ". 把" $f "限制到" $Universe "中2-元素类型的类型上, 我们得到一个函数"
    (MB (Pi (Ty $A (BS $2)) (&-> (&norm $A) $A)) ".")
    "注意每个2-元素类型都是有居留元的, 即对于每个2-元素类型" $A
    ", 都有一个类型为" (&norm $A) "的元素. 要看出这一点, 考虑一个使得"
    (&norm (&simeq $Fin_2 $A)) "成立的类型" (Ty $A $Universe)
    ". 为了得到一个类型为" (&norm $A) "的元素, 我们可以假定一个等价"
    (Ty $e (&simeq $Fin_2 $A)) ". 于是我们有" (Ty (app $eta (app $e $0)) (&norm $A)) "."
    (Br)
    "由于每个2-元素类型都是有居留元的, 我们得到一个函数"
    (Pi (Ty $A (BS $2)) $A) ", 而由" (Ref "e-17.5.2") ", 这是不可能的.")
   (P (Ref "e-17.5.3") "具有哲学上的重要性. 它表明" (B "全局选择原理")
      "与泛等公理不相容, 即没有办法对所有类型" $A "构造一个函数"
      (&-> (&norm $A) $A) ". 换言之, 我们不能仅仅从类型" $A
      "有居留元这一假设得到" $A "的一个元素. 障碍是什么? 障碍在于, " $A
      "的元素的任何这样的选取都不可能在" $A "的自同构下, 即在" $A
      "的自等价下保持不变. 事实上, 在" $A "是2-元素类型" $Fin_2
      "的例子中, 等价" (Ty $succ_2 (&simeq $Fin_2 $Fin_2))
      "没有不动点. 由泛等公理, " $Universe "中有一个identification "
      (Ty $p (&= $Fin_2 $Fin_2)) ", 使得" (&= (appl $trp $p $x) (app $succ_2 $x))
      ". 如果我们有一个函数"
      (MB (Ty $f (Pi (Ty $X $Universe) (&-> (&norm $X) $X))) ",")
      $f "在路径上的依赖作用就会给出一个identification"
      (MB (Ty (app (_ $apd $f) $p)
              (&= (app $succ_2 (appl $f $Fin_2 $p $H))
                  (appl $f $Fin_2 $p (app $eta $0)))) ".")
      "换言之, 它会给出" $Fin_2 "上的后继函数的一个不动点.")
   (P "现在也许是个好时机来强调, 选择公理确实是一条关于" (Em "集合")
      "的公理, 而不是关于更一般的类型的公理. 事实上, 当我们把选择公理限制到集合上时, "
      "它原来与泛等公理是一致的, 因此可以放心地假定它. "
      "不过在本书中, 选择公理的应用不会很多, 因此除非我们明确说明, 否则不会假定它.")
   ((Definition #:id "e-17.5.4")
    (B "选择公理") "断言, 对于以集合" $A "为指标的任何由有居留元的集合构成的族"
    $B ", " $B "的截面的类型也是有居留元的, 即它断言, 对于每个"
    (Ty $A $Set_U) "和" (Ty $B (&-> $A $Set_U)) ", 都有一个类型为"
    (MB (&:= (appl (_ $AC $Universe) $A $B)
             (&-> (pare (Pi (Ty $x $A) (&norm (app $B $x))))
                  (Norm (Pi (Ty $x $A) (app $B $x))))))
    "的元素.")
   (P "在类型论中表述排中律时也必须同样小心. 假定每个类型都是可判定的, 同样是不一致的.")
   ((Theorem #:id "e-17.5.5")
    "不存在" (B "全局可判定性函数")
    (MB (Pi (Ty $X $Universe) (app $is-decidable $X)) "."))
   ((proof)
    "假设有这样一个依赖函数" $d ". 把" $d "限制到2-元素类型的子宇宙上, 我们得到一个依赖函数"
    (MB (Ty $d (Pi (Ty $X (BS $2)) (app $is-decidable $X))) ".")
    "然而, 每个2-元素类型" $X "都是有居留元的. 由" (ExRef "14.1")
    ", 对于每个2-元素类型" $X ", 我们得到一个函数"
    (MB (&-> (app $is-decidable $X) $X))
    "因此, 我们从" $d "得到一个依赖函数" (Pi (Ty $X (BS $2)) $X)
    ", 而由" (Ref "e-17.5.2") ", 这样的函数不存在.")
   (P "排中律确实是一条命题逻辑的公理, 而每个" (Em "命题")
      "都是可判定的这一点确实与泛等公理是一致的.")
   ((Definition #:id "e-17.5.6")
    (B "排中律") "断言每个命题都是可判定的, 即"
    (MB (&:= (_ $LEM $Universe) (Pi (Ty $P $Prop_U) (app $is-decidable $P))) "."))
   (P "除非我们另有说明, 否则我们同样不会假定排中律. 尽管如此, 我们在"
      (Ref "ch-8") "中已经看到, 有些命题无需假定排中律就已经是可判定的, "
      "而可判定性仍然是类型论和数学中的一个重要概念.")
   (H3. "二项类型" #:id "sec-17.6")
   (P "作为关于泛等的这一章的收尾, 我们将用泛等公理对任意两个类型" $A "和" $B
      "构造一个类型" (Binom $A $B) ", 它具有类似于二项式系数" (Binom $n $k)
      "的性质. 事实上, 我们将证明, 如果" $A "是一个" $n "-元素类型, 而" $B
      "是一个" $k "-元素类型, 那么" (Binom $A $B) "是一个" (Binom $n $k)
      "-元素类型. 二项类型是用可判定嵌入来定义的.")
   ((Definition #:id "e-17.6.1")
    "如果一个映射" (Ty $f (&-> $A $B)) "配备了一个类型为"
    (MB (&:= (app $is-decidable $f)
             (Pi (Ty $b $B) (app $is-decidable (app (fib_ $f) $b)))))
    "的元素, 我们就说它是" (B "可判定的") ". 我们将把从" $A "到" $B "的"
    (B "可判定嵌入") "的类型, 即同时也是可判定映射的嵌入的类型, 记作"
    (&embed_d $A $B) ".")
   ((Definition #:id "e-17.6.2")
    "考虑一个类型" $A "和一个宇宙" $Universe ". 我们定义" $Universe "在" $A
    "处的" (B "连通分支") "为"
    (MB (&:= (U_ $A) (Sigma (Ty $X $Universe) (&norm (&simeq $A $X)))) "."))
   ((Example #:id "e-17.6.3")
    "注意类型" (U_ (Fin_ $n)) "就是所有" $n "-元素类型的类型" (BS $n)
    ". 还要注意, 如果" (&simeq $A $B) ", 那么" (&simeq (U_ $A) (U_ $B)) ".")
   ((Definition #:id "e-17.6.4")
    "考虑两个类型" $A "和" $B ", 以及一个同时包含" $A "和" $B "的宇宙"
    $Universe ". 我们定义" (B "二项类型") (BinomU $A $B) "为"
    (MB (&:= (BinomU $A $B) (Sigma (Ty $X (U_ $B)) (&embed_d $X $A))) "."))
   ((Remark #:id "e-17.6.5")
    "我们用可判定嵌入来定义二项类型, 是因为在额外的可判定性假设下, "
    "二项式系数通常的性质能够最自然地推广. 特别地, 类型的二项式定理, 即"
    (ExRef "17.14") "中陈述并在" (ExRef "18.14")
    "中推广的那个定理, 依赖于可判定嵌入的使用.")
   ((Proposition #:id "e-17.6.6")
    "考虑两个类型" $A "和" $B ", 以及一个同时包含" $A "和" $B "的宇宙"
    $Universe ". 那么我们有一个从二项类型" (BinomU $A $B)
    "到仅仅等价于" $B "的" $A "的可判定子类型的类型的等价"
    (MB (&simeq (BinomU $A $B)
                (Sigma (Ty $P (&-> $A $DProp_U))
                       (Norm (&simeq $B (Sigma (Ty $a $A) (app $P $a)))))) "."))
   ((proof)
    "这一等价由" (Ref "e-17.4.2") "得出, 由它我们有"
    (MB (&simeq (pare (Sigma (Ty $X $Universe) (&embed_d $X $A)))
                (@ (&-> $A $DProp_U))) "."))
   ((Remark #:id "e-17.6.7")
    "结合" (Ref "e-17.2.4") "和" (Ref "e-17.6.6") ", 对于任何同时包含" $A "和"
    $B "的宇宙" $Universe ", 我们得到一个等价"
    (MB (&simeq (BinomU $A $B)
                (Sigma (Ty $f (&-> $A $bool))
                       (Norm (&simeq $B (Sigma (Ty $a $A) (&= (app $f $a) $btrue)))))) ".")
    "这个等价很重要, 因为右边不依赖于宇宙" $Universe
    ". 因此, 如果宇宙" $Universe "同时包含" $A "和" $B ", 我们就把"
    (BinomU $A $B) "简单地写成" (Binom $A $B) ".")
   ((Lemma #:id "e-17.6.8")
    "对于任意两个类型" $A "和" $B ", 我们有等价"
    (MB (Tab #:attr* '((columnspacing "3em") (displaystyle "true")) "center"
             (list (&simeq (Binom $emptyT $emptyT) $unit)
                   (&simeq (Binom (&+ $A $unit) $emptyT) $unit))
             (list (&simeq (Binom $emptyT (&+ $B $unit)) $emptyT)
                   (&simeq (Binom (&+ $A $unit) (&+ $B $unit))
                           (&+ (Binom $A $B) (Binom $A (&+ $B $unit))))))))
   ((proof)
    "对于前两个等价, 我们证明对于任意类型" $X ", " (Binom $X $emptyT)
    "都是可缩的. 要看出这一点, 我们首先注意到类型" (U_ $emptyT)
    "是可缩的. 事实上, 收缩中心是空类型, "
    "而任意两个仅仅等价于空类型的类型都是空的, 因而是等价的. 因此可知"
    (MB (&simeq (Binom $X $emptyT) (&embed_d $emptyT $X)) ".")
    "可判定嵌入的类型" (&embed_d $emptyT $X) "是可缩的, 因为类型"
    (&-> $emptyT $X) "是可缩的, 其收缩中心是映射"
    (Ty $ex-falso (&-> $emptyT $X)) ", 而它当然是一个可判定嵌入."
    (Br)
    "其次, 二项类型" (Binom $emptyT (&+ $B $unit))
    "是空的这一事实, 由以下事实得出: 对于任何仅仅等价于" (&+ $B $unit)
    "的类型" $X ", 映射的类型" (&-> $X $emptyT) "都是空的."
    (Br)
    "对于最后一个等价, 我们将使用" (Ref "e-17.6.6") ". 利用" (&+ $A $unit)
    "的泛性质, 我们看到"
    (MB (&simeq (Binom (&+ $A $unit) (&+ $B $unit))
                (Sigma (Ty $P (&-> $A $DProp_U))
                       (Sigma (Ty $Q $DProp_U)
                              (&norm (&simeq (@ (&+ $B $unit))
                                             (&+ (Sum $P) $Q)))))) ".")
    "利用" (&simeq $DProp_U $Fin_2) "这一事实, 我们观察到有一个等价"
    (MB (Lines
         (Sigma (Ty $Q $DProp_U) (&norm (&simeq (@ (&+ $B $unit)) (@ (&+ (Sum $P) $Q)))))
         (Ind 2 $simeq
              (&+ (&norm (&simeq (@ (&+ $B $unit)) (@ (&+ (Sum $P) $unit))))
                  (&norm (&simeq (@ (&+ $B $unit)) (Sum $P)))))))
    "此外, 注意由" (Ref "e-16.2.1") "可知"
    (MB (&simeq (&norm (&simeq (@ (&+ $B $unit)) (@ (&+ (Sum $P) $unit))))
                (&norm (&simeq $B (Sum $P)))) ".")
    "于是我们看到"
    (MB (Tab #:attr* '((displaystyle "true")) "left"
             (list (&simeq (Binom (&+ $A $unit) (&+ $B $unit))
                           (pare (Sigma (Ty $P (&-> $A $DProp_U)) (&norm (&simeq $B (Sum $P)))))))
             (list (Ind 6 $+ (pare (Sigma (Ty $P (&-> $A $DProp_U))
                                          (&norm (&simeq (@ (&+ $B $unit)) (Sum $P))))))))))
   ((Theorem #:id "e-17.6.9")
    "如果" $A "和" $B "分别是基数为" $n "和" $k "的有限类型, 那么类型"
    (Binom $A $B) "是基数为" (Binom $n $k) "的有限类型.")
   ((proof)
    "类型" (Binom $A $B) "是基数为" (Binom $n $k)
    "的有限类型这一断言是一个命题, 所以我们可以假定"
    (Ty $e (&simeq (Fin_ $n) $A)) "和" (Ty $f (&simeq (Fin_ $k) $B))
    ". 现在利用" (Ref "e-17.6.8") ", 对" $n "和" $k "进行归纳, 断言即得.")
   ((Remark #:id "e-17.6.10")
    "类型" (Sigma (Ty $X (U_ $B)) (&embed_d $X $A))
    "是二项式系数到类型的一个好的推广, 这一点也许值得注意. 注意, 当" $A "和"
    $B "分别是基数为" $n "和" $k "的有限类型时, 类型" (&embed_d $B $A)
    "的元素多出了一个因子" (&fact $k) ". 当我们用由所有仅仅等价于" $B
    "的类型构成的类型" (U_ $B) "表面上扩大它时, 结果我们得到的却是二项式系数的正确推广."
    (Br)
    "它之所以行得通, 一个原因是借助泛等公理, " (Sigma (Ty $X (U_ $B)) (&embed_d $X $A))
    "的相等类型被刻画为"
    (MB (&simeq (@ (&= (tu0 $X $f) (tu0 $Y $g)))
                (Sigma (Ty $e (&simeq $X $Y)) (&htpy $f (&circ $g $e)))) ".")
    "因此可知, 对于任意两个可判定嵌入" (Ty (&cm $f $g) (&embed_d $B $A))
    ", 如果" $f "和" $g "在相差" $B "上的一个置换的意义下相同, 那么我们就在类型"
    (Sigma (Ty $X (U_ $B)) (&embed_d $X $A)) "中得到一个identification "
    (&= (tu0 $B $f) (tu0 $B $g)) "."
    (Br)
    "从群论的观点看, 我们可以观察到自同构群" (&simeq $B $B)
    "在可判定嵌入的集合" (&embed_d $B $A) "上的作用是自由的, 而类型"
    (Sigma (Ty $X (U_ $B)) (&embed_d $X $A))
    "可以看作这个作用的轨道的类型. {译注: 原文此处写作"
    (Sigma (Ty $X (U_ $B)) (&embed $X $A)) ", 漏了表示可判定的下标"
    $d:sf ".} 由于" (app $Aut $B) "在" (&embed_d $B $A)
    "上的这个作用是自由的, 我们看到轨道的个数是" (&embed_d $B $A) "中元素个数的"
    (~ $1 (&fact $k)) "倍.")
   (H3 "习题")
   ((Ex "17.1")
    (Enum "a"
          (Li "用泛等公理证明, " $Universe "中所有可缩类型的类型"
              (Sigma (Ty $A $Universe) (app $is-contr $A)) "是可缩的.")
          (Li "用泛等公理以及" (ExRef "13.3") "和" (ExRef "13.4")
              "证明, 对于任意" (&>= $k $-2) ", " $k "-类型的宇宙"
              (MB (&:= $U^<=k (Sigma (Ty $X $Universe) (app (_ $is-trunc $k) $X))))
              "是一个" (@ (&+ $k $1)) "-类型.")
          (Li "证明" $Prop_U "不是一个命题.")
          (Li "证明" $Universe "中集合的宇宙" $Set_U "不是一个集合.")))
   ((Ex "17.2")
    "给出一个类型" $A "上的类型族" $B "的例子, 使得蕴涵"
    (MB (&-> (&neg (pare $BxPi)) (pare (Sigma (Ty $x $A) (&neg (app $B $x))))))
    "不成立.")
   ((Ex "17.3")
    "证明排中律成立当且仅当每个集合都有可判定相等.")
   ((Ex "17.4")
    "考虑一个类型" $A "和一个包含" $A "的泛等宇宙" $Universe ". 构造一个等价"
    (MB (&simeq $A (Sigma (Ty $B (&-> $A $Universe)) (appe $is-contr (Sum $B)))) "."))
   ((Ex "17.5")
    "考虑一个映射" (Ty $f (&-> $A $B)) ". 证明以下各条是等价的:"
    (Enum "i"
          (Li "映射" $f "是满射的.")
          (Li "对于每个集合" $C ", 前复合函数"
              (MB (Ty (&circ $hole $f) (&-> (@ (&-> $B $C)) (@ (&-> $A $C)))))
              "都是一个嵌入."))
    "提示: 要证明 (ii) 蕴涵 (i), 对集合" (&:= $C $Prop_U) "使用这一假设, 其中"
    $Universe "是一个同时包含" $A "和" $B "的泛等宇宙.")
   ((Ex "17.6")
    "(Escardó) 考虑" $Universe "中的一个类型" $A ". 证明看作函数"
    (MB (Ty $Id (&-> $A (@ (&-> $A $Universe)))))
    "的相等类型是一个嵌入.")
   ((Ex "17.7")
    (Enum "a"
          (Li "对于" $Universe "中的任意类型" $A ", 考虑函数"
              (MB (Ty (_ Σ $A) (&-> (@ (&-> $A $Universe)) $Universe)) ",")
              "它把一个由" $Universe "-小的类型构成的族" $B "映到它的" Σ
              "-类型. 证明以下各条是等价的:"
              (Enum "i"
                    (Li "类型" $A "是" $k "-截断的.")
                    (Li "映射" (_ Σ $A) "是" $k "-截断的."))
              "提示: 构造一个等价" (&simeq (app (fib_ (_ Σ $A)) $X) (@ (&-> $X $A))) ".")
          (Li "证明把" (tu0 $A $B) "映到余积" (&+ $A $B) "的映射"
              (Ty (Mo "+") (&-> (&c* $Universe $Universe) $Universe))
              "是0-截断的.")))
   ((Ex "17.8")
    "(Escardó) 考虑一个命题" $P "和一个包含" $P "的宇宙" $Universe
    ". 证明由" (&\|-> $A (Pi (Ty $p $P) (app $A $p))) "给出的映射"
    (MB (Ty (_ Π $P) (&-> (@ (&-> $P $Universe)) $Universe)))
    "是一个嵌入.")
   ((Ex "17.9")
    "考虑两个类型" $A "和" $B ", 以及一个同时包含" $A "和" $B "的宇宙" $Universe
    ". 如果一个" (B "二元对应") (Ty $R (&-> $A (@ (&-> $B $Universe))))
    "满足条件"
    (MB (&:= (app $is-function $R)
             (Pi (Ty $a $A) (appe $is-contr (Sigma (Ty $b $B) (appl $R $a $b))))) ",")
    "就称它是一个" (B "函数") "; 如果由" (&:= (appl (^ $R $op) $b $a) (appl $R $a $b))
    "给出的" (B "反向对应") (Ty (^ $R $op) (&-> $B (@ (&-> $A $Universe))))
    "是函数性的, 就称" $R "是一个" (B "反向函数") "."
    (Enum "a"
          (Li "构造一个等价"
              (MB (&simeq (@ (&-> $A $B))
                          (Sigma (Ty $R (&-> $A (@ (&-> $B $Universe)))) (app $is-function $R))) "."))
          (Li "构造一个等价"
              (MB (&simeq (@ (&simeq $A $B))
                          (Sigma (Ty $R (&-> $A (@ (&-> $B $Universe))))
                                 (&c* (app $is-function $R) (app $is-function (^ $R $op))))) "."))))
   ((Ex "17.10")
    (Enum "a"
          (Li "对于任意" (Ty $k $NN) ", 证明类型"
              (MB (Sigma (Ty $X (BS (&+ $k $1))) (&embed (Fin_ $k) $X)))
              "是可缩的.")
          (Li "更一般地, 对于任意" (Ty (&cm $k $l) $NN) "和任意" $k "-元素类型" $A
              ", 构造一个等价"
              (MB (&simeq (pare (Sigma (Ty $X (BS (&+ $k $l))) (&embed $A $X)))
                          (BS $l)) "."))))
   ((Ex "17.11")
    (Enum "a"
          (Li "对于任意类型" $A ", 构造一个等价"
              (MB (&simeq (U_ $A) (Sigma (Ty $X (U_ (&+ $A $unit))) (Binom $X $unit))) "."))
          (Li "对于任意" (Ty $k $NN) ", 构造一个等价"
              (MB (&simeq (pare (Sigma (Ty $X (BS (&+ $k $1))) $X)) (BS $k)) ".")
              "换言之, 证明配备了一个点的" (@ (&+ $k $1)) "-元素类型的类型等价于"
              $k "-元素类型的类型. 并由此得出: 带点的有限类型的类型等价于有限类型的类型, "
              "即我们有一个等价"
              (MB (&simeq (pare (Sigma (Ty $X $FF) $X)) $FF) "."))))
   ((Ex "17.12")
    (Enum "a"
          (Li "证明对于" (&!= $k $2) ", 类型"
              (MB (Pi (Ty $X (BS $k)) (&-> $X $X)))
              "是可缩的. 并由此得出类型" (Pi (Ty $X (BS $k)) (&simeq $X $X))
              "也是可缩的. 提示: 使用" (ExRef "17.11") ".")
          (Li "证明类型"
              (MB (Pi (Ty $X (BS $2)) (&-> $X $X)))
              "等价于" $Fin_2 ". 并由此得出类型" (Pi (Ty $X (BS $2)) (&simeq $X $X))
              "也等价于" $Fin_2 ".")))
   ((Ex "17.13")
    "考虑一个类型" $A "."
    (Enum "a"
          (Li "回忆" (ExRef "12.14") ", 一个元素" (Ty $a $A) "是孤立的当且仅当映射"
              (Ty (_ $const $a) (&-> $unit $A)) "是一个可判定嵌入. 构造一个等价"
              (MB (&simeq (Binom $A $unit) (Sigma (Ty $a $A) (app $is-isolated $a))) "."))
          (Li "构造一个等价"
              (MB (&simeq (Binom $A $unit)
                          (pare (Sigma (Ty $X $Universe) (&simeq (@ (&+ $X $unit)) $A)))) ".")
              "并由此得出, 泛等宇宙" $Universe "上的映射" (&\|-> $X (&+ $X $unit))
              "是0-截断的.")
          (Li "更一般地, 构造一个等价"
              (MB (&simeq (Binom $A $B)
                          (Sigma (Ty $X (U_ $B)) (Sigma (Ty $Y $Universe)
                                                        (@ (&simeq (&+ $X $Y) $A))))) "."))))
   ((Ex "17.14")
    "对于任意" (Ty (tu0 $X $i) (Binom $A $B)) ", 我们定义"
    (Ty (&:= (&setminus $A (tu0 $X $i)) (tu0 (&setminus $A $X) (&setminus $A $i)))
        (Binom $A $B)) ", 其中"
    (MB (Lines (&:= (&setminus $A $X) (Sigma (Ty $a $A) (&neg (@ (app (fib_ $i) $a)))))
               (&:= (&setminus $A $i) $pr_1)))
    "现在考虑一个有限类型" $X "和两个任意的类型" $A "和" $B ". 构造一个等价"
    (MB (&simeq (^ (@ (&+ $A $B)) $X)
                (Sigma (Ty $k $NN) (Sigma (Ty (tu0 $Y $i) (Binom $X (Fin_ $k)))
                                          (&c* (^ $A $Y) (^ $B (&setminus $X $Y)))))) "."))
   ((Ex "17.15")
    "设" $Universe "是一个泛等的宇宙."
    (Enum "a"
          (Li "考虑一个截面-收缩对"
              (MB (: $A (Arr $i) $X (Arr $r) $A))
              "以及" (Ty $H (&htpy (&circ $r $i) $id)) ". 证明如果" $X "是"
              $Universe "-小的, 那么" $A "也是. 提示: 使用" (ExRef "13.18") ".")
          (Li "考虑两个有居留元的类型" $A "和" $B ". 证明如果积" (&c* $A $B) "是"
              $Universe "-小的, 那么类型" $A "和" $B "也是.")))
   ((Ex "17.16")
    "考虑一个有限类型" $X "和一个包含" $X "的泛等宇宙" $Universe ". 证明" $X
    "的所有收缩核的类型"
    (MB (&:= (app (_ $Retr $Universe) $X)
             (Sigma (Ty $A $Universe) (Sigma (Ty $i (&-> $A $X))
                                             (Sigma (Ty $r (&-> $X $A)) (&htpy (&circ $r $i) $id))))))
    "是有限的.")
   ((Ex "17.17")
    "考虑一个" $k "-截断的类型" $X "和一个包含" $X "的泛等宇宙" $Universe ". 证明" $X
    "的所有收缩核的类型"
    (MB (app (_ $Retr $Universe) $X))
    "是" $k "-截断的.")
   ((Ex "17.18")
    "对于任意类型" $A "和任意" (&>= $k $-1) ", 证明配备了一个满射" (&surj $A $X)
    "的" $k "-截断的类型" $X "的类型"
    (MB (Sigma (Ty $X $U^<=k) (&surj $A $X)))
    "是" $k "-截断的, 尽管类型" $U^<=k "本身是" (@ (&+ $k $1)) "-截断的.")
   ((Ex "17.19")
    (Enum "a"
          (Li "证明对于" (&>= $k $3) ", 类型"
              (MB (Pi (Ty $X (BS $k)) (&embed (@ (&+ $X $X)) (&+ (@ (&c* $X $X)) $unit))))
              "是空的, 尽管不等式" (&<= (&i* $2 $k) (&+ (^ $k $2) $1))
              "对所有" (Ty $k $NN) "成立.")
          (Li "证明类型"
              (MB (Pi (Ty $X (BS $2)) (&embed (@ (&+ $X $X)) (&+ (@ (&c* $X $X)) $unit))))
              "等价于" (Fin_ $8) ".")))
   ((Ex "17.20")
    "对于任意自然数" $n ", 考虑类型"
    (MB (&:= (_ $D~ $n)
             (Sigma (Ty $X (BS $2))
                    (Sigma (Ty $Y (&-> $X $FF))
                           (pare (&simeq (Fin_ $n) (Pi (Ty $x $X) (app $Y $x))))))) ".")
    (Enum "a"
          (Li "证明" (&simeq (_ $D~ $1) (BS $2)) ".")
          (Li "证明" (_ $D~ $n) "是可缩的当且仅当" $n "是素数.")
          (Li "证明" (_ $D~ $n) "是一个集合当且仅当" $n "不是平方数.")))
   ))
