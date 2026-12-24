#lang racket
(provide catl_p8)
(require SMathML "catl_defs.rkt")
;X ⋉ A, the total object of an indexed type
(define $ltimes (Mo "&ltimes;"))
(define-infix*
  (&lx $ltimes))
;⟦J⟧ ≍ E
(define $asympeq (Mo "&asympeq;"))
(define-infix*
  (&asympeq $asympeq))
(define (Den J E) (&asympeq (Sem J) E))
(define (Dn J) (: (Sem J) $dArr))
;judgements: Γ ctxt, σ type [Γ], γ : Γ′ → Γ
(define $ctxt (It "ctxt"))
(define $type (It "type"))
(define (CtxJ G) (split1 G $ctxt))
(define (TyJ s G) (split1 s $type G))
(define (CM g G1 G2) (Of g (&-> G1 G2)))
;A [X], a : A [X]
(define (At A X) (split1 A (bra0 X)))
(define (GAt a A X) (split1 (Of a A) (bra0 X)))
;pullbacks f^*, π_A^*; global sections a ∈_X A
(define $st (Mo "*"))
(define (Pb f) (^ f $st))
(define (PbA f A) (: (Pb f) A))
(define (PiS A) (_^ $pi A $st))
(define (GS a X A) (: a (_ $in X) A))
;Type_𝒞(X), Obj_𝒞, 𝒞ℓ(Th)
(define $Type (It "Type"))
(define (Type_ C X) (app (_ $Type C) X))
(define (TypeC X) (Type_ $Cc X))
(define $Obj (It "Obj"))
(define $Cl (: $C:script (Mi "&ell;")))
(define $ClTh (app $Cl $Th))
(define (TypeCl X) (Type_ $ClTh X))
;Π, λ, ap (syntax) and ap, cur (structure)
(define $ap:sf (Sf "ap"))
(define $ap (It "ap"))
(define $cur (It "cur"))
(define (PiT A B) (appl Π A B))
(define (Ap_ A B) (_ $ap (&cm A B)))
(define (Cur g) (app $cur g))
(define (Slice C X) (&/ C X))
(define (LArr f g h) (: f (^^ $--> g) h))
;premises: (Prems (list p ...) ...) stacks rows of premises
(define (Prems . row*)
  (apply Tab "center" (map (lambda (r) (list (apply split8 r))) row*)))
(define (Fig . x*)
  (apply Tab #:attr* '((rowspacing "2.5ex")) "center" (map list x*)))
;frequently used pieces
(define $X^^ (Pr2 $X))
(define Γ_s (_ Γ $s))
(define Γ_F (_ Γ $F))
(define $x:vec (Vec $x))
(define $PiAA^ (PiT $A $A^))
(define $XA (&lx $X $A))
(define (Sig^ x) (app $sigma^ x))
(define $Gx:s (Lst Γ (Of $x $sigma)))
(define (TyA) (Den (TyJ $sigma (bra0 Γ)) (At $A $X)))
(define (TyA^) (Den (TyJ (Sig^ $x) $Gx:s) (At $A^ $XA)))
(define $piApiA (: (Pb (@ (&compose (_ $pi $A^) (_ $pi $A)))) $A))
;figure 11
(define fig-11
  (Fig
   (Txt "上下文")
   (Rule (Den (CtxJ (bra0 $)) $one))
   (Rule (Prems (list (Den (CtxJ Γ) $X) (Den (TyJ $sigma (bra0 Γ)) (At $A $X))))
         (Den (CtxJ (Lst Γ (Of $x $sigma))) (&lx $X $A)))
   (Txt "类型")
   (Rule (Den (CM $gamma Γ Γ_s) (Of $f (&-> $X $X_s)))
         (Den (TyJ (app $s $gamma) (bra0 Γ)) (At (PbA $f $A_s) $X)))
   (Txt "项")
   (Rule (Prems (list (Den (CtxJ Γ) $X) (Den (TyJ $sigma (bra0 Γ)) (At $A $X)))
                (list (Den (TyJ $tau $Gx:s) (At (: (PiS $A) $A) $XA))))
         (Den (InCtx $x $tau $Gx:s)
              (GAt (tupa0 (Id $XA) (Id $XA)) (: (PiS $A) $A) $XA)))
   (Rule (Prems (list (Den (CtxJ Γ) $X) (Den (TyJ $sigma (bra0 Γ)) (At $A $X))
                      (Den (TyJ $sigma^ $Gx:s) (At $A^ $XA)))
                (list (Den (TyJ $tau (Lst Γ (Of $x $sigma) (Of $x^ $sigma^)))
                           (At $piApiA (&lx $X $A $A^)))))
         (Den (InCtx $x $tau (Lst Γ (Of $x $sigma) (Of $x^ $sigma^)))
              (GAt (tupa0 (Id (&lx $X $A $A^)) (_ $pi $A^)) $piApiA (&lx $X $A $A^))))
   (Rule (Prems (list (Den (CM $gamma Γ Γ_F) (Of $f (&-> $X $X_F)))
                      (Den (TyJ $sigma (bra0 Γ)) (At (PbA $f $A_F) $X))))
         (Den (InCtx (app $F $gamma) $sigma (bra0 Γ))
              (GAt (PbA $f $a_F) (PbA $f $A_F) $X)))
   (Txt "上下文态射")
   (Rule (Den (CtxJ Γ) $X)
         (Den (CM (bra0 $) Γ (bra0 $)) (Of (ang0 $) (&-> $X $one))))
   (Rule (Prems (list (Den (CM $gamma Γ^ Γ) (Of $f (&-> $X^ $X)))
                      (Den (TyJ $sigma (bra0 Γ)) (At $A $X)))
                (list (Den (InCtx $M (Subst $sigma $gamma $x:vec) (bra0 Γ^))
                           (GAt $a (PbA $f $A) $X^))))
         (Den (CM (Lst $gamma $M) Γ^ $Gx:s)
              (Of (&compose (@ (&lx $f $A)) $a) (&-> $X^ $XA))))))
;figure 12
(define fig-12
  (Fig
   (Rule (TyJ $sigma (bra0 Γ)) (TyJ (Sig^ $x) $Gx:s)
         (TyJ (PiT $sigma $sigma^) (bra0 Γ)))
   (Rule (InCtx (app $M^ $x) (Sig^ $x) $Gx:s)
         (InCtx (app $lambda $M^) (PiT $sigma $sigma^) (bra0 Γ)))
   (Rule (InCtx $N (PiT $sigma $sigma^) (bra0 Γ)) (InCtx $M $sigma (bra0 Γ))
         (InCtx (appl $ap:sf $N $M) (Sig^ $M) (bra0 Γ)))
   (Rule (InCtx (app $M^ $x) (Sig^ $x) $Gx:s) (InCtx $M $sigma (bra0 Γ))
         (EqCtx (appl $ap:sf (app $lambda $M^) $M) (app $M^ $M) (Sig^ $M) (bra0 Γ)))
   (Rule (InCtx $N (PiT $sigma $sigma^) (bra0 Γ))
         (EqCtx $N (app $lambda (: (@ $x) (appl $ap:sf $N $x))) (PiT $sigma $sigma^) (bra0 Γ)))))
(define catl_p8
  (list
   (H3. "范畴语义" #:id "sec-6.4")
   (P "现在我们给出" $Th "的类型, 项, 上下文和上下文态射在类型范畴" $Cc
      "中的语义的定义. 一般来说, 上下文解释为" $Cc "-对象, 上下文态射解释为" $Cc
      "-态射, 而类型解释为" $Cc "中的索引类型. 项则用索引类型的如下" (Q "全局截面")
      "概念来解释.")
   ((Definition #:id "e-6.4.1")
    "给定类型范畴" $Cc "中的对象" $X ", " $X "-索引类型" (&in $A (TypeC $X))
    "的" (Em "全局截面") "是指" $Cc "中满足" (&= (&compose (_ $pi $A) $a) (Id $X))
    "的态射" (Arr $a $X $XA) ". 我们写"
    (MB (GS $a $X $A))
    "来表示" $a "是" $X "-索引类型" $A "的全局截面. 对于任何态射" (Arr $f $Y $X)
    ", 利用拉回方块" (EqRef "6.5") "的泛性质, 我们得到"
    (MB (GS (PbA $f $a) $Y (PbA $f $A)))
    "其中" (Arr (PbA $f $a) $Y (&lx $Y (PbA $f $A))) "是满足"
    (&= (&compose (_ $pi (PbA $f $A)) (PbA $f $a)) (Id $Y)) "和"
    (&= (&compose (@ (&lx $f $A)) (PbA $f $a)) (&compose $a $f)) "的唯一态射.")
   ((Definition #:id "e-6.4.2")
    "设" $Sg "是如" (Ref "sec-6.1") "中那样的签名. " $Sg "在类型范畴" $Cc "中的一个"
    (Em "结构") "由以下数据指定:"
    (Ul (Li "对于每个取值为类型的函数符号" $s ", 一个" $Cc "-对象" $X_s
            "和一个索引类型" (&in $A_s (TypeC $X_s)) ".")
        (Li "对于每个取值为项的函数符号" $F ", 一个" $Cc "-对象" $X_F ", 一个索引类型"
            (&in $A_F (TypeC $X_F)) ", 以及一个全局截面" (GS $a_F $X_F $A_F) ".")))
   (P (I "表达式的语义.") " 给定这样一个结构, 我们将定义四个关系:"
      (MB (Tab "right center left"
               (list (Sem (CtxJ Γ)) $asympeq $X)
               (list (Sem (TyJ $sigma (bra0 Γ))) $asympeq (At $A $X))
               (list (Sem (InCtx $M $sigma (bra0 Γ))) $asympeq (GAt $a $A $X))
               (list (Sem (CM $gamma Γ^ Γ)) $asympeq (Of $f (&-> $X^ $X)))))
      "其中括在" (Sem $quad) "之中的判断都是良构的, 并且" $X
      "是一个" $Cc "-对象, " (&in $A (TypeC $X)) ", " (GS $a $X $A) ", 而" $f "是" $Cc
      "中从" $X^ "到" $X "的态射. 这些关系由" (Ref "fig-11")
      "中的规则归纳地定义. 在关于上下文态射的第一条规则中, " (Of (ang0 $) (&-> $X $one))
      "表示从" $X "到终对象的唯一态射. 关于变量语义的两条规则使用了下面的配对记号.")
   ((Figure* #:id "fig-11")
    "范畴语义. {译注: 原文中上下文态射的第二条规则的结论写作"
    (&compose (@ (&lx $f $A^)) $a) ", 应为笔误: 由" (Arr $a $X^ (&lx $X^ (PbA $f $A)))
    "可知应为" (&compose (@ (&lx $f $A)) $a) ".}"
    (MB fig-11))
   ((Notation #:id "e-6.4.3")
    "参照拉回方块" (EqRef "6.5") ", 若" (Arr $g $Z $Y) "和" (Arr $h $Z $XA) "是满足"
    (&= (&compose $f $g) (&compose (_ $pi $A) $h)) "的态射, 则"
    (MB (Arr (tupa0 $g $h) $Z (&lx $Y (PbA $f $A))))
    "表示满足" (&= (&compose (_ $pi (PbA $f $A)) (tupa0 $g $h)) $g) "和"
    (&= (&compose (@ (&lx $f $A)) (tupa0 $g $h)) $h)
    "的唯一态射, 其存在性由拉回方块的泛性质保证. 于是举例来说, 在这个记号下, "
    (Ref "e-6.4.1") "中提到的全局截面" (GS (PbA $f $a) $Y (PbA $f $A)) "由态射"
    (Arr (tupa0 (Id $Y) (&compose $a $f)) $Y (&lx $Y (PbA $f $A))) "给出.")
   (P "从" (Ref "fig-11") "中规则的形式显然可见, 它们所定义的关系是" (Em "单值的")
      " (monogenic), 意思是对于判断" $J "以及范畴结构" $E "和" $E^ ", 若"
      (Den $J $E) "且" (Den $J $E^) ", 则在" $Cc "中" (&= $E $E^)
      ". 因此, 给定" $Sg "在" $Cc "中的一个结构, 赋值"
      (MB (Tab "right center left"
               (list Γ $\|-> (Sem (CtxJ Γ)))
               (list (&cm $sigma Γ) $\|-> (Sem (TyJ $sigma (bra0 Γ))))
               (list (&cm $M $sigma Γ) $\|-> (Sem (InCtx $M $sigma (bra0 Γ))))
               (list (&cm $gamma Γ^ Γ) $\|-> (Sem (CM $gamma Γ^ Γ)))))
      "确定了部分函数. 我们写" (Dn $J) "来表示这些部分函数在某个特定的参数" $J
      "处有定义.")
   ((Remark #:id "e-6.4.4")
    $J "为" (InCtx $x $tau (bra0 Δ)) "的情形值得作一些说明, 因为这是" (Sem $J)
    "的定义中最复杂的情形. " (InCtx $x $tau (bra0 Δ)) "的良构性保证了" $x "在" Δ
    "中被赋予了一个类型, 即" Δ "具有" (Lst Γ (Of $x $sigma) Γ^)
    "的形式. 然而, 逻辑中类型相等判断的存在意味着" $sigma "不一定在句法上与" $tau
    "相同. 这就解释了为什么在" (Ref "fig-11") "中关于这一情形的两条规则里出现了关于"
    $tau "的假设. 这两条规则中的第一条处理" (&= Γ^ (bra0 $))
    "的情形, 然后必须反复应用第二条规则来处理一般的" Γ^ ".")
   (P (I "判断的满足.") " 接下来我们定义, 各种形式的判断被类型范畴" $Cc "中" $Sg
      "的一个结构" (Em "满足") "是什么意思."
      (Ul (Li (CtxJ Γ) "被满足当且仅当" (Dn (CtxJ Γ)) ".")
          (Li (TyJ $sigma (bra0 Γ)) "被满足当且仅当" (Dn (TyJ $sigma (bra0 Γ))) ".")
          (Li (InCtx $M $sigma (bra0 Γ)) "被满足当且仅当" (Dn (InCtx $M $sigma (bra0 Γ))) ".")
          (Li (CM $gamma Γ Γ^) "被满足当且仅当" (Dn (CM $gamma Γ Γ^)) ".")
          (Li (&= Γ Γ^) "被满足当且仅当对于某个 (必然唯一的) 对象" $X
              (MB (split4 (Den (CtxJ Γ) $X) (Txt "且") (Den (CtxJ Γ^) $X)) "."))
          (Li (: (&= $sigma $sigma^) (bra0 Γ)) "被满足当且仅当对于某个 (必然唯一的) 对象"
              $X "和" $X "-索引类型" (&in $A (TypeC $X))
              (MB (split4 (Den (TyJ $sigma (bra0 Γ)) (At $A $X)) (Txt "且")
                          (Den (TyJ $sigma^ (bra0 Γ)) (At $A $X))) "."))
          (Li (EqCtx $M $M^ $sigma (bra0 Γ))
              "被满足当且仅当对于某个 (必然唯一的) 对象" $X ", 索引类型"
              (&in $A (TypeC $X)) "以及全局截面" (GS $a $X $A)
              (MB (split4 (Den (InCtx $M $sigma (bra0 Γ)) (GAt $a $A $X)) (Txt "且")
                          (Den (InCtx $M^ $sigma (bra0 Γ)) (GAt $a $A $X))) "."))
          (Li (Of (&= $gamma $gamma^) (&-> Γ Γ^))
              "被满足当且仅当对于" $Cc "中某个 (必然唯一的) 态射" (Arr $f $X^ $X)
              (MB (split4 (Den (CM $gamma Γ^ Γ) (Of $f (&-> $X^ $X))) (Txt "且")
                          (Den (CM $gamma^ Γ^ Γ) (Of $f (&-> $X^ $X)))) "."))))
   (P "设" $Th "是一个依赖类型代数理论. " $Th "在类型范畴" $Cc "中的一个" (Em "模型")
      "是" $Cc "中" $Th "的底层签名的一个结构, 它具有如下性质: 该结构所满足的判断的集合在"
      (Ref "fig-10") "中给出的" $Th "的公理的规则下封闭.")
   ((Theorem #:id "e-6.4.5")
    (B "[可靠性] ") "类型范畴" $Cc "中的一个结构所满足的判断的集合在" (Ref "fig-9")
    "中给出的依赖类型等式逻辑的一般规则下封闭. 因此, 依赖类型代数理论" $Th "在" $Cc
    "中的模型满足所有作为" $Th "的定理的判断.")
   (P "与简单类型等式逻辑的相应结果十分类似, 证明上述定理所用的关键工具是一条刻画代换在范畴语义中的行为的引理:")
   ((Lemma #:id "e-6.4.6")
    (B "[代换的语义] ") "设" (Den (CM $gamma Γ^ Γ) (Of $f (&-> $X^ $X))) ". 则"
    (MB (Tab #:attr* '((columnspacing "1em")) "right center left"
             (list (Den (TyJ $sigma (bra0 Γ)) (At $A $X)) $=>
                   (Den (TyJ (Subst $sigma $gamma $x:vec) (bra0 Γ^)) (At (PbA $f $A) $X^)))
             (list (Den (InCtx $M $sigma (bra0 Γ)) (GAt $a $A $X)) $=>
                   (Den (InCtx (Subst $M $gamma $x:vec) (Subst $sigma $gamma $x:vec) (bra0 Γ^))
                        (GAt (PbA $f $a) (PbA $f $A) $X^)))
             (list (Den (CM $gamma^ Γ^^ Γ^) (Of $f^ (&-> $X^^ $X^))) $=>
                   (: (Den (CM (&compose $gamma $gamma^) Γ^^ Γ) (Of (&compose $f $f^) (&-> $X^^ $X))) (Mo "."))))))
   (P (I "良构理论的泛型模型.") " 设" $Th "是一个依赖类型代数理论, 它在"
      (Ref "e-6.1.3") "的意义下是良构的. 那么分类范畴" $ClTh "包含" $Th
      "的底层签名的一个结构" $G ". " $G "定义如下, 其中我们对结构的各个组成部分使用"
      (Ref "e-6.4.2") "中的记号.")
   (P $Th "的良构性意味着, 对于每个取值为类型的函数符号" $s ", 设其引入公理为"
      (TyJ (app $s $x:vec) (bra0 Γ_s)) ", 则" Γ_s "是一个" $Th "-上下文, 因而确定了"
      $ClTh "的一个对象" $X_s ". 然后定义" $X_s "-索引类型" (&in $A_s (TypeCl $X_s))
      "为由" (app $s $x:vec) "所表示的那个 (因为" (TyJ (app $s $x:vec) (bra0 Γ_s))
      "是" $Th "的定理, 所以它是一个" Γ_s "-索引类型).")
   (P "对于每个取值为项的函数符号" $F ", 设其引入公理为"
      (InCtx (app $F $x:vec) $sigma_F (bra0 Γ_F)) ", " $Th "的良构性意味着"
      (TyJ $sigma_F (bra0 Γ_F)) "是" $Th "的定理. 因此" Γ_F "是一个" $Th
      "-上下文, 从而确定了" $ClTh "的一个对象" (&def= $X_F Γ_F) ". 然后定义" $X_F
      "-索引类型" (&in $A_F (TypeCl $X_F)) "为由" Γ_F "-索引类型" $sigma_F
      "所表示的那个, 并定义全局截面" (GS $a_F $X_F $A_F) "为" $ClTh "中由" $Th
      "-上下文态射" (Of (Lst (Id Γ_F) (app $F $x:vec)) (&--> Γ_F (Lst Γ_F (Of $x $sigma_F))))
      "所表示的态射" (&--> $X_F (&lx $X_F $A_F)) ".")
   (P "结构" $G "具有以下性质:"
      (Ul (Li "对于每个判断" (CtxJ Γ) "和" $ClTh "-对象" $X ", 关系"
              (Den (CtxJ Γ) $X) "成立当且仅当" (CtxJ Γ) "是" $Th "的定理且" $X "是"
              $ClTh "中由" Γ "所表示的对象. {译注: 原文此处写作" (Den Γ $X)
              ", 漏掉了" $ctxt ".}")
          (Li "对于每个判断" (TyJ $sigma (bra0 Γ)) ", 每个对象" $X "以及每个" $X
              "-索引类型" (&in $A (TypeCl $X)) ", 关系" (Den (TyJ $sigma (bra0 Γ)) (At $A $X))
              "成立当且仅当" (TyJ $sigma (bra0 Γ)) "是" $Th "的定理, " $X "是" $ClTh
              "中由" Γ "所表示的对象, 并且" $A "是由" $sigma "所表示的" $X "-索引类型.")
          (Li "对于每个判断" (InCtx $M $sigma (bra0 Γ)) ", 每个对象" $X ", 每个" $X
              "-索引类型" (&in $A (TypeCl $X)) "以及每个全局截面" (GS $a $X $A) ", 关系"
              (Den (InCtx $M $sigma (bra0 Γ)) (GAt $a $A $X)) "成立当且仅当" $X "是"
              $ClTh "中由" Γ "所表示的对象, " $A "是由" $sigma "所表示的" $X
              "-索引类型, 并且" $a "是由" $Th "-上下文态射"
              (Of (Lst (Id Γ) $M) (&--> Γ $Gx:s)) "所表示的全局截面. {译注: 原文此处写作"
              (Den (InCtx $M $sigma (bra0 Γ)) (split1 (&in $a $A) (bra0 $X)))
              ", 按上文的记号应为" (Den (InCtx $M $sigma (bra0 Γ)) (GAt $a $A $X)) ".}")
          (Li "一个相等判断被" $G "满足当且仅当它是" $Th "的定理.")))
   (P "因此" $G "是" $Th "的一个模型, 并且一个判断被这个模型满足当且仅当它是" $Th "的定理.")
   ((Remark #:id "e-6.4.7")
    "良构的依赖类型代数理论" $Th "的分类类型范畴" $ClTh "和泛型模型" $G
    ", 相对于类型范畴的态射的一个合适概念, 具有与" (Ref "e-4.2.5")
    "中对代数理论给出的泛性质类似的泛性质. 要更进一步, 沿着" (Ref "sec-4.3")
    "的思路发展依赖类型代数理论与类型范畴之间的对应, 就必须限制到" (Q "可达的")
    "类型范畴这一子类. 因为注意到, 类型范畴" $Cc "中的对象" $X
    "能够作为某个上下文的解释出现, 仅当对于某个" (&>= $n $0) "存在一列索引类型"
    (MB (&cm (&in $A_1 (TypeC $one)) (&in $A_2 (TypeC (&lx $one $A_1))) $..h
             (&in $A_n (TypeC (&lx $one $A_1 $..c (_ $A (&- $n $1)))))))
    "使得" (&= $X (&lx $one $A_1 $..c $A_n)) ". 若每个" $Cc
    "-对象都有这样的序列, 则称" $Cc "是" (Em "可达的")
    ". 每个分类范畴都有这个性质. 反过来, 若" $Cc "是可达的, 则它等价于某个理论" $Th
    "的" $ClTh ", 这里" $Th "是" $Cc "的某种合适的" (Q "内语言") "中的理论 (参见" (Ref "sec-2.3") ").")
   (H3. "依赖积" #:id "sec-6.5")
   (P "我们所给出的与依赖类型等式逻辑相对应的范畴框架, 可以用来推断各种依赖类型的数据类型构造子所需的范畴结构"
      -- "很像我们在" (Ref "sec-3") "中对简单类型所做的那样. 这里我们只考虑一个例子, "
      "即类型范畴中对应于依赖积的结构. 依赖积类型的形成, 引入, 消去和等式规则在"
      (Ref "fig-12") "中给出. 其中给出了" $beta "转换和" $eta "转换两者的等式规则. 此外还有构造子"
      Π ", " $lambda "和" $ap:sf "的同余规则, 我们将其省略 (参见" (Ref "e-3.0.3") ").")
   (P "若" $Cc "是一个类型范畴, 则拉回方块" (EqRef "6.5") "的存在使我们能够定义切片范畴之间的函子"
      (EqL "6.7" (Of (PiS $A) (&--> (Slice $Cc $X) (Slice $Cc (@ $XA)))))
      "它由沿" (Arr (_ $pi $A) $XA $X) "的拉回给出:")
   ((Figure* #:id "fig-12")
    "依赖积类型的规则."
    (MB fig-12))
   (P (MB (&def= (: (PiS $A) $af (pare (LArr $f $g $f^)))
                 (: (pare (LArr (&lx $f $A)
                                (tupa0 (&compose $g (_ $pi (PbA $f $A))) (&lx $f $A))
                                (&lx $f^ $A))) (Mo "."))))
      "(这个定义用到了" (Ref "e-6.4.3") "中引入的配对记号.) 对称地, 有一个函子"
      (EqL "6.8" (Of (Pb $f) (&--> (TypeC $X) (TypeC $Y))))
      "它由沿" (Arr $f $Y $X) "的拉回诱导:"
      (MB (&def= (: (Pb $f) $af (pare (LArr $A $g $A^)))
                 (: (pare (LArr (PbA $f $A)
                                (tupa0 (_ $pi (PbA $f $A)) (&compose $g (@ (&lx $f $A))))
                                (PbA $f $A^))) (Mo ".")))))
   ((Definition #:id "e-6.5.1")
    "我们说类型范畴" $Cc (Em "有依赖积") ", 是指对于每个" (&in $X (_ $Obj $Cc)) ", "
    (&in $A (TypeC $X)) "以及" (&in $A^ (TypeC $XA)) ", 有一个索引类型"
    (EqL "6.9" (&in $PiAA^ (TypeC $X)))
    "以及" (TypeC $XA) "中的一个态射"
    (EqL "6.10" (Of (Ap_ $A $A^) (&--> (: (PiS $A) $PiAA^) $A^)))
    "满足:"
    (Ul (Li (I "伴随性质.") " " (Arr (_ $pi $PiAA^) (&lx $X $PiAA^) $X)
            "是拉回函子" (EqRef "6.7") "的右伴随在" (Arr (_ $pi $A^) (&lx $X $A $A^) $XA)
            "处的值, 其余单位为" (Ap_ $A $A^) ". 换言之, 对于" $Cc "中任何" (Arr $f $Y $X)
            "以及" (Slice $Cc (@ $XA)) "中的" (Arr $g (app (PiS $A) $f) (_ $pi $A^))
            ", 存在" (Slice $Cc $X) "中唯一的态射"
            (MB (Arr (Cur $g) $f (_ $pi $PiAA^)))
            "满足" (&= (&compose (Ap_ $A $A^) (app (PiS $A) (Cur $g))) $g) ".")
        (Li (I "严格性质.") " 对于" $Cc "中任何态射" (Arr $f $Y $X) ":"
            (MB (Tab "right center left"
                     (list (: (Pb $f) $PiAA^) $=
                           (PiT (PbA $f $A) (: (Pb (@ (&lx $f $A))) $A^)))
                     (list (app (Pb (@ (&lx $f $A))) (Ap_ $A $A^)) $=
                           (_ $ap (&cm (PbA $f $A) (: (Pb (@ (&lx $f $A))) $A^))))))
            "这里" (Pb $f) "和" (Pb (@ (&lx $f $A))) "是拉回函子" (EqRef "6.8") "的实例.")))
   (P "为了在这样的类型范畴中指定依赖积类型的范畴语义, 我们给出一些规则, 来扩展"
      (Ref "sec-6.4") "中归纳定义的关系.")
   (P (I "形成")
      (EqL "6.11" (Rule (TyA) (TyA^)
                        (Den (TyJ (PiT $sigma $sigma^) (bra0 Γ)) (At $PiAA^ $X)))))
   (P (I "引入")
      (EqL "6.12" (Rule (Prems (list (TyA) (TyA^))
                               (list (Den (InCtx (app $M^ $x) (Sig^ $x) $Gx:s) (GAt $a^ $A^ $XA))))
                        (Den (InCtx (app $lambda $M^) (PiT $sigma $sigma^) (bra0 Γ))
                             (GAt (Cur $a^) $PiAA^ $X)))))
   (P "注意, 若这条规则的假设是良构的, 则其结论也是良构的. 因为若" (GS $a^ $XA $A^)
      ", 则在" (Slice $Cc (@ $XA)) "中" (Of $a^ (&--> (&= (app (PiS $A) (Id $X)) (Id $XA)) (_ $pi $A^)))
      "; 于是我们可以应用" (Ref "e-6.5.1") "中的" (Em "伴随性质") "构造"
      (Arr (Cur $a^) (Id $X) (_ $pi $PiAA^)) ", 它特别地是" $PiAA^ "的一个全局截面.")
   (P (I "消去")
      (EqL "6.13" (Rule (Prems (list (TyA) (TyA^))
                               (list (Den (InCtx $N (PiT $sigma $sigma^) (bra0 Γ)) (GAt $b $PiAA^ $X))
                                     (Den (InCtx $M $sigma (bra0 Γ)) (GAt $a $A $X))))
                        (Den (InCtx (appl $ap:sf $N $M) (Sig^ $M) (bra0 Γ))
                             (GAt (tupa0 (Id $X) (&compose (Ap_ $A $A^) (tupa0 $a $b)))
                                  (PbA $a $A^) $X)))))
   (P "若这条规则的假设是良构的, 则" (GS $a $X $A) "且" (GS $b $X $PiAA^) ", 即在"
      (Slice $Cc $X) "中" (Arr $a (Id $X) (_ $pi $A)) "且" (Arr $b (Id $X) (_ $pi $PiAA^))
      ". 由于" (&= (&compose (_ $pi $A) $a) (Id $X) (&compose (_ $pi $PiAA^) $b))
      ", 我们可以使用" (Ref "e-6.4.3") "的配对运算构造"
      (MB (: (Arr (tupa0 $a $b) $X (&lx $X $A (: (PiS $A) $PiAA^))) (Mo ".")))
      "由于按定义" (&= (&compose (_ $pi (: (PiS $A) $PiAA^)) (tupa0 $a $b)) $a)
      ", 我们得到" (Slice $Cc (@ $XA)) "中的态射" (Arr (tupa0 $a $b) $a (_ $pi (: (PiS $A) $PiAA^)))
      ", 从而通过复合得到态射" (Arr (&compose (Ap_ $A $A^) (tupa0 $a $b)) $a (_ $pi $A^))
      ". 由于" (&= (&compose $a (Id $X)) $a (&compose (_ $pi $A^) (Ap_ $A $A^) (tupa0 $a $b)))
      " {译注: 原文此处把" (&compose $a (Id $X)) "写作" (&compose $A (Id $X))
      ", 应为笔误.}, 配对运算给出一个态射"
      (MB (Arr (tupa0 (Id $X) (&compose (Ap_ $A $A^) (tupa0 $a $b))) $X (&lx $X (PbA $a $A^))))
      "{译注: 原文此处把" (&lx $X (PbA $a $A^)) "写作" (&lx $X (PbA $a $A))
      ", 应为笔误.} 它与" (_ $pi (PbA $a $A^)) "的复合是" (Id $X) ", 因而是" (PbA $a $A^)
      "的一个全局截面. 因此当上述规则的假设良构时, 其结论也是良构的.")
   (P "利用这些规则, 我们可以把" (Ref "e-6.4.5") "扩展到包含依赖积类型的情形.")
   ((Theorem #:id "e-6.5.2")
    (B "[可靠性] ") "按" (Ref "sec-6.4") "中那样定义判断的满足关系, "
    "那么具有依赖积的类型范畴中的结构所满足的判断的集合在" (Ref "fig-12") "的规则 (以及"
    (Ref "fig-9") "的一般规则) 下封闭.")
   (P "因此, " (Ref "e-6.5.1") "的结构足以可靠地解释依赖积. 另一方面, 它也是必要的, 意思是"
      (Ref "e-6.3.5") "可以如下扩展.")
   ((Proposition #:id "e-6.5.3")
    "若" $Th "是带有依赖积类型的依赖类型等式逻辑中的理论, 则" (Ref "sec-6.2")
    "中构造的分类范畴" $ClTh "是一个具有依赖积的类型范畴.")
   ((proof)
    "参照" (Ref "e-6.5.1") ", 为了定义" (EqRef "6.9") ", 找出判断"
    (MB (split8 (CtxJ Γ) (TyJ $sigma (bra0 Γ)) (TyJ (Sig^ $x) $Gx:s)))
    "使它们是" $Th "的定理, 并且" $X ", " $A "和" $A^ "分别是" Γ ", " $sigma "和"
    (Sig^ $x) "的等价类. 然后取" $PiAA^ "为由" (PiT $sigma $sigma^) "确定的" Γ
    "-索引类型. 这个定义与代表元的选取无关. 态射" (EqRef "6.10") "是由" $Th
    "-上下文态射"
    (MB (Of (Lst (Id Γ) $x (appl $ap:sf $z $x))
            (&--> (Lst Γ (Of $x $sigma) (Of $z (PiT $sigma $sigma^)))
                  (Lst Γ (Of $x $sigma) (Of $x^ (Sig^ $x))))))
    "所表示的那个. {译注: 原文此处把" (Of $x^ (Sig^ $x)) "写作" (Of $x^ (app $sigma $x))
    ", 应为笔误.} 由于" (&= (&compose (_ $pi (Sig^ $x)) (Lst (Id Γ) $x (appl $ap:sf $z $x)))
                             (_ $id $Gx:s))
    ", 这确实诱导出所需种类的态射; 并且" (Ap_ $A $A^) "的定义同样与代表元的选取无关. "
    $PiAA^ "所要求的" (Em "伴随性质") "可以从" (Ref "fig-12") "中的等式规则推出, 而"
    (Em "稳定性质") "则由代换的标准性质得出. {译注: 这里的" (Q "稳定性质")
    " (Stability Property) 指的就是" (Ref "e-6.5.1") "中的" (Q "严格性质")
    " (Strictness Property).}")
   ))
