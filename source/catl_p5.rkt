#lang racket
(provide catl_p5)
(require SMathML "catl_defs.rkt")
;propositions and properties
(define $Bot (Mi "&perp;"))
(define (Top_ X) (_ $top X))
(define (Bot_ X) (_ $Bot X))
(define $Cpo (: $C:script (It "po")))
(define $Kl (: $K:script (Mi "&ell;")))
(define (PropC C X) (app (_ $Prop C) X))
(define (PropX X) (PropC $Cc X))
(define $ast (Mo "*" #:attr* '((lspace "0") (rspace "0"))))
(define (Pb f) (^ f $ast))
(define (PbA f A) (ap (Pb f) A))
(define $false (It "false"))
(define $true (It "true"))
(define $amp (Mo "&amp;"))
(define-infix*
  (&amp $amp))
(define $Meet (Mo "&Wedge;" #:attr* '((largeop "true"))))
(define (SetOf a . b*) (cur0 (apply : a (Mo "&mid;") b*)))
(define $hash (Mo "#"))
(define-infix*
  (&hash $hash))
;sequents Φ ⊢ ψ [Γ]
(define (Seq Phi psi [G #f])
  (define s (: Phi $vdash psi))
  (if G (split1 s G) s))
(define (Seqs . x*) (apply &cm x*))
;semantics of a formula or term in context: ⟦φ[Γ]⟧
(define (SemC x G) (Sem x (bra0 G)))
;rules with labels: (Rl (Rn ...) prem ... concl), bi-rules with a double line
(define (Rn . x*)
  (define (tight x)
    (if (and (pair? x) (eq? (car x) 'mo))
        (set-attr* x 'lspace "0" 'rspace "0")
        x))
  (: $lp0 (apply : (map (lambda (x) (if (string? x) (It x) (tight x))) x*)) $rp0))
(define (Rl name . j*)
  (split1 (apply &rule (if (null? (cdr j*)) (cons $ j*) j*)) name))
(define (BiRule prem concl)
  (Mtable #:attr* '((rowlines "solid solid") (rowspacing "0.15ex 0.15ex")
                    (displaystyle "true") (columnalign "center"))
          (Mtr (Mtd prem))
          (Mtr (Mtd (Mspace #:attr* '((height "0.1ex")))))
          (Mtr (Mtd concl))))
(define (BiRl name prem concl)
  (split1 (BiRule prem concl) name))
(define split12 (&split 12))
;recursion theory
(define $pharr (Mo "&rharu;"))
(define $kleq (Mo "&#x224D;"))
(define-infix*
  (&kleq $kleq))
(define (Dfd e) (: e $dArr))
(define $Ksf (Sf "K"))
(define $Ssf (Sf "S"))
(define $Psf (Sf "P"))
(define $P_0sf (_ $Psf $0))
(define $P_1sf (_ $Psf $1))
(define $pr (It "pr"))
(define $PN (app $P $NN))
;common pieces
(define $Gam (Lst (Of $x_1 $sigma_1) $..h (Of $x_n $sigma_n)))
(define $semprod (&c* (Sem $sigma_1) $..c (Sem $sigma_n)))
(define $phi_i (_ $phi $i))
(define Φ^^ (Pr2 Φ))
(define $amp^ (Pr $amp))
(define-infix*
  (&amp^ $amp^))
(define (fYX f) (Arr f $Y $X))
(define $Rsig (&sube $R (&cm $sigma_1 $..h $sigma_n)))
(define catl_p5
  (list
   (H2. "谓词逻辑" #:id "sec-5")
   (P "在前面几章中, 我们考虑了结构的能以等式表达的性质的范畴解释. "
      "现在我们来考虑, 范畴中的一个结构满足能在(一阶)谓词演算中用逻辑联结词和量词表达的性质意味着什么. "
      "如同在" (Ref "sec-3") "中那样, 伴随扮演着重要的角色: 我们将会看到, 命题联结词, 量词和等词都能用它们的伴随性质来刻画. "
      "首先我们建立谓词逻辑及其范畴语义的基本框架.")
   (H3. "公式和相继式" #:id "sec-5.1")
   (P "让我们扩充" (Ref "sec-2") "中考虑的多种类签名的概念, 使其不仅允许种类和函数符号, 也允许"
      (Em "关系符号") $R ". 我们假定每个关系符号都配备了形如" $Rsig
      "的类型, 它同时指出了" $R "可以作用于的项的个数和种类. 在断言一个表达式是给定上下文中给定种类的良构项的形如"
      (EqRef "2.1") "的判断之外, 我们再添加形如"
      (MB (PropCtx $phi (bra0 Γ)))
      "的判断, 它断言表达式" $phi "是上下文" Γ "中的良构公式. 给定签名上的"
      (Em "原子") "公式由规则"
      (EqL "5.1" (: (&rule (split4 (InCtx $M_1 $sigma_1 (bra0 Γ)) $..h (InCtx $M_n $sigma_n (bra0 Γ)))
                           (PropCtx (appl $R $M_1 $..h $M_n) (bra0 Γ)))
                    (Side "(其中" $Rsig ")")))
      "引入, 每个关系符号" $R "都有一条这样的规则. 之后我们会考虑用各种构造命题的运算从原子公式构建起来的复合公式. "
      "这些运算的逻辑性质将通过形如"
      (EqL "5.2" (Seq Φ $psi (bra0 Γ)))
      "的" (Em "相继式") "来指定, 其中" (&= Φ (&cm $phi_1 $..h $phi_n))
      "是一个有限的公式列表, " $psi "是一个公式, 并且判断" (PropCtx $phi_i (bra0 Γ)) "和"
      (PropCtx $psi (bra0 Γ)) "都是可推导的. 相继式" (EqRef "5.2")
      "的预期含义是, " Φ "中所有公式的共同有效性在逻辑上蕴涵公式" $psi "的有效性.")
   (P (Ref "fig-2") "给出了推导相继式的基本的结构规则. 由于我们希望把谓词逻辑看作"
      (Ref "sec-2.1") "中给出的等式逻辑规则的扩展, " (Ref "fig-2") "包含了一条规则"
      (Rn "Subst") ", 它允许在相继式中把一个项代换为一个可证明与之相等的项. 规则"
      (Rn "Weaken") "允许对上下文做弱化. 弱化的另一种可能形式是往相继式的左侧添加公式:"
      (MB (&rule (Seq Φ $psi) (Seq (&cm Φ Φ^) $psi)))
      "由于规则" (Rn "Id") "的形式, 这条规则可以从" (Ref "fig-2")
      "中的规则推导出来. 注意, 在陈述这些规则时, 我们继续沿用" (Ref "e-3.0.2")
      "中确立的约定: 如果上下文的左边部分是一条规则中所有判断所共有的, 那么就不写出来. 因此, 举例来说, 规则"
      (Rn "Subst") "的完整形式其实是"
      (MB (&rule (EqCtx $M $M^ $sigma (bra0 Γ^))
                 (split1 (Seq (app Φ $x) (app $psi $x)) (bra0 (&cm Γ^ (Of $x $sigma) Γ)))
                 (split1 (Seq (app Φ $M) (app $psi $M^)) (bra0 (&cm Γ^ Γ))))))
   ((Figure* #:id "fig-2")
    "结构规则"
    (MB (Lines
         (split12 (Rl (Rn "Contract") (Seq (&cm Φ $psi $psi) $theta) (Seq (&cm Φ $psi) $theta))
                  (Rl (Rn "Exchange") (Seq (&cm Φ $psi $psi^ Φ^) $theta) (Seq (&cm Φ $psi^ $psi Φ^) $theta)))
         (split12 (Rl (Rn "Id") (Seq (&cm Φ $psi) $psi))
                  (Rl (Rn "Cut") (Seq Φ $psi) (Seq (&cm Φ^ $psi) $psi^) (Seq (&cm Φ Φ^) $psi^)))
         (split12 (Rl (Rn "Weaken") (Seq Φ $psi) (Seq Φ $psi (bra0 Γ)))
                  (Rl (Rn "Subst") (Of (&= $M $M^) $sigma)
                      (split1 (Seq (app Φ $x) (app $psi $x)) (bra0 (&cm (Of $x $sigma) Γ)))
                      (split1 (Seq (app Φ $M) (app $psi $M^)) (bra0 Γ)))))))
   (P "让我们扩充" (Ref "sec-2") "中使用的" (Em "理论")
      "概念: 除了种类和带类型的函数符号之外, 允许理论的签名包含带类型的关系符号, 并且允许理论的公理既可以是上下文中的等式, 也可以是相继式. "
      "这样的理论的" (Em "定理") "现在是那些能用" (Ref "fig-1") "和" (Ref "fig-2")
      "中的规则 (再酌情加上下面将要考虑的各种构造命题的运算的规则) 从公理推导出来的判断.")
   (H3. "超教义" #:id "sec-5.2")
   (P "如果判断" (PropCtx $phi $Gam) "在给定的签名上是可推导的, 那么" (cur0 (&cm $x_1 $..h $x_n))
      "包含了公式" $phi "中出现的变量. 直觉上, 这样一个公式" $phi "描述了种类"
      (&cm $sigma_1 $..h $sigma_n) "的积的一个子集. 事实上, 假设我们有该签名的一个取值于集合的结构: "
      "这样的结构给每个种类" $sigma "指派一个集合" (Sem $sigma) ", 给每个函数符号"
      (Arr $F (&cm $sigma_1 $..h $sigma_n) $tau) "指派一个函数" (Arr (Sem $F) $semprod (Sem $tau))
      ", 并给每个关系符号" $Rsig "指派一个子集" (&sube (Sem $R) $semprod)
      ". 于是每个上下文中的公式" (PropCtx $phi $Gam) "都给出了" $semprod "的一个子集, 它由那些使得句子"
      (: $phi (bra0 (&cm (: $a_1 $sl $x_1) $..h (: $a_n $sl $x_n)))) "在经典的Tarski意义下被满足的" $n "元组"
      (tu0 $a_1 $..h $a_n) "组成 (见[Chang and Keisler, 1973, 1.3]). "
      "我们的目标是解释如何推广这种传统的满足关系的概念, 以便在集合范畴之外的范畴中给出上下文中的公式的解释. "
      "要做到这一点, 需要对" (Q "子集") "的概念以及解释逻辑联结词和量词时对子集所做的各种运算进行范畴论的处理. "
      "为此我们将使用由Lawvere [1969, 1970] 开创的" (Q "超教义")
      "方法, 在这种方法中, 对象的" (Q "子集") "是通过范畴上的额外结构抽象地给出的.")
   ((Definition #:id "e-5.2.1")
    "一个" (Em "prop-范畴") $Cc "是一个具有有限积并且配备了以下结构的范畴:"
    (Ul (Li "对于" $Cc "中的每个对象" $X ", 有一个偏序集" (PropX $X) ", 其元素称为" (Em $X "的" $Cc "-性质") ". " (PropX $X) "上的偏序记作" $<= ".")
        (Li "对于" $Cc "中的每个态射" (fYX $f) ", 有一个运算, 它给" $X "的每个" $Cc "-性质" $A
            "指派" $Y "的一个" $Cc "-性质" (PbA $f $A) ", 称为" (Em $A "沿" $f "的拉回")
            ". 这些运算要求是"
            (P (B "单调的: ") "若" (&<= $A $A^) ", 则" (&<= (PbA $f $A) (PbA $f $A^)) ";")
            (P (B "函子性的: ") (&= (PbA $id $A) $A) "且" (&= (app (Pb $g) (PbA $f $A)) (PbA (@ (&compose $f $g)) $A)) "."))))
   (P "因此, 一个prop-范畴无非就是一个具有有限积的范畴" $Cc ", 连同一个从" $Cc
      "到偏序集和单调函数的范畴的反变函子" (PropC $Cc (@ $-)) ". " (PropC $Cc (@ $-))
      "是Lawvere的" (Q "超教义") "的一个特例; 一般的超教义取值于范畴而非偏序集 (并且是伪函子性的而非函子性的). "
      "读者应当注意, " (Q "prop-范畴") "这个术语不是标准的; 事实上, 对于范畴逻辑中用过的各种超教义, 并没有标准的术语.")
   (P "下面是一些来自集合论, domain论和递归论的世界的prop-范畴的重要例子.")
   ((Example #:id "e-5.2.2")
    (B "[子集] ") "集合和函数的范畴" $Set "以显然的方式具有prop-范畴的结构: 取集合" $X "的"
    $Set "-性质为" $X "的普通子集. 给定函数" (fYX $f) ", 运算" (Pb $f) "就是取逆像, 它把子集"
    (&sube $A $X) "映到子集" (&sube (SetOf $y (&in (app $f $y) $A)) $Y) ".")
   ((Example #:id "e-5.2.3")
    (B "[cpo的包含性子集] ") "令" $Cpo "表示这样的范畴: 其对象是具有所有" $omega
    "链的并的偏序集, 其态射是" $omega "连续函数 (即保持" $omega "链的并的单调函数). "
    "这个范畴有积, 由到" $Set "的遗忘函子创建. 我们取" (PropC $Cpo $X) "由" $X "的所有"
    (Em "包含性") "子集组成, 即那些在" $X "中" $omega "链的并之下封闭的子集, 以此使它成为一个prop-范畴. "
    (PropC $Cpo $X) "上的偏序是子集的包含关系. 给定" (fYX $f) ", 由于" $f "是" $omega
    "连续的, " $X "的一个包含性子集沿" $f "的逆像是" $Y "的包含性子集; 这就定义了运算"
    (Arr (Pb $f) (PropC $Cpo $X) (PropC $Cpo $Y)) ".")
   ((Example #:id "e-5.2.4")
    (B "[可实现性] ") "prop-范畴" $Kl "的底层范畴是集合范畴. 对于每个集合" $X ", 偏序集"
    (PropC $Kl $X) "定义如下. 令" (&-> $X $PN) "表示从" $X "到自然数集的幂集的函数的集合. 令"
    $<= "表示这个集合上如下定义的二元关系: " (&<= $p $q) "当且仅当存在一个部分递归函数"
    (Of $phi (: $NN $pharr $NN)) ", 使得对于所有" (&in $x $X) "和" (&in $n $NN) ", 若"
    (&in $n (app $p $x)) ", 则" $phi "在" $n "处有定义并且" (&in (app $phi $n) (app $q $x))
    ". 由于部分递归函数在复合下封闭并且包含恒等函数, " $<= "是传递和自反的, 即它是一个预序. 于是"
    (PropC $Kl $X) "是" (&-> $X $PN) "关于" $<= "生成的等价关系的商; 等价类" (bra0 $p)
    "之间的偏序是由" $<= "诱导的偏序. 给定函数" (fYX $f) ", 运算"
    (Arr (Pb $f) (PropC $Kl $X) (PropC $Kl $Y)) "把" (bra0 $p) "映到" (bra0 (&compose $p $f))
    "; 容易看出它是良定义的, 单调的和函子性的.")
   ((Example #:id "e-5.2.5")
    (B "[子对象] ") "利用对象的" (Em "子对象")
    "这一范畴论概念, 可以得到一类重要的prop-范畴的例子. 回忆一下, 范畴" $Cc "中的态射" (fYX $f)
    "是单态射, 如果对于所有陪域为" $Y "的平行态射对" (&cm $g $h) ", 只要"
    (&= (&compose $f $g) (&compose $f $h)) "就有" (&= $g $h) ". " $Cc "中陪域为" $X
    "的单态射的全体可以这样赋予预序: 声明" (&<= $f (Pr $f)) "当且仅当对于某个(单)态射" $g "有"
    (&= $f (&compose (Pr $f) $g)) ". 于是" $X "的一个子对象就是陪域为" $X "的单态射在由" $<=
    "生成的等价关系下的一个等价类. 如果对于每个" $X ", 这样的等价类只构成一个集合, 那么就说" $Cc "是"
    (Em "良幂的") ".")
   (P "如果" $Cc "具有所有有限极限并且是良幂的, 那么我们可以取" (PropX $X) "为" $X
      "的子对象的集合, 其偏序由" $<= "诱导, 以此使" $Cc "成为一个prop-范畴. 给定" $Cc "中的"
      (fYX $f) ", 子对象上的运算" (Pb $f) "由沿" $f "的拉回诱导. (回忆一下, 单态射的拉回仍是单态射.) 当"
      (&= $Cc $Set) "时, 我们得到一个与上面的" (Ref "e-5.2.2") "同构的例子. (" $Set "中" $X
      "的子对象与" $X "的子集之间有自然的双射.) 但是注意, 对于" (&= $Cc $Cpo)
      ", 在类似的同构下, " (Ref "e-5.2.3") "中的结构挑出的是子对象的一个受限的集合. (并非"
      $Cpo "中" $X "的每个子对象都对应于" $X "的一个包含性子集"
      -- "例如, 考虑由从无序的二元集合到有序的二元集合的恒等函数所确定的子对象.)")
   (P "谓词逻辑的范畴方法的发展, 很大一部分 (例如Makkai和Reyes [1977] 的经典著作) "
      "都把注意力局限在这一类例子中的解释上, 其中(上下文中的)公式被解释为范畴中的子对象.")
   (P "给定一个如" (Ref "sec-5.1") "中那样由种类, 函数符号和关系符号组成的签名" $Sg
      ", prop-范畴" $Cc "中" $Sg "的一个" (Em "结构") "是这样指定的: 给每个种类" $sigma "一个"
      $Cc "中的对象" (Sem $sigma) ", 给每个函数符号" (Arr $F (&cm $sigma_1 $..h $sigma_n) $tau)
      "一个" $Cc "中的态射" (Arr (Sem $F) $semprod (Sem $tau)) ", 并给每个关系符号" $Rsig "一个"
      $Cc "-性质" (&in (Sem $R) (PropC $Cc (@ $semprod))) ". 对于每个上下文" (&= Γ $Gam)
      "以及该签名上使得判断" (PropCtx $phi (bra0 Γ)) "可推导的公式" $phi ", 我们将定义一个" $Cc "-性质"
      (MB (&in (SemC $phi Γ) (PropX (Sem Γ))))
      "其中" (Sem Γ) "表示积" $semprod ". 这个定义将通过对" (PropCtx $phi (bra0 Γ))
      "的推导做归纳给出, 因为推导一个公式在给定上下文中良构的方式至多只有一种. 目前我们只有一条构造公式的规则, 即构造原子公式的规则"
      (EqRef "5.1") ". 为了在这种情况下定义" (SemC $phi Γ) ", 我们用" (Ref "sec-2")
      "中描述的上下文中的项的语义给项" $M_i "指派结构中的含义" (SemC $M_i Γ) ", 然后定义"
      (MB (&def= (SemC (appl $R $M_1 $..h $M_n) Γ)
                 (app (Pb (tupa0 (SemC $M_1 Γ) $..h (SemC $M_n Γ))) (Sem $R))) "."))
   (P "下面的引理是" (Ref "e-2.2.1") "的推论, 后者刻画了范畴语义在项中变量的代换方面的行为.")
   ((Lemma #:id "e-5.2.6")
    (B "[代换和弱化的语义] ") "在上下文中的公式的范畴语义中, 把公式中的变量代换为项被解释为拉回运算. 具体来说, 如果对于"
    (&= $i (&cm $1 $..h $n)) "有" (InCtx $M_i $sigma_i (bra0 Γ)) ", 并且" (PropCtx $phi (bra0 Γ^))
    ", 其中" (&= Γ^ (&cm (Of $x_1 $sigma_1) $..h (Of $x_n $sigma_n))) ", 那么"
    (MB (&= (SemC (@ (Subst $phi (Vec $M) (Vec $x))) Γ)
            (app (Pb (tupa0 (SemC $M_1 Γ) $..h (SemC $M_n Γ))) (SemC $phi Γ^))))
    "其中" (Subst $phi (Vec $M) (Vec $x)) "表示在" $phi "中把" $x_i "同时代换为" $M_i " ("
    (&= $i (&cm $1 $..h $n)) ") 的结果."
    (P "类似地, 上下文的弱化被解释为沿积投影的拉回: 如果" (PropCtx $phi (bra0 Γ)) ", 那么"
       (MB (&= (SemC $phi (&cm Γ (Of $x $sigma))) (app (Pb $pi_1) (SemC $phi Γ))))
       "其中" (Arr $pi_1 (&= (Sem (&cm Γ (Of $x $sigma))) (&c* (Sem Γ) (Sem $sigma))) (Sem Γ))
       "是" $Cc "中的积投影. "
       "{译注: 原文此处写作" (Pb $pi_1) ", 应为笔误.}"))
   (H3. "满足" #:id "sec-5.3")
   (P "假设" (Seq (&cm $phi_1 $..h $phi_n) $psi (bra0 Γ)) "是给定签名" $Sg "上的一个相继式. 给定prop-范畴"
      $Cc "中" $Sg "的一个结构, 这个结构" (Em "满足") "该相继式应当意味着什么? 由于要求"
      (PropCtx $phi_i (bra0 Γ)) "和" (PropCtx $psi (bra0 Γ)) "成立, 我们得到对象" (Sem Γ) "的"
      $Cc "-性质" (SemC $phi_i Γ) "和" (SemC $psi Γ) ". 在" (&= $n $1)
      ", 即相继式只含一个前件公式的情况下, 很自然地把该相继式的满足定义为偏序集" (PropX (Sem Γ)) "中"
      (&<= (SemC $phi_i Γ) (SemC $psi Γ)) "成立. 对于一般情况, 让我们假设每个偏序集" (PropX $X)
      "都配备了一个特别的元素" (Top_ $X) "和一个二元运算" (&\|-> (&cm $A $A^) (&w* $A $A^))
      ". 于是我们可以定义" (Seq Φ $psi (bra0 Γ)) "被满足, 如果"
      (MB (&<= (SemC Φ Γ) (SemC $psi Γ)))
      "其中" (SemC Φ Γ) "通过对列表" Φ "的长度做归纳来定义:"
      (MB (Calc #:rel $def=
                (list (SemC $empty Γ) (Top_ $X))
                (list (SemC (&cm Φ $psi) Γ) (: (&w* (SemC Φ Γ) (SemC $psi Γ)) ".")))))
   (P "我们要求这个满足的定义对于" (Ref "fig-2")
      "中的规则是可靠的: 如果一条规则的假设被满足, 那么结论也应当被满足. 为了让" (Rn "Cut") "在"
      (&= Φ^ $empty) "的情况下可靠, 只需对于所有" (&in (&cm $A $B $C) (PropX $X))
      ", 若" (&<= $A $B) "且" (&<= (&w* (Top_ $X) $B) $C) ", 则" (&<= $A $C) ". 为了让"
      (Rn "Id") "可靠, 只需" (&<= (&w* $A $B) $B) ". 由这两条性质加上" $<=
      "是偏序这一事实, 可以推出" (&= (&w* (Top_ $X) $A) $A) ". 利用这一点, " (Rn "Exchange")
      "的可靠性就相当于要求" (&= (&w* $A $B) (&w* $B $A)) ". 于是我们既有" (&<= (&w* $A $B) $B)
      "又有" (&<= (&= (&w* $A $B) (&w* $B $A)) $A) "; 所以" (&w* $A $B) "是" $A "和" $B
      "的一个下界. 特别地, 对于所有" $A ", " (&<= (&= $A (&w* (Top_ $X) $A)) (Top_ $X))
      ", 所以" (Top_ $X) "是" (PropX $X) "的最大元. 事实上, " (&w* $A $B) "必须是" $A "和" $B
      "的最大下界: 因为" (Rn "Contract") "的可靠性要求对于所有" $C "有" (&<= $C (&w* $C $C))
      "; 而" (Rn "Cut") "的一般形式 (当" Φ^ "非空时) 要求对于所有" (&in (&cm $A $A^ $B $C) (PropX $X))
      ", 若" (&<= $A $B) "且" (&<= (&w* $A^ $B) $C) ", 则" (&<= (&w* $A $A^) $C) ". 后一条性质蕴涵"
      $w* "是单调的, 因此" (&<= $C $A) "和" (&<= $C $B) "蕴涵" (&<= $C (&w* $C $C) (&w* $A $B))
      ". 所以总而言之, 我们需要每个偏序集" (PropX $X) "都有有限交. 但这还不是全部: 鉴于"
      (Ref "e-5.2.6") ", 为了规则" (Rn "Weaken") "和" (Rn "Subst") "的可靠性, 我们还需要这些有限交被"
      $Cc "中的拉回运算" (Pb $f) "保持. 于是我们得到下面的定义.")
   ((Definition #:id "e-5.3.1")
    "一个prop-范畴" $Cc (Em "具有有限交") ", 如果对于" $Cc "中的每个对象" $X ", 偏序集" (PropX $X)
    "具有所有有限交, 并且这些有限交被拉回运算" (Pb $f) "保持. 因此对于每个" $X ", 存在满足"
    (Ul (Li "对于所有" (&in $A (PropX $X)) ", " (&<= $A (Top_ $X)))
        (Li "对于所有" (fYX $f) ", " (&= (app (Pb $f) (Top_ $X)) (Top_ $Y)) ";"))
    "的" (&in (Top_ $X) (PropX $X)) "; 并且对于所有" (&in (&cm $A $B) (PropX $X)) ", 存在满足"
    (Ul (Li "对于所有" (&in $C (PropX $X)) ", " (&<= $C (&w* $A $B)) "当且仅当" (&<= $C $A) "且" (&<= $C $B))
        (Li "对于所有" (fYX $f) ", " (&= (app (Pb $f) (&w* $A $B)) (&w* (PbA $f $A) (PbA $f $B))) "."))
    "的元素" (&in (&w* $A $B) (PropX $X)) "."
    (P "给定" $Cc "中签名" $Sg "的一个结构, 我们说" $Sg "上的相继式" (Seq Φ $psi (bra0 Γ)) "被该结构"
       (Em "满足") ", 如果"
       (EqL "5.3" (&<= (: (_ $Meet (&in $phi Φ)) (SemC $phi Γ)) (SemC $psi Γ)))
       "其中左边表示元素" (SemC $phi Γ) "的(有限)交."))
   (P "推广" (Ref "e-2.2.3") ", 我们有:")
   ((Theorem #:id "e-5.3.2")
    (B "[可靠性] ") "令" $Cc "是一个具有有限交的prop-范畴, 令" $Th "是" (Ref "sec-5.1")
    "意义下的一个理论. 那么" $Cc "中" $Th "的底层签名的任何满足" $Th "的公理的结构也满足它的定理.")
   ((Example #:id "e-5.3.3")
    (Ref "e-5.2.2") "至" (Ref "e-5.2.5") "中的prop-范畴都具有有限交. " $Set " (相应地, " $Cpo
    ") 中的交由子集 (相应地, 包含性子集) 的集合论交集给出" -- "它们显然被拉回运算保持, 因为拉回运算是通过沿函数 (相应地, "
    $omega "连续函数) 取子集的逆像给出的."
    (P $Kl "中的有限交可以如下计算. 选取某个递归双射" (Arr $pr (&c* $NN $NN) $NN)
       ", 并在子集" (&sube (&cm $A $B) $NN) "上定义一个二元运算"
       (MB (&def= (&w* $A $B) (SetOf (appl $pr $n $m) (&in $n $A) (Txt "&nbsp;且&nbsp;") (&in $m $B))))
       "那么可以证明, 对于集合" $X "的任意一对" $Kl "-性质, 比如说由函数" (Arr (&cm $p $q) $X $PN)
       "表示的, " (bra0 $p) "和" (bra0 $q) "在" (PropC $Kl $X) "中的交由函数"
       (&\|-> $n (&w* (app $p $n) (app $q $n))) "表示. 最大元" (&in (Top_ $X) (PropC $Kl $X))
       "由函数" (&\|-> $n $NN) "表示. 由于" $Kl "中的拉回运算" (Pb $f) "是由与" $f
       "预复合给出的, 从这些描述可以清楚地看出有限交被" (Pb $f) "保持.")
    (P "最后, 令" $Cc "是一个具有有限极限的范畴, 并像" (Ref "e-5.2.5") "中那样取对象" $X "的"
       $Cc "-性质为它的子对象, 使之成为一个prop-范畴. 那么顶子对象" (Top_ $X) "由" $X
       "上的恒等态射表示; 显然它在拉回下是稳定的. 给定由单态射, 比如说" (&--> $A $X) ", "
       (&--> $B $X) "表示的两个子对象, 它们的二元交由复合" (&--> (&w* $A $B) $A $X)
       "表示, 其中" (&--> (&w* $A $B) $A) "是" (&--> $B $X) "沿" (&--> $A $X)
       "的范畴论拉回. 范畴中拉回的初等性质保证了这个交运算在拉回下是稳定的."))
   (H3. "命题联结词" #:id "sec-5.4")
   (P "鉴于直觉主义命题逻辑与Heyting代数之间众所周知的联系 (例如见[Dummett, 1977, Chp. 5]), "
      "毫不奇怪, 为了在prop-范畴中为这些命题联结词建模, 我们需要每个偏序集" (PropX $X)
      "都是Heyting代数. 不过, 我们还要求Heyting代数结构被拉回运算" (Pb $f)
      "保持. 这是因为在范畴语义中要用这些运算来解释把公式中的变量代换为项的操作.")
   ((Definition #:id "e-5.4.1")
    "令" $Cc "是一个prop-范畴."
    (Ol #:attr* '((type "i"))
        (Li $Cc (Em "具有有限并") ", 如果对于" $Cc "中的每个对象" $X ", 偏序集" (PropX $X)
            "具有所有有限并, 并且这些有限并被拉回运算" (Pb $f) "保持. 因此对于每个" $X ", 存在满足"
            (Ul (Li "对于所有" (&in $A (PropX $X)) ", " (&<= (Bot_ $X) $A))
                (Li "对于所有" (fYX $f) ", " (&= (app (Pb $f) (Bot_ $X)) (Bot_ $Y)) ";"))
            "的" (&in (Bot_ $X) (PropX $X)) "; 并且对于所有" (&in (&cm $A $B) (PropX $X)) ", 存在满足"
            (Ul (Li "对于所有" (&in $C (PropX $X)) ", " (&<= (&disj $A $B) $C) "当且仅当" (&<= $A $C) "且" (&<= $B $C))
                (Li "对于所有" (fYX $f) ", " (&= (app (Pb $f) (&disj $A $B)) (&disj (PbA $f $A) (PbA $f $B))) "."))
            "的元素" (&in (&disj $A $B) (PropX $X)) ".")
        (Li $Cc (Em "具有Heyting蕴涵") " (也称为" (Q "相对伪补")
            "), 如果它具有有限交 (参见" (Ref "e-5.3.1") "), 并且对于每个对象" $X "以及所有"
            (&in (&cm $A $B) (PropX $X)) ", 存在满足"
            (Ul (Li "对于所有" (&in $C (PropX $X)) ", " (&<= $C (&-> $A $B)) "当且仅当" (&<= (&w* $C $A) $B))
                (Li "对于所有" (fYX $f) ", " (&= (app (Pb $f) (&-> $A $B)) (&-> (PbA $f $A) (PbA $f $B))) "."))
            "的元素" (&in (&-> $A $B) (PropX $X)) ".")))
   (P "给定一个如" (Ref "sec-5.1") "中那样的签名" $Sg ", 考虑由原子公式和命题常量" $false
      "用命题联结词" $amp " (合取), " $disj " (析取) 和" $=> " (蕴涵) 构建起来的复合公式. 形成规则是"
      (EqRows (list "5.4" (&rule $ (PropCtx $false (bra0 Γ))))
              (list "5.5" (: (&rule (split4 (PropCtx $phi (bra0 Γ)) (PropCtx $phi^ (bra0 Γ)))
                                    (PropCtx (&hash $phi $phi^) (bra0 Γ)))
                             (Side "(其中" $hash "是" (&cm $amp $disj $=>) "之一)"))))
      "否定" (&neg $phi) "将被看作" (&=> $phi $false) "的缩写; 真" $true "将被看作"
      (&neg $false) "的缩写; 双向蕴涵" (&<=> $phi $phi^) "将被看作"
      (&amp (@ (&=> $phi $phi^)) (@ (&=> $phi^ $phi))) "的缩写.")
   (P "给定具有有限交, 有限并和Heyting蕴涵的prop-范畴" $Cc "中" $Sg
      "的一个结构, 我们可以通过对" (PropCtx $phi (bra0 Γ)) "的推导做归纳, 把上下文中的公式"
      (: $phi (bra0 Γ)) "解释为" $Cc "-性质" (&in (SemC $phi Γ) (PropX (Sem Γ)))
      ". 原子公式像" (Ref "sec-5.3") "中那样解释, 复合公式则解释如下:"
      (MB (Calc #:rel $def=
                (list (SemC $false Γ) (_ $Bot (Sem Γ)))
                (list (SemC (&amp $phi $phi^) Γ) (&w* (SemC $phi Γ) (SemC $phi^ Γ)))
                (list (SemC (&disj $phi $phi^) Γ) (&disj (SemC $phi Γ) (SemC $phi^ Γ)))
                (list (SemC (&=> $phi $phi^) Γ) (&-> (SemC $phi Γ) (SemC $phi^ Γ)))))
      "这样, " (Ref "sec-5.3") "中给出的结构满足相继式的概念就适用于含有命题联结词的相继式了.")
   ((Theorem #:id "e-5.4.2")
    (B "[可靠性] ") "给定具有有限交, 有限并和Heyting蕴涵的prop-范畴" $Cc
    "中的一个结构, 被该结构满足 (参见" (EqRef "5.3") ") 的相继式" (Seq Φ $psi (bra0 Γ))
    "的全体在直觉主义相继式演算的Gentzen自然演绎表述中通常的命题联结词引入和消去规则下封闭, 这些规则列于"
    (Ref "fig-3") "中. "
    "{译注: 原文此处写作" (Q "introduction and elimination introduction rules")
    ", 后一个introduction应为笔误.}")
   (P "回忆一下, 偏序集" $P:script "可以看作一个范畴, 其对象是" $P:script
      "的元素, 其态射是序关系的实例. 从这个观点看, 交, 并和Heyting蕴涵都是伴随函子的实例. 取"
      $n "个元素的交 (相应地, 并) 的运算是对角函子" (&--> $P:script (^ $P:script $n))
      "的右 (相应地, 左) 伴随; 并且给定" (&in $A $P:script) ", Heyting蕴涵运算"
      (Arr (&-> $A (@ (Mo "&minus;"))) $P:script $P:script) "是"
      (Arr (&w* (@ (Mo "&minus;")) $A) $P:script $P:script) "的右伴随. "
      (Ref "fig-4") "给出了直觉主义命题联结词的规则的另一种表述, 它反映了这种伴随的表述. 这些规则具有形式"
      (MB (BiRule (Txt "若干相继式") (Txt "相继式")))
      "一个相继式的集合在这样一条" (Q "双向规则")
      "下封闭, 是指该集合包含双线之上的相继式当且仅当它包含双线之下的相继式; 因此这样一条规则是若干条"
      (Q "单向") "规则的缩写.")
   ((Figure* #:id "fig-3")
    "直觉主义命题联结词的自然演绎规则"
    (MB (Lines
         (Rl (Rn $false "-Elim") (Seq Φ $false) (Seq Φ $psi))
         (split8 (Rl (Rn $amp "-Intr") (Seq Φ $psi) (Seq Φ^ $psi^) (Seq (&cm Φ Φ^) (&amp $psi $psi^)))
                 (Rl (Rn $amp (_ (It "-Elim") $1)) (Seq Φ (&amp $psi $psi^)) (Seq Φ $psi))
                 (Rl (Rn $amp (_ (It "-Elim") $2)) (Seq Φ (&amp $psi $psi^)) (Seq Φ $psi^)))
         (split12 (Rl (Rn $disj (_ (It "-Intr") $1)) (Seq Φ $psi) (Seq Φ (&disj $psi $psi^)))
                  (Rl (Rn $disj (_ (It "-Intr") $2)) (Seq Φ $psi^) (Seq Φ (&disj $psi $psi^))))
         (Rl (Rn $disj "-Elim") (Seq (&cm Φ $psi) $theta) (Seq (&cm Φ^ $psi^) $theta)
             (Seq Φ^^ (&disj $psi $psi^)) (Seq (&cm Φ Φ^ Φ^^) $theta))
         (split12 (Rl (Rn $=> "-Intr") (Seq (&cm Φ $psi) $psi^) (Seq Φ (&=> $psi $psi^)))
                  (Rl (Rn $=> "-Elim") (Seq Φ (&=> $psi $psi^)) (Seq Φ^ $psi) (Seq (&cm Φ Φ^) $psi^)))))
    "{译注: 原文规则" (Rn $=> "-Elim") "的结论写作" (Seq (&cm Φ Φ^) $psi) ", 应为笔误.}")
   ((Figure* #:id "fig-4")
    (Q "伴随") "形式的直觉主义命题联结词规则"
    (MB (Lines
         (split12 (BiRl (Rn $amp "-Adj") (split4 (Seq Φ $psi) (Seq Φ $psi^)) (Seq Φ (&amp $psi $psi^)))
                  (BiRl (Rn $disj "-Adj") (split4 (Seq (&cm Φ $psi) $theta) (Seq (&cm Φ $psi^) $theta))
                        (Seq (&cm Φ (&disj $psi $psi^)) $theta)))
         (split12 (BiRl (Rn $=> "-Adj") (Seq (&cm Φ $psi) $psi^) (Seq Φ (&=> $psi $psi^)))
                  (BiRl (Rn $false "-Adj") $ (Seq (&cm Φ $false) $psi))))))
   (P "注意, 规则" (Rn $disj "-Adj") "中额外的公式" Φ
      "的存在意味着, 析取的特性不仅仅由二元并的左伴随性质刻画" -- "还需要这个伴随具有某种"
      (Q "稳定性") "性质, 在这里就是有限交对有限并的分配律. (可以与" (Ref "sec-3.1")
      "中为正确地建模无交并类型而要求余积稳定的需要相比较.) 在有规则" (Rn $=> "-Adj")
      "的情况下, 这条稳定性性质是自动成立的, 我们本可以不带额外的公式" Φ "来给出这条规则. ("
      (Rn $false "-Adj") "也是一条" (Q "稳定的") "左伴随规则, 但在这种情况下, 稳定性不带来额外的条件.)")
   (P (Ref "e-5.4.2") " (可靠性) 的证明相当于说明" (Ref "fig-3") "中的规则是" (Ref "fig-4")
      "的导出规则. 反过来, 不难证明" (Ref "fig-4") "中规则的(单向版本)是" (Ref "fig-3")
      "的导出规则. 在这个意义下, 两种表述给出了" (Em "可证性")
      " (即在直觉主义命题逻辑中能证明什么) 的等价表述. 然而, 两种表述中" (Em "证明")
      "的结构可能非常不同. 应当注意, 要让伴随表述与" (Ref "fig-3") "的自然演绎表述等价, 在"
      (Ref "fig-4") "中有规则" (Rn "Cut") " (它对应于prop-范畴中" $<= "的传递性) 这一点看来是本质性的"
      -- "这与Gentzen相继式演算表述的情况不同, 后者中的切是可以消除的 (见[Dummett, 1977, 4.3]).")
   ((Remark #:id "e-5.4.3")
    "逻辑构造的范畴处理的一个典型特点是, 它能辨别出哪些构造由其逻辑性质本质上唯一地确定. "
    "伴随函子如果存在, 就在同构意义下唯一. 所以特别地, " (Ref "e-5.3.1") "和" (Ref "e-5.4.1")
    "中的运算如果对" $Cc "存在, 就是唯一确定的. 相应地, " (Ref "fig-4")
    "中的伴随规则清楚地表明, 在可证等价的意义下, 直觉主义联结词由它们的逻辑性质唯一确定. "
    "例如, 一个偏序集上不可能有两个不同的二元交运算; 相应地, 如果" $amp^
    "是另一个满足规则" (Rn $amp "-Adj") "的联结词, 那么对于所有" (&cm $phi $phi^) ", "
    (Seq $empty (&<=> (@ (&amp $phi $phi^)) (@ (&amp^ $phi $phi^)))) "都是可证明的. "
    "逻辑构造的这种唯一性并不总是成立: 例如, Girard的线性逻辑 [1987] 中的指数算子 (!) 就没有这个性质.")
   ((Example #:id "e-5.4.4")
    (Ref "e-5.2.2") "中的prop-范畴" $Set "具有有限交和有限并, 分别由集合论的交集和并集给出 "
    "(它们被拉回运算保持, 因为拉回运算是通过沿函数取逆像给出的). 事实上, 每个" (PropC $Set $X)
    "都是一个布尔代数, 所以公式的范畴语义对于经典命题逻辑是可靠的. 这个语义与通常的集合论语义一致, 即子集"
    (&sube (SemC $phi (&cm (Of $x_1 $sigma_1) $..h (Of $x_n $sigma_n))) $semprod) "由那些使得句子"
    (: $phi (bra0 (&cm (: $a_1 $sl $x_1) $..h (: $a_n $sl $x_n)))) "在经典的Tarski意义下被满足的" $n "元组" (tu0 $a_1 $..h $a_n)
    "组成 (见[Chang and Keisler, 1973, 1.3]).")
   ((Example #:id "e-5.4.5")
    "再来看" (Ref "e-5.2.3") "中的prop-范畴" $Cpo ", 首先注意到每个偏序集" (PropC $Cpo $X)
    "确实具有交, 并和Heyting蕴涵. 交 (即使是无穷的) 由集合论的交集给出. 有限并由集合论的并集给出. 包含性子集"
    (&in (&cm $A $B) (PropC $Cpo $X)) "的Heyting蕴涵" (&-> $A $B) "由" $X "的所有包含"
    (&= (: $A (Mo "&setminus;") $B) (SetOf (&in $x $X) (&!in $x $A) (Txt "&nbsp;或&nbsp;") (&in $x $B)))
    "的包含性子集的交集给出."
    (P "沿" $omega "连续函数" (fYX $f) "取包含性子集的逆像的运算" (Pb $f) "保持交和有限并, 但它"
       (Em "不") "保持Heyting蕴涵. (例如, 取" $X "为后继序数" (^ $omega $+) ", " $Y
       "为具有相同元素集合的离散" $omega "-cpo, " $f "为恒等函数; 当" (&= $A (cur0 $omega)) "且"
       (&= $B $empty) "时, 有" (&!= (&= (app (Pb $f) (&-> $A $B)) (app (Pb $f) $X) $Y)
            (&= $omega (&-> (PbA $f $A) (PbA $f $B))))
       ".) 因此, " $Cpo "支持合取和析取的解释, 但不支持蕴涵的解释."))
   ((Example #:id "e-5.4.6")
    (Ref "e-5.2.4") "中的prop-范畴" $Kl "具有有限交, 有限并和Heyting蕴涵. 为了看出这一点, 需要考虑部分递归函数的数值编码. 令"
    (&d* $n $x) "表示把第" $n "个部分递归函数 (在某个标准枚举中) 作用于" $x "的结果 (如果有定义的话). 记号"
    (app (cur0 $n) $x) "是" (&d* $n $x) "的传统写法. 我们常常把" (&d* $n $x) "写成" (: $n $x)
    "; 多重应用" (&d* (@ (&d* $n $x)) $y) "将写成" (: $n $x $y) ", 采用" (&d* (Mo "&minus;") (Mo "&minus;"))
    "向左结合的约定."
    (P "于是对于每个部分递归函数" (Of $phi (: $NN $pharr $NN)) ", 存在某个" (&in $n $NN)
       ", 使得对于所有" (&in $x $NN) "有" (&kleq (: $n $x) (app $phi $x)) ". 这里"
       (Q (&kleq $e (Pr $e))) "意为" (Q (Em (Dfd $e) "当且仅当" (Dfd (Pr $e)) ", 且在此情况下"
                                             (&= $e (Pr $e))))
       ", 而" (Q (Dfd $e)) "意为" (Q (Em "表达式" $e "有定义"))
       ". 对部分递归函数的这种枚举的关键要求是, 部分二元运算" (&\|-> (&cm $n $m) (&d* $n $m))
       "使" $NN "成为一个" (Q "部分组合子代数") -- "即应当存在" (&in (&cm $Ksf $Ssf) $NN)
       ", 使得对于所有" (&in (&cm $x $y $z) $NN) "有"
       (MB (Lines (: (Dfd (: $Ksf $x)) (Txt "&nbsp;且&nbsp;") (&kleq (: $Ksf $x $y) $x))
                  (: (&cm (Dfd (: $Ssf $x)) (Dfd (: $Ssf $x $y))) (Txt "&nbsp;且&nbsp;")
                     (&kleq (: $Ssf $x $y $z) (: $x $z (@ (: $y $z)))))))
       "{译注: 原文第一行写作" (: (Dfd (: $Ksf $x)) (Txt "&nbsp;and&nbsp;") (&kleq (: $Ksf $x) $x))
       ", 后一半应为" (&kleq (: $Ksf $x $y) $x) ".} "
       "特别地, 可以用" $Ksf "和" $Ssf "定义" (&in (&cm $Psf $P_0sf $P_1sf) $NN) ", 使得"
       (&\|-> (tu0 $x $y) (: $Psf $x $y)) "定义了一个递归双射" (&cong (&c* $NN $NN) $NN) ", 其逆为"
       (&\|-> $z (tu0 (: $P_0sf $z) (: $P_1sf $z))) ".")
    (P "现在在子集" (&sube (&cm $A $B) $NN) "上如下定义三个二元运算:"
       (MB (Calc #:rel $def=
                 (list (&w* $A $B) (SetOf (: $Psf $x $y) (&in $x $A) (Txt "&nbsp;且&nbsp;") (&in $y $B)))
                 (list (&disj $A $B) (&union (SetOf (: $P_0sf $x) (&in $x $A)) (SetOf (: $P_1sf $y) (&in $y $B))))
                 (list (&-> $A $B) (SetOf $n (Txt "对于所有" (&in $x $A) ", " (Dfd (: $n $x)) "&nbsp;且&nbsp;" (&in (: $n $x) $B))))))
       "{译注: 原文第二个集合中写作" (&in $y $A) ", 应为" (&in $y $B) ".} "
       "利用部分组合子代数" (tu0 $NN (Mo "&middot;")) "的初等性质, 可以证明, 对于集合" $X
       "的任意一对" $Kl "-性质, 比如说由函数" (Arr (&cm $p $q) $X $PN) "表示的, "
       (bra0 $p) "和" (bra0 $q) "在" (PropC $Kl $X) "中的交由函数" (&\|-> $n (&w* (app $p $n) (app $q $n)))
       "表示. 类似地, 它们的并由函数" (&\|-> $n (&disj (app $p $n) (app $q $n)))
       "表示, 它们的Heyting蕴涵由函数" (&\|-> $n (&-> (app $p $n) (app $q $n)))
       "表示. 最大元和最小元" (&in (&cm (Top_ $X) (Bot_ $X)) (PropC $Kl $X)) "分别由函数"
       (&\|-> $n $NN) "和" (&\|-> $n $empty) "表示. 由于" $Kl "中的拉回运算" (Pb $f) "是由与" $f
       "预复合给出的, 从这些描述可以清楚地看出, 有限交, 有限并和Heyting蕴涵都被" (Pb $f) "保持.")
    (P "所以prop-范畴" $Kl "支持对直觉主义逻辑可靠的命题联结词的解释. 把范畴语义的定义与上面对" $Kl
       "中有限交, 有限并和Heyting蕴涵的描述结合起来, 可以发现这个解释其实就是Kleene对直觉主义命题联结词的"
       (Q "1945可实现性") "解释 (见[Dummett, 1977, 6.2]), 即关系" (Q (&in $n (SemC $phi $)))
       "与关系" (Q (Em $n "实现" $phi)) "一致."))
   ((Remark #:id "e-5.4.7")
    (B "[经典逻辑] ") "往" (Ref "fig-3") "中的规则里添加规则"
    (MB (&rule (Seq Φ (&neg (&neg $psi))) (Seq Φ $psi)))
    "就可以得到经典命题逻辑. 回忆" (&neg $psi) "是" (&=> $psi $false) "的缩写, 于是"
    (SemC (&neg $psi) Γ) "是" (SemC $psi Γ) "在Heyting代数" (PropX (Sem Γ))
    "中的伪补. 为了让上面的规则在" $Cc "中可靠, 我们需要对于每个" (&in $A (PropX $X)) "都有"
    (&<= (&-> (@ (&-> $A (Bot_ $X))) (Bot_ $X)) $A)
    ". 换言之, 每个" $Cc "-性质的伪补都必须真的是一个补. 所以为了得到经典命题逻辑的可靠的 (事实上也是完全的) 语义, "
    "我们要求每个" (PropX $X) "都是布尔代数, 并且每个拉回运算" (Pb $f)
    "都保持有限交和有限并 (因此也保持补).")))
