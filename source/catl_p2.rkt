#lang racket
(provide catl_p2)
(require SMathML "catl_defs.rkt")
;term formers (sans-serif) and the corresponding morphisms (italic)
(define $Inl (Sf "inl"))
(define $Inr (Sf "inr"))
(define $Case (Sf "case"))
(define $Pair (Sf "pair"))
(define $Split (Sf "split"))
(define $Fst (Sf "fst"))
(define $Snd (Sf "snd"))
(define $Proj (Sf "proj"))
(define $Empty (Sf "empty"))
(define $inl (It "inl"))
(define $inr (It "inr"))
(define $case (It "case"))
(define $pair (It "pair"))
(define $split (It "split"))
;ground types
(define $unit (It "unit"))
(define $null (It "null"))
(define $star (Mi "&#8902;"))
(define $zero (Mi "0" #:attr* '((mathvariant "italic"))))
;weak product X ∗ X′
(define $ast (Mo "&lowast;"))
(define-infix*
  (&ast $ast))
;arities in small capitals
(define (Sc s) (Mi s #:attr* '((mathvariant "normal") (style "font-variant: small-caps"))))
(define $Types (Sc "Types"))
(define $Terms (Sc "Terms"))
(define $Arity (Sc "Arity"))
(define $arr (Mo "&#8608;"))
(define (Ar . x*) (apply : (add-between x* $arr)))
;the argument place (−)
(define $blank (Mi "&minus;"))
(define $pblank (par0 $blank))
;{n|n′}_I
(define $bar (Mo "|" #:attr* '((stretchy "false") (lspace "0.1em") (rspace "0.1em"))))
(define (Cp n n^ I) (_ (: $lc0 n $bar n^ $rc0) I))
;a column (f over f′) in big parentheses
(define (ColP a b) (pare (Tab "center" (list a) (list b))))
;meta-language abstraction (x)e
(define (Ab x e) (: (par0 x) e))
;primes and indices
(define $e^^ (Pr2 $e))
(define $N_1^ (Pr $N_1))
(define $N_2^ (Pr $N_2))
(define $M_1^ (Pr $M_1))
(define $M_2^ (Pr $M_2))
(define $X.X^ (&cm $X $X^))
(define $Ss (&cm (Sem $sigma) (Sem $sigma^)))
(define (Inl M) (app (_ $Inl $sigma^) M))
(define (Inr M) (app (_ $Inr $sigma) M))
(define $inl_ (_ $inl $X.X^))
(define $inr_ (_ $inr $X.X^))
(define $Cs (&+ $sigma $sigma^))
(define $Xs (&+ $X $X^))
(define (Ctx . x*) (apply Lst x*))
(define $xs (Of $x $sigma))
(define $xs^ (Of $x^ $sigma^))
(define (Comp . x*) (apply &compose x*))
(define (Tu . x*) (apply tupa0 x*))
(define (Idx f) (@ (&c* $id f)))
(define (Fx g) (@ (&c* g $id)))
(define (Hm . x*) (apply Hom $Cc x*))
(define (Case C N N^) (appl $Case C N N^))
(define (Split P N) (appl $Split P N))
(define (Pair M M^) (appl $Pair M M^))
(define (Proj U N) (appl $Proj U N))
(define catl_p2
  (list
   (H2. "范畴数据类型" #:id "sec-3")
   (P "本章探讨各种类型构造子的范畴处理. 我们把依赖于变量的类型推迟到"
      (Ref "sec-6") "再考虑, 这里集中讨论不带这种依赖的" (Q "简单")
      "类型. 我们将考虑这些类型的可以在等式逻辑范围内表达的性质; "
      "因此, 根据上一章的工作, 我们知道在范畴的层面上必须从一个有有限积的范畴出发, "
      "然后追问它还应当满足什么, 才能为某个特定的类型构造子建模. "
      "我们希望表明, 在上一章的基本框架下, 一个特定类型构造子所需的范畴结构"
      "可以系统地从它的引入, 消去和等式规则推导出来.")
   (P "事实上, 浮现出来的是类型论与范畴结构之间的相互作用. "
      "为了给与一个类型构造子相关联的项形成操作建模, 我们需要范畴中的某些结构; "
      "但是反过来, 通过范畴性质 (通常是伴随性质) 对这些结构的(在同构意义下的)刻画, "
      "有时又会提示我们向逻辑中添加额外的, 在语义上有意义的规则.")
   (H4 "元语言约定")
   (P "我们在本章和后续各章中要考虑的项形成操作会包含各种形式的变量绑定, "
      "以及与之相关的自由变量, 绑定变量和代换的概念. 为了以统一的方式处理这一切, "
      "我们采用Martin-Löf所倡导的" (Q "元数与表达式") "的高阶元语言. "
      "关于这一方法的详细讨论, 见 [Nordström " (Em "et al.") ", 1990, Chapter 3]. "
      "就我们的目的而言, 只需把这个元理论取为带有" $alpha ", " $beta "和" $eta
      "转换的简单类型" $lambda "演算, 它的项称为" (Em "元表达式")
      ". 把元表达式" $e "应用于元表达式" $e^ "的结果记作" (app $e $e^)
      ", 重复的应用如" (app (app $e $e^) $e^^) "简写为" (appl $e $e^ $e^^)
      "; 在某些场合, 应用" (app $e $e^) "会写作" (_ $e $e^)
      ". 元语言中的" $lambda "抽象记作" (Ab $x $e) ", 重复的" $lambda "抽象如"
      (Ab $x (Ab $y $e)) "简写为" (Ab (&cm $x $y) $e) ". 元表达式在" $alpha ", "
      $beta "和" $eta "转换意义下的相等记作" (&equiv $e $e^) ". 因此有"
      (&equiv (Ab $x $e) (Ab $y (par0 (Subst $e $y $x)))) ", "
      (&equiv (app (par0 (Ab $x $e)) $e^) (Subst $e $e^ $x)) "以及"
      (&equiv (Ab $x (par0 (app $e $x))) $e) ".")
   (P "元语言的类型称为" (Em "元数") ". 目前我们假定元数由两个基本元数"
      $Types "和" $Terms "构建而成, 它们分别代表对象语言的类型和对象语言的项这两个句法范畴. "
      "更高的函数元数记作" (Ar $Arity (Pr $Arity)) ". 例如, " (Ar $Types $Terms)
      "就是给每个类型表达式指派一个项表达式的函数的元数. 对于"
      (Ref "sec-2") "中那样的多种类签名" $Sg ", 我们现在把" $Sg "的函数符号" $F "看作元数为"
      (Ar (^ $Terms $n) $Terms) " (" $n "取各种值) 的元常量, 并把种类看作元数为"
      $Types "的元常量. 那一章中所用的可数无穷变量集" $Var "将等同于元数为"
      $Terms "的元变量.")
   (P "在本章中我们始终假定已经给定了这样一个签名" $Sg ". 在范畴论的一侧, "
      $Cc "表示一个至少有有限积的范畴, 并且我们假定已经给定了" $Sg "在" $Cc
      "中的一个结构. 简单类型及其相关的项将在" $Sg "的种类之上构建. 在这种情况下, "
      "更常见的做法是把" $Sg "的种类称为" (Em "基本类型")
      ". 和以前一样, 项和等式只在有为变量指派类型的有限上下文时才予以考虑.")
   ((Remark #:id "e-3.0.1")
    (B "[类型推导的唯一性与类型的唯一性] ")
    "我们将要给出的各种形成上下文中的项和上下文中的等式的规则, 是用来扩充"
    (Ref "sec-2") "给出的等式逻辑的基本规则 (即" (EqRef "2.2") ", " (EqRef "2.4")
    "以及" (EqRef "2.6") "–" (EqRef "2.9")
    ") {译注: 原文此处写作(2.6)–(2.4), 应为笔误.} 的. "
    "新规则保持了这样的性质: 一个类型判断" (InCtx $M $sigma (Ctx Γ))
    "至多有一个推导. 因此它作为" $Cc "中态射"
    (Arr (Sem (: $M (Ctx Γ))) (Sem Γ) (Sem $sigma))
    "的含义可以无歧义地通过对这个推导的结构归纳来定义. 对于"
    (Ref "sec-5") "中考虑的规则也是如此. 只有到" (Ref "sec-6")
    "考虑依赖类型论的时候, 这一性质才会失效, 那时就必须对范畴语义采取更谨慎的处理. "
    "我们也会注意保持可推导的类型判断" (InCtx $M $sigma (Ctx Γ)) "的如下性质: "
    $sigma "由项" $M "和上下文" Γ "唯一确定. 这就是为什么在下面给出的句法中, "
    "无交并类型, 函数类型和列表类型的引入项带有类型下标.")
   ((Remark #:id "e-3.0.2")
    (B "[隐式上下文] ")
    "为了让规则的陈述不那么繁杂, 从现在起我们采用如下约定: "
    "如果上下文的左边一部分为一条规则中的所有判断所共有, 那么就不写出它. "
    "例如, 下面的规则" (EqRef "3.2") "实际上是下式的简写"
    (MB (Rule (InCtx $C $Cs (Ctx Γ))
              (InCtx (app $N $x) $tau (Ctx Γ $xs))
              (InCtx (app $N^ $x^) $tau (Ctx Γ $xs^))
              (InCtx (Case $C $N $N^) $tau (Ctx Γ))))
    "{译注: 原文此处把第三个前提的上下文写作" (Ctx Γ (Of $x^ $sigma))
    ", 应为笔误; 规则" (EqRef "3.2") "中的" (Ctx (Of $x^ $sigma)) "同此.}")
   ((Remark #:id "e-3.0.3")
    (B "[同余规则] ")
    "下面将要给出的各种数据类型构造子的引入和消去规则都伴随着同余规则, "
    "它们表达的是项形成构造尊重相等这一事实. 例如, 与" (EqRef "3.1") "和"
    (EqRef "3.2") "对应的同余规则是:"
    (MB (Tab "center"
             (list (split8
                    (Rule (Of (&= $M_1 $M_2) $sigma)
                          (Of (&= (Inl $M_1) (Inl $M_2)) $Cs))
                    (Rule (Of (&= $M_1^ $M_2^) $sigma^)
                          (Of (&= (Inr $M_1^) (Inr $M_2^)) $Cs))))
             (list (: (Rule (Of (&= $C_1 $C_2) $Cs)
                            (InCtx (&= (app $N_1 $x) (app $N_2 $x)) $tau (Ctx $xs))
                            (InCtx (&= (app $N_1^ $x^) (app $N_2^ $x^)) $tau (Ctx $xs^))
                            (Of (&= (Case $C_1 $N_1 $N_1^) (Case $C_2 $N_2 $N_2^)) $tau))
                      (Mo ".")))))
    "{译注: 原文第二条规则的结论写作" (Of (&= (app (_ $Inl $sigma) $M_1^) (app (_ $Inl $sigma) $M_2^)) $Cs)
    ", 第三条规则的第三个前提写作" (InCtx (&= (app $N_1^ $x) (app $N_2^ $x)) $tau (Ctx $xs))
    ", 结论右边写作" (Case $C_2 $N_2 $N_2) ", 应为笔误.} "
    "在下文中我们不再费力明确地给出这样的同余规则.")
   (H3. "无交并类型" #:id "sec-3.1")
   (P "我们使用中缀记号, 把两个类型" $sigma "和" $sigma^ "的" (Em "无交并") "写作"
      $Cs ", 而不是" (appl (Mo "+") $sigma $sigma^) ". (因此这个类型构造子的元数是"
      (Ar $Types $Types $Types) ".) 引入" $Cs "类型的项的规则是"
      (EqL "3.1" (split8 (Rule (Of $M $sigma) (Of (Inl $M) $Cs))
                         (Rule (Of $M^ $sigma^) (Of (Inr $M^) $Cs))))
      "相应的消去规则是"
      (EqL "3.2" (Rule (Of $C $Cs)
                       (InCtx (app $N $x) $tau (Ctx $xs))
                       (InCtx (app $N^ $x^) $tau (Ctx $xs^))
                       (Of (Case $C $N $N^) $tau))))
   (P "一个有有限积的范畴" $Cc "需要什么样的结构, 才能在这些新的项形成操作存在时定义"
      (Sem (: $M (Ctx Γ))) "? 我们手头已经有了上一章给出的在有有限积的范畴中解释等式逻辑的一般框架. "
      "由于这是这一技术的第一个例子, 我们在应用这个框架时会谨慎一些.")
   (P (I "形成. ") "由于类型" $sigma "被解释为" $Cc "的对象" (&= $X (Sem $sigma))
      ", 我们需要对象上的一个二元运算" (&\|-> $X.X^ $Xs) ", 以便将无交并类型的形成解释为:"
      (MB (&def= (Sem $Cs) (&+ (Sem $sigma) (Sem $sigma^)))))
   (P (I "引入. ") "由于上下文中的项" (InCtx $M $sigma (Ctx Γ)) "被解释为从"
      (&= $I (Sem Γ)) "到" (&= $X (Sem $sigma)) "的态射, 为了解释引入规则"
      (EqRef "3.1") ", 我们需要如下形式的hom集上的函数"
      (MB (split8 (&--> (Hm $I $X) (Hm $I $Xs))
                  (&--> (Hm $I $X^) (Hm $I $Xs))))
      "它们可以分别应用于" (Sem (: $M (Ctx Γ))) "和" (Sem (: $M^ (Ctx Γ)))
      ", 给出" (Inl $M) "和" (Inr $M^) "的解释. 而在句法中, "
      (Em "代换与项的形成可交换") ", 并且代换是由" $Cc "中的复合来解释的, 所以上述函数必须在"
      $I "上是" (Em "自然的") ". 因此由Yoneda引理 (见 [Mac Lane, 1971, III.2]), 存在态射"
      (&--> $X $Xs) "和" (&--> $X^ $Xs)
      ", 它们通过复合诱导出上述hom集上的函数. 所以与对象" $Xs "相关联, 我们需要态射"
      (MB (split4 (Arr $inl_ $X $Xs) (Mtext "和") (Arr $inr_ $X^ $Xs)))
      "{译注: 原文此处把" $inr_ "的定义域写作" $X ", 应为笔误.} 然后就可以定义"
      (MB (Calc #:rel $def=
                (list (Sem (: (Inl $M) (Ctx Γ))) (Comp (_ $inl $Ss) (Sem (: $M (Ctx Γ)))))
                (list (Sem (: (Inr $M^) (Ctx Γ))) (Comp (_ $inr $Ss) (Sem (: $M^ (Ctx Γ)))))))
      "{译注: 原文第二行右边写作" (Comp (_ $inr $Ss) (Sem (: $M (Ctx Γ))))
      ", 应为笔误.}")
   (P (I "消去. ") "现在转向消去规则" (EqRef "3.2") "的解释, 我们需要hom集上如下形式的三元函数"
      (MB (Arr (_ $case $I) (&c* (Hm $I $Xs) (Hm (&c* $I $X) $Y) (Hm (&c* $I $X^) $Y))
               (Hm $I $Y)))
      "并且和以前一样, 由于代换在" $Cc "中是由复合来建模的, 它必须在" $I
      "上是自然的. 这里的自然性是指, 对每个" (Arr $g $I^ $I) ","
      (MB (&= (Comp (appl (_ $case $I) $c $n $n^) $g)
              (appl (_ $case $I^) (Comp $c $g) (Comp $n (Fx $g)) (Comp $n^ (Fx $g))))
          ".")
      "把它应用于" $pi_2 ", " (Comp $n (Fx $pi_1)) "和" (Comp $n^ (Fx $pi_1))
      ", 分别作为" $c ", " $n "和" $n^ ", 得到"
      (MB (&= (appl (_ $case $I) $c $n $n^)
              (Comp (appl (_ $case (&c* $I (@ $Xs))) $pi_2 (Comp $n (Fx $pi_1)) (Comp $n^ (Fx $pi_1)))
                    (Tu $id $c))))
      "因为" (&= (Comp $pi_2 (Tu $id $c)) $c) "且"
      (&= (Comp (Fx $pi_1) (@ (&c* (Tu $id $c) $id))) $id) ". 所以事实上"
      (appl (_ $case $I) $c $n $n^) "可以更基本地表示为复合"
      (Comp (Cp $n $n^ $I) (Tu $id $c)) ", 其中"
      (EqL "3.3" (Arr (Cp $blank $blank $I) (&c* (Hm (&c* $I $X) $Y) (Hm (&c* $I $X^) $Y))
                      (Hm (&c* $I (@ $Xs)) $Y)))
      "是一族在" $I "上自然的函数. 于是" $Case "项的语义变为:"
      (MB (&def= (Sem (: (Case $C $N $N^) (Ctx Γ)))
                 (Comp (Cp (Sem (: (app $N $x) (Ctx Γ $xs)))
                           (Sem (: (app $N^ $x^) (Ctx Γ $xs^)))
                           (Sem Γ))
                       (Tu $id (Sem (: $C (Ctx Γ))))))
          "."))
   (P (I "等式. ") "接下来考虑" $Cs "的等式规则. 首先考虑熟悉的规则:"
      (EqRows
       (list "3.4" (Rule (Of $M $sigma)
                         (InCtx (app $N $x) $tau (Ctx $xs))
                         (InCtx (app $N^ $x^) $tau (Ctx $xs^))
                         (Of (&= (Case (Inl $M) $N $N^) (app $N $M)) $tau)))
       (list "3.5" (Rule (Of $M^ $sigma^)
                         (InCtx (app $N $x) $tau (Ctx $xs))
                         (InCtx (app $N^ $x^) $tau (Ctx $xs^))
                         (Of (&= (Case (Inr $M^) $N $N^) (app $N^ $M^)) $tau)))))
   (P "把" (Sem (: $M (Ctx Γ))) "写作" (Arr $m $I $X) ", "
      (Sem (: $M^ (Ctx Γ))) "写作" (Arr $m^ $I $X^) ", "
      (Sem (: (app $N $x) (Ctx Γ $xs))) "写作" (Arr $n (&c* $I $X) $Y) ", "
      (Sem (: (app $N^ $x^) (Ctx Γ $xs^))) "写作" (Arr $n^ (&c* $I $X^) $Y)
      ", 那么由上可知, " (Sem (: (Case (Inl $M) $N $N^) (Ctx Γ))) "是"
      (Comp (Cp $n $n^ $I) (Tu $id (Comp $inl_ $m))) ", 而"
      (Sem (: (Case (Inr $M^) $N $N^) (Ctx Γ))) "是"
      (Comp (Cp $n $n^ $I) (Tu $id (Comp $inr_ $m^)))
      ". 由给出代换语义的" (Ref "e-2.2.1") ", 我们还有" (Sem (: (app $N $M) (Ctx Γ))) "是"
      (Comp $n (Tu $id $m)) ", 而" (Sem (: (app $N^ $M^) (Ctx Γ))) "是"
      (Comp $n^ (Tu $id $m^))
      ". {译注: 原文此处写作" (Sem (: (Case (Inr $M) $N $N^) (Ctx Γ))) ", "
      (Tu $id (Comp $inr_ $m)) ", " (Sem (: (app $N $M^) (Ctx Γ))) "和"
      (Comp $n^ (Tu $id $m)) ", 应为笔误.} "
      "因此, 只要等式"
      (MB (Calc (list (Comp (Cp $n $n^ $I) (Tu $id (Comp $inl_ $m))) (Comp $n (Tu $id $m)))
                (list (Comp (Cp $n $n^ $I) (Tu $id (Comp $inr_ $m))) (Comp $n^ (Tu $id $m)))))
      "对所有的" $m ", " $n "和" $n^ " (具有适当的定义域和陪域) 成立, 上面描述的" $Cc
      "上用于解释与无交并类型相关联的项的结构对规则" (EqRef "3.4") "和" (EqRef "3.5")
      "就是可靠的. 显然, 为此只需要求对所有" $n "和" $n^ ", 有"
      (EqRows
       (list "3.6" (&= (Comp (Cp $n $n^ $I) (Tu $id $inl_)) $n))
       (list "3.7" (&= (Comp (Cp $n $n^ $I) (Tu $id $inr_)) $n^)))
      "而" (Cp $blank $blank $I) "的自然性保证了, 要使前面两个等式对所有" $m ", " $n "和" $n^
      "成立, " (EqRef "3.6") "和" (EqRef "3.7") "也是必要的.")
   (P "所以我们要求" (Cp $blank $blank $blank) "为自然变换"
      (EqL "3.8" (Tab "left"
                      (list (: (Tu (^ (Idx $inl_) $*) (^ (Idx $inr_) $*)) (Mo ":")))
                      (list (Ind 2 (&--> (Hm (&c* $blank (@ $Xs)) $Y)
                                         (&c* (Hm (&c* $blank $X) $Y) (Hm (&c* $blank $X^) $Y)))))))
      "提供一个自然的左逆, 这个自然变换把" $f "送到"
      (tu0 (Comp $f (Idx $inl_)) (Comp $f (Idx $inr_)))
      ". 如果我们进一步要求它提供双边逆, 使得"
      (EqL "3.9" (&= $f (Cp (Comp $f (Idx $inl_)) (Comp $f (Idx $inr_)) $I)))
      "那么范畴语义对" $Cs "的另一条规则也成为可靠的, 即:"
      (EqL "3.10" (Rule (Of $C $Cs)
                        (InCtx (app $F $z) $tau (Ctx (Of $z $Cs)))
                        (Of (&= (Case $C (Ab $x (app $F (Inl $x))) (Ab $x^ (app $F (Inr $x^))))
                                (app $F $C))
                            $tau)))
      "(回忆一下, 像" (Ab $x (app $F (Inl $x))) "这样的表达式表示元语言中的一个"
      $lambda "抽象.)")
   (P "如果我们把" (EqRef "3.4") "和" (EqRef "3.5") "看作无交并的" (Q $beta "规则")
      ", 那么" (EqRef "3.10") "就是一条" (Q $eta "规则")
      ". 我们将会看到, 如果希望" $Cs "由" $sigma "和" $sigma^
      "在同构意义下刻画, 那么这条规则是必要的.")
   (P "现在取" (EqRef "3.8") "在终对象" $one "处的分量, 并利用典范同构"
      (Of $pi_2 (&cong (&c* $one $pblank) $pblank)) ", 就得到"
      (MB (Arr (Tu (_^ $inl $X.X^ $*) (_^ $inr $X.X^ $*)) (Hm $Xs $Y)
               (&c* (Hm $X $Y) (Hm $X^ $Y))))
      "对每个" $Y "都是双射. 按定义, 这意味着"
      (MB (: $X (^^ $<-- $inl_) $Xs (^^ $--> $inr_) $X^))
      "是" $Cc "中的一个二元余积图. 我们把" (Tu (_^ $inl $X.X^ $*) (_^ $inr $X.X^ $*))
      "在一对态射" (Arr $f $X $Y) ", " (Arr $f^ $X^ $Y) "处的逆双射记作"
      (MB (Arr (ColP $f $f^) $Xs $Y) "."))
   (P "所以我们被引导去要求" $Cc "有二元余积. 但这还不是全部: 我们现在可以把自然双射"
      (EqRef "3.8") "与"
      (MB (&cong (&c* (Hm (&c* $blank $X) $Y) (Hm (&c* $blank $X^) $Y))
                 (Hm (&+ (@ (&c* $blank $X)) (@ (&c* $blank $X^))) $Y)))
      "复合, 从而推出对每个" (&cm $I $X $X^) ", 与典范态射"
      (EqL "3.11" (Arr (&def= $d (ColP (&c* $id $inl_) (&c* $id $inr_)))
                       (&+ (@ (&c* $I $X)) (@ (&c* $I $X^)))
                       (&c* $I (@ $Xs))))
      "的复合诱导出hom集上的双射, 因而由Yoneda引理, " $d "必定是一个同构. 在这种情况下, 我们说在"
      $Cc "中" (Em "二元积对二元余积分配") ", 或者简单地说" $Cc "有" (Em "稳定的")
      "二元余积. 于是构造" (Cp $blank $blank $blank) "把" (Arr $n (&c* $I $X) $Y) "和"
      (Arr $n^ (&c* $I $X^) $Y) "变为"
      (MB (Arr (&def= (Cp $n $n^ $I) (Comp (ColP $n $n^) (^ $d $-1)))
               (&c* $I (@ $Xs)) $Y)))
   (P "像" (Ref "sec-2.2") "中那样定义上下文中的等式在这个更丰富的项集上的满足关系, "
      (Ref "e-2.2.3") " (可靠性定理) 就推广到包含无交并的等式规则, 即: "
      (Em "如果" $Cc "是有有限积和稳定二元余积的范畴, 那么由" $Cc
          "中的一个结构满足的上下文中的等式在由规则" (EqRef "3.4") ", " (EqRef "3.5") "和"
          (EqRef "3.10") "扩充的等式逻辑的规则下封闭")
      ". 和所有由泛性质定义的范畴结构一样, 范畴中的余积在同构意义下是唯一的. "
      "所以我们得到: 在范畴中以全部三条等式规则解释无交并所需的结构本质上是唯一的. "
      "如果我们不希望为第三条等式规则" (EqRef "3.10")
      "建模, 那么我们已经看到, 一个比稳定余积更弱的结构就足够了 -- 只需" $inl_ ", "
      $inr_ "以及一个满足两个等式" (EqRef "3.6") "和" (EqRef "3.7") "的运算"
      (Cp $blank $blank $blank) ", 再加上自然性条件:"
      (MB (&= (Cp (Comp $n (Fx $g)) (Comp $n^ (Fx $g)) $I^)
              (Comp (Cp $n $n^ $I) (Fx $g)))
          ".")
      "(在唯一性规则" (EqRef "3.10") "存在时, 这一自然性是自动成立的.) 然而, 在这种情况下, "
      $Cc "中可能有" $X "和" $X^ "的若干个互不同构的" (Q "无交并")
      ". 换一种说法, 只要包含了第三条等式规则" (EqRef "3.10") ", 无交并的规则就"
      (Em "在双射意义下刻画了这个类型构造子")
      ". 从基础的观点看, 这类观察似乎很重要, 而且它非常自然地产生于逻辑的范畴方法.")
   (P $Cc "中二元余积的稳定性恰好是说, 对每个对象" $I ", 函子"
      (Arr (&c* $I $pblank) $Cc $Cc) "保持二元余积. 由于余积作为余极限, "
      "会被任何有右伴随的函子保持, 所以如果每个" (Arr (&c* $I $pblank) $Cc $Cc)
      "都有右伴随, 稳定性就是自动的. 按定义, 这个右伴随在对象" $X "处的值就是"
      (Em "指数对象") (&-> $I $X) ". 特别地, "
      (Em "如果" $Cc "是笛卡尔闭范畴, 那么" $Cc "中的余积自动是稳定的")
      ", 因为在这种情况下按定义所有指数对象都存在. 我们将在" (Ref "sec-3.3")
      "看到, 指数对象为函数类型建模. 所以如果只关心在高阶的环境中为无交和建模, "
      "那么只需验证范畴中余积的存在性. 下面是一个余积不稳定 (因而没有指数对象) 的范畴的例子.")
   ((Example #:id "e-3.1.1")
    "回忆一下, 完备原子布尔代数和布尔同态的范畴等价于集合与函数的范畴的反范畴. 在"
    $Set "中一般没有"
    (MB (&cong (&+ $I (@ (&c* $X $X^))) (&c* (@ (&+ $I $X)) (@ (&+ $I $X^)))) ".")
    "(例如考虑" (&= $I $X $X^ $one) "的情形.) 因此在集合范畴的反范畴中, 二元余积一般不是稳定的, "
    "因而在完备原子布尔代数的范畴中它们也不稳定. 所以, 即使这个范畴有余积 "
    "(它有所有的小极限和小余极限), 我们也不能在其中可靠地解释无交并类型.")
   ((Remark #:id "e-3.1.2")
    (B "[空类型] ")
    "我们处理了二元无交并类型. 它的" (Q "零元") "版本是空类型" $null ", 规则为:"
    (MB (split8 (Rule (Of $C $null) (Of (app (_ $Empty $tau) $C) $tau))
                (Rule (Of $C $null) (InCtx (app $F $z) $tau (Ctx (Of $z $null)))
                      (Of (&= (app (_ $Empty $tau) $C) (app $F $C)) $tau))))
    "如果" $Cc "有一个" (Em "稳定的始对象") $zero
    ", 那么这些规则可以在" $Cc "中可靠地解释. 这意味着不仅" $zero "是始对象 (即对每个对象"
    $X ", 有唯一的态射" (&--> $zero $X) "), 而且对任意对象" $I ", " (&c* $I $zero)
    "也是始对象. 后一条件等价于要求" (Arr $pi_2 (&c* $I $zero) $zero)
    "是同构. 和以前一样, 如果函子" (Arr (&c* $I $pblank) $Cc $Cc)
    "有右伴随, 这个稳定性条件就自动成立, 因此特别地, 笛卡尔闭范畴中的始对象自动是稳定的.")
   (H3. "积类型" #:id "sec-3.2")
   (P "人们可能会直接下结论, 认为积类型" (&c* $sigma $sigma^) "应当由范畴" $Cc
      "中的二元范畴积来解释, 这是情有可原的. 然而, 正如我们在" (Ref "sec-2") "看到的, "
      $Cc "的有限积结构主要是为了能够解释涉及多个变量的项. 此外, "
      "我们将使用从积的形成和引入规则系统地推导出来的消去规则, "
      "而不是更熟悉的用第一和第二投影表述的形式. (关于这个问题的一般性评论, 见 [Backhouse "
      (Em "et al.") ", 1989].) 尽管如此, 有了包括" (Q "满射配对")
      "规则的类似物在内的一整套等式规则, " $Cc
      "中的二元积恰好就是为积类型建模所需要的. 如果不希望为满射配对规则建模, 那么"
      $Cc "上一个更弱的结构 (在同构意义下不唯一确定) 就足够了.")
   (P "回忆一下, 积类型的引入规则和相应的消去规则是"
      (EqRows
       (list "3.12" (Rule (Of $M $sigma) (Of $M^ $sigma^)
                          (Of (Pair $M $M^) (&c* $sigma $sigma^))))
       (list "3.13" (Rule (Of $P (&c* $sigma $sigma^))
                          (InCtx (appl $N $x $x^) $tau (Ctx $xs $xs^))
                          (Of (Split $P $N) $tau))))
      "(以及相关的同余规则 -- 参见" (Ref "e-3.0.3") "). 通过与"
      (Ref "sec-3.1") "中类似的分析, 可以发现解释这些新的项需要" $Cc "上如下的结构:"
      (Ul (Li "对所有对象" (&cm $X $X^) ", 一个对象" (&ast $X $X^) ";")
          (Li "对所有对象" (&cm $X $X^) ", 一个态射"
              (Arr (_ $pair $X.X^) (&c* $X $X^) (&ast $X $X^)) ";")
          (Li "对所有对象" (&cm $I $X $X^ $Y) ", 一个函数"
              (MB (Arr (_ $split $I) (Hm (&c* $I $X $X^) $Y) (Hm (&c* $I (@ (&ast $X $X^))) $Y)))
              "它在" $I "上是自然的 (即对所有" (Arr $n (&c* $I $X $X^) $Y) "和"
              (Arr $g $I^ $I) ", "
              (&= (app (_ $split $I^) (Comp $n (Fx $g))) (Comp (app (_ $split $I) $n) (Fx $g)))
              "成立).")))
   (P "于是积类型和项在" $Cc "中的语义是:"
      (MB (Calc #:rel $def=
                (list (Sem (&c* $sigma $sigma^)) (&ast (Sem $sigma) (Sem $sigma^)))
                (list (Sem (: (Pair $M $M^) (Ctx Γ)))
                      (Comp (_ $pair $Ss) (Tu (Sem (: $M (Ctx Γ))) (Sem (: $M^ (Ctx Γ))))))
                (list (Sem (: (Split $P $N) (Ctx Γ)))
                      (Comp (app (_ $split (Sem Γ)) (Sem (: (appl $N $x $x^) (Ctx Γ $xs $xs^))))
                            (Tu $id (Sem (: $P (Ctx Γ)))))))))
   (P "积类型的等式规则是:"
      (EqRows
       (list "3.14" (Rule (Of $M $sigma) (Of $M^ $sigma^)
                          (InCtx (appl $N $x $x^) $tau (Ctx $xs $xs^))
                          (Of (&= (Split (Pair $M $M^) $N) (appl $N $M $M^)) $tau)))
       (list "3.15" (Rule (Of $P (&c* $sigma $sigma^))
                          (InCtx (app $N $z) $tau (Ctx (Of $z (&c* $sigma $sigma^))))
                          (Of (&= (Split $P (Ab (&cm $x $x^) (app $N (Pair $x $x^))))
                                  (app $N $P))
                              $tau))))
      "为了使上述语义对" (EqRef "3.14") "可靠, 需要对" $Cc "中每个"
      (Arr $n (&c* $I $X $X^) $Y) ", 有"
      (MB (&= (Comp (app (_ $split $I) $n) (Idx (_ $pair $X.X^))) $n) ".")
      "换言之, 由与" (Idx (_ $pair $X.X^)) "的预复合所诱导的自然变换"
      (EqL "3.16" (Arr (_^ (Idx $pair) $X.X^ $*) (Hm (&c* $blank (@ (&ast $X $X^))) $Y)
                       (Hm (&c* $blank $X $X^) $Y)))
      "应当有由" (&\|-> $n (app (_ $split $I) $n))
      "给出的左逆. 这一条件不足以在同构意义下唯一确定" (&ast $X $X^) ": " $Cc
      "上可能有若干个不同的这种" (Q "弱积") "结构. 然而, 如果我们坚持" (EqRef "3.15")
      "也被满足, 即"
      (MB (&= (app (_ $split $I) (Comp $n (Idx (_ $pair $X.X^)))) $n) ",")
      "那么" (_ $split $blank) "就成为" (EqRef "3.16")
      "的双边逆. 考虑这一自然同构在终对象处的分量, 就有: 与"
      (Arr $pair (&c* $X $X^) (&ast $X $X^))
      "的预复合诱导出hom集上的双射, 因而它本身是一个同构. 因此, "
      "为了解释同时满足两条等式规则的积类型, " $Cc
      "上所需的结构本质上必须就是已有的二元积结构 (所以特别地, 在同构意义下是唯一的). "
      "于是积类型和项在" $Cc "中的语义简化为:"
      (MB (Calc #:rel $def=
                (list (Sem (&c* $sigma $sigma^)) (&c* (Sem $sigma) (Sem $sigma^)))
                (list (Sem (: (Pair $M $M^) (Ctx Γ)))
                      (Tu (Sem (: $M (Ctx Γ))) (Sem (: $M^ (Ctx Γ)))))
                (list (Sem (: (Split $P $N) (Ctx Γ)))
                      (: (Comp (Sem (: (appl $N $x $x^) (Ctx Γ $xs $xs^)))
                               (Tu $id (Sem (: $P (Ctx Γ)))))
                         (Mo "."))))))
   (P "特别地, 可定义的第一和第二投影"
      (MB (Calc #:rel $def=
                (list (app $Fst $z) (Split $z (Ab (&cm $x $x^) $x)))
                (list (app $Snd $z) (Split $z (Ab (&cm $x $x^) $x^)))))
      "在解释之后, 正如人们所希望的那样, 给出第一和第二投影态射:"
      (MB (Calc
           (list (Sem (: (app $Fst $z) (Ctx (Of $z (&c* $sigma $sigma^)))))
                 (Arr $pi_1 (&c* (Sem $sigma) (Sem $sigma^)) (Sem $sigma)))
           (list (Sem (: (app $Snd $z) (Ctx (Of $z (&c* $sigma $sigma^)))))
                 (: (Arr $pi_2 (&c* (Sem $sigma) (Sem $sigma^)) (Sem $sigma^)) (Mo "."))))))
   ((Remark #:id "e-3.2.1")
    (B "[单元素类型] ")
    "二元积类型的" (Q "零元") "版本是单元素类型" $unit
    ", 规则如下 (以及相关的同余规则). 和积类型一样, 我们使用从形成和引入的形式系统地推导出来的, "
    "可能不那么熟悉的消去规则."
    (MB (Tab "center"
             (list (split8 (Rule (Of $star $unit))
                           (Rule (Of $U $unit) (Of $N $tau) (Of (Proj $U $N) $tau))))
             (list (Rule (Of $U $unit) (InCtx (app $N $z) $tau (Ctx (Of $z $unit)))
                         (Of (&= (Proj $U (app $N $star)) (app $N $U)) $tau)))))
    "最后一条规则是规则" (EqRef "3.15") "的类似物 -- 换言之, 它是这个类型的"
    (Q $eta "规则") ". " $unit "的" (Q $beta "规则") " (类似于" (EqRef "3.14") ") 是"
    (MB (Rule (Of $N $tau) (Of (&= (Proj $star $N) $N) $tau)))
    "但很容易看出, 事实上这条规则可以从上面的规则推导出来, 规则"
    (MB (Rule (Of $U $unit) (Of (&= $U $star) $unit)))
    "也是如此. 使用与积类型类似的论证, 可以发现只要" $Cc
    "有终对象, 这些规则就可以在" $Cc "中可靠地解释.")
   ))
