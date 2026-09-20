#lang racket
(provide thunk:judgmental.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Txt . x*)
  (apply : (map (lambda (x) (if (string? x) (Mtext x) x)) x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define (Lines . x*)
  (apply Tab "left" (map list x*)))
(define (Gram . row*)
  (apply Tab "right center center left" row*))
(define split1 (&split 1))
(define split3 (&split 3))
(define split16 (&split 16))
(define App split1)
;connectives and modalities
(define $impl $sup)
(define $box (set-compact (Mo "&square;")))
(define $diamond (set-compact (Mo "&#9671;")))
(define $○ (set-compact (Mo "○")))
(define (&box x) (: $box x))
(define (&diamond x) (: $diamond x))
(define (&○ x) (: $○ x))
(define $÷ (Mo "&divide;"))
(define $leadsto (Mo "&zigrarr;"))
(define-infix*
  (&impl $impl)
  (&÷ $÷)
  (&leadsto $leadsto))
(define-@lized-op*
  (@impl &impl)
  (@box &box)
  (@diamond &diamond)
  (@○ &○))
(define (Alt . x*)
  (apply : (add-between x* (Mo "|"))))
;judgments
(define $prop (Mi "prop"))
(define $valid (Mi "valid"))
(define $poss (Mi "poss"))
(define $lax (Mi "lax"))
(define (&prop A) (App A $prop))
(define (&true A) (App A $true))
(define (&valid A) (App A $valid))
(define (&poss A) (App A $poss))
(define (&lax A) (App A $lax))
(define $emp (Mi "&middot;"))
(define Γ^ (&prime Γ))
(define Δ^ (&prime Δ))
(define (Vd ctx j) (: ctx $vdash j))
(define (Vd2 D G j) (: (&\; D G) $vdash j))
(define (Vd0 j) (: $vdash j))
(define $vdash^L (^ $vdash $L))
(define $vdash^M (^ $vdash $M))
(define $vdash^C (^ $vdash $C))
;derivations
(define (&rull label . x*)
  (: (apply &rule x*) label))
(define (Ax label j)
  (: (~ #:attr* '((displaystyle "true")) (Mrow) j) label))
(define (Dv d j)
  (Mfrac #:attr* '((linethickness "0") (displaystyle "true")) d j))
(define 𝒟 $D:script)
(define ℰ $E:script)
(define 𝒟^ (&prime $D:script))
(define ℰ^ (&prime $E:script))
(define $ast (Mo "*"))
(define $=>R (_ $xrArr $R))
(define $=>E (_ $xrArr $E))
(define $=>C (_ $xrArr $C))
(define $=>?E (_ (^^ $xrArr (Mo "?")) $E))
(define (Red a arr b) (split3 a arr b))
(define $RE (Mi "RE" #:attr* '((mathvariant "italic"))))
(define $REC (Mi "REC" #:attr* '((mathvariant "italic"))))
(define (RedA over) (_ (^^ $xrArr over) $R))
(define (RedA* over) (_^ (^^ $xrArr over) $R $ast))
(define (ConvA over sub)
  (_^ (if over (^^ $xhArr over) $xhArr) sub $ast))
;rule labels
(define $conj:id (Mi "&and;"))
(define $impl:id (Mi "&sup;"))
(define $box:id (Mi "&square;"))
(define $dia:id (Mi "&#9671;"))
(define $○:id (Mi "○"))
(define $=>:id (Mi "&rArr;"))
(define $E* (^ $E $ast))
(define $I* (^ $I $ast))
(define $conjF (: $conj:id $F))
(define $conjI (: $conj:id $I))
(define $conjE_L (: $conj:id $E_L))
(define $conjE_R (: $conj:id $E_R))
(define $implF (: $impl:id $F))
(define $implI (: $impl:id $I))
(define $implE (: $impl:id $E))
(define $boxF (: $box:id $F))
(define $boxI (: $box:id $I))
(define $boxE (: $box:id $E))
(define $boxE_p (: $box:id $E_p))
(define $boxE_J (: $box:id $E_J))
(define $boxI_1 (: $box:id $I_1))
(define $boxE_1 (: $box:id $E_1))
(define $boxI_2 (: $box:id $I_2))
(define $boxI_3 (: $box:id $I_3))
(define $diaF (: $dia:id $F))
(define $diaI (: $dia:id $I))
(define $diaE (: $dia:id $E))
(define $diaE* (: $dia:id $E*))
(define $○I (: $○:id $I))
(define $○E (: $○:id $E))
(define $○I* (: $○:id $I*))
(define $○E* (: $○:id $E*))
(define $=>I (: $=>:id $I))
(define $=>E: (: $=>:id $E))
(define $hyp (Mi "hyp"))
(define $hyp* (^ $hyp $ast))
(define $mp (Mi "mp"))
(define $nec (Mi "nec"))
;proof terms
(define $Kbox (Mi "box"))
(define $Kdia (Mi "dia"))
(define $Kval (Mi "val"))
(define $Klet (Mi "let"))
(define $Kin (Mi "in"))
(define $Kfst (Mi "fst"))
(define $Ksnd (Mi "snd"))
(define $colon0 (set-compact (Mo ":")))
(define $dcolon0 (set-compact (Mo "::")))
(define (Ty x A) (: x $colon0 A))
(define (Ty2 u A) (: u $dcolon0 A))
(define (Box M) (ap $Kbox M))
(define (Dia E) (ap $Kdia E))
(define (Val e) (ap $Kval e))
(define (Fst M) (ap $Kfst M))
(define (Snd M) (ap $Ksnd M))
(define (Pair M N) (ang0 (&cm M N)))
(define (LetBox u M N) (split1 $Klet (&= (Box u) M) $Kin N))
(define (LetDia x M E) (split1 $Klet (&= (Dia x) M) $Kin E))
(define (LetVal x M E) (split1 $Klet (&= (Val x) M) $Kin E))
(define (Lam x A M) (split1 (: $lambda (Ty x A) $.) M))
(define $lobrk (Mo "&lobrk;" #:attr* '((stretchy "false"))))
(define $robrk (Mo "&robrk;" #:attr* '((stretchy "false"))))
(define $Lang (Mo "&Lang;" #:attr* '((stretchy "false"))))
(define $Rang (Mo "&Rang;" #:attr* '((stretchy "false"))))
(define (Sub N x M) (: (bra0 (&/ N x)) M))
(define (SubV M u N) (: $lobrk (&/ M u) $robrk N))
(define (SubE E x F) (: $Lang (&/ E x) $Rang F))
(define (SubL E x F) (: (ang0 (&/ E x)) F))
(define $lambda_ml (_ $lambda (Mi "ml")))
;translations
(define (Pl x) (^ x $+))
(define (Mn x) (^ x $-))
(define (Sh x) (^ x $sharp))
(define (Tp x) (^ x $top))
(define $flat (Mi "&flat;"))
(define (Fl x) (^ x $flat))
(define (Bt x) (^ x $bottom))
(define (Dl x) (^ x (Mi "$")))
(define (St x) (^ x $ast))
(define (Sh_ x i) (_^ x i $sharp))
(define (Tp_ x i) (_^ x i $top))
(define (Fl_ x i) (_^ x i $flat))
(define (Mn_ x i) (_^ x i $-))
(define (Side . x*) (apply Txt x*))
(define (Rules . r*)
  (MB (apply Tab #:attr* '((rowspacing "1.2em")) "center" (map list r*))))
(define (thunk:judgmental.html)
  (parameterize ([local-entry? #f])
  (TnTmPrelude
   #:title "模态逻辑的判断性重构"
   #:css "styles.css"
   (H1. "模态逻辑的判断性重构")
   (P "Frank Pfenning和Rowan Davies (Carnegie Mellon University计算机科学系). 原文标题为"
      (Q "A Judgmental Reconstruction of Modal Logic")
      ", 载于Mathematical Structures in Computer Science, 2001年; "
      "本译文依据的预印本注明2000年5月收稿.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("judgment / proposition" "判断 / 命题")
     ("evident / evidence" "自明的 / 明证")
     ("verification / meaning explanation" "验证 / 意义解释")
     ("formation / introduction / elimination rule" "形成 / 引入 / 消去规则")
     ("local soundness / local completeness" "局部可靠性 / 局部完全性")
     ("local reduction / local expansion" "局部归约 / 局部展开")
     ("notational definition" "记法定义")
     ("implication" "推出")
     ("hypothetical / categorical judgment" "假言判断 / 直言判断")
     ("antecedent / succedent" "前件 / 后件")
     ("substitution principle" "代换原理")
     ("validity / necessity / possibility" "有效性 / 必然性 / 可能性")
     ("necessary truth / possible truth" "必然真 / 可能真")
     ("internalize" "内化")
     ("necessitation" "必然化")
     ("impredicative" "非直谓的")
     ("strict subformula property" "严格子公式性质")
     ("analytic / synthetic judgment" "分析判断 / 综合判断")
     ("proof term / proof expression" "证明项 / 证明表达式")
     ("context" "语境")
     ("subject reduction / subject expansion" "主体归约 / 主体展开")
     ("congruence relation" "同余关系")
     ("lax logic / lax truth" "松弛逻辑 / 松弛真")
     ("lax modality / lax implication" "松弛模态 / 松弛推出")
     ("monadic metalanguage" "单子元语言")
     ("commuting reduction / commuting conversion" "交换归约 / 交换转换")
     ("derived / admissible rule" "可推导规则 / 可容许规则")
     ("stable value" "稳定值")
     ("intensional type" "内涵类型")
     ("logical framework" "逻辑框架"))
    'align "center")
   (H2 "摘要")
   (P "我们遵循Martin-Löf区分判断与命题的方法论, "
      "重新考察模态逻辑的基础. "
      "我们为必然性与可能性给出了构造性的意义解释, "
      "由此得到一个简单而统一的直觉主义模态逻辑的自然演绎系统, "
      "该系统不会出现其他方案中所存在的反常现象. "
      "我们还给出了松弛逻辑的一种新表述, "
      "并发现松弛模态已经可以用可能性与必然性表达出来. "
      "通过对模态逻辑中证明的计算解释, "
      "我们进一步得到了Moggi的单子元语言 "
      "(monadic metalanguage) 的一种新形式.")
   (H2. "引论")
   (P "在本文中, 我们遵循Martin-Löf (1996) "
      "区分判断与命题的方法论, "
      "重新考察模态逻辑的基础. "
      "我们为必然性 (" $box ") 与可能性 ("
      $diamond ") 给出构造性的意义解释. "
      "这项工作产生了一个简单而统一的"
      "直觉主义模态逻辑自然演绎系统, "
      "它不具有其他方案中出现的那些反常现象. "
      "我们还给出了松弛逻辑 "
      "(Fairtlough和Mendler, 1997) 的一种新表述, "
      "并发现: 只要把松弛模态" (&○ $A)
      "分解为" (&diamond (&box $A))
      ", 把松弛推出" (&=> $A $B)
      "分解为" (&impl (@box $A) $B)
      ", 它其实已经包含在模态逻辑之中. "
      "通过对模态逻辑中证明的计算解释, "
      "我们进一步得到了Moggi的单子元语言 "
      "(Moggi, 1998; 1989; 1991) 的一种新表述, "
      "它综合并系统化了S. Kobayashi (1997) 以及"
      "Benton, Bierman和de Paiva (1998) 此前的工作.")
   (P "在判断这一层面上, 上述展开所需的原始概念少得令人惊讶. "
      "具体而言, 我们只需要假言判断 (hypothetical judgment) 来解释推出, "
      "只需要直言判断 (categorical judgment) 来解释诸模态. "
      "至此, 我们为模态逻辑及其计算解释的构造性理解获得了一个令人满意的基础.")
   (H2. "判断和命题")
   (P "在1983年的锡耶纳讲座 (最终于1996年出版) 中, "
      "Martin-Löf基于对判断与命题这两个概念的清晰区分, 为逻辑给出了一个基础. "
      "他的论证是: 判断即知道, 而一个自明的 (evident) 判断就是一个知识的对象. "
      "证明则是使判断成为自明的东西. 在逻辑中, 我们作出诸如"
      (Q $A "是一个命题") "或" (Q $A "为真")
      "这样的具体判断, 其中后者预设了我们已经知道" $A
      "是一个命题. 知道" (Q $A "是一个命题")
      "意味着知道什么算作" $A "的一个验证 (verification), 而知道"
      (Q $A "为真") "则意味着知道如何去验证" $A
      ". 用他自己的话说 (Martin-Löf, 1996, 第27页):"
      (Blockquote
       (P "一个命题的意义由 [...] 什么算作对它的验证所决定.")))
   (P "这一进路带来了一种明确的概念上的优先次序: "
      "我们首先需要理解判断以及判断之明证 (evidence) 这两个概念, "
      "然后再通过命题以及命题之验证这两个概念来理解真.")
   (P "作为例子, 我们考虑合取的解释. "
      "我们知道, 若" $A "与" $B "都是命题, 则" (&conj $A $B)
      "是一个命题. 作为一条推理规则 (称为合取的形成规则):"
      (MB (&rull $conjF
                 (&prop $A) (&prop $B)
                 (&prop (&conj $A $B)))))
   (P "其意义则通过陈述什么算作" (&conj $A $B)
      "的一个验证来给出. 我们说, 当我们同时拥有"
      $A "与" $B "的验证时, 我们就拥有了" (&conj $A $B)
      "的一个验证. 作为一条推理规则:"
      (MB (&rull $conjI
                 (&true $A) (&true $B)
                 (&true (&conj $A $B))))
      "其中我们预设" $A "与" $B "已知都是命题. "
      "这被称为" (Em "引入规则") ", "
      "该术语来自Gentzen (1935), "
      "他最早表述了一个自然演绎系统. "
      "反过来, 如果我们知道" (&conj $A $B)
      "为真, 我们又知道了什么? 既然"
      (&conj $A $B) "的一个验证由"
      $A "与" $B "二者的验证构成, 我们便知道"
      $A "必定为真且" $B "必定为真. "
      "表述为推理规则 (称为合取的消去规则):"
      (MB (split16
           (&rull $conjE_L
                  (&true (&conj $A $B))
                  (&true $A))
           (&rull $conjE_R
                  (&true (&conj $A $B))
                  (&true $B)))))
   (P "由上面的解释可以清楚地看出, "
      "这两条消去规则是" (Em "可靠的") ": "
      "如果我们用合取的引入规则来定义其意义, 那么当"
      (&conj $A $B) "为真时断定" $A
      "为真就是完全有理据的, 第二条规则同理.")
   (P "可靠性保证了消去规则不会过强. "
      "只要我们对前提中的判断拥有充分的明证, "
      "我们对结论中的判断就也拥有充分的明证. "
      "这一点由一个" (Em "局部归约") "所见证, "
      "它从前提的明证构造出结论的明证."
      (MB (Red (&rull $conjE_L
                      (&rull $conjI
                             (Dv 𝒟 (&true $A)) (Dv ℰ (&true $B))
                             (&true (&conj $A $B)))
                      (&true $A))
               $=>R
               (Dv 𝒟 (&true $A))))
      "对于" $conjE_R "存在一个对称的归约. "
      "我们只考虑每个紧接在某个联结词的引入之后的消去. "
      "因此, 我们把每个这样的模式都可以被归约这一性质称为"
      (Em "局部可靠性") ".")
   (P "对偶的问题, 即消去规则是否足够强, 据我们所知, Martin-Löf并未讨论过. "
      "当然, 对于推出自明判断的规则, 我们永远无法达到" (Q "绝对的")
      "完全性. 但在某些情形下, 消去规则可能显然是不完全的. "
      "例如, 我们可能忽略了合取的第二条消去规则" $conjE_R
      ". 这并不与可靠性相矛盾, 但我们将无法充分利用" (&conj $A $B)
      "为真这一知识. 具体而言, 即使我们知道" (&conj $A $B)
      "为真, 也无法恢复" $B "为真这一知识.")
   (P "一般地, 如果我们可以对一个判断应用某个联结词的消去规则, "
      "恢复足够的知识以允许重构原来的判断, 我们就说这些消去规则是"
      (Em "局部完全的") ". 就合取而言, 只有当我们同时拥有两条消去规则时这才可能."
      (MB (Red (Dv 𝒟 (&true (&conj $A $B)))
               $=>E
               (&rull $conjI
                      (&rull $conjE_L
                             (Dv 𝒟 (&true (&conj $A $B)))
                             (&true $A))
                      (&rull $conjE_R
                             (Dv 𝒟 (&true (&conj $A $B)))
                             (&true $B))
                      (&true (&conj $A $B)))))
      "我们称这一模式为" (Em "局部展开") ", 因为我们为原来的判断得到了更复杂的明证.")
   (P "理解局部完全性的另一种方式是重新审视我们对合取的意义解释. "
      "我们说过, " (&conj $A $B) "的一个验证由" $A "的一个验证和"
      $B "的一个验证构成. 局部完全性蕴含着, 总是可以通过一个局部展开把"
      (&conj $A $B) "的验证变成这种形式.")
   (P "总结一下, 逻辑以判断这一概念为基础, 其中一个自明的判断就是一个知识的对象. "
      "一个判断可以是直接自明的, 或者更典型地, 是间接自明的, 这时明证由一个证明提供. "
      "一个命题的意义由什么算作对它的验证给出. "
      "这被写成逻辑联结词的引入规则的形式, 它们允许我们断定命题何时为真. "
      "与之互补的是消去规则, 它们允许我们从复合命题的知识中获得进一步的知识. "
      "为了对一个联结词有令人满意的意义解释, 它的消去规则应当是局部可靠且局部完全的. "
      "局部可靠性与局部完全性分别由证明的局部归约与局部展开所见证.")
   (P "注意, 还有其他定义意义的方式. 例如, 我们常常通过" (Em "记法定义")
      "来扩充我们的语言. 在直觉主义逻辑中, 否定常常作为一个派生概念给出, 其中"
      (&neg $A) "被视为" (&impl $A $bottom)
      "的记法. 这意味着否定的地位相当弱, 因为它的意义完全依赖于推出和假的意义, "
      "而没有一个独立的解释. 两者不应混淆: 一个联结词的引入规则和消去规则"
      "应当只依赖于判断层面的概念, 而不依赖于其他联结词. "
      "有时 (如否定的情形) 一个联结词既可以被直接解释, 也可以作为记法定义来解释, "
      "而我们可以确立这两种意义是一致的.")
   (H2. "假言判断和推出")
   (P "到目前为止, 我们已经看到了两种判断形式: " (Q $A "是一个命题")
      "和" (Q $A "为真") ". 它们不足以解释推出, 因为我们想说: 只要"
      $B "在" $A "为真时为真, " (&impl $A $B)
      "就为真. 为此我们需要假言判断和假言证明, 它们是新的原始概念. "
      "我们简化Martin-Löf对假言判断的阐述, 预设主项" $A "和" $B
      "已知是命题, 而不把这一点明确写出来.")
   (P "我们把假言判断的一般形式写作"
      (MB (Vd (&cm $J_1 $..h $J_n) $J))
      "它表达" (Q (Em $J ", 假定" $J_1 "至" $J_n))
      "或" (Q (Em $J ", 在假设" $J_1 "至" $J_n "之下"))
      ". 我们也把" (&cm $J_1 $..h $J_n) "称为该假言判断的" (Em "前件")
      ", 把" $J "称为它的" (Em "后件") ".")
   (P "我们通过解释什么构成这样一个假言判断的明证, 即一个假言证明, 来解释其意义. "
      "在上述判断的假言证明中, 我们可以把假设" $J_i
      "当作已知的来使用. 因此, 我们可以用" $J_i "的任意一个推导代换假设"
      $J_i "的各处使用, 得到一个不再依赖于" $J_i
      "的判断. 因而, 在根本上, 假言判断的意义依赖于证明层面上的代换, "
      "即用假设的明证取代对它的使用.")
   (P "我们这里需要的第一种具体的假言判断形式是"
      (MB (Vd (&cm (&true $A_1) $..h (&true $A_n)) (&true $A)))
      "其中我们预设" $A_1 "至" $A_n "以及" $A "都是命题. 我们用" Γ
      "表示上述形式的一集假设. 对这样的假设, 代换原理的特殊情形具有如下形式")
   (P (B "真的代换原理") ": 若" (Vd Γ (&true $A)) "且"
      (Vd (&cm Γ (&true $A)) $J) ", 则" (Vd Γ $J) ".")
   (P "特别地, 我们感兴趣的情形是判断" $J "为" (&true $C)
      "或为一个假言判断" (Vd Γ^ (&true $C))
      ". 在后一种情形下, 迭代的假言判断会被合并, 而代换原理断言: 若"
      (Vd Γ (&true $A)) "且" (Vd (&cm Γ (&true $A) Γ^) (&true $C))
      ", 则" (Vd (&cm Γ Γ^) (&true $C))
      ". 我们还有使用假设的一般规则."
      (MB (Ax $hyp (Vd (&cm Γ (&true $A) Γ^) (&true $A)))))
   (P "我们强调, 代换原理不应被视为一条推理规则, "
      "而应被视为定义假言判断的一个性质, 我们在设计形式系统时使用它. "
      "因此, 对于我们设计的任何联结词与推理规则系统, 它都应当成立. "
      "例如, 假设规则的正确性可以从代换原理看出: 只需把未使用的假设添加到第一个推导中. "
      "在本文中, 我们不讨论假设集合的结构性质 (如弱化, 交换或收缩) 的细节.")
   (P "现在我们可以在命题层面上解释推出的意义了. 首先是形成规则:"
      (MB (&rull $implF (&prop $A) (&prop $B) (&prop (&impl $A $B))))
      "我们遵循推出向右结合的通常约定, 因此" (&impl $A $B $C)
      "表示" (&impl $A (@impl $B $C)) ". " (&impl $A $B)
      "的意义由什么算作对它的验证给出. 我们说, 若" $B "在假设" $A
      "之下为真, 则" (&impl $A $B) "为真."
      (MB (&rull $implI
                 (Vd (&cm Γ (&true $A)) (&true $B))
                 (Vd Γ (&true (&impl $A $B)))))
      "如果我们知道" (&impl $A $B) "为真, 我们就知道" $B "在假定" $A
      "之下为真. 如果我们有" $A "为真的明证, 就可以解除这一假定, 得到"
      $B "为真的明证."
      (MB (&rull $implE
                 (Vd Γ (&true (&impl $A $B)))
                 (Vd Γ (&true $A))
                 (Vd Γ (&true $B)))))
   (P "这条消去规则是局部可靠且局部完全的. 局部可靠性可以从如下局部归约看出"
      (MB (Red (&rull $implE
                      (&rull $implI
                             (Dv 𝒟 (Vd (&cm Γ (&true $A)) (&true $B)))
                             (Vd Γ (&true (&impl $A $B))))
                      (Dv ℰ (Vd Γ (&true $A)))
                      (Vd Γ (&true $B)))
               $=>R
               (Dv 𝒟^ (Vd Γ (&true $B)))))
      "其中" 𝒟^ "是通过在" 𝒟 "中用" ℰ "代换假设" (&true $A)
      "的各处使用而构造出来的. 这利用了假言证明的意义, 而它建立在代换原理之上. "
      "{原注: 这里有一点小小的歧义, 因为如果有若干相同的假设, "
      "我们可能无法辨认对假设的具体使用. 这将通过在第6章中引入证明项来解决.}")
   (P "局部完全性可以从如下局部展开看出"
      (MB (Red (Dv 𝒟 (Vd Γ (&true (&impl $A $B))))
               $=>E
               (&rull $implI
                      (&rull $implE
                             (Dv 𝒟^ (Vd (&cm Γ (&true $A)) (&true (&impl $A $B))))
                             (Ax $hyp (Vd (&cm Γ (&true $A)) (&true $A)))
                             (Vd (&cm Γ (&true $A)) (&true $B)))
                      (Vd Γ (&true (&impl $A $B))))))
      "其中" 𝒟^ "是通过向" 𝒟 "中的每个判断添加未使用的假设" (&true $A)
      "而构造出来的.")
   (H3. "公理化刻画")
   (P "为了完整起见, 我们回顾一下借助Modus Ponens"
      (MB (&rull $mp
                 (Vd0 (&true (&impl $A $B)))
                 (Vd0 (&true $A))
                 (Vd0 (&true $B))))
      "以及公理模式" $S "和" $K "对推出的公理化刻画."
      (MB (Lines (Vd0 (&true (&impl (@impl $A $B $C) (@impl $A $B) $A $C)))
                 (Vd0 (&true (&impl $A $B $A)))))
      "这些公理以证明项形式给出的推导可以在第6章中找到.")
   (H2. "直言判断和有效性")
   (P "既然我们已经引入了假言判断, 就可以把" (Em "直言判断")
      "单独挑出来, 这个术语可以追溯到Kant. 在我们的情形中, "
      "它们是不依赖于关于命题之真的假设的判断. 我们引入一个新的判断: "
      $A "是有效的 (记作" (&valid $A) "), 其中预设" $A "是一个命题. "
      $A "的有效性的明证就是" $A "的无条件的明证. 我们用" (Q $emp)
      "表示空的假设集合.")
   (P (B "有效性的定义")
      (Ol (Li "若" (Vd $emp (&true $A)) ", 则" (&valid $A) ".")
          (Li "若" (&valid $A) ", 则" (Vd Γ (&true $A)) ".")))
   (P "我们在第(2)部分中允许形如" (&true $A_i) "的假设" Γ
      ", 以避免诸如弱化这样的显式结构规则.")
   (P "有效性是一个关于命题的判断, 而命题的意义已经通过真的概念解释过了. "
      "因此, 除非我们迈出下一步, 允许形如" (&valid $A)
      "的假设, 否则这一新的判断形式并不特别有趣. "
      "由于顺序无关紧要, 我们把关于真和关于有效性的假设分开, 考虑假言判断"
      (MB (Vd2 (&cm (&valid $B_1) $..h (&valid $B_m))
               (&cm (&true $A_1) $..h (&true $A_n))
               (&true $A)) ".")
      "我们使用分号是为了视觉上的清晰, 并用" Δ
      "表示一集有效性假定. 在规则中, 我们只限于证明形如" (&true $A)
      "(而不是" (&valid $A) ") 的判断, 这是可行的, 因为后者是直接用前者定义的. "
      "假言判断的意义给出了一般的代换原理:")
   (P "若" (Vd Δ (&valid $B)) "且" (Vd (&cm Δ (&valid $B)) $J)
      ", 则" (Vd Δ $J) ".")
   (P "用真来改写第一部分, 并把关于真的额外假定明确写出来而不是吸收进" $J
      ", 我们得到本文余下部分使用的如下版本.")
   (P (B "有效性的代换原理") ": 若" (Vd2 Δ $emp (&true $B)) "且"
      (Vd2 (&cm Δ (&valid $B)) Γ $J) ", 则" (Vd2 Δ Γ $J) ".")
   (P "我们还有一条推广的假设规则, 同样以确立真而非有效性的形式表达, "
      "它可以从有效性的定义得到证成."
      (MB (Ax $hyp* (Vd2 (&cm Δ (&valid $B) Δ^) Γ (&true $B))))
      "它是可靠的, 因为" $B "的有效性的明证由一个不带任何关于真的假定的"
      (&true $B) "的证明构成, 我们可以向其添加假设" Δ^ "和" Γ ".")
   (P "下一步是把直言判断内化为一个命题. 我们用" (&box $A) "表示表达"
      $A "是有效的这一命题."
      (MB (&rull $boxF (&prop $A) (&prop (&box $A))))
      "我们遵循" $box "比" $impl "结合得更紧的约定, 因此" (&impl (&box $A) $B)
      "表示" (&impl (@box $A) $B) ". 引入规则只不过是按照有效性的定义, 允许从"
      $A "的有效性走到" (&box $A) "的真."
      (MB (&rull $boxI
                 (Vd2 Δ $emp (&true $A))
                 (Vd2 Δ Γ (&true (&box $A))))))
   (P "消去规则要难构造得多. 显然, 规则"
      (MB (&rule (Vd2 Δ Γ (&true (&box $A)))
                 (Vd2 Δ $emp (&true $A))))
      "是不可靠的, 因为前提中的假设" Γ "没有得到证成. 我们可以构造一条可靠的消去规则, 例如"
      (MB (&rule (Vd2 Δ Γ (&true (&box $A)))
                 (Vd2 Δ Γ (&true $A))))
      "但它太弱了, 也就是说, 不是局部完全的. 不存在局部展开, 因为在唯一可能的消去"
      (MB (Red (Dv 𝒟 (Vd2 Δ Γ (&true (&box $A))))
               $=>?E
               (&rule (Dv 𝒟 (Vd2 Δ Γ (&true (&box $A))))
                      (Vd2 Δ Γ (&true $A)))))
      "之后, 我们无法从结论证明" (Vd2 Δ Γ (&true (&box $A)))
      ". 一条局部可靠且局部完全的消去规则遵循析取或存在量化的通常规则的模式: "
      (&box $A) "为真这一知识许可我们" (Em "假定") $A "是有效的."
      (MB (&rull $boxE
                 (Vd2 Δ Γ (&true (&box $A)))
                 (Vd2 (&cm Δ (&valid $A)) Γ (&true $C))
                 (Vd2 Δ Γ (&true $C)))))
   (P "这条规则的局部可靠性很容易由如下局部归约验证."
      (MB (Red (&rull $boxE
                      (&rull $boxI
                             (Dv 𝒟 (Vd2 Δ $emp (&true $A)))
                             (Vd2 Δ $emp (&true (&box $A))))
                      (Dv ℰ (Vd2 (&cm Δ (&valid $A)) Γ (&true $C)))
                      (Vd2 Δ Γ (&true $C)))
               $=>R
               (Dv ℰ^ (Vd2 Δ Γ (&true $C)))))
      "其中" ℰ^ "是按照导出的有效性代换原理, 在" ℰ "中用" 𝒟 "代换"
      $A "有效这一假设的各处使用而构造出来的.")
   (P "局部完全性也是一个简单的性质."
      (MB (Red (Dv 𝒟 (Vd2 Δ Γ (&true (&box $A))))
               $=>E
               (&rull $boxE
                      (Dv 𝒟 (Vd2 Δ Γ (&true (&box $A))))
                      (&rull $boxI
                             (Ax $hyp* (Vd2 (&cm Δ (&valid $A)) $emp (&true $A)))
                             (Vd2 (&cm Δ (&valid $A)) Γ (&true (&box $A))))
                      (Vd2 Δ Γ (&true (&box $A)))))))
   (P "关于有效性和形如" (&box $A) "的命题的讨论到此结束. 为了讨论"
      (&box $A) "的计算解释, 我们将在第6章中借助证明项指派重新审视这些规则.")
   (H3. "形式系统总结")
   (P "由于模态逻辑的一些应用只需要必然性, 我们总结一下到目前为止所发展的形式系统. "
      "我们允许不带额外性质的原子命题" $P "."
      (MB (Gram (list (Txt "命题") $A $::= (Alt $P (&impl $A_1 $A_2) (&box $A)))
                (list (Txt "真假设") Γ $::= (Alt $emp (&cm Γ (&true $A))))
                (list (Txt "有效假设") Δ $::= (Alt $emp (&cm Δ (&valid $A)))))))
   (P "基本判断" (&true $A) "和" (&valid $A) "被组合进一个假言判断"
      (MB (Vd2 Δ Γ (&true $A)))
      "它服从下面的推理规则."
      (Rules (Ax $hyp (Vd2 Δ (&cm Γ (&true $A) Γ^) (&true $A)))
              (split16
                  (&rull $implI
                         (Vd2 Δ (&cm Γ (&true $A)) (&true $B))
                         (Vd2 Δ Γ (&true (&impl $A $B))))
                  (&rull $implE
                         (Vd2 Δ Γ (&true (&impl $A $B)))
                         (Vd2 Δ Γ (&true $A))
                         (Vd2 Δ Γ (&true $B))))
              (Ax $hyp* (Vd2 (&cm Δ (&valid $B) Δ^) Γ (&true $B)))
              (split16
                  (&rull $boxI
                         (Vd2 Δ $emp (&true $A))
                         (Vd2 Δ Γ (&true (&box $A))))
                  (&rull $boxE
                         (Vd2 Δ Γ (&true (&box $A)))
                         (Vd2 (&cm Δ (&valid $A)) Γ (&true $C))
                         (Vd2 Δ Γ (&true $C))))))
   (P "这个推理系统对真假设和有效假设都满足通常的交换, 弱化和收缩结构律. "
      "这可以通过结构归纳平凡地证明. 指导性的代换原理可以表达为这个形式系统的一个性质, "
      "并且同样可以通过对推导结构的归纳来证明.")
   ((Theorem #:id "thm-subst")
    (B "[代换]") " 带有推出和必然性的模态逻辑推理系统满足:"
    (Ol (Li "若" (Vd2 Δ (&cm Γ (&true $A) Γ^) (&true $C)) "且"
            (Vd2 Δ Γ (&true $A)) ", 则" (Vd2 Δ (&cm Γ Γ^) (&true $C)) ".")
        (Li "若" (Vd2 (&cm Δ (&valid $B) Δ^) Γ (&true $C)) "且"
            (Vd2 Δ $emp (&true $B)) ", 则" (Vd2 (&cm Δ Δ^) Γ (&true $C)) ". "
            "{译注: 原文此处写作" (Vd2 Δ $emp (&true $A))
            ", 按有效性的代换原理应为" (Vd2 Δ $emp (&true $B))
            ", 应为笔误. " (Ref "thm-subst-poss") "的第(3), (4)条同.}")))
   ((proof)
    "两种情形都是对第一个给定推导的结构作直接的归纳, 必要时使用弱化.")
   (H3. "其他表述")
   (P "作为本章的结尾, 我们对Prawitz关于模态逻辑的自然演绎的两种表述 "
      "(Prawitz, 1965, 第VI章) 作一些评论. 他的第一种表述用我们的记号来说, 允许形如"
      (&cm (&true (&box $A_1)) $..h (&true (&box $A_n)))
      "的语境, 我们把它记作" (&box Γ) "."
      (MB (split16
           (&rull $boxI_1
                  (Vd (&box Γ) (&true $A))
                  (Vd (&cm (&box Γ) Γ^) (&true (&box $A))))
           (&rull $boxE_1
                  (Vd Γ (&true (&box $A)))
                  (Vd Γ (&true $A))))))
   (P "这对规则是局部可靠的, 但不是完全的. 此外, 它违背了把"
      (Vd Γ (&true $A)) "解释为假言判断的做法, 因为"
      (MB (&rull $implE
                 (Ax $hyp (Vd (&cm $P (&impl $P (&box $Q))) (&impl $P (&box $Q))))
                 (Ax $hyp (Vd (&cm $P (&impl $P (&box $Q))) $P))
                 (Vd (&cm $P (&impl $P (&box $Q))) (&box $Q))))
      "和"
      (MB (&rull $boxI_1
                 (Ax $hyp (Vd (&box $Q) (&box $Q)))
                 (Vd (&box $Q) (&box (&box $Q)))))
      "但在把第一个推导代换进第二个推导中" (&box $Q)
      "的各处使用之后, 我们得到一个无效的推导:"
      (MB (&rull (: $boxI_1 (Mo "?"))
                 (&rull $implE
                        (Ax $hyp (Vd (&cm $P (&impl $P (&box $Q))) (&impl $P (&box $Q))))
                        (Ax $hyp (Vd (&cm $P (&impl $P (&box $Q))) $P))
                        (Vd (&cm $P (&impl $P (&box $Q))) (&box $Q)))
                 (Vd (&cm $P (&impl $P (&box $Q))) (&box (&box $Q))))))
   (P "Prawitz本人注意到了一个相关的缺乏规范形的问题, 并引入了另外两个系统. "
      "第三个系统与Bierman和de Paiva (1996) 的系统相关, 其中引入规则具有如下形式"
      (MB (&rull $boxI_2
                 (Vd Γ (&true (&box $A_1)))
                 $..h
                 (Vd Γ (&true (&box $A_n)))
                 (Vd (&cm (&true (&box $A_1)) $..h (&true (&box $A_n))) (&true $A))
                 (Vd Γ (&true (&box $A)))))
      "Prawitz把这条规则写作"
      (MB (&rull $boxI_3
                 (Vd Γ (&true $A))
                 (Vd Γ (&true (&box $A)))))
      "并附带一个旁侧条件, 要求前提的推导能够像Bierman和de Paiva的表述那样分解.")
   (P "第一种表述中代换性质的失效可以追溯到引入规则被限制于形如"
      (&true (&box $A_i)) "的假定, 而它本应是" (&valid $A_i)
      ". 修正后的版本仍然不够令人满意, 因为它需要同时代换, "
      "无论是在语法中还是在旁侧条件中.")
   (H3. "公理化刻画")
   (P "必然性可以通过必然化推理规则"
      (MB (&rull $nec (Vd0 (&true $A)) (Vd0 (&true (&box $A)))))
      "连同以下三条公理来公理化地刻画 (参见, 例如, "
      "(Viganò, 1997; Kobayashi, 1997; Alechina et al., 1998)):"
      (MB (Lines (Vd0 (&true (&impl (@box (&impl $A $B)) (@impl (&box $A) (&box $B)))))
                 (Vd0 (&true (&impl (&box $A) $A)))
                 (Vd0 (&true (&impl (&box $A) (&box (&box $A)))))))
      "这些公理在自然演绎中的推导将在第6章中以证明项的缩写形式给出.")
   (H2. "可能性")
   (P "我们可以把假设" (&cm (&true $A_1) $..h (&true $A_n))
      "看作描述了关于一个给定" (Em "世界") "的知识. 于是, "
      $A "是有效的这一判断就可以被解释为表达了" $A
      "在一个我们一无所知的世界中为真. 换言之, " $A (Em "必然为真")
      ". 注意, 通过在不预设任何知识的情况下验证" $A
      "的真, 我们可以谈论必然真, 而无需划定一切可设想的世界的总体. 推理仍然是纯逻辑的.")
   (P "一个对偶的概念是" (Em "可能真") ". 如果存在一个" $A
      "在其中为真的世界, 我们就说" $A (Em "可能为真")
      ". 与经典逻辑不同, 我们没有理由期望可能真能够在命题层面上用必然真来定义. "
      "不提及特定世界的存在而在判断层面上分析这一概念, 似乎也很困难. "
      "然而, 通过结合使用假言判断和直言判断, 这是可以做到的. "
      "对于必然性, 关键的洞见来自于考虑如何确立" $A
      "是有效的. 这里我们采取相反的进路, 考虑如何使用" $A
      "可能为真这一知识. 它意味着存在一个世界, " $A
      "在其中为真, 但关于它我们一无所知. 因此, 如果我们假定" $A
      "为真 (但别无其他), 然后断定" $C "是可能的, 那么" $C
      "必定是可能的. 如果我们用" (&poss $A) "表示" $A
      "是可能的这一判断, 我们就得到:")
   (P "若" (&poss $A) "且" (Vd (&true $A) (&poss $C)) ", 则" (&poss $C) ".")
   (P "注意, 我们只能得出关于" $C "的可能性的结论, 而不能得出关于其真的结论. "
      "归根结底, 确立" $A "是可能的唯一方式是证明" $A "为真.")
   (P "若" (&true $A) ", 则" (&poss $A) ".")
   (P "这一推理可能会用到假设, 因此在定义中我们把相应的原理写成更明确的形式.")
   (P (B "可能性的定义")
      (Ol (Li "若" (Vd Γ (&true $A)) ", 则" (Vd Γ (&poss $A)) ".")
          (Li "若" (Vd Γ (&poss $A)) "且" (Vd (&true $A) (&poss $C))
              ", 则" (Vd Γ (&poss $C)) ".")))
   (P "我们有兴趣把必然性和可能性放在一起考虑. "
      "它们会相互作用, 因为它们都关心相对于世界的真. "
      "如果我们决定它们都应当指称同样的世界, "
      "那么可能真的定义就通过允许关于有效性的假定而得到扩展.")
   (P (B "带有必然性的可能性的定义")
      (Ol (Li "若" (Vd2 Δ Γ (&true $A)) ", 则" (Vd2 Δ Γ (&poss $A)) ".")
          (Li "若" (Vd2 Δ Γ (&poss $A)) "且" (Vd2 Δ (&true $A) (&poss $C))
              ", 则" (Vd2 Δ Γ (&poss $C)) ".")))
   (P "在第(2)部分中, 有效性假定" Δ "可用于从" (&true $A) "推导出" (&poss $C)
      ". 这是因为它们在所有世界中都为真, 因而特别地, 在假定" $A
      "为真的那个世界中也为真. 注意, 第(2)部分具有代换原理的形式, "
      "并将被当作代换原理来使用. 这导致了第6章中引入的非标准形式的代换.")
   (P "在考虑有效性时, 我们需要引入一种新形式的假设, 即" (&valid $A)
      ", 但不需要引入新的待推导的判断. 而在这里, 我们" (Em "不")
      "需要引入一种新形式的前件, 只需要一种新形式的后件, 即" (&poss $A)
      ". 接下来, 我们把可能性内化为一个命题算子" $diamond "."
      (MB (&rull $diaF (&prop $A) (&prop (&diamond $A))))
      "我们采用与" $box "相同的语法约定. 引入规则和消去规则遵循上面在判断层面上的想法."
      (MB (split16
           (&rull $diaI
                  (Vd2 Δ Γ (&poss $A))
                  (Vd2 Δ Γ (&true (&diamond $A))))
           (&rull $diaE
                  (Vd2 Δ Γ (&true (&diamond $A)))
                  (Vd2 Δ (&true $A) (&poss $C))
                  (Vd2 Δ Γ (&poss $C))))))
   (P "可能性定义的第(1)部分允许我们从" (&true $A) "过渡到" (&poss $A)
      ". 我们不引入一条显式的推理规则, 而是在适当的时候默默地进行这一步, "
      "以避免过多的语法负担. 这类似于在扩展的假设规则" $hyp*
      "中直接使用假定" (&valid $A) "来断定" (&true $A)
      ". 类似地, 当这样的过渡出现在" $diaI "和" $diaE
      "规则的某个前提中时, 我们给这两条规则加上星号.")
   (P "局部可靠性可以从如下局部归约看出"
      (MB (Red (&rull $diaE
                      (&rull $diaI
                             (Dv 𝒟 (Vd2 Δ Γ (&poss $A)))
                             (Vd2 Δ Γ (&true (&diamond $A))))
                      (Dv ℰ (Vd2 Δ (&true $A) (&poss $C)))
                      (Vd2 Δ Γ (&poss $C)))
               $=>R
               (Dv ℰ^ (Vd2 Δ Γ (&poss $C)))))
      "其中" ℰ^ "由可能性定义的第(2)部分得到证成.")
   (P "消去规则也是局部完全的, 如下展开所见证."
      (MB (Red (Dv 𝒟 (Vd2 Δ Γ (&true (&diamond $A))))
               $=>E
               (&rull $diaI
                      (&rull $diaE*
                             (Dv 𝒟 (Vd2 Δ Γ (&true (&diamond $A))))
                             (Ax $hyp (Vd2 Δ (&true $A) (&true $A)))
                             (Vd2 Δ Γ (&poss $A)))
                      (Vd2 Δ Γ (&true (&diamond $A)))))))
   (P "有效性的代换原理以新的判断" (&poss $C) "作为后件" $J
      ", 证成了必然性消去规则的一个新变体."
      (MB (&rull $boxE_p
                 (Vd2 Δ Γ (&true (&box $A)))
                 (Vd2 (&cm Δ (&valid $A)) Γ (&poss $C))
                 (Vd2 Δ Γ (&poss $C))))
      "没有这条规则, 判断"
      (Vd2 $emp (&cm (&true (&box $A)) (&true (&diamond (@impl $A $B)))) (&poss $B))
      "虽然可推导, 却不会有满足严格子公式性质的推导. 我们把验证" $boxI "后接"
      $boxE_p "时的局部可靠性留给读者. 和之前一样, 它由有效性代换原理的适当实例得出. "
      "我们对可能性的意义解释到此结束.")
   (H3. "形式系统总结")
   (P "我们现在总结一下带有必然性与可能性的模态逻辑形式系统."
      (MB (Gram (list (Txt "命题") $A $::= (Alt $P (&impl $A_1 $A_2) (&box $A) (&diamond $A)))
                (list (Txt "真假设") Γ $::= (Alt $emp (&cm Γ (&true $A))))
                (list (Txt "有效假设") Δ $::= (Alt $emp (&cm Δ (&valid $A)))))))
   (P "基本判断" (&true $A) ", " (&valid $A) "和" (&poss $A)
      "被组合成两种形式的假言判断"
      (MB (Lines (Vd2 Δ Γ (&true $A))
                 (Vd2 Δ Γ (&poss $A))))
      "它们服从" (&true $A) "包含于" (&poss $A) "这一点以及下面的推理规则."
      (Rules (Ax $hyp (Vd2 Δ (&cm Γ (&true $A) Γ^) (&true $A)))
              (split16
                  (&rull $implI
                         (Vd2 Δ (&cm Γ (&true $A)) (&true $B))
                         (Vd2 Δ Γ (&true (&impl $A $B))))
                  (&rull $implE
                         (Vd2 Δ Γ (&true (&impl $A $B)))
                         (Vd2 Δ Γ (&true $A))
                         (Vd2 Δ Γ (&true $B))))
              (Ax $hyp* (Vd2 (&cm Δ (&valid $B) Δ^) Γ (&true $B)))
              (split16
                  (&rull $boxI
                         (Vd2 Δ $emp (&true $A))
                         (Vd2 Δ Γ (&true (&box $A))))
                  (&rull $boxE
                         (Vd2 Δ Γ (&true (&box $A)))
                         (Vd2 (&cm Δ (&valid $A)) Γ (&true $C))
                         (Vd2 Δ Γ (&true $C))))
              (&rull $boxE_p
                        (Vd2 Δ Γ (&true (&box $A)))
                        (Vd2 (&cm Δ (&valid $A)) Γ (&poss $C))
                        (Vd2 Δ Γ (&poss $C)))
              (split16
                  (&rull $diaI
                         (Vd2 Δ Γ (&poss $A))
                         (Vd2 Δ Γ (&true (&diamond $A))))
                  (&rull $diaE
                         (Vd2 Δ Γ (&true (&diamond $A)))
                         (Vd2 Δ (&true $A) (&poss $C))
                         (Vd2 Δ Γ (&poss $C))))))
   (P "同样, 这个推理系统对真假设和有效假设都满足通常的交换, 弱化和收缩结构律. "
      "作为定义的代换原理的适当实例可以表达为这个形式系统的性质, "
      "并通过对推导结构的归纳来证明.")
   ((Theorem #:id "thm-subst-poss")
    (B "[代换]") " 带有推出, 必然性和可能性的模态逻辑推理系统满足:"
    (Ol (Li "若" (Vd2 Δ (&cm Γ (&true $A) Γ^) (&true $C)) "且"
            (Vd2 Δ Γ (&true $A)) ", 则" (Vd2 Δ (&cm Γ Γ^) (&true $C)) ".")
        (Li "若" (Vd2 Δ (&cm Γ (&true $A) Γ^) (&poss $C)) "且"
            (Vd2 Δ Γ (&true $A)) ", 则" (Vd2 Δ (&cm Γ Γ^) (&poss $C)) ".")
        (Li "若" (Vd2 (&cm Δ (&valid $B) Δ^) Γ (&true $C)) "且"
            (Vd2 Δ $emp (&true $B)) ", 则" (Vd2 (&cm Δ Δ^) Γ (&true $C)) ".")
        (Li "若" (Vd2 (&cm Δ (&valid $B) Δ^) Γ (&poss $C)) "且"
            (Vd2 Δ $emp (&true $B)) ", 则" (Vd2 (&cm Δ Δ^) Γ (&poss $C)) ".")
        (Li "若" (Vd2 Δ (&true $A) (&poss $C)) "且"
            (Vd2 Δ Γ (&poss $A)) ", 则" (Vd2 Δ Γ (&poss $C)) ".")))
   ((proof)
    "第(1)-(4)部分都是对第一个给定推导的结构作直接归纳, 需要时使用弱化以及"
    (&true $A) "包含于" (&poss $A) "这一点. 第(5)部分通过对第二个给定推导的归纳得出.")
   (H3. "其他表述")
   (P "我们可以用单独一条规则"
      (MB (&rull $boxE_J
                 (Vd2 Δ Γ (&true (&box $A)))
                 (Vd2 (&cm Δ (&valid $A)) Γ $J)
                 (Vd2 Δ Γ $J)) ".")
      "来避免引入两条独立的必然性消去规则 (" $boxE "和" $boxE_p
      "). 遗憾的是, 这样一条规则将是非直谓的, 它对所有判断" $J
      "进行量化. 我们宁愿只使用这一一般模式中与我们的展开相关的那些实例, 以避免这一点.")
   (P "在我们的系统中, 命题层面的推理是显式的, 而判断层面的推理是隐式的. "
      "把判断的定义表示为推理规则, 我们可以得到另一个系统."
      (Rules (split16
                  (&rule (Vd2 Δ $emp (&true $A))
                         (Vd Δ (&valid $A)))
                  (&rule (Vd Δ (&valid $A))
                         (Vd2 Δ Γ (&true $A))))
              (split16
                  (&rule (Vd2 Δ Γ (&true $A))
                         (Vd2 Δ Γ (&poss $A)))
                  (&rule (Vd2 Δ Γ (&poss $A))
                         (Vd2 Δ (&true $A) (&poss $C))
                         (Vd2 Δ Γ (&poss $C)))))
      "为了一致起见, 我们会把与有效性有关的规则修改如下."
      (Rules (Ax $hyp (Vd (&cm Δ (&valid $B) Δ^) (&valid $B)))
              (split16
                  (&rull $boxI
                         (Vd Δ (&valid $A))
                         (Vd2 Δ Γ (&true (&box $A))))
                  (&rull $boxE
                         (Vd2 Δ Γ (&true (&box $A)))
                         (Vd2 (&cm Δ (&valid $A)) Γ (&true $C))
                         (Vd2 Δ Γ (&true $C))))
              (&rull $boxE_p
                        (Vd2 Δ Γ (&true (&box $A)))
                        (Vd2 (&cm Δ (&valid $A)) Γ (&poss $C))
                        (Vd2 Δ Γ (&poss $C)))))
   (P "这一区别似乎主要是表面上的. 在实践中, 使用我们原来系统中紧凑的规则更为高效.")
   (P "尽管发展模态逻辑并不需要它们, 我们也可以允许形如" (&poss $A)
      "的假设. 这种形式的假定相当弱, 并且似乎不会以有趣的方式与其他判断和命题相互作用.")
   (H3. "公理化刻画")
   (P "可能性可以通过以下公理来公理化地刻画."
      (MB (Lines (Vd0 (&true (&impl $A (&diamond $A))))
                 (Vd0 (&true (&impl (&diamond (&diamond $A)) (&diamond $A))))
                 (Vd0 (&true (&impl (@box (&impl $A $B)) (@impl (&diamond $A) (&diamond $B)))))))
      "这些公理的自然演绎将在下一章中以证明项的缩写形式给出.")
   (H2. "分析判断和综合判断")
   (P "Martin-Löf (1994) 回顾了Kant所分析的分析判断与综合判断的概念. 他说:"
      (Blockquote
       (P "[...] 一个分析判断是凭借出现于其中的词项的意义而自明的判断.")))
   (P "在这个意义上, 判断" (&prop $A) "是分析的, 因为我们可以很容易地从" $A
      "本身构造出" $A "是一个命题这一知识的明证, 而无需额外的洞察. 然而, 判断"
      (&true $A) "不是分析的, 而是" (Em "综合的")
      ": 我们需要到判断本身之外去寻找明证, 典型的做法是搜索" $A
      "的一个证明. 在计算机科学对逻辑的使用中, 证明是至关重要的, "
      "因为它们包含了带有计算内容的构造和算法. 因此, Martin-Löf (1980) "
      "把他的类型论建立在若干分析判断之上. 我们再次作简化 "
      "{原注: Martin-Löf写作" (&: $M (app (Mi "proof") $A))
      ", 而把冒号保留给对象与其类型之间的关系.} 并考虑"
      (Q (Em $M "是" $A "的一个证明项")) " (记作" (&: $M $A) "). 重要的是, "
      $M "要包含足够的信息, 以重构我们迄今所讨论的意义上的" (&true $A)
      "的明证. 因此, 由局部归约和局部展开所见证的局部可靠性和局部完全性的概念, "
      "现在可以在证明项" $M "上表现出来.")
   (P "我们不会重复上面规则的完整构造, 而只是以分析形式总结它们. 首先是合取."
      (Rules (&rull $conjI (&: $M $A) (&: $N $B) (&: (Pair $M $N) (&conj $A $B)))
              (split16
                  (&rull $conjE_L (&: $M (&conj $A $B)) (&: (Fst $M) $A))
                  (&rull $conjE_R (&: $M (&conj $A $B)) (&: (Snd $M) $B))))
      "局部归约和局部展开现在应当被视为关于证明项的判断. "
      "我们以它们在计算机科学中的典型使用形式来总结它们."
      (MB (Tab "right center left"
               (list (Fst (Pair $M $N)) $=>R $M)
               (list (Snd (Pair $M $N)) $=>R $N)
               (list (&: $M (&conj $A $B)) $=>E (Pair (Fst $M) (Snd $M)))))
      "局部展开只在" $M "是一个合取的证明时才有意义, 这在规则中已经标明.")
   (P "我们将在把" $M "看作证明, " $A "看作命题, 与把" $M "看作项, " $A
      "看作其类型这两种观点之间自由地来回切换. 对于归约, 我们预设每个左侧都是良类型的, "
      "这意味着每个相应的右侧也是良类型的, 并且具有相同的类型. "
      "这由以综合形式给出的合取的意义解释得出.")
   (P "对于假言判断, 我们用变量标记假定, 并用" (Ty $x $A) "表示"
      (Q $x "是" $A "的一个证明项") ". 我们继续用" Γ
      "表示一集假设 (现在是带标记的), 并称之为一个" (Em "语境")
      ". 我们假定在一个语境中声明的所有变量" $x
      "都是不同的. 我们默默地使用重命名来保证这一不变式. 注意, 判断"
      (Vd Γ (&true $A)) "对于" Γ
      "中声明的所有变量是参数化的, 因而结合了参数判断形式和假言判断形式 "
      "(Martin-Löf, 1996). 假设的使用与代换性质现在如下所示, 其中我们用"
      (Sub $N $x $M) "表示在" $M "中用" $N "代换" $x
      "的结果, 必要时重命名约束变量以避免变量捕获."
      (MB (Ax $hyp (Vd (&cm Γ (Ty $x $A) Γ^) (&: $x $A)))))
   (P "若" (Vd Γ (&: $N $A)) "且" (Vd (&cm Γ (Ty $x $A) Γ^) (&: $M $C))
      ", 则" (Vd (&cm Γ Γ^) (&: (Sub $N $x $M) $C)) ".")
   (P "推出的规则以众所周知的方式加以标注, 分别用函数和应用来实现推出的引入和消去."
      (MB (split16
           (&rull $implI
                  (Vd (&cm Γ (Ty $x $A)) (&: $M $B))
                  (Vd Γ (&: (Lam $x $A $M) (&impl $A $B))))
           (&rull $implE
                  (Vd Γ (&: $M (&impl $A $B)))
                  (Vd Γ (&: $N $A))
                  (Vd Γ (&: (App $M $N) $B)))))
      "局部归约和局部展开就是熟悉的" $beta "归约和" $eta "展开."
      (MB (Tab "right center left left"
               #:attr* '((columnspacing "0.8em 0.8em 2em"))
               (list (App (@ (Lam $x $A $M)) $N) $=>R (Sub $N $x $M) $)
               (list (&: $M (&impl $A $B)) $=>E (Lam $x $A (App $M $x))
                     (Side "其中" $x "不在" $M "中自由出现"))))
      "如同在类型论 (Martin-Löf, 1980) 中一样, 归约规则具有计算内容, "
      "而展开规则实现了一条外延性原理.")
   (P "为了完成证明项指派, 我们需要标记形如" (&valid $A) "的假设. 我们写"
      (Ty2 $u $A) "来表达变量" $u "标记了" $A "有效这一假设. 我们继续用" Δ
      "表示这类假定的语境, 同样预设一个判断中标记假设的所有变量都是互不相同的. "
      "注意, 判断形式" (Ty2 $u $A) "从不被用作假言判断的后件. "
      "我们得到如下的假设规则和代换性质."
      (MB (Ax $hyp* (Vd2 (&cm Δ (Ty2 $u $A) Δ^) Γ (&: $u $A)))))
   (P "若" (Vd2 Δ $emp (&: $N $A)) "且" (Vd2 (&cm Δ (Ty2 $u $A) Δ^) Γ (&: $M $C))
      ", 则" (Vd2 (&cm Δ Δ^) Γ (&: (SubV $N $u $M) $C)) ".")
   (P "这里我们用记号" (SubV $N $u $M) "表示在" $M "中用" $N "代换" $u
      "的各处使用的结果, 同样必要时重命名约束变量以避免变量捕获. 它的定义与普通代换相同"
      -- "我们使用不同的记号, 是因为它由不同的代换原理导出, 并且替换的是另一类变量.")
   (P "接下来, 我们给出引入和消去规则的标注形式以及相关的转换."
      (Rules (split16
                  (&rull $boxI
                         (Vd2 Δ $emp (&: $M $A))
                         (Vd2 Δ Γ (&: (Box $M) (&box $A))))
                  (&rull $boxE
                         (Vd2 Δ Γ (&: $M (&box $A)))
                         (Vd2 (&cm Δ (Ty2 $u $A)) Γ (&: $N $C))
                         (Vd2 Δ Γ (&: (LetBox $u $M $N) $C))))
              (Tab "right center left"
                      (list (LetBox $u (Box $M) $N) $=>R (SubV $M $u $N))
                      (list (&: $M (&box $A)) $=>E (LetBox $u $M (Box $u))))))
   (P "为了表示可能性, 我们需要添加一个新的语法类别, 即" (Em "证明表达式") $E
      ", 以及判断" (&÷ $E $A) ", 用来表达" $E "是" (&poss $A)
      "的一个证明. 我们用" $E "和" $F "表示证明表达式. 由于只要" (&true $A)
      "就有" (&poss $A) ", 每个项" $M "也是一个表达式" $E
      ". 作为定义的包含性质和代换性质如下所示:"
      (Ul (Li "若" (Vd2 Δ Γ (&: $M $A)) ", 则" (Vd2 Δ Γ (&÷ $M $A)) ";")
          (Li "若" (Vd2 Δ Γ (&÷ $E $A)) "且" (Vd2 Δ (Ty $x $A) (&÷ $F $C))
              ", 则" (Vd2 Δ Γ (&÷ (SubE $E $x $F) $C)) ".")))
   (P "第一个性质告诉我们, 每个证明项" $M "也是一个证明表达式. 第二个性质所需的代换运算"
      (SubE $E $x $F) "的不寻常之处在于, 它必须分析" $E "而非" $F
      "的结构. 我们将在引入" (&diamond $A)
      "的适当证明项和局部转换之后给出它的定义. 不过, 需要这样一个运算并不令人意外, "
      "因为它只不过是可能性定义中第(2)条的反映."
      (Rules (split16
                  (&rull $diaI
                         (Vd2 Δ Γ (&÷ $E $A))
                         (Vd2 Δ Γ (&: (Dia $E) (&diamond $A))))
                  (&rull $diaE
                         (Vd2 Δ Γ (&: $M (&diamond $A)))
                         (Vd2 Δ (Ty $x $A) (&÷ $E $C))
                         (Vd2 Δ Γ (&÷ (LetDia $x $M $E) $C))))
              (Tab "right center left"
                      (list (LetDia $x (Dia $E) $F) $=>R (SubE $E $x $F))
                      (list (&: $M (&diamond $A)) $=>E (Dia (@ (LetDia $x $M $x)))))))
   (P "代换运算" (SubE $E $x $F) "必须如上面所暗示的那样以非标准的方式定义."
      (MB (Tab "right center left"
               (list (SubE $M $x $F) $= (Sub $M $x $F))
               (list (SubE (LetDia $y $M $E) $x $F) $= (LetDia $y $M (SubE $E $x $F)))))
      "注意这两种情形是互斥的: 当证明表达式实际上是一个证明项" $M
      "时适用第一种, 否则必定适用第二种.")
   (P "我们进一步标注导出的消去规则" $boxE_p
      (MB (&rull $boxE_p
                 (Vd2 Δ Γ (&: $M (&box $A)))
                 (Vd2 (&cm Δ (Ty2 $u $A)) Γ (&÷ $E $C))
                 (Vd2 Δ Γ (&÷ (LetBox $u $M $E) $C))))
      "它产生一个额外的局部归约"
      (MB (Red (LetBox $u (Box $M) $E) $=>R (SubV $M $u $E)))
      "以及代换定义中的一个新情形"
      (MB (Red (SubE (LetBox $u $M $E) $x $F) $= (LetBox $u $M (SubE $E $x $F))) "."))
   (H3. "形式系统总结")
   (P "我们总结一下上面所发展的模态逻辑分析表述的证明项和规则. "
      "读者不应忘记, 类型论的方法论就其本性而言是开放的, "
      "可以以正交的方式加入额外的逻辑联结词."
      (MB (Gram (list (Txt "命题") $A $::= (Alt $P (&impl $A_1 $A_2) (&box $A) (&diamond $A)))
                (list (Txt "证明项") $M $::= (Alt $x (Lam $x $A $M) (App $M_1 $M_2)))
                (list $ $ (Mo "|") (Alt $u (Box $M) (LetBox $u $M_1 $M_2)))
                (list $ $ (Mo "|") (Dia $E))
                (list (Txt "证明表达式") $E $::= $M)
                (list $ $ (Mo "|") (LetDia $x $M $E))
                (list $ $ (Mo "|") (LetBox $u $M $E))
                (list (Txt "真语境") Γ $::= (Alt $emp (&cm Γ (Ty $x $A))))
                (list (Txt "有效语境") Δ $::= (Alt $emp (&cm Δ (Ty2 $u $A)))))))
   (P "我们有两个判断"
      (MB (Tab "left left"
               #:attr* '((columnspacing "2em"))
               (list (Vd2 Δ Γ (&: $M $A)) (Txt $M "是" (&true $A) "的一个证明项"))
               (list (Vd2 Δ Γ (&÷ $E $A)) (Txt $E "是" (&poss $A) "的一个证明表达式"))))
      "其中只要" (Vd2 Δ Γ (&: $M $A)) ", 就有" (Vd2 Δ Γ (&÷ $M $A)) "."
      (Rules (Ax $hyp (Vd2 Δ (&cm Γ (Ty $x $A) Γ^) (&: $x $A)))
              (split16
                  (&rull $implI
                         (Vd2 Δ (&cm Γ (Ty $x $A)) (&: $M $B))
                         (Vd2 Δ Γ (&: (Lam $x $A $M) (&impl $A $B))))
                  (&rull $implE
                         (Vd2 Δ Γ (&: $M (&impl $A $B)))
                         (Vd2 Δ Γ (&: $N $A))
                         (Vd2 Δ Γ (&: (App $M $N) $B))))
              (Ax $hyp* (Vd2 (&cm Δ (Ty2 $u $A) Δ^) Γ (&: $u $A)))
              (split16
                  (&rull $boxI
                         (Vd2 Δ $emp (&: $M $A))
                         (Vd2 Δ Γ (&: (Box $M) (&box $A))))
                  (&rull $boxE
                         (Vd2 Δ Γ (&: $M (&box $A)))
                         (Vd2 (&cm Δ (Ty2 $u $A)) Γ (&: $N $C))
                         (Vd2 Δ Γ (&: (LetBox $u $M $N) $C))))
              (&rull $boxE_p
                        (Vd2 Δ Γ (&: $M (&box $A)))
                        (Vd2 (&cm Δ (Ty2 $u $A)) Γ (&÷ $E $C))
                        (Vd2 Δ Γ (&÷ (LetBox $u $M $E) $C)))
              (split16
                  (&rull $diaI
                         (Vd2 Δ Γ (&÷ $E $A))
                         (Vd2 Δ Γ (&: (Dia $E) (&diamond $A))))
                  (&rull $diaE
                         (Vd2 Δ Γ (&: $M (&diamond $A)))
                         (Vd2 Δ (Ty $x $A) (&÷ $E $C))
                         (Vd2 Δ Γ (&÷ (LetDia $x $M $E) $C))))))
   (P "我们有三种不同形式的代换:"
      (Ol (Li (Sub $M $x $N) "和" (Sub $M $x $F) ", 用一个证明项" $M "替换一个变量" $x ",")
          (Li (SubV $M $u $N) "和" (SubV $M $u $F) ", 用一个证明项" $M "替换一个变量" $u ",")
          (Li (SubE $E $x $F) ", 用一个证明表达式" $E "替换一个变量" $x "."))
      "前两种以标准方式定义, 包括默默地重命名约束变量, 以避免捕获" $M
      "中自由出现的变量. 最后一种由三个互斥的子句定义, 每个子句对应一种可能的证明表达式"
      $E "."
      (MB (Tab "right center left"
               (list (SubE $M $x $F) $= (Sub $M $x $F))
               (list (SubE (LetDia $y $M $E) $x $F) $= (LetDia $y $M (SubE $E $x $F)))
               (list (SubE (LetBox $u $M $E) $x $F) $= (LetBox $u $M (SubE $E $x $F))))))
   (P "指导性的代换原理可以表达为一个性质.")
   ((Theorem #:id "thm-subst-terms")
    (B "[证明项与证明表达式上的代换]")
    " 带有推出, 必然性和可能性的模态逻辑分析推理系统满足:"
    (Ol (Li "若" (Vd2 Δ (&cm Γ (Ty $x $A) Γ^) (&: $N $C)) "且"
            (Vd2 Δ Γ (&: $M $A)) ", 则" (Vd2 Δ (&cm Γ Γ^) (&: (Sub $M $x $N) $C)) ".")
        (Li "若" (Vd2 Δ (&cm Γ (Ty $x $A) Γ^) (&÷ $F $C)) "且"
            (Vd2 Δ Γ (&: $M $A)) ", 则" (Vd2 Δ (&cm Γ Γ^) (&÷ (Sub $M $x $F) $C)) ".")
        (Li "若" (Vd2 (&cm Δ (Ty2 $u $B) Δ^) Γ (&: $N $C)) "且"
            (Vd2 Δ $emp (&: $M $B)) ", 则" (Vd2 (&cm Δ Δ^) Γ (&: (SubV $M $u $N) $C)) ".")
        (Li "若" (Vd2 (&cm Δ (Ty2 $u $B) Δ^) Γ (&÷ $F $C)) "且"
            (Vd2 Δ $emp (&: $M $B)) ", 则" (Vd2 (&cm Δ Δ^) Γ (&÷ (SubV $M $u $F) $C)) ".")
        (Li "若" (Vd2 Δ (Ty $x $A) (&÷ $F $C)) "且"
            (Vd2 Δ Γ (&÷ $E $A)) ", 则" (Vd2 Δ Γ (&÷ (SubE $E $x $F) $C)) ".")))
   ((proof)
    "对第一个给定推导的结构作直接归纳, 但第(5)部分除外, "
    "那里的归纳是对第二个给定推导进行的, 如同" (Ref "thm-subst-poss") "的证明.")
   (P "普通代换满足如下形式的分配性质"
      (MB (&= (Sub $M_1 $x_1 (Sub $M_2 $x_2 $M_3))
              (Sub (Sub $M_1 $x_1 $M_2) $x_2 (Sub $M_1 $x_1 $M_3))))
      "其前提是" $x_2 "不在" $M_1 "中自由出现. 这可以通过对" $M_3
      "结构的简单归纳得出. 类似的性质对在各种项或表达式中的代换"
      (: $lobrk (&/ $M_1 $u_1) $robrk) "和" (bra0 (&/ $M_1 $x_1))
      "也成立, 因为它们本质上都是避免捕获的替换运算. 新形式的代换"
      (: $Lang (&/ $E $x) $Rang) "满足一条相应的定律, 我们在"
      (Ref "thm-monadic-lax") "的证明中需要它.")
   ((Theorem #:id "thm-compose")
    (B "[代换的复合]") " 若" (Vd2 Δ Γ (&÷ $E_1 $A_1)) ", "
    (Vd2 Δ (Ty $x_1 $A_1) (&÷ $E_2 $A_2)) ", 且"
    (Vd2 Δ (Ty $x_2 $A_2) (&÷ $E_3 $A_3)) ", 则"
    (MB (&= (SubL $E_1 $x_1 (SubL $E_2 $x_2 $E_3))
            (SubL (SubL $E_1 $x_1 $E_2) $x_2 $E_3))))
   ((proof)
    "对" $E_1 "的结构 (而不是" $E_3
    "!) 归纳, 利用上面提到的那些直接的代换性质. 注意, 定型的前提条件并不施加任何人为的限制; "
    "它们只是保证两个代换运算按照" (Ref "thm-subst-terms") "(5) 都是有意义的.")
   (P "主体归约与展开定理现在很容易从代换性质得出. "
      "证明的核心已经包含在我们在推理规则的意义解释中所展示的局部归约之中. 我们通过如下规则定义"
      (: $M $=>R $M^) ", " (: $E $=>R $E^) ", " (: $M $=>E $M^) "和" (: $E $=>E $E^) "."
      (MB (Tab "right center left left"
               #:attr* '((columnspacing "0.8em 0.8em 2em"))
               (list (App (@ (Lam $x $A $N)) $M) $=>R (Sub $M $x $N) $)
               (list (LetBox $u (Box $M) $N) $=>R (SubV $M $u $N) $)
               (list (LetDia $x (Dia $E) $F) $=>R (SubE $E $x $F) $)
               (list (LetBox $u (Box $M) $F) $=>R (SubV $M $u $F) $)
               (list (&: $M (&impl $A $B)) $=>E (Lam $x $A (App $M $x))
                     (Side "其中" $x "不在" $M "中自由出现"))
               (list (&: $M (&box $A)) $=>E (LetBox $u $M (Box $u)) $)
               (list (&: $M (&diamond $A)) $=>E (Dia (@ (LetDia $x $M $x))) $))))
   ((Theorem #:id "thm-subject")
    (B "[主体归约与展开]") " 带有推出, 必然性和可能性的模态" $lambda "演算满足:"
    (Ol (Li "若" (Vd2 Δ Γ (&: $M $A)) "且" (: $M $=>R $N) ", 则" (Vd2 Δ Γ (&: $N $A)) ".")
        (Li "若" (Vd2 Δ Γ (&÷ $E $A)) "且" (: $E $=>R $F) ", 则" (Vd2 Δ Γ (&÷ $F $A)) ".")
        (Li "若" (Vd2 Δ Γ (&: $M $A)) "且" (: (&: $M $A) $=>E $N) ", 则"
            (Vd2 Δ Γ (&: $N $A)) ".")))
   ((proof)
    "第(1)和第(2)部分通过对" $=>R "的定义作简单的归纳得出: 对于同余规则, 我们应用归纳假设; "
    "对于实际的归约, 我们使用代换性质 (" (Ref "thm-subst-terms") "). "
    "第(3)部分同样由归纳得出, 但不需要诉诸代换. "
    "我们而是像推导上的局部展开那样, 直接从给定的推导构造所需的推导.")
   (P "很容易看出, 如果允许在任意子项上应用归约, 主体归约性质仍然保持. "
      "对于主体展开, 如果该子项具有适当的类型, 这也成立.")
   (H3. "若干例子")
   (P "现在我们重新审视模态逻辑的公理化刻画, 并为每条公理给出一个证明项."
      (MB (Tab "center left"
               #:attr* '((rowspacing "0.2em 0.8em 0.2em 1.2em 0.2em 0.8em 0.2em 0.8em 0.2em 1.2em 0.2em 0.8em 0.2em 0.8em 0.2em"))
               (list $vdash (Lam $x (&impl $A $B $C) (Lam $y (&impl $A $B) (Lam $z $A (App (@ (App $x $z)) (@ (App $y $z)))))))
               (list $: (&impl (@impl $A $B $C) (@impl $A $B) $A $C))
               (list $vdash (Lam $x $A (Lam $y $B $x)))
               (list $: (&impl $A $B $A))
               (list $vdash (Lam $x (&box (@impl $A $B))
                                 (Lam $y (&box $A)
                                      (LetBox $u $x (LetBox $w $y (Box (@ (App $u $w))))))))
               (list $: (&impl (@box (&impl $A $B)) (@impl (&box $A) (&box $B))))
               (list $vdash (Lam $x (&box $A) (LetBox $u $x $u)))
               (list $: (&impl (&box $A) $A))
               (list $vdash (Lam $x (&box $A) (LetBox $u $x (Box (Box $u)))))
               (list $: (&impl (&box $A) (&box (&box $A))))
               (list $vdash (Lam $x $A (Dia $x)))
               (list $: (&impl $A (&diamond $A)))
               (list $vdash (Lam $x (&diamond (&diamond $A))
                                 (Dia (@ (LetDia $y $x (LetDia $z $y $z))))))
               (list $: (&impl (&diamond (&diamond $A)) (&diamond $A)))
               (list $vdash (Lam $x (&box (@impl $A $B))
                                 (Lam $y (&diamond $A)
                                      (LetBox $u $x (Dia (@ (LetDia $z $y (App $u $z))))))))
               (list $: (&impl (@box (&impl $A $B)) (@impl (&diamond $A) (&diamond $B))))))
      "公理系统的推理规则也很容易实现."
      (MB (split16
           (&rull $mp
                  (Vd0 (&: $M (&impl $A $B)))
                  (Vd0 (&: $N $A))
                  (Vd0 (&: (App $M $N) $B)))
           (&rull $nec
                  (Vd0 (&: $M $A))
                  (Vd0 (&: (Box $M) (&box $A)))))))
   (H2. "松弛逻辑")
   (P "松弛逻辑 (Fairtlough和Mendler, 1997) 是一种带有单一模态算子" $○
      "的直觉主义逻辑. 它起源于硬件验证 (Fairtlough和Mendler, 1994), "
      "并在约束逻辑程序设计的基础中找到了应用 (Fairtlough et al., 1997). "
      "它还与单子元语言 (Benton et al., 1998) 联系在一起 (我们将在下一章考察这一点), "
      "也与逻辑联结词的高阶定义 (Aczel, 1999) 联系在一起.")
   (P "我们在这里发展松弛逻辑中包含推出" (&=> $A $B) "和" (Em "松弛模态")
      (&○ $A) "的片段. 我们对推出使用与模态逻辑中不同的记号, "
      "这样以后就可以把这个联结词另外解释为" (Em "松弛推出")
      ". 我们将对松弛逻辑给出两种不同的解释. 第一种以前面各章的方式, 通过判断来刻画松弛真. "
      "我们的出发点只是真和假言判断这两个概念. 特别地, 这一表述独立于模态逻辑和直言判断. "
      "第二种解释使用必然性和可能性来表明松弛真是一个派生的概念, 在模态逻辑中已经可以得到. "
      "我们的表述与标准表述等价这一事实将在第8章中证明, 在那里我们还给出证明项之间的翻译.")
   (P "我们从松弛真的判断性定义开始. 对于命题" $A ", 我们有一个新的判断" (&lax $A)
      ". 我们可以把" (&lax $A) "看作陈述了" $A
      "在某些约束之下为真, 而不明确指出相对于哪个约束系统.")
   (P (B "松弛真的定义")
      (Ol (Li "若" (Vd Γ (&true $A)) ", 则" (Vd Γ (&lax $A)) ".")
          (Li "若" (Vd Γ (&lax $A)) "且" (Vd (&cm Γ (&true $A)) (&lax $C))
              ", 则" (Vd Γ (&lax $C)) ".")))
   (P "第一条表达的是, 如果" $A "为真, 那么" $A
      "在某个约束之下为真 (即: 总是被满足的那个约束). 第二条表达的是, 如果" $A
      "在某些约束之下为真, 我们就可以如同" $A
      "为真那样进行推理. 然而, 我们推导出的任何结论都只会被知道在约束之下为真. "
      "把这个判断内化为一个命题算子很简单."
      (MB (split16
           (&rull $○I
                  (Vd Γ (&lax $A))
                  (Vd Γ (&true (&○ $A))))
           (&rull $○E
                  (Vd Γ (&true (&○ $A)))
                  (Vd (&cm Γ (&true $A)) (&lax $C))
                  (Vd Γ (&lax $C)))))
      "和可能性一样, 我们允许从" (&true $A) "到" (&lax $A)
      "的默默过渡, 并在这一包含关系被用于这些规则的前提时写" $○I* "和" $○E* ".")
   (P "局部可靠性很容易从如下局部归约看出"
      (MB (Red (&rull $○E
                      (&rull $○I
                             (Dv 𝒟 (Vd Γ (&lax $A)))
                             (Vd Γ (&true (&○ $A))))
                      (Dv ℰ (Vd (&cm Γ (&true $A)) (&lax $C)))
                      (Vd Γ (&lax $C)))
               $=>R
               (Dv ℰ^ (Vd Γ (&lax $C)))))
      "其中" ℰ^ "由松弛真定义的第(2)部分得到证成.")
   (P "消去规则也是局部完全的, 如下展开所见证."
      (MB (Red (Dv 𝒟 (Vd Γ (&true (&○ $A))))
               $=>E
               (&rull $○I
                      (&rull $○E*
                             (Dv 𝒟 (Vd Γ (&true (&○ $A))))
                             (Ax $hyp (Vd (&cm Γ (&true $A)) (&true $A)))
                             (Vd Γ (&lax $A)))
                      (Vd Γ (&true (&○ $A)))))))
   (P "为了提供更多的直觉, 我们回到把" (&lax $A) "解释为"
      (Em $A "在某个约束之下为真")
      "这一点. 以下定律公理化地刻画了松弛逻辑, 并且用约束来解释很简单."
      (Ol (Li (Vd0 (&true (&=> $A (&○ $A))))
              ": 如果" $A "为真, 那么" $A "在平凡约束之下为真.")
          (Li (Vd0 (&true (&=> (&○ (&○ $A)) (&○ $A))))
              ": 如果" $A "在两个约束之下为真, 那么" $A "在它们的合取之下为真.")
          (Li (Vd0 (&true (&=> (@ (&=> $A $B)) (@ (&=> (&○ $A) (&○ $B))))))
              ": 如果" $A "推出" $B ", 并且" $A "在某个约束之下为真, 那么"
              $B "在同一约束之下为真.")))
   (P "松弛模态与可能性非常相似, 但区别在于命题"
      (&=> (@ (&=> $A $B)) (@ (&=> (&○ $A) (&○ $B))))
      ": 如果我们把" $○ "替换为" $diamond ", 它对任意的" $A "和" $B
      "并不成立. 我们只有" (Vd0 (&impl (@box (&impl $A $B)) (@impl (&diamond $A) (&diamond $B))))
      ". 类似地, 在消去规则" $○E "中, 假设" Γ "在第二个前提中可用, 而在" $diaE
      "中, 第二个前提中只有关于命题有效性的假设" Δ "可用.")
   (P "这最后一点观察为在直觉主义模态逻辑中设计松弛逻辑的直接解释提供了关键的洞见. "
      "我们使用命题和假设的嵌入" (Pl (@ $)) ":"
      (MB (Tab "right center left left"
               #:attr* '((columnspacing "0.8em 0.8em 2em"))
               (list (Pl (@ (&=> $A $B))) $= (&impl (&box (Pl $A)) (Pl $B)) $)
               (list (Pl (@ (&○ $A))) $= (&diamond (&box (Pl $A))) $)
               (list (Pl $P) $= $P (Side "对原子命题" $P))
               (list (Pl (@ $emp)) $= $emp $)
               (list (Pl (@ (&cm Γ (&true $A)))) $= (&cm (Pl Γ) (&valid (Pl $A))) $))))
   (P "为了陈述松弛逻辑在模态逻辑中的这一解释的正确性, 我们用" $vdash^L
      "表示松弛逻辑中的判断, 用" $vdash^M "表示模态逻辑中的判断.")
   ((Theorem #:id "thm-lax-modal")
    (B "[模态逻辑中的松弛逻辑]") " "
    (: Γ $vdash^L (&true $A)) "当且仅当" (: (&\; (Pl Γ) $emp) $vdash^M (&true (Pl $A))) ".")
   ((proof)
    "从左到右, 我们通过对给定推导结构的同时归纳证明"
    (Ol (Li "若" (: Γ $vdash^L (&true $A)) ", 则"
            (: (&\; (Pl Γ) $emp) $vdash^M (&true (Pl $A))) ", 并且")
        (Li "若" (: Γ $vdash^L (&lax $A)) ", 则"
            (: (&\; (Pl Γ) $emp) $vdash^M (&poss (&box (Pl $A))))))
    "松弛逻辑的推理规则在给定的命题翻译下成为模态逻辑中的" (Em "可推导")
    "规则. 对于相反的方向, 我们定义一个逆向翻译" (Mn (@ $)) ":"
    (MB (Tab "right center left left"
             #:attr* '((columnspacing "0.8em 0.8em 2em"))
             (list (Mn (@ (&impl $A $B))) $= (&=> (Mn $A) (Mn $B)) $)
             (list (Mn (@ (&box $A))) $= (Mn $A) $)
             (list (Mn (@ (&diamond $A))) $= (&○ (Mn $A)) $)
             (list (Mn $P) $= $P (Side "对原子命题" $P))
             (list (Mn (@ $emp)) $= $emp $)
             (list (Mn (@ (&cm Δ (&valid $A)))) $= (&cm (Mn Δ) (&true (Mn $A))) $)
             (list (Mn (@ (&cm Γ (&true $A)))) $= (&cm (Mn Γ) (&true (Mn $A))) $)))
    "它满足" (&= (Mn (@ (Pl $A))) $A) ". 两条性质"
    (Ol (Li "若" (: (&\; Δ Γ) $vdash^M (&true $A)) ", 则"
            (: (&cm (Mn Δ) (Mn Γ)) $vdash^L (&true (Mn $A))) ", 并且")
        (Li "若" (: (&\; Δ Γ) $vdash^M (&poss $A)) ", 则"
            (: (&cm (Mn Δ) (Mn Γ)) $vdash^L (&lax (Mn $A))) ","))
    "随后通过对给定推导的同时归纳得出. 在这个方向上, 我们需要弱化和代换原理. 由假定"
    (: (&\; (Pl Γ) $emp) $vdash^M (&true (Pl $A))) ", 我们于是可以断定"
    (: (Mn (@ (Pl Γ))) $vdash^L (&true (Mn (@ (Pl $A))))) ", 因而"
    (: Γ $vdash^L (&true $A)) ".")
   (P "上面的结果意味着我们可以定义"
      (MB (Tab "right center left"
               (list (&=> $A $B) $= (&impl (&box $A) $B))
               (list (&○ $A) $= (&diamond (&box $A)))))
      "然后用模态逻辑来进行松弛逻辑中的推理. 由于松弛逻辑的规则是可推导的 "
      "(而不仅仅是可容许的), 我们可以在翻译中保留证明的结构. "
      "我们将在第8章中把这一点明确化, 在那里我们重新审视上面的嵌入, 包括证明项.")
   (P "还有待考察的是, 我们能否在模态逻辑中通过局部可靠且局部完全, "
      "并且与上面的定义等价的引入和消去规则, 直接刻画松弛推出和松弛模态.")
   (P "对于松弛推出, 这很容易做到和验证."
      (MB (split16
           (&rull $=>I
                  (Vd2 (&cm Δ (&valid $A)) Γ (&true $B))
                  (Vd2 Δ Γ (&true (&=> $A $B))))
           (&rull $=>E:
                  (Vd2 Δ Γ (&true (&=> $A $B)))
                  (Vd2 Δ $emp (&true $A))
                  (Vd2 Δ Γ (&true $B)))))
      "在消去规则中, 我们用" (Vd2 Δ $emp (&true $A)) "来表达" (Vd Δ (&valid $A))
      ", 正如在必然性的引入规则中那样. 局部可靠性和局部完全性可以用第4章中的有效性代换原理来验证. "
      "这些规则在线性逻辑程序设计中是众所周知的 (Hodas和Miller, 1994), "
      "因为在带有模态算子" (Mo "!") " (它对应于我们这里的" $box
      ") 的线性逻辑中, 目标导向的搜索是不完全的. 用松弛推出的类似物替换它可以避免这个问题, "
      "并允许把直觉主义线性逻辑用作逻辑程序设计语言的基础.")
   (P "在必然性和可能性存在的情况下, 松弛模态更难通过引入和消去规则来刻画, "
      "而且似乎需要一个新的判断" (&lax $A) ", 我们也可以把它读作"
      (Em $A "是可能必然的")
      ". 这遵循松弛模态定义的蓝图, 只是与可能性和必然性判断的相互作用需要一些联系它们的定律. "
      "在实践中, 似乎更可取的做法是要么像本章开头所定义的那样直接在松弛逻辑中推理, "
      "要么在模态逻辑中借助定义的模态" (&= (&○ $A) (&diamond (&box $A)))
      "以及相应的导出推理规则来推理.")
   (H2. "单子元语言")
   (P "Moggi (1988; 1989; 1991) 提出了单子元语言" $lambda_ml
      ", 作为带有函数和效应的编程语言的语义的一般基础. 他在类型系统中把"
      (Em "值") "与" (Em "计算")
      "分开, 其中后者可以带有效应. 单子元语言抽象掉了任何特定的效应概念 "
      "(如可变引用的更新, 或抛出异常). 在这方面, 它类似于模态逻辑: "
      "模态逻辑推理必然性和可能性, 但抽象掉了任何特定的世界集合.")
   (P "Benton, Bierman和de Paiva (1998) "
      "{译注: 原文此处拼作Biermann, 与参考文献不一致.} "
      "证明了单子元语言通过证明项指派与松弛逻辑相联系. 我们在这里给出该演算的相关片段. "
      "我们使用松弛逻辑的记号, 用" (&○ $A) "表示类型为" $A "的计算, 而不是"
      (: $T $i* $A) "或" (: $M $i* $A) "."
      (Rules (Ax $hyp (Vd (&cm Γ (Ty $x $A) Γ^) (&: $x $A)))
              (split16
                  (&rull $=>I
                         (Vd (&cm Γ (Ty $x $A)) (&: $e $B))
                         (Vd Γ (&: (Lam $x $A $e) (&=> $A $B))))
                  (&rull $=>E:
                         (Vd Γ (&: $f (&=> $A $B)))
                         (Vd Γ (&: $e $A))
                         (Vd Γ (&: (App $f $e) $B))))
              (split16
                  (&rull $○I
                         (Vd Γ (&: $e $A))
                         (Vd Γ (&: (Val $e) (&○ $A))))
                  (&rull $○E
                         (Vd Γ (&: $e (&○ $A)))
                         (Vd (&cm Γ (Ty $x $A)) (&: $f (&○ $C)))
                         (Vd Γ (&: (LetVal $x $e $f) (&○ $C)))))))
   (P "我们有如下两个局部归约."
      (MB (Tab "right center left"
               (list (App (@ (Lam $x $A $f)) $e) $=>R (Sub $e $x $f))
               (list (LetVal $x (Val $e) $f) $=>R (Sub $e $x $f))))
      "然而, 由于松弛模态的消去规则不同寻常, 这些并不足以作为操作语义的基础. "
      "我们需要下面这条额外的规则, 它不属于局部归约之类, 而具有"
      (Em "交换归约") "的形式."
      (MB (Red (LetVal $x_2 (@ (LetVal $x_1 $e_1 $e_2)) $e)
               $=>C
               (LetVal $x_1 $e_1 (@ (LetVal $x_2 $e_2 $e)))))
      "局部展开在计算上并不相关, 而是对应于外延性. 它们的问题较少."
      (MB (Tab "right center left"
               (list (&: $e (&=> $A $B)) $=>E (Lam $x $A (App $e $x)))
               (list (&: $e (&○ $A)) $=>E (LetVal $x $e (Val $x))))))
   (P "我们可以通过第7章中松弛逻辑的判断性重构来修正归约关系中的这一反常. "
      "我们有两种基本的判断形式" (&: $M $A) " (" $M "是" (&true $A)
      "的一个证明项) 和" (&leadsto $E $A) " (" $E "是" (&lax $A)
      "的一个证明表达式). 松弛模态的定义给出了如下原理."
      (Ul (Li "若" (Vd Γ (&: $M $A)) ", 则" (Vd Γ (&leadsto $M $A)) ";")
          (Li "若" (Vd Γ (&leadsto $E $A)) "且" (Vd (&cm Γ (Ty $x $A)) (&leadsto $F $C))
              ", 则" (Vd Γ (&leadsto (SubL $E $x $F) $C)) ".")))
   (P "第一条意味着我们把证明项和证明表达式看作分离的语法类别, "
      "其中每个证明项都是证明表达式, 但反之不然. 引入和消去规则:"
      (MB (split16
           (&rull $○I
                  (Vd Γ (&leadsto $E $A))
                  (Vd Γ (&: (Val $E) (&○ $A))))
           (&rull $○E
                  (Vd Γ (&: $M (&○ $A)))
                  (Vd (&cm Γ (Ty $x $A)) (&leadsto $E $C))
                  (Vd Γ (&leadsto (LetVal $x $M $E) $C)))))
      "于是局部归约和局部展开具有如下形式."
      (MB (Tab "right center left"
               (list (App (@ (Lam $x $A $M)) $N) $=>R (Sub $N $x $M))
               (list (LetVal $x (Val $E) $F) $=>R (SubL $E $x $F))
               (list (&: $M (&=> $A $B)) $=>E (Lam $x $A (App $M $x)))
               (list (&: $M (&○ $A)) $=>E (Val (@ (LetVal $x $M $x))))))
      "松弛代换" (SubL $E $x $F) "是对" $E "的结构归纳定义的."
      (MB (Tab "right center left"
               (list (SubL $M $x $F) $= (Sub $M $x $F))
               (list (SubL (LetVal $y $M $E) $x $F) $= (LetVal $y $M (SubL $E $x $F))))))
   (P "现在我们给出松弛逻辑特征公理的证明项."
      (MB (Tab "center left"
               #:attr* '((rowspacing "0.2em 0.8em 0.2em 0.8em 0.2em"))
               (list $vdash (Lam $x $A (Val $x)))
               (list $: (&=> $A (&○ $A)))
               (list $vdash (Lam $x (&○ (&○ $A)) (Val (@ (LetVal $y $x (LetVal $z $y $z))))))
               (list $: (&=> (&○ (&○ $A)) (&○ $A)))
               (list $vdash (Lam $x (&=> $A $B) (Lam $y (&○ $A) (Val (@ (LetVal $z $y (App $x $z)))))))
               (list $: (&=> (@ (&=> $A $B)) (@ (&=> (&○ $A) (&○ $B)))))))
      "{译注: 原文第一个证明项写作" (Lam $x $A (Val $A)) ", 应为笔误.}")
   (P "下面两个从单子元语言中的项到松弛项的互递归翻译具有若干良好的性质, "
      "我们将在下面演示. " (Sh $e) "对任意良类型的项" $e "都有定义, 而" (Tp $e)
      "只对类型形如" (&○ $A) "的项" $e "有定义."
      (MB (Tab "right center left"
               (list (Sh $x) $= $x)
               (list (Sh (@ (Lam $x $A $e))) $= (Lam $x $A (Sh $e)))
               (list (Sh (@ (App $e_1 $e_2))) $= (App (Sh_ $e $1) (Sh_ $e $2)))
               (list (Sh (@ (Val $e))) $= (Val (Sh $e)))
               (list (Sh (@ (LetVal $x $e_1 $e_2))) $= (Val (Tp (@ (LetVal $x $e_1 $e_2)))))
               (list (Tp (@ (LetVal $x $e_1 $e_2))) $= (SubL (Tp_ $e $1) $x (Tp_ $e $2)))
               (list (Tp (@ (Val $e))) $= (Sh $e))
               (list (Tp $x) $= (LetVal $x_0 (Sh $x) $x_0))
               (list (Tp (@ (App $e_1 $e_2))) $= (LetVal $x_0 (Sh (@ (App $e_1 $e_2))) $x_0)))))
   (P "我们用" (ConvA $L $RE) "表示松弛" $lambda
      "演算中由局部归约和局部展开生成的同余关系, 并分别用" (ConvA $C $C) "和"
      (ConvA $C $REC) "表示单子元语言中由交换转换, 以及由局部归约, 局部展开和交换转换生成的同余关系. "
      "我们还分别用" $vdash^C "和" $vdash^L "表示单子元语言和松弛逻辑中的假言判断.")
   ((Theorem #:id "thm-monadic-lax")
    (B "[单子元语言与松弛逻辑]")
    (Ol (Li (: Γ $vdash^C (&: $e $A)) "当且仅当" (: Γ $vdash^L (&: (Sh $e) $A)) ".")
        (Li (: Γ $vdash^C (&: $e (&○ $A))) "当且仅当" (: Γ $vdash^L (&leadsto (Tp $e) $A)) ".")
        (Li "若" (: $e (ConvA $C $C) $f) ", 则" (&= (Sh $e) (Sh $f)) ".")
        (Li (: $e (ConvA $C $REC) $f) "当且仅当" (: (Sh $e) (ConvA $L $RE) (Sh $f)) ".")))
   ((proof)
    "定型性质(1)和(2)通过对翻译定义的简单同时归纳得出, 其中对给定的定型推导使用反演."
    (Br)
    "第(3)部分证实了, 在我们的松弛逻辑表述中, 单子元语言的交换归约是不必要的"
    -- "仅相差交换归约的项实际上是相等的 (和通常一样, 模可能的约束变量重命名). "
    "这很容易通过直接计算证明, 其中用到代换的基本性质 (" (Ref "thm-compose") ")."
    (Br)
    "第(4)部分表明翻译尊重单子元语言的等式理论. 从左到右, "
    "这通过对每种可能的转换进行简单计算得出, 其中用到代换的基本性质. "
    "从右到左, 我们定义两个逆向翻译" (Fl $M) "和" (Bt $E) "如下:"
    (MB (Tab "right center left"
             (list (Fl $x) $= $x)
             (list (Fl (@ (Lam $x $A $M))) $= (Lam $x $A (Fl $M)))
             (list (Fl (@ (App $M_1 $M_2))) $= (App (Fl_ $M $1) (Fl_ $M $2)))
             (list (Fl (@ (Val $E))) $= (Bt $E))
             (list (Bt (@ (LetVal $x $M $E))) $= (LetVal $x (Fl $M) (Bt $E)))
             (list (Bt $M) $= (Val (Fl $M)))))
    "然后我们证明"
    (Ol (Li "若" (: Γ $vdash^L (&: $M $A)) ", 则" (: Γ $vdash^C (&: (Fl $M) $A)) ", 并且")
        (Li "若" (: Γ $vdash^L (&leadsto $E $A)) ", 则" (: Γ $vdash^C (&: (Bt $E) (&○ $A))) "."))
    "{译注: 原文第2条中写作" (&÷ $E $A) ", 在松弛逻辑中应为" (&leadsto $E $A) ".} "
    "逆向翻译保持相等, 这通过简单的计算得出:"
    (Ol (Li "若" (: $M (ConvA $L $RE) $N) ", 则" (: (Fl $M) (ConvA $C $REC) (Fl $N)) ".")
        (Li "若" (: $E (ConvA $L $RE) $F) ", 则" (: (Bt $E) (ConvA $C $REC) (Bt $F)) ".")
        (Li (: (Fl (@ (Sh $e))) (ConvA $C $REC) $e) ".")
        (Li (: (Bt (@ (Tp $e))) (ConvA $C $REC) $e) "."))
    "因此, " (: (Sh $e) (ConvA $L $RE) (Sh $f)) "蕴涵"
    (: $e (ConvA $C $REC) (Fl (@ (Sh $e))) (ConvA $C $REC) (Fl (@ (Sh $f))) (ConvA $C $REC) $f) ".")
   (P "我们还猜想, 在给定的翻译下, 两个演算中的归约序列之间存在一种很强的关系, "
      "尽管直接的模拟定理并不成立. 对计算行为的进一步研究超出了本文的范围. "
      "我们的技术与Sabry和Wadler (1997) 的技术之间的相似性提示了一种我们打算在未来工作中探索的进路.")
   (P "作为松弛逻辑的直接项指派的替代方案, 我们可以利用松弛逻辑在模态逻辑中的嵌入, "
      "在模态逻辑中给出单子元语言的一种说明. S. Kobayashi (1997) "
      "已经沿着类似的思路提出了一个方案, 其重点在于范畴语义. "
      "他的自然演绎表述, 因而还有他的编程语言概念, 并不令人满意. "
      "具体而言, 他的系统需要在两条规则中进行同时代换来模拟有效性 "
      "(如同Bierman和de Paiva (1996) 的系统那样), "
      "并且在可能性与假之间还有一种有些缺乏动机的相互作用. "
      "我们下面的表述消除了第一个缺陷, 并且可以扩展以避免第二个.")
   (P "我们在证明项上展示第7章中的嵌入. 首先, 我们回顾命题的嵌入."
      (MB (Tab "right center left left"
               #:attr* '((columnspacing "0.8em 0.8em 2em"))
               (list (Pl (@ (&=> $A $B))) $= (&impl (&box (Pl $A)) (Pl $B)) $)
               (list (Pl (@ (&○ $A))) $= (&diamond (&box (Pl $A))) $)
               (list (Pl $P) $= $P (Side "对原子命题" $P))))
      "直觉上, 类型" (&box $A) "表示" (Em "稳定值") ", 即在效应中得以存留的值. 类型"
      (&diamond $A) "表示返回类型为" $A
      "的值的计算. 在单子元语言中, 所有的值都是稳定的, 因此函数" (&=> $A $B)
      "接受类型为" $A "的稳定值并返回类型为" $B "的值, 而" (&○ $A)
      "是返回类型为" $A "的稳定值的计算. 考虑不稳定的值是否有多大实际意义尚不清楚, "
      "但可以设想, 例如, 诸如内存释放这样的效应可能会销毁某些值, 而其他值得以存留.")
   (P "我们假定, 对于松弛" $lambda "演算中的每个变量" (Ty $x $A) ", 模态" $lambda
      "演算中都有一个相应的变量" (Ty2 $u_x (Pl $A)) ". 我们定义翻译" (Pl $M) "和" (St $E) "."
      (MB (Tab "right center left"
               (list (Pl (@ (Lam $x $A $M))) $= (Lam $x (&box (Pl $A)) (LetBox $u_x $x (Pl $M))))
               (list (Pl $x) $= $u_x)
               (list (Pl (@ (App $M $N))) $= (App (Pl $M) (@ (Box (Pl $N)))))
               (list (Pl (@ (Val $E))) $= (Dia (St $E)))
               (list (St (@ (LetVal $x $M $E))) $= (LetDia $x (Pl $M) (@ (LetBox $u_x $x (St $E)))))
               (list (St $M) $= (Box (Pl $M)))))
      "我们用" (: $M (RedA $L) $N) "表示松弛" $lambda "演算中的局部归约, 用"
      (: $M (RedA $M) $N) "表示模态" $lambda "演算中的局部归约. 此外, 我们用"
      (: $M (RedA* $M) $N) "表示任意多次归约. 和之前一样, 我们用" (ConvA #f $RE)
      "表示由局部归约和局部展开生成的同余关系.")
   ((Theorem #:id "thm-lax-lambda")
    (B "[模态" $lambda "演算中的松弛" $lambda "演算]")
    (Ol (Li (: Γ $vdash^L (&: $M $A)) "当且仅当"
            (: (&\; (Pl Γ) $emp) $vdash^M (&: (Pl $M) (Pl $A))) ".")
        (Li (: Γ $vdash^L (&leadsto $E $A)) "当且仅当"
            (: (&\; (Pl Γ) $emp) $vdash^M (&÷ (St $E) (&box (Pl $A)))) ".")
        (Li "若" (: $M (RedA $L) $N) ", 则" (: (Pl $M) (RedA* $M) (Pl $N)) ".")
        (Li "若" (: $E (RedA $L) $F) ", 则" (: (St $E) (RedA* $M) (St $F)) ".")
        (Li (: $M (ConvA $L $RE) $N) "当且仅当" (: (Pl $M) (ConvA $M $RE) (Pl $N)) ".")
        (Li (: $E (ConvA $L $RE) $F) "当且仅当" (: (St $E) (ConvA $M $RE) (St $F)) ".")))
   ((proof)
    "前两条性质的验证与" (Ref "thm-lax-modal") "的证明中一样."
    (Br)
    "接下来两条性质的证明是分情形进行的. 我们看到, 每个归约都恰好翻译为两个连续的归约. "
    "此外, 如果原来的归约是最外层的, 那么像中的两个连续归约也是最外层的. "
    "这意味着松弛" $lambda "演算中的计算结构在这一解释下得到保持."
    (Br)
    "最后, 从左到右的相等保持性通过分情形证明, 其中用到基本的代换性质. "
    "从右到左, 我们定义两个逆翻译" (Mn $M) "和" (Dl $E) ":"
    (MB (Tab "right center left"
             (list (Mn (@ (&impl $A $B))) $= (&=> (Mn $A) (Mn $B)))
             (list (Mn (@ (&box $A))) $= (Mn $A))
             (list (Mn (@ (&diamond $A))) $= (&○ (Mn $A)))
             (list (Mn $P) $= $P)
             (list (Mn (@ (Lam $x $A $M))) $= (Lam $x (Mn $A) (Mn $M)))
             (list (Mn (@ (App $M_1 $M_2))) $= (App (Mn_ $M $1) (Mn_ $M $2)))
             (list (Mn $x) $= $x)
             (list (Mn (@ (Box $M))) $= (Mn $M))
             (list (Mn (@ (LetBox $u $M $N))) $= (Sub (Mn $M) $x_u (Mn $N)))
             (list (Mn $u) $= $x_u)
             (list (Mn (@ (Dia $E))) $= (Val (Dl $E)))
             (list (Dl (@ (LetDia $x $M $E))) $= (LetVal $x (Mn $M) (Dl $E)))
             (list (Dl (@ (LetBox $u $M $E))) $= (Sub (Mn $M) $x_u (Dl $E)))
             (list (Dl $M) $= (Mn $M))))
    "这个翻译满足"
    (Ol (Li "若" (: (&\; Δ Γ) $vdash^M (&: $M $A)) ", 则"
            (: (&cm (Mn Δ) (Mn Γ)) $vdash^L (&: (Mn $M) (Mn $A))) ".")
        (Li "若" (: (&\; Δ Γ) $vdash^M (&÷ $E $A)) ", 则"
            (: (&cm (Mn Δ) (Mn Γ)) $vdash^L (&leadsto (Dl $E) (Mn $A))) ".")
        (Li (&= (Mn (@ (Pl $M))) $M) ".")
        (Li (&= (Dl (@ (St $E))) $E) ".")
        (Li "若" (: $M (ConvA $M $RE) $N) ", 则" (: (Mn $M) (ConvA $L $RE) (Mn $N)) ".")
        (Li "若" (: $E (ConvA $M $RE) $F) ", 则" (: (Dl $E) (ConvA $L $RE) (Dl $F)) "."))
    "由此我们直接得出该定理性质(5)和(6)中双条件句的逆方向.")
   (H2. "结论")
   (P "我们给出了关于必然性与可能性的模态逻辑的一个判断性重构, "
      "由此得到了自然演绎以及相关证明项的一个干净而简单的表述. "
      "由于在这一进路中逻辑联结词的定义是正交的, "
      "其他命题联结词可以连同它们通常的引入和消去规则很容易地加入. "
      "我们计划研究向一阶逻辑和类型论的扩展, 这需要参数判断, "
      "并需要更多地关注命题何时是良构的这一问题. "
      "我们还把对各种规范化性质的研究, 以及相继式演算和切消的表述, 留给未来的论文.")
   (P "在逻辑框架中把真与有效性分开的想法可以追溯到Avron et al. (1992), "
      "并由Miculan (1997) 作了进一步探索. 然而, 这些系统扎根于Prawitz (1965) 的经典处理, "
      "并没有充分利用可用的判断性概念. 由此得到的演算明显比我们的方案复杂, "
      "也不能直接适用于计算解释.")
   (P "解释模态逻辑的另一种进路是借助Kripke结构. 它使用基本判断"
      (Q (Em "命题" $A "在世界" $w "中为真")) "和"
      (Q (Em "世界" $w^ "可从世界" $w "到达"))
      ". 这种进路虽然更冗长, 并且需要关于世界的显式推理, 但也更加灵活, "
      "因为只需改变可达性判断就可以表达各种传统的模态逻辑. "
      "Viganò (1997) 和Miculan (1997) 从逻辑框架的角度, "
      "对借助Kripke结构的模态逻辑进行了系统的研究.")
   (P "在某些情形下, 这可以被简化, 得到一种使用语境栈的自然演绎表述, "
      "语境栈代表了穿过Kripke结构的一条路径. 这一想法的各种变体可以在若干论文中找到 "
      "(Martini和Masini, 1994; Pfenning和Wong, 1995; Davies和Pfenning, 2000), "
      "其中包括对归约的一项非常细致的研究 (Goubault-Larrecq, 1996; 1997). "
      "这些对于必然性的某些应用是自然的, 但对于可能性, 似乎不存在同样紧凑而优雅的版本.")
   (P "对" (&box $A) "的一个特别富有成果的解释是把它看作表示类型为" $A
      "的元素的表达式的" (Em "内涵类型")
      ". 在编程语言中嵌入这种形式的类型, 意味着我们可以用表达式以及值来进行计算. 项"
      (Box $M) "引用 (quote) 表达式" $M ", 而构造" (LetBox $u $M $N) "把" $u
      "绑定到由" $M "计算出的表达式, 然后计算" $N "的值. 施加于" (&box $A)
      "的引入规则上的限制意味着, 项" (Box $M) "只能引用其他表达式变量" $u
      ", 而不能引用值变量" $x ". 这与" (&box $A)
      "的内涵解释是一致的, 因为我们可能不知道一个表示给定值的表达式, "
      "因此不能允许把任意的值当作表达式.")
   (P "通过施加传名或传值策略, 局部归约规则可以扩展为一个操作语义. "
      "在两种情形下, 我们都不允许在" $Kbox "构造子之下进行归约, 因为这会违背它的内涵本性.")
   (P "如果我们选择传值策略, 就得到了对多阶段计算以及在更低层次上对运行时代码生成的一个自然解释 "
      "(Davies和Pfenning, 1996; Wickline et al., 1998; Davies和Pfenning, 2000). "
      "或者, 我们可以添加针对表达式进行模式匹配的构造. "
      "如果我们还保留由局部展开所给出的外延性, 就可以得到一个适合作为元逻辑框架的演算, "
      "也就是说, 一个我们可以在其中对所描述的逻辑进行推理的逻辑框架 (Despeyroux et al., 1997). "
      "这里的模态算子用于避免如果我们错误地把一个表达式与它的指称等同起来就会出现的常见悖论.")
   (P "在本文中, 我们还展示了松弛逻辑如何能够自然地嵌入带有必然性和可能性的模态逻辑之中. "
      "继S. Kobayashi (1997) 以及Benton, Bierman和de Paiva (1998) 的工作之后, "
      "这给出了Moggi的单子元语言 (1988; 1989; 1991) 的一种新表述. "
      "未来研究的一个可能方向是, 尝试利用模态逻辑作为语义框架相较于单子元语言所提供的额外表达能力.")
   (P (B "致谢") " 我们要感谢两位匿名审稿人富有洞见的评论和建议.")
   (H2 "参考文献")
   (Ul
    (Li "Aczel, P. (1999). The Russel-Prawitz modality. In Fairtlough, M., editor, "
        (I "Informal Proceedings of the Workshop on Intuitionistic Modal Logics and Applications")
        ", Trento, Italy.")
    (Li "Alechina, N., de Paiva, V., and Ritter, E. (1998). "
        "Relating categorical and Kripke semantics for intuitionistic modal logics. In "
        (I "Proceedings of the Conference on Advances in Modal Logic (AIML'98)")
        ", Uppsala, Sweden. CSLI.")
    (Li "Avron, A., Honsell, F. A., Mason, I. A., and Pollack, R. (1992). "
        "Using typed lambda calculus to implement formal systems on a machine. "
        (I "Journal of Automated Reasoning") ", 9(3):309-354. "
        "A preliminary version appeared as University of Edinburgh Report ECS-LFCS-87-31.")
    (Li "Benton, P. N., Bierman, G. M., and de Paiva, V. C. V. (1998). "
        "Computational types from a logical perspective. "
        (I "Journal of Functional Programming") ", 8(2):177-193.")
    (Li "Bierman, G. and de Paiva, V. (1996). Intuitionistic necessity revisited. "
        "Technical Report CSRP-96-10, School of Computer Science, University of Birmingham.")
    (Li "Davies, R. and Pfenning, F. (1996). A modal analysis of staged computation. "
        "In Steele, Jr., G., editor, "
        (I "Proceedings of the 23rd Annual Symposium on Principles of Programming Languages")
        ", pages 258-270, St. Petersburg Beach, Florida. ACM Press.")
    (Li "Davies, R. and Pfenning, F. (2000). A modal analysis of staged computation. "
        (I "Journal of the ACM") ". To appear. "
        "Preliminary version available as Technical Report CMU-CS-99-153, August 1999.")
    (Li "Despeyroux, J., Pfenning, F., and Schürmann, C. (1997). "
        "Primitive recursion for higher-order abstract syntax. In Hindley, R., editor, "
        (I "Proceedings of the Third International Conference on Typed Lambda Calculus and Applications (TLCA'97)")
        ", pages 147-163, Nancy, France. Springer-Verlag LNCS 1210. "
        "An extended version is available as Technical Report CMU-CS-96-172, Carnegie Mellon University.")
    (Li "Fairtlough, M. and Mendler, M. (1994). "
        "An intuitionistic modal logic with application to the formal verification of hardware. "
        "In Pacholski, L. and Tiuryn, J., editors, "
        (I "Proceedings of the 8th Workshop on Computer Science Logic (CSL'94)")
        ", pages 354-368, Kazimierz, Poland. Springer-Verlag LNCS 933.")
    (Li "Fairtlough, M. and Mendler, M. (1997). Propositional lax logic. "
        (I "Information and Computation") ", 137(1):1-33.")
    (Li "Fairtlough, M., Mendler, M., and Walton, M. (1997). "
        "First-order lax logic as a framework for constraint logic programming. "
        "Technical Report MIP-9714, University of Passau, Passau, Germany.")
    (Li "Gentzen, G. (1935). Untersuchungen über das logische Schließen. "
        (I "Mathematische Zeitschrift") ", 39:176-210, 405-431. "
        "English translation in M. E. Szabo, editor, "
        (I "The Collected Papers of Gerhard Gentzen") ", pages 68-131, North-Holland, 1969.")
    (Li "Goubault-Larrecq, J. (1996). "
        "On computational interpretations of the modal logic S4, parts I-III. "
        "Technical Reports 1996-33,34,35, Institut für Logik, Komplexität und Deduktionssysteme, "
        "Universität Karlsruhe, Karlsruhe, Germany.")
    (Li "Goubault-Larrecq, J. (1997). "
        "On computational interpretations of the modal logic S4, part IIIb. "
        "Technical Report 3164, INRIA, France.")
    (Li "Hodas, J. and Miller, D. (1994). "
        "Logic programming in a fragment of intuitionistic linear logic. "
        (I "Information and Computation") ", 110(2):327-365. "
        "A preliminary version appeared in the Proceedings of the Sixth Annual IEEE Symposium "
        "on Logic in Computer Science, pages 32-42, Amsterdam, The Netherlands, July 1991.")
    (Li "Kobayashi, S. (1997). Monad as modality. "
        (I "Theoretical Computer Science") ", 175:29-74.")
    (Li "Martin-Löf, P. (1980). Constructive mathematics and computer programming. In "
        (I "Logic, Methodology and Philosophy of Science VI") ", pages 153-175. North-Holland.")
    (Li "Martin-Löf, P. (1994). Analytic and synthetic judgements in type theory. "
        "In Parrini, P., editor, " (I "Kant and Contemporary Epistemology")
        ", pages 87-99. Kluwer Academic Publishers.")
    (Li "Martin-Löf, P. (1996). "
        "On the meanings of the logical constants and the justifications of the logical laws. "
        (I "Nordic Journal of Philosophical Logic") ", 1(1):11-60.")
    (Li "Martini, S. and Masini, A. (1994). "
        "A computational interpretation of modal proofs. In Wansing, H., editor, "
        (I "Proof Theory of Modal Logics") ". Kluwer. Workshop proceedings.")
    (Li "Miculan, M. (1997). " (I "Encoding Logical Theories of Programs")
        ". PhD thesis, Dipartimento di Informatia, Università degli Studi di Pisa.")
    (Li "Moggi, E. (1988). Computational lambda-calculus and monads. "
        "Technical Report ECS-LFCS-88-86, University of Edinburgh.")
    (Li "Moggi, E. (1989). Computational lambda calculus and monads. In "
        (I "Proceedings of the Fourth Symposium on Logic in Computer Science")
        ", pages 14-23, Asilomar, California. IEEE Computer Society Press.")
    (Li "Moggi, E. (1991). Notions of computation and monads. "
        (I "Information and Computation") ", 93(1):55-92.")
    (Li "Pfenning, F. and Wong, H.-C. (1995). On a modal " $lambda "-calculus for S4. "
        "In Brookes, S. and Main, M., editors, "
        (I "Proceedings of the Eleventh Conference on Mathematical Foundations of Programming Semantics")
        ", New Orleans, Louisiana. "
        (I "Electronic Notes in Theoretical Computer Science") ", Volume 1, Elsevier.")
    (Li "Prawitz, D. (1965). " (I "Natural Deduction") ". Almquist &amp; Wiksell, Stockholm.")
    (Li "Sabry, A. and Wadler, P. (1997). A reflection on call-by-value. "
        (I "ACM Transactions on Programming Languages and Systems") ", 19(6):916-941.")
    (Li "Viganò, L. (1997). " (I "A Framework for Non-Classical Logics")
        ". PhD thesis, Universität des Saarlandes.")
    (Li "Wickline, P., Lee, P., Pfenning, F., and Davies, R. (1998). "
        "Modal types as staging specifications for run-time code generation. "
        (I "ACM Computing Surveys") ", 30(3es)."))
   )))
