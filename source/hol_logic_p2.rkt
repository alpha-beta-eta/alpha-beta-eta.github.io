#lang racket
(provide hol_logic_p2)
(require SMathML "hol_logic_defs.rkt")
(define $t_p (_ $t $p))
(define $t_k (_ $t $k))
(define $X2 (&in (tu0 $X $Y) (Uni^ $2)))
(define $b2 (&in (&cm $b $b^) $2))
(define $LList $L:script)
(define $f-1 (Inv $f))
(define $dom-prod
  (pare (prod (&= $j $1) $m (app (SemM (Ty-in $sigma_j)) $Xs))))
(define $x:bool (_ $x $bool))
(define (Rule-of name code)
  (P (B name " [" (Code code) "]")))
(define $pred-ty (&-> (@-> $alpha $bool) $bool))
(define $rel-ty (&-> (@-> $alpha $beta) $bool))
(define $td-ty (&-> (@-> $alpha $bool) (@-> $beta $alpha) $bool))
;⟦c⟧(...) by cases
(define (Def lhs v1 c1 v2)
  (MB (&= lhs (Cases (list v1 c1) (list v2 (Txt "否则"))))))
(define hol_logic_p2
  (list
   (H2. "理论" #:id "ch-2")
   (H3. "引言" #:id "sec-2.1")
   (P "与HOL系统的一次会话的结果 (如果有的话) 是一个称为" (Em "理论")
      "的对象. 这个对象与逻辑学家所说的理论密切相关, 但由于机械化证明的需要, 二者之间有一些差异. "
      "和逻辑学家的理论一样, HOL理论包含类型, 常量, 定义和公理的集合. 然而, 除此之外, HOL理论在任意时刻都包含一个"
      "已经从公理和定义证明了的定理的明确列表. 逻辑学家没有必要将实际已被证明的定理与仅仅是可证明的定理区分开来; "
      "因此, 他们通常并不将已被证明的定理的集合视为理论的一部分; 相反, 他们将理论的定理取为公理和定义的所有后承的"
      "(往往是无穷的)集合. 逻辑学家的理论与HOL理论的一个相关差异在于, 对于逻辑学家而言, 理论是静态的对象, "
      "而在HOL中可以将其视为潜在可扩张的. 例如, HOL系统提供了向理论添加内容以及组合理论的工具. "
      "与HOL的一次典型交互由组合一些已有的理论, 作出一些定义, 证明一些定理, 然后保存新的结果构成.")
   (P "HOL系统的目的在于提供能够构造良形理论的工具. HOL逻辑是带类型的: "
      "每个理论都指定一个由类型常量和个体常量构成的签名; 然后, 这些常量如上一章那样确定了类型和项的集合. "
      "这样的理论的所有定理都是该理论的定义和公理的逻辑后承. HOL系统通过只允许定理由" (Em "形式证明")
      "创建来确保只有良形的理论才能被构造出来. 阐明这一点涉及定义成为一个定理是什么意思, "
      "而这导向下面将要给出的对HOL证明系统的描述. 我们将表明, "
      "对于上一章所描述的HOL的集合论语义而言, 它是" (Em "可靠的")
      ". 这意味着, 如果一个定理具有从某些公理出发的形式证明, 而这些公理本身被某个模型所满足, "
      "那么该定理也被该模型所满足. 由于逻辑矛盾不被任何模型所满足, 这特别地保证了拥有模型的理论必然是一致的, "
      "即无法从其公理形式地证明逻辑矛盾.")
   (P "本章还描述可以将HOL理论扩张为新理论的各种机制. 我们将表明, 每种机制都保持拥有模型这一性质. "
      "因此, 从初始的HOL理论 (它确实拥有模型) 出发使用这些机制建立起来的理论保证是一致的.")
   (H3. "相继式" #:id "sec-2.2")
   (P "HOL逻辑是用称为" (Em "相继式") "的假言断言来表述的. 固定一个(标准)签名" $SigO
      ", 相继式是一个序对" (tu0 Γ $t) ", 其中" Γ "是" $SigO "上的公式的有限集合, 而" $t "是" $SigO
      "上的单个公式. {原注: 注意, 当从上下文来看项显然是公式, 即具有类型" $bool
      "时, 其类型下标会被省略.} 形成相继式的第一个成分的公式集合" Γ "称为其" (Em "假设")
      "的集合, 而形成第二个成分的项" $t "称为其" (Em "结论") ". 在不会产生歧义的时候, 相继式"
      (tu0 (cur0 $) $t) "就写作" $t ".")
   (P "直觉上说, 如果对于相关的自由变量的任意解释 (解释为" $M "的元素), 只要它使得" Γ
      "中的公式为真, 就也使得公式" $t "为真, 那么" $SigO "的模型" $M (Em "满足") "相继式" (tu0 Γ $t)
      ". 为了使这一点更加精确, 设" (&= Γ (cur0 (Vec $t $p))) ", 并令" (Ctx) "是包含在公式"
      (&cm $t (Vec $t $p)) "中出现的所有类型变量和所有自由变量的上下文. 设" $as "的长度为" $n ", " $xs=m
      ", 并且" (_ $x $j) "的类型是" $sigma_j ". 由于公式是类型为" $bool
      "的项, 上一章所定义的项的语义产生了元素" (SemM (Tm-in $t)) "和" (SemM (Tm-in $t_k)) " ("
      (&= $k (&cm $1 $..h $p)) "), 它们属于"
      (MB (ProdXs $n (&-> $dom-prod $2)) ".")
      "我们说模型" $M (Em "满足") "相继式" (tu0 Γ $t) "并写作"
      (MB (Sat Γ $t))
      "如果对于所有的" $Xs-in "和所有的"
      (&in $ys (&c* (app (SemM (Ty-in $sigma_1)) $Xs) $..c (app (SemM (Ty-in (_ $sigma $m))) $Xs)))
      ", 只要对于所有的" (&= $k (&cm $1 $..h $p)) "都有"
      (MB (&= (At (SemM (Tm-in $t_k)) $Xs $ys) $1) ",")
      "就也有"
      (MB (&= (At (SemM (Tm-in $t)) $Xs $ys) $1) ".")
      " (回忆一下, " $2 "是集合" (en0 $0 $1) ".)")
   (P "在" (&= $p $0) "的情形下, " $M "满足" (tu0 (cur0 $) $t) "将写作" (Sat $ $t) ". 因此" (Sat $ $t)
      "意味着依赖类型的函数"
      (MB (&in (SemM $t) (ProdXs $n (&-> $dom-prod $2))))
      "是值为" (&in $1 $2) "的常函数.")
   (H3. "逻辑" #:id "sec-2.3")
   (P (Em "演绎系统") $Ded "是一个由序对" (tu0 $L (tu0 Γ $t)) "构成的集合, 其中" $L
      "是一个(可能为空的)相继式的列表, 而" (tu0 Γ $t) "是一个相继式.")
   (P "相继式" (tu0 Γ $t) "根据演绎系统" $Ded "从相继式的集合" Δ (Em "推出") "当且仅当存在相继式"
      (&cm (tu0 (_ Γ $1) $t_1) $..h (tu0 (_ Γ $n) (_ $t $n))) "使得:"
      (Ol
       (Li (&= (tu0 Γ $t) (tu0 (_ Γ $n) (_ $t $n))) ", 并且")
       (Li "对于所有满足" (&<= $1 $i $n) "的" $i ","
           (Ul #:attr* '((style "list-style: none"))
               (Li "(a) 要么" (&in (tu0 (_ Γ $i) (_ $t $i)) Δ) ",")
               (Li "(b) 要么对于某个由"
                   (&cup Δ (en0 (tu0 (_ Γ $1) $t_1) $..h (tu0 (_ Γ (&- $i $1)) (_ $t (&- $i $1)))))
                   "的成员构成的列表" (_ $L $i) ", 有"
                   (&in (tu0 (_ $L $i) (tu0 (_ Γ $i) (_ $t $i))) $Ded) ".")))))
   (P "序列" (&cm (tu0 (_ Γ $1) $t_1) $..h (tu0 (_ Γ $n) (_ $t $n))) "称为" (tu0 Γ $t) "相对于" $Ded
      "的从" Δ "出发的一个" (Em "证明") ".")
   (P "注意, 如果" (tu0 Γ $t) "从" Δ "推出, 那么" (tu0 Γ $t) "也从任意满足" (&sube Δ (&prime Δ)) "的"
      (&prime Δ) "推出. 这个性质称为" (Em "单调性") ".")
   (P "记号" (: (Vec $t $n) (_ $vdash (&cm $Ded Δ)) $t) "意味着相继式" (tu0 (cur0 (Vec $t $n)) $t)
      "根据" $Ded "从" Δ "推出. 如果" $Ded "或" Δ "从上下文来看是清楚的, 那么它可以省略. 在没有假设的情形下 (即"
      (&= $n $0) "), 就写作" (Thm $t) ".")
   (P "在实践中, 一个特定的演绎系统通常由若干条(模式性的)" (Em "推理规则") "来指定, 它们取以下形式:"
      (MB (&rule #:space 4 (Seqt (_ Γ $1) $t_1) $..c (Seqt (_ Γ $n) (_ $t $n)) (Seqt Γ $t)))
      "横线上方的相继式称为规则的" (Em "前提") ", 而横线下方的相继式称为其" (Em "结论")
      ". 这样的规则是模式性的, 因为它可以包含代表适当类型的任意项的元变量. 以实际的项实例化这些元变量, "
      "我们得到横线上方的一个相继式的列表和横线下方的单个相继式, 它们一同构成了演绎系统" $Ded
      "的一个特定元素. 对于一条特定规则所允许的实例化可以通过在规则上施加" (Em "附加条件") "来加以限制.")
   (H4. "HOL演绎系统" #:id "sec-2.3.1")
   (P "HOL逻辑的演绎系统由下面给出的八条推理规则来指定. 前三条规则没有前提; 它们的结论总是可以被演绎出来. "
      "方括号中的标识符是HOL系统中实现相应推理规则的ML函数的名字 (见" (I "DESCRIPTION")
      "). 任何限制规则适用范围的附加条件都紧接在该规则的下方给出.")
   (Rule-of "假设引入" "ASSUME")
   (MB (~ #:attr* '((displaystyle "true")) $ (Seqt $t $t)))
   (Rule-of "自反性" "REFL")
   (MB (~ #:attr* '((displaystyle "true")) $ (Thm (&= $t $t))))
   (P (B $beta "转换 [" (Code "BETA_CONV") "]"))
   (MB (~ #:attr* '((displaystyle "true")) $
          (Thm (&= (Ap (@ (Lam $x $t_1)) $t_2) (Sb $t_1 $t_2 $x)))))
   (Ul
    (Li "其中" (Sb $t_1 $t_2 $x) "是将" $t_1 "中的" $x "代换为" $t_2
        "的结果, 并适当地重命名变量以防止" $t_2 "中的自由变量在代换后变成绑定的."))
   (Rule-of "代换" "SUBST")
   (MB (&rule #:space 4
              (Seqt (_ Γ $1) (&= $t_1 (_pr $t $1))) $..c
              (Seqt (_ Γ $n) (&= (_ $t $n) (_pr $t $n)))
              (Seqt Γ (: $t (bra0 (Vec $t $n))))
              (Seqt (&cup (_ Γ $1) $..c (_ Γ $n) Γ) (: $t (bra0 (Vecpr $t $n))))))
   (Ul
    (Li "其中" (: $t (bra0 (Vec $t $n))) "表示挑出了子项" (Vec $t $n) "的某些自由出现的项" $t ", 而"
        (: $t (bra0 (Vecpr $t $n))) "表示将" (_ $t $i) "的每个被选中的出现替换为" (_pr $t $i) " (对于"
        (&<= $1 $i $n) ") 的结果, 并适当地重命名变量以防止" (_pr $t $i) "中的自由变量在代换后变成绑定的."))
   (Rule-of "抽象" "ABS")
   (MB (&rule (Seqt Γ (&= $t_1 $t_2))
              (Seqt Γ (&= (@ (Lam $x $t_1)) (@ (Lam $x $t_2))))))
   (Ul
    (Li "条件是" $x "不在" Γ "中自由出现."))
   (Rule-of "类型实例化" "INST_TYPE")
   (MB (&rule (Seqt Γ $t)
              (Seqt (SbV Γ $sigma $alpha $n) (SbV $t $sigma $alpha $n))))
   (Ul
    (Li "其中" (SbV $t $sigma $alpha $n) "是在" $t "中以类型" (Vec $sigma $n) "并行地代换类型变量"
        (Vec $alpha $n) "的结果, 而" (SbV Γ $sigma $alpha $n)
        "是对于定理的所有假设都施行同样的代换的结果.")
    (Li "在实例化之后, 输入中的自由变量不能变成绑定的, 但是输入中的不同自由变量可以变得等同."))
   (Rule-of "解除假设" "DISCH")
   (MB (&rule (Seqt Γ $t_2)
              (Seqt (&- Γ (cur0 $t_1)) (&=> $t_1 $t_2))))
   (Ul
    (Li "其中" (&- Γ (cur0 $t_1)) "是从" Γ "中减去" (cur0 $t_1) "的集合减法."))
   (Rule-of "Modus Ponens" "MP")
   (MB (&rule (Seqt (_ Γ $1) (&=> $t_1 $t_2)) (Seqt (_ Γ $2) $t_1)
              (Seqt (&cup (_ Γ $1) (_ Γ $2)) $t_2)))
   (P "除了这八条规则以外, 还有四条" (Em "公理")
      ", 它们本可以被视为没有前提的推理规则. 然而, 我们没有这么做, "
      "因为使用某些被定义的逻辑常量来陈述这些公理是最自然的, 而常量定义的原则还没有得到描述. 这些公理在"
      (Ref "sec-2.4.3") "给出, 而它们所涉及的额外的逻辑常量的定义在" (Ref "sec-2.4.2") "给出.")
   (P "为公理化HOL逻辑而选取的这个特定的规则和公理的集合是相当任意的. 它部分地基于LCF逻辑" $PPlam
      "所使用的规则, 因为HOL是通过修改LCF系统来实现的. 特别地, 代换规则" (Code "SUBST")
      "与LCF中的相应规则完全相同; 实现它的代码由Robin Milner编写, 并且经过了高度优化. "
      "由于代换是证明中如此普遍的活动, 人们觉得让系统的原语尽可能地快是重要的. 从逻辑的角度来看, "
      "更好的做法是采用一个更简单的代换原语, 例如Andrews的逻辑" (_ $Q:script $0) "的" (Q "规则R")
      ", 然后从它导出更复杂的规则.")
   (H4. "可靠性定理" #:id "sec-2.3.2")
   (P "HOL演绎系统的规则对于" (Ref "sec-2.2") "所定义的满足的概念而言是" (Em "可靠的")
      ": 对于推理规则的任意实例, 如果一个(标准)模型满足规则的前提, 那么它也满足其结论.")
   ((proof) "对规则的可靠性的验证是直接的. 对于规则" (Code "BETA_CONV") ", " (Code "SUBST") "和"
    (Code "INST_TYPE") ", 需要" (Ref "sec-1.3.3") "中" (Ref "lem-3") "和" (Ref "lem-4")
    "所给出的语义关于代换的性质. {原注: 特别注意, " (Code "INST_TYPE")
    "上的第二条限制使得关于在项中以类型代换类型变量的语义的结果能够得到应用.} 对于规则" (Code "REFL") ", "
    (Code "BETA_CONV") ", " (Code "SUBST") ", " (Code "ABS") ", " (Code "DISCH") "和" (Code "MP")
    ", 需要" $=:id "和" $=>:id "得到标准解释 (如" (Ref "sec-1.4.2") "所述) 这一事实.")
   (H3. "HOL理论" #:id "sec-2.4")
   (P "HOL" (Em "理论") $Thy "是一个四元组:"
      (MB (&= $Thy (ang0 (&cm (Struc) (Sig) (Axioms) (Theorems)))))
      "其中"
      (RList
       (list (Struc) "是一个类型结构, 称为" $Thy "的类型结构;")
       (list (Sig) "是" (Struc) "上的一个签名, 称为" $Thy "的签名;")
       (list (Axioms) "是" (Sig) "上的相继式的一个集合, 称为" $Thy "的公理;")
       (list (Theorems) "是" (Sig) "上的相继式的一个集合, 称为" $Thy
             "的定理, 其具有这样的性质: 每个成员都根据HOL演绎系统从" (Axioms) "推出.")))
   (P "理论" $Thy "的类型和项的集合" (Types) "和" (Terms) "分别是可以从" $Thy
      "的类型结构和签名构造的类型和项的集合, 即:"
      (MB (Eqs (list (Types) $= (_ $Types (Struc)))
               (list (Terms) $= (_ $Terms (Sig))))))
   (P "理论" $Thy "的模型是通过给出该理论的底层签名的一个(标准)模型" $M "来指定的, 它具有这样的性质: " $M
      "满足作为" $Thy "的公理的所有相继式. 由可靠性定理 (" (Ref "sec-2.3.2") ") 可知, " $M
      "也满足给定的定理集合" (Theorems) "中的任意相继式.")
   (H4. "理论" $MIN #:id "sec-2.4.1")
   (P (Em "极小理论") $MIN "定义为:"
      (MB (&= $MIN
              (ang0 (&cm (en0 (tu0 $bool $0) (tu0 $ind $0))
                         (en0 (_ $=>:id (&-> $bool $bool $bool))
                              (_ $=:id (&-> $alpha $alpha $bool))
                              (_ $epsilon (&-> (@-> $alpha $bool) $alpha)))
                         (cur0 $) (cur0 $))))
          ".")
      "由于理论" $MIN "的签名只由标准的条目构成, 并且没有公理, 它拥有唯一的标准模型, 我们将其记作" $Min ".")
   (P "尽管理论" $MIN "只包含极小的标准句法, 通过利用HOL的高阶构造, 我们可以在其上构造出相当丰富的一集项. "
      "以下理论为其中的一些项引入名字, 它们在模型" $Min "中指称有用的逻辑运算.")
   (P "在实现中, 理论" $MIN "被赋予名字" (Code "min") ", 并且还包含特指的二元类型运算符" $->:id
      ", 用于构造函数空间.")
   (H4. "理论" $LOG #:id "sec-2.4.2")
   (P "理论" $LOG "具有与" $MIN "相同的类型结构. 其签名包含" $MIN "中的常量以及以下常量:"
      (MB (Lines
           (_ $T:sf $bool)
           (_ $forall:id $pred-ty)
           (_ $exist:id $pred-ty)
           (_ $F:sf $bool)
           (_ $neg:id (&-> $bool $bool))
           (_ $conj:id (&-> $bool $bool $bool))
           (_ $disj:id (&-> $bool $bool $bool))
           (_ $One_One $rel-ty)
           (_ $Onto $rel-ty)
           (_ $TyDef $td-ty))))
   (P "我们使用以下与这些常量有关的特殊记号:")
   (let ((nested (lambda (Bind)
                   (Bind $x_1 (@ (Bind $x_2 (: $..c (@ (Bind $x_n $t)) $..c)))))))
     (CTable
      #:attr* '((cellpadding "4"))
      (Tr (Td (B "记号")) (Td (B "意义")))
      (Tr (Td (All (_ $x $sigma) $t)) (Td (Ap $forall:id (@ (Lam (_ $x $sigma) $t)))))
      (Tr (Td (All (Vars $x_1 $x_2 $..c $x_n) $t)) (Td (nested All)))
      (Tr (Td (Ex (_ $x $sigma) $t)) (Td (Ap $exist:id (@ (Lam (_ $x $sigma) $t)))))
      (Tr (Td (Ex (Vars $x_1 $x_2 $..c $x_n) $t)) (Td (nested Ex)))
      (Tr (Td (&conj $t_1 $t_2)) (Td (Ap $conj:id $t_1 $t_2)))
      (Tr (Td (&disj $t_1 $t_2)) (Td (Ap $disj:id $t_1 $t_2)))))
   (P "理论" $LOG "的公理由以下相继式构成:"
      (MB (apply Tab "right center left"
                 (map (lambda (r) (cons (Thm (car r)) (cdr r))) $LOG-axioms))))
   (P "最后, 和理论" $MIN "一样, 集合" (Theorems $LOG) "取为空集.")
   (P "注意, 理论" $LOG "的公理本质上是将" $LOG "的新常量" (Em "定义") "为原来的理论" $MIN
      "中的项. (通过定义新常量来对理论作这样的扩张的机制, 将在" (Ref "sec-2.5.1")
      "中一般性地阐述.) 前七条公理定义了代表真, 全称量化, 存在量化, 假, 否定, 合取和析取的逻辑常量. "
      "尽管这些定义对于某些读者来说可能是晦涩的, 它们实际上是在高阶逻辑中以推出, 相等和选择来表达的这些逻辑常量的标准定义. "
      "接下来的两条公理定义了函数是一对一的和到上的这两个性质; 除了其他用途以外, 它们将被用来表达无穷公理 (见"
      (Ref "sec-2.4.3") "). 最后一条公理定义了一个用于类型定义的常量 (见" (Ref "sec-2.5.4") ").")
   (P $MIN "的唯一标准模型" $Min "产生了" $LOG "的一个唯一的标准模型. 这是因为, 给定"
      (Ref "sec-1.3.2") "所阐述的项的语义, 为了满足上述等式, 我们被迫以如下方式解释新的常量:"
      (Ul
       (Li (: (&= (Sem (_ $T:sf $bool)) $1) $in $2))
       (Li (&in (Sem (_ $forall:id $pred-ty)) (prod (&in $X $Uni) (&-> (@-> $X $2) $2))) "将"
           (&in $X $Uni) "和" (&in $f (&-> $X $2)) "送到"
           (Def (At (Sem $forall:id) $X $f) $1 (Txt "如果" (&= $f-1 $X)) $0))
       (Li (&in (Sem (_ $exist:id $pred-ty)) (prod (&in $X $Uni) (&-> (@-> $X $2) $2))) "将"
           (&in $X $Uni) "和" (&in $f (&-> $X $2)) "送到"
           (Def (At (Sem $exist:id) $X $f) $1 (Txt "如果" (&!= $f-1 $empty)) $0))
       (Li (: (&= (Sem (_ $F:sf $bool)) $0) $in $2))
       (Li (&in (Sem (_ $neg:id (&-> $bool $bool))) (&-> $2 $2)) "将" (&in $b $2) "送到"
           (Def (app (Sem $neg:id) $b) $1 (Txt "如果" (&= $b $0)) $0))
       (Li (&in (Sem (_ $conj:id (&-> $bool $bool $bool))) (&-> $2 $2 $2)) "将" $b2 "送到"
           (Def (At (Sem $conj:id) $b $b^) $1 (Txt "如果" (&= $b $1 $b^)) $0))
       (Li (&in (Sem (_ $disj:id (&-> $bool $bool $bool))) (&-> $2 $2 $2)) "将" $b2 "送到"
           (Def (At (Sem $disj:id) $b $b^) $0 (Txt "如果" (&= $b $0 $b^)) $1))
       (Li (&in (Sem (_ $One_One $rel-ty)) (prod $X2 (&-> (@-> $X $Y) $2))) "将" $X2 "和"
           (&in $f (@-> $X $Y)) "送到"
           (Def (At (Sem $One_One) (&cm $X $Y) $f) $0
                (Txt "如果对于" $X "中某些" (&!= $x (&prime $x)) "有"
                     (&= (app $f $x) (app $f (&prime $x))))
                $1))
       (Li (&in (Sem (_ $Onto $rel-ty)) (prod $X2 (&-> (@-> $X $Y) $2))) "将" $X2 "和"
           (&in $f (@-> $X $Y)) "送到"
           (Def (At (Sem $Onto) (&cm $X $Y) $f) $1
                (Txt "如果" (&= (setI (app $f $x) (&in $x $X)) $Y)) $0))
       (Li (&in (Sem (_ $TyDef $td-ty))
                (prod $X2 (&-> (@-> $X $2) (@-> $Y $X) $2)))
           "将" $X2 ", " (&in $f (@-> $X $2)) "和" (&in $g (@-> $Y $X)) "送到"
           (Def (At (Sem $TyDef) (&cm $X $Y) $f $g) $1
                (Lines
                 (Txt "如果" (&= (At (Sem $One_One) (&cm $Y $X) $g) $1))
                 (Txt "并且" (&= $f-1 (setI (app $g $y) (&in $y $Y)))))
                $0))))
   (P "由于这些定义是通过将项的语义应用于构成" $LOG
      "的公理的等式的右边而得到的 {译注: 原文此处写作左边 (left hand sides), 应为笔误}, "
      "这些公理得到满足, 于是我们得到理论" $LOG "的一个模型.")
   (H4. "理论" $INIT #:id "sec-2.4.3")
   (P "理论" $INIT "是通过向理论" $LOG "加入以下四条公理而得到的.")
   (CTable
    (Tr (Td (Code "BOOL_CASES_AX"))
        (Td (Thm (All $b (&disj (@= $b $T:sf) (@= $b $F:sf))))))
    (Tr (Td (Code "ETA_AX"))
        (Td (Thm (All $f:ab (&= (@ (Lam $x (Ap $f $x))) $f)))))
    (Tr (Td (Code "SELECT_AX"))
        (Td (Thm (All (Vars $P:ab $x) (&=> (Ap $P $x) (Ap $P (@ (Ap $epsilon $P))))))))
    (Tr (Td (Code "INFINITY_AX"))
        (Td (Thm (Ex (_ $f (&-> $ind $ind))
                     (&conj (Ap $One_One $f) (: $neg (@ (Ap $Onto $f)))))))))
   (P $LOG "的唯一标准模型满足这四条公理, 因而是理论" $INIT "的唯一标准模型. (对于公理"
      (Code "SELECT_AX") ", 我们需要使用" (Ref "sec-1.4.2") "所给出的" (Sem $epsilon)
      "的定义; 对于公理" (Code "INFINITY_AX") ", 我们需要" (&= (Sem $ind) $I:rm)
      "是无穷集合这一事实.)")
   (P "理论" $INIT "是HOL逻辑的" (Em "初始") "理论. 扩张" $INIT "的理论将称为" (Em "标准理论") ".")
   (H4. "实现理论" $LOG "和" $INIT #:id "sec-2.4.4")
   (P "实现将理论" $LOG "和" $INIT "合并为一个理论" (Code "bool")
      ". 它包括这两个理论的所有常量和公理, 并且包括关于这些常量的若干导出的结果. 关于实现中的"
      (Code "bool") "理论的更多内容, 见" (I "DESCRIPTION") ".")
   (H4. "一致性" #:id "sec-2.4.5")
   (P "一个(标准)理论是" (Em "一致的")
      ", 如果并非其签名上的每个相继式都可以使用HOL逻辑从该理论的公理导出, 或者等价地说, 如果特定的相继式"
      (Thm $F:sf) (Em "不能") "如此导出.")
   (P "理论的一个(标准)模型的存在足以确立其一致性. 这是因为, 根据可靠性定理 (" (Ref "sec-2.3.2")
      "), 任何能够从理论的公理导出的相继式都将被该模型所满足, 而相继式" (Thm $F:sf)
      "在任何标准模型中都从不被满足. 所以特别地, 初始理论" $INIT "是一致的.")
   (P "然而, 一个理论可能是一致的, 却不拥有标准模型. 这是因为" (Em "标准") "模型这一概念的限制性相当强" --
      "特别地, 在这样的模型中, 对于如何解释整数及其算术并没有选择的余地. "
      "著名的Gödel不完全性定理确保了存在这样的相继式, 它们在所有的标准模型中都被满足 (即它们是"
      (Q "真的") "), 但是在HOL逻辑中不可证明.")))
