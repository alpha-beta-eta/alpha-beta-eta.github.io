#lang racket
(provide hol_logic_p3)
(require SMathML "hol_logic_defs.rkt")
(define $s_i (_ $s $i))
(define $c_i (_ $c:sf $i))
(define $S_Xs (app $S $Xs))
(define $s-tuple (&cm (app (_ $s $1) $Xs) $..h (app (_ $s $n) $Xs)))
(define $exs (: $exist (Vars (_ $x_1 $sigma_1) $..c (_ $x_n $sigma_n)) $.))
(define $ex-sum (Ex (Vars $x_1 $..c $x_n) $t))
(define $tcx (SbV $t $c:sf $x $n))
(define $inf-body (&conj (Ap $One_One $f) (: $neg (@ (Ap $Onto $f)))))
(define $inf-term (Ex (_ $f (&-> $alpha $alpha)) $inf-body))
(define $n+m (&+ $n $m))
(define $XXs (&cm $Xs $Xs^))
(define $XXs-in (&in (par0 $XXs) (Uni^ $n+m)))
(define $gam (Cl-in $gamma $as $as^))
(define $ty-as (Ty-in $sigma))
(define $qop (Sb $q $op:a $alpha))
(define $c_bool (_ $c:sf $bool))
(define (dep-dom n)
  (pare (prod (&= $i $1) n (app (SemM (Ty-in $sigma_i)) $Xs))))
(define $eq-fg
  (lambda (dom cod)
    (All (Vars (_ $f (&-> dom cod)) (_ $g (&-> dom cod))) (&= $f $g))))
(define $yp-set
  (setI (&in $y (app (SemM $ty-as) $Xs))
        (&= (At (SemM (Cl-in $p)) $Xs $y) $1)))
;a theory laid out as a four-line tuple
(define (Theory4 a b c d)
  (angb (Lines (: a $cm) (: b $cm) (: c $cm) d)))
(define hol_logic_p3
  (list
   (H3. "理论的扩张" #:id "sec-2.5")
   (P "理论" $Thy^ "称为理论" $Thy "的一个" (Em "扩张") ", 如果:"
      (RList
       (list (&sube (Struc) (Struc $Thy^)) ".")
       (list (&sube (Sig) (Sig $Thy^)) ".")
       (list (&sube (Axioms) (Axioms $Thy^)) ".")
       (list (&sube (Theorems) (Theorems $Thy^)) ".")))
   (P "在这种情形下, 较大的理论" $Thy^ "的任意模型" $M^ "都可以以如下方式限制为较小的理论" $Thy
      "的一个模型. 首先, 只需忘掉" $M^ "在不属于" (Struc) "或" (Sig) "的常量处的值, " $M^ "就产生了" $Thy
      "的结构和签名的一个模型. 将这个模型记作" $M ", 那么对于所有的" (&in $sigma (Types)) ", "
      (&in $t (Terms)) "以及所有适当的上下文, 我们有"
      (MB (Eqs (list (SemM (Ty-in $sigma)) $= (SemM^ (Ty-in $sigma)))
               (list (SemM (Tm-in $t)) $= (SemM^ (Tm-in $t)))))
      "于是, 如果" (tu0 Γ $t) "是" (Sig) "上的 (因而也是" (Sig $Thy^) "上的) 一个相继式, 那么"
      (Sat Γ $t) "当且仅当" (Sat Γ $t $M^) ". 由于" (&sube (Axioms) (Axioms $Thy^)) "并且" $M^ "是"
      $Thy^ "的模型, 可知" $M "是" $Thy "的模型. " $M "将称为理论" $Thy^ "的模型" $M^ "到子理论" $Thy
      "的" (Em "限制") ".")
   (P "在HOL中, 有两种主要的对理论作扩张的机制:"
      (Ul
       (Li "通过常量规约进行扩张 (见" (Ref "sec-2.5.2") ").")
       (Li "通过类型规约进行扩张 (见" (Ref "sec-2.5.5")
           "). {原注: 这一理论扩张机制没有在HOL4系统中实现.}"))
      "第一种机制允许对常量的" (Q "松散规约") " (例如, 像Z记法 " (Cites 6)
      " 中那样); 后者允许引入新的类型和类型运算符. 作为特殊情形 (当被规约的东西是唯一确定的时候), 我们还有:"
      (Ul
       (Li "通过常量定义进行扩张 (见" (Ref "sec-2.5.1") ").")
       (Li "通过类型定义进行扩张 (见" (Ref "sec-2.5.4") ").")))
   (P "这些机制将在以下各小节中描述. 它们都产生" (Em "定义性扩张")
      ", 这是在如下意义上说的: 它们通过加入以已有常量和类型的性质来定义的新常量和新类型来扩张理论. "
      "它们的关键性质是, 如果原来的理论拥有(标准)模型, 那么扩张后的理论也是如此. 所以, 从理论" $INIT
      "开始的一系列这样的扩张保证产生具有标准模型的理论, 因而产生一致的理论. "
      "也可以只通过加入新的未加解释的常量和类型来扩张理论. 这保持一致性, 但如果没有额外的公理, "
      "就不太可能有用. 然而, 当加入任意的新" (Em "公理")
      "时, 无法保证一致性得到保持. Bertrand Russell曾将公设相对于定义的好处比作盗窃相对于诚实劳动的好处. "
      "{原注: 见Russell的书" (I "Introduction to Mathematical Philosophy")
      "第71页.} 由于引入不一致的公理化实在是太过容易, 我们强烈建议HOL系统的用户抵制加入公理的诱惑, "
      "而是诚实地在定义性的理论中劳作.")
   (H4. "通过常量定义进行扩张" #:id "sec-2.5.1")
   (P "签名" $SigO "上的一个" (Em "常量定义") "是一个形式为" $c=t "的公式, 使得:"
      (RList
       (list $c:sf "不是" $SigO "中任何常量的名字;")
       (list (_ $t $sigma) "是" $TermsO "中的一个封闭项;")
       (list "在" (_ $t $sigma) "中出现的所有类型变量也在" $sigma "中出现.")))
   (P "给定理论" $Thy "和" (Sig) "上的一个这样的常量定义, 那么" $Thy "通过" $c=t "进行的"
      (Em "定义性扩张") "是由下式定义的理论" (+def $c=t) ":"
      (MB (&= (+def $c=t)
              (ang0 (&cm (Struc) (&cup (Sig) (cur0 (tu0 $c:sf $sigma)))
                         (&cup (Axioms) (cur0 $c=t)) (Theorems))))))
   (P "注意, 在" (Ref "sec-2.4.2") "从理论" $MIN "形成理论" $LOG
      "时, 通过常量定义进行扩张的机制就已经被隐式地使用了. 因此, 以本小节的记号, 我们有"
      (MB (apply Tab "right center right left"
                 (for/list ((r (in-list $LOG-axioms))
                            (i (in-naturals)))
                   (define ext (: $+def (ang0 (apply : r))))
                   (if (= i 0)
                       (list $LOG $= $MIN ext)
                       (list $ $ $ ext))))))
   (P "如果" $Thy "拥有标准模型, 那么扩张" (+def $c=t) "也是如此. 这将作为" (Ref "sec-2.5.2")
      "中相应结果的推论得到证明, 其方法是表明通过常量定义进行扩张实际上是通过常量规约进行扩张的一种特殊情形. "
      "(这一归约要求我们处理的是" (Ref "sec-2.4.3") "的意义上的" (Em "标准")
      "理论, 因为尽管常量定义不需要存在量化, 陈述常量规约的机制却需要它.)")
   ((remark) "在什么构成正确的常量定义这一定义中, 条件 (iii) 是一个重要的限制, 没有它就不能保证一致性. "
    "为了看出这一点, 考虑项" $inf-term ", 它表达了类型" $alpha
    " (所指称的元素的集合) 是无穷的这一命题. 这个项包含类型变量" $alpha ", 而该项的类型" $bool
    "则不包含. 因此, 根据 (iii),"
    (MB (&= $c_bool $inf-term))
    "不被允许作为常量定义. 问题在于, 定义的右边的意义随" $alpha
    "而变化, 而左边的常量的意义却是固定的, 因为它不包含" $alpha ". 确实, 如果我们被允许以这个定义扩张一致的理论"
    $INIT ", 那么结果将是一个不一致的理论. 这是因为, 在右边将" $alpha "实例化为" $ind "会产生一个可以从" $INIT
    "的公理证明的项, 因而" (&= $c_bool $T:sf) "在扩张后的理论中可证明. 但是同样地, 将" $alpha "实例化为"
    $bool "会使得右边的否定可以从" $INIT "的公理证明, 因而" (&= $c_bool $F:sf)
    "在扩张后的理论中也可证明. 将这些定理组合起来, 我们有" (&= $T:sf $F:sf) ", 即" $F:sf
    "在扩张后的理论中可证明.")
   (H4. "通过常量规约进行扩张" #:id "sec-2.5.2")
   (P "常量规约引入满足任意给定的(一致的)性质的常量 (或者常量的集合). 例如, "
      "一个理论可以通过常量规约来扩张, 以拥有两个类型为" $bool "的新常量" (bb 1) "和" (bb 2) ", 使得"
      (: $neg (@= (bb 1) (bb 2))) ". 这个规约并没有唯一地定义" (bb 1) "和" (bb 2) ", 因为它既被"
      (&= (bb 1) $T:sf) "和" (&= (bb 2) $F:sf) "满足, 也被" (&= (bb 1) $F:sf) "和" (&= (bb 2) $T:sf)
      "满足. 为了确保这样的规约是一致的, 只有在已经证明新常量所要具有的性质是一致的之后, 才能作出这样的规约. "
      "例如, 这排除了引入三个布尔常量" (bb 1) ", " (bb 2) "和" (bb 3) "使得"
      (&!= (bb 1) (bb 2)) ", " (&!= (bb 1) (bb 3)) "且" (&!= (bb 2) (bb 3)) ".")
   (P "设" $ex-sum "是一个公式, 其中" (Vec $x $n) "是互异的变量. 如果" (Thm $ex-sum)
      ", 那么常量规约允许引入新的常量" (Vec $c:sf $n) "满足"
      (MB (Thm $tcx) ",")
      "其中" $tcx "表示同时以" (Vec $c:sf $n) "分别代换" (Vec $x $n) "的结果. 当然, 每个常量" $c_i
      "的类型必须与相应的变量" $x_i "的类型相同. 为了确保这一扩张机制保持拥有模型这一性质, "
      "还要对这些类型施加一个更加技术性的要求: 它们中的每一个都必须包含在" $t
      "中出现的所有类型变量. 这一条件将在下面的" (Ref "sec-2.5.3") "中进一步讨论.")
   (P "形式地说, 理论" $Thy "的一个" (Em "常量规约") "由以下内容给出:")
   (P (B "数据")
      (MB (ang0 (&cm $cs $spec-lam))))
   (P (B "条件")
      (RList
       (list (Vec $c:sf $n) "是互异的名字, 并且不是" (Sig) "中任何常量的名字.")
       (list (&in (Lam (Vars (_ $x_1 $sigma_1) $..c (_ $x_n $sigma_n)) (_ $t $bool)) (Terms)) ".")
       (list "对于" (&<= $1 $i $n) ", 有" (&= (tyvars (_ $t $bool)) (tyvars $sigma_i)) ".")
       (list (&in (: $exs $t) (Theorems)) ".")))
   (P "标准理论" $Thy "通过这样的常量规约进行的扩张记作"
      (MB $T+spec ",")
      "并被定义为理论:"
      (MB (Theory4
           (Struc)
           (&cup (Sig) (cur0 (&cm (_ (cc 1) $sigma_1) $..h (_ (cc $n) $sigma_n))))
           (&cup (Axioms) (cur0 $tcx))
           (Theorems))))
   ((proposition) "如果理论" $Thy "具有标准模型, 那么理论" $T+spec "也具有标准模型.")
   ((proof) "设" $M "是" $Thy "的一个标准模型. 令" (&= $as (Vec $alpha $m)) "是在公式" $t
    "中出现的互异类型变量的列表. 那么" (Tm-in $t) "是上下文中的项, 其中" (&= $xs (Vec $x $n))
    ". (如果有必要的话, 改变" $t "中的任何绑定变量以使其与" $xs "不同.) 在模型" $M
    "中解释这个上下文中的项产生"
    (MB (&in (SemM (Tm-in $t)) (ProdXs $m (&-> (dep-dom $n) $2))) ".")
    "现在, " (Ex $xs $t) "在" (Theorems) "中, 因而根据可靠性定理 (" (Ref "sec-2.3.2")
    "), 这个相继式被" $M "满足. 使用" (Ref "sec-2.4.2") "所给出的" $exist:id
    "的语义, 这意味着对于所有的" (&in $Xs (Uni^ $m)) ", 集合"
    (MB (&= $S_Xs
            (setI (&in $ys (&c* (app (SemM (Ty-in $sigma_1)) $Xs) $..c
                                (app (SemM (Ty-in $sigma_n)) $Xs)))
                  (&= (At (SemM (Tm-in $t)) $Xs $ys) $1))))
    "是非空的. 由于它也是" $Uni "中集合的有限积的子集, 可知它是" $Uni "的元素 (使用宇宙的性质"
    (B "Sub") "和" (B "Prod") "). 所以, 我们可以应用全局选择函数"
    (&in $ch (prod (&in $X $Uni) $X)) "来选出一个特定的元素"
    (MB (: (&= (par0 $s-tuple) (app $ch $S_Xs)) $in
           (prod (&= $i $1) $n (app (SemM (Ty-in $sigma_i)) $Xs))) ",")
    (app (SemM (Tm-in $t)) $Xs) "在该元素处取值" $1 ". 将" $M "扩张为" $T+spec "的签名的一个模型" $M^
    ", 其方法是将它在每个新常量" (tu0 $c_i $sigma_i) "处的值定义为"
    (MB (: (&= (appl $M^ $c_i $sigma_i) $s_i) $in (ProdXs $m (app (SemM $sigma_i) $Xs))) ".")
    "注意, 常量规约的定义中的条件 (iii) 确保了" $as "是每个类型" $sigma_i "的典范上下文, 于是"
    (&= (Sem $sigma_i) (Sem (Ty-in $sigma_i))) ", 因此" $s_i "确实是上述积的元素."
    (P "由于" $t "是" $T+spec "的子理论" $Thy "的一个项, 如" (Ref "sec-2.5") "开头所说, 我们有"
       (&= (SemM^ (Tm-in $t)) (SemM (Tm-in $t))) ". 因而, 根据" $s_i "的定义, 对于所有的"
       (&in $Xs (Uni^ $m)) "有"
       (MB (&= (app (app (SemM^ (Tm-in $t)) $Xs) $s-tuple) $1) ".")
       "那么, 使用" (Ref "sec-1.3.3") "中关于代换的语义的" (Ref "lem-4") "以及" (SemM^ $c_i)
       "的定义, 我们最终得到对于所有的" (&in $Xs (Uni^ $m)) "有"
       (MB (&= (app (SemM^ $tcx) $Xs) $1) ",")
       "或者换言之, " $M^ "满足" $tcx ". 因而, " $M^ "是" $T+spec "的模型, 正如所需."))
   (P "常量规约中所断言存在的常量不一定是唯一确定的. 相应地, " $T+spec "可能有许多不同的模型, 它们到" $Thy
      "的限制都是" $M "; 上述构造通过利用宇宙上的全局选择函数, 以统一的方式产生了这样的一个模型.")
   (P "通过常量定义" $c=t "进行扩张, 是通过常量规约进行扩张的一种特殊情形. 这是因为, 令" $t^ "是公式"
      (&= (_ $x $sigma) (_ $t $sigma)) ", 其中" (_ $x $sigma) "是不在" (_ $t $sigma)
      "中出现的变量. 那么, 显然有" (Thm (Ex (_ $x $sigma) $t^))
      ", 于是我们可以应用常量规约的方法来得到理论"
      (MB (Ext $Thy "spec" $c:sf (Lam (_ $x $sigma) $t^)) ".")
      "但是, 由于" (Sb $t^ (_ $c:sf $sigma) (_ $x $sigma)) "就是" $c=t ", 这一扩张恰好产生" (+def $c=t)
      ". 所以, 作为该命题的一个推论, 我们有: 对于" $Thy "的每个标准模型" $M ", 都存在" (+def $c=t)
      "的一个标准模型" $M^ ", 它到" $Thy "的限制是" $M ". 与常量规约的情形相反, " $M^ "由" $M
      "和常量定义唯一确定.")
   (H4. "关于HOL中的常量的评注" #:id "sec-2.5.3")
   (P "注意, 在证明扩张机制保持拥有标准模型这一性质时, 是如何需要常量规约的定义中的条件 (iii) 的. "
      "它的作用是确保所引入的常量经由其类型, 与松散地规约它们的公式对类型变量具有相同的依赖. 这种情况和"
      (Ref "sec-2.5.1") "的评注中所讨论的是一样的. 在某种意义上, 在该评注所给出的例子中, "
      "造成问题的与其说是通过引入常量进行扩张的方法, 不如说是HOL的句法, 它不允许常量显式地依赖于类型变量 "
      "(以类型运算符能够做到的那种方式). 因此, 在这个例子中, 我们会希望引入一个显式依赖于" $alpha "的"
      (Q "多态") "常量" (app $c_bool $alpha) ", 并将其定义为" $inf-term
      ". 那么, 在扩张后的理论中, 我们可以导出" (&= (app $c_bool $ind) $T:sf) "和"
      (&= (app $c_bool $bool) $F:sf) ", 但是现在不会产生矛盾, 因为" (app $c_bool $ind) "和"
      (app $c_bool $bool) "是不同的.")
   (P "在HOL的当前版本中, 常量是(名字, 类型)序对. 我们可以设想对HOL句法的一个小小的扩充, 其带有"
      (Q "多态") "常量, 由序对" (tu0 $c:sf (Ty-in $sigma)) "指定, 其中现在" (Ty-in $sigma)
      "是上下文中的类型, 而列表" $as "很可能包含不在" $sigma
      "中出现的额外类型变量. 这样的一个序对会产生特定的常量项" (app (_ $c:sf $sigma) $as)
      ", 并且更一般地, 产生通过将类型变量" $alpha_i "实例化为类型" $tau_i "而从它得到的常量项"
      (app (_ $c:sf $sigma^) $ts) " (所以, " $sigma^ "是以" $ts "代换" $as "所得到的" $sigma
      "的实例). 这种多态常量的新句法可以与已有的复合类型的句法 (见" (Ref "sec-1.2") ") 相比较: 一个" $n
      "元类型运算符" $op "产生了一个依赖于" $n "个类型变量的复合类型" $op:a
      ". 类似地, 上述的多态常量的句法记录了它们如何依赖于类型变量 (以及常量具有哪个一般类型).")
   (P "然而, 显式地记录常量对类型变量的依赖会造成相当累赘的句法, 在实践中我们希望尽可能地避免它. 如果"
      (tu0 $c:sf (Ty-in $sigma)) "中的类型上下文" $as "实际上是" $sigma "的" (Em "典范")
      "上下文, 即恰好包含" $sigma "的类型变量, 那么就有可能避免它. 这是因为, 此时我们可以应用"
      (Ref "sec-1.2.3") "的" (Ref "lem-1") "来推断多态常量" (app (_ $c:sf $sigma^) $ts)
      "可以没有歧义地缩写为普通常量" (_ $c:sf $sigma^) -- "缺失的信息" $ts "可以从" $sigma^
      "以及签名中给出的关于常量" $c:sf "的信息重构出来. 从这个角度来看, " (Ref "sec-2.5.1") "和"
      (Ref "sec-2.5.2") "中的相当技术性的附加条件 (iii) 就变得没那么神秘了: 它们恰好确保了, "
      "在引入新常量时我们总是只与典范上下文打交道, 所以能够没有歧义地使用普通常量而非多态常量. 以这种方式, "
      "我们避免了使已有的句法复杂化, 其代价是在一定程度上限制了这些理论扩张机制的适用性.")
   (H4. "通过类型定义进行扩张" #:id "sec-2.5.4")
   (P "初始理论" $INIT "中的每个(单态)类型" $sigma "都确定了宇宙" $Uni "中的一个集合" (Sem $sigma)
      ". 然而, " $Uni "中的集合比" $INIT "中的类型多得多. 特别地, 尽管" $Uni "在取" (Sem $sigma)
      "的非空子集这一运算下封闭, 却没有相应的机制来形成" $sigma "的" (Q "子类型")
      ". 相反, 子集是经由特征函数间接地指称的, 由此类型为" (&-> $sigma $bool) "的封闭项" $p "确定了子集"
      (setI (&in $x (Sem $sigma)) (&= (app (Sem $p) $x) $1))
      " (如果它非空, 那么它就是宇宙中的一个集合). 然而, 拥有一种引入作为已有类型的子类型的新类型的机制是有用的. "
      "在HOL中, 这样的类型是通过引入一个新的类型常量, 并断言一条公理来定义的, 该公理将其刻画为指称与一个已有类型 "
      "(称为" (Em "表示类型") ") 的某个非空子集处于双射 (即一一对应) 的集合. 例如, 类型" $num "被定义为等于类型"
      $ind "的一个可数子集, 公理" (Code "INFINITY_AX") "保证了它的存在 (见" (Ref "sec-2.4.3") ").")
   (P "除了定义类型以外, 能够定义类型运算符也是方便的. 一个例子是类型运算符" $inj
      ", 它将一个集合映射到其上的一对一(即单射)函数的集合. 表示" (: (@ $sigma) $inj) "的"
      (&-> $sigma $sigma) "的子集将由谓词" $One_One "定义. 另一个例子是二元的笛卡尔积类型运算符" $prod:ty
      ". 它的定义方法是, 选取一个包含两个类型变量的表示类型, 比如说"
      (: $sigma (bra0 (: (_ $alpha $1) $\; (_ $alpha $2)))) ", 使得对于任意的类型" $sigma_1 "和"
      $sigma_2 ", " (: $sigma (bra0 (: $sigma_1 $\; $sigma_2))) "的一个子集表示" $sigma_1 "和" $sigma_2
      "的笛卡尔积. 这样的定义的细节在" (I "DESCRIPTION") "中关于笛卡尔积理论的一节给出.")
   (P "HOL中的类型必须指称非空集合. 因此, 只有当至少有一个东西使得谓词" $p "成立, 即"
      (Thm (Ex $x (Ap $p $x))) "时, 定义同构于由" $p "所指定的子集的新类型才是一致的. 例如, "
      "定义这样一个二元类型运算符" $iso "是不一致的, 它使得" (: (tu0 $sigma_1 $sigma_2) $iso) "指称从"
      $sigma_1 "到" $sigma_2 "的既一对一又" (Em "到上") "的函数的集合, 因为对于" $sigma_1 "和" $sigma_2
      "的某些取值, 这个集合将是空的; 例如, " (: (tu0 $ind $bool) $iso)
      "将指称空集. 为了避免这种情况, 定义新类型的一个先决条件是表示子集非空.")
   (P "总结一下, 新类型是通过以下步骤定义的:"
      (Ol
       (Li "指定一个已有的类型.")
       (Li "指定这个类型的一个子集.")
       (Li "证明这个子集非空.")
       (Li "规定新类型同构于这个子集.")))
   (P "更详细地说, 定义一个新类型" $op:a "由以下内容构成:"
      (Ol
       (Li "指定一个上下文中的类型, 比如说" (Ty-in $sigma (Vec $alpha $n)) ". 类型" $sigma "称为"
           (Em "表示类型") ", 而类型" $op:a "意在同构于" $sigma "的一个子集.")
       (Li "指定一个类型为" (&-> $sigma $bool) "的上下文中的封闭项, 比如说" (Cl-in $p (Vec $alpha $n))
           ". 项" $p "称为" (Em "特征函数") ". 它定义了" $op:a "所要同构于的" $sigma "的子集. "
           "{原注: 将" $p "限制为封闭的, 即没有自由变量, 其原因在于若非如此, 为了一致性, "
           "所定义的类型运算符将不得不依赖于 (即作为其函数) 那些变量. 这样的依赖类型不是 (还不是!) HOL系统的一部分.}")
       (Li "证明" (Thm $ExPx) ".")
       (Li "断言一条公理, 说明" $op:a "同构于由" $p "所选出的" $sigma "的子集.")))
   (P "为了使其形式化, 理论" $LOG "提供了在" (Ref "sec-2.4.2") "所定义的多态常量" $TyDef ". 公式"
      (ExTyDef $op:a) "断言存在一个一对一映射" $f ", 它从" $op:a "映到使得" $p "为真的" $sigma
      "的元素的子集之上. 因而, 刻画" $op:a "的公理是:"
      (MB (Thm (ExTyDef $op:a))))
   (P "因此, 在理论" $Thy "中定义一个新类型" $op:a "由引入" $op "作为新的" $n
      "元类型运算符, 以及引入上述公理作为新公理构成. 形式地说, 理论" $Thy "的一个" (Em "类型定义")
      "由以下内容给出:")
   (P (B "数据")
      (MB (ang0 (&cm $op:a $sigma (_ $p (&-> $sigma $bool))))))
   (P (B "条件")
      (RList
       (list (tu0 $op $n) "不是" (Struc) "中的类型常量的名字.")
       (list (Ty-in $sigma (Vec $alpha $n)) "是上下文中的类型, 其中" (&in $sigma (Types)) ".")
       (list (_ $p (&-> $sigma $bool)) "是" (Terms) "中的封闭项, 其类型变量都在" (Vec $alpha $n)
             "中出现.")
       (list (&in $ExPx (Theorems)) ".")))
   (P "标准理论" $Thy "通过这样的类型定义进行的扩张记作"
      (MB $T+tydef ",")
      "并被定义为理论"
      (MB (Theory4
           (&cup (Struc) (cur0 (tu0 $op $n)))
           (Sig)
           (&cup (Axioms) (cur0 (ExTyDef $op:a)))
           (Theorems))))
   ((proposition) "如果理论" $Thy "具有标准模型, 那么理论" $T+tydef "也具有标准模型.")
   (P "我们不直接给出这个结果的证明, 而是将其作为下一小节中相应命题的推论推导出来.")
   (H4. "通过类型规约进行扩张" #:id "sec-2.5.5")
   (P "(注意: 这一理论扩张机制没有在HOL4系统中实现. 它由T. Melham提出, 并改进了R. Jones和R. Arthan的一个建议.)")
   (P "类型定义机制允许我们通过将类型具体表示为已有类型的" (Q "子类型")
      "来引入新的类型. 但是, 我们可能希望引入满足某个性质的新类型, 而不必给出该类型的明确表示. "
      "例如, 我们可能想要以满足" (Thm ($eq-fg $alpha $one)) "的原子类型" $one "来扩张" $INIT
      ", 而不在" $INIT "中选取一个特定的类型, 并说" $one "与它的一个单元素子集处于双射. "
      "(其想法在于, 表示类型的选取与能够在HOL中表达的" $one "的性质无关.) "
      "本小节所描述的机制提供了实现这一点的一种方法, 同时又保持了拥有标准模型这一至关重要的性质, 从而维持了一致性.")
   (P "每个涉及单个类型变量" $alpha "的封闭公式" $q "都可以被认为是在规约类型" $tau "的性质"
      (Sb $q $tau $alpha) ". 它在模型中的解释具有形式"
      (MB (: (&in (Sem (Cl-in $q $alpha))
                  (&= (prod (&in $X $Uni) (app (Sem (Ty-in $bool $alpha)) $X))
                      (prod (&in $X $Uni) $2)
                      (&-> $Uni $2)))) ",")
      "这是宇宙上的一个特征函数, 它确定了子集"
      (setI (&in $X $Uni) (&= (app (Sem (Cl-in $q $alpha)) $X) $1)) ", 由宇宙中使得性质" $q
      "成立的那些集合构成. 要确保引入满足" (Sb $q $nu $alpha) "的新原子类型" $nu
      "的一致性, 最一般的方式是证明" (Q (Ex $alpha $q))
      ". 然而, 这样的在类型上进行量化的公式不是 {原注: 还不是!} HOL逻辑的一部分, 所以我们必须间接地进行" --
      "以一个能够用HOL句法形式地表达的(逻辑上更弱的)公式来替代该公式. 所使用的公式是"
      (MB (&=> (@ (ExTyDef $alpha)) $q) ",")
      "其中" $sigma "是一个类型, " (_ $p (&-> $sigma $bool)) "是一个封闭项, 并且二者都不涉及类型变量"
      $alpha ". 这个公式说的是" (Q $q "对于任何与由" $p "所确定的" $sigma "的子类型处于双射的类型成立")
      ". 如果这个公式是可证明的, 并且该子类型是非空的, 即如果"
      (MB $ExPx)
      "是可证明的, 那么引入带有满足" (Sb $q $nu $alpha) "的新原子类型" $nu "的扩张就是一致的.")
   (P "在给出这一扩张机制的形式定义时, 将作出两处改进. 首先, 允许" $sigma
      "是多态的, 因而引入的是一个具有适当元数的新类型常量, 而不只是一个原子类型. 其次, "
      "允许上述存在公式 (在将被扩张的理论中) 从一些假设出发得到证明. "
      "{原注: 这一改进增加了该扩张机制的适用性, 而没有增加其表达力. 对于其他的理论扩张机制也可以作类似的改进.} "
      "因此, 理论" $Thy "的一个" (Em "类型规约") "由以下内容给出:")
   (P (B "数据")
      (MB (ang0 (&cm $op:a $sigma $p $alpha Γ $q))))
   (P (B "条件")
      (RList
       (list (tu0 $op $n) "是不在" (Struc) "中的类型常量.")
       (list (Ty-in $sigma (Vec $alpha $n)) "是上下文中的类型, 其中" (&in $sigma (Types)) ".")
       (list (_ $p (&-> $sigma $bool)) "是" (Terms) "中的封闭项, 其类型变量都在"
             $as=n "中出现.")
       (list $alpha "是不同于" $as "中的那些类型变量的类型变量.")
       (list Γ "是" (Terms) "中不涉及类型变量" $alpha "的封闭公式的列表.")
       (list $q "是" (Terms) "中的封闭公式.")
       (list "相继式"
             (MB (Lines (tu0 Γ $ExPx)
                        (tu0 Γ (&=> (@ (ExTyDef $alpha)) $q))))
             "在" (Theorems) "中.")))
   (P "标准理论" $Thy "通过这样的类型规约进行的扩张记作"
      (MB $T+tyspec ",")
      "并被定义为理论"
      (MB (Theory4
           (&cup (Struc) (cur0 (tu0 $op $n)))
           (Sig)
           (&cup (Axioms) (cur0 (tu0 Γ $qop)))
           (Theorems))))
   ((example) "为了实施本小节开头所提到的对" $INIT "的扩张, 我们形成"
    (MB (Ext $INIT "tyspec" (: (par0 $) $one) $bool $p $alpha $empty $q) ",")
    "其中" $p "是项" (Lam (_ $b $bool) $b) "而" $q "是公式" ($eq-fg $beta $alpha)
    ". 因此, 其结果是以满足公理" ($eq-fg $beta $one) "的新类型常量" $one "来扩张" $INIT "的理论."
    (P "为了验证这是对扩张机制的正确应用, 我们必须检查上面的条件 (i) 到 (vii). 只有最后一个是非平凡的: "
       "它施加了从" $INIT "的公理证明两个相继式的义务. 第一个相继式说的是" $p "定义了" $bool
       "的一个有居民的子集, 这当然是成立的, 因为" $T:sf "见证了这一事实. 第二个相继式实际上说的是, "
       "任何与由" $p "所定义的" $bool "的子集处于双射的类型" $alpha "都具有这样的性质: 从任意给定的类型" $beta
       "到它至多存在一个函数; 从" $INIT "的公理证明这一点留作练习."))
   ((proposition) "如果理论" $Thy "具有标准模型, 那么理论" $T+tyspec "也具有标准模型.")
   ((proof) "将" (Vec $alpha $n) "写作" $as ", 并设" (&= $as^ (Vecpr $alpha $m)) "是在" Γ "和" $q
    "中出现, 但是不在列表" (&cm $as $alpha) "中的类型变量的列表."
    (P "设" $M "是" $Thy "的一个标准模型. 由于" (Cl-in $p) "是类型为" (&-> $sigma $bool)
       "的上下文中的项, 在" $M "中解释它产生"
       (MB (&in (SemM (Cl-in $p))
                (&= (ProdXs $n (app (SemM (Ty-in (&-> $sigma $bool))) $Xs))
                    (ProdXs $n (&-> (app (SemM $ty-as) $Xs) $2)))) "."))
    (P "不失一般性, 我们可以假定" Γ "由单个公式" $gamma "构成. (只需将" Γ
       "替换为它所包含的公式的合取, 并约定如果" Γ "为空, 那么这个合取是" $T:sf ".) 根据对" $as^
       "的假设以及条件 (v) {译注: 原文此处写作条件 (iv), 应为笔误, 本证明末尾亦然}, " $gam
       "是上下文中的项. {原注: 注意" $gam
       "中的两个逗号. 第一个分隔开两个类型变量的列表; 第二个将类型变量与项变量分开.} 在" $M
       "中解释它产生"
       (MB (&in (SemM $gam)
                (&= (prod $XXs-in (app (SemM (Ty-in $bool (&cm $as $as^))) $XXs))
                    (&-> (Uni^ $n+m) $2))) "."))
    (P "现在, " (tu0 $gamma $ExPx) "在" (Theorems) "中, 因而根据可靠性定理 (" (Ref "sec-2.3.2")
       "), 这个相继式被" $M "满足. 使用" (Ref "sec-2.4.2") "所给出的" $exist:id "的语义以及"
       (Ref "sec-2.2") "中相继式的满足的定义, 这意味着对于所有的" $XXs-in ", 如果"
       (&= (app (SemM $gam) $XXs) $1) ", 那么集合"
       (MB $yp-set)
       "是非空的. {译注: 原文此处及本证明的余下部分将" (app (SemM $ty-as) $Xs) "写作" (SemM $ty-as)
       ", 省去了参数" $Xs ", 译文将其补上.} (这使用了" $p "不涉及类型变量" $as^ "这一事实, 于是根据"
       (Ref "sec-1.3.3") "中的" (Ref "lem-3") " {译注: 原文此处写作引理4, 但这里涉及的是类型变量, 应为引理3}, 有"
       (&= (app (SemM (Cl-in $p $as $as^)) $XXs) (app (SemM (Cl-in $p)) $Xs))
       ".) 由于它也是" $Uni "中一个集合的子集, 根据宇宙的性质" (B "Sub") "可知这个集合是" $Uni
       "的元素. 所以, 定义"
       (MB (&= $S_Xs
               (Cases (list $yp-set (Txt "如果对于某个" $Xs^ "有" (&= (app (SemM $gam) $XXs) $1)))
                      (list $1 (Txt "否则")))))
       "{译注: 原文条件中的上下文漏掉了" $as^ "} 我们就有" $S "是一个函数" (&-> (Uni^ $n) $Uni) ". 将" $M
       "扩张为" $Thy^ " {译注: 即" $T+tyspec "} 的签名的一个模型" $M^ ", 其方法是将它在新的" $n
       "元类型常量" $op "处的值定义为这个函数" $S ". 注意, " $sigma ", " $p ", " $gamma "和" $q "在" $M^
       "中的值与在" $M "中的值相同, 因为这些表达式不涉及新的类型常量" $op ".")
    (P "对于每个" $Xs-in ", 如果对于某个" $Xs^ "有" (&= (app (SemM $gam) $XXs) $1) ", 就将"
       (_ $i $Xs) "定义为子集" (&sube $S_Xs (app (SemM $ty-as) $Xs))
       "的包含函数, 否则将其定义为将" (&in $0 $1) "送到" (app $ch (app (SemM $ty-as) $Xs)) "的函数"
       (&-> $1 (app (SemM $ty-as) $Xs)) ". 那么, "
       (&in (_ $i $Xs) (@-> $S_Xs (app (SemM^ $ty-as) $Xs))) ", 因为"
       (&= (SemM^ $ty-as) (SemM $ty-as)) ". 使用" (Ref "sec-2.4.2") "所给出的" $TyDef
       "的语义, 我们有对于任意的" $XXs-in ", 如果" (&= (app (SemM^ $gam) $XXs) $1) ", 那么"
       (MB (&= (At (SemM^ $TyDef) (&cm (app (SemM^ $ty-as) $Xs) $S_Xs)
                   (app (SemM^ (Cl-in $p)) $Xs) (_ $i $Xs))
               $1) ".")
       "因此, " $M^ "满足相继式"
       (MB (tu0 $gamma (ExTyDef $op:as)) ".")
       "但是, 由于相继式" (tu0 $gamma (&=> (@ (ExTyDef $alpha)) $q)) "在" (Theorems) "中, 它被模型" $M
       "满足, 因而也被模型" $M^ "满足 (因为该相继式不涉及新的类型常量" $op "). 在这个相继式中将" $alpha
       "实例化为" $op:as " (这是可允许的, 因为根据条件 (v), " $alpha "不在" $gamma
       "中出现), 我们就有" $M^ "满足相继式"
       (MB (tu0 $gamma (&=> (@ (ExTyDef $op:as)) (Sb $q $op:as $alpha))) ".")
       "应用Modus Ponens, 我们得出结论: " $M^ "满足" (tu0 $gamma (Sb $q $op:as $alpha)) ", 因此" $M^ "是"
       $Thy^ "的模型, 正如所需."))
   (P "通过类型定义进行扩张, 实际上是通过类型规约进行扩张的一种特殊情形. 为了看出这一点, 设"
      (ang0 (&cm $op:a $sigma (_ $p (&-> $sigma $bool)))) "是理论" $Thy "的一个类型定义. 选取一个不同于"
      (Vec $alpha $n) "的类型变量" $alpha ", 令" $q "表示公式"
      (MB (ExTyDef $alpha) ".")
      "那么, " (ang0 (&cm $op:a $sigma $p $alpha $empty $q)) "满足成为" $Thy
      "的类型规约所必需的所有条件. 由于" $qop "就是" (ExTyDef $op:a) ", 我们有"
      (MB (&= $T+tydef (Ext $Thy "tyspec" $op:a $sigma $p $alpha $empty $q)) ".")
      "因此, " (Ref "sec-2.5.4") "中的命题是上述命题的一种特殊情形.")
   (P "在通过类型规约进行的扩张中, 对新引入的类型常量所断言的性质" $q
      "不一定唯一地确定该类型常量 (哪怕是在双射的意义下). 相应地, 扩张后的理论可能有许多不同的标准模型, 它们到"
      $Thy "的限制都是给定的模型" $M ". 与之相对, 类型定义在双射的意义下唯一地确定了新的类型常量, "
      "并且扩张后的理论的任何两个限制为原来理论的同一个模型的模型都是同构的.")
   (H2 "参考文献")
   (Bib
    '("Peter B. Andrews. An Introduction to Mathematical Logic and Type Theory: To Truth Through Proof. "
      "Computer Science and Applied Mathematics Series. Academic Press, 1986.")
    '("Alonzo Church. A formulation of the simple theory of types. "
      "Journal of Symbolic Logic, 5:56&ndash;68, 1940.")
    '("M. Gordon, R. Milner, and C. P. Wadsworth. Edinburgh LCF: A Mechanised Logic of Computation, "
      "volume 78 of Lecture Notes in Computer Science. Springer-Verlag, 1979.")
    '("F. K. Hanna and N. Daeche. Specification and verification using higher-order logic: A case study. "
      "In G. Milne and P. A. Subrahmanyam, editors, Formal Aspects of VLSI Design: "
      "Proceedings of the 1985 Edinburgh Workshop on VLSI, pages 179&ndash;213. North-Holland, 1986.")
    '("R. Milner, M. Tofte, and R. Harper. The Definition of Standard ML. MIT Press, 1990.")
    '("M. Spivey. The Z Notation. Prentice-Hall, 1989."))))
