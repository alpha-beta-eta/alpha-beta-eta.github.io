#lang racket
(provide hott_rijke_p4)
(require SMathML "hott_rijke_defs.rkt")
;local notation
(define $k+1 (&+ $k $1))
(define (Fin_ n) (_ $Fin n))
(define $Fin_0 (Fin_ $0))
(define $Fin_k (Fin_ $k))
(define $Fin_k+1 (Fin_ $k+1))
(define-sf*
  ($dist "dist")
  ($zero "zero")
  ($skip-zero "skip-zero")
  ($pred "pred")
  ($neg-two "neg-two")
  ($skip-neg-two "skip-neg-two")
  ($is-split-surjective "is-split-surjective")
  ($classical-Fin "classical-Fin")
  ($constant "constant")
  ($unary-op "unary-op"))
(define $dist_N (_ $dist $NN))
(define (dist x y) (appl $dist_N x y))
(define $classical-Fin_k (_ $classical-Fin $k))
;divisibility and congruence
(define $dvd (Mo "&mid;"))
(define-infix*
  (&dvd $dvd))
(define $mod (Mo "mod" #:attr* '((lspace "0.7em") (rspace "0.35em") (mathvariant "sans-serif"))))
(define (Mod e k) (: e $mod k))
(define (Cong a b k) (Mod (&equiv a b) k))
;the standard finite types
(define (In x) (app $i x))
(define $iota_k+1 (_ $iota $k+1))
(define $blank (Mi "&ndash;"))
(define (Cls x [n $k+1]) (_ (bra0 x) n))
(define (Jx f x) (: f $af x))
(define (iC x) (Jx $iota (Cls x)))
(define $succ_k (_ $succ $k))
(define $succ_k+1 (_ $succ $k+1))
(define $zero_k (_ $zero $k))
(define $skip-zero_k (_ $skip-zero $k))
(define $skip-zero_k+1 (_ $skip-zero $k+1))
(define $pred_k (_ $pred $k))
(define $Univ_0 (_ $Universe $0))
(define (Z/ n) (&/ $ZZ n))
(define $Z/k+1 (Z/ (@ $k+1)))
(define $NN_k+1 (_ $NN $k+1))
(define $simrel (Mo "&sim;"))
(define $sim:quot (Mi "&sim;"))
(define (Neg x) (: $- x))
;layouts: definitions by pattern matching and calculations with reasons
(define (Df l r) (list l $:= r))
(define (DefTab . row*) (apply Tab "right center left" row*))
(define (Defs2 . row*)
  (apply Tab #:attr* '((columnspacing "0.28em 0.28em 2.5em 0.28em 0.28em"))
         "right center left right center left" row*))
(define (Calc . row*)
  (apply Tab #:attr* '((columnspacing "0.28em 0.28em 2.5em"))
         "right center left left" row*))
(define (Laws . row*)
  (apply Tab #:attr* '((columnspacing "4em")) "center center" row*))
(define (=by l) (Mover (Mo "=") l))
(define (And a b) (split8 a (Txt "和") b))
(define (Both a b) (: a (Txt "&nbsp;且&nbsp;") b))
(define hott_rijke_p4
  (list
   (H2. "借助Curry-Howard解释的模算术" #:id "ch-7")
   (P "我们现在已经完整地描述了Martin-Löf的依赖类型论. 接下来要靠我们自己在其中发展一些数学了, "
      "而Martin-Löf的依赖类型论非常适合初等数学, 例如基础数论, 一些代数以及组合学. "
      "在类型论中发展基础数学所用到的基本想法是Curry-Howard解释. "
      "它是逻辑到类型论的一个翻译, 我们将用它来表达整除性, 同余关系等数学概念.")
   (P "我们还将引入以" $NN "为指标的标准有限类型的族" $Fin
      ", 并展示如何给每个" $Fin_k+1 "配备模" $k+1
      "的整数的群结构. 我们在这里的目标是演示如何在类型论中做这些事情, "
      "所以我们将力求高度的精确.")
   (H3. "Curry-Howard解释" #:id "sec-7.1")
   (P "Curry-Howard解释是逻辑到类型论中的一个解释. 回想一下, 在类型论中, "
      "逻辑框架与关于数学对象的汇集的一般理论之间并不是分离的, "
      "而在以一阶逻辑中的公理来假定的Zermelo-Fraenkel集合论这种更传统的设定中, 二者是分离的. "
      "数学基础的这两个方面在类型论中是统一的. 因此, Curry-Howard解释的想法是"
      "把命题表达为类型, 并把这些类型的元素看作它们的证明. 我们用一个例子来说明这个想法.")
   ((Example #:id "e-7.1.1")
    "称一个自然数" $d (B "整除") "一个自然数" $n ", 如果存在一个自然数" $k "使得"
    (&= (&d* $d $k) $n) ". 为了在类型论中表示整除谓词, 我们需要定义一个" (Em "类型")
    (MB (&dvd $d $n) ",")
    "它的元素是" $d "整除" $n "的见证. 换言之, " (&dvd $d $n)
    "应当是由配备了一个identification " (&= (&d* $d $k) $n) "的自然数" $k
    "构成的类型. 一般地, 配备了" (Ty $y (app $B $x)) "的" (Ty $x $A) "的类型表示为类型"
    (Sigma (Ty $x $A) (app $B $x)) ". 因此, 存在量词 (" $exist
    ") 经由Curry-Howard解释到类型论中的解释用的是" Σ "-类型.")
   ((Definition #:id "e-7.1.2")
    "考虑两个自然数" $d "和" $n ". 如果有一个类型为"
    (MB (&:= (&dvd $d $n) (Sigma (Ty $k $NN) (&= (&d* $d $k) $n))))
    "的元素, 我们就说" $d (B "整除") $n ".")
   ((Remark #:id "e-7.1.3")
    "整除关系的这个用" Σ "-类型给出的类型论定义有两个重要的推论:"
    (Enum "i"
          (Li "证明" (&dvd $d $n) "成立的主要方式是构造一个由自然数" $k
              "和identification " (Ty $p (&= (&d* $d $k) $n)) "组成的序对"
              (tu0 $k $p) ".")
          (Li "在证明中使用假设" (Ty $H (&dvd $d $n)) "的主要方式是对变量" $H
              "进行" Σ "-归纳. 于是我们可以假设一个自然数" $k "和一个identification "
              (Ty $p (&= (&d* $d $k) $n)) ", 以继续进行证明.")))
   ((Example #:id "e-7.1.4")
    "正如存在量词 (" $exist ") 经由Curry-Howard解释被翻译为" Σ
    "-类型, 全称量词 (" $forall ") 在类型论中经由Curry-Howard解释的翻译是" Π
    "-类型. 例如, 每个自然数都能被" $1 "整除这一断言在类型论中表达为"
    (MB (Pi (Ty $x $NN) (&dvd $1 $x)) ".")
    "换言之, 为了证明每个数" (Ty $x $NN) "都能被" $1
    "整除, 我们需要构造一个依赖函数"
    (MB (Ty (Lam $x (app $p $x)) (Pi (Ty $x $NN) (&dvd $1 $x))) ".")
    "我们通过构造一个以" (Ty $x $NN) "为指标的元素"
    (MB (Ty (app $p $x) (Sigma (Ty $k $NN) (&= (&d* $1 $k) $x))))
    "来做到这一点. 这样的元素" (app $p $x) "构造为序对" (tu0 $x (app $q $x))
    ", 其中identification " (Ty (app $q $x) (&= (&d* $1 $x) $x)) "由" $NN
    "上乘法的左单位律得到, 它是在" (ExRef "5.5") "中构造的."
    (Br)
    "类似地, 每个自然数" $k "都整除" $0 ", 即" (&dvd $k $0)
    ", 这一事实的类型论证明是由自然数" $0 "和从" $NN
    "上乘法的右零化律得到的identification " (Ty $p (&= (&d* $k $0) $0))
    "组成的序对" (tu0 $0 $p) ". 这个identification也是在" (ExRef "5.5") "中构造的.")
   (P "在下面的命题中, 我们将看到如何使用类型为" (&dvd $d $x) "的假设的例子.")
   ((Proposition #:id "e-7.1.5")
    "考虑三个自然数" $d ", " $x "和" $y ". 如果" $d "整除三个数" $x ", " $y "和"
    (&+ $x $y) "中的任意两个, 那么它也整除第三个.")
   ((proof)
    "我们只证明如果" $d "整除" $x "和" $y ", 那么它整除" (&+ $x $y)
    ". 剩下的两个断言, 即如果" $d "整除" $y "和" (&+ $x $y) "则它整除" $x
    ", 以及如果" $d "整除" $x "和" (&+ $x $y) "则它整除" $y ", 留作"
    (ExRef "7.1") "."
    (Br)
    "假设" $d "同时整除" $x "和" $y ". 按假设, 我们有元素"
    (MB (And (Ty $H (Sigma (Ty $k $NN) (&= (&d* $d $k) $x)))
             (Ty $K (Sigma (Ty $k $NN) (&= (&d* $d $k) $y)))) ".")
    "由于变量" $H "和" $K "的类型是" Σ "-类型, 我们对" $H "和" $K "进行" Σ
    "-归纳. 于是我们可以假设一个配备了identification " (Ty $p (&= (&d* $d $k) $x))
    "的自然数" (Ty $k $NN) ", 以及一个配备了identification "
    (Ty $q (&= (&d* $d $l) $y)) "的自然数" (Ty $l $NN)
    ". 我们现在的目标是构造一个identification"
    (MB (&= (&d* $d (@ (&+ $k $l))) (&+ $x $y)) ".")
    "我们把这样的identification构造为一个连接" (&cdot $alpha (@ (&cdot $beta $gamma)))
    ", 其中identification " $alpha ", " $beta "和" $gamma "的类型如下:"
    (MB (: (&d* $d (@ (&+ $k $l))) (=by $alpha)
           (&+ (&d* $d $k) (&d* $d $l)) (=by $beta)
           (&+ $x (&d* $d $l)) (=by $gamma)
           (&+ $x $y)) ".")
    "identification " $alpha "由" $NN "上的乘法对加法满足分配律这一事实得到, 这在"
    (ExRef "5.5" " (c)") "中已经证明. identification " $beta "和" $gamma
    "用函数在路径上的作用来构造:"
    (MB (And (&:= $beta (app (_ $ap (Lam $t (&+ $t (&d* $d $l)))) $p))
             (&:= $gamma (app (_ $ap (Lam $t (&+ $x $t))) $q))) ".")
    "为了完成" (&dvd $d (&+ $x $y)) "的证明, 注意我们已经构造了序对"
    (MB (Ty (tu0 (&+ $k $l) (&cdot $alpha (@ (&cdot $beta $gamma))))
            (Sigma (Ty $k $NN) (&= (&d* $d $k) (&+ $x $y)))) "."))
   (P "逻辑到类型论的完整的Curry-Howard解释还涉及析取, 合取, 蕴涵和相等的解释.")
   (P "例如, 析取的引入规则和消去规则是"
      (MB (Rules (Rule #f $P (&disj $P $Q))
                 (Rule #f $Q (&disj $P $Q))
                 (Txt "和")
                 (Rule #f (&=> $P $R) (&=> $Q $R) (&=> (&disj $P $Q) $R))))
      "这两条引入规则断言, 只要" $P "成立, " (&disj $P $Q) "就成立, 而只要" $Q "成立, "
      (&disj $P $Q) "也成立. 这些规则类似于余积的引入规则, 后者断言有函数"
      (Ty $inl (&-> $A (&+ $A $B))) "和" (Ty $inr (&-> $B (&+ $A $B)))
      ". 此外, 余积的非依赖消去原理对任意类型" $C "给出一个函数"
      (MB (&-> (@ (&-> $A $C)) (@ (&-> (@ (&-> $B $C)) (@ (&-> (&+ $A $B) $C))))))
      "这又类似于析取的消去规则. 因此, 析取在类型论中的Curry-Howard解释是余积.")
   (P "为了把合取解释到类型论中, 我们观察到合取的引入规则和消去规则是"
      (MB (Rules (Rule #f $P $Q (&conj $P $Q))
                 (Txt "和")
                 (Rule #f (&conj $P $Q) $P)
                 (Rule #f (&conj $P $Q) $Q)))
      "积类型具有这样的结构: 配对运算"
      (Ty $pair (&-> $A (@ (&-> $B (&c* $A $B)))))
      "以及投影" (Ty $pr_1 (&-> (&c* $A $B) $A)) "和" (Ty $pr_2 (&-> (&c* $A $B) $B))
      "给出了合取的引入规则和消去规则的解释. 因此, 合取在类型论中的Curry-Howard解释是积. "
      "我们在" (Href "#table-I.1" "表I.1") "中总结了完整的Curry-Howard解释.")
   (CTable
    #:attr* '((id "table-I.1"))
    (Tr (Th #:attr* '((colspan "2")) "Curry-Howard解释"))
    (Row "命题" "类型")
    (Row "证明" "元素")
    (Row "谓词" "类型族")
    (Row $top $unit)
    (Row $bottom $emptyT)
    (Row (&disj $P $Q) (&+ $A $B))
    (Row (&conj $P $Q) (&c* $A $B))
    (Row (&=> $P $Q) (&-> $A $B))
    (Row (&neg $P) (&-> $A $emptyT))
    (Row (: (_ $exist $x) (app $P $x)) (Sigma (Ty $x $A) (app $B $x)))
    (Row (: (_ $forall $x) (app $P $x)) (Pi (Ty $x $A) (app $B $x)))
    (Row (&= $x $y) (&= $x $y)))
   (Center "表I.1 " (I "逻辑到类型论中的Curry-Howard解释") ".")
   ((Remark #:id "e-7.1.6")
    "然而我们应当指出, 尽管Curry-Howard解释突出了逻辑与类型论之间的相似之处, "
    "它们之间也有一些差异. 一个重要的差异是类型可以包含许多元素, 而在逻辑中, "
    "命题通常被认为是" (Em "证明无关的")
    ". 这意味着, 要确立一个命题的真, 重要的只是它" (Em "能否") "被证明, "
    "而不是它能以多少种不同的方式被证明. 为了处理一般的类型与逻辑之间的这一不同, "
    "我们将在" (Href "#part-2" "第II部分") "中引入一种把逻辑解释到类型论中的更精细的方式. 在"
    (Ref "ch-12") "中, 我们将定义类型" (app $is-prop $A) ", 它表达类型" $A
    "是一个命题这一性质. 此外, 我们将在" (Ref "ch-14")
    "中引入" (Em "命题截断") "运算, 并用它以这样一种方式把逻辑解释到类型论中: "
    "所有逻辑断言都被解释为满足是命题这一条件的类型.")
   (H3. $NN "上的同余关系" #:id "sec-7.2")
   (P "在逻辑到类型论的Curry-Howard解释中, 关系也是取类型为值的. 更具体地说, 类型"
      $A "上的一个二元关系是一个以" (Ty (&cm $x $y) $A) "为指标的类型族"
      (appl $R $x $y) ". 这样的关系有时被称为" (Em "类型式的") " (typal).")
   ((Definition #:id "e-7.2.1")
    "考虑一个类型" $A ". " $A "上的一个(类型式的)" (B "二元关系")
    "定义为一个以" (Ty (&cm $x $y) $A) "为指标的类型族" (appl $R $x $y)
    ". 给定" $A "上的一个二元关系" $R ", 如果" $R "配备了"
    (MB (Ty $rho (Pi (Ty $x $A) (appl $R $x $x))) ",")
    "我们就说" $R "是" (B "自反的") "; 如果" $R "配备了"
    (MB (Ty $sigma (Pi (Ty (&cm $x $y) $A) (&-> (appl $R $x $y) (appl $R $y $x)))) ",")
    "我们就说" $R "是" (B "对称的") "; 如果" $R "配备了"
    (MB (Ty $tau (Pi (Ty (&cm $x $y $z) $A)
                     (&-> (appl $R $x $y) (@ (&-> (appl $R $y $z) (appl $R $x $z)))))) ",")
    "我们就说" $R "是" (B "传递的") ". " $A "上的一个(类型式的)" (B "等价关系")
    "是" $A "上一个自反, 对称且传递的二元类型式关系.")
   (P "为了用Curry-Howard解释在类型论中定义模" $k
      "的同余关系, 我们将对任意三个自然数" $x ", " $y "和" $k ", 定义一个" (Em "类型")
      (MB (Cong $x $y $k) ",")
      "它由" $x "模" $k "同余于" $y "的证明构成. 我们将直接解释Gauss在他的"
      (I "Disquisitiones Arithmeticae") " [12] 中给出的同余关系的定义, "
      "以此来定义这个类型: 两个数" $x "和" $y "模" $k "同余, 如果" $k "整除" $x
      "与" $y "之间的对称差" (dist $x $y) ". 回想一下, " (dist $x $y) "是在"
      (ExRef "6.5") "中递归地定义的:"
      (MB (DefTab (Df (dist $0 $0) $0)
                (Df (dist $0 (&+ $y $1)) (&+ $y $1))
                (Df (dist (&+ $x $1) $0) (&+ $x $1))
                (Df (dist (&+ $x $1) (&+ $y $1)) (dist $x $y)))))
   ((Definition #:id "e-7.2.2")
    "考虑三个自然数" (Ty (&cm $k $x $y) $NN) ". 如果有一个类型为"
    (MB (&:= (Cong $x $y $k) (&dvd $k (dist $x $y))))
    "的元素, 我们就说" $x (B "模" $k "同余于") $y ".")
   ((Example #:id "e-7.2.3")
    "例如, " (Cong $k $0 $k) ". 为了看出这一点, 我们必须证明"
    (&dvd $k (dist $k $0)) ". 由于" (&= (dist $k $0) $k) ", 只需证明"
    (&dvd $k $k) ". 也就是说, 我们必须构造一个配备了identification "
    (Ty $p (&= (&i* $k $l) $k)) "的自然数" $l ". 当然, 我们选取" (&:= $l $1)
    ", 而等式" (&= (&i* $k $1) $k) "由" $NN "上乘法的右单位律成立, 这在"
    (ExRef "5.5") "中已经证明.")
   ((Proposition #:id "e-7.2.4")
    "对每个" (Ty $k $NN) ", 模" $k "的同余关系是一个等价关系.")
   ((proof)
    "自反性由" (&= (dist $x $x) $0) "以及任何数都整除" $0
    "这一事实得出. 对称性由对任意两个自然数" $x "和" $y "都有"
    (&= (dist $x $y) (dist $y $x)) "这一事实得出."
    (Br)
    "因此, 这个断言中非平凡的部分是传递性. 这里我们用到这样一个事实: 对任意三个自然数"
    $x ", " $y "和" $z ", 等式"
    (MB (Lines (&= (&+ (dist $x $y) (dist $y $z)) (dist $x $z))
               (&= (&+ (dist $y $z) (dist $x $z)) (dist $x $y))
               (&= (&+ (dist $x $z) (dist $x $y)) (dist $y $z))))
    "中至少有一个成立. 这一事实的一个形式证明由对" $x ", " $y "和" $z
    "的六种可能的排列顺序进行情形分析给出:"
    (MB (Tab #:attr* '((columnspacing "3em")) "left left"
             (list (: (Both (&<= $x $y) (&<= $y $z)) ",")
                   (: (Both (&<= $x $z) (&<= $z $y)) ","))
             (list (: (Both (&<= $y $z) (&<= $z $x)) ",")
                   (: (Both (&<= $y $x) (&<= $x $z)) ","))
             (list (: (Both (&<= $z $x) (&<= $x $y)) ",")
                   (: (Both (&<= $z $y) (&<= $y $x)) "."))))
    "因此, 由" (ExRef "6.5" " (b)") "和" (Ref "e-7.1.5") "可知, 如果"
    (&dvd $k (dist $x $y)) "且" (&dvd $k (dist $y $z)) ", 那么"
    (&dvd $k (dist $x $z)) ".")
   (H3. "标准有限类型" #:id "sec-7.3")
   (P "标准有限集在经典上定义为集合" (setI (&in $x $NN) (&< $x $k))
      ". 这就引出了如何在类型论中解释子集" (setI (&in $x $A) (app $P $x))
      "的问题.")
   (P "由于类型论是以元素自带其类型的方式建立起来的, "
      "子集的形成方式与集合论中不同; 在集合论中, 对" $A "上的任意谓词" $P
      ", 用概括公理来形成集合" (setI (&in $x $A) (app $P $x))
      ". Curry-Howard解释规定谓词被解释为依赖类型. 因此, 使得" (app $P $x)
      "成立的元素" (&in $x $A) "的集合, 在类型论中被解释为配备了一个元素(一个证明)"
      (Ty $p (app $P $x)) "的项" (Ty $x $A) "的类型. 换言之, 我们把子集"
      (setI (&in $x $A) (app $P $x)) "解释为类型" (Sigma (Ty $x $A) (app $P $x)) ".")
   ((Remark #:id "e-7.3.1")
    "细心的读者现在可能已经注意到, 子集" (setI (&in $x $A) (app $P $x))
    "在类型论中的解释与命题" (: (_ $exist (@ (&in $x $A))) (app $P $x))
    "的解释是相同的, 而子集" (setI (&in $x $A) (app $P $x))
    "在数学中扮演的角色确实与命题" (: (_ $exist (@ (&in $x $A))) (app $P $x))
    "大不相同. 这指出了存在量词的Curry-Howard解释的一个小问题. "
    "尽管存在量词的Curry-Howard解释仍然是有用且重要的, 我们还是将在"
    (Ref "sec-14.3") "中在类型论中重新解释存在量词.")
   (P "由于子集被解释为" Σ "-类型, 标准有限类型的" (Q "经典") "定义是"
      (MB (&:= $classical-Fin_k (Sigma (Ty $x $NN) (&< $x $k))) ".")
      "这是标准有限类型的一个完全没有问题的定义. 然而, "
      "Martin-Löf依赖类型论中标准有限类型的通常定义是一个更直接的递归定义, "
      "它充分利用了依赖类型论的归纳构造.")
   ((Definition #:id "e-7.3.2")
    "我们递归地定义" $NN "上的" (B "标准有限类型") "的类型族" $Fin ":"
    (MB (DefTab (Df $Fin_0 $emptyT)
              (Df $Fin_k+1 (&+ $Fin_k $unit))))
    "我们把包含映射" (Ty $inl (&-> $Fin_k $Fin_k+1)) "记作" $i ", 并把点"
    (app $inr $star) "记作" $star ".")
   (P "在" (ExRef "7.7") "中, 你将被要求证明类型" $classical-Fin_k "与" $Fin_k "是同构的.")
   ((Remark #:id "e-7.3.3")
    $NN "上的类型族" $Fin
    "可以被赋予它自己的归纳原理, 至少在目前, 这是对任意" (Ty $k $NN) "在" $Fin_k
    "上作出构造并证明关于这些构造的性质的主要方式. "
    "标准有限类型的归纳原理告诉我们, 标准有限类型的族是由"
    (MB (Lines (Ty $i (&-> $Fin_k $Fin_k+1))
               (Ty $star $Fin_k+1)))
    "归纳生成的. 换言之, 我们可以通过对每个" (Ty $k $NN) "定义"
    (MB (Lines (Ty (_ $g $k) (Pi (Ty $x $Fin_k)
                                 (&-> (app (_ $P $k) $x) (app (_ $P $k+1) (In $x)))))
               (Ty (_ $p $k) (app (_ $P $k+1) $star))))
    "来定义一个依赖函数" (Ty $f (Pi (Ty $k $NN) (Pi (Ty $x $Fin_k) (app (_ $P $k) $x))))
    ". 这样定义的函数" $f "满足判断相等"
    (MB (Tab "right center left"
             (list (app (_ $f $k+1) (In $x)) $jeq
                   (appl (_ $g $k) $x (app (_ $f $k) $x)))
             (list (app (_ $f $k+1) $star) $jeq (_ $p $k))))
    "这些判断相等完全确定了函数" $f ", 因此我们也可以用模式匹配来给出这样的归纳定义:"
    (MB (DefTab (Df (app (_ $f $k+1) (In $x)) (appl (_ $g $k) $x (app (_ $f $k) $x)))
              (Df (app (_ $f $k+1) $star) (_ $p $k)))))
   (P "我们将经常使用模式匹配定义, 原因有二: (i) 这样的定义很简洁, "
      "(ii) 它们展示了对所定义的对象成立的判断相等. "
      "这些判断相等是我们关于那个对象所知道的全部, "
      "而证明关于它的一个断言, 往往就归结为找到一种应用这些判断相等的方式.")
   (P "为了说明这种使用标准有限类型的方式, 我们定义包含函数"
      (&-> $Fin_k $NN) ", 并证明它们是单射. 为了证明" $iota_k "是单射, 我们还将证明"
      $iota_k "是有界的.")
   ((Definition #:id "e-7.3.4")
    "我们归纳地定义包含映射" (Ty $iota_k (&-> $Fin_k $NN)) ":"
    (MB (DefTab (Df (app $iota_k+1 (In $x)) (app $iota_k $x))
              (Df (app $iota_k+1 $star) $k))))
   ((Lemma #:id "e-7.3.5")
    "函数" (Ty $iota (&-> $Fin_k $NN)) "是有界的, 其意义是对每个" (Ty $x $Fin_k)
    "都有" (&< (app $iota $x) $k) ".")
   ((proof)
    "证明是通过归纳进行的. 在基础情形中没有什么需要证明的. 在归纳步骤中, 我们有不等式"
    (&< (&jeq (app $iota_k+1 (In $x)) (app $iota_k $x)) $k $k+1)
    ", 其中第一个不等式由归纳假设成立, 并且我们还有"
    (MB (&< (&jeq (app $iota_k+1 $star) $k) $k+1) "."))
   ((Proposition #:id "e-7.3.6")
    "对每个" (Ty $k $NN) ", 包含函数" (Ty $iota_k (&-> $Fin_k $NN)) "都是单射.")
   ((proof)
    "我们递归地定义一个函数"
    (Ty (appl (_ $alpha $k) $x $y)
        (&-> (@ (&= (app $iota_k $x) (app $iota_k $y))) (@ (&= $x $y))))
    ":"
    (MB (Defs2 (append (Df (appl (_ $alpha $k+1) (In $x) (In $y) $p)
                           (app (_ $ap $i) (appl (_ $alpha $k) $x $y $p)))
                       (Df (appl (_ $alpha $k+1) (In $x) $star $p)
                           (app $ex-falso (app $f $p))))
               (append (Df (appl (_ $alpha $k+1) $star (In $y) $p)
                           (app $ex-falso (app $g $p)))
                       (Df (appl (_ $alpha $k+1) $star $star $p) $refl))))
    "其中" (Ty $f (&-> (@ (&= (app $iota_k+1 (In $x)) (app $iota_k+1 $star))) $emptyT))
    "和" (Ty $g (&-> (@ (&= (app $iota_k+1 $star) (app $iota_k+1 (In $y)))) $emptyT))
    "由对任意" (Ty $z $Fin_k) "有" (&< (&jeq (app $iota_k+1 (In $z)) (app $iota_k $z)) $k)
    "这一事实, 以及" (&jeq (app $iota_k+1 $star) $k) "这一事实得到.")
   (H3. "模" $k+1 "的自然数" #:id "sec-7.4")
   (P "在经典数学中, 给定集合" $A "上的一个等价关系" $simrel ", 商" (&/ $A $sim:quot)
      "配备了一个商映射" (Ty $q (&-> $A (&/ $A $sim:quot)))
      ", 它满足两条重要的性质: (1) 映射" $q "满足条件"
      (MB (&<-> (&= (app $q $x) (app $q $y)) (: $x $simrel $y)) ",")
      "以及 (2) 映射" $q "是满射. 第一个条件被称为商映射的" (B "有效性") ".")
   (P "在经典数学中, 如果对每个" (&in $b $B) "都存在一个元素" (&in $a $A) "使得"
      (&= (app $f $a) $b) ", 就称映射" (Ty $f (&-> $A $B))
      "是满射. 因此, 按照Curry-Howard解释, 如果映射" (Ty $f (&-> $A $B))
      "配备了一个依赖函数"
      (MB (Pi (Ty $b $B) (Sigma (Ty $a $A) (&= (app $f $a) $b))) ",")
      "那么它就是满射.")
   (P "然而, 满射性的这一解释有一个微妙的问题. 它比经典的满射概念要强一些, 因为依赖函数"
      (Pi (Ty $b $B) (Sigma (Ty $a $A) (&= (app $f $a) $b)))
      "为每个元素" (Ty $b $B) "提供了一个" (Em "显式的") "元素" (Ty $a $A)
      "以及一个显式的identification " (Ty $p (&= (app $f $a) $b))
      ", 而在经典的满射概念中, 这样的元素" (&in $a $A)
      "仅仅被断言为存在. 为了强调满射性的Curry-Howard解释比原本想要的更强, "
      "我们作出如下定义, 并将在" (Ref "sec-15.2") "中正式引入满射.")
   ((Definition #:id "e-7.4.1")
    "考虑一个函数" (Ty $f (&-> $A $B)) ". 如果" $f "配备了一个类型为"
    (MB (&:= (app $is-split-surjective $f)
             (Pi (Ty $b $B) (Sigma (Ty $a $A) (&= (app $f $a) $b)))))
    "的元素, 我们就说" $f "是" (B "分裂满射的") ".")
   (P "Martin-Löf的依赖类型论没有形成类型的商的一般方法. 然而, 在" $NN
      "上的同余关系这一特定情形中, 我们可以把模" $k+1 "的自然数的类型定义为标准有限类型"
      $Fin_k+1 ". 我们将证明对每个" (Ty $k $NN) ", " $Fin_k+1 "都配备了一个映射"
      (MB (Ty (Cls $blank) (&-> $NN $Fin_k+1)))
      "并将在" (Ref "e-7.4.7") "和" (Ref "e-7.4.8")
      "中证明这个映射在分裂满射的意义上满足条件 (1) 和 (2).")
   (P "为了准备商映射" (Cls $blank) "的定义, 我们将首先定义" $Fin_k+1
      "的一个零元素以及每个" $Fin_k "上的后继函数. 我们还将定义一个辅助函数"
      (Ty $skip-zero_k (&-> $Fin_k $Fin_k+1))
      ", 它用于后继函数的定义. 然后, 映射" (Cls $blank) "通过迭代后继函数来定义.")
   ((Definition #:id "e-7.4.2")
    (Enum "i"
          (Li "我们递归地定义" (B "零元素") (Ty $zero_k $Fin_k+1) ":"
              (MB (DefTab (Df (_ $zero $0) $star)
                        (Df (_ $zero $k+1) (In $zero_k))))
              "由于" $zero_k "的下标与其类型的下标不匹配, 我们常常把" $Fin_k+1
              "的零元素简单地写作" $zero "或" $0 ".")
          (Li "我们递归地定义函数" (Ty $skip-zero_k (&-> $Fin_k $Fin_k+1)) ":"
              (MB (DefTab (Df (app $skip-zero_k+1 (In $x)) (In (app $skip-zero_k $x)))
                        (Df (app $skip-zero_k+1 $star) $star))))
          (Li "我们递归地定义" (B "后继函数") (Ty $succ_k (&-> $Fin_k $Fin_k)) ":"
              (MB (DefTab (Df (app $succ_k+1 (In $x)) (app $skip-zero_k $x))
                        (Df (app $succ_k+1 $star) $zero_k))))))
   ((Definition #:id "e-7.4.3")
    "对任意" (Ty $k $NN) ", 我们对" $x "递归地定义映射"
    (Ty (Cls $blank) (&-> $NN $Fin_k+1)) ":"
    (MB (DefTab (Df (Cls $0) $0)
              (Df (Cls (&+ $x $1)) (Jx $succ_k+1 (Cls $x))))))
   (P "我们的下一个中间目标是证明对任意自然数" $x "有"
      (Cong $x (iC $x) $k+1)
      ". 这一事实是下面这个简单引理的推论, 这个引理将帮助我们用映射"
      (Ty $iota (&-> $Fin_k $NN)) "进行计算.")
   ((Lemma #:id "e-7.4.4")
    "我们作出三个断言:"
    (Enum "i"
          (Li "对任意" (Ty $k $NN) ", 有一个identification"
              (MB (&= (app $iota $zero_k) $0)))
          (Li "对任意" (Ty $k $NN) "和任意" (Ty $x $Fin_k) ", 我们有"
              (MB (&= (app $iota (app $skip-zero_k $x)) (&+ (app $iota $x) $1)) "."))
          (Li "对任意" (Ty $k $NN) "和任意" (Ty $x $Fin_k) ", 我们有"
              (MB (Cong (app $iota (app $succ_k $x)) (&+ (app $iota $x) $1) $k) "."))))
   ((proof)
    "对于第一个断言, 我们递归地定义一个identification "
    (Ty (_ $alpha $k) (&= (app $iota $zero_k) $0)) ":"
    (MB (DefTab (Df (_ $alpha $0) $refl)
              (Df (_ $alpha $k+1) (_ $alpha $k))))
    "对于第二个断言, 我们递归地定义一个identification "
    (Ty (app (_ $beta $k) $x) (&= (app $iota (app $skip-zero_k $x)) (&+ (app $iota $x) $1)))
    ":"
    (MB (DefTab (Df (app (_ $beta $k+1) (In $x)) (app (_ $beta $k) $x))
              (Df (app (_ $beta $k+1) $star) $refl)))
    "对于第三个断言, 我们同样递归地定义一个元素"
    (Ty (app (_ $gamma $k) $x) (Cong (app $iota (app $succ_k $x)) (&+ (app $iota $x) $1) $k))
    ". 为了得到"
    (MB (Ty (app (_ $gamma $k+1) (In $x))
            (Cong (app $iota (app $succ_k+1 (In $x))) (&+ (app $iota (In $x)) $1) $k+1)) ",")
    "我们计算"
    (MB (Calc (list (app $iota (app $succ_k+1 (In $x))) $jeq
                    (app $iota (app $skip-zero $x)) (Txt "根据" $succ "的定义"))
              (list "" $= (&+ (app $iota $x) $1) (Txt "根据断言 (ii)."))))
    "由于模" $k+1 "的同余关系是自反的, 我们从上面计算中的identification得到"
    (app (_ $gamma $k+1) (In $x)) ". 为了得到"
    (MB (Ty (app (_ $gamma $k+1) $star)
            (Cong (app $iota (app $succ_k+1 $star)) (&+ (app $iota $star) $1) $k+1)) ",")
    "我们计算"
    (MB (Calc (list (app $iota (app $succ_k+1 $star)) $jeq (app $iota $0)
                    (Txt "根据" $succ "的定义"))
              (list "" $= $0 (Txt "根据断言 (i)"))
              (list "" $equiv $k+1 (Txt "根据例子7.2.3"))
              (list "" $jeq (&+ (app $iota $star) $1) (Txt "根据" $iota "的定义."))))
    "{译注: 原文第三步引用的是例子7.1.4, 但这里用到的是" (Cong $k $0 $k)
    ", 应为" (Ref "e-7.2.3") ".}")
   ((Proposition #:id "e-7.4.5")
    "对任意" (Ty $x $NN) ", 我们有"
    (MB (Cong (iC $x) $x $k+1) "."))
   ((proof)
    "证明是对" $x "的归纳. 事实"
    (MB (Cong (iC $0) $0 $k+1))
    "可以从" (&= (&jeq (iC $0) (app $iota $0)) $0) "这一事实直接得出, 后者已在"
    (Ref "e-7.4.4") "中证明. 在归纳步骤中, 我们必须证明"
    (MB (Cong (iC (&+ $x $1)) (&+ $x $1) $k+1) ".")
    "这可以从下面的计算得出"
    (MB (Calc (list (iC (&+ $x $1)) $jeq (app $iota (Jx $succ_k+1 (Cls $x)))
                    (Txt "根据" (Cls $blank) "的定义"))
              (list "" $equiv (&+ (iC $x) $1) (Txt "根据引理7.4.4"))
              (list "" $equiv (&+ $x $1) (Txt "根据归纳假设.")))))
   (P "在能够证明" (Ref "e-7.4.7") "和" (Ref "e-7.4.8") "之前, 我们还需要一个事实.")
   ((Proposition #:id "e-7.4.6")
    "对任意满足" (&< $x $d) "的自然数" $x ", 我们有"
    (MB (&<-> (&dvd $d $x) (&= $x $0)) ".")
    "因此, 对任意两个满足" (&< (dist $x $y) $k) "的自然数" $x "和" $y ", 我们有"
    (MB (&<-> (Cong $x $y $k) (&= $x $y)) "."))
   ((proof)
    "注意蕴涵" (&-> (&= $x $0) (&dvd $d $x)) "是平凡的, 所以只需证明正向的蕴涵"
    (MB (&-> (&dvd $d $x) (&= $x $0)) ".")
    "如果" (&jeq $x $0) ", 这个蕴涵显然成立. 因此我们只需在假设"
    (&< (&+ $x $1) $d) "的前提下, 证明" (&dvd $d (&+ $x $1)) "蕴涵"
    (&= (&+ $x $1) $0) ". 换言之, 我们将从假设" (&< (&+ $x $1) $d) "和"
    (&dvd $d (&+ $x $1)) "推出矛盾. 为了得到矛盾, 我们使用"
    (ExRef "6.4" " (c)") ", 由它可知只需证明" (&<= $d (&+ $x $1)) "."
    (Br)
    "我们对类型为" (&dvd $d (&+ $x $1)) "的(未命名的)变量进行" Σ
    "-归纳, 于是我们可以假设一个配备了identification "
    (Ty $p (&= (&i* $d $k) (&+ $x $1))) "的自然数" $k ". 在" (&jeq $k $0)
    "的情形中, 我们经由" (Ref "e-6.4.2") "立即得到矛盾, 因为我们得到"
    (&= $0 (&d* $d $0) (&+ $x $1)) ". 在" (&jeq $k (app $succ_N $k^))
    "的情形中, 可以得出"
    (MB (&= (&jeq (&<= $d (&+ (&i* $d $k^) $d)) (&i* $d $k)) (&+ $x $1)) "."))
   ((Theorem #:id "e-7.4.7")
    "考虑一个自然数" $k ". 那么对任意" (Ty (&cm $x $y) $NN) ", 我们有"
    (MB (&<-> (&= (Cls $x) (Cls $y)) (Cong $x $y $k+1)) "."))
   ((proof)
    "首先注意, 由于根据" (Ref "e-7.3.6") ", " $iota "是单射, 我们有"
    (MB (&<-> (&= (Cls $x) (Cls $y)) (&= (iC $x) (iC $y))) ".")
    "由于根据" (Ref "e-7.3.5") ", 不等式" (&< (iC $x) $k+1) "和"
    (&< (iC $y) $k+1) "成立, 由" (Ref "e-7.4.6") "可知"
    (MB (&<-> (&= (iC $x) (iC $y)) (Cong (iC $x) (iC $y) $k+1)) ".")
    "根据" (Ref "e-7.4.5") ", 后一个条件等价于条件"
    (MB (Cong $x $y $k+1) "."))
   ((Theorem #:id "e-7.4.8")
    "对任意" (Ty $x $Fin_k+1) ", 有一个identification"
    (MB (&= (Cls (app $iota $x)) $x) ".")
    "换言之, 映射" (Ty (Cls $blank) (&-> $NN $Fin_k+1)) "是分裂满射的.")
   ((proof)
    "由于根据" (Ref "e-7.3.6") ", " (Ty $iota (&-> $Fin_k+1 $NN))
    "是单射, 只需证明"
    (MB (&= (iC (app $iota $x)) (app $iota $x)) ".")
    "现在注意到" (&< (iC (app $iota $x)) $k+1) "以及" (&< (app $iota $x) $k+1)
    ". 因此, 根据" (Ref "e-7.4.6") ", 只需证明"
    (MB (Cong (iC (app $iota $x)) (app $iota $x) $k+1) ".")
    "这一事实是" (Ref "e-7.4.5") "的一个特例.")
   (H3. "循环群" #:id "sec-7.5")
   (P "现在我们可以对每个" (Ty $k $NN) "定义循环群" (Z/ $k) ". 注意" (Z/ $k)
      "必须配备" $ZZ "关于模" $k "同余关系的商" (Z/ (Mi "&equiv;")) "的结构. 在"
      (&jeq $k $0) "的情形中, 我们有" (Cong $x $y $0) "当且仅当" (&= $x $y)
      ". 这启发了如下定义:")
   ((Definition #:id "e-7.5.1")
    "我们对每个" (Ty $k $NN) "定义类型" (Z/ $k) ":"
    (MB (And (&:= (Z/ $0) $ZZ) (&:= $Z/k+1 $Fin_k+1)) "."))
   (P "由" (ExRef "5.7") "可知, " (Z/ $0) "已经配备了群结构, 但" $Z/k+1
      "上的群结构还有待定义.")
   ((Definition #:id "e-7.5.2")
    "我们定义" $Z/k+1 "上的" (B "加法") "运算"
    (MB (&:= (&+ $x $y) (Cls (&+ (app $iota $x) (app $iota $y)))) ",")
    "并定义" $Z/k+1 "上的" (B "加法逆") "运算"
    (MB (&:= (Neg $x) (Cls (dist (app $iota $x) $k+1))) "."))
   ((Remark #:id "e-7.5.3")
    "以下模" $k+1 "的同余式可以从" (Ref "e-7.4.5") "直接得出:"
    (MB (Tab "right center left"
             (list (app $iota $0) $equiv $0)
             (list (app $iota (&+ $x $y)) $equiv (&+ (app $iota $x) (app $iota $y)))
             (list (app $iota (Neg $x)) $equiv (dist (app $iota $x) $k+1)))))
   (P "在证明" (Z/ $k) "上的加法满足群律之前, 我们必须证明" $NN
      "上的加法保持同余关系.")
   ((Proposition #:id "e-7.5.4")
    "考虑" (Ty (&cm $x $y $x^ $y^) $NN) ". 如果以下三条性质中的任意两条成立, 那么第三条也成立:"
    (Enum "i"
          (Li (Cong $x $x^ $k) ",")
          (Li (Cong $y $y^ $k) ",")
          (Li (Cong (&+ $x $y) (&+ $x^ $y^) $k) ".")))
   ((proof)
    "回想一下, 根据" (ExRef "6.5" " (c)") ", 距离函数" $dist_N "是平移不变的. 因此可得"
    (Div #:attr* '((id "eq-7.5.4-star"))
         (MBL "(&lowast;)" (&<-> (Cong $a $b $k) (Cong (&+ $a $c) (&+ $b $c) $k))))
    "我们将用这一观察来证明这个断言."
    (Br)
    "首先, 假设模" $k "有" (&equiv $x $x^) "和" (&equiv $y $y^) ". 那么由"
    (Href "#eq-7.5.4-star" "式(&lowast;)") "可得"
    (MB (&equiv (&+ $x $y) (&+ $x^ $y) (&+ $x^ $y^)) ".")
    "这表明 (i) 和 (ii) 一起蕴涵 (iii)."
    (Br)
    "接下来, 假设模" $k "有" (&equiv $x $x^) "和" (&equiv (&+ $x $y) (&+ $x^ $y^))
    ". 那么可得"
    (MB (&equiv (&+ $x $y) (&+ $x^ $y^) (&+ $x $y^)) ".")
    "再反方向应用一次" (Href "#eq-7.5.4-star" "式(&lowast;)") ", 我们得到模" $k "有" (&equiv $y $y^)
    ". 这表明 (i) 和 (iii) 一起蕴涵 (ii)."
    (Br)
    "剩下的断言, 即 (ii) 和 (iii) 一起蕴涵 (i), 可以利用加法的交换性, "
    "从 (i) 和 (iii) 一起蕴涵 (ii) 这一事实得出.")
   ((Theorem #:id "e-7.5.5")
    (Z/ $k) "上的加法运算满足Abel群的定律:"
    (MB (Laws (list (&= (&+ $0 $x) $x) (&= (&+ $x $0) $x))
              (list (&= (&+ (@ (Neg $x)) $x) $0) (&= (&+ $x (@ (Neg $x))) $0))
              (list (&= (&+ (@ (&+ $x $y)) $z) (&+ $x (@ (&+ $y $z))))
                    (&= (&+ $x $y) (&+ $y $x))))))
   ((proof)
    (Z/ $0) "上的加法运算满足Abel群的定律这一事实已作为" (ExRef "5.7")
    "给出. 因此我们只证明" $Z/k+1 "上的加法满足Abel群的定律."
    (Br)
    "我们首先注意到, 由" $NN "上加法的交换性可以直接得出" $Z/k+1 "上的加法是交换的."
    (Br)
    "为了证明结合性, 注意根据" (Ref "e-7.4.7") ", 只需证明"
    (MB (Cong (&+ (app $iota (&+ $x $y)) (app $iota $z))
              (&+ (app $iota $x) (app $iota (&+ $y $z))) $k+1) ".")
    "由于" $NN "上的加法保持同余关系 "
    "{译注: 原文此处写作" (Q "addition on " $Z/k+1 " maps preserves the congruence relation")
    ", 应为" $NN "上的加法, 见" (Ref "e-7.5.4") ".}, 并且我们有同余式"
    (MB (Lines (Cong (app $iota (&+ $x $y)) (&+ (app $iota $x) (app $iota $y)) $k+1)
               (: (Cong (app $iota (&+ $y $z)) (&+ (app $iota $y) (app $iota $z)) $k+1) ",")))
    "只需证明"
    (MB (Cong (&+ (@ (&+ (app $iota $x) (app $iota $y))) (app $iota $z))
              (&+ (app $iota $x) (@ (&+ (app $iota $y) (app $iota $z)))) $k+1) ".")
    "这可以由" $NN "上加法的结合性直接得出."
    (Br)
    "为了证明" $Z/k+1 "上的加法满足右单位律, 我们首先观察到只需证明"
    (MB (&= (Cls (&+ (app $iota $x) (app $iota $0))) (Cls (app $iota $x))))
    "因为根据" (Ref "e-7.4.8") ", 有一个identification " (&= (Cls (app $iota $x)) $x)
    ". 根据" (Ref "e-7.4.7") ", 现在只需证明"
    (MB (Cong (&+ (app $iota $x) (app $iota $0)) (app $iota $x) $k+1) ".")
    "这可以从" (&= (app $iota $0) $0) "这一事实直接得出. "
    "于是左单位律可以利用交换性从右单位律得出. 我们把逆元律留作练习.")
   (H3 "习题")
   ((Ex "7.1")
    "完成" (Ref "e-7.1.5") "的证明.")
   ((Ex "7.2")
    "证明整除关系满足偏序集的公理, 即它是自反的, 反对称的和传递的.")
   ((Ex "7.3")
    "对每个" (Ty $n $NN) ", 构造一个依赖函数"
    (MB (Pi (Ty $x $NN) (&-> (@ (&!= $x $0))
                             (@ (&-> (@ (&<= $x $n)) (@ (&dvd $x (&fact $n))))))) "."))
   ((Ex "7.4")
    "定义" (Ty (&:= $1 (Cls $1)) $Fin_k+1) ". 证明对任意" (Ty $x $Fin_k+1) "有"
    (MB (&= (app $succ_k+1 $x) (&+ $x $1)) "."))
   ((Ex "7.5")
    $Fin_k "上的观察相等是一个二元关系"
    (MB (Ty (_ $Eq $k) (&-> $Fin_k (@ (&-> $Fin_k $Univ_0)))) ",")
    "它递归地定义为"
    (MB (Defs2 (append (Df (appl (_ $Eq $k+1) (In $x) (In $y)) (appl (_ $Eq $k) $x $y))
                       (Df (appl (_ $Eq $k+1) (In $x) $star) $emptyT))
               (append (Df (appl (_ $Eq $k+1) $star (In $y)) $emptyT)
                       (Df (appl (_ $Eq $k+1) $star $star) $unit))))
    (Enum "a"
          (Li "证明对任意两个元素" (Ty (&cm $x $y) $Fin_k) "有"
              (MB (&<-> (@ (&= $x $y)) (appl (_ $Eq $k) $x $y)) "."))
          (Li "证明对每个" (Ty $k $NN) ", 函数" (Ty $i (&-> $Fin_k $Fin_k+1)) "是单射.")
          (Li "证明对任意" (Ty $x $Fin_k) "有"
              (MB (&!= (app $succ_k+1 (In $x)) $0) "."))
          (Li "证明对每个" (Ty $k $NN) ", 函数" (Ty $succ_k (&-> $Fin_k $Fin_k)) "是单射.")))
   ((Ex "7.6")
    "前驱函数" (Ty $pred_k (&-> $Fin_k $Fin_k)) "分三步定义, 正如" $Fin_k
    "上后继函数的定义那样."
    (Enum "i"
          (Li "我们定义元素" (Ty (_ $neg-two $k) $Fin_k+1) ":"
              (MB (DefTab (Df (_ $neg-two $0) $star)
                        (Df (_ $neg-two $k+1) (In $star)))))
          (Li "我们递归地定义函数" (Ty (_ $skip-neg-two $k) (&-> $Fin_k $Fin_k+1)) ":"
              (MB (DefTab (Df (app (_ $skip-neg-two $k+1) (In $x)) (In (In $x)))
                        (Df (app (_ $skip-neg-two $k+1) $star) $star))))
          (Li "最后, 我们递归地定义" (B "前驱函数") (Ty $pred_k (&-> $Fin_k $Fin_k)) ":"
              (MB (DefTab (Df (app (_ $pred $k+1) (In $x))
                            (app (_ $skip-neg-two $k) (app $pred_k $x)))
                        (Df (app (_ $pred $k+1) $star) (_ $neg-two $k))))))
    "证明" $pred_k "是" $succ_k "的逆, 即对每个" (Ty $x $Fin_k) "构造identification"
    (MB (And (&= (app $succ_k (app $pred_k $x)) $x)
             (&= (app $pred_k (app $succ_k $x)) $x)) "."))
   ((Ex "7.7")
    "回想一下"
    (MB (&:= $classical-Fin_k (Sigma (Ty $x $NN) (&< $x $k))) ".")
    (Enum "a"
          (Li "证明对每个" (Ty (&cm $x $y) $classical-Fin_k) "有"
              (MB (&<-> (@ (&= $x $y)) (@ (&= (app $pr_1 $x) (app $pr_1 $y)))) "."))
          (Li "由" (Ref "e-7.3.5") "可知, 映射" (Ty $iota (&-> $Fin_k $NN))
              "诱导出一个映射" (Ty $iota (&-> $Fin_k $classical-Fin_k))
              ". 对每个" (Ty $k $NN) "构造一个映射"
              (MB (Ty (_ $alpha $k) (&-> $classical-Fin_k $Fin_k)) ",")
              "并证明对每个" (Ty $x $Fin_k) "和每个" (Ty $y $classical-Fin_k) "有"
              (MB (And (&= (app (_ $alpha $k) (app $iota $x)) $x)
                       (&= (app $iota (app (_ $alpha $k) $y)) $y)) "."))))
   ((Ex "7.8")
    $Z/k+1 "上的乘法运算" (&\|-> (&cm $x $y) (&i* $x $y)) "定义为"
    (MB (&:= (&i* $x $y) (Cls (&i* (app $iota $x) (app $iota $y)))) ".")
    (Enum "a"
          (Li "证明对每个" (Ty (&cm $x $y) $Z/k+1) "有"
              (Cong (app $iota (&i* $x $y)) (&i* (app $iota $x) (app $iota $y)) $k+1) ".")
          (Li "证明对任意满足" (&equiv $x $x^) "且" (Cong $y $y^ $k) "的"
              (Ty (&cm $x $y $x^ $y^) $NN) "有"
              (MB (Cong (&i* $x $y) (&i* $x^ $y^) $k) "."))
          (Li "证明" $Z/k+1 "上的乘法满足交换环的定律:"
              (MB (Laws (list (&= (&i* (@ (&i* $x $y)) $z) (&i* $x (@ (&i* $y $z))))
                              (&= (&i* $x $y) (&i* $y $x)))
                        (list (&= (&i* $1 $x) $x) (&= (&i* $x $1) $x))
                        (list (&= (&i* $x (@ (&+ $y $z))) (&+ (&i* $x $y) (&i* $x $z)))
                              (&= (&i* (@ (&+ $x $y)) $z) (&+ (&i* $x $z) (&i* $y $z)))))))))
   ((Ex "7.9")
    "(带余除法) 考虑两个自然数" $a "和" $b "."
    (Enum "a"
          (Li "构造两个自然数" $q "和" $r ", 使得"
              (&-> (@ (&!= $b $0)) (@ (&< $r $b))) ", 并给出一个identification"
              (MB (&= $a (&+ (&i* $q $b) $r)) "."))
          (Li "证明对任意四个自然数" (&cm $q $q^) "和" (&cm $r $r^)
              ", 若蕴涵" (&-> (@ (&!= $b $0)) (@ (&< $r $b))) "和"
              (&-> (@ (&!= $b $0)) (@ (&< $r^ $b)))
              "成立, 并且有identification"
              (MB (And (&= $a (&+ (&i* $q $b) $r)) (&= $a (&+ (&i* $q^ $b) $r^))) ",")
              "那么" (&= $q $q^) "且" (&= $r $r^) ".")))
   ((Ex "7.10")
    (B $k "-进自然数") "的类型" $NN_k "是一个归纳类型, 它有如下构造子:"
    (MB (Tab "right center left"
             (list (_ $constant $NN_k) $: (&-> $Fin_k $NN_k))
             (list (_ $unary-op $NN_k) $: (&-> $Fin_k (@ (&-> $NN_k $NN_k))))))
    "一个" $k "-进自然数可以经由函数" (Ty (_ $f $k) (&-> $NN_k $NN))
    "转换回一个普通的自然数, " (_ $f $k) "递归地定义为"
    (MB (DefTab (Df (app (_ $f $k) (app (_ $constant $NN_k) $x)) (app $iota $x))
              (Df (app (_ $f $k) (appl (_ $unary-op $NN_k) $x $n))
                  (&+ (&i* $k (@ (&+ (app (_ $f $k) $n) $1))) (app $iota $x)))))
    (Enum "a"
          (Li "证明类型" (_ $NN $0) "是空的.")
          (Li "证明函数" (Ty (_ $f $k) (&-> $NN_k $NN)) "是单射.")
          (Li "证明函数" (Ty (_ $f $k+1) (&-> $NN_k+1 $NN)) "有逆, 即构造一个函数"
              (MB (Ty (_ $g $k) (&-> $NN $NN_k+1)))
              "它配备了identification"
              (MB (Lines (&= (app (_ $f $k+1) (app (_ $g $k) $n)) $n)
                         (&= (app (_ $g $k) (app (_ $f $k+1) $x)) $x)))
              "对每个" (Ty $n $NN) "和每个" (Ty $x $NN_k+1) "成立.")))
   ))
