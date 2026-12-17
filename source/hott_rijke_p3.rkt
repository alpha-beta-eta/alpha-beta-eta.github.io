#lang racket
(provide hott_rijke_p3)
(require SMathML "hott_rijke_defs.rkt")
;local notation
(define-sf*
  ($ind-eq "ind-eq")
  ($inv:sf "inv")
  ($assoc "assoc")
  ($left-unit "left-unit")
  ($right-unit "right-unit")
  ($left-inv "left-inv")
  ($right-inv "right-inv")
  ($ap-id "ap-id")
  ($ap-comp "ap-comp")
  ($ap-refl "ap-refl")
  ($ap-inv "ap-inv")
  ($ap-concat "ap-concat")
  ($lift "lift")
  ($distributive-inv-concat "distributive-inv-concat")
  ($inv-con "inv-con")
  ($con-inv "con-inv")
  ($left-unit-law-add "left-unit-law-add")
  ($right-unit-law-add "right-unit-law-add")
  ($left-successor-law-add "left-successor-law-add")
  ($right-successor-law-add "right-successor-law-add")
  ($associative-add "associative-add")
  ($commutative-add "commutative-add")
  ($pred "pred")
  ($refl-Eq "refl-Eq")
  ($Eq-bool "Eq-bool")
  ($neg-bool "neg-bool")
  ($dist "dist")
  ($min:sf "min")
  ($max:sf "max"))
(define (rf x) (_ $refl x))
(define (Cat . x*) (apply &cdot x*))
(define (ApF f . x*) (apply appl (_ $ap f) x*))
(define (TrP B . x*) (apply appl (_ $trp B) x*))
(define (sN x) (app $succ_N x))
(define $ap_succ (_ $ap $succ_N))
(define $Eq_N (_ $Eq $NN))
(define (EqN a b) (appl $Eq_N a b))
(define $succ_Z (_ $succ $ZZ))
(define $pred_Z (_ $pred $ZZ))
(define (sZ x) (app $succ_Z x))
(define (pZ x) (app $pred_Z x))
(define (Neg x) (: $- x))
(define (N_ f) (_ f $NN))
(define $P:it (It "P"))
(define $E_0:it (_ $E $0))
(define $E_S:it (_ $E $S))
(define $U0 (_ $Universe $0))
(define (TT x) (app $T:script x))
(define (Check x) (Mover #:attr* '((accent "true")) x (Mo "&#711;")))
(define $I:check (Check (Rm "I")))
(define $+:check (Check $+))
(define $U+ (^ $Universe $+))
(define $U++ (^ $Universe (: $+ $+)))
(define $T+ (^ $T:script $+))
(define $nleq (Mo "&#8816;"))
(define (Cols . row*)
  (keyword-apply Tab '(#:attr*) '(((columnspacing "3em"))) "center" row*))
(define (EqLines . pair*)
  (apply Tab "right center left" (map (lambda (p) (list (car p) $= (cadr p))) pair*)))
(define (DefGrid . row*)
  (keyword-apply Tab '(#:attr*) '(((columnspacing "0.3em 0.3em 3em 0.3em 0.3em")))
                 "right center left right center left" row*))
(define (DefTab . row*)
  (apply Tab "right center left" row*))
;double lines for identifications in diagrams
(define ((E2 from to label #:side [side -1] #:d [d 12]) tbl)
  (define a (hash-ref tbl from))
  (define b (hash-ref tbl to))
  (define p (pt (node-x a) (node-y a)))
  (define q (pt (node-x b) (node-y b)))
  (define u (vec-normalize (pt- q p)))
  (define n (vec (- (vec-y u)) (vec-x u)))
  (define start (pt+ p (vec* (box-gap a u) u)))
  (define end (pt+ q (vec* (- (box-gap b u)) u)))
  (define lp (pt+ (pt-lerp start end 1/2) (vec* (* side d) n)))
  (G (:line (pt+ start (vec* 1.5 n)) (pt+ end (vec* 1.5 n)))
     (:line (pt+ start (vec* -1.5 n)) (pt+ end (vec* -1.5 n)))
     (:math (pt-x lp) (pt-y lp) #:w 40 #:h 24 label)))
(define (Chain . x*)
  (define k (quotient (+ (length x*) 1) 2))
  (define nodes
    (for/list ((v (in-list x*)) (i (in-naturals)) #:when (even? i))
      (cons (string->symbol (format "n~a" (quotient i 2)))
            (N (+ 20 (* 70 (quotient i 2))) 30 v #:w 14))))
  (define labels
    (for/list ((v (in-list x*)) (i (in-naturals)) #:when (odd? i)) v))
  (apply CD (+ 40 (* 70 (- k 1))) 44 nodes
         (for/list ((l (in-list labels)) (i (in-naturals)))
           (E2 (string->symbol (format "n~a" i)) (string->symbol (format "n~a" (+ i 1))) (sm l)))))
(define hott_rijke_p3
  (list
   ;chapter 5
   (H2. "相等类型" #:id "ch-5")
   (P "从把类型看作证明相关的命题的观点来看, 我们应当如何思考类型论中的" (Em "相等") "? "
      "给定一个类型" $A "和两个元素" (Ty (&cm $x $y) $A) ", 相等" (&= $x $y)
      "应当又是一个类型. 事实上, 我们想" (Em "用") "类型论来证明相等. "
      (Em "依赖") "类型论为此提供了一个方便的设定: 相等类型" (&= $x $y) "依赖于"
      (Ty (&cm $x $y) $A) ".")
   (P "那么, 如果" (&= $x $y) "是一个类型, 我们应当如何思考" (&= $x $y)
      "的元素呢? 元素" (Ty $p (&= $x $y)) "见证了" $x "和" $y "是类型" $A
      "的相等的元素. 换言之, " (Ty $p (&= $x $y)) "是" $x "和" $y
      "的一个" (Em "identification") ". 在一个证明相关的世界里, 类型" (&= $x $y)
      "可能有许多元素, 也就是说, " $x "和" $y "之间可能有许多identification. "
      "而且, 由于" (&= $x $y) "本身是一个类型, 对于任意两个identification "
      (Ty (&cm $p $q) (&= $x $y)) ", 我们都可以形成类型" (&= $p $q)
      ". 也就是说, 由于" (&= $x $y) "是一个类型, 我们也可以用类型论来证明" (Em "关于") "identification的事情 "
      "(例如, 两个给定的这样的identification本身可以被identify), "
      "也可以用类型论对它们进行构造. 我们将在本章中看到, "
      "我们可以给每个类型赋予一个群胚结构.")
   (P "显然, 相等类型不应当只是随便某个依赖于" (Ty (&cm $x $y) $A)
      "的类型. 那么我们如何形成相等类型, 又有哪些方式可以在类型论的构造中使用identification? "
      "这两个问题的答案是: 我们将把相等类型形成为一个" (Em "归纳") "类型, "
      "它仅由一个自反性identification生成, 后者提供了" $x
      "与其自身的一个identification. 于是归纳原理为我们提供了用identification进行构造的方式, "
      "例如连接它们, 求它们的逆, 等等. 因此, 相等类型带有一个自反性元素, "
      "并且还具有由它的归纳原理以及由类型论生成的结构. "
      "相等类型的这种归纳构造优雅, 简单得漂亮, 但远非平凡!")
   (P "两个元素可能以不止一种方式被identify的情形, 类似于" (Em "同伦论") "中的情形: "
      "在同伦论中, 空间的两点之间可能有不止一条" (Em "路径") "相连. 事实上, "
      "对于空间中的任意两点" $x "和" $y ", 都有一个从" $x "到" $y
      "的" (Em "路径空间") ". 此外, 在从" $x "到" $y
      "的任意两条路径之间, 有一个它们之间的" (Em "同伦") "的空间, 依此类推. "
      "从第II部分开始, 我们将充分利用这一想法来发展数学的泛等基础.")
   (H3. "相等类型的归纳定义" #:id "sec-5.1")
   ((Definition #:id "e-5.1.1")
    "考虑一个类型" $A ", 并设" (Ty $a $A) ". 那么我们把" $A "在" $a "处的"
    (B "相等类型") "定义为一个以" (Ty $x $A) "为指标的归纳类型族" (Eq $A $a $x)
    ", 它的构造子是"
    (MB (Ty (rf $a) (Eq $A $a $a)) ".")
    "相等类型的" (B "归纳原理") "假定, 对于任意以" (Ty $x $A) "和"
    (Ty $p (Eq $A $a $x)) "为指标的类型族" (appl $P:it $x $p) ", 都有一个函数"
    (MB (Ty (_ $ind-eq $a) (&-> (appl $P:it $a (rf $a))
                                (Pi (Ty $x $A) (Pi (Ty $p (Eq $A $a $x)) (appl $P:it $x $p))))))
    "满足" (&jeq (appl (_ $ind-eq $a) $u $a (rf $a)) $u) ", 其中" (Ty $u (appl $P:it $a (rf $a)))
    "是给定的."
    (Br)
    "类型" (Eq $A $a $x) "的元素也被称为" $a "与" $x "的一个" (B "identification")
    ", 有时也被称为一条从" $a "到" $x "的" (B "路径")
    ". 相等类型的归纳原理有时被称为" (B "identification消去") "或" (B "路径归纳")
    ". 我们也把" $A "上的相等类型记作" (_ $Id $A) ", 并且常把" $a "与" $x
    "的identification的类型写成" (&= $a $x) ", 省略对所在类型" $A "的指称.")
   ((Remark #:id "e-5.1.2")
    "我们看到, 相等类型不只是一个归纳类型 (就像归纳类型" $NN ", " $emptyT "和" $unit
    "那样), 而是一个归纳的类型" (Em "族") ". 尽管对于任意" (Ty $x $A) "我们都有一个类型"
    (Eq $A $a $x) ", 构造子却只提供了一个元素" (Ty (rf $a) (Eq $A $a $a))
    ", 它把" $a "与其自身identify. 于是归纳原理断言, 要证明关于" $a
    "与某个" (Ty $x $A) "的所有identification的某件事, 只需对" (rf $a)
    "证明这个断言就够了. 我们将在接下来的几节中看到, 这个归纳原理强到足以推导出许多关于相等的熟悉事实, "
    "即相等是一个对称的, 传递的关系, 并且所有函数都保持相等.")
   ((Remark #:id "e-5.1.3")
    "由于相等类型需要时间来适应, 我们给出相等类型的形式规则. 相等类型由如下形成规则形成:"
    (MB (Rule #f (Jdg Γ (Ty $a $A)) (Jdg Γ (Ty $x $A) (IsType (Eq $A $a $x)))))
    "相等类型的构造子由如下引入规则给出:"
    (MB (Rule #f (Jdg Γ (Ty $a $A)) (Jdg Γ (Ty (rf $a) (Eq $A $a $a)))))
    "现在, 归纳原理由如下消去规则给出:"
    (MB (Rule #f (Jdg Γ (Ty $a $A))
              (Jdg Γ (Ty $x $A) (Ty $p (Eq $A $a $x)) (IsType (appl $P:it $x $p)))
              (Jdg Γ (Ty (_ $ind-eq $a) (&-> (appl $P:it $a (rf $a))
                                             (Pi (Ty $x $A) (Pi (Ty $p (Eq $A $a $x)) (appl $P:it $x $p))))))))
    "最后, 计算规则是:"
    (MB (Rule #f (Jdg Γ (Ty $a $A))
              (Jdg Γ (Ty $x $A) (Ty $p (Eq $A $a $x)) (IsType (appl $P:it $x $p)))
              (Jdg Γ (Ty $u (appl $P:it $a (rf $a)))
                   (Ty (&jeq (appl (_ $ind-eq $a) $u $a (rf $a)) $u) (appl $P:it $a (rf $a)))))))
   ((Remark #:id "e-5.1.4")
    "有人可能会问, 是否也可以在类型" $A "的一个" (Em "变量")
    "处, 而不是在一个元素处, 形成相等类型. 这当然是可以的: 由于我们可以在" (Em "任何")
    "上下文中形成相等类型, 我们可以如下在变量" (Ty $x $A) "处形成相等类型:"
    (MB (Rule #f (Jdg Γ (Ty $x $A) (Ty $x $A))
              (Jdg Γ (Ty $x $A) (Ty $y $A) (IsType (Eq $A $x $y)))))
    "这样我们就得到了" (Q "二元") "相等类型. 于是它的构造子也以" (Ty $x $A)
    "为指标. 我们有如下引入规则"
    (MB (Rule #f (Jdg Γ (Ty $x $A) (Ty $x $A))
              (Jdg Γ (Ty $x $A) (Ty (rf $x) (Eq $A $x $x)))))
    "类似地也有消去规则和计算规则.")
   (H3. "类型的群胚结构" #:id "sec-5.2")
   (P "我们证明identification可以被" (Em "连接") "和" (Em "求逆")
      ", 这分别对应于相等类型的传递性和对称性.")
   ((Definition #:id "e-5.2.1")
    "设" $A "是一个类型. 我们定义" (B "连接") "运算"
    (MB (Ty $concat (Pi (Ty (&cm $x $y $z) $A)
                        (&-> (@ (&= $x $y)) (@ (&-> (@ (&= $y $z)) (@ (&= $x $z))))))) ".")
    "我们将把" (appl $concat $p $q) "写成" (Cat $p $q) ".")
   ((Construction)
    "我们先对任意" (Ty $x $A) "构造一个函数"
    (MB (Ty (app $f $x) (Pi (Ty $y $A) (&-> (@ (&= $x $y))
                                            (Pi (Ty $z $A) (&-> (@ (&= $y $z)) (@ (&= $x $z))))))))
    "由相等类型的归纳原理, 只需构造"
    (MB (Ty (appl $f $x $x (rf $x)) (Pi (Ty $z $A) (&-> (@ (&= $x $z)) (@ (&= $x $z))))) ".")
    "这里我们有函数" (Lam $z (_ $id (@ (&= $x $z))))
    ". 因此, 我们通过identification消去得到的函数" (app $f $x) "明确地定义为"
    (MB (Ty (&:= (app $f $x) (app (_ $ind-eq $x) (Lam $z $id)))
            (Pi (Ty $y $A) (&-> (@ (&= $x $y))
                                (Pi (Ty $z $A) (&-> (@ (&= $y $z)) (@ (&= $x $z))))))) ".")
    "为了完成" $concat "的构造, 我们用" (ExRef "2.4") "交换" $f
    "的第三个和第四个变量的次序, 即定义"
    (MB (&:= (appl (_ $concat (&cm $x $y $z)) $p $q) (appl $f $x $y $p $z $q)) "."))
   ((Definition #:id "e-5.2.2")
    "设" $A "是一个类型. 我们定义" (B "逆运算")
    (MB (Ty $inv:sf (Pi (Ty (&cm $x $y) $A) (&-> (@ (&= $x $y)) (@ (&= $y $x))))) ".")
    "大多数时候我们把" (app $inv:sf $p) "写成" (Inv $p) ".")
   ((Construction)
    "由相等类型的归纳原理, 对任意" (Ty $x $A) ", 只需构造"
    (MB (Ty (app $inv:sf (rf $x)) (&= $x $x)) ",")
    "这里我们取" (&:= (app $inv:sf (rf $x)) (rf $x)) ".")
   (P "下一个问题是, identification上的连接运算和求逆运算的行为是否符合预期. "
      "更具体地说: identification的连接是否是结合的, 它是否满足单位律, "
      "以及一个identification的逆是否确实是双边逆?")
   (P "例如, 在结合性的情形中, 我们要比较的是identification"
      (MB (split16 (Cat (@ (Cat $p $q)) $r) (Txt "和") (Cat $p (@ (Cat $q $r)))))
      "其中" (Ty $p (&= $x $y)) ", " (Ty $q (&= $y $z)) "和" (Ty $r (&= $z $w))
      "是类型" $A "中任意的identification. 相等类型的计算规则不够强, 不足以得出"
      (Cat (@ (Cat $p $q)) $r) "和" (Cat $p (@ (Cat $q $r)))
      "是判断相等的. 然而, " (Cat (@ (Cat $p $q)) $r) "和" (Cat $p (@ (Cat $q $r)))
      "都是同一个类型的元素: 它们都是类型" (&= $x $w)
      "的identification. 既然相等类型和其他类型一样也是一个类型, "
      "我们就可以问是否存在一个" (Em "identification")
      (MB (&= (Cat (@ (Cat $p $q)) $r) (Cat $p (@ (Cat $q $r)))) ".")
      "这是一个非常有用的想法: 虽然常常无法证明同一类型的两个元素是判断相等的, "
      "但这两个元素却可能可以被" (Em "identify")
      ". 事实上, 我们通过构造相等类型的一个元素来identify两个元素, "
      "而为了构造这样一个元素, 我们可以动用全部的类型论. "
      "这样我们就可以证明, 例如, 自然数上或整数上的加法是结合的并且满足单位律. "
      "而在这里, 我们确实将证明identification的连接是结合的并且满足单位律.")
   ((Definition #:id "e-5.2.3")
    "设" $A "是一个类型, 并考虑" $A "中三个相继的identification"
    (Chain $x $p $y $q $z $r $w)
    "我们定义" (B "结合子")
    (MB (Ty (appl $assoc $p $q $r) (&= (Cat (@ (Cat $p $q)) $r) (Cat $p (@ (Cat $q $r))))) "."))
   ((Construction)
    "由相等类型的归纳原理, 只需证明"
    (MB (Pi (Ty $z $A) (Pi (Ty $q (&= $x $z)) (Pi (Ty $w $A) (Pi (Ty $r (&= $z $w))
          (&= (Cat (@ (Cat (rf $x) $q)) $r) (Cat (rf $x) (@ (Cat $q $r)))))))) ".")
    "设" (Ty $q (&= $x $z)) "和" (Ty $r (&= $z $w))
    ". 注意, 由相等类型的计算规则, 我们有判断相等" (&jeq (Cat (rf $x) $q) $q)
    ". 因此我们得出"
    (MB (&jeq (Cat (@ (Cat (rf $x) $q)) $r) (Cat $q $r)) ".")
    "类似地, 我们有判断相等" (&jeq (Cat (rf $x) (@ (Cat $q $r))) (Cat $q $r))
    ". 于是我们看到"
    (MB (&= (Cat (@ (Cat (rf $x) $q)) $r) (Cat (rf $x) (@ (Cat $q $r)))))
    "中的左边和右边是判断相等的, 所以我们可以简单地定义"
    (&:= (appl $assoc (rf $x) $q $r) (rf (Cat $q $r))) ".")
   ((Definition #:id "e-5.2.4")
    "设" $A "是一个类型. 我们定义左" (B "单位律运算") "和右单位律运算, 它们分别给每个"
    (Ty $p (&= $x $y)) "指派identification"
    (MB (DefTab (list (app $left-unit $p) $: (&= (Cat (rf $x) $p) $p))
              (list (app $right-unit $p) $: (&= (Cat $p (rf $y)) $p)))))
   ((Construction)
    "由identification消去, 只需构造"
    (MB (DefTab (list (app $left-unit (rf $x)) $: (&= (Cat (rf $x) (rf $x)) (rf $x)))
              (list (app $right-unit (rf $x)) $: (&= (Cat (rf $x) (rf $x)) (rf $x)))))
    "在两种情形下我们都取" (rf (rf $x)) ".")
   ((Definition #:id "e-5.2.5")
    "设" $A "是一个类型. 我们定义左" (B "逆律运算") "和右逆律运算"
    (MB (DefTab (list (app $left-inv $p) $: (&= (Cat (Inv $p) $p) (rf $y)))
              (list (app $right-inv $p) $: (&= (Cat $p (Inv $p)) (rf $x))))))
   ((Construction)
    "由identification消去, 只需构造"
    (MB (DefTab (list (app $left-inv (rf $x)) $: (&= (Cat (Inv (rf $x)) (rf $x)) (rf $x)))
              (list (app $right-inv (rf $x)) $: (&= (Cat (rf $x) (Inv (rf $x))) (rf $x)))))
    "利用计算规则, 我们看到"
    (MB (&jeq (Cat (Inv (rf $x)) (rf $x)) (Cat (rf $x) (rf $x)) (rf $x)) ",")
    "所以我们定义" (&:= (app $left-inv (rf $x)) (rf (rf $x)))
    ". 类似地, 由计算规则可得"
    (MB (&jeq (Cat (rf $x) (Inv (rf $x))) (Inv (rf $x)) (rf $x)))
    "所以我们同样定义" (&:= (app $right-inv (rf $x)) (rf (rf $x))) ".")
   ((Remark #:id "e-5.2.6")
    "我们已经看到, 结合子, 单位律和逆律都是通过构造identification之间的identification来证明的. "
    "确实, 没有什么能阻止我们进一步考虑这些identification之间的identification之间的identification. "
    "在" (Em "相等类型塔") "中我们想往上走多远就可以走多远, 这座塔是通过反复取相等类型得到的."
    (Br)
    "迭代的相等类型赋予了同伦类型论中的类型非常复杂的结构. "
    "研究这种结构的一个重要途径是通过类型的同伦群, 这是我们将逐步走向的一个主题.")
   (H3. "函数在identification上的作用" #:id "sec-5.3")
   (P "利用相等类型的归纳原理, 我们可以证明每个函数都保持identification. "
      "换言之, 每个函数都把被identify的元素映到被identify的元素. "
      "注意, 这是类型论中函数的一种连续性: 如果有一个identification把类型" $A
      "的两点" $x "和" $y "identify起来, 那么也有一个identification把" $f
      "的陪域中的值" (app $f $x) "和" (app $f $y) "identify起来.")
   ((Definition #:id "e-5.3.1")
    "设" (Ty $f (&-> $A $B)) "是一个映射. 我们把" $f "在" (B "路径上的作用") "定义为一个运算"
    (MB (Ty (_ $ap $f) (Pi (Ty (&cm $x $y) $A) (&-> (@ (&= $x $y)) (@ (&= (app $f $x) (app $f $y)))))) ".")
    "此外, 还有运算"
    (MB (DefTab (list (_ $ap-id $A) $:
                    (Pi (Ty (&cm $x $y) $A) (Pi (Ty $p (&= $x $y)) (&= $p (ApF (_ $id $A) $p)))))
              (list (appl $ap-comp $f $g) $:
                    (Pi (Ty (&cm $x $y) $A) (Pi (Ty $p (&= $x $y))
                                                (&= (ApF $g (ApF $f $p)) (ApF (&circ $g $f) $p))))))))
   ((Construction)
    "首先, 我们用相等类型的归纳原理定义" (_ $ap $f) ", 取"
    (MB (&:= (ApF $f (rf $x)) (rf (app $f $x))) ".")
    "接下来, 我们用相等类型的归纳原理构造" (_ $ap-id $A) ", 取"
    (MB (&:= (app (_ $ap-id $A) (rf $x)) (rf (rf $x))) ".")
    "最后, 我们用相等类型的归纳原理构造" (appl $ap-comp $f $g) ", 取"
    (MB (&:= (appl $ap-comp $f $g (rf $x)) (rf (rf (app $g (app $f $x))))) "."))
   ((Definition #:id "e-5.3.2")
    "设" (Ty $f (&-> $A $B)) "是一个映射. 那么有identification"
    (MB (DefTab (list (appl $ap-refl $f $x) $: (&= (ApF $f (rf $x)) (rf (app $f $x))))
              (list (appl $ap-inv $f $p) $: (&= (ApF $f (Inv $p)) (Inv (ApF $f $p))))
              (list (appl $ap-concat $f $p $q) $: (&= (ApF $f (Cat $p $q)) (Cat (ApF $f $p) (ApF $f $q))))))
    "其中" (Ty $p (&= $x $y)) "和" (Ty $q (&= $y $z))
    "是任意的. {译注: 原文此处把" $q "的类型写作" (&= $x $y) ", 应为笔误.}")
   ((Construction)
    "为了构造" (appl $ap-refl $f $x) ", 我们只需注意到"
    (&jeq (ApF $f (rf $x)) (rf (app $f $x))) ", 所以我们取"
    (MB (&:= (appl $ap-refl $f $x) (rf (rf (app $f $x)))) ".")
    "我们通过对" $p "做identification消去来构造" (appl $ap-inv $f $p) ", 取"
    (MB (&:= (appl $ap-inv $f (rf $x)) (rf (ApF $f (rf $x)))) ".")
    "最后, 我们通过对" $p "做identification消去来构造" (appl $ap-concat $f $p $q) ", 取"
    (MB (&:= (appl $ap-concat $f (rf $x) $q) (rf (ApF $f $q))) "."))
   (H3. "传送" #:id "sec-5.4")
   (P "依赖类型也带有一种在identification上的作用: " (Em "传送")
      "函数. 给定底类型" $A "中的一个identification" (Ty $p (&= $x $y))
      ", 我们可以把任意元素" (Ty $b (app $B $x)) "传送到纤维" (app $B $y) "中.")
   ((Definition #:id "e-5.4.1")
    "设" $A "是一个类型, 并设" $B "是" $A "上的一个类型族. 我们将构造一个" (B "传送") "运算"
    (MB (Ty (_ $trp $B) (Pi (Ty (&cm $x $y) $A) (&-> (@ (&= $x $y)) (@ (&-> (app $B $x) (app $B $y)))))) "."))
   ((Construction)
    "我们通过对" (Ty $p (Eq $A $x $y)) "归纳来构造" (TrP $B $p) ", 取"
    (MB (&:= (TrP $B (rf $x)) (_ $id (app $B $x))) "."))
   (P "于是我们看到, 类型论无法区分被identify的元素" $x "和" $y
      ", 因为对于" $A "上的任意类型族" $B ", 我们都可以从" (app $B $x)
      "的元素得到" (app $B $y) "的元素.")
   (P "作为传送函数的一个应用, 我们构造依赖函数" (Ty $f (Pi (Ty $x $A) (app $B $x)))
      "在路径上的" (Em "依赖") "作用. 注意, 对于这样一个依赖函数" $f
      "和一个identification " (Ty $p (Eq $A $x $y)) ", 直接比较" (app $f $x) "和"
      (app $f $y) "是没有意义的, 因为" (app $f $x) "的类型是" (app $B $x) ", 而"
      (app $f $y) "的类型是" (app $B $y) ", 它们未必恰好是同一个类型. "
      "然而, 我们可以先把" (app $f $x) "沿着" $p (Em "传送") ", 得到类型为" (app $B $y)
      "的元素" (TrP $B $p (app $f $x)) ". 现在我们可以问" (&= (TrP $B $p (app $f $x)) (app $f $y))
      "是否成立. " $f "在路径上的依赖作用就建立了这个identification.")
   ((Definition #:id "e-5.4.2")
    "给定一个依赖函数" (Ty $f (Pi (Ty $a $A) (app $B $a))) "和" $A "中的一个identification "
    (Ty $p (&= $x $y)) ", 我们构造一个identification"
    (MB (Ty (app (_ $apd $f) $p) (&= (TrP $B $p (app $f $x)) (app $f $y))) "."))
   ((Construction)
    "identification " (app (_ $apd $f) $p) "是用相等类型的归纳原理构造的. 因此, 只需构造一个identification"
    (MB (Ty (app (_ $apd $f) (rf $x)) (&= (TrP $B (rf $x) (app $f $x)) (app $f $x))) ".")
    "由于沿着" (rf $x) "传送就是" (app $B $x) "上的恒等函数, 我们直接取"
    (MB (&:= (app (_ $apd $f) (rf $x)) (rf (app $f $x))) "."))
   (H3. (Span $refl "的唯一性") #:id "sec-5.5")
   (P "相等类型是一个归纳的类型" (Em "族") ". 这有一些微妙但重要的推论. "
      "例如, 虽然以" (Ty $x $A) "为指标的类型" (&= $a $x) "是由" (rf $a)
      "归纳生成的, 但类型" (&= $a $a) "并" (Em "不") "是由" (rf $a)
      "归纳生成的. 因此我们不能用相等类型的归纳原理来证明对任意"
      (Ty $p (&= $a $a)) "都有" (&= $p (rf $a))
      ". 在这种情形下阻碍我们应用相等类型的归纳原理的障碍是, "
      (Ty $p (&= $a $a)) "的端点不是自由的.")
   (P "尽管如此, 相等类型" (&= $a $x) "是由单独一个元素" (Ty (rf $a) (&= $a $a))
      "生成的, 所以很自然会问自反性identification在什么意义上是唯一的. "
      "与元素" $a "的一个identification是这样指定的: 先给出我们想要把" $a
      "与之identify的端点" $x ", 再给出identification " (Ty $p (&= $a $x))
      ". 因此, 在所有序对"
      (MB (Ty (tu0 $x $p) (Sigma (Ty $x $A) (&= $a $x))) ".")
      "构成的类型中, 唯一的只是序对" (tu0 $a (rf $a))
      ". 我们在下面的命题中证明这一事实.")
   ((Proposition #:id "e-5.5.1")
    "考虑一个元素" (Ty $a $A) ". 那么对任意" (Ty $y (Sigma (Ty $x $A) (&= $a $x)))
    ", 在类型" (Sigma (Ty $x $A) (&= $a $x)) "中都有一个identification"
    (MB (&= (tu0 $a (rf $a)) $y) "."))
   ((proof)
    "由" Σ "-归纳, 只需证明对任意" (Ty $x $A) "和" (Ty $p (&= $a $x)) "都有一个identification"
    (MB (&= (tu0 $a (rf $a)) (tu0 $x $p)) ".")
    "我们用相等类型的归纳原理来进行证明. 因此只需证明"
    (MB (&= (tu0 $a (rf $a)) (tu0 $a (rf $a))) ".")
    "我们由自反性得到这样一个identification.")
   (P (Ref "e-5.5.1") "表明, 在相差identification的意义下, 相等类型的" Σ
      "-类型中只有一个元素. 这样的类型被称为可缩的, 它们是" (Ref "ch-10") "的主题.")
   (H3. (Span $NN "上加法的定律") #:id "sec-5.6")
   (P "既然已经引入了相等类型, 我们就可以开始证明等式了. 我们将在这里证明有identification"
      (MB (Cols (list (&= (&+ $0 $n) $n) (&= (&+ $m $0) $m))
                (list (&= (&+ (sN $m) $n) (sN (&+ $m $n))) (&= (&+ $m (sN $n)) (sN (&+ $m $n))))
                (list (&= (&+ (@ (&+ $m $n)) $k) (&+ $m (@ (&+ $n $k)))) (&= (&+ $m $n) (&+ $n $m)))))
      "加法的单位律, 结合律和交换律当然是熟悉的. 后继律将有助于证明交换律. 在"
      (ExRef "5.5") "中, 你将被要求证明" $NN "上乘法的定律. 作为那道习题的一部分, 又会有"
      (Em "后继律") ", 因为它们是证明更复杂的定律时有用的中间步骤.")
   (P "回忆一下, 自然数上的加法是这样定义的, 使得"
      (MB (split16 (&jeq (&+ $m $0) $m) (&jeq (&+ $m (sN $n)) (sN (&+ $m $n)))) ".")
      "这两个判断相等就是我们目前对" $NN "上的函数" (&\|-> (&cm $m $n) (&+ $m $n))
      "所知的全部. 因此, 我们必须设法在加法定律的证明中应用这两个判断相等. "
      "当然, 这两个判断相等与六条定律中的两条是一致的. 对于其余四条定律, 我们将不得不对"
      $NN "进行归纳.")
   ((Proposition #:id "e-5.6.1")
    "对任意自然数" $n ", 都有identification"
    (MB (DefTab (list (app (N_ $left-unit-law-add) $n) $: (&= (&+ $0 $n) $n))
              (list (app (N_ $right-unit-law-add) $n) $: (&= (&+ $n $0) $n)))))
   ((proof)
    "我们可以定义"
    (MB (&:= (app (N_ $right-unit-law-add) $n) (rf $n)) ",")
    "因为加法的计算规则给出了" (&jeq (&+ $n $0) $n) "."
    (Br)
    "还需要定义左单位律. 我们对" $n "进行归纳. 在基础情形中, 我们必须证明"
    (&= (&+ $0 $0) $0) ", 它由自反性成立. 对于归纳步骤, 假设我们有一个identification "
    (Ty $p (&= (&+ $0 $n) $n)) ". 我们的目标是证明" (&= (&+ $0 (sN $n)) (sN $n))
    ". 然而, 只需构造一个identification"
    (MB (&= (sN (&+ $0 $n)) (sN $n)) ",")
    "因为由加法的计算规则, 我们有" (&jeq (&+ $0 (sN $n)) (sN (&+ $0 $n)))
    ". 现在我们用" (Ty $succ_N (&-> $NN $NN)) "在路径上的作用得到"
    (MB (Ty (app $ap_succ $p) (&= (sN (&+ $0 $n)) (sN $n))) ".")
    "因此左单位律定义为"
    (MB (&:= (app (N_ $left-unit-law-add) $n) (appl $ind_N (rf $0) (Lam $p (app $ap_succ $p)))) "."))
   ((Proposition #:id "e-5.6.2")
    "对任意自然数" $m "和" $n ", 都有identification"
    (MB (DefTab (list (appl (N_ $left-successor-law-add) $m $n) $: (&= (&+ (sN $m) $n) (sN (&+ $m $n))))
              (list (appl (N_ $right-successor-law-add) $m $n) $: (&= (&+ $m (sN $n)) (sN (&+ $m $n)))))))
   ((proof)
    "我们可以定义"
    (MB (&:= (appl (N_ $right-successor-law-add) $m $n) (rf (sN (&+ $m $n)))))
    "因为由" (_ $add $NN) "的计算规则, 我们有判断相等" (&jeq (&+ $m (sN $n)) (sN (&+ $m $n))) "."
    (Br)
    "左后继律是通过对" $n "归纳来构造的. 在基础情形中, 我们必须构造一个identification "
    (&= (&+ (sN $m) $0) (sN (&+ $m $0))) ", 它由自反性得到. 对于归纳步骤, 假设我们有一个identification "
    (Ty $p (&= (&+ (sN $m) $n) (sN (&+ $m $n)))) ". 我们的目标是证明"
    (MB (&= (&+ (sN $m) (sN $n)) (sN (&+ $m (sN $n)))) ".")
    "注意我们有判断相等"
    (MB (Tab "right center left"
             (list (&+ (sN $m) (sN $n)) $jeq (sN (&+ (sN $m) $n)))
             (list (sN (&+ $m (sN $n))) $jeq (sN (sN (&+ $m $n))))))
    "因此只需构造一个identification"
    (MB (&= (sN (&+ (sN $m) $n)) (sN (sN (&+ $m $n)))) ".")
    "这样的identification由" (app $ap_succ $p) "给出.")
   ((Proposition #:id "e-5.6.3")
    "自然数上的加法是结合的, 即对任意三个自然数" $m ", " $n "和" $k ", 都有一个identification"
    (MB (Ty (appl (N_ $associative-add) $m $n $k) (&= (&+ (@ (&+ $m $n)) $k) (&+ $m (@ (&+ $n $k))))) "."))
   ((proof)
    "我们通过对" $k "归纳来构造" (appl (N_ $associative-add) $m $n $k)
    ". 在基础情形中, 我们有判断相等"
    (MB (&jeq (&+ (@ (&+ $m $n)) $0) (&+ $m $n) (&+ $m (@ (&+ $n $0)))) ".")
    "因此我们定义" (&:= (appl (N_ $associative-add) $m $n $0) (rf (&+ $m $n))) "."
    (Br)
    "对于归纳步骤, 设" (Ty $p (&= (&+ (@ (&+ $m $n)) $k) (&+ $m (@ (&+ $n $k)))))
    ". 我们的目标是证明"
    (MB (&= (&+ (@ (&+ $m $n)) (sN $k)) (&+ $m (@ (&+ $n (sN $k))))) ".")
    "注意我们有判断相等"
    (MB (Tab "right center left"
             (list (&+ (@ (&+ $m $n)) (sN $k)) $jeq (sN (&+ (@ (&+ $m $n)) $k)))
             (list (&+ $m (@ (&+ $n (sN $k)))) $jeq (&+ $m (@ (sN (&+ $n $k)))))
             (list "" $jeq (sN (&+ $m (@ (&+ $n $k)))))))
    "因此只需构造一个identification"
    (MB (&= (sN (&+ (@ (&+ $m $n)) $k)) (sN (&+ $m (@ (&+ $n $k))))) ",")
    "而我们由" (app $ap_succ $p) "得到它.")
   ((Proposition #:id "e-5.6.4")
    "自然数上的加法是交换的, 即对任意两个自然数" $m "和" $n ", 都有一个identification"
    (MB (Ty (appl (N_ $commutative-add) $m $n) (&= (&+ $m $n) (&+ $n $m))) "."))
   ((proof)
    "我们通过对" $m "归纳来构造" (appl (N_ $commutative-add) $m $n)
    ". 在基础情形中, 我们必须证明" (&= (&+ $0 $n) (&+ $n $0)) ", 它由"
    (Ref "e-5.6.1") "中证明的关于" $n "的单位律成立."
    (Br)
    "对于归纳步骤, 设" (Ty $p (&= (&+ $m $n) (&+ $n $m)))
    ". 我们的目标是构造一个identification " (&= (&+ (sN $m) $n) (&+ $n (sN $m)))
    ". 现在就清楚为什么我们要先证明后继律了: 我们计算"
    (MB (Tab "right center left"
             (list (&+ (sN $m) $n) $= (sN (&+ $m $n)))
             (list "" $= (sN (&+ $n $m)))
             (list "" $jeq (&+ $n (sN $m)))))
    "第一个identification由" (Ref "e-5.6.2") "得到, 第二个identification是identification "
    (app $ap_succ $p) ".")
   (H3 "习题")
   ((Ex "5.1")
    "证明求逆identification的运算对连接运算是分配的, 即对任意" (Ty $p (&= $x $y))
    "和" (Ty $q (&= $y $z)) ", 构造一个identification"
    (MB (Ty (appl $distributive-inv-concat $p $q) (&= (Inv (@ (Cat $p $q))) (Cat (Inv $q) (Inv $p)))) "."))
   ((Ex "5.2")
    "对任意" (Ty $p (&= $x $y)) ", " (Ty $q (&= $y $z)) "和" (Ty $r (&= $x $z)) ", 构造映射"
    (MB (DefTab (list (appl $inv-con $p $q $r) $: (&-> (@ (&= (Cat $p $q) $r)) (@ (&= $q (Cat (Inv $p) $r)))))
              (list (appl $con-inv $p $q $r) $: (&-> (@ (&= (Cat $p $q) $r)) (@ (&= $p (Cat $r (Inv $q)))))))))
   ((Ex "5.3")
    "设" $B "是" $A "上的一个类型族, 并考虑" $A "中的一个identification "
    (Ty $p (&= $a $x)) ". 对任意" (Ty $b (app $B $a)) ", 构造一个identification"
    (MB (Ty (appl (_ $lift $B) $p $b) (&= (tu0 $a $b) (tu0 $x (TrP $B $p $b)))) ".")
    "换言之, 对于" (app $B $x) "中的每个元素, " (Em "底类型" $A "中的")
    "identification " (Ty $p (&= $x $y)) (Em "提升") "为" (Sigma (Ty $x $A) (app $B $x))
    "中的一个identification, 这类似于同伦论中纤维化的路径提升性质.")
   ((Ex "5.4")
    "考虑类型" $A "中四个相继的identification"
    (Chain $a $p $b $q $c $r $d $s $e)
    "在这道习题中, 我们将证明identification的" (B "Mac Lane五边形") "是交换的."
    (Enum "a"
          (Li "构造五边形"
              (CD 440 170
                  `((A . ,(N 120 20 (Cat (@ (Cat (@ (Cat $p $q)) $r)) $s) #:w 100))
                    (B . ,(N 320 20 (Cat (@ (Cat $p $q)) (@ (Cat $r $s))) #:w 100))
                    (C . ,(N 60 85 (Cat (@ (Cat $p (@ (Cat $q $r)))) $s) #:w 100))
                    (D . ,(N 380 85 (Cat $p (@ (Cat $q (@ (Cat $r $s))))) #:w 100))
                    (E . ,(N 220 150 (Cat $p (@ (Cat (@ (Cat $q $r)) $s))) #:w 100)))
                  (E2 'A 'B (sm $alpha_4))
                  (E2 'A 'C (sm $alpha_1) #:side 1)
                  (E2 'C 'E (sm $alpha_2) #:side 1)
                  (E2 'E 'D (sm $alpha_3) #:side 1)
                  (E2 'B 'D (sm $alpha_5)))
              "中的五个identification " (&cm $alpha_1 $..h $alpha_5) ", 其中"
              (&cm $alpha_1 $alpha_2) "和" $alpha_3 "沿逆时针方向, 而" $alpha_4 "和"
              $alpha_5 "沿顺时针方向.")
          (Li "证明"
              (MB (&= (Cat (@ (Cat $alpha_1 $alpha_2)) $alpha_3) (Cat $alpha_4 $alpha_5)) "."))))
   ((Ex "5.5")
    "在这道习题中, 我们证明自然数上的加法运算和乘法运算满足" (B "交换半环") "的定律."
    (Enum "a"
          (Li "证明乘法满足以下定律:"
              (MB (Cols (list (&= (&d* $m $0) $0) (&= (&d* $m $1) $m) (&= (&d* $m (sN $n)) (&+ $m (&d* $m $n))))
                        (list (&= (&d* $0 $m) $0) (&= (&d* $1 $m) $m) (&= (&d* (sN $m) $n) (&+ (&d* $m $n) $n))))))
          (Li "证明" $NN "上的乘法是交换的:"
              (MB (&= (&d* $m $n) (&d* $n $m)) "."))
          (Li "证明" $NN "上的乘法从左边和从右边对加法分配, 即证明我们有identification"
              (MB (EqLines (list (&d* $m (@ (&+ $n $k))) (&+ (&d* $m $n) (&d* $m $k)))
                           (list (&d* (@ (&+ $m $n)) $k) (&+ (&d* $m $k) (&d* $n $k))))))
          (Li "证明" $NN "上的乘法是结合的:"
              (MB (&= (&d* (@ (&d* $m $n)) $k) (&d* $m (@ (&d* $n $k)))) "."))))
   ((Ex "5.6")
    "证明对任意" (Ty $k $ZZ) "有"
    (MB (split16 (&= (sZ (pZ $k)) $k) (Txt "和") (&= (pZ (sZ $k)) $k)))
    "其中" $pred_Z "是" (ExRef "4.1" "(a)") "中定义的整数上的前驱函数.")
   ((Ex "5.7")
    "在这道习题中, 我们将用" (ExRef "4.1" "(b)") "中定义的" $ZZ
    "上的群运算, 证明整数上的加法满足Abel群的定律."
    (Enum "a"
          (Li "证明加法满足左单位律和右单位律, 即证明"
              (MB (EqLines (list (&+ $0 $x) $x) (list (&+ $x $0) $x))))
          (Li "证明" $ZZ "上的加法满足以下后继律和前驱律."
              (MB (Cols (list (&= (&+ (pZ $x) $y) (pZ (&+ $x $y))) (&= (&+ $x (pZ $y)) (pZ (&+ $x $y))))
                        (list (&= (&+ (sZ $x) $y) (sZ (&+ $x $y))) (&= (&+ $x (sZ $y)) (sZ (&+ $x $y)))))))
          (Li "用 (b) 小题证明整数上的加法是结合的和交换的, 即证明"
              (MB (EqLines (list (&+ (@ (&+ $x $y)) $z) (&+ $x (@ (&+ $y $z)))) (list (&+ $x $y) (&+ $y $x)))))
          (Li "证明加法满足左逆律和右逆律:"
              (MB (EqLines (list (&+ (@ (Neg $x)) $x) $0) (list (&+ $x (@ (Neg $x))) $0))))))
   ((Ex "5.8")
    "在这道习题中, 我们将用" (ExRef "4.1" "(c)") "中定义的乘法运算, 证明" $ZZ "满足" (B "环") "的公理."
    (Enum "a"
          (Li "证明" $ZZ "上的乘法满足以下关于" $0 "和" $1 "的定律:"
              (MB (Cols (list (&= (&d* $0 $x) $0) (&= (&d* $1 $x) $x))
                        (list (&= (&d* $x $0) $0) (&= (&d* $x $1) $x)))))
          (Li "证明" $ZZ "上的乘法满足前驱律和后继律:"
              (MB (Cols (list (&= (&d* (pZ $x) $y) (&- (&d* $x $y) $y)) (&= (&d* (sZ $x) $y) (&+ (&d* $x $y) $y)))
                        (list (&= (&d* $x (pZ $y)) (&- (&d* $x $y) $x)) (&= (&d* $x (sZ $y)) (&+ (&d* $x $y) $x)))))
              "{译注: 原文最后一个等式的左边写作" (&d* $y (sZ $y)) ", 应为笔误.}")
          (Li "证明" $ZZ "上的乘法从左边和从右边对加法分配:"
              (MB (EqLines (list (&d* $x (@ (&+ $y $z))) (&+ (&d* $x $y) (&d* $x $z)))
                           (list (&d* (@ (&+ $x $y)) $z) (&+ (&d* $x $z) (&d* $y $z))))))
          (Li "证明" $ZZ "上的乘法是结合的和交换的:"
              (MB (EqLines (list (&d* (@ (&d* $x $y)) $z) (&d* $x (@ (&d* $y $z)))) (list (&d* $x $y) (&d* $y $x)))))))
   ;chapter 6
   (H2. "宇宙" #:id "ch-6")
   (P "为了完成依赖类型论的规定, 我们引入类型论的" (Em "宇宙") ". 宇宙可以被看作由类型构成的类型. "
      "然而实际上, 一个宇宙由一个类型" $Universe "和" $Universe "上的一个类型族" $T:script
      "组成. 对任意" (Ty $X $Universe) ", 我们把" $X "看作类型" (TT $X)
      "的一个" (Em "编码") ". 类型族" $T:script "被称为" (Em "泛类型族") ".")
   (P "给类型论配备宇宙的理由有好几个. 一个重要的理由是, 它使我们能够利用归纳类型的归纳原理, "
      "在归纳类型上定义新的类型族. 我们用这种定义类型族的方式来定义" $NN
      "上许多熟悉的关系, 例如序关系" $<= "和" $< ". 我们还引入一个被称为" $NN
      "上的" (Em "观察相等") "的关系" $Eq_N ". 这个等价关系可以用来证明"
      (&!= $0_NN $1_NN) ".")
   (P "为一个特定类型引入观察相等关系的想法是, 它应当帮助我们思考相等类型. "
      "相等类型是以一种非常一般而统一的方式引入的. 然而在具体的情形中, "
      "我们对相等关系" (Em "应当是") "什么有清楚的想法. 例如, 在自然数的情形中, "
      "我们将用观察相等" $Eq_N "来刻画" $NN
      "的相等类型. 刻画相等类型是同伦类型论的主要论题之一.")
   (P "引入宇宙的第二个理由是, 它使我们能够定义许多由带结构的类型构成的类型. "
      "最重要的例子之一是群的类型, 它是由这样的类型构成的类型: 这些类型带有满足群律的群运算, "
      "并且其底类型是一个集合. 直到" (Ref "ch-12")
      "我们才会讨论一个类型是集合的条件, 所以类型论中群的定义要到很久以后才会给出.")
   (H3. "类型论宇宙的规定" #:id "sec-6.1")
   (P "一个宇宙由一个类型" $Universe "组成, 它的元素可以被看作类型的"
      (Q "编码") ". 一个宇宙还带有一个以" $Universe "为指标的类型族" $T:script
      ". 给定一个元素" (Ty $X $Universe) ", 我们把类型" (TT $X) "看作" $X
      "的元素的类型. 族" $T:script "被称为" (B "泛类型族") ".")
   (P "宇宙的显著特征之一是它们对所有类型构造子封闭. 例如, 给定一个带有泛类型族" $T:script
      "的宇宙" $Universe ", 我们如何表达" $Universe "对" Σ "-类型封闭? 回忆一下, " Σ
      "-类型是用一个类型" $A "和" $A "上的一个类型族" $B "形成的. 因此, 如果" $A
      "是" $Universe "中的一个类型, " $B "是" $Universe "中的一个类型族, 我们希望表达"
      Σ "-类型也是" $Universe "中的一个类型. 然而, 我们不能简单地断言"
      (Sigma (Ty $x $A) (app $B $x)) "是宇宙的一个元素, 因为类型论小心地区分了类型和元素.")
   (P "我们用一个新的运算" (Check Σ) "来表达" $Universe "对" Σ "-类型封闭, "
      "这个运算接受两个参数. 第一个参数是一个元素" (Ty $X $Universe)
      ", 第二个参数是一个以" $X "的元素为指标的" $Universe "中的类型族, 即一个映射"
      (&-> (TT $X) $Universe) ". 于是我们通过断言" $Universe "带有一个运算"
      (MB (Ty (Check Σ) (Pi (Ty $X $Universe) (&-> (@ (&-> (TT $X) $Universe)) $Universe))))
      "来说" $Universe "对" Σ "-类型封闭. 此外, 我们要求元素" (Ty (appl (Check Σ) $X $Y) $Universe)
      "满足判断相等"
      (MB (&jeq (TT (appl (Check Σ) $X $Y)) (Sigma (Ty $x (TT $X)) (TT (app $Y $x)))) ".")
      "这个判断相等断言, 宇宙" $Universe "的元素" (appl (Check Σ) $X $Y) (Em "表示") "了"
      Σ "-类型" (Sigma (Ty $x (TT $X)) (TT (app $Y $x))) ".")
   (P "我们将类似地假定宇宙对" Π "-类型以及其他形成类型的方式封闭. "
      "然而, 有一个重要的限制: 假定宇宙包含于其自身是不一致的. 对此的一种理解方式是, "
      "宇宙是由" (Em "小") "类型构成的类型, 而宇宙不可能相对于它自身是小的. 在"
      (Ref "sec-20.6") "中, 我们将用Russell悖论的一个变体, 在假定" $Universe "在"
      $Universe "中 (或等价于" $Universe "中的一个类型) 时推导出矛盾. "
      "我们不假定宇宙包含其自身, 而是假定有大量的宇宙: "
      "宇宙足够多, 使得任何类型族都可以通过代入某个宇宙的泛类型族而得到.")
   ((Definition #:id "e-6.1.1")
    "类型论中的一个" (B "宇宙") "是空上下文中的一个类型" $Universe ", 它带有" $Universe
    "上的一个被称为" (B "泛族") "的类型族" $T:script ", 并且在如下意义上对类型形成运算封闭: 它带有以下结构:"
    (Enum "i"
          (Li $Universe "对" Π "封闭, 意思是它带有一个函数"
              (MB (Ty (Check Π) (Pi (Ty $X $Universe) (&-> (@ (&-> (TT $X) $Universe)) $Universe))))
              "使得对每个" (Ty $X $Universe) "和" (Ty $Y (&-> (TT $X) $Universe)) ", 判断相等"
              (MB (&jeq (TT (appl (Check Π) $X $Y)) (Pi (Ty $x (TT $X)) (TT (app $Y $x)))))
              "成立.")
          (Li $Universe "对" Σ "封闭, 意思是它带有一个函数"
              (MB (Ty (Check Σ) (Pi (Ty $X $Universe) (&-> (@ (&-> (TT $X) $Universe)) $Universe))))
              "使得对每个" (Ty $X $Universe) "和" (Ty $Y (&-> (TT $X) $Universe)) ", 判断相等"
              (MB (&jeq (TT (appl (Check Σ) $X $Y)) (Sigma (Ty $x (TT $X)) (TT (app $Y $x)))))
              "成立.")
          (Li $Universe "对相等类型封闭, 意思是它带有一个函数"
              (MB (Ty $I:check (Pi (Ty $X $Universe) (&-> (TT $X) (@ (&-> (TT $X) $Universe))))))
              "使得对每个" (Ty $X $Universe) "和" (Ty (&cm $x $y) (TT $X)) ", 判断相等"
              (MB (&jeq (TT (appl $I:check $X $x $y)) (@ (&= $x $y))))
              "成立.")
          (Li $Universe "对余积封闭, 意思是它带有一个函数"
              (MB (Ty $+:check (&-> $Universe (@ (&-> $Universe $Universe)))))
              "它满足" (&jeq (TT (: $X $+:check $Y)) (&+ (TT $X) (TT $Y))) ".")
          (Li $Universe "包含元素" (Ty (&cm (Check $emptyT) (Check $unit) (Check $NN)) $Universe)
              ", 它们满足判断相等"
              (MB (Lines (&jeq (TT (Check $emptyT)) $emptyT)
                         (&jeq (TT (Check $unit)) $unit)
                         (&jeq (TT (Check $NN)) $NN)))))
    "考虑一个宇宙" $Universe "和上下文" Γ "中的一个类型" $A ". 如果" $Universe
    "带有上下文" Γ "中的一个元素" (Ty (Check $A) $Universe) ", 使得判断"
    (MB (Jdg Γ (IsType (&jeq (TT (Check $A)) $A))))
    "成立, 我们就说" $A "是" $Universe "中的一个" (B "类型") ", 或者说" $Universe
    (B "包含") $A ". 如果" $A "是" $Universe "中的一个类型, 我们通常直接把" (Check $A)
    "写成" $A ", 也把" (TT (Check $A)) "写成" $A ".")
   ((Remark #:id "e-6.1.2")
    "由于普通函数类型是作为依赖函数类型的特殊情形定义的, "
    "我们不必另外假定宇宙对普通函数类型封闭. 类似地, "
    "由宇宙对依赖对类型封闭的假定可以推出宇宙对笛卡尔积类型封闭.")
   (H3. "假定足够多的宇宙" #:id "sec-6.2")
   (P "大多数时候, 我们只需假定一个宇宙" $Universe
      "就够用了, 而且我们确实建议在初读本书时就简单地假定只有一个宇宙" $Universe
      ". 然而, 有时我们可能想把宇宙" $Universe
      "本身看作某个宇宙中的一个类型. 在这种情形下, 单独一个宇宙就不够用了, 因为"
      $Universe "是其自身的一个元素这一假定会导致像Russell悖论那样的不一致.")
   (P "Russell悖论是一个著名的论证, 它表明不可能有一个由所有集合构成的集合. "
      "如果有这样一个集合" $S ", 那么我们可以考虑Russell子集"
      (MB (&:= $R (setI (&in $x $S) (&!in $x $x))) ".")
      "然后Russell注意到" (&in $R $R) "当且仅当" (&!in $R $R)
      ", 于是我们得到矛盾. 当我们假定" $Universe "是一个包含元素" (Ty (Check $Universe) $Universe)
      "使得" (&jeq (TT (Check $Universe)) $Universe)
      "的宇宙时, 这个论证的一个变体会得到类似的矛盾. 为了避免这样的悖论, "
      "Russell和Whitehead在他们的书" (I "Principia Mathematica") "中提出了"
      (Em "分支类型论") ". 分支类型论是我们在本书中研究的Martin-Löf类型论的先驱.")
   (P "尽管宇宙不是其自身的元素, 但如果每个类型, 包括任何宇宙, 都在" (Em "某个")
      "宇宙中, 仍然是很方便的. 因此我们将假定有足够多的宇宙:")
   ((Postulate #:id "e-6.2.1")
    "我们假定有" (B "足够多的宇宙") ", 即对于上下文中类型的每个有限列表"
    (MB (split16 (Jdg (_ Γ $1) (IsType $A_1)) $..c (Jdg (_ Γ $n) (IsType $A_n))) ",")
    "都有一个宇宙" $Universe "包含每个" $A_i ", 意思是" $Universe "带有"
    (MB (Jdg (_ Γ $i) (Ty (Check $A_i) $Universe)))
    "使得判断"
    (MB (Jdg (_ Γ $i) (IsType (&jeq (TT (Check $A_i)) $A_i))))
    "成立.")
   (P "有了这个假定, 就很少需要同时使用多于一个宇宙了. "
      "利用对于上下文中类型的任何有限列表都有一个包含这些类型的宇宙这一假定, "
      "我们得到许多具体的宇宙.")
   ((Definition #:id "e-6.2.2")
    (B "基础宇宙") $U0 "是用" (Ref "e-6.2.1") "对上下文中类型的空列表得到的宇宙.")
   (P "换言之, 基础宇宙是一个对所有形成类型的方式封闭的宇宙, 但没有规定它包含任何更多的类型.")
   ((Definition #:id "e-6.2.3")
    "宇宙" $Universe "的" (B "后继宇宙") "是用" (Ref "e-6.2.1") "对有限列表"
    (MB (Tab "center"
             (list (Jdg (IsType $Universe)))
             (list (Jdg (Ty $X $Universe) (IsType (TT $X))))))
    "得到的宇宙" $U+ ".")
   ((Remark #:id "e-6.2.4")
    "因此, " $Universe "的后继宇宙" $U+ "在以下意义上既包含类型" $Universe
    ", 也包含" $Universe "中的每个类型"
    (MB (Cols (list (Jdg (Ty (Check $Universe) $U+))
                    (Jdg (IsType (&jeq (app $T+ (Check $Universe)) $Universe))))
              (list (Jdg (Ty $X $Universe) (Ty (app (Check $T:script) $X) $U+))
                    (Jdg (Ty $X $Universe) (IsType (&jeq (app $T+ (app (Check $T:script) $X)) (TT $X)))))))
    "特别地, 我们得到一个把" $Universe "中的类型包含进" $U+ "的函数"
    (Ty $i (&-> $Universe $U+)) ", 它由"
    (MB (&:= $i (Lam $X (app (Check $T:script) $X))))
    "给出. 利用后继宇宙, 我们可以从任意宇宙" $Universe "开始, 造出一个无穷的宇宙塔"
    (MB (&cm $Universe $U+ $U++ $..h) ",")
    "其中每个宇宙都包含于下一个宇宙中. 然而, 这样的宇宙塔未必是穷尽的, "
    "意思是未必每个类型都包含于这个塔中的某个宇宙.")
   ((Definition #:id "e-6.2.5")
    "两个宇宙" $Universe "和" $V:script "的" (B "并") "是用" (Ref "e-6.2.1") "对两个类型"
    (MB (Tab "center"
             (list (Jdg (Ty $X $Universe) (IsType (app (_ $T:script $Universe) $X))))
             (list (Jdg (Ty $Y $V:script) (IsType (app (_ $T:script $V:script) $Y))))))
    "得到的宇宙" (&sqcup $Universe $V:script) ".")
   ((Remark #:id "e-6.2.6")
    "由于并" (&sqcup $Universe $V:script) "包含" $Universe "和" $V:script "中的所有类型, 有映射"
    (MB (Tab "center"
             (list (Ty $i (&-> $Universe (&sqcup $Universe $V:script))))
             (list (Ty $j (&-> $V:script (&sqcup $Universe $V:script))))))
    "注意, 我们没有假定宇宙之间的任何关系. 因此一般来说, 宇宙"
    (&sqcup (@ (&sqcup $Universe $V:script)) $W:script) "和" (&sqcup $Universe (@ (&sqcup $V:script $W:script)))
    "将是互不相关的.")
   (H3. "自然数的观察相等" #:id "sec-6.3")
   (P "利用宇宙, 我们可以定义自然数上的许多关系. 我们在这里给出" $NN
      "的" (Em "观察相等") "这个例子. 观察相等的想法是, 如果我们想证明" $m "和" $n
      "观察相等, 我们可以通过观察" $m "和" $n "来做到:"
      (Enum "i"
            (Li "如果" $m "和" $n "都是" $0_NN ", 那么它们观察相等.")
            (Li "如果它们中一个是" $0_NN ", 另一个是后继, 那么它们不观察相等.")
            (Li "如果" $m "和" $n "都是后继, 比如说" (&jeq $m (sN $m^)) "且" (&jeq $n (sN $n^))
                ", 那么" $m "和" $n "观察相等当且仅当它们的前驱" $m^ "和" $n^ "观察相等.")))
   (P "因此, 观察相等是一个归纳定义的关系, 它给了我们一个检查" $NN
      "上相等的算法. 事实上, 它可以用来证明自然数的相等是" (Em "可判定的")
      ", 即有一个程序, 对任意两个自然数" $m "和" $n "判定它们是否相等.")
   ((Definition #:id "e-6.3.1")
    "我们把" $NN "的" (B "观察相等") "定义为二元关系" (Ty $Eq_N (&-> $NN (@ (&-> $NN $U0))))
    ", 它满足"
    (MB (Cols (list (&jeq (EqN $0_NN $0_NN) $unit) (&jeq (EqN (sN $n) $0_NN) $emptyT))
              (list (&jeq (EqN $0_NN (sN $n)) $emptyT) (&jeq (EqN (sN $n) (sN $m)) (EqN $n $m))))))
   ((Construction)
    "我们通过对" $NN "的双重归纳来定义" $Eq_N ". 由第一次应用归纳, 只需给出"
    (MB (DefTab (list $E_0:it $: (&-> $NN $U0))
              (list $E_S:it $: (&-> $NN (@ (&-> (@ (&-> $NN $U0)) (@ (&-> $NN $U0))))))))
    "我们通过归纳定义" $E_0:it ", 取" (&:= (_ $E (: $0 $0)) $unit) "和"
    (&:= (appl (_ $E (: $0 $S)) $n $X $m) $emptyT) ". 由此得到的族" $E_0:it "满足"
    (MB (Lines (&jeq (app $E_0:it $0_NN) $unit)
               (&jeq (app $E_0:it (sN $n)) $emptyT)))
    "我们通过归纳定义" $E_S:it ", 取" (&:= (_ $E (: $S $0)) $emptyT) "和"
    (&:= (appl (_ $E (: $S $S)) $n $X $m) (app $X $m)) ". 由此得到的族" $E_S:it "满足"
    (MB (Lines (&jeq (appl $E_S:it $n $X $0_NN) $emptyT)
               (&jeq (appl $E_S:it $n $X (sN $m)) (app $X $m))))
    "因此, 由第一次归纳的计算规则, 我们有判断相等"
    (MB (Lines (&jeq (EqN $0_NN $m) (app $E_0:it $m))
               (&jeq (EqN (sN $n) $m) (appl $E_S:it $n (app $Eq_N $n) $m))))
    "成立, 由此即可得出定义的陈述中的那些判断相等.")
   (P "自然数的观察相等之所以重要, 是因为它可以用来证明相等以及相等的否定. "
      (Ref "e-6.3.3") "使我们能够做到这一点.")
   ((Lemma #:id "e-6.3.2")
    $NN "的观察相等是一个自反关系, 即我们有"
    (MB (Ty (N_ $refl-Eq) (Pi (Ty $n $NN) (EqN $n $n))) "."))
   ((proof)
    "函数" (N_ $refl-Eq) "通过对" $n "归纳来定义, 取"
    (MB (DefTab (list (app (N_ $refl-Eq) $0_NN) $:= $star)
              (list (app (N_ $refl-Eq) (sN $n)) $:= (app (N_ $refl-Eq) $n)))))
   ((Proposition #:id "e-6.3.3")
    "对任意两个自然数" $m "和" $n ", 我们有"
    (MB (&<-> (@ (&= $m $n)) (EqN $m $n)) "."))
   ((proof)
    "函数" (&-> (@ (&= $m $n)) (EqN $m $n)) "是用相等类型的归纳原理, 利用" $Eq_N
    "的自反性定义的."
    (Br)
    "反方向的函数" (&-> (EqN $m $n) (@ (&= $m $n))) "通过对" $m "和" $n
    "归纳来定义. 如果" $m "和" $n "都是零, 我们有" (Ty (rf $0_NN) (&= $0_NN $0_NN))
    ". 如果" $m "和" $n "中一个是零, 另一个是后继, 那么" (EqN $m $n)
    "是空的, 而由空类型的归纳原理, 我们有一个函数" (&-> $emptyT (@ (&= $m $n)))
    ". 在归纳步骤中, 假设我们有一个函数" (Ty $f (&-> (EqN $m $n) (@ (&= $m $n))))
    ". 那么我们可以把函数"
    (MB (&-> (EqN (sN $m) (sN $n)) (@ (&= (sN $m) (sN $n)))))
    "定义为复合"
    (CD 480 110
        `((a . ,(N 110 20 (EqN (sN $m) (sN $n)) #:w 200))
          (b . ,(N 380 20 (@ (&= (sN $m) (sN $n))) #:w 175))
          (c . ,(N 110 90 (EqN $m $n) #:w 90))
          (d . ,(N 380 90 (@ (&= $m $n)) #:w 70)))
        (E 'a 'b #f #:dashed? #t)
        (E 'a 'c (sm $id) #:side 1 #:lw 30)
        (E 'c 'd (sm $f) #:side 1 #:lw 30)
        (E 'd 'b (sm $ap_succ) #:side 1 #:d 24 #:lw 50))
    "注意左边的映射是恒等函数, 因为由" $Eq_N "的定义, 我们有判断相等"
    (&jeq (EqN (sN $m) (sN $n)) (EqN $m $n)) ".")
   (H3. "Peano的第七和第八公理" #:id "sec-6.4")
   (P "利用" $NN "的观察相等, 我们可以证明Peano的第七和第八公理. 在他的"
      (I "Arithmetices Principia") " [20] 中, 自然数从1开始, "
      "但今天的惯例是让自然数从0开始. 照此调整之后, 第七和第八公理断言"
      (Ul #:attr* '((style "list-style: none"))
          (Li "(P7) 对任意两个自然数" $m "和" $n ", 我们有"
              (MB (&<-> (@ (&= $m $n)) (@ (&= (sN $m) (sN $n)))) "."))
          (Li "(P8) 对任意自然数" $n ", 我们有" (&!= $0_NN (sN $n)) ".")))
   ((Theorem #:id "e-6.4.1")
    "对任意两个自然数" $m "和" $n ", 我们有"
    (MB (&<-> (@ (&= $m $n)) (@ (&= (sN $m) (sN $n)))) "."))
   ((proof)
    "正方向的蕴涵由后继函数在路径上的作用给出"
    (MB (Ty $ap_succ (&-> (@ (&= $m $n)) (@ (&= (sN $m) (sN $n))))) ".")
    "我们关心的是反方向, 它断言后继函数是单射."
    (Br)
    "这里我们用" (Ref "e-6.3.3") ", 它断言对所有" (Ty (&cm $m $n) $NN) "有"
    (&<-> (@ (&= $m $n)) (EqN $m $n)) ". 此外, 我们有"
    (&jeq (EqN (sN $m) (sN $n)) (EqN $m $n)) ". 因此我们得到"
    (CD 460 110
        `((a . ,(N 110 20 (@ (&= (sN $m) (sN $n))) #:w 175))
          (b . ,(N 360 20 (@ (&= $m $n)) #:w 70))
          (c . ,(N 110 90 (EqN (sN $m) (sN $n)) #:w 200))
          (d . ,(N 360 90 (EqN $m $n) #:w 90)))
        (E 'a 'b #f #:dashed? #t)
        (E 'a 'c #f)
        (E 'c 'd (sm $id) #:side 1 #:lw 30)
        (E 'd 'b #f))
    "并把函数" (&-> (@ (&= (sN $m) (sN $n))) (@ (&= $m $n)))
    "定义为先向下, 再向右, 再向上的这些映射的复合.")
   ((Theorem #:id "e-6.4.2")
    "对任意自然数" $n ", 我们有" (&!= $0_NN (sN $n)) ".")
   ((proof)
    "由" (Ref "e-6.3.3") "可知, 有一族以" (Ty $n $NN) "为指标的映射"
    (MB (&-> (@ (&= $0_NN $n)) (EqN $0_NN $n)) ".")
    "由于" (&jeq (EqN $0_NN (sN $n)) $emptyT) ", 由此可得"
    (MB (&-> (@ (&= $0_NN (sN $n))) $emptyT) ",")
    "这正是所要证明的.")
   (H3 "习题")
   ((Ex "6.1")
    (Enum "a"
          (Li "证明对所有" (Ty (&cm $m $n $k) $NN) ", 有"
              (MB (Lines (&<-> (@ (&= $m $n)) (@ (&= (&+ $m $k) (&+ $n $k))))
                         (&<-> (@ (&= $m $n)) (@ (&= (&d* $m (@ (&+ $k $1))) (&d* $n (@ (&+ $k $1))))))))
              "换言之, 加上" $k "和乘以" (&+ $k $1) "都是单射函数.")
          (Li "证明对所有" (Ty (&cm $m $n) $NN) ", 有"
              (MB (Lines (&<-> (@ (&= (&+ $m $n) $0)) (&c* (@ (&= $m $0)) (@ (&= $n $0))))
                         (&<-> (@ (&= (&i* $m $n) $0)) (&+ (@ (&= $m $0)) (@ (&= $n $0))))
                         (&<-> (@ (&= (&i* $m $n) $1)) (&c* (@ (&= $m $1)) (@ (&= $n $1)))))))
          (Li "证明对所有" (Ty (&cm $m $n) $NN) ", 有"
              (MB (Lines (&!= $m (&+ $m (@ (&+ $n $1))))
                         (&!= (&+ $m $1) (&i* (@ (&+ $m $1)) (@ (&+ $n $2)))))))))
   ((Ex "6.2")
    (Enum "a"
          (Li "通过对布尔类型归纳来定义观察相等" $Eq-bool ".")
          (Li "证明对任意" (Ty (&cm $x $y) $bool) ", 有"
              (MB (&<-> (@ (&= $x $y)) (appl $Eq-bool $x $y)) "."))
          (Li "证明对任意" (Ty $b $bool) ", 有" (&!= $b (app $neg-bool $b))
              ". 由此得出" (&!= $bfalse $btrue) ".")))
   ((Ex "6.3")
    $NN "上的序关系" $<= "递归地定义为"
    (MB (DefGrid (list (@ (&<= $0_NN $0_NN)) $:= $unit (@ (&<= $0_NN (&+ $n $1))) $:= $unit)
                 (list (@ (&<= (&+ $m $1) $0_NN)) $:= $emptyT (@ (&<= (&+ $m $1) (&+ $n $1))) $:= (@ (&<= $m $n)))))
    (Enum "a"
          (Li "证明" $<= "满足" (Em "偏序集") "的公理, 即证明" $<= "是"
              (Enum "i"
                    (Li "自反的,")
                    (Li "反对称的, 并且")
                    (Li "传递的.")))
          (Li "证明对任意" (Ty (&cm $m $n) $NN) ", 有"
              (MB (&+ (@ (&<= $m $n)) (@ (&<= $n $m))) "."))
          (Li "证明对任意" (Ty (&cm $m $n $k) $NN) ", "
              (MB (&<-> (@ (&<= $m $n)) (@ (&<= (&+ $m $k) (&+ $n $k)))))
              "成立.")
          (Li "证明对任意" (Ty (&cm $m $n $k) $NN) ", "
              (MB (&<-> (@ (&<= $m $n)) (@ (&<= (&d* $m (@ (&+ $k $1))) (&d* $n (@ (&+ $k $1)))))))
              "成立.")
          (Li "证明" (&<= $k (appl (N_ $min:sf) $m $n)) "成立当且仅当" (&<= $k $m) "和"
              (&<= $k $n) "都成立, 并证明" (&<= (appl (N_ $max:sf) $m $n) $k) "成立当且仅当"
              (&<= $m $k) "和" (&<= $n $k) "都成立.")))
   ((Ex "6.4")
    $NN "上的严格序关系" $< "递归地定义为"
    (MB (DefGrid (list (@ (&< $0_NN $0_NN)) $:= $emptyT (@ (&< $0_NN (&+ $n $1))) $:= $unit)
                 (list (@ (&< (&+ $m $1) $0_NN)) $:= $emptyT (@ (&< (&+ $m $1) (&+ $n $1))) $:= (@ (&< $m $n)))))
    (Enum "a"
          (Li "证明严格序关系是"
              (Enum "i"
                    (Li "反自反的,")
                    (Li "反对称的, 并且")
                    (Li "传递的.")))
          (Li "证明对任意" (Ty (&cm $m $n) $NN) ", 有" (&< $n (&+ $n $1)) "以及"
              (MB (&-> (@ (&< $m $n)) (@ (&< $m (&+ $n $1)))) "."))
          (Li "证明对任意" (Ty (&cm $m $n) $NN) ", 有"
              (MB (Lines (&<-> (@ (&< $m $n)) (@ (&<= (&+ $m $1) $n)))
                         (&<-> (@ (&< $m $n)) (@ (: $n $nleq $m))))))))
   ((Ex "6.5")
    (B "距离函数")
    (MB (Ty (N_ $dist) (&-> $NN (@ (&-> $NN $NN)))))
    "递归地定义为"
    (MB (DefTab (list (appl (N_ $dist) $0 $0) $:= $0)
              (list (appl (N_ $dist) $0 (&+ $n $1)) $:= (&+ $n $1))
              (list (appl (N_ $dist) (&+ $m $1) $0) $:= (&+ $m $1))
              (list (appl (N_ $dist) (&+ $m $1) (&+ $n $1)) $:= (appl (N_ $dist) $m $n))))
    "换言之, 两个自然数之间的距离就是它们之间的" (Em "对称差") "."
    (Enum "a"
          (Li "证明" (N_ $dist) "满足度量的公理:"
              (Enum "i"
                    (Li (&<-> (@ (&= $m $n)) (@ (&= (appl (N_ $dist) $m $n) $0))) ",")
                    (Li (&= (appl (N_ $dist) $m $n) (appl (N_ $dist) $n $m)) ",")
                    (Li (&<= (appl (N_ $dist) $m $n) (&+ (appl (N_ $dist) $m $k) (appl (N_ $dist) $k $n))) ".")))
          (Li "证明" (&= (appl (N_ $dist) $m $n) (&+ (appl (N_ $dist) $m $k) (appl (N_ $dist) $k $n)))
              "当且仅当" (&<= $m $k) "和" (&<= $k $n) "都成立, 或者" (&<= $n $k) "和"
              (&<= $k $m) "都成立.")
          (Li "证明" (N_ $dist) "是平移不变的和线性的:"
              (MB (Lines (&= (appl (N_ $dist) (&+ $a $m) (&+ $a $n)) (appl (N_ $dist) $m $n))
                         (&= (appl (N_ $dist) (&d* $k $m) (&d* $k $n)) (&d* $k (appl (N_ $dist) $m $n))))))
          (Li "证明对任意" (&<= $x $y) ", 有" (&= (&+ $x (appl (N_ $dist) $x $y)) $y) ".")))
   ((Ex "6.6")
    "构造" (B "绝对值函数")
    (MB (Ty (&abs (Mo "&ndash;")) (&-> $ZZ $NN)))
    "并证明它满足以下三条性质:"
    (Enum "i"
          (Li (&<-> (@ (&= $x $0)) (@ (&= (&abs $x) $0))) ",")
          (Li (&<= (&abs (&+ $x $y)) (&+ (&abs $x) (&abs $y))) ",")
          (Li (&= (&abs (&i* $x $y)) (&i* (&abs $x) (&abs $y))) ".")))
   ))
