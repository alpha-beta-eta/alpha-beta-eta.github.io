#lang racket
(provide proofs_and_types_ch10)
(require SMathML "proofs_and_types_defs.rkt")
(define $r:rule (Sf "r"))
(define (Eps U) (_ $epsilon U))
(define (iota1 t) (ap $iota^1 t))
(define (iota2 t) (ap $iota^2 t))
(define (@iota1 t) (@ (iota1 t)))
(define (@iota2 t) (@ (iota2 t)))
(define (@pi1 t) (@ (pi1 t)))
(define (@pi2 t) (@ (pi2 t)))
;(DELTA x u y v t) is the case analysis of t
(define (DELTA x u y v . t*)
  (apply split2 $delta (: x $. u) (: y $. v) t*))
(define (@DELTA . x*) (@ (apply DELTA x*)))
(define $toC (Mtext "转换为"))
(define $and:text (Mtext "和"))
(define $A+B (&disj $A $B))
(define $C+D (&disj $C $D))
(define $A&A (&conj $A $A))
(define $ExA (Exi $xi $A))
(define $Aa (subst $A $a $xi))
(define (Ded1 h A) (Ded #:from (bra0 h) A))
;the elimination r applied to C, with possible secondary premises
(define (Elim-r C) (LRule $r:rule C $..v $D))
(define proofs_and_types_ch10
  (list
   (Chap "10" "自然演绎中的和")
   (P "本章简要地描述自然演绎中那些行为并不那么漂亮的部分, 尽管它们恰恰展现了直觉主义最为典型的特征. "
      "对于这个片段, 我们的句法方法坦率地说是不充分的, 唯有对于这些想法的彻底重铸才能使我们取得进展. "
      "就句法而言, 有三个联结词需要放回来: " $neg ", " $disj "和" $exists ". 对于" $neg
      ", 通常的做法是添加一个符号" $bottom " (荒谬), 并将" (&neg $A) "解释为" (&=> $A $bottom) ".")
   (P "规则如下:"
      (MB (split32
           (LRule $disj1I (Ded $A) $A+B)
           (LRule $disj2I (Ded $B) $A+B)
           (LRule $disjE (Ded $A+B) (Ded1 $A $C) (Ded1 $B $C) $C)
           (LRule $botE (Ded $bottom) $C)))
      (MB (split32
           (LRule $existsI (Ded $Aa) $ExA)
           (LRule $existsE (Ded $ExA) (Ded1 $A $C) $C)))
      "在使用规则" $existsE "之后, 变量" $xi "不得再于假设或者结论中自由出现. 当然, 不存在规则"
      (: $bottom $I:rule) ".")
   (Sec "10.1" "系统的缺陷")
   (P "引入规则 (" $disj "有两条, " $bottom "没有, " $exists "有一条) 好极了! 而且, 如果你在心里把它们上下颠倒过来, "
      "就会发现与" $conj1E ", " $conj2E ", " $forallE "相同的结构 (在线性逻辑中, 每种情形都只有一条规则, "
      "因为它们" (Em "真的") "被翻转了过来).")
   (P "消去规则则非常糟糕. 其灾难性之处在于有一个公式" $C "寄生性地出现, 而它与被消去的公式没有任何结构上的联系. "
      $C "扮演着上下文的角色, 这些规则的写法是对于相继式演算的一种让步.")
   (P "事实上, 采用这些规则 (让我们再说一遍, 目前并没有替代方案) 与自然演绎是证明背后的" (Q "真正对象")
      "这一想法相矛盾. 的确, 如果不将先验地不同的演绎等同起来, 我们就无法像样地处理完整的片段, 例如:"
      (MB (split32
           (LRule $r:rule
                  (LRule $disjE (Ded $A+B) (Ded1 $A $C) (Ded1 $B $C) $C)
                  $D)
           $and:text
           (LRule $disjE (Ded $A+B)
                  (LRule $r:rule (Ded1 $A $C) $D)
                  (LRule $r:rule (Ded1 $B $C) $D)
                  $D))))
   (P "幸运的是, 这种等同可以以一种不对称的形式写成" (Q "交换转换")
      ", 它满足Church-Rosser性质和强规范化. 然而, 即便损害是有限的, 需要添加这些补充规则这件事还是揭示了"
      "句法的一种不充分性. 真正的演绎无非就是演绎在模去交换规则之下的等价类.")
   (P "例如, 在" $disjE "的情形下, 我们想要写的是"
      (MB (Rule $A+B (split16 $A $B)))
      "它带有两个结论. 之后, 这两个结论必须重新汇合为一个. 但是, 除了像我们之前那样来写" $disjE
      ", 我们没有任何办法将它们重新汇合起来, 而这种写法迫使我们选择重新统一的时刻. "
      "交换规则表达了这样的事实, 即这个时刻从根本上说是可以推迟的.")
   (Sec "10.2" "标准转换")
   (P "它们是引入/消去这种形式的可约式:"
      (MB (split32
           (LRule $disjE (LRule $disj1I (Ded $A) $A+B) (Ded1 $A $C) (Ded1 $B $C) $C)
           $toC
           (Ded #:from (Ded $A) $C)))
      (MB (split32
           (LRule $disjE (LRule $disj2I (Ded $B) $A+B) (Ded1 $A $C) (Ded1 $B $C) $C)
           $toC
           (Ded #:from (Ded $B) $C)))
      (MB (split32
           (LRule $existsE (LRule $existsI (Ded $Aa) $ExA) (Ded1 $A $C) $C)
           $toC
           (Ded #:from (Ded $Aa) $C))))
   (P "注意, 既然" $bottom "没有引入规则, 这个符号也就没有标准转换.")
   (P "让我们稍微思考一下可约式的结构: 一边是一个引入, 另一边是一个消去, 并且消去紧跟着引入. "
      "但是, 有一些消去 (" $=> ", " $disj ", " $exists ") 具有更多的前提, 而我们只把引入终止于消去的"
      (Em "主") "前提 (即带有被消去的符号的那个前提) 的情形当作可约式. 例如"
      (MB (LRule $=>E
                 (LRule $=>I (Ded1 $A $B) (&=> $A $B))
                 (Ded (&=> (@=> $A $B) $C))
                 $C))
      "就不被当作可约式. 这是幸运的, 因为要转换它的话我们会遇到麻烦!")
   (Sec "10.3" "额外转换的必要性")
   (P "为了理解我们是如何自然地被引向引入额外的转换的, 让我们来考察" (Em "子公式性质") "在"
      (@cm $conj:compact $=>:compact $forall) "片段的情形下的证明, 以便看清推广它的障碍.")
   (Ssec "10.3.1" "子公式性质")
   (Thm "令" $delta "是" (@Ap $conj:compact $=>:compact $forall) "片段中的一个规范演绎, 那么"
        (Ol #:attr* '((type "i"))
            (Li $delta "中的每个公式都是" $delta "的一个结论或者一个假设的子公式;")
            (Li "如果" $delta "终止于一个消去, 那么它具有一个" (Em "主分支") ", 即一个公式序列"
                (&cm $A_0 $A_1 $..h $A_n) "满足:"
                (Ul (Li $A_0 "是一个(未解除的)假设;")
                    (Li $A_n "是结论;")
                    (Li $A_i "是一个消去的主前提, 该消去的结论是" (_ $A (&+ $i $1)) " (对于"
                        (&= $i (&cm $0 $..h (&- $n $1))) ")."))
                "特别地, " $A_n "是" $A_0 "的一个子公式.")))
   (Pf "我们有三种情形需要考虑:"
       (Ol (Li "如果" $delta "由一个假设构成, 那么没有什么要做的.")
           (Li "如果" $delta "终止于一个引入, 例如"
               (MB (LRule $conjI $A $B (&conj $A $B)))
               "那么只需对于" $A "和" $B "之上的部分应用归纳假设即可.")
           (Li "如果" $delta "终止于一个消去, 例如"
               (MB (LRule $=>E (&=> $A $B) $A $B))
               "那么主前提之上的证明不可能终止于一个引入, 所以它终止于一个消去, 并且具有一个主分支, "
               "而这个主分支可以被扩展为" $delta "的一个主分支.")))
   (Ssec "10.3.2" "扩展至完整的片段")
   (P "对于完整的演算, 我们碰上了一个巨大的困难: 消去的结论是其主前提的一个子公式, 这一点不再为真: "
      "三条消去规则的" (Q (: $C)) "与被消去的公式毫无关系. 因此, 我们被引向将主分支的概念限制于那些行为良好的消去 ("
      $conj1E ", " $conj2E ", " $=>E "和" $forallE "), 并且我们可以尝试扩展我们的定理. "
      "当然, 有必要将第(ii)部分限制于" $delta "终止于一个" (Q "好的") "消去的情形.")
   (P "在引入的情形下, 定理的证明和之前一样, 但是消去的情形更加复杂:"
      (Ul (Li "如果" $delta "终止于一个好的消去, 那么看看它的主前提" $A ": 在" $A
              "是一个坏的消去的结论的情形下, 我们将会陷入窘境. 否则的话, 我们可以断定存在一个主分支.")
          (Li "如果" $delta "终止于一个坏的消去, 那么还是看看它的主前提" $A ": 它不是一个引入的结论. 如果" $A
              "是一个假设或者一个好的消去的结论, 那么它就是某个假设的一个子公式, 由此容易得到结果. "
              "还剩下" $A "来自于一个坏的消去的情形.")))
   (P "总而言之, 有必要除去由两条规则相继而成的这样的构型: 一个坏的消去, 其结论" $C
      "是一个消去 (无论好坏) 的主前提. 一旦我们做到了这一点, 我们就能够恢复子公式性质. "
      "快速的计算表明, 构型的数目是" (&= (&c* $3 $7) (Mn "21")) ", 逐一地考虑它们是不可能的事情. "
      "无论如何, 去除这些构型当然是必要的, 正如以下例子所示:"
      (MB (LRule $conj1E
                 (LRule $disjE
                        (&disj $A $A)
                        (LRule $conjI (bra0 $A) (bra0 $A) $A&A)
                        (LRule $conjI (bra0 $A) (bra0 $A) $A&A)
                        $A&A)
                 $A))
      "它不满足子公式性质.")
   (Sec "10.4" "交换转换")
   (P "在下文中, " (: (Elim-r $C) $quad) "表示一个对于主前提" $C "的消去, 其结论为" $D
      ", 而省略号代表可能有的一些次要前提, 连同相应的演绎. 这种符号性的记号涵盖了消去的七种情形.")
   (Ol (Li $botE "的交换:"
           (MB (split32
                (Elim-r (LRule $botE (Ded $bottom) $C))
                $toC
                (LRule $botE (Ded $bottom) $D))))
       (Li $disjE "的交换:"
           (MB (split32
                (Elim-r (LRule $disjE (Ded $A+B) (Ded1 $A $C) (Ded1 $B $C) $C))
                $toC
                (LRule $disjE (Ded $A+B) (Elim-r (Ded1 $A $C)) (Elim-r (Ded1 $B $C)) $D))))
       (Li $existsE "的交换:"
           (MB (split32
                (Elim-r (LRule $existsE (Ded $ExA) (Ded1 $A $C) $C))
                $toC
                (LRule $existsE (Ded $ExA) (Elim-r (Ded1 $A $C)) $D)))))
   (Exa "最复杂的情况是:"
        (MB (LRule $disjE
                   (LRule $disjE (Ded $A+B) (Ded1 $A $C+D) (Ded1 $B $C+D) $C+D)
                   (Ded1 $C $E)
                   (Ded1 $D $E)
                   $E))
        "转换为"
        (MB (LRule $disjE
                   (Ded $A+B)
                   (LRule $disjE (Ded1 $A $C+D) (Ded1 $C $E) (Ded1 $D $E) $E)
                   (LRule $disjE (Ded1 $B $C+D) (Ded1 $C $E) (Ded1 $D $E) $E)
                   $E)))
   (P "我们特别可以看到, 一般情形 (带有一个未加指定的消去" $r:rule ") 比其" (Mn "21") "种特化更容易理解.")
   (Sec "10.5" "转换的性质")
   (P "首先, 规范形式如果存在, 那么就是唯一的: 这同样是由Church-Rosser性质得出的. "
      "在当前的情形下这个结果仍然为真, 因为诸如"
      (MB (Elim-r (LRule $disjE (LRule $disj1I (Ded $A) $A+B) (Ded1 $A $C) (Ded1 $B $C) $C)))
      "这样的冲突是容易解决的: 这个演绎可以按照两种不同的方式转换, 即分别转换为"
      (MB (split32
           (Elim-r (Ded1 $A $C))
           $and:text
           (LRule $disjE
                  (LRule $disj1I (Ded $A) $A+B)
                  (Elim-r (Ded1 $A $C))
                  (Elim-r (Ded1 $B $C))
                  $D)))
      "而第二个演绎可以转换为第一个.")
   (P "将对于" (@cm $conj:compact $=>:compact $forall) "片段所得到的结果扩展至完整的演算是可能的, "
      "代价是无聊的复杂化. " (Cite* "Prawitz") "给出了这样做的所有技术细节. 这种情形的可归约性的抽象性质见于"
      (Cite* "Gir72") ", 而当我们将其扩展至类型上的存在量化时, 也没有什么真正的问题.")
   (P "话虽如此, 我们不会给出证明, 因为其理论上的意义是有限的. 人们倾向于认为, 应该对自然演绎进行修正, "
      "以纠正这样的暴行: 如果一个联结词具有这么糟糕的规则, 那么人们要么忽略它 (一种非常常见的态度), "
      "要么试图改变自然演绎的精神本身, 以便能够将它与其他联结词和谐地整合在一起. 演算的"
      (@cm $bottom $disj:compact $exists) "片段似乎并不是镌刻在石板上的.")
   (P "此外, 这些扩展漫长而困难, 而且尽管如此, 除了可归约性的一些技术性变体之外, 你不会学到任何新东西. "
      "因此, 知道强规范化定理在这种情形下也成立就足够了. 万一你真想看看证明, 可以查阅上面的参考文献.")
   (Sec "10.6" "相关联的函数式演算")
   (P "回到Heyting的想法, 我们可以在" $bottom "和" $disj "的情形下理解Curry-Howard同构 (" $exists
      "的情形所受到的关注不会比之前" $forall "的情形更多).")
   (Ssec "10.6.1" "空类型")
   (P Type:Emp "被认为是空类型. 出于这个原因, 会有一个从" Type:Emp "到任意类型" $U "的典范函数" (Eps $U)
      ": 如果" $t "具有类型" Type:Emp ", 那么" (Ap (Eps $U) $t) "具有类型" $U ". " (Eps $U)
      "的交换分为五种情形列出:"
      (MB (Tab #:attr* '((columnspacing "0.4em 0.4em") (rowspacing "0.2em 0.8em 0.8em 0.8em"))
               "right center left"
               (list (app $pi^1 (Ap (Eps (&c* $U $V)) $t)) $~> (Ap (Eps $U) $t))
               (list (app $pi^2 (Ap (Eps (&c* $U $V)) $t)) $~> (Ap (Eps $V) $t))
               (list (Ap (@Ap (Eps (&-> $U $V)) $t) $u) $~> (Ap (Eps $V) $t))
               (list (Ap (Eps $U) (@Ap (Eps Type:Emp) $t)) $~> (Ap (Eps $U) $t))
               (list (DELTA $x $u $y $v (@Ap (Eps (&+ $R $S)) $t)) $~> (Ap (Eps $U) $t))))
      "在最后一种情形下 (" (DELTA $x $u $y $v $t) "会在下面引入), " $U "是" $u "和" $v "的共同类型. 容易看出, "
      (Eps $U) "恰好对应于" $botE ", 而以上的五个转换恰好对应于" $bottom "的五种交换.")
   (Ssec "10.6.2" "和类型")
   (P "对于" (&+ $U $V) ", 我们有以下模式:"
      (Ol (Li "如果" $u "具有类型" $U ", 那么" (iota1 $u) "具有类型" (&+ $U $V) ".")
          (Li "如果" $v "具有类型" $V ", 那么" (iota2 $v) "具有类型" (&+ $U $V) ".")
          (Li "如果" (&cm $x $y) "分别是类型" (&cm $R $S) "的变量, 而" (&cm $u $v $t) "分别具有类型"
              (&cm $U $U (&+ $R $S)) ", 那么"
              (MB (DELTA $x $u $y $v $t))
              "是一个类型为" $U "的项. 而且, " $u "中" $x "的出现被这个构造所约束, "
              $v "中" $y "的出现也是如此. 这对应于像" (Code "CAML") "这样的函数式编程语言中的" (Em "模式匹配")
              (MB (split4 (Sf "match") $t (Sf "with")
                          (&-> (Ap (Sf "inl") $x) $u) $\|
                          (&-> (Ap (Sf "inr") $y) $v)) "."))))
   (P "显然, " $iota^1 ", " $iota^2 "和" $delta "模式解释了" $disj1I ", " $disj2I "和" $disjE ". 标准转换是:"
      (MB (split32
           (&~> (DELTA $x $u $y $v (@iota1 $r)) (subst $u $r $x))
           (&~> (DELTA $x $u $y $v (@iota2 $s)) (subst $v $s $y)))))
   (P "交换转换是"
      (MB (let* ((t (DELTA $x $u $y $v $t))
                 (@t (@ t))
                 (E (lambda (u) (DELTA $x^ $u^ $y^ $v^ u))))
            (Tab #:attr* '((columnspacing "0.4em 0.4em 2em") (rowspacing "0.2em 0.5em 0.5em 0.5em"))
                 "right center left left"
                 (list (app $pi^1 t) $~> (DELTA $x (@pi1 $u) $y (@pi1 $v) $t)
                       (&= $U (&c* $V $W)))
                 (list (app $pi^2 t) $~> (DELTA $x (@pi2 $u) $y (@pi2 $v) $t)
                       (&= $U (&c* $V $W)))
                 (list (Ap @t $w) $~> (DELTA $x (@Ap $u $w) $y (@Ap $v $w) $t)
                       (&= $U (&-> $V $W)))
                 (list (Ap (Eps $W) @t) $~>
                       (@DELTA $x (@Ap (Eps $W) $u) $y (@Ap (Eps $W) $v) $t)
                       (&= $U Type:Emp))
                 (list (E @t) $~> (DELTA $x (@ (E $u)) $y (@ (E $v)) $t)
                       (&= $U (&+ $V $W))))))
      "它们恰好对应于自然演绎的规则.")
   (Ssec "10.6.3" "额外的转换")
   (P "让我们顺便记录一下" (&~> (Pair (pi1 $t) (pi2 $t)) $t) "和" (&~> (LAM $x (Ap $t $x)) $t) "的类似物:"
      (MB (split32
           (&~> (Ap (Eps Type:Emp) $t) $t)
           (&~> (DELTA $x (@iota1 $x) $y (@iota2 $y) $t) $t))))
   (P "显然, " (Q (: $~>)) "两边的项在指称上是相等的. 然而, 转换应该以哪个方向进行却不是非常清楚: "
      "相反的方向其实要自然得多.")
   ))
