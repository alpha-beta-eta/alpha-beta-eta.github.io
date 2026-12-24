#lang racket
(provide proofs_and_types_ch13)
(require SMathML "proofs_and_types_defs.rkt")
;sequences of formulae
(define As (Seq $A))
(define As^ (&prime As))
(define As^^ (&Prime As))
(define As_1 (_ As $1))
(define As_2 (_ As $2))
(define As_i (_ As $i))
(define As^_1 (_prime As $1))
(define As^_2 (_prime As $2))
(define As^_j (_prime As $j))
(define Bs (Seq $B))
(define Bs^ (&prime Bs))
(define Bs^^ (&Prime Bs))
(define Bs_1 (_ Bs $1))
(define Bs_2 (_ Bs $2))
(define Bs_i (_ Bs $i))
(define Bs^_j (_prime Bs $j))
(define $B^_1 (_prime $B $1))
(define $B^_2 (_prime $B $2))
;(Del As) is As with occurrences of C deleted
(define (Del s) (&- s $C))
;proofs and rules
(define $varpi (Mi "&varpi;"))
(define $varpi_1 (_ $varpi $1))
(define $varpi_i (_ $varpi $i))
(define $varpi^_j (_prime $varpi $j))
(define $pi^_j (_prime $pi $j))
(define $r:rule (Sf "r"))
(define $r:rule^ (&prime $r:rule))
(define (deg A) (app $part A))
(define (height p) (app $h p))
(define $H:script (Scr "H"))
(define $C:a/xi (subst $C $a $xi))
(define PROLOG (Code "PROLOG"))
;(DRule label rule conclusion): the double bar under a rule stands for some structural rules
(define (DRule label x y)
  (Tab #:attr* '((align "baseline -1") (rowalign "axis baseline")
                 (rowspacing "0.15em") (columnspacing "0.2em"))
       "center left"
       (list x label)
       (list (Mrow #:attr* '((style "border-top: 3px double; padding-top: 2px")) y) "")))
(define proofs_and_types_ch13
  (list
   (Chap "13" "切消 (Hauptsatz)")
   (P "Gentzen的定理是逻辑中最重要的定理之一, 它与自然演绎中的规范化相去不远, 而后者在很大程度上正是受到了它的启发. "
      "以稍加修改的形式, 它处于" PROLOG "这样的语言的根源之处. 换言之, 这是一个每个人都应该至少看过一次其证明的结果. "
      "然而, 这个证明非常精细而又繁琐. 因此, 我们将从指出那些需要理解的关键情形开始. "
      "之后我们将展开详细的证明, 其错综复杂之处就没有那么有趣了.")
   (Sec "13.1" "关键情形")
   (P "目标是消去具有以下特殊形式的切"
      (MB (LRule Cut
                 (&\|- As (&cm $C Bs))
                 (&\|- (&cm As^ $C) Bs^)
                 (&\|- (&cm As As^) (&cm Bs Bs^))))
      "其中左前提是一条右逻辑规则, 而右前提是一条左逻辑规则, 于是两者都引入了" $C
      "的主符号. 这些情形阐明了逻辑规则的深刻对称性, 这些规则彼此恰好匹配.")
   (Ol
    (Li Rconj "和" L1conj
        (MB (LRule Cut
                   (LRule Rconj
                          (&\|- As (&cm $C Bs))
                          (&\|- As^ (&cm $D Bs^))
                          (&\|- (&cm As As^) (&cm (&conj $C $D) Bs Bs^)))
                   (LRule L1conj
                          (&\|- (&cm As^^ $C) Bs^^)
                          (&\|- (&cm As^^ (&conj $C $D)) Bs^^))
                   (&\|- (&cm As As^ As^^) (&cm Bs Bs^ Bs^^))))
        "被替换为"
        (MB (DRule Cut
                   (Rule (&\|- As (&cm $C Bs))
                         (&\|- (&cm As^^ $C) Bs^^)
                         (&\|- (&cm As As^^) (&cm Bs Bs^^)))
                   (&\|- (&cm As As^ As^^) (&cm Bs Bs^ Bs^^))))
        "其中双线表示一定数目的结构规则, 在这一情形下是削弱和交换.")
    (Li Rconj "和" L2conj
        (MB (LRule Cut
                   (LRule Rconj
                          (&\|- As (&cm $C Bs))
                          (&\|- As^ (&cm $D Bs^))
                          (&\|- (&cm As As^) (&cm (&conj $C $D) Bs Bs^)))
                   (LRule L2conj
                          (&\|- (&cm As^^ $D) Bs^^)
                          (&\|- (&cm As^^ (&conj $C $D)) Bs^^))
                   (&\|- (&cm As As^ As^^) (&cm Bs Bs^ Bs^^))))
        "类似地被替换为"
        (MB (DRule Cut
                   (Rule (&\|- As^ (&cm $D Bs^))
                         (&\|- (&cm As^^ $D) Bs^^)
                         (&\|- (&cm As^ As^^) (&cm Bs^ Bs^^)))
                   (&\|- (&cm As As^ As^^) (&cm Bs Bs^ Bs^^)))))
    (Li R1disj "和" Ldisj
        (MB (LRule Cut
                   (LRule R1disj
                          (&\|- As (&cm $C Bs))
                          (&\|- As (&cm (&disj $C $D) Bs)))
                   (LRule Ldisj
                          (&\|- (&cm As^ $C) Bs^)
                          (&\|- (&cm As^^ $D) Bs^^)
                          (&\|- (&cm As^ As^^ (&disj $C $D)) (&cm Bs^ Bs^^)))
                   (&\|- (&cm As As^ As^^) (&cm Bs Bs^ Bs^^))))
        "被替换为"
        (MB (DRule Cut
                   (Rule (&\|- As (&cm $C Bs))
                         (&\|- (&cm As^ $C) Bs^)
                         (&\|- (&cm As As^) (&cm Bs Bs^)))
                   (&\|- (&cm As As^ As^^) (&cm Bs Bs^ Bs^^))))
        "这是情形1的对偶.")
    (Li R2disj "和" Ldisj
        (MB (LRule Cut
                   (LRule R2disj
                          (&\|- As (&cm $D Bs))
                          (&\|- As (&cm (&disj $C $D) Bs)))
                   (LRule Ldisj
                          (&\|- (&cm As^ $C) Bs^)
                          (&\|- (&cm As^^ $D) Bs^^)
                          (&\|- (&cm As^ As^^ (&disj $C $D)) (&cm Bs^ Bs^^)))
                   (&\|- (&cm As As^ As^^) (&cm Bs Bs^ Bs^^))))
        "被替换为"
        (MB (DRule Cut
                   (Rule (&\|- As (&cm $D Bs))
                         (&\|- (&cm As^^ $D) Bs^^)
                         (&\|- (&cm As As^^) (&cm Bs Bs^^)))
                   (&\|- (&cm As As^ As^^) (&cm Bs Bs^ Bs^^))))
        "这是情形2的对偶.")
    (Li Rneg "和" Lneg
        (MB (LRule Cut
                   (LRule Rneg
                          (&\|- (&cm As $C) Bs)
                          (&\|- As (&cm (&neg $C) Bs)))
                   (LRule Lneg
                          (&\|- As^ (&cm $C Bs^))
                          (&\|- (&cm As^ (&neg $C)) Bs^))
                   (&\|- (&cm As As^) (&cm Bs Bs^))))
        "被替换为"
        (MB (DRule Cut
                   (Rule (&\|- As^ (&cm $C Bs^))
                         (&\|- (&cm As $C) Bs)
                         (&\|- (&cm As^ As) (&cm Bs^ Bs)))
                   (&\|- (&cm As As^) (&cm Bs Bs^))))
        "注意这里的对调.")
    (Li R=> "和" L=>
        (MB (LRule Cut
                   (LRule R=>
                          (&\|- (&cm As $C) (&cm $D Bs))
                          (&\|- As (&cm (&=> $C $D) Bs)))
                   (LRule L=>
                          (&\|- As^ (&cm $C Bs^))
                          (&\|- (&cm As^^ $D) Bs^^)
                          (&\|- (&cm As^ As^^ (&=> $C $D)) (&cm Bs^ Bs^^)))
                   (&\|- (&cm As As^ As^^) (&cm Bs Bs^ Bs^^))))
        "被替换为"
        (MB (LRule Cut
                   (DRule Cut
                          (Rule (&\|- As^ (&cm $C Bs^))
                                (&\|- (&cm As $C) (&cm $D Bs))
                                (&\|- (&cm As^ As) (&cm Bs^ $D Bs)))
                          (&\|- (&cm As As^) (&cm $D Bs Bs^)))
                   (&\|- (&cm As^^ $D) Bs^^)
                   (&\|- (&cm As As^ As^^) (&cm Bs Bs^ Bs^^))))
        "于是, 这个问题由" (Em "两个") "切解决.")
    (Li Rforall "和" Lforall
        (MB (LRule Cut
                   (LRule Rforall
                          (&\|- As (&cm $C Bs))
                          (&\|- As (&cm (All $xi $C) Bs)))
                   (LRule Lforall
                          (&\|- (&cm As^ $C:a/xi) Bs^)
                          (&\|- (&cm As^ (All $xi $C)) Bs^))
                   (&\|- (&cm As As^) (&cm Bs Bs^))))
        "被替换为"
        (MB (LRule Cut
                   (&\|- As (&cm $C:a/xi Bs))
                   (&\|- (&cm As^ $C:a/xi) Bs^)
                   (&\|- (&cm As As^) (&cm Bs Bs^))))
        "其中在整个左侧的子证明里都用" $a "替换了" $xi ".")
    (Li Rexists "和" Lexists
        (MB (LRule Cut
                   (LRule Rexists
                          (&\|- As (&cm $C:a/xi Bs))
                          (&\|- As (&cm (Exi $xi $C) Bs)))
                   (LRule Lexists
                          (&\|- (&cm As^ $C) Bs^)
                          (&\|- (&cm As^ (Exi $xi $C)) Bs^))
                   (&\|- (&cm As As^) (&cm Bs Bs^))))
        "被替换为"
        (MB (LRule Cut
                   (&\|- As (&cm $C:a/xi Bs))
                   (&\|- (&cm As^ $C:a/xi) Bs^)
                   (&\|- (&cm As As^) (&cm Bs Bs^))))
        "这是情形7的对偶."))
   (Sec "13.2" "主引理")
   (P "一个" (Em "公式") "的" (Em "度") (deg $A) "由以下定义给出:"
      (Ul (Li "对于原子的" $A ", " (&= (deg $A) $1))
          (Li (&= (deg (&conj $A $B)) (deg (&disj $A $B)) (deg (&=> $A $B))
                  (&+ (&max (deg $A) (deg $B)) $1)))
          (Li (&= (deg (&neg $A)) (deg (All $xi $A)) (deg (Exi $xi $A))
                  (&+ (deg $A) $1))))
      "于是" (&= (deg (subst $A $a $xi)) (deg $A)) ".")
   (P "一条" (Em "切规则") "的" (Em "度") "定义为它所消去的公式的度. "
      "以上所考虑的关键情形将一个切替换为一个或两个度更低的切.")
   (P "一个" (Em "证明") "的" (Em "度") (app $d $pi) "是其切规则的度的上确界, 所以"
      (&= (app $d $pi) $0) "当且仅当" $pi "是无切的.")
   (P "一个" (Em "证明") "的" (Em "高度") (height $pi) "是其相关联的树的高度: 如果" $pi
      "以这样一条规则结尾, 其前提由" (&cm $pi_1 $..h (_ $pi $n)) "所证明 (" (&= $n (&cm $0 $1)) "或" $2
      "), 那么" (&= (height $pi) (&+ (app $supremum (height $pi_i)) $1)) ".")
   (P "主引理是说, 最后的那条切规则可以被消去. 其复杂的表述考虑到了与切相互干扰的结构规则.")
   (Nota "如果" As "是一个公式序列, 那么" (Del As) "表示从" As "中删去公式" $C "的" (Em "任意")
         "数目的出现之后的结果.")
   (Lem "令" $C "是一个度为" $d "的公式, 而" (&cm $pi $pi^) "是" (&\|- As Bs) "和" (&\|- As^ Bs^)
        "的度小于" $d "的证明. 那么, 我们可以作出" (&\|- (&cm As (Del As^)) (&cm (Del Bs) Bs^))
        "的一个度小于" $d "的证明" $varpi ". {原注: " $varpi "是" $pi "的一种变体, 而不是" $omega "的.}")
   (Pf $varpi "是通过对" (&+ (height $pi) (height $pi^)) "进行归纳来构造的, 但不幸的是, 这一构造关于"
       $pi "和" $pi^ "并不对称: 在某些阶段, 我们优先照顾" $pi ", 或者优先照顾" $pi^ ", 而" $varpi
       "不可逆转地受到这种选择的影响."
       (P "为了简化事情, 我们将假设在" (Del As^) "和" (Del Bs) "中我们已经移除了" $C "的" (Em "所有")
          "出现. 这使得我们可以避免冗长的迂回表达, 而不会给证明带来任何本质上的差异.")
       (P $pi "的最后一条规则" $r:rule "具有由" $pi_i "所证明的前提" (&\|- As_i Bs_i) ", 而" $pi^
          "的最后一条规则" $r:rule^ "具有由" $pi^_j "所证明的前提" (&\|- As^_j Bs^_j)
          ". 有若干种情形需要考虑:")
       (Ol
        (Li $pi "是一条公理. 有两种子情形:"
            (Ul (Li $pi "证明" (&\|- $C $C) ". 那么, " (&\|- (&cm $C (Del As^)) Bs^) "的一个证明" $varpi
                    "可以借助结构规则从" $pi^ "得到.")
                (Li $pi "证明" (&\|- $D $D) ". 那么, " (&\|- (&cm $D (Del As^)) (&cm $D Bs^)) "的一个证明" $varpi
                    "可以借助结构规则从" $pi "得到.")))
        (Li $pi^ "是一条公理. 这一情形的处理与1相同; 但是请注意, 如果" $pi "和" $pi^
            "都是公理, 那么我们任意地给予了" $pi "优先权.")
        (Li $r:rule "是一条结构规则. 对于" $pi_1 "和" $pi^ "的归纳假设给出了"
            (&\|- (&cm As_1 (Del As^)) (&cm (Del Bs_1) Bs^)) "的一个证明" $varpi_1 ". 然后, " $varpi
            "可以借助结构规则从" $varpi_1 "得到. 请注意, 在" $pi "的最后一条规则是作用于" $C "的" RC
            "的情形下, " $C "在" Bs_1 "中的出现比在" Bs "中的更多. {译注: 原文此处的" $B_1 "和" $B
            "没有下划线, 应为笔误.}")
        (Li $r:rule^ "是一条结构规则 (3的对偶).")
        (Li $r:rule "是一条逻辑规则, 但不是以" $C "为主公式的右规则. 对于" $pi_i "和" $pi^ "的归纳假设给出了"
            (&\|- (&cm As_i (Del As^)) (&cm (Del Bs_i) Bs^)) "的一个证明" $varpi_i ". 同一条规则" $r:rule
            "可以应用于这些" $varpi_i ", 并且既然" $r:rule "没有在右侧产生" $C "的任何新的出现, "
            "这就给出了" (&\|- (&cm As (Del As^)) (&cm (Del Bs) Bs^)) "的一个证明" $varpi ".")
        (Li $r:rule^ "是一条逻辑规则, 但不是以" $C "为主公式的左规则 (5的对偶).")
        (Li $r:rule "和" $r:rule^ "都是逻辑规则, 并且" $r:rule "是右规则, " $r:rule^ "是左规则, 主公式都是" $C
            ". 这是唯一重要的情形, 而且它是对称的."
            (P "首先, 将归纳假设应用于"
               (Ul (Li $pi_i "和" $pi^ ", 给出" (&\|- (&cm As_i (Del As^)) (&cm (Del Bs_i) Bs^))
                       "的一个证明" $varpi_i ";")
                   (Li $pi "和" $pi^_j ", 给出" (&\|- (&cm As (Del As^_j)) (&cm (Del Bs) Bs^_j))
                       "的一个证明" $varpi^_j ".")))
            (P "其次, 将" $r:rule " (以及一些结构规则) 应用于这些" $varpi_i ", 给出"
               (&\|- (&cm As (Del As^)) (&cm $C (Del Bs) Bs^)) "的一个证明" $rho ". 类似地, 将" $r:rule^
               " (以及一些结构规则) 应用于这些" $varpi^_j ", 给出"
               (&\|- (&cm As (Del As^) $C) (&cm (Del Bs) Bs^)) "的一个证明" $rho^ ".")
            (P "在" $rho "的结论的右侧和" $rho^ "的结论的左侧, " $C "都多了一次出现. 使用切规则, 我们就有了"
               (&\|- (&cm As (Del As^) As (Del As^)) (&cm (Del Bs) Bs^ (Del Bs) Bs^)) "的一个证明.")
            (P "然而, 这个切的度是" $d ", 这太大了. 但是我们观察到, 这恰好是第" (SecRef "13.1")
               "节所呈现的关键情形之一, 所以我们可以将这个切替换为其他度" (: $< $d) "的切. 最后, " $varpi
               "通过结构性的操作得到."))))
   (Sec "13.3" "Hauptsatz")
   (Prop "如果" $pi "是一个相继式的证明, 其度" (&> $d $0) ", 那么可以构造出同一个相继式的一个度更低的证明" $varpi ".")
   (Pf "通过对" (height $pi) "进行归纳. 令" $r:rule "是" $pi "的最后一条规则, 而" $pi_i "是对应于" $r:rule
       "的各前提的子证明. 我们有两种情形:"
       (Ol
        (Li $r:rule "不是度为" $d "的切. 归纳假设给出了度" (: $< $d) "的" $varpi_i ", 我们对它们应用" $r:rule
            "以给出" $varpi ".")
        (Li $r:rule "是一个度为" $d "的切:"
            (MB (LRule Cut
                       (&\|- As (&cm $C Bs))
                       (&\|- (&cm As^ $C) Bs^)
                       (&\|- (&cm As As^) (&cm Bs Bs^))))
            "归纳假设提供了度" (: $< $d) "的" $varpi_i ". 这正是主引理所适用的情况, 它给出了"
            (&\|- (&cm As As^) (&cm Bs Bs^)) "的一个度" (: $< $d) "的证明" $varpi ".")))
   (P "通过迭代这个命题, 我们得到:")
   (Thm "(Gentzen, 1934) 切规则在相继式演算中是冗余的." Q.E.D.)
   (P "人们应该对于消去切的过程如何使得证明的高度爆炸有一些概念. "
      "我们只给出一个总体的估计, 它没有将结构规则考虑在内.")
   (P "主引理是线性的: 消去一个切最坏会使得高度乘上常数" (&= $k $4) ".")
   (P "这个命题是指数性的: 将度减少" $1 "最坏会使得高度从" $h "增加到" (^ $4 $h)
      ", 因为在使用引理时, 我们对于每个单位高度都要乘以" $4 ".")
   (P "总而言之, Hauptsatz是超指数性的: 一个高度为" $h "而度为" $d "的证明, 最坏会变成一个高度为"
      (appl $H:script $d $h) "的证明, 其中:"
      (MB (split32 (&= (appl $H:script $0 $h) $h)
                   (&= (appl $H:script (&+ $d $1) $h) (^ $4 (appl $H:script $d $h))))))
   (P "因此, 我们就有了这样一种太过常见的情况, 即一个算法是" (Em "能行的") ", 但是一般而言并不是"
      (Em "可行的") ", 因为我们不需要将指数迭代很多次, 就会超过对于宇宙大小的一切可以想象的度量!")
   (Sec "13.4" "归结")
   (P "Gentzen的结果没有谈到任何关于我们拥有非平凡公理的情形. 尽管如此, 通过仔细检查证明, "
      "我们可以看出, 我们无法消去一个切的唯一情形是两个前提之一是公理的情形, 并且我们有必要通过代换来扩展公理.")
   (P "换言之, Hauptsatz仍然是适用的, 但是其形式是将切规则" (Em "限制")
      "于那些由特有公理通过代换得到的相继式.")
   (P "因此, 如果我们局限于以" (Em "原子") "相继式 (由原子公式构建) 作为特有公理以及结论, 那么"
      (Em "就不需要逻辑规则了") ".")
   (P "让我们直接转向" PROLOG "的情形. 其公理具有一种非常特殊的形式, 即原子的直觉主义相继式 (也被称为"
      (Em "Horn子句") ") " (&\|- As $B) ". 目的是证明" (Em "目标") ", 即形式为" (\|- $B)
      "的原子相继式. 在做这件事情时, 我们可以动用"
      (Ul (Li "特有公理的(通过代换得到的)实例" (&\|- As $B) ",")
          (Li "恒等公理" (&\|- $A $A) ", 其中" $A "是原子的,")
          (Li "切, 以及")
          (Li "结构规则.")))
   (P "但是, 收缩和削弱是冗余的:")
   (Lem "如果原子相继式" (&\|- As Bs) "可以使用这些规则证明, 那么存在一个直觉主义相继式" (&\|- As^ $B^)
        ", 它不使用削弱或收缩就可以证明, 并且满足:"
        (Ul (Li As^ "由" As "的公式构建;")
            (Li $B^ "在" Bs "中.")))
   (Pf "通过对" (&\|- As Bs) "的证明" $pi "进行归纳. {译注: 原文此处的" $B "以及下面情形2中的" $B_1
       "没有下划线, 应为笔误.}"
       (Ol
        (Li "如果" $pi "是一条公理, 那么结果是立即的, 因为无论特有公理还是恒等公理都是直觉主义的.")
        (Li "如果" $pi "以应用于" (&\|- As_1 Bs_1) "的一条结构规则结尾, 那么归纳假设给出一个直觉主义相继式"
            (&\|- As^_1 $B^_1) ", 我们置" (&= As^ As^_1) ", " (&= $B^ $B^_1) ".")
        (Li "如果" $pi "以一个切结尾"
            (MB (LRule Cut
                       (&\|- As_1 (&cm $C Bs_1))
                       (&\|- (&cm As_2 $C) Bs_2)
                       (&\|- (&cm As_1 As_2) (&cm Bs_1 Bs_2))))
            "那么归纳假设提供了" (&\|- As^_1 $B^_1) "和" (&\|- As^_2 $B^_2) ", 并且出现两种情形:"
            (Ul (Li (&!= $B^_1 $C) ": 我们可以取" (&= As^ As^_1) "和" (&= $B^ $B^_1) ";")
                (Li (&= $B^_1 $C) ", 比方说它在" As^_2 "中出现了" $n
                    "次: 通过进行交换以及与" (&\|- As^_1 $C) "的" $n "次切, 我们得到结果, 其中"
                    (&= As^ (&cm As^_1 $..h As^_1 (Del As^_2))) "而" (&= $B^ $B^_2)
                    ". {译注: 原文此处将" As^_2 "写作" $A_2 ", 应为笔误.}")))))
   (P "这个引理立即可以应用于一个目标" (\|- $B) ", 此时它给出空的" As^ "和" (&= $B^ $B)
      ". 请注意, 演绎必然位于直觉主义片段之中. 但是在这种情形下, 通过置换切的应用次序, 也可以消去交换. "
      "而且, 与恒等公理的切"
      (MB (LRule Cut
                 (&\|- As $C)
                 (&\|- $C $C)
                 (&\|- As $C)))
      "是无用的, 所以我们有:")
   (Prop "为了证明一个目标, 我们只需要使用与特有公理的(通过代换得到的)实例的切.")
   (P "Robinson的" (Em "归结方法") " (1965) 给出了寻找这种证明的一种合理策略. "
      "其想法是尝试切和代换的所有可能组合, 而后者受到" (Em "合一") "的限制. 然而, 那将会使我们离题太远.")
   ))
