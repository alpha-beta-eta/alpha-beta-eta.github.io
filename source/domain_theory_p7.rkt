#lang racket
(provide domain_theory_p7)
(require SMathML "domain_theory_defs.rkt")
;local notation for chapter 5
(define $1pt (Mi "&Iopf;"))
(define $fold (Sf "fold"))
(define $unfold (Sf "unfold"))
(define $id (Sf "id"))
(define $c (Sf "c"))
(define $fix (Sf "fix"))
(define (Fix f) (app $fix f))
(define $FIX (Sf "FIX"))
(define (FIX F) (app $FIX F))
(define $Hom (Sf "Hom"))
(define (Hom a b) (appl $Hom a b))
(define $star (Mi "*"))
(define (Star x) (^ x $star))
(define (Comp . x*) (apply &compose x*))
(define (Arr l) (Mover $--> l))
(define $strict! (: $bot (Mo "!")))
(define (Sarr) (Mover $--> $strict!))
(define $cupdot (Mo "&#x228D;"))
(define-infix* (&cupdot $cupdot))
(define $hat (Mo "^" #:attr* '((stretchy "false"))))
(define $Fh (Mover $F $hat))
(define (Inv x) (^ x (Mi "-1")))
(define $D:bf (Cat "D"))
(define $E:bf (Cat "E"))
(define $C:bf (Cat "C"))
(define $D^:bf (Cat "D&prime;"))
(define $Set (Cat "Set"))
(define (Emb C) (^ C (Mi "e")))
(define (Str C) (_ C $strict!))
(define $e^* (Star $e))
(define (e_ n) (_ $e n))
(define (e*_ n) (_^ $e n $star))
(define (ep_ n) (_prime $e n))
(define (Seq x i) (_ (@ x) (&in i $NN)))
(define (Seq2 x) (_ (@ x) (&<= $n $m $NN)))
(define (ang . x*) (apply tupa0 x*))
(define (phi_ a b) (_ $phi (&cm a b)))
(define (h_ a b) (_ $h (&cm a b)))
;relations
(define $rel (Mi "rel" #:attr* '((mathvariant "italic"))))
(define (Rel f) (^ f $rel))
(define (FRel de) (_^ $F de $rel))
(define (RelSp n D) (app (^ $R:script n) D))
(define $upf (Sf "up"))
(define $otimes:op (Mo "&otimes;"))
(define $inl (Sf "inl"))
(define $inr (Sf "inr"))
(define $Yc (Sf "Y"))
;diagrams
(define (square a b c d top left right bottom #:w [w 220] #:nw [nw 70])
  (CD w 150
      `((a . ,(N 50 25 a #:w nw)) (b . ,(N (- w 50) 25 b #:w nw))
        (c . ,(N 50 125 c #:w nw)) (d . ,(N (- w 50) 125 d #:w nw)))
      (E 'a 'b top) (E 'a 'c left #:side 1) (E 'b 'd right)
      (E 'c 'd bottom)))
(define diag-5.1.1
  (square (app $F $A) (app $F $A^) $A $A^ (app $F $g) $f $f^ $g))
(define diag-5.1.2
  (CD 330 150
      `((a . ,(N 50 25 (app $F $A))) (b . ,(N 165 25 (app (^ $F $2) $A)))
        (c . ,(N 280 25 (app $F $A)))
        (d . ,(N 50 125 $A)) (e . ,(N 165 125 (app $F $A))) (f . ,(N 280 125 $A)))
      (E 'a 'b (app $F $f)) (E 'b 'c (app $F $i))
      (E 'a 'd $i #:side 1) (E 'b 'e (app $F $i) #:side 1) (E 'c 'f $i)
      (E 'd 'e $f) (E 'e 'f $i)))
(define diag-5.2.7
  (CD 360 150
      `((fix . ,(N 120 25 (FIX (_ $F $D)) #:w 70))
        (i . ,(N 30 125 $1pt))
        (f1 . ,(N 120 125 (app (_ $F $D) $1pt) #:w 60))
        (f2 . ,(N 240 125 (app (_^ $F $D $2) $1pt) #:w 60))
        (dots . ,(N 330 125 $..h #:w 20)))
      (E 'i 'fix (e_ $0)) (E 'f1 'fix (e_ $1) #:side 1) (E 'f2 'fix (e_ $2) #:side 1)
      (E 'i 'f1 $e) (E 'f1 'f2 (app (_ $F $D) $e)) (E 'f2 'dots #f)))
(define domain_theory_p7
  (list
   (H2. "递归domain方程" #:id "sec-5")
   (P "递归domain方程的研究不容易通过援引其他数学结构理论来引出动机. "
      "因此我们允许自己偏离一下我们的一般理念, 花一些时间在例子上. 除了引出动机之外, "
      "我们的例子代表了三个不同的 (而且几乎互不相交的) 领域, 在这些领域中递归domain方程出现了, "
      "扮演着特定的角色, 并且解的某些特定方面变得突出. 一个惊人的事实是, 在domain论中, "
      "所有这些方面都以一种统一而且确实非常令人满意的方式得到了处理. "
      "递归domain方程理论的这种丰富性和相互关联性, 尽管很美, 在初次接触时却可能显得相当令人困惑. "
      "作为一般的指导原则, 我们提供如下建议: 递归domain方程以及求解它们的domain论构成了一种值得"
      (Em "学习") "的" (Em "技术") ". 但是为了" (Em "理解") "一个特定的递归domain方程的"
      (Em "意义") ", 你必须知道它是在什么样的上下文中出现的.")
   (H3. "例子" #:id "sec-5.1")
   (H4* "真正的方程" #:id "sec-5.1.1")
   (P "这里的首要例子是" (&cong $X (Fun $X $X)) ". 在一个笛卡尔闭范畴中求解这个方程, "
      "就给出了无类型" $lambda "演算的一个模型 [Sco80, Bar84], 我们知道, 在无类型" $lambda
      "演算中, 函数与参数之间不作类型上的区分. 当以" $D "中的值来建立" $lambda
      "项的解释时 (其中" $D "是这个方程的解), 我们需要明确地给出同构"
      (&: $phi (&-> $D (Fun $D $D))) "和" (&: $psi (&-> (Fun $D $D) $D))
      ". 我们的结论是, 即便是在真正的方程的情形中, 我们要找的也不仅仅是一个对象, 而是一个对象"
      (Em "加上") "一个同构. 这是第一个提示, 表明我们需要在范畴论的背景中处理递归domain方程. "
      "然而, 函数空间算子在其第一个参数上是反变的, 而在其第二个参数上是协变的, "
      "所以这里确实有一个需要克服的障碍. 这个例子说明的第二个问题是, 可能有许多解可供选择. "
      "我们如何辨认出一个典范的解呢? 这将是" (Ref "sec-5.3") "的话题.")
   (P "除了这个经典的例子之外, 真正的方程是很少见的. 当人们面对计算机既能把信息当作程序文本"
      "又能把信息当作数据来处理的能力时, 它们就会在语义学中出现.")
   (H4* "递归定义" #:id "sec-5.1.2")
   (P "在语义学中, 我们有时需要做出递归定义, 其原因与我们需要递归函数调用的原因非常相似, "
      "即我们有时不知道一个定义 (相应地, 函数) 的主体需要重复多少次. 举一个例子, "
      "考虑下面这个所谓的" (Q "恢复") "空间的定义:"
      (MB (&cong $R (Fun $S (@ (&oplus $S (&c* $S $R))))) "."))
   (P "我们这样来读它: 一个恢复是这样一个映射, 它给一个状态指派一个终状态, "
      "或者指派一个中间状态以及代表剩余计算的另一个恢复. 因此这样一个递归定义无非是一个无穷 "
      "(但是正则的) 表达式的简写. 同样地, 一个" (Code "while")
      "循环可以被替换为其循环体的无穷重复. 这一类比提示, 给递归定义赋予意义的方法, "
      "是从一个平凡的domain出发, 寻求定义主体的反复展开的一个极限. 毫无疑问, "
      "这与我们的直觉是一致的, 而且这确实就是我们一般地求解方程的方法. 但是同样地, "
      "在我们能够做到这一点之前, 我们需要能够把规约的右手边转化为一个函子.")
   (H4* "数据类型" #:id "sec-5.1.3")
   (P "数据类型是代数, 即连同一些运算的集合. 对这一概念的研究以" (Q "代数规约")
      " [EM85] 或者" (Q "初始代数语义") " [GTW78] 之名为人所知. "
      "我们选择一种很好地融入我们的一般框架的表述.")
   ((Definition #:id "e-5.1.1")
    "令" $F "是范畴" $C:bf "上的一个函子. 一个" (B (: $F "-代数")) "由一个对象" $A
    "和一个映射" (&: $f (&-> (app $F $A) $A)) "给出. 代数" (&: $f (&-> (app $F $A) $A))
    "和" (&: $f^ (&-> (app $F $A^) $A^)) "之间的一个" (B "同态") "是一个映射"
    (&: $g (&-> $A $A^)) ", 使得下图交换:"
    diag-5.1.1)
   (P "例如, 如果我们令" $F "是" $Set "上把" (&cupdot $1pt (&c* $A $A)) "指派给" $A
      "的函子 (其中" $1pt "是" (Ref "sec-3.2.1") "中讨论过的单点dcpo), 那么" (: $F "-代数")
      "恰好就是泛代数意义上带有一个零元运算和一个二元运算的代数. Lehmann和Smyth [LS81] "
      "讨论了许多例子. 此外, 编程语言所处理的许多数据类型是完全自由的代数, "
      "或者说是没有生成元的项代数. 它们的显著特征是, 从它们到任何其他具有相同签名的代数, "
      "恰好有一个同态. 在我们的范畴论语言中, 我们用初始性来表达这一点. 项代数 (又称初始"
      (: $F "-代数") ") 与本章的话题相关联, 是因为如下观察:")
   ((Lemma #:id "e-5.1.2")
    "如果" (&: $i (&-> (app $F $A) $A)) "是一个初始" (: $F "-代数") ", 那么" $i "是一个同构.")
   ((proof)
    "考虑下面的同态的复合:"
    diag-5.1.2
    "其中" $f "是由初始性保证的从" (&: $i (&-> (app $F $A) $A)) "到"
    (&: (app $F $i) (&-> (app (^ $F $2) $A) (app $F $A))) "的唯一同态. 再次根据初始性, "
    (Comp $i $f) "必定是" (_ $id $A) ". 而由第一个四边形, 我们得到"
    (&= (Comp $f $i) (Comp (app $F $i) (app $F $f)) (app $F (_ $id $A)) (_ $id (app $F $A)))
    ". 因此" $f "和" $i "互为逆映射.")
   (P "因此, 为了找到一个初始" (: $F "-代数") ", 我们需要求解方程" (&cong $X (app $F $X))
      ". 但是一旦我们得到了一个解, 我们仍然必须检验初始性, 也就是说, 我们必须确认从"
      (app $F $X) "到" $X "的同构是正确的结构映射.")
   (P "在范畴论中, 我们习惯性地对偶化所有的定义. 在这种情况下, 我们得到 (终) 余代数. "
      "幸运的是, 这个概念同样有意义. 映射" (&: $f (&-> (app $F $A) $A)) "描述的是从旧的对象"
      (Em "构造") "出类型" $A "的新对象的方式, 而映射" (&: $g (&-> $A (app $F $A)))
      "代表的是相反的过程, 即把一个对象" (Em "分解") "为它的组成部分. 自然地, "
      "我们希望这两个运算互为逆运算. 换言之, 如果" (&: $i (&-> (app $F $A) $A)) "是一个初始"
      (: $F "-代数") ", 那么我们要求" (&: (Inv $i) (&-> $A (app $F $A))) "是终余代数.")
   (P "Peter Freyd [Fre91] 把这一推理作为domain论公理化处理的基础. "
      "除了把已知的结果公理化之外, 他还处理了反变函子和混合变异函子, "
      "并给出了一个同时涵盖初始性和终性的泛性质. 这将使我们能够就典范性来评判一般递归domain方程的解.")
   (H3. "解的构造" #:id "sec-5.2")
   (P "假设给定了一个递归domain方程" (&cong $X (app $F $X))
      ", 其中右手边在某个适当的domain范畴上定义了一个函子. 正如" (Ref "sec-5.1.2") "中的例子所提示的, "
      "我们想要重复那个为Scott连续函数给出不动点的技巧, 即取序列"
      (&cm $1pt (app $F $1pt) (app $F (app $F $1pt)) $..h) "的 (双)极限. "
      "回忆一下, 双极限是以嵌入-投影对来定义的. 这使得我们有必要, 至少是暂时地, "
      "切换到一个不同的范畴. 本章采用的约定是, 令" $D:bf "代表任何一个在双极限下封闭的"
      (Em "有底") "domain的范畴. " (Ref "sec-4") "中提到的所有有底domain的笛卡尔闭范畴都符合条件. "
      "我们把态射是嵌入的相应子范畴记作" (Emb $D:bf) ". 有些结果只对严格函数成立. "
      "回忆一下, 我们对此的记号是" (&: $f (: $D (Sarr) $E)) ", 而对范畴的记号是"
      (Str $D:bf) ". 尽管范畴的这种扩散令人不快 (但又不可避免), 回忆一下, 核心的极限-余极限"
      (Ref "e-3.3.7") "和" (Ref "e-3.3.10") "陈述了一种紧密的联系: " (Emb $D:bf) "中扩张序列的余极限也是"
      $D:bf "中的余极限, 此外, 如果把定义该序列的嵌入替换为它们的上伴随, "
      "那么这个余极限就与相应的极限重合. 当我们像上一小节中的例子所提示的那样, 从不同的角度分析我们在"
      (Emb $D:bf) "中得到的解时, 这一点就会结出果实.")
   (P "现在让我们首先简单地假设我们的函子限制在" (Emb $D:bf) "上.")
   (H4* "连续函子" #:id "sec-5.2.1")
   ((Definition #:id "e-5.2.1")
    "一个函子" (&: $F (&-> (Emb $D:bf) (Emb $D:bf))) "被称为" (B "连续的")
    ", 如果对于每个带有余极限" (ang $D (Seq (e_ $n) $n)) "的扩张序列"
    (ang (Seq $D_n $n) (Seq2 (&: (_ $e (: $m $n)) (&-> $D_n $D_m))))
    ", 我们都有" (ang (app $F $D) (Seq (app $F (e_ $n)) $n)) "是序列"
    (ang (Seq (app $F $D_n) $n)
         (Seq2 (&: (app $F (_ $e (: $m $n))) (&-> (app $F $D_n) (app $F $D_m)))))
    "的一个余极限.")
   (P "显然, 这就是对函子表达的Scott连续性. 我们是用扩张序列还是用扩张系统来表述它, "
      "是无关紧要的. 问题不在于允许什么进入模型, 而在于在我能够应用本章的定理之前, "
      "我必须检查多少东西. 而序列就是所需要的全部.")
   (P "那么, 这就是我们求解递归domain方程的domain论技术所基于的核心引理 (回忆一下, "
      (Star $f) "是我们对" $f "的上伴随的记号):")
   ((Lemma #:id "e-5.2.2")
    "令" $F "是domain范畴" (Emb $D:bf) "上的一个连续函子. 对于每个嵌入"
    (&: $e (&-> $A (app $F $A))) ", 考虑扩张序列"
    (: $A (Arr $e) (app $F $A) (Arr (app $F $e)) (app $F (app $F $A))
       (Arr (app $F (app $F $e))) $..h)
    "的余极限" (ang $D (Seq (e_ $n) $n)) ". 那么" $D "通过映射"
    (MB (Tab "right center left center left"
             (list $fold $= (DJoin (&in $n $NN) (Comp (e_ (&+ $n $1)) (Star (app $F (e_ $n)))))
                   (Mo ":") (Txt (&-> (app $F $D) $D) ", 以及"))
             (list $unfold $= (DJoin (&in $n $NN) (Comp (app $F (e_ $n)) (e*_ (&+ $n $1))))
                   (Mo ":") (: (&-> $D (app $F $D)) "."))))
    "同构于" (app $F $D) ". 对于每个" (&in $n $NN) ", 它们满足等式"
    (MB (Tab "right center left"
             (list (app $F (e_ $n)) $= (Comp $unfold (e_ (&+ $n $1))))
             (list (Star (app $F (e_ $n))) $= (: (Comp (e*_ (&+ $n $1)) $fold) "."))))
    "")
   ((proof)
    "我们知道" (ang $D (_ (@ (e_ $n)) (&in $n (&setminus $NN (en0 $0)))))
    "是图"
    (MB (: (app $F $A) (Arr (app $F $e)) (app $F (app $F $A)) (Arr (app $F (app $F $e))) $..h))
    "上的一个余极限 (切掉第一个近似并没有区别), 在那里还有余锥"
    (ang (app $F $D) (Seq (app $F (e_ $n)) $n)) ". 由" $F
    "的连续性, 后者也是余极限的. 在这种情况下, " (Ref "e-3.3.7") "为我们提供了唯一的中介态射, "
    "它们恰好就是所述的" $fold "和" $unfold ". 它们互为逆映射, 因为两个余锥都是余极限的. "
    "这些等式由" (Ref "e-3.3.7") "中对中介态射的明确描述得出.")
   (P "注意, 由于我们把注意力限制在了有底的domain上, 我们总是有初始嵌入"
      (&: $e (&-> $1pt (app $F $1pt))) ". 基于这个嵌入的" (&cong $X (app $F $X))
      "的解, 我们称之为" (Em "典范的") ", 并把它记作" (FIX $F) ".")
   (H4* "局部连续性" #:id "sec-5.2.2")
   (P "函子的连续性是一个难以验证的条件. 幸运的是, 有一个性质更强但却容易检查得多. "
      "它在下一节中也会被证明是有用的.")
   ((Definition #:id "e-5.2.3")
    "一个从" $D:bf "到" $E:bf "的函子" $F "(其中" $D:bf "和" $E:bf
    "是domain范畴) 被称为" (B "局部连续的") ", 如果对于" $D:bf "中的所有对象" $D "和" $D^
    ", 映射" (&cm (&--> (Hom $D $D^) (Hom (app $F $D) (app $F $D^))) (&\|-> $f (app $F $f)))
    "都是连续的.")
   ((Proposition #:id "e-5.2.4")
    "一个局部连续的函子" (&: $F (&-> $D:bf $E:bf)) "限制为一个从" (Emb $D:bf) "到"
    (Emb $E:bf) "的连续函子.")
   (P "我们很快就会推广这一点, 所以此处没有必要给出证明.")
   (P "通常, 递归domain方程是由" (Ref "sec-3.2") "中列出的基本构造构建起来的. 策略是分别检查其中每一个构造的"
      "局部连续性, 然后依赖于连续函子的复合仍是连续函子这一事实. 然而, 我们必须意识到, "
      "函数空间构造在其第一个变量上是反变的, 而在其第二个变量上是协变的, "
      "所以上一段的技术并不能立即适用. 幸运的是, 它可以被加强以涵盖这种情形.")
   ((Definition #:id "e-5.2.5")
    "一个函子" (&: $F (&-> (&c* (Op $D:bf) $D^:bf) $E:bf)) ", 在" $D:bf "上反变, 在"
    $D^:bf "上协变, 被称为" (B "局部连续的") ", 如果对于定向集" (&sube $A (Hom $D_2 $D_1))
    "和" (&sube $A^ (Hom (_prime $D $1) (_prime $D $2))) " (其中" (&cm $D_1 $D_2) "是"
    $D:bf "中的对象, 而" (&cm (_prime $D $1) (_prime $D $2)) "是" $D^:bf
    "中的对象), 在" (Hom (appl $F $D_1 (_prime $D $1)) (appl $F $D_2 (_prime $D $2)))
    "中我们有"
    (MB (&= (appl $F (DJoin $A) (DJoin $A^))
            (DJoin (&cm (&in $f $A) (&in $f^ $A^)) (appl $F $f $f^)))
        "."))
   ((Proposition #:id "e-5.2.6")
    "如果" (&: $F (&-> (&c* (Op $D:bf) $D^:bf) $E:bf))
    "是一个混合变异的局部连续函子, 那么它如下定义了一个从" (&c* (Emb $D:bf) (Emb $D^:bf))
    "到" (Emb $E:bf) "的连续协变函子" $Fh ":"
    (MB (Tab "right center left"
             (list (appl $Fh $D $D^) $= (Txt (appl $F $D $D^) "对于对象, 以及"))
             (list (appl $Fh $e $e^) $= (Txt (appl $F (Star $e) $e^) "对于嵌入."))))
    (appl $Fh $e $e^) "的上伴随由" (appl $F $e (Star $e^)) "给出.")
   ((proof)
    "令" (tu0 $e (Star $e)) "和" (tu0 $e^ (Star $e^)) "分别是" $D:bf "和" $D^:bf
    "中的嵌入-投影对. 我们计算"
    (&= (Comp (appl $F $e (Star $e^)) (appl $Fh $e $e^))
        (Comp (appl $F $e (Star $e^)) (appl $F (Star $e) $e^))
        (appl $F (Comp (Star $e) $e) (Comp (Star $e^) $e^))
        (appl $F $id $id) $id)
    "以及"
    (&= (Comp (appl $Fh $e $e^) (appl $F $e (Star $e^)))
        (Comp (appl $F (Star $e) $e^) (appl $F $e (Star $e^)))
        (&sqsube (appl $F (Comp $e (Star $e)) (Comp $e^ (Star $e^)))
                 (&= (appl $F $id $id) $id)))
    ", 所以" $Fh "确实把嵌入对映射为嵌入."
    (P "对于连续性, 令" (ang (tu0 $D_n) (tu0 (_ $e (: $m $n)))) "和"
       (ang (tu0 (_prime $D $n)) (tu0 (_prime $e (: $m $n))))
       "分别是" $D:bf "和" $D^:bf "中带有余极限" (ang $D (tu0 (e_ $n))) "和"
       (ang $D^ (tu0 (ep_ $n))) "的扩张序列. 根据" (Ref "e-3.3.8") ", 这蕴涵"
       (&= (DJoin (&in $n $NN) (Comp (e_ $n) (e*_ $n))) (_ $id $D)) "以及"
       (&= (DJoin (&in $n $NN) (Comp (ep_ $n) (Star (ep_ $n)))) (_ $id $D^))
       ". 根据局部连续性, 我们有"
       (MB (Calc (list (DJoin (&in $n $NN) (Comp (appl $Fh (e_ $n) (ep_ $n))
                                                 (Star (appl $Fh (e_ $n) (ep_ $n)))))
                       (DJoin (&in $n $NN) (Comp (appl $F (e*_ $n) (ep_ $n))
                                                 (appl $F (e_ $n) (Star (ep_ $n))))))
                 (list #f (DJoin (&in $n $NN) (appl $F (Comp (e_ $n) (e*_ $n))
                                                    (Comp (ep_ $n) (Star (ep_ $n))))))
                 (list #f (appl $F (DJoin (&in $n $NN) (Comp (e_ $n) (e*_ $n)))
                                (DJoin (&in $n $NN) (Comp (ep_ $n) (Star (ep_ $n))))))
                 (list #f (appl $F (_ $id $D) (_ $id $D^)))
                 (list #f (_ $id (appl $F $D $D^)))))
       "因此" (ang (appl $Fh $D $D^) (Seq (appl $Fh (e_ $n) (ep_ $n)) $n)) "是"
       (ang (Seq (appl $Fh $D_n (_prime $D $n)) $n)
            (Seq2 (appl $Fh (_ $e (: $m $n)) (_prime $e (: $m $n)))))
       "的一个余极限."))
   (P "虽然为了求解递归domain方程而把一个协变函子限制到嵌入上似乎是无害的, "
      "但是这一步骤在哲学上的正当理由是什么, 却并不清楚. 对于混合变异函子, "
      "这个问题变得更加紧迫, 因为我们明确地" (Em "改变") "了函子. 如前所述, "
      "一个令人满意的答案直到最近才被找到, [Fre91, Pit93b]. 我们在下一节中讲述Peter Freyd的解答.")
   (P "让我们来盘点一下到目前为止取得的成果. 递归domain方程的构件是" (Ref "sec-3.2") "中的构造子, "
      (&cm $c* $oplus $-> $..h) "等等, 很容易看出, 其中每一个都定义了一个局部连续函子. "
      "通过上一个命题把它们转化到嵌入上, 我们就得到了一元或二元的连续函子. 我们还需要对角线"
      (&: $Delta (&-> (Emb $D:bf) (&c* (Emb $D:bf) (Emb $D:bf))))
      ", 以处理" $X "在方程主体中的多次出现. 然后我们注意到, " (Emb $D:bf)
      "的有限次幂中的余极限是逐坐标计算的, 因此连续函子的对角线和元组化都是连续的. "
      "最后, 我们纳入常函子, 以允许常量出现在方程中. 下面还会添加两个算子: "
      "下一节中的双极限, 以及" (Ref "sec-6") "中的各种幂domain构造.")
   (H4* "带参数的方程" #:id "sec-5.2.3")
   (P "假设给定了一个二元的局部连续函子" $F ". 给定任何domain" $D
      ", 我们都可以利用前面几节的技术来求解方程" (&cong $X (appl $F $D $X))
      ". 记住, 默认情况下我们指的是根据" (Ref "e-5.2.2") "基于" (&: $e (&-> $1pt (appl $F $D $1pt)))
      "得到的解, 所以这里没有歧义. 此外, 我们在" (Ref "e-3.3.7") "中给出了双极限的一个具体表示, 所以"
      (FIX (appl $F $D $d*)) "在这方面也是良定义的. 我们想要证明它可以扩展为一个函子.")
   (P "记号有点麻烦. 令" (&: $F (&-> (&c* (Str $D:bf) (Str $E:bf)) (Str $E:bf)))
      "是一个二元函子. 我们令" (_ $F $D) "为" (Str $E:bf) "上的函子, 它在对象上把" $E
      "映射为" (appl $F $D $E) ", 在态射上把" (&: $g (: $E (Sarr) $E^)) "映射为"
      (appl $F (_ $id $D) $g) ". 对于" (_ $F $D^) "也类似. 我们把到" (_ $F $D)
      " (相应地, " (_ $F $D^) ") 的典范不动点中的嵌入记作" (&cm (e_ $0) (e_ $1) $..h) "和"
      (&cm (ep_ $0) (ep_ $1) $..h) ", 并且我们用" $e "和" $e^ "表示从" $1pt "分别到" $D "和"
      $D^ "的唯一严格函数.")
   ((Proposition #:id "e-5.2.7")
    "令" (&: $F (&-> (&c* (Str $D:bf) (Str $E:bf)) (Str $E:bf)))
    "是一个局部连续的函子. 那么下面定义了一个从" (Str $D:bf) "到" (Str $E:bf)
    "的局部连续函子:"
    (MB (Tab "right center left"
             (list (Txt "在对象上") (Mo ":") (: (&\|-> $D (FIX (_ $F $D))) ","))
             (list (Txt "在态射上") (Mo ":")
                   (&\|-> (@ (&: $f (&-> $D $D^)))
                          (DJoin (&in $n $NN) (Comp (ep_ $n) (_ $f $n) (e*_ $n)))))))
    "其中序列" (Seq (_ $f $n) $n) "由" (&= (_ $f $0) (_ $id $1pt)) ", "
    (&= (_ $f (&+ $n $1)) (appl $F $f (_ $f $n))) "递归地定义.")
   ((proof)
    "令" $D "和" $D^ "是" (Str $D:bf) "的对象, 并令" (&: $f (: $D (Sarr) $D^))
    "是一个严格函数. " (&cong $X (appl $F $D $X)) "的解由双极限"
    diag-5.2.7
    "给出, 对于" $D^ "也类似. 两个扩张序列的对应对象由"
    (&: (_ $f $n) (: (app (_^ $F $D $n) $1pt) (Sarr) (app (_^ $F $D^ $n) $1pt)))
    "连接起来. 它们与扩张序列的嵌入交换: 对于" (&= $n $0) ", 我们有"
    (&= (Comp (app (_^ $F $D^ $0) $e^) (_ $f $0)) (Comp $e^ (_ $id $1pt)) $e^
        (Comp (_ $f $1) $e) (Comp (_ $f $1) (app (_^ $F $D $0) $e)))
    ", 因为从" $1pt "到" (app (^ $F $1) $D^) "只有一个严格映射. 更高的指标由归纳法得出:"
    (MB (Calc (list (Comp (app (_^ $F $D^ (&+ $n $1)) $e^) (_ $f (&+ $n $1)))
                    (Comp (appl $F (_ $id $D^) (app (_^ $F $D^ $n) $e^)) (appl $F $f (_ $f $n))))
              (list #f (appl $F $f (Comp (app (_^ $F $D^ $n) $e^) (_ $f $n))))
              (list #f (appl $F $f (Comp (_ $f (&+ $n $1)) (app (_^ $F $D $n) $e))))
              (list #f (Comp (appl $F $f (_ $f (&+ $n $1))) (appl $F (_ $id $D) (app (_^ $F $D $n) $e))))
              (list #f (: (Comp (_ $f (&+ $n $2)) (app (_^ $F $D (&+ $n $1)) $e)) "."))))
    "因此我们在定义" (FIX (_ $F $D)) "的序列上有了第二个余锥, 并利用"
    (Emb (Str $E:bf)) "中的余极限也是" (Str $E:bf) "中的余极限这一事实, 我们得到了一个从"
    (FIX (_ $F $D)) "到" (FIX (_ $F $D^)) "的 (唯一的) 中介态射. 根据" (Ref "e-3.3.7") ", "
    "它具有所假定的表示."
    (P "函子性由中介态射的唯一性免费得到. 剩下要检查的是局部连续性. 因此令" $A
       "是从" $D "到" $D^ "的映射的一个定向集. 通过归纳法以及" $F "的局部连续性, 我们容易得到"
       (&= (_ (@ (DJoin $A)) $n) (DJoin (&in $f $A) (_ $f $n)))
       ". 由复合的连续性和一般结合律, 上确界可以被提到最前面."))
   (P "注意, 这个证明对于混合变异函子同样适用. 作为一个应用, 假设给定了一个联立方程组"
      (MB (Tab "center center left"
               (list $X_1 $cong (appl $F_1 $X_1 $..h $X_n))
               (list $..v "" $..v)
               (list $X_n $cong (: (appl $F_n $X_1 $..h $X_n) "."))))
      "我们可以一个接一个地求解它们, 把" (&cm $X_2 $..h $X_n)
      "看作第一个方程的参数, 把" $X_1 "的结果代入第二个方程, 依此类推. 更直接的做法是从"
      $D:bf "过渡到" (^ $D:bf $n) ", " (Ref "e-3.3.7") "和本章的结果对它仍然成立, "
      "然后利用诸" $F_i "的元组化来同时求解这些方程. 这两种方法给出同构的结果, "
      "这一事实被称为" (Em "Bekič规则") " [Bek69].")
   (H3. "典范性" #:id "sec-5.3")
   (P "我们在本章的第一节中看到, 递归domain方程在各种上下文中出现. "
      "在展示了一种求解它们的技术之后, 我们现在必须检查这些解是否符合这些应用的特定要求.")
   (H4* "不变性和极小性" #:id "sec-5.3.1")
   (P "让我们从一种把扩张序列" (&-> $1pt (app $F $1pt) (app $F (app $F $1pt)) $..c)
      "内化到典范解之中的技术开始. 这将使我们能够在不 (明确地) 使用起定义作用的扩张序列的情况下"
      "做出关于" (FIX $F) "的证明.")
   ((Lemma #:id "e-5.3.1")
    "令" $F "是domain范畴" $D:bf "上的一个局部连续函子, 并令" (&: $i (&-> (app $F $A) $A))
    "是一个同构. 那么存在一个从" $A "到每个其他" (: $F "-代数") (&: $f (&-> (app $F $C) $C))
    "的最小同态" (h_ $C $A) ". 它等于由"
    (MB (&= (app (phi_ $C $A) $g) (Comp $f (app $F $g) (Inv $i))) ".")
    "定义的" (Fun $A $C) "上的泛函" (phi_ $C $A) "的最小不动点."
    (P "最小同态可以复合: 如果" (&: $j (&-> (app $F $B) $B)) "也是一个同构, 那么"
       (&= (h_ $C $A) (Comp (h_ $C $B) (h_ $B $A))) "."))
   ((proof)
    "泛函" (&= $phi (phi_ $C $A)) "显然是连续的, 因为" $F
    "是局部连续的, 并且复合是一个连续的运算. 由于我们全局地假定了最小元的存在, 函数空间"
    (Fun $A $C) "包含" (_ $c $bot) "作为最小元. 因此" (phi_ $C $A) "的最小不动点" (h_ $C $A)
    "作为链" (&sqsube (_ $c $bot) (app $phi (_ $c $bot)) $..c)
    "的上确界计算出来, 它是存在的. 我们通过归纳法证明它位于每个同态" $h "之下. 对于"
    (_ $c $bot) "这是显然的. 对于归纳步骤, 假设" (&sqsube $g $h) ". 我们计算: "
    (&sqsube (&= (app $phi $g) (Comp $f (app $F $g) (Inv $i)))
             (&= (Comp $f (app $F $h) (Inv $i)) $h))
    ". 由此得出" (&sqsube (&= (Fix $phi) (h_ $C $A)) $h) "成立. 另一方面, " $phi
    "的每个不动点都是同态: "
    (&= (Comp $h $i) (Comp (app $phi $h) $i) (Comp $f (app $F $h) (Inv $i) $i)
        (Comp $f (app $F $h)))
    "."
    (P "关于最小同态之复合的断言也可以通过归纳法证明. 但是利用最小不动点的不变性, 即"
       (Ref "e-2.1.21") ", 要更优雅一些. 考虑图"
       (square (Fun $B $C) (Fun $A $C) (Fun $B $C) (Fun $A $C)
               $H (phi_ $C $B) (phi_ $C $A) $H #:w 260 #:nw 80)
       "其中" $H "是把" (Comp $g (h_ $B $A)) "指派给" (&in $g (Fun $B $C))
       "的严格运算. 这个图交换, 因为"
       (&= (app (Comp $H (phi_ $C $B)) $g) (Comp $f (app $F $g) (Inv $j) (h_ $B $A))
           (: (Comp $f (app $F (Comp $g (h_ $B $A))) (Inv $i))
              (Txt "&nbsp;(因为" (h_ $B $A) "是一个同态)"))
           (app (phi_ $C $A) (app $H $g)))
       ". 于是" (Ref "e-2.1.21") "给出了所要的等式: "
       (&= (h_ $C $A) (Fix (phi_ $C $A)) (app $H (Fix (phi_ $C $B)))
           (Comp (Fix (phi_ $C $B)) (h_ $B $A)) (Comp (h_ $C $B) (h_ $B $A)))
       "."))
   (P "把这个引理中的第二个代数特化为" (&: $i (&-> (app $F $A) $A))
      "本身, 我们推出, 在局部连续函子的每个不动点上都存在一个最小自同态" (h_ $A $A)
      ". 由于恒等映射总是一个自同态, 最小自同态必定位于恒等映射之下并且是幂等的, "
      "即它是一个核算子, 特别地是严格的. 我们在下面会经常用到这一点.")
   ((Theorem #:id "e-5.3.2")
    "(不变性, 第1部分) 令" $F "是domain范畴" $D:bf "上的一个局部连续函子, 并令"
    (&: $i (&-> (app $F $A) $A)) "是一个同构. 那么下列条件等价:"
    (Ol (Li $A "同构于典范不动点" (FIX $F) ";")
        (Li (_ $id $A) "是" $A "的最小自同态;")
        (Li (&= (_ $id $A) (Fix (phi_ $A $A))) ", 其中"
            (&: (phi_ $A $A) (&-> (Fun $A $A) (Fun $A $A))) "由"
            (&= (app (phi_ $A $A) $g) (Comp $i (app $F $g) (Inv $i))) "定义;")
        (Li (_ $id $A) "是" $A "唯一的严格自同态.")))
   ((proof)
    "(" (&==> $1 $2) ") " (&= $D (FIX $F)) "上的最小自同态作为"
    (&: (phi_ $D $D) (&\|-> $g (Comp $fold (app $F $g) $unfold)))
    "的最小不动点计算出来. 对于" (app (^ $F $n) $1pt) "到" $D
    "中的嵌入采用通常的记号, 我们 (通过归纳法) 得到: " (&= (_ $c $bot) (Comp (e_ $0) (e*_ $0)))
    "以及"
    (&= (app (^ $phi $n) (_ $c $bot)) (app $phi (app (^ $phi (&- $n $1)) (_ $c $bot)))
        (app $phi (Comp (e_ (&- $n $1)) (e*_ (&- $n $1))))
        (Comp $fold (app $F (e_ (&- $n $1))) (app $F (e*_ (&- $n $1))) $unfold)
        (Comp (e_ $n) (e*_ $n)))
    ", 其中最后一个等式成立是因为" $fold "和" $unfold "是中介态射. " (Ref "e-3.3.8") "蕴涵诸"
    (app (^ $phi $n) (_ $c $bot)) "的上确界是恒等映射."
    (P "(2) 和 (3) 的等价性是" (Ref "e-5.3.1") "的一种重新表述.")
    (P "(" (&==> $3 $4) ") 假设" (&: $h (: $A (Sarr) $A)) "定义了代数"
       (&: $i (&-> (app $F $A) $A)) "的一个自同态. 我们把最小不动点的不变性质, 即"
       (Ref "e-2.1.21") ", 应用于图 (其中" $phi "现在代表" (phi_ $A $A) ")"
       (square (Fun $A $A) (Fun $A $A) (Fun $A $A) (Fun $A $A)
               $H $phi $phi $H #:w 260 #:nw 80)
       "其中" $H "把" (&in $g (Fun $A $A)) "映射为" (Comp $h $g)
       ". 这是一个严格运算, 因为" $h "被假定是严格的. 这个图交换: "
       (&= (app (Comp $H $phi) $g) (app $H (Comp $i (app $F $g) (Inv $i)))
           (Comp $h $i (app $F $g) (Inv $i)) (Comp $i (app $F $h) (app $F $g) (Inv $i))
           (app $phi (app $H $g)))
       ". 根据" (Ref "e-2.1.21") ", 我们有"
       (&= (_ $id $A) (Fix $phi) (app $H (Fix $phi)) (Comp $h (_ $id $A)) $h) ".")
    (P "(" (&==> $4 $1) ") 根据上一个引理, 我们在" $A "和" (FIX $F)
       "之间有同态. 它们复合起来分别得到" $A "上和" (FIX $F)
       "上的最小自同态, 我们知道它们是严格的. 但是这样它们就必定等于恒等映射, "
       "正如我们刚刚对" (FIX $F) "证明的以及对" $A "所假定的那样."))
   (P "如果在这个证明的最后三分之一中, 我们不假定" (_ $id $A) "是" $A
      "上唯一的严格自同态, 那么我们仍然得到" (FIX $F) "和" $A
      "之间的一个嵌入-投影对. 因此我们有:")
   ((Theorem #:id "e-5.3.3")
    "(极小性, 第1部分) 局部连续函子的典范不动点是每个其他不动点的子domain.")
   (P "因此我们证明了, 典范解在一种相关的意义上是" (Em "最小的")
      "不动点. 对于第一类例子而言, 这显然是一个很好的典范性结果. 出于教学上的原因, "
      "我们首先把注意力限制在了协变的情形, 但是正如我们将在" (Ref "sec-5.3.3") "中看到的, "
      "这一刻画对于混合变异的函子也成立.")
   (H4* "初始性和终性" #:id "sec-5.3.2")
   (P "通过对上一小节中的证明稍加改进, 我们就得到了所要的结果, 即典范不动点连同" $fold
      "是一个初始" (: $F "-代数") ". 调整之一是我们必须完全过渡到严格函数, 因为"
      (Ref "e-5.3.1") "并不保证严格同态的存在, 而我们只能对严格同态证明唯一性.")
   ((Theorem #:id "e-5.3.4")
    "(初始性) 令" (&: $F (&-> (Str $D:bf) (Str $D:bf)))
    "是带有严格函数的domain范畴上的一个局部连续函子. 那么" (&: $fold (&-> (app $F $D) $D))
    "是一个初始" (: $F "-代数") ", 其中" $D "是" (&cong $X (app $F $X)) "的典范解.")
   ((proof)
    "令" (&: $f (: (app $F $A) (Sarr) $A)) "是一个严格的" (: $F "-代数") ". 我们从"
    (Ref "e-5.3.1") "得到的同态" (&: $h (&-> $D $A))
    "是严格的, 只要考察它的定义就能看出这一点. 不存在其他的同态, 这一点的证明与"
    (Ref "e-5.3.2") "的证明中 (" (&==> $3 $4) ") 的部分一样. 现在应用" (Ref "e-2.1.21")
    "的相关的图是:"
    (square (Fun $D $D) (Fun $D $A) (Fun $D $D) (Fun $D $A)
            $H (phi_ $D $D) (phi_ $A $D) $H #:w 260 #:nw 80))
   (P "通过对偶化" (Ref "e-5.3.1") "以及" (Ref "e-5.3.2") "的证明中 (" (&==> $3 $4)
      ") 的部分, 我们就得到了终余代数定理. 它比初始性稍强一些, 因为它对所有的余代数都成立, "
      "而不仅仅是对严格的余代数.")
   ((Theorem #:id "e-5.3.5")
    "(终性) 令" (&: $F (&-> $D:bf $D:bf)) "是一个局部连续函子, 其典范不动点为"
    (&= $D (FIX $F)) ". 那么" (&: $unfold (&-> $D (app $F $D))) "是一个终余代数.")
   (H4* "混合变异" #:id "sec-5.3.3")
   (P "现在让我们来处理这样的情形: 给定的方程中, 变量" $X
      "在主体中既正向地出现又负向地出现, 就像我们的第一个例子" (&cong $X (Fun $X $X))
      "那样. 我们假设, 通过把负向出现与正向出现分开, 我们得到了一个二元函子, "
      "它在第一个变量上反变, 在第二个变量上协变. 读者会记得, 求解这样一个方程需要在第一个坐标上"
      "有点神奇地过渡到伴随. 我们现在来看看, 前两小节的结果在多大程度上可以推广到这种情形. "
      "注意, 对于混合变异函子而言, " (: $F "-代数") "或余代数的概念不再有意义, 因为没有同态. "
      "想法是过渡到映射的序对. " (Ref "e-5.3.1") "被替换为")
   ((Lemma #:id "e-5.3.6")
    "令" (&: $F (&-> (&c* (Op $D:bf) $D:bf) $D:bf)) "是一个混合变异的局部连续函子, 并令"
    (&: $i (&-> (appl $F $A $A) $A)) "和" (&: $j (&-> (appl $F $B $B) $B))
    "是同构. 那么存在一对最小的函数" (&: $h (&-> $A $B)) "和" (&: $k (&-> $B $A)) ", 使得"
    (Div #:attr* '((style "display: flex; justify-content: center; align-items: center; gap: 1em"))
         (square (appl $F $A $A) (appl $F $B $B) $A $B (appl $F $k $h) $i $j $h #:w 240 #:nw 70)
         (Span "和")
         (square (appl $F $B $B) (appl $F $A $A) $B $A (appl $F $h $k) $j $i $k #:w 240 #:nw 70))
    "交换."
    (P "两个这样的最小对的复合给出另一个最小对."))
   ((proof)
    "在" (&c* (Fun $A $B) (Fun $B $A)) "上由"
    (&= (appl $phi $f $g) (tu0 (Comp $j (appl $F $g $f) (Inv $i)) (Comp $i (appl $F $f $g) (Inv $j))))
    "定义一个Scott连续函数" $phi ", 并令" (tu0 $h $k) "是它的最小不动点. 两个图的交换性的证明与"
    (Ref "e-5.3.1") "的证明中一样."
    (P (B "补注: ") "关于函数的最小对之复合的断言对于常值底映射当然成立, "
       "而这一点通过对不动点计算的归纳被提升到极限."))
   (P "在这个引理中令" $A "和" $B "相等, 我们就得到一个满足"
      (&= (Comp $h $f) (Comp $f (appl $F $h $h))) "的最小自函数" $h
      ". 同样地, 它必定位于恒等映射之下. 让我们称这样的自函数为" (Em "混合自同态") ".")
   ((Theorem #:id "e-5.3.7")
    "(不变性, 第2部分) 令" (&: $F (&-> (&c* (Op $D:bf) $D:bf) $D:bf))
    "是一个混合变异的局部连续函子, 并令" (&: $i (&-> (appl $F $A $A) $A))
    "是一个同构. 那么下列条件等价:"
    (Ol (Li $A "同构于典范不动点" (FIX $F) ";")
        (Li (_ $id $A) "是" $A "的最小混合自同态;")
        (Li (&= (_ $id $A) (Fix (phi_ $A $A))) ", 其中"
            (&: (phi_ $A $A) (&-> (Fun $A $A) (Fun $A $A))) "由"
            (&= (app (phi_ $A $A) $g) (Comp $i (appl $F $g $g) (Inv $i))) "定义;")
        (Li (_ $id $A) "是" $A "唯一的严格混合自同态.")))
   ((proof)
    "这个证明当然与" (Ref "e-5.3.2") "的证明类似, 但是让我们详细写出混合变异出现的部分. "
    "回忆一下" (Ref "sec-5.2.2") "中定义" (&= $D (FIX $F)) "的扩张序列是什么样子的: "
    (: $1pt (Arr $e) (appl $F $1pt $1pt) (Arr (appl $F (Star $e) $e))
       (appl $F (appl $F $1pt $1pt) (appl $F $1pt $1pt)) $--> $..c)
    ". 如果" (&cm (e_ $0) (e_ $1) $..h) "是到" $D "中的余极限映射, 那么"
    (&cm (appl $F (e*_ $0) (e_ $0)) (appl $F (e*_ $1) (e_ $1)) $..h) "构成到"
    (appl $F $D $D) "中的余锥, 根据局部连续性, 它也是余极限的. " (Ref "e-5.2.2") "中的等式读作"
    (&= (appl $F (e*_ $n) (e_ $n)) (Comp $unfold (e_ (&+ $n $1)))) "以及"
    (&= (Star (appl $F (e*_ $n) (e_ $n))) (appl $F (e_ $n) (e*_ $n))
        (Comp (e*_ (&+ $n $1)) $fold))
    ". 我们证明最小混合自同态的第" $n "个近似等于" (Comp (e_ $n) (e*_ $n)) ". 对于"
    (&= $n $0) "我们得到" (&= (_ $c $bot) (Comp (e_ $0) (e*_ $0))) ", 而对于归纳步骤:"
    (MB (Calc (list (app (^ $phi (&+ $n $1)) (_ $c $bot)) (app $phi (app (^ $phi $n) (_ $c $bot))))
              (list #f (app $phi (Comp (e_ $n) (e*_ $n))))
              (list #f (Comp $fold (appl $F (Comp (e_ $n) (e*_ $n)) (Comp (e_ $n) (e*_ $n))) $unfold))
              (list #f (Comp $fold (appl $F (e*_ $n) (e_ $n)) (appl $F (e_ $n) (e*_ $n)) $unfold))
              (list #f (: (Comp (e_ (&+ $n $1)) (e*_ (&+ $n $1))) "."))))
    "(注意" $F "在第一个参数上的反变性是如何恰好以正确的方式调换" (e_ $n) "和" (e*_ $n) "的.)"
    (P "(" (&==> $3 $4) ") 应用" (Ref "e-2.1.21") "的图和以前一样, 但是"
       (&: $H (&-> (Fun $A $A) (Fun $A $A))) "现在把" (&: $g (&-> $A $A)) "映射为"
       (Comp $h $g $h) ".")
    (P "其余部分可以放心地留给读者."))
   ((Theorem #:id "e-5.3.8")
    "(极小性, 第2部分) 混合变异的局部连续函子的典范不动点是每个其他不动点的子domain.")
   (P "既然我们对混合变异已经有了一些经验, 如何处理初始性和终性就相当清楚了. "
      "诀窍是再一次过渡到 (严格) 函数的序对.")
   ((Theorem #:id "e-5.3.9")
    "(自由混合变异代数) 令" (&: $F (&-> (&c* (Op (Str $D:bf)) (Str $D:bf)) (Str $D:bf)))
    "是一个混合变异的局部连续函子, 并令" $D "是" (&cong $X (appl $F $X $X))
    "的典范解. 那么对于每一对严格连续函数" (&: $f (: $A (Sarr) (appl $F $B $A))) "和"
    (&: $g (: (appl $F $A $B) (Sarr) $B)) ", 都存在唯一的严格函数"
    (&: $h (: $A (Sarr) $D)) "和" (&: $k (: $D (Sarr) $B)) ", 使得"
    (Div #:attr* '((style "display: flex; justify-content: center; align-items: center; gap: 1em"))
         (CD 240 150
             `((a . ,(N 50 25 (appl $F $B $A) #:w 70)) (b . ,(N 190 25 (appl $F $D $D) #:w 70))
               (c . ,(N 50 125 $A #:w 70)) (d . ,(N 190 125 $D #:w 70)))
             (E 'a 'b (appl $F $k $h)) (E 'c 'a $f) (E 'd 'b $unfold #:side 1)
             (E 'c 'd $h))
         (Span "和")
         (CD 240 150
             `((a . ,(N 50 25 (appl $F $D $D) #:w 70)) (b . ,(N 190 25 (appl $F $A $B) #:w 70))
               (c . ,(N 50 125 $D #:w 70)) (d . ,(N 190 125 $B #:w 70)))
             (E 'a 'b (appl $F $h $k)) (E 'a 'c $fold #:side 1) (E 'b 'd $g)
             (E 'c 'd $k)))
    "交换.")
   (P "我们应该提到, 我们在这里具体地实行的从协变函子到混合变异函子的过渡, "
      "可以在一个抽象的范畴论层次上完成, 正如Peter Freyd在 [Fre91] 中所展示的那样. "
      "Freyd用作其唯一公理的domain论特征, 是对于" (Q "所有") "自函子 (" (Q "所有")
      "要在某种适当的富化意义上解释, 在我们的情形中解释为" (Q "所有局部连续的自函子")
      ") 初始代数和终余代数的存在与重合. Freyd的结果是迄今为止对公理化domain论最为惊人的贡献, "
      "关于公理化domain论, 见下面的" (Ref "sec-8.4") ".")
   (H3. "解的分析" #:id "sec-5.4")
   (P "我们在上一节中下了很大的功夫, 以证明我们的domain论解在各个方面都是典范的. "
      "除了这令人安心之外, 典范解的好处在于我们可以建立证明其性质的证明规则. 这就是本节的话题.")
   (H4* "项上的结构归纳" #:id "sec-5.4.1")
   (P "这种技术与泛代数相类似. 虽然人们无法控制具有某个签名的任意代数, "
      "但是对于初始代数或者说项代数, 我们感到相当自在. 在那里, 每个元素都由一个项描述, "
      "并且不做任何等同. 第一个性质相当容易地延续到我们的背景中. 对于" (Ref "sec-3.2") "的每个有限构造, "
      "我们都为所构造的domain的基元素引入了一个记号, 即元组" (tupa0 $d $e) ", 变体"
      (tu0 (&: $d $i)) ", 单元素常量" (&in $bot $1pt) ", 以及阶梯函数"
      (tu0 (: $d (Mo "&searr;") $e)) ". 由于我们的典范解是从" $1pt
      "出发构建为双极限的, 又由于双极限的每个基元素都已经在某个有限次迭代中出现 ("
      (Ref "e-3.3.11") "), 这些基元素可以用有限表达式来表示. 于是证明就可以建立在对这些项的长度的结构归纳之上.")
   (P "然而, 唯一性却很难做到, 而这要归咎于函数空间. 人们必须定义范式并证明转换规则. "
      "基于 [Abr91b] 的沿着这一思路的处理, 在" (Ref "sec-7.3") "中给出.")
   (H4* "可容许关系" #:id "sec-5.4.2")
   (P "这是结构归纳的一种更具domain论色彩的表述, 它基于某些关系. 这个主题最近被Andrew Pitts "
      "[Pit93b, Pit94] 以一种优雅的方式扩展和重新组织. 我们紧紧追随他的处理, "
      "但并不追求同样的一般性. 我们从可容许关系开始, 我们已经在" (Ref "sec-2") "中短暂地见过它们.")
   ((Definition #:id "e-5.4.1")
    "一个有底domain" $D "上的关系" (&sube $R (^ $D $n)) "被称为" (B "可容许的")
    ", 如果它包含常值为底的元组, 并且在" (: $omega "-链") "的上确界下封闭. 我们用"
    (RelSp $n $D) "表示" $D "上所有可容许的" $n "元关系构成的集合, 按包含关系排序. "
    "这一类的一元关系也被称为" (B "可容许谓词") ".")
   (P "这是为不动点定理 (" (Ref "e-2.1.19") ") 的应用量身定制的, 因此我们偏爱稍微宽泛一些的"
      (: $omega "-链") "概念, 而不是定向集. 如果给定一个严格连续函数" (&: $f (: $D (Sarr) $E))
      ", 那么我们可以用通常的方式把它逐点地应用于关系:"
      (MB (&= (app (Rel $f) $R)
              (setI (tupa0 (app $f $x_1) $..h (app $f $x_n)) (&in (tupa0 $x_1 $..h $x_n) $R)))
          "."))
   ((Proposition #:id "e-5.4.2")
    "对于dcpo " $D "和" $E ", 以及" $D "上的可容许" $n "元关系" $R "和" $E "上的可容许"
    $n "元关系" $S ", 集合" (setI $f (&sube (app (Rel $f) $R) $S)) "是" (SFun $D $E)
    "上的一个可容许谓词.")
   (P "我们还需要说明可容许关系可以如何被我们的局部连续函子变换. 这是一个定义的问题, "
      "因为有好几种 -- " "同样有用的 -- " "可能性.")
   ((Definition #:id "e-5.4.3")
    "令" (&: $F (&-> (&c* (Op (Str $D:bf)) (Str $D:bf)) (Str $D:bf)))
    "是带有严格函数的domain范畴上的一个混合变异的局部连续函子. " $F "的一个 ("
    $n "元) " (B "关系上的可容许作用") "由一个函数" (Rel $F) "给出, 它给每一对"
    (tupa0 $D $E) "指派一个从" (&c* (app $R:script $D) (app $R:script $E)) "到"
    (app $R:script (appl $F $D $E)) "的映射" (FRel (tupa0 $D $E))
    ". 这些映射必须如下与" (Str $D:bf) "中的严格态射相容: 如果"
    (&: $f (: $D_2 (Sarr) $D_1)) "并且" (&: $g (: $E_1 (Sarr) $E_2)) ", 又如果"
    (&in $R_1 (app $R:script $D_1)) "等等, 使得" (&sube (app (Rel $f) $R_2) $R_1) "并且"
    (&sube (app (Rel $g) $S_1) $S_2) ", 那么"
    (MB (&sube (app (Rel (appl $F $f $g)) (appl (FRel (tupa0 $D_1 $E_1)) $R_1 $S_1))
               (appl (FRel (tupa0 $D_2 $E_2)) $R_2 $S_2))
        "."))
   (P "(诚然, 这在记号上有点繁重. 但是在我们的具体例子中, 情况恰恰不是"
      (FRel (tupa0 $D $E)) "在" $R "和" $S "上的行为与把函子应用于被看作dcpo的" $R "和" $S
      "的结果相同 -- " "或者以简单的方式相关.)")
   (P "在这个定义中把" $f "和" $g "特化为恒等映射, 我们就得到:")
   ((Proposition #:id "e-5.4.4")
    "映射" (FRel (tupa0 $D $E)) "在第一个变量上是反序的, 在第二个变量上是单调的.")
   ((Theorem #:id "e-5.4.5")
    "令" (Str $D:bf) "是一个domain范畴, 并令" $F "是一个从"
    (&c* (Op (Str $D:bf)) (Str $D:bf)) "到" (Str $D:bf)
    "的混合变异的局部连续函子, 连同一个关系上的可容许作用. 把" (FIX $F) "简写为" $D
    ". 给定两个可容许关系" (&in (&cm $R $S) (RelSp $n $D)) ", 使得"
    (MB (split8 (&sube (app (Rel $unfold) $R) (appl (Rel $F) $S $R))
                (Txt "并且")
                (&sube (app (Rel $fold) (appl (Rel $F) $R $S)) $S)))
    "那么" (&sube $R $S) "成立.")
   ((proof)
    "我们从不变性定理知道, " $D "上的恒等映射是" $phi "的最小不动点, 其中"
    (&= (app $phi $g) (Comp $fold (appl $F $g $g) $unfold)) ". 令"
    (&= $P (setI (&in $f (SFun $D $D)) (&sube (app (Rel $f) $R) $S)))
    ", 我们知道它是一个可容许谓词. 我们想要" $D "上的恒等映射属于" $P
    ", 为此只需证明" $phi "把" $P "映射到它自身之中. 因此假设" (&in $g $P) ":"
    (MB (Tab #:attr* '((columnspacing "0.3em 0.3em 2em")) "right center left left"
             (list (app (Rel (app $phi $g)) $R) $=
                   (app (Comp (Rel $fold) (Rel (appl $F $g $g)) (Rel $unfold)) $R) (Txt "根据定义"))
             (list "" $sube (app (Comp (Rel $fold) (Rel (appl $F $g $g))) (appl (Rel $F) $S $R)) (Txt "根据假设"))
             (list "" $sube (app (Rel $fold) (appl (Rel $F) $R $S)) (Txt "因为" (&in $g $P)))
             (list "" $sube $S (Txt "根据假设"))))
    "事实上, " (app $phi $g) "再次属于" $P ".")
   (P "为了理解这个定理的力量, 我们将在下面几小节中研究两个特定的作用. 它们也取自 [Pit93b].")
   (H4* "利用可容许关系的归纳" #:id "sec-5.4.3")
   ((Definition #:id "e-5.4.6")
    "令" $F "是与前面一样的混合变异函子. 我们称一个 (" $n "元) 关系上的可容许作用是"
    (B "逻辑的") ", 如果对于所有的对象" $D "和" $E ", 以及" (&in $R (RelSp $n $D))
    ", 我们都有" (&= (appl (FRel (tupa0 $D $E)) $R (^ $E $n)) (^ (appl $F $D $E) $n)) ".")
   (P "在" (Ref "e-5.4.5") "中把" $R "特化为整个" $D ", 并去掉假设"
      (&sube (app (Rel $unfold) $R) (appl (Rel $F) $S $R))
      " (对于逻辑作用而言, 这个假设对于" $R "的这种选择总是满足的), 我们得到:")
   ((Theorem #:id "e-5.4.7")
    "(归纳) 令" (Str $D:bf) "是一个domain范畴, 并令"
    (&: $F (&-> (&c* (Op (Str $D:bf)) (Str $D:bf)) (Str $D:bf)))
    "是一个混合变异的局部连续函子, 连同一个可容许谓词上的逻辑作用. 令" $D "是" $F
    "的典范不动点. 如果" (&in $S (RelSp $1 $D)) "是一个可容许谓词, 使得"
    (&in $x (appl (Rel $F) $D $S)) "蕴涵" (&in (app $fold $x) $S) ", 那么" $S "必定等于" $D ".")
   (P "读者应该花些时间, 在其中认出项代数上的结构归纳原理.")
   (P "我们为由" (Ref "sec-3.2") "的构造子构建起来的函子展示一个可容许谓词上的特定逻辑作用. 如果"
      (&cm $R $S) "是有底domain " $D "和" $E "上的可容许谓词, 那么我们令"
      (MB (Tab "right center left"
               (list (_ $R $bot) $= (: (&sube (&union (app $upf $R) (en0 $bot)) (_ $D $bot)) ","))
               (list (&c* $R $S) $= (: (setI (&in (tupa0 $x $y) (&c* $D $E)) (&cm (&in $x $R) (&in $y $S))) ","))
               (list (Fun $R $S) $= (: (setI (&in $f (Fun $D $E)) (&sube (app $f $R) $S)) ","))
               (list (&oplus $R $S) $= (: (&sube (&union (app $inl $R) (app $inr $S)) (&oplus $D $E)) ","))))
      "对于" $otimes:op "和" (SFun $d* $d*) "也类似. (这并不完全符合我们的记号约定. 例如, "
      (Fun $R $S) "的正确表达式是" (appl (_^ (Fun $d* $d*) (tupa0 $D $E) $rel) $R $S)
      ".) 函数空间算子的作用的定义应该能说明我们为什么为它选择了" (Q "逻辑的") "这个形容词.")
   (P "通过复合基本构造子, 我们得到更复杂的函子. 作用也以直接的方式复合: 如果" $F ", "
      $G_1 "和" $G_2 "是domain范畴上的混合变异函子, 那么我们可以定义一个混合变异复合"
      (&= $H (Comp $F (tupa0 $G_1 $G_2))) ", 在对象上令"
      (&= (appl $H $X $Y) (appl $F (appl $G_1 $Y $X) (appl $G_2 $X $Y)))
      ", 对于态射也类似. 给定" $F ", " $G_1 "和" $G_2 "各自的可容许作用, 我们可以令"
      (&= (appl (Rel $H) $R $S) (appl (Rel $F) (appl (_^ $G $1 $rel) $S $R) (appl (_^ $G $2 $rel) $R $S)))
      ", 从而为" $H "定义一个作用. 证明如果所有组成部分都是逻辑的, 那么这个作用也是逻辑的, "
      "是一个容易的练习.")
   (H4* "利用可容许关系的余归纳" #:id "sec-5.4.4")
   (P "在这一小节中, 我们处理domain上的另一个典范关系, 即序关系. "
      "我们再次要求, 如果把它放在协变的位置上, 它是占主导的.")
   ((Definition #:id "e-5.4.8")
    "令" $F "是一个混合变异函子. 我们称一个二元关系上的可容许作用是" (B "外延的")
    ", 如果对于所有的对象" $D "和" $E ", 以及" (&in $R (RelSp $n $D)) ", 我们都有"
    (&= (appl (FRel (tupa0 $D $E)) $R (_ $sqsube:id $E)) (_ $sqsube:id (appl $F $D $E))) ".")
   ((Theorem #:id "e-5.4.9")
    "(余归纳) 令" (Str $D:bf) "是一个domain范畴, 并令"
    (&: $F (&-> (&c* (Op (Str $D:bf)) (Str $D:bf)) (Str $D:bf)))
    "是一个混合变异的局部连续函子, 连同一个二元关系上的外延作用. 令" $D "是" $F
    "的典范不动点. 如果" (&in $R (RelSp $2 $D)) "是一个可容许关系, 使得对于所有的"
    (&in (tupa0 $x $y) $R) ", 我们都有"
    (&in (tupa0 (app $unfold $x) (app $unfold $y)) (appl (Rel $F) (_ $sqsube:id $D) $R))
    ", 那么" $R "包含于" (_ $sqsube:id $D) ".")
   (P "如果我们把满足这个定理之假设的" $D "上的可容许二元关系" $R "称为一个" (Em "模拟")
      ", 那么我们可以相当简洁地表述:")
   ((Corollary #:id "e-5.4.10")
    "混合变异的局部连续函子的典范不动点的两个元素处于序关系之中, 当且仅当它们由一个模拟相关联.")
   (P "我们仍然必须证明外延作用是存在的. 我们像上一小节那样进行, 首先为原始的构造子给出外延作用, "
      "然后依赖于它们可以复合这一事实. 因此令" (&cm $R $S) "分别是" $D "和" $E
      "上的可容许二元关系. 我们令:"
      (MB (Tab "right center left"
               (list (_ $R $bot) $= (setI (&in (tupa0 $x $y) (^ $D $2))
                                          (Txt (&= $x $bot) "或者" (&in (tupa0 $x $y) $R))))
               (list (&c* $R $S) $= (: $lc0 (&in (tupa0 (tupa0 $x $y) (tupa0 $x^ $y^))
                                                 (^ (@ (&c* $D $E)) $2)) $\|))
               (list "" "" (Ind 2 (Txt (&in (tupa0 $x $x^) $R) "并且" (&in (tupa0 $y $y^) $S)) $rc0))
               (list (Fun $R $S) $= (setI (&in (tupa0 $f $g) (^ (Fun $D $E) $2))
                                          (: $forall (&in $x $D) $. (&in (tupa0 (app $f $x) (app $g $x)) $S))))
               (list (&oplus $R $S) $= (: $lc0 (&in (tupa0 $x $y) (^ (@ (&oplus $D $E)) $2)) $\|
                                          (Txt (&= $x $bot) "或者")))
               (list "" "" (Ind 2 (Txt "(" (&cm (&= $x (app $inl $x^)) (&= $y (app $inl $y^)))
                                       "并且" (&in (tupa0 $x^ $y^) $R) ") 或者")))
               (list "" "" (Ind 2 (Txt "(" (&cm (&= $x (app $inr $x^)) (&= $y (app $inr $y^)))
                                       "并且" (&in (tupa0 $x^ $y^) $S) ")") $rc0))))
      "对于" $otimes:op "和" (SFun $d* $d*) "也类似. 我们称这一族作用为" (Q "外延的")
      ", 因为在函数空间的情形中, 其定义与函数上的外延序相同.")
   ((Exercise #:id "e-5.4.11")
    (Ol (Li "找出刻画" (Ref "fig-2") "中自然数的三个版本的递归domain方程.")
        (Li "[Ern85] 找出一个例子, 说明理想完备化函子不是局部连续的. 刻画"
            (&cong $X (app $Idl (tu0 $X $sqsube:id))) "的解.")
        (Li "[DHR71] 证明只有单点偏序集满足" (&cong $P (MFun $P $P)) ".")
        (Li "在dcpo的情形中验证Bekič规则. 也就是说, 令" (&cm $D $E) "是有底的dcpo, 并令"
            (&: $f (&-> (&c* $D $E) $D)) "和" (&: $g (&-> (&c* $D $E) $E))
            "是连续函数. 我们可以通过取联立不动点" (&= (tu0 $a $b) (Fix (tupa0 $f $g)))
            "来直接求解方程"
            (MB (split8 (&= $x (appl $f $x $y)) (&= $y (appl $g $x $y))))
            "或者, 我们可以通过定义"
            (MB (split8 (&= (app $h $y) (Fix (: $lambda $x $. (appl $f $x $y))))
                        (&= (app $k $y) (appl $g (app $h $y) $y))))
            "并令"
            (MB (split8 (&= $d (Fix $k)) (&= $c (app $h $d))))
            "来一次求解一个变量. 利用不动点归纳验证" (&= (tu0 $a $b) (tu0 $c $d)) "成立.")
        (Li "找出一个例子, 说明初始性定理 (" (Ref "e-5.3.4") ") 对于非严格的代数可能不成立.")
        (Li "为什么" (Ref "e-5.3.5") "对于任意的 (非严格的) 余代数成立?")
        (Li "集合范畴上的函子" (&\|-> $X (&cupdot $1pt $X))
            "的初始代数和终余代数是什么? 证明它们作为代数不同构.")
        (Li "(G. Plotkin) 令" $F "是把" $X "映射为" (_ (Fun $X $X) $bot) "的函子, 并令" $D
            "是它的典范不动点. 这给出了 (惰性) " $lambda "演算的一个模型 (见 [Bar84, Abr90c, AO93]). "
            "证明在这个模型中" $Yc "组合子的指称是最小不动点函数" $fix ". 按如下步骤进行:"
            (Ol #:attr* '((type "a"))
                (Li "通过" (&= (&d* $x $y) (ap (app $unfold $x) (@ $y))) "在" $D "上定义一个乘法.")
                (Li (ap $Yc $f) "的解释" (_ $y $f) "是" (&d* (_ $omega $f) (_ $omega $f)) ", 其中"
                    (&= (_ $omega $f) (app $fold (@ (&\|-> $x (app $f (&d* $x $x))))))
                    ". 验证这是" $f "的一个不动点. 由此得出" (&sqsube (Fix $f) (_ $y $f)) "成立.")
                (Li "通过"
                    (MB (&= $E (setI $e (Txt (&sqsube $e (_ $id $D)) "并且"
                                             (&sqsube (&d* (app $e (_ $omega $f)) (_ $omega $f)) (Fix $f)))))
                        ".")
                    "定义" (_ (Fun $D $D) $bot) "的一个子集" $E ".")
                (Li "利用" (Ref "e-5.3.7") "证明" (&in (_ $id $D) $E) ". 于是"
                    (&sqsube (_ $y $f) (Fix $f)) "也成立.")))
        (Li "给定一个四元函子的关系上的作用, 该函子在前两个变量上反变, 在后两个变量上协变, "
            "为函子" (&\|-> (tu0 $D $E) (FIX (appl $F $D $d* $E $d*)))
            "定义一个作用. 证明如果原来的作用是逻辑的 (外延的), 那么所得到的作用也是逻辑的 (外延的).")))
   ))
