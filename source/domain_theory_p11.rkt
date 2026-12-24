#lang racket
(provide domain_theory_p11)
(require SMathML "domain_theory_defs.rkt")
(define $prec:id (Mi "&prec;"))
(define $fun (Sf "fun"))
(define $prod (Sf "prod"))
(define $rharu (Mo "&rharu;"))
(define (PFun D E) (bra0 (: D $rharu E)))
(define $blank (Mi "_"))
(define $dunion (Mo "&#8845;"))
(define $lolli (Mo "&multimap;"))
(define (Arr lab) (Mover $--> lab))
(define $bot! (: $bot $!))
(define $C:cat (Cat "C"))
(define $C_bot (_ $C:cat $bot))
(define $C_bot! (_ $C:cat $bot!))
(define $C_part (_ $C:cat $part))
(define $N_bot (_ $NN $bot))
(define $sqsube_s (_ $sqsube (Mi "s")))
(define (&sqsube_s a b) (: a $sqsube_s b))
(define domain_theory_p11
  (list
   (H2. "进一步的方向" #:id "sec-8")
   (P "我们对domain论的覆盖绝不是全面的. 在诞生二十五年之后, 这个领域依然极其活跃而富有生机. "
      "在本章中, 我们将尝试给出一幅地图, 标出这一学科中我们没有覆盖的部分.")
   (H3. (Q "经典domain论") "中的更多话题" #:id "sec-8.1")
   (P "我们提一下读者很可能会在其他文献中遇到的四个话题.")
   (H4* "能行给定的domain" #:id "sec-8.1.1")
   (P "正如我们在引论中提到的, domain论意义上的连续性为显式的可计算性考虑提供了一种定性的替代. "
      "为了严格地评价这一说法, 我们应当给出domain论的一个能行版本, 并检查domain上的关键构造, "
      "例如积, 函数空间, 最小不动点以及递归domain方程的解, 都能" (Q "提升")
      "到这个能行的背景之中. 为此, 抽象基的使用就变得相当关键; 我们说 (在这个简略的概述中稍作简化) "
      "一个" (: $omega "-连续") "domain是" (Em "能行给定的") ", 如果它有一个抽象基"
      (tu0 $B $prec:id) ", 其编号为" (&= $B (_ (en0 $b_n) (&in $n $omega)))
      ", 并且使得" $prec:id "在指标上是递归的. 类似地, 能行给定的domain之间的一个连续函数"
      (&: $f (&-> $D $E)) "是能行的, 如果相应的近似映射是递归可枚举的. 关于沿着这些思路发展的能行domain论, "
      "我们推荐 [Smy77, Kan79, WD80] 以及本手册中关于能行结构的那一章.")
   (P "也有一些更为精致的方法, 它们的目标是通过在一个基于递归可实现性的构造性集合论论域中工作, "
      "使得能行性成为" (Q "内在的") " [McC84, Ros86, Pho91]. 我们将在" (Ref "sec-8.5")
      "中回到这一想法.")
   (H4* "泛domain" #:id "sec-8.1.2")
   (P "令" $C:cat "是一个domain的笛卡尔闭范畴, 而" $U "是" $C:cat "中的一个domain. 我们说" $U
      "对于" $C:cat "是" (Em "泛的") ", 如果对于" $C:cat "中的每个" $D ", 都有一个嵌入"
      (&: $e (&-> $D $U)) ". 因此, 泛性意味着我们实际上可以用单独一个domain" $U "来替代范畴"
      $C:cat ". 更确切地说, 我们可以把domain" $D "看作由幂等元" (&= $e_D (&compose $e $p))
      "来表示, 其中" $p "是对应于" $e "的投影. 由于" (&: $e_D (&-> $U $U)) ", 并且" (Fun $U $U)
      "也在" $C:cat "中, 因而可以嵌入" $U ", 我们最终可以把" $D "等同于一个" (Em "元素")
      (&in $u_D $U) ", 我们可以把它看作" $D "的一个" (Q "编码") ". 此外, 诸如积和函数空间这样的构造"
      "诱导了作用于这些编码之上的连续函数"
      (MB (&: (&cm $fun $prod) (&--> (^ $U $2) $U)))
      "使得例如"
      (MB (&= (appl $fun $u_D $u_E) (_ $u (Fun $D $E))) ".")
      "以这种方式, 我们在" (Ref "sec-5") "中作为求解递归domain方程之基础而发展起来的domain论的"
      "整个函子层次都可以被消除, 并且我们可以通过寻找" $U "上的连续函数的不动点, 在"
      (Em "编码相等的意义下") "求解domain方程.")
   (P "这一方法由Scott在 [Sco76] 中引入, 并为第一本关于指称语义的教科书 [Sto77] 所沿用. "
      "然而必须说, 就应用而言, 泛domain几乎已经被弃之不用了. 主要原因大概是, 从" $D "到" $u_D
      "的过渡中涉及的编码令人困惑而缺乏吸引力; 而基于信息系统的, 简化domain方程处理的更有吸引力的方式"
      "已经被找到了 (见" (Ref "sec-8.1.4") "). 不过, 最近有两个值得关注的进展. 首先, Gunter和Jung"
      "以及Droste和Göbel发展了一种利用模型论工具来构造泛domain的一般方法, 并用它为许多范畴构造了泛domain, "
      "也在某些情况下证明了它们的不存在性 [GJ88, DG90, DG91, DG93].")
   (P "其次, 有一个应用, 在其中泛domain确实扮演着重要的角色: 为带有一个所有类型之类型的类型论提供模型. "
      "同样, 最初的想法可以追溯到 [Sco76]. 我们说一个泛domain" $U "容许一个泛类型, 如果由" $C:cat
      "中的" $D "的所有" $u_D "构成的子domain" $V "本身是" $C:cat "中的一个domain" " -- "
      "因而容许一个表示" (&in $u_V $U) ". 我们可以把" $u_V "看作所有类型之类型的编码. 在 [Sco76] 中, "
      "Scott研究了把幂集" (app $PPP $omega) "作为两个范畴的泛domain: " (: $omega "-连续")
      "格的范畴 (其中domain被看作由" (app $PPP $omega) "上的幂等元来表示), 以及"
      (: $omega "-代数") "格的范畴 (其中domain由闭包来表示). Ershov [Ers75] 以及Hosono和Sato [HS77] "
      "独立地证明了" (app $PPP $omega) "对于前一个范畴不容许一个全域; Hancock和Martin-Löf证明了"
      "它对于后一个范畴容许 (报告于 [Sco76]). 关于利用泛domain为所有类型之类型建模的最近例子, "
      "见 [Tay87, Coq89, Ber91].")
   (H4* "多态的domain论语义" #:id "sec-8.1.3")
   (P "我们已经看到, 在为诸如"
      (MB (&cong $D (Fun $D $D)) ".")
      "这样的domain方程寻找解时, domain论利用连续性来规避基数问题. "
      "一个近得多的进展同样令人印象深刻地利用连续性, 为非直谓多态给出了一个有穷性的语义, "
      "例如在二阶" $lambda "演算 (Girard的" (Q "System F") ") 中 [Gir86, CGW87, Coq89]. "
      "这一语义本质地使用了domain论的函子方面. 也有基于domain上的理想 [MPS86] "
      "和部分等价关系 [AP90] 的隐式多态语义. 关于全面的覆盖和参考文献, "
      "我们推荐本手册这一卷中关于类型语义的那一章.")
   (H4* "信息系统" #:id "sec-8.1.4")
   (P "Scott在 [Sco82] 中为有界完备的" (: $omega "-代数") "dcpo (" (Q "Scott domain")
      ") 引入了信息系统. 粗略地说, 其想法是像" (Ref "e-2.2.28") "和" (Ref "e-2.2.29")
      "那样, 用一个由抽象基和近似映射构成的范畴来表示一个domain范畴. 然后人们可以像"
      (Ref "e-3.2.4") "和" (Ref "e-4.2.4") "那样, 以基的方式来定义domain上的构造. "
      "这就像上面的" (Ref "sec-8.1.1") "那样, 为能行domain论提供了一个自然的背景. "
      "此外, 双极限由信息系统的并给出, 并且domain方程可以在相等的意义下求解, 这与"
      (Ref "sec-7.3.5") "非常相似. 更一般地, 信息系统对应于只呈现" (Ref "sec-7.3")
      "中domain前位格的余素元. 各种domain范畴的信息系统表示可以在 [Win88, Zha91, Cur93] 中找到. "
      "适用于一大类拓扑结构和度量结构的信息系统一般理论可以在 [ES93] 中找到.")
   (H3. "稳定性和顺序性" #:id "sec-8.2")
   (P "回忆" (Ref "e-2.2.11") "中给出的" $epsilon "-" $delta "风格的连续性定义: 给定"
      (&in $e (_ $C (app $f $x))) ", 它提供了满足" (&sqsube (app $f $d) $e) "的"
      (&in $d $B_x) ". 然而, 从" $e "出发, " $d "并没有一个" (Em "典范的")
      "选择. 在序论的背景下, 自然要问是否存在一个" (Em "最小的") "这样的" $d
      ". 这就引出了" (Em "稳定性模") "的想法: " (appl $M $f $x $e) ", 其中"
      (&sqsupe (app $f $x) $e) ", 是最小的这样的" $d ", 如果它存在的话. 我们说一个连续函数是"
      (Em "稳定的") ", 如果这个模总是存在, 并且在这样的函数上定义" (Em "稳定序") "为"
      (MB (&<=> (&sqsube_s $f $g)
                (: (&conj (&sqsube $f $g) (: $forall (&cm $x $e) $.))
                   (&in $e (_ $C (app $f $x))) $.
                   (&= (appl $M $f $x $e) (appl $M $g $x $e))))
          ".")
      "我们可以把模看作是指定了为使函数" $f "在输出上产生给定的信息" $y
      ", 给定的输入" $x "实际所需的最少信息; 稳定序通过把这一内涵性的信息考虑进来, 加细了通常的逐点序.")
   (P "原来, 在" (Ref "sec-4.1") "中 (为了完全不同的目的!) 引入的类格domain的背景下, "
      "这些定义等价于一些优雅的代数概念. 令" (&cm $D $E) "是" (Cat "L") "中的domain. 那么一个连续函数"
      (&: $f (&-> $D $E)) "是稳定的当且仅当它保持有界的非空下确界 (它们在" (Cat "L")
      "中总是存在; 参见" (Ref "e-4.1.2") "), 并且" (&sqsube_s $f $g) "当且仅当对于所有的"
      (&sqsube $x $y) "有" (&= (app $f $x) (&sqcap (app $f $y) (app $g $x)))
      ". 这是广泛发展" (Q "稳定domain论") "的第一步, 在其中, 稳定序下的稳定函数取代了连续函数在标准domain论中"
      "所占据的位置. 稳定domain论由Berry引入 [Ber78, Ber79]. 一些较新的参考文献是 [Gir86, CGW87, Tay90, Ehr93].")
   (P "Berry引入稳定函数的动机实际上是试图捕捉高阶类型上可顺序计算的函数这一概念. "
      "关于具体domain上的顺序函数理论, 我们推荐 [KP93, Cur93].")
   (H3. "domain论的重新表述" #:id "sec-8.3")
   (P "在我们发展domain论的过程中, 有好几处 (例如见" (Ref "sec-3.2")
      ") 我们都提到, 需要在某个domain范畴的不同版本" (&cm $C:cat $C_bot $C_bot!)
      "之间切换, 这取决于是否要求有底元素, 以及如果要求的话, 是否要求函数保持它们. "
      "在某种意义上, " $C:cat "和" $C_bot! "是数学上自然的范畴, 因为态射所必须保持的东西"
      "与对象所要求具有的结构相匹配; 而" $C_bot "是语义上偏爱的范畴, 因为自同态"
      (&: $f (&-> $D $D)) "在" $C:cat "中根本不必有不动点, 而" $C_bot! "中的最小不动点必然是平凡的.")
   (P "所有这些都表明, 为了与应用建立真正令人满意的联系, 数学框架中还缺少某种东西. "
      "我们将描述为弥补这一缺陷而做出的若干尝试. 尽管至今还没有出现决定性的解决方案, "
      "这些提议已经为domain论及其应用贡献了重要的洞见.")
   (H4* "前domain和部分函数" #:id "sec-8.3.1")
   (P "第一个提议来自Gordon Plotkin [Plo85]. 其想法是使用" $C:cat "的" (Em "对象") " ("
      (Q "前domain") ", 即不要求有底元素的domain), 但是把态射的概念改为" (Em "部分连续函数")
      ": 这里我们说一个部分函数" (&: $f (: $D $rharu $E)) "是连续的, 如果它的定义域是" $D
      "的一个Scott开子集, 并且它在这个子集上的限制是一个 (全) 连续函数. 所得的范畴记作" $C_part
      ". 这种向部分连续函数的转换带来了我们在domain范畴中所能期待的类型结构的改变: "
      "它们应该是" (Em "部分") "笛卡尔闭范畴, 其定义例如见 [RR88, Ros86].")
   (P "这一方法的一个优点是, 它使得domain论的用法更接近于递归论的用法. 例如, "
      "自然数上的 (严格) 部分连续泛函的层级将由"
      (MB (&cm $NN (PFun $NN $NN) (PFun (PFun $NN $NN) $NN) $..h))
      "给出, 而不是"
      (MB (: (&cm $N_bot (SFun $N_bot $N_bot) (SFun (SFun $N_bot $N_bot) $N_bot) $..h) "."))
      "这种对底元素的回避也导致了积类型和和类型更为简单的呈现. 例如, 只有一种和的概念, 即无交并"
      (: $D $dunion $E) ", 它确实是" $C_part "中的余积.")
   (P "重要的一点是, 带有传值参数传递机制的函数的操作行为与部分函数类型" (PFun $blank $blank)
      "之间有一个很好的对应. 例如, " (PFun $blank $blank) "与Standard ML中的函数类型构造子 [MT91, MTH90] "
      "之间就很契合.")
   (P "与这些优点相抵的是, 我们要处理部分定义的表达式和部分笛卡尔闭性所带来的复杂性; "
      "此外, 不动点的处理也不那么直接. 并不是任意的部分连续函数" (&: $f (: $D $rharu $D))
      "都有一个良定义的最小不动点. 然而, 如果" $D "本身是一个部分函数类型, 例如"
      (&= $D (PFun $E $E)) ", 那么" $f "确实有一个良定义的最小不动点. "
      "这与传值编程语言的计算直觉相符, 但在数学上就不那么令人愉快了.")
   (P "最后提一句, 注意事实上" $C_part "等价于" $C_bot! "! 因此, 在某种意义上, 这一方法并没有带来任何新东西. "
      "然而, 这里有一个明显的概念上的差别, 并且" $C_part "更适合于构造性证明和范畴公理化 [Ros86].")
   (H4* "计算单子" #:id "sec-8.3.2")
   (P "计算单子是由Eugenio Moggi提出的, 作为指称语义的一种一般的结构化机制 [Mog91]. "
      "笛卡尔范畴" $C:cat "上的一个计算单子是一个单子" (tu0 $T $eta $mu) "连同一个"
      (Q "张量强度") ", 即一个自然变换"
      (MB (&: (_ $t (&cm $A $B)) (&-> (&c* $A (ap $T $B)) (app $T (&c* $A $B)))))
      "它满足某些等式公理. 强度的意义在于, 单子可以沿着" (Ref "e-6.1.8")
      "之后提到的思路被内化. 现在令" $C:cat "是一个由 (前) domain和全连续函数构成的范畴. Moggi的提议是区分"
      (Em "值") "和 (" (Em "计算") "的指称). " $A "的一个元素是一个值, " (ap $T $A)
      "的一个元素是一个计算. 一个 (传值) 过程将指称一个态射" (&-> $A (ap $T $B))
      ", 它接受一个类型为" $A "的输入值, 并产生一个" $B "上的计算. 这样的态射的复合通过Kleisli扩张进行: 如果"
      (&: $f (&-> $A (ap $T $B))) ", " (&: $g (&-> $B (ap $T $C))) ", 那么复合定义为"
      (MB (: $A (Arr $f) (ap $T $B) (Arr (ap $T $g)) (ap* $T $T $C) (Arr $mu_C) (ap $T $C)) ",")
      "恒等态射由单位" (&: $eta_A (&-> $A (ap $T $A))) "给出.")
   (P "特别地, 部分性可以用" (Em "提升") "单子以这种方式来捕捉, 关于它见" (Ref "sec-3.2.5")
      ". 注意这个特定的例子实际上只是呈现上一小节中范畴" $C_part
      "的另一种方式; 存在一个自然同构"
      (MB (&cong (Fun $D (_ $E $bot)) (PFun $D $E)) ".")
      "单子方法的价值在于它的一般性, 以及它在值与计算之间引入的类型区分. 为了说明第一点, 注意"
      (Ref "sec-6.2") "中给出的各种幂domain构造都自然地具有强单子的结构, 其单子单位和乘法由单元素集运算"
      "和大并运算的适当版本给出. {译注: 原文此处写作" (Q "Section 7.2")
      ", 但幂domain构造是在" (Ref "sec-6.2") "中给出的, 应为笔误.} 对于第二点, 我们推荐Crole和Pitts给出的, "
      "以不动点对象的方式对一般递归的优雅公理化 [CP92], 它大量地使用了单子方法. "
      "这一工作实际上属于公理化domain论, 我们将在下面的" (Ref "sec-8.4") "中回到它.")
   (H4* "线性类型" #:id "sec-8.3.3")
   (P "Gordon Plotkin的另一个提议是使用线性类型 (在线性逻辑 [Gir87] 的意义下) 作为domain论的元语言 [Plo93]. "
      "这基于如下的观察. 考虑由有底元素的domain和严格连续函数构成的范畴" $C_bot!
      ". 这个范畴有积和余积, 分别由笛卡尔积和合并和给出. 它还有一个由压缩积和严格函数空间给出的"
      "幺半闭结构, 如" (Ref "sec-3.2.4") "中所述. 现在, 提升凭借" (Ref "sec-3.2.5")
      "中提到的伴随是" $C:cat "上的一个单子, 对偶地, 它是" $C_bot! "上的一个" (Em "余单子")
      "; 而这个余单子的余Kleisli范畴就是" $C_bot ".")
   (P "事实上, 线性逻辑与domain论之间有着更广泛的联系. 线性逻辑的一个关键想法是函数空间的线性分解:"
      (MB (&cong (Fun $A $B) (bra0 (: (: $! $A) $lolli $B))) ".")
      "正如我们已经看到的, domain论的基本原则之一是寻找domain的笛卡尔闭范畴, "
      "作为计算语义的方便论域. 线性逻辑引导我们去寻找这些笛卡尔闭结构的线性分解. 例如, "
      "由完备格和连续映射构成的笛卡尔闭范畴, 通过由完备格和sup-格同态 -- "
      "即保持" (Em "所有") "并的映射 -- " "构成的范畴, 有一个线性分解, 其中"
      (&= (: $! $L) (app (^ (Sf "P") $H) $L)) ", 即" $L "的Hoare幂domain. "
      "还有许多其他的例子 [Hoo92, Ehr93, Hut94].")
   (H3. "公理化domain论" #:id "sec-8.4")
   (P "我们以这样一些要求开始了对domain论的讲述: 解释某些形式的递归定义, "
      "以及抽象出可计算部分函数的一些关键结构特征. 然后我们引入了一些相当特定的收敛和近似结构. "
      "对所得理论的详细阐述表明, 这些结构确实" (Em "管用") "; 它们满足了我们开始时提出的要求. "
      "仍然存在的问题是, 另一类结构是否也能同样好甚至更好地服务于这一目的. "
      "为了回答这个问题, 我们应当尝试公理化一个domain范畴的那些使之适合充当计算语义论域的关键特征. "
      "可以期望这样一种练习带来如下的好处:")
   (Ul (Li "通过更清楚地揭示本质的结构是什么, 它应该能带来改进的元语言和逻辑, "
           "即Scott的可计算函数逻辑 [Sco93] 的一种加细.")
       (Li "拥有一个清晰的公理化可能会带来不同模型的发现, 这些模型也许对某些目的更为方便, "
           "或者会提示新的应用. 另一方面, 它也可能带来一个表示定理, 大意是说, 我们对于"
           (Q "domain范畴") "的公理的每个模型事实上都可以嵌入到我们在本章中一直研究的某个具体范畴之中."))
   (P "到目前为止, 这一纲领只取得了有限的进展. 可以相对廉价地迈出的一步, 是从具体的domain范畴推广到"
      "在" (Cat "DCPO") "的某个适当子范畴上充实的范畴. domain论的大部分力量都可以直接转移到这一更一般的背景之中 "
      "[SP82, Fre92]. 此外, 这种额外的一般性并非虚假的. 计算语义的一个最近的发展是朝着传统指称范式的一种加细, "
      "以反映计算行为中更为内涵性的方面. 这引导人们把某些范畴作为语义论域来考虑, "
      "在其中, 态射不是函数, 而是顺序算法 [Cur93], 信息流 [AJ94b], 博弈论策略 [AJ94a], 或者并发进程 [Abr94]. "
      "这些与我们一直在考虑的那些态射总是函数的" (Q "具体") "domain范畴颇为不同. "
      "尽管如此, 它们具有domain范畴的许多相关性质, 特别是不动点的存在性以及递归domain方程典范解的存在性. "
      "公理化domain论的前景在于, 它让我们在本章中发展的丰富理论能够以最少的努力移植到这些背景之中.")
   (P "迄今为止, 朝着公理化domain论迈出的最令人印象深刻的一步是Peter Freyd关于代数紧范畴的工作 [Fre91, Fre92]. "
      "这远远超出了我们在" (Ref "sec-5") "中所覆盖的内容. 还应当提到Crole和Pitts关于FIX范畴的工作 [CP92].")
   (P "在另一个方向上, 有一些限制性的结果, 它们表明某些种类的结构" (Em "不能")
      "充当domain范畴. 其中一个这样的结果作为" (Ref "e-5.4.11") "(3) 出现过. 另一个见 [HM93].")
   (H3. "综合domain论" #:id "sec-8.5")
   (P "一个更为激进的概念步骤是, 通过在一个适当的构造性集合论或者topos中工作, "
      "尝试把收敛和近似的全部结构, 实际上甚至是可计算性本身, 都吸收进周围的集合论域之中. 口号是: "
      (Q "domain就是集合") ". 这引出了一个" (Q "综合domain论") "的纲领, 它类比于综合微分几何 [Koc81], "
      "在后者中, 被吸收进周围topos的结构是光滑性而不是能行性.")
   (P "综合domain论的纲领最早由Dana Scott于1980年前后勾勒出来. 这一纲领上最初的实质性步骤由Rosolini [Ros86] 迈出, "
      "随后是Phoa [Pho91], 以及Freyd, Mulry, Rosolini和Scott [FMRS90]. Hyland [Hyl91] 和Taylor [Tay91] "
      "研究了综合domain论的公理, 这一学科目前正处于活跃的发展之中.")
   (H2. "文献指南" #:id "sec-9")
   (P "正如引论中提到的, 还没有一本关于domain论的书. 关于这一学科的两位主要贡献者的系统论述, "
      "我们推荐Scott [Sco81] 和Plotkin [Plo81] 的讲义. 还有Gunter和Scott在 [GS90] 中的一个入门性介绍. "
      "关于连续格理论的详尽论述可以在 [GHK+80] 中找到; [Joh82] 对Stone对偶给出了一个极好的论述, "
      "其中有很好的一章讲连续格; 而 [DP90] 是对偏序理论的一个出色而相当平易的介绍.")
   (P "关于本章所覆盖材料的一些进一步阅读:")
   (Ul (Li (Ref "sec-2") ": [DP90, Joh82];")
       (Li (Ref "sec-3") ": [Plo81, Gun92b, Win93];")
       (Li (Ref "sec-4") ": [Jun89, Jun90];")
       (Li (Ref "sec-5") ": [SP82, Fre91, Fre92, Pit93b, Pit93a];")
       (Li (Ref "sec-6") ": [Plo76, Smy78, Win83, Hec91, Sch93];")
       (Li (Ref "sec-7") ": [Abr90c, Abr91a, AO93, Ong93, Hen93, Bou94, Jen92, Jen91, Smy83b]."))
   (H3 "domain论的应用")
   (P "如今已经有了大量关于编程语言语义的文献, 其中许多相当多地使用了domain论. "
      "我们只列出一些有用的教科书: [Sch86, Ten91, Gun92b, Win93].")
   (P "此外, domain论的许多其他应用也已经出现: 在抽象解释和静态程序分析中 [Abr90a, BHA86, AJ91] "
      "(另见本手册中关于抽象解释的文章); 数据库 [BDW88, BJO91]; 计算语言学 [PS84, PM90]; "
      "人工智能 [RZ94]; 分形图像生成 [Eda93b]; 以及分析学的基础 [Eda93a].")
   (P "最后, 本手册中有相当多的其他章节大量引用了domain论的想法, 这很好地表明了domain论的核心重要性: "
      "拓扑学, 代数语义, 类型语义, 操作语义与指称语义之间的对应, 抽象解释, 能行结构.")
   (H2 "参考文献")
   (Ul
       (Li "[Abr87] " "S. Abramsky. Domain Theory and the Logic of Observable Properties. 博士论文, University of London, 1987.")
       (Li "[Abr90a] " "S. Abramsky. Abstract interpretation, logical relations and Kan extensions. Journal of Logic and Computation, 1(1):5–40, 1990.")
       (Li "[Abr90b] " "S. Abramsky. A generalized Kahn principle for abstract asynchronous networks. In M. Main, A. Melton, M. Mislove, and D. Schmidt, editors, Mathematical Foundations of Programming Semantics, volume 442 of Lecture Notes in Computer Science, pages 1–21. Springer Verlag, 1990.")
       (Li "[Abr90c] " "S. Abramsky. The lazy lambda calculus. In D. Turner, editor, Research Topics in Functional Programming, pages 65–117. Addison Wesley, 1990.")
       (Li "[Abr91a] " "S. Abramsky. A domain equation for bisimulation. Information and Computation, 92:161–218, 1991.")
       (Li "[Abr91b] " "S. Abramsky. Domain theory in logical form. Annals of Pure and Applied Logic, 51:1–77, 1991.")
       (Li "[Abr94] " "S. Abramsky. Interaction categories and communicating sequential processes. In A. W. Roscoe, editor, A Classical Mind: essays in honour of C. A. R. Hoare, chapter 1, pages 1–16. Prentice Hall International, 1994.")
       (Li "[Acz77] " "P. Aczel. An introduction to inductive definitions. In J. Barwise, editor, The Handbook of Mathematical Logic, volume 90 of Studies in Logic and Foundations of Mathematics, pages 739–782. North Holland, 1977.")
       (Li "[AJ91] " "S. Abramsky and T. Jensen. A relational approach to strictness analysis for polymorphic functions. In Conference Record of the 18th Annual ACM Symposium on Principles of Programming Languages, pages 49–54. ACM Press, 1991.")
       (Li "[AJ94a] " "S. Abramsky and R. Jagadeesan. Games and full completeness for multiplicative linear logic. Journal of Symbolic Logic, 59(2):543–574, 1994.")
       (Li "[AJ94b] " "S. Abramsky and R. Jagadeesan. New foundations for the geometry of interaction. Information and Computation, 1994. 即将发表.")
       (Li "[ANR82] " "J. Adámek, E. Nelson, and J. Reiterman. Tree constructions of free continuous algebras. Journal of Computer and System Sciences, 24:114–146, 1982.")
       (Li "[AO93] " "S. Abramsky and L. Ong. Full abstraction in the lazy lambda calculus. Information and Computation, 105:159–267, 1993.")
       (Li "[AP90] " "M. Abadi and G. D. Plotkin. A Per model of polymorphism and recursive types. In 5th Annual IEEE Symposium on Logic in Computer Science, pages 355–365. IEEE Computer Society Press, 1990.")
       (Li "[Ard60] " "D. N. Arden. Theory of Computing Machine Design, chapter Delayed logic and finite state machines. Univ. of Michigan Press, 1960.")
       (Li "[AT89] " "J. Adámek and V. Trnková. Automata and Algebras in Categories. Kluwer Academic Publishers, 1989.")
       (Li "[Bar84] " "H. P. Barendregt. The Lambda Calculus: Its Syntax and Semantics. North-Holland, revised edition, 1984.")
       (Li "[BDW88] " "P. Buneman, S. Davidson, and A. Watters. A semantics for complex objects and approximate queries. In Principles of Database Systems. ACM, 1988.")
       (Li "[Bek69] " "H. Bekič. Definable operations in general algebras, and the theory of automata and flowcharts. Technical report, IBM Laboratory, Vienna, 1969. 重印于H. Bekič, Programming Languages and Their Definition, volume 177 of Lecture Notes in Computer Science, pages 30–55. Springer Verlag, 1984.")
       (Li "[Bek71] " "H. Bekič. Towards a mathematical theory of programs. Technical Report TR 25.125, IBM Laboratory, Vienna, 1971.")
       (Li "[Ber78] " "G. Berry. Stable models of typed " $lambda "-calculi. In Proceedings of the 5th International Colloquium on Automata, Languages and Programming, volume 62 of Lecture Notes in Computer Science, pages 72–89. Springer Verlag, 1978.")
       (Li "[Ber79] " "G. Berry. Modèles Complèment Adéquats et Stables des Lambda-calculs typés, 1979. Thèse de Doctorat d'Etat, Université Paris VII.")
       (Li "[Ber91] " "S. Berardi. Retractions on dI-domains as a model for type:type. Information and Computation, 94:204–231, 1991.")
       (Li "[BHA86] " "G. Burn, C. Hankin, and S. Abramsky. Strictness analysis for higher order functions. Science of Computer Programming, 7:249–278, 1986.")
       (Li "[BJO91] " "P. Buneman, A. Jung, and A. Ohori. Using powerdomains to generalize relational databases. Theoretical Computer Science, 91:23–55, 1991.")
       (Li "[Bou91] " "G. Boudol. Lambda calculi for (strict) parallel functions. Technical Report 1387, INRIA - Sophia Antipolis, 1991. 即将发表于Information and Computation.")
       (Li "[Bou94] " "G. Boudol. Lambda calculi for (strict) parallel functions. Information and Computation, 108:51–127, 1994.")
       (Li "[CGW87] " "T. Coquand, C. Gunter, and G. Winskel. dI-domains as a model of polymorphism. In Third Workshop on the Mathematical Foundations of Programming Language Semantics, pages 344–363. Springer Verlag, 1987.")
       (Li "[Coq89] " "T. Coquand. Categories of embeddings. Theoretical Computer Science, 68:221–238, 1989.")
       (Li "[CP92] " "R. Crole and A. M. Pitts. New foundations for fixpoint computations: FIX-hyperdoctrines and FIX-logic. Information and Computation, 98:171–210, 1992.")
       (Li "[Cur93] " "P.-L. Curien. Categorical Combinators, Sequential Algorithms and Functional Programming. Progress in Theoretical Computer Science. Birkhäuser, second edition, 1993.")
       (Li "[dBS69] " "J. W. de Bakker and D. S. Scott. A theory of programs. Notes, IBM Seminar, Vienna, 1969.")
       (Li "[DG90] " "M. Droste and R. Göbel. Universal domains in the theory of denotational semantics of programming languages. In IEEE Symposium on Logic in Computer Science, pages 19–34. IEEE Computer Society Press, 1990.")
       (Li "[DG91] " "M. Droste and R. Göbel. Universal information systems. International Journal of Foundations of Computer Science, 1:413–424, 1991.")
       (Li "[DG93] " "M. Droste and R. Göbel. Universal domains and the amalgamation property. Mathematical Structures in Computer Science, 3:137–159, 1993.")
       (Li "[DHR71] " "R. O. Davies, A. Hayes, and G. Rousseau. Complete lattices and the generalized Cantor theorem. Proceedings of the AMS, 27:253–258, 1971.")
       (Li "[DP90] " "B. A. Davey and H. A. Priestley. Introduction to Lattices and Order. Cambridge University Press, Cambridge, 1990.")
       (Li "[Eda93a] " "A. Edalat. Domain theory and integration. 草稿, 1993.")
       (Li "[Eda93b] " "A. Edalat. Dynamical systems, measures and fractals via domain theory: extended abstract. In G. Burn, S. Gay, and M. Ryan, editors, Theory and Formal Methods 1993, Workshops in Computing, pages 82–99. Springer Verlag, 1993.")
       (Li "[Ehr93] " "T. Ehrhard. Hypercoherences: A strongly stable model of linear logic. Mathematical Structures in Computer Science, 3:365–386, 1993.")
       (Li "[EM85] " "H. Ehrig and B. Mahr. Fundamentals of Algebraic Specification 1, volume 6 of EATCS Monographs on Theoretical Computer Science. Springer Verlag, 1985.")
       (Li "[Ern85] " "M. Erné. Posets isomorphic to their extensions. Order, 2:199–210, 1985.")
       (Li "[Ers75] " "Y. L. Ershov. The theory of A-spaces (英译本). Algebra and Logic, 12:209–232, 1975.")
       (Li "[ES93] " "A. Edalat and M. B. Smyth. I-categories as a framework for solving domain equations. Theoretical Computer Science, 115(1):77–106, 1993.")
       (Li "[Fie92] " "A. Fiech. Colimits in the category CPO. Technical report, Kansas State University, 1992.")
       (Li "[FMRS90] " "P. Freyd, P. Mulry, G. Rosolini, and D. Scott. Extensional PERs. In Logic in Computer Science, pages 346–354. IEEE Computer Society Press, 1990.")
       (Li "[Fre91] " "P. J. Freyd. Algebraically complete categories. In A. Carboni, M. C. Pedicchio, and G. Rosolini, editors, Como Category Theory Conference, volume 1488 of Lecture Notes in Mathematics, pages 95–104. Springer Verlag, 1991.")
       (Li "[Fre92] " "P. J. Freyd. Remarks on algebraically compact categories. In M. P. Fourman, P. T. Johnstone, and A. M. Pitts, editors, Applications of Categories in Computer Science, volume 177 of L.M.S. Lecture Notes, pages 95–106. Cambridge University Press, 1992.")
       (Li "[GHK+80] " "G. Gierz, K. H. Hofmann, K. Keimel, J. D. Lawson, M. Mislove, and D. S. Scott. A Compendium of Continuous Lattices. Springer Verlag, 1980.")
       (Li "[Gir86] " "J.-Y. Girard. The system F of variable types: Fifteen years later. Theoretical Computer Science, 45:159–192, 1986.")
       (Li "[Gir87] " "J.-Y. Girard. Linear logic. Theoretical Computer Science, 50:1–102, 1987.")
       (Li "[GJ88] " "C. Gunter and A. Jung. Coherence and consistency in domains. In Third Annual Symposium on Logic in Computer Science, pages 309–317. IEEE Computer Society Press, 1988.")
       (Li "[GR62] " "S. Ginsburg and H. G. Rice. Two families of languages related to ALGOL. Journal of the ACM, 9:350–371, 1962.")
       (Li "[Gra88] " "S. Graham. Closure properties of a probabilistic powerdomain construction. In M. Main, A. Melton, M. Mislove, and D. Schmidt, editors, Mathematical Foundations of Programming Language Semantics, volume 298 of Lecture Notes in Computer Science, pages 213–233. Springer Verlag, 1988.")
       (Li "[GS90] " "C. Gunter and D. S. Scott. 12: Semantic Domains. In Jan van Leeuwen, editor, Handbook of Theoretical Computer Science, volume B: Formal Models and Semantics, pages 633–674. Elsevier Science Publishers, Amsterdam, 1990.")
       (Li "[GTW78] " "J. A. Goguen, J. W. Thatcher, and E. G. Wagner. An initial algebra approach to the specification, correctness and implementation of abstract data types. In R. T. Yeh, editor, Current Trends in Programming Methodology IV: Data Structuring, pages 80–144. Prentice Hall, 1978.")
       (Li "[Gun86] " "C. Gunter. The largest first-order axiomatizable cartesian closed category of domains. In Symposium on Logic in Computer Science, pages 142–148. IEEE Computer Society Press, 1986.")
       (Li "[Gun92a] " "C. Gunter. The mixed power domain. Theoretical Computer Science, 103:311–334, 1992.")
       (Li "[Gun92b] " "C. Gunter. Semantics of Programming Languages. Structures and Techniques. Foundations of Computing. MIT Press, 1992.")
       (Li "[Hau14] " "F. Hausdorff. Grundzüge der Mengenlehre. Veit, 1914.")
       (Li "[Hec90] " "R. Heckmann. Power Domain Constructions. 博士论文, Universität des Saarlandes, 1990.")
       (Li "[Hec91] " "R. Heckmann. Power domain constructions. Science of Computer Programming, 17:77–117, 1991.")
       (Li "[Hec93a] " "R. Heckmann. Observable modules and power domain constructions. In M. Droste and Y. Gurevich, editors, Semantics of Programming Languages and Model Theory, volume 5 of Algebra, Logic, and Applications, pages 159–187. Gordon and Breach Science Publishers, 1993.")
       (Li "[Hec93b] " "R. Heckmann. Power domains and second order predicates. Theoretical Computer Science, 111:59–88, 1993.")
       (Li "[Hen93] " "M. Hennessy. A fully abstract denotational model for higher order processes. In Eighth Annual IEEE Symposium on Logic in Computer Science, pages 397–408. IEEE Computer Society Press, 1993.")
       (Li "[HM81] " "K. H. Hofmann and M. Mislove. Local compactness and continuous lattices. In B. Banaschewski and R.-E. Hoffmann, editors, Continuous Lattices, Proceedings Bremen 1979, volume 871 of Lecture Notes in Mathematics, pages 209–248. Springer Verlag, 1981.")
       (Li "[HM93] " "K. H. Hofmann and M. W. Mislove. All compact Hausdorff lambda models are degenerate. Technical Report 93–1, Tulane University, 1993.")
       (Li "[Hof81] " "R.-E. Hoffmann. Continuous posets, prime spectra of completely distributive complete lattices, and Hausdorff compactification. In B. Banaschewski and R.-E. Hoffmann, editors, Continuous Lattices, Proceedings Bremen 1979, volume 871 of Lecture Notes in Mathematics, pages 159–208. Springer Verlag, 1981.")
       (Li "[Hoo92] " "R. Hoofman. Non-stable models of linear logic. 博士论文, University of Utrecht, 1992.")
       (Li "[HP79] " "M. C. B. Hennessy and G. D. Plotkin. Full abstraction for a simple parallel programming language. In J. Beçvar, editor, Mathematical Foundations of Computer Science, volume 74 of Lecture Notes in Computer Science, pages 108–120. Springer Verlag, 1979.")
       (Li "[HP90] " "H. Huwig and A. Poigné. A note on inconsistencies caused by fixpoints in a cartesian closed category. Theoretical Computer Science, 73:101–112, 1990.")
       (Li "[Hrb87] " "K. Hrbacek. Convex powerdomains I. Information and Computation, 74:198–225, 1987.")
       (Li "[Hrb88] " "K. Hrbacek. A powerdomain construction. In M. Main, A. Melton, M. Mislove, and D. Schmidt, editors, Mathematical Foundations of Programming Semantics, volume 298 of Lecture Notes in Computer Science, pages 200–212. Springer Verlag, 1988.")
       (Li "[Hrb89] " "K. Hrbacek. Convex powerdomains II. Information and Computation, 81:290–317, 1989.")
       (Li "[HS73] " "H. Herrlich and G. E. Strecker. Category Theory. Allyn and Bacon, 1973.")
       (Li "[HS77] " "C. Hosono and M. Sato. The retracts in " (: $p $omega) " do not form a continuous lattice – a solution to Scott's problem. Theoretical Computer Science, 4:137–142, 1977.")
       (Li "[Hut92] " "M. Huth. Cartesian closed categories of domains and the space " (app (Mi "Proj") $D) ". In S. Brookes, M. Main, A. Melton, M. Mislove, and D. Schmidt, editors, Mathematical Foundations of Programming Semantics, volume 598 of Lecture Notes in Computer Science, pages 259–271. Springer Verlag, 1992.")
       (Li "[Hut94] " "M. Huth. Linear Domains and Linear Maps. In S. Brookes, M. Main, A. Melton, M. Mislove, and D. Schmidt, editors, Mathematical Foundations of Programming Semantics, volume 802 of Lecture Notes in Computer Science, pages 438–453. Springer Verlag, 1994.")
       (Li "[Hyl91] " "J. M. E. Hyland. First steps in synthetic domain theory. In A. Carboni, C. Pedicchio, and G. Rosolini, editors, Conference on Category Theory 1990, volume 1488 of Lecture Notes in Mathematics, pages 131–156. Springer Verlag, 1991.")
       (Li "[Isb72] " "J. Isbell. Atomless parts of spaces. Mathematica Scandinavica, 31:5–32, 1972.")
       (Li "[Isb82] " "J. Isbell. Completion of a construction of Johnstone. Proceedings of the American Mathematical Society, 85:333–334, 1982.")
       (Li "[Iwa44] " "T. Iwamura. A lemma on directed sets. Zenkoku Shijo Sugaku Danwakai, 262:107–111, 1944. (日文).")
       (Li "[Jen91] " "T. Jensen. Strictness analysis in logical form. In J. Hughes, editor, Fifth ACM Conference on Functional Programming Languages and Computer Architecture, volume 523 of LNCS. Springer Verlag, 1991.")
       (Li "[Jen92] " "T. Jensen. Disjunctive strictness analysis. In Seventh Annual IEEE Symposium on Logic in Computer Science, pages 174–185. IEEE Computer Society Press, 1992.")
       (Li "[Joh81] " "P. T. Johnstone. Scott is not always sober. In B. Banaschewski and R.-E. Hoffmann, editors, Continuous Lattices, Proceedings Bremen 1979, volume 871 of Lecture Notes in Mathematics, pages 282–283. Springer Verlag, 1981.")
       (Li "[Joh82] " "P. T. Johnstone. Stone Spaces, volume 3 of Cambridge Studies in Advanced Mathematics. Cambridge University Press, 1982.")
       (Li "[Joh83] " "P. T. Johnstone. The point of pointless topology. Bulletin of the American Mathematical Society, 8:41–53, 1983.")
       (Li "[Jon90] " "C. Jones. Probabilistic Non-Determinism. 博士论文, University of Edinburgh, Edinburgh, 1990. 亦作为Technical Report No. CST-63-90发表.")
       (Li "[JP89] " "C. Jones and G. Plotkin. A probabilistic powerdomain of evaluations. In Proceedings of the 4th Annual Symposium on Logic in Computer Science, pages 186–195. IEEE Computer Society Press, 1989.")
       (Li "[Jun88] " "A. Jung. New results on hierarchies of domains. In M. Main, A. Melton, M. Mislove, and D. Schmidt, editors, Mathematical Foundations of Programming Language Semantics, volume 298 of Lecture Notes in Computer Science, pages 303–310. Springer Verlag, 1988.")
       (Li "[Jun89] " "A. Jung. Cartesian Closed Categories of Domains, volume 66 of CWI Tracts. Centrum voor Wiskunde en Informatica, Amsterdam, 1989. 107页.")
       (Li "[Jun90] " "A. Jung. The classification of continuous domains. In Proceedings, Fifth Annual IEEE Symposium on Logic in Computer Science, pages 35–40. IEEE Computer Society Press, 1990.")
       (Li "[Kan79] " "A. Kanda. Fully effective solutions of recursive domain equations. In J. Beçvar, editor, Mathematical Foundations of Computer Science, volume 74. Springer Verlag, 1979. Lecture Notes in Computer Science.")
       (Li "[Kle52] " "S. C. Kleene. Introduction to Metamathematics. Van Nostrand, 1952.")
       (Li "[Koc70] " "A. Kock. Monads on symmetric monoidal closed categories. Archiv der Mathematik, 21:1–10, 1970.")
       (Li "[Koc72] " "A. Kock. Strong functors and monoidal monads. Archiv der Mathematik, 23:113–120, 1972.")
       (Li "[Koc81] " "A. Kock. Synthetic Differential Geometry, volume 51 of LMS Lecture Notes. Cambridge University Press, 1981.")
       (Li "[KP93] " "G. Kahn and G. Plotkin. Concrete domains. Theoretical Computer Science, 121:187–277, 1993. 译自1978年的一份技术报告.")
       (Li "[KP94] " "K. Keimel and J. Paseka. A direct proof of the Hofmann-Mislove theorem. Proceedings of the AMS, 120:301–303, 1994.")
       (Li "[Kra39] " "M. Krasner. Un type d'ensembles semi-ordonés et ses rapports avec une hypothése de M. A. Weil. Bulletin de la Societé Mathematique de France, 67:162–176, 1939.")
       (Li "[Law79] " "J. D. Lawson. The duality of continuous posets. Houston Journal of Mathematics, 5:357–394, 1979.")
       (Li "[LNS82] " "J.-L. Lassez, V. L. Nguyen, and E. A. Sonenberg. Fixed point theorems and semantics: A folk tale. Information Processing Letters, 14:112–116, 1982.")
       (Li "[LS81] " "D. J. Lehmann and M. B. Smyth. Algebraic specification of data types: A synthetic approach. Mathematical Systems Theory, 14:97–139, 1981.")
       (Li "[Mai85] " "M. Main. Free constructions of powerdomains. In A. Melton, editor, Mathematical Foundations of Programming Semantics, volume 239 of Lecture Notes in Computer Science, pages 162–183. Springer Verlag, 1985.")
       (Li "[Mar76] " "G. Markowsky. Chain-complete p.o. sets and directed sets with applications. Algebra Universalis, 6:53–68, 1976.")
       (Li "[Mar77] " "G. Markowsky. Categories of chain-complete posets. Theoretical Computer Science, 4:125–135, 1977.")
       (Li "[Mar81] " "G. Markowsky. A motivation and generalization of Scott's notion of a continuous lattice. In B. Banaschewski and R.-E. Hoffmann, editors, Continuous Lattices, volume 871 of Lecture Notes in Mathematics, pages 298–307. Springer Verlag, 1981.")
       (Li "[McC84] " "D. C. McCarty. Realizability and Recursive Mathematics. 博士论文, Oxford University, 1984.")
       (Li "[Mes77] " "J. Meseguer. On order-complete universal algebra and enriched functorial semantics. In M. Karpiński, editor, Fundamentals of Computation Theory, volume 56 of Lecture Notes in Computer Science, pages 294–301. Springer Verlag, 1977.")
       (Li "[Mog91] " "E. Moggi. Notions of computations and monads. Information and Computation, 93(1):55–92, 1991.")
       (Li "[MPS86] " "D. MacQueen, G. D. Plotkin, and R. Sethi. An ideal model for recursive polymorphic types. Information and Control, 71:95–130, 1986.")
       (Li "[MS76] " "R. E. Milne and C. Strachey. A Theory of Programming Language Semantics. Chapman and Hall, London, 1976.")
       (Li "[MT91] " "R. Milner and M. Tofte. Commentary on Standard ML. MIT Press, 1991.")
       (Li "[MTH90] " "R. Milner, M. Tofte, and R. Harper. The Definition of Standard ML. MIT Press, 1990.")
       (Li "[Nel81] " "E. Nelson. Free Z-continuous algebras. In B. Banaschewski and R. E. Hoffmann, editors, Continuous Lattices, volume 871 of Lecture Notes in Mathematics, pages 315–334. Springer Verlag, 1981.")
       (Li "[NR85] " "M. Nivat and J. C. Reynolds, editors. Algebraic Methods in Computer Science. Cambridge University Press, 1985.")
       (Li "[Nüß92] " "K.-J. Nüßler. Ordnungstheoretische Modelle für nicht-deterministische Programmiersprachen. 博士论文, Universität GH Essen, 1992.")
       (Li "[Ong93] " "C.-H. L. Ong. Nondeterminism in a functional setting. In Eighth Annual IEEE Symposium on Logic in Computer Science, pages 275–286. IEEE Computer Society Press, 1993.")
       (Li "[Par69] " "D. M. Park. Fixpoint induction and proofs of program properties. In B. Meltzer and D. Michie, editors, Machine Intelligence, volume 5, pages 59–78. Edinburgh University Press, 1969.")
       (Li "[Pho91] " "W. Phoa. Domain Theory in Realizability Toposes. 博士论文, University of Cambridge, 1991.")
       (Li "[Pit93a] " "A. M. Pitts. Relational properties of domains. Technical Report 321, Cambridge Univ. Computer Laboratory, 1993年12月. 37页.")
       (Li "[Pit93b] " "A. M. Pitts. Relational properties of recursively defined domains. In 8th Annual Symposium on Logic in Computer Science, pages 86–97. IEEE Computer Society Press, Washington, 1993.")
       (Li "[Pit94] " "A. M. Pitts. A co-induction principle for recursively defined domains. Theoretical Computer Science, 124:195–219, 1994.")
       (Li "[Pla64] " "R. Platek. New foundations for recursion theory. 博士论文, Stanford University, 1964.")
       (Li "[Plo76] " "G. D. Plotkin. A powerdomain construction. SIAM Journal on Computing, 5:452–487, 1976.")
       (Li "[Plo81] " "G. D. Plotkin. Post-graduate lecture notes in advanced domain theory (incorporating the " (Q "Pisa Notes") "). Dept. of Computer Science, Univ. of Edinburgh, 1981. 可从" (Href "http://www.dcs.ed.ac.uk/home/gdp/publications/" "http://www.dcs.ed.ac.uk/home/gdp/publications/") "获取.")
       (Li "[Plo85] " "G. D. Plotkin. Lectures on predomains and partial functions. 在Stanford的Center for the Study of Language and Information讲授的课程讲义, 1985年.")
       (Li "[Plo93] " "G. D. Plotkin. Type theory and recursion. In Eighth Annual IEEE Symposium on Logic in Computer Science, page 374. IEEE Computer Society Press, 1993.")
       (Li "[PM90] " "C. Pollard and D. Moshier. Unifying partial descriptions of sets. In P. Hanson, editor, Information, Language and Cognition, volume 1 of Vancouver Studies in Cognitive Science. University of British Columbia Press, 1990.")
       (Li "[Poi92] " "A. Poigné. Basic category theory. In S. Abramsky, D. M. Gabbay, and T. S. E. Maibaum, editors, Handbook of Logic in Computer Science, vol. 1, pages 413–640. Clarendon Press, 1992.")
       (Li "[PS84] " "F. Pereira and S. Shieber. The semantics of grammar formalisms seen as computer languages. In Proceedings of the 10th International Conference on Computational Linguistics, pages 123–129. Association for Computational Linguistics, 1984.")
       (Li "[Puh93] " "H. Puhlmann. The snack powerdomain for database semantics. In A. M. Borzyszkowski and S. Sokołowski, editors, Mathematical Foundations of Computer Science, volume 711 of Lecture Notes in Computer Science, pages 650–659, 1993.")
       (Li "[Ran53] " "G. N. Raney. A subdirect-union representation for completely distributive complete lattices. Proceedings of the AMS, 4:518–522, 1953.")
       (Li "[Ran60] " "G. N. Raney. Tight Galois connections and complete distributivity. Trans. AMS, 97:418–426, 1960.")
       (Li "[Ros86] " "G. Rosolini. Continuity and Effectiveness in Topoi. 博士论文, Oxford University, 1986.")
       (Li "[RR88] " "E. Robinson and G. Rosolini. Categories of partial maps. Information and Computation, 79:95–130, 1988.")
       (Li "[RZ94] " "W. Rounds and G. Q. Zhang. Domain theory meets default logic. Journal of Logic and Computation, 4:1–24, 1994.")
       (Li "[Sch86] " "D. A. Schmidt. Denotational Semantics. Allyn and Bacon, 1986.")
       (Li "[Sch93] " "A. Schalk. Algebras for Generalized Power Constructions. 博士论文, Technische Hochschule Darmstadt, 1993. 166页.")
       (Li "[Sco69] " "D. S. Scott. A type theoretic alternative to ISWIM, CUCH, OWHY. 手稿, University of Oxford, 1969.")
       (Li "[Sco70] " "D. S. Scott. Outline of a mathematical theory of computation. In 4th Annual Princeton Conference on Information Sciences and Systems, pages 169–176, 1970.")
       (Li "[Sco71] " "D. S. Scott. The lattice of flow diagrams. In E. Engeler, editor, Symposium on Semantics of Algorithmic Languages, volume 188 of Lecture Notes in Mathematics, pages 311–366. Springer Verlag, 1971.")
       (Li "[Sco72] " "D. S. Scott. Continuous lattices. In E. Lawvere, editor, Toposes, Algebraic Geometry and Logic, volume 274 of Lecture Notes in Mathematics, pages 97–136. Springer Verlag, 1972.")
       (Li "[Sco76] " "D. S. Scott. Data types as lattices. SIAM J. Computing, 5:522–587, 1976.")
       (Li "[Sco80] " "D. S. Scott. Relating theories of lambda calculus. In J. R. Hindley and J. P. Seldin, editors, To H. B. Curry: Essays in Combinatory Logic, Lambda Calculus and Formalism, pages 403–450. Academic Press, 1980.")
       (Li "[Sco81] " "D. S. Scott. Lectures on a mathematical theory of computation. Monograph PRG-19, Oxford University Computing Laboratory, Oxford, 1981.")
       (Li "[Sco82] " "D. S. Scott. Domains for denotational semantics. In M. Nielson and E. M. Schmidt, editors, International Colloquium on Automata, Languages and Programs, volume 140 of Lecture Notes in Computer Science, pages 577–613. Springer Verlag, 1982.")
       (Li "[Sco93] " "D. S. Scott. A type-theoretical alternative to ISWIM, CUCH, OWHY. Theoretical Computer Science, 121:411–440, 1993. 是1969年所写手稿的重印.")
       (Li "[SD80] " "N. Saheb-Djahromi. CPO's of measures for nondeterminism. Theoretical Computer Science, 12:19–37, 1980.")
       (Li "[Smy77] " "M. B. Smyth. Effectively given domains. Theoretical Computer Science, 5:257–274, 1977.")
       (Li "[Smy78] " "M. B. Smyth. Powerdomains. Journal of Computer and Systems Sciences, 16:23–36, 1978.")
       (Li "[Smy83a] " "M. B. Smyth. The largest cartesian closed category of domains. Theoretical Computer Science, 27:109–119, 1983.")
       (Li "[Smy83b] " "M. B. Smyth. Powerdomains and predicate transformers: a topological view. In J. Diaz, editor, Automata, Languages and Programming, volume 154 of Lecture Notes in Computer Science, pages 662–675. Springer Verlag, 1983.")
       (Li "[Smy86] " "M. B. Smyth. Finite approximation of spaces. In D. Pitt, S. Abramsky, A. Poigné, and D. Rydeheard, editors, Category Theory and Computer Programming, volume 240 of Lecture Notes in Computer Science, pages 225–241. Springer Verlag, 1986.")
       (Li "[Smy92] " "M. B. Smyth. Topology. In S. Abramsky, D. M. Gabbay, and T. S. E. Maibaum, editors, Handbook of Logic in Computer Science, vol. 1, pages 641–761. Clarendon Press, 1992.")
       (Li "[SP82] " "M. B. Smyth and G. D. Plotkin. The category-theoretic solution of recursive domain equations. SIAM J. Computing, 11:761–783, 1982.")
       (Li "[Sto77] " "J. E. Stoy. Denotational Semantics: The Scott-Strachey Approach to Programming Language Theory. The MIT Press, 1977.")
       (Li "[Sto88] " "A. Stoughton. Fully Abstract Models of Programming Languages. Research Notes in Theoretical Computer Science. Pitman/Wiley, 1988.")
       (Li "[Tay87] " "P. Taylor. Recursive Domains, Indexed category Theory and Polymorphism. 博士论文, Cambridge University, 1987.")
       (Li "[Tay90] " "P. Taylor. An algebraic approach to stable domains. Pure and Applied Algebra, 64:171–203, 1990.")
       (Li "[Tay91] " "P. Taylor. The fixed point property in synthetic domain theory. In 6th LICS conference, pages 152–160. IEEE Computer Society Press, 1991.")
       (Li "[Ten91] " "R. D. Tennent. Semantics of Programming Languages. Prentice Hall, 1991.")
       (Li "[TT93] " "M. Tischendorf and J. Tůma. The characterization of congruence lattices of lattices. Technical Report 1559, Technische Hochschule Darmstadt, 1993.")
       (Li "[Vic89] " "S. J. Vickers. Topology Via Logic, volume 5 of Cambridge Tracts in Theoretical Computer Science. Cambridge University Press, 1989.")
       (Li "[Vie21] " "L. Vietoris. Stetige Mengen. Monatshefte für Mathematik und Physik, 31:173–204, 1921.")
       (Li "[Vie22] " "L. Vietoris. Bereiche zweiter Ordnung. Monatshefte für Mathematik und Physik, 32:258–280, 1922.")
       (Li "[WD80] " "K. Weihrauch and T. Deil. Berechenbarkeit auf cpo's. Technical Report 63, Rheinisch-Westfälische Technische Hochschule Aachen, 1980.")
       (Li "[Win83] " "G. Winskel. Powerdomains and modality. In M. Karpinski, editor, Foundations of Computation Theory, volume 158 of Lecture Notes in Computer Science, pages 505–514. Springer Verlag, 1983.")
       (Li "[Win88] " "G. Winskel. An introduction to event structures. In J. W. de Bakker, editor, Linear Time, Branching Time, and Partial Order in Logics and Models for Concurrency, volume 354 of Lecture Notes in Computer Science, pages 364–399. Springer Verlag, 1988.")
       (Li "[Win93] " "G. Winskel. The Formal Semantics of Programming Languages. An Introduction. MIT Press, 1993.")
       (Li "[Zha91] " "G.-Q. Zhang. Logic of Domains. Progress in Theoretical Computer Science. Birkhäuser, 1991."))
   ))
