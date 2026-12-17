#lang racket
(provide reynolds_discoveries.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Cites . n*)
  (define (link n) `(a ((href ,(format "#ref~a" n))) ,(number->string n)))
  (apply Span
         (append (list "[")
                 (add-between (map link n*) ", ")
                 (list "]"))))
(define (Bib . bib*)
  (apply Ol
         (for/list ((bib (in-list bib*))
                    (i (in-naturals 1)))
           (keyword-apply Li '(#:attr*) `(((id ,(format "ref~a" i)))) bib))))
(define (Kw s) (Mi s #:attr* '((mathvariant "bold"))))
(define $begin (Kw "begin"))
(define $end (Kw "end"))
(define $while (Kw "while"))
(define $do (Kw "do"))
(define $notin (Mo "&notin;"))
(define split1 (&split 1))
(define $tprime (Mo "&tprime;"))
(define-infix*
  (&notin $notin))
(define (Eval p) (: (Mi "eval") p))
(define $goto (B "goto"))
(define $label (B "label"))
(define $procedure (B "procedure"))
(define reynolds_discoveries.html
  (TnTmPrelude
   #:title "延续的多次发现"
   #:css "styles.css"
   (H1. "延续的多次发现")
   (P "John C. Reynolds (School of Computer Science, Carnegie Mellon University). "
      "原文标题为" (Q "The Discoveries of Continuations")
      ", 发表于" (I "Lisp and Symbolic Computation: An International Journal")
      ", 6, 233&ndash;248, 1993.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("continuation" "延续")
     ("continuation-passing style (CPS)" "延续传递风格")
     ("CPS transformation" "CPS变换")
     ("definitional interpreter" "定义性解释器")
     ("program point" "程序点")
     ("link" "链接")
     ("applicative expression" "应用式表达式")
     ("stack / environment / control / dump (SECD)" "栈 / 环境 / 控制 / 转储")
     ("proper procedure / function procedure" "真过程 / 函数过程")
     ("procedure statement" "过程语句")
     ("tail function" "尾函数")
     ("command / expression continuation" "命令延续 / 表达式延续")
     ("label value" "标签值")
     ("direct semantics" "直接语义")
     ("lattice-theoretic semantics" "格论语义")
     ("semantic domain / semantic equation" "语义域 / 语义方程")
     ("graph reduction" "图归约")
     ("program remainder" "程序余部")
     ("immediate / remote continuation" "直接 / 远程延续")
     ("calling / called context" "调用 / 被调用上下文"))
    'align "center")
   (P (B "关键词: ") "语义, 延续, 延续传递风格")
   (P (B "摘要. ")
      "我们简要叙述A. van Wijngaarden, A. W. Mazurkiewicz, F. L. Morris, C. P. Wadsworth, "
      "J. H. Morris, M. J. Fischer和S. K. Abdali对延续及相关概念的发现.")
   (P "在延续的早期历史中, 基本概念被独立地发现了非同寻常的多次. "
      "这与其说是由于计算机科学家之间交流不畅, 不如说是由于人们发现延续在丰富多样的场合中都很有用: "
      "它们是一种程序变换方法 (变换为延续传递风格), 一种定义性解释器的风格 "
      "(用另一种语言写的解释器来定义一种语言), 以及一种指称语义的风格 (Scott和Strachey意义上的) 的基础. "
      "在这些场合的每一种中, 通过把" (Q "程序其余部分的意义")
      "表示为一个函数或过程, 延续为多种语言构造提供了优雅的描述, 包括按值调用和" $goto "语句.")
   (H2. "背景" #:id "sec:background")
   (P "在1960年代早期, Algol 60的出现 " (Cites 32 33)
      " 激起了对程序设计语言的实现与形式定义的一波研究热潮. "
      "这一研究的若干方面是延续之发现的关键先驱.")
   (P "Algol 60能够跳出块, 甚至跳出过程体, 这迫使实现者认识到, 标签的表示必须包含对一个环境的引用. "
      "按照Peter Naur的说法:")
   (Blockquote
    (P "... 为了指明一次控制转移, 我们一般必须既提供目的地的静态描述 ... "
       "又提供其环境的动态描述, 即栈引用. 这一集合 ... 合在一起定义了我们所说的程序点. " (Cites 31)))
   (P "回头看来, 程序点就是延续的表示.")
   (P "一个更微妙的认识是, 返回地址可以和过程参数同等对待. "
      "E. W. Dijkstra以富有先见之明的措辞评论道:")
   (Blockquote
    (P "我们用" (Q "参数") "这个名字来称呼子程序被主程序调用时提交给它的所有信息; "
       "因此, 函数的实参 (如果有的话) 是参数. 归在" (Q "链接")
       "这一名目下的数据也被视为参数; 链接包含了子程序完成后主程序的延续所需的全部数据. " (Cites 9)))
   (P "的确, 在Naur和Jørn Jensen设计的GIER Algol编译器 " (Cites 31)
      " 中, 返回地址和标签参数都被视为程序点, 二者的处理方式本质上相同.")
   (P "延续的另一个先驱出现在Peter Landin的SECD机 " (Cites 14)
      " 中. 这是一个状态迁移式的解释器, 它所解释的应用式表达式语言在句法上类似于无类型" $lambda
      "演算, 但采用按值调用的求值顺序. 正如缩写SECD所概括的那样, 该解释器的状态由四个分量组成: "
      "一个" (Em "栈") ", 一个" (Em "环境") ", 一个" (Em "控制") "和一个" (Em "转储")
      ". 转储编码了控制耗尽之后仍要执行的剩余计算; 回头看来, 它是延续的另一种表示.")
   (P "为了能把Algol 60翻译成应用式表达式, Landin后来用一个赋值运算以及一个控制算子" $J
      "扩展了这些表达式及其解释器, 后者用来表达" $goto "和标签的翻译 " (Cites 15 16)
      ". 在扩展的SECD机中, 应用" $J "的结果是一个包含转储的值. 因此, 用现代的术语来说, 算子"
      $J "提供了一种把延续嵌入值中的手段" -- "它是Reynolds的" (B "escape") " " (Cites 36)
      ", 以及Scheme中的" (Code "catch") " " (Cites 44) "和" (Code "call/cc") " " (Cites 8)
      " 等运算的祖先.")
   (H2. "A. van Wijngaarden" #:id "sec:van-wijngaarden")
   (P "对延续的一种用法的最早描述, 似乎是由Adriaan van Wijngaarden (阿姆斯特丹Mathematisch Centrum的主任) "
      "于1964年9月在奥地利Baden bei Wien举行的IFIP形式语言描述语言工作会议上给出的. "
      "这次报告的书面版本, 连同随后讨论的记录, 刊载于会议论文集 " (Cites 45) ".")
   (P "van Wijngaarden的目标是构造一个预处理器, 把Algol 60翻译成一个受到更多限制的子语言. "
      "预处理的最后阶段是 (我们现在所说的) 把真过程变换为延续传递风格 (CPS) " (Cites 41)
      ", 随之消除标签和" $goto "语句. (预处理的一个较早阶段已经用真过程取代了函数过程.)")
   (P "van Wijngaarden是这样描述这一变换的:")
   (Blockquote
    (P "给每个过程声明添加一个额外的形式参数" -- "其说明为" $label
       -- "并在其过程体的末尾插入一个通向该形式参数的" $goto
       "语句. 相应地, 给每个过程语句之后的语句加上标签 (如果它还没有标签的话), "
       "并把该标签作为相应的额外实际参数提供. " (Cites 45)))
   (P "接下来, 通过插入标签和" $goto "语句, 每个块都被变换为一个形如"
      (MB (split1 $begin (: $L_1 $: $S_1 $\; $..h $\; $L_n $: $S_n) $end))
      "的等价的块, 其中经过语句" $S_i "的每条执行路径都以一个" $goto
      "语句结束. 实际上, 除非我误解了他相当晦涩的文字, van Wijngaarden对这一变换的描述是错误的: "
      "当上面的块是一个更大的块中的语句时, 并没有办法从内层块内部插入跳到内层块之后的语句的跳转. "
      "不过, 这一缺陷很容易弥补: 在应用van Wijngaarden的变换之前, 先把这样的内层块替换为对相应的无参过程的调用 "
      "(就像J. H. Morris的工作 " (Cites 28) " 中那样) 即可.")
   (P "最后, 按照van Wijngaarden的说法 " (Cites 45) ":")
   (Blockquote
    (P "现在, 在每个块的末尾插入一个通向该块第一个语句的无标签" $goto
       "语句是完全无害的, 因为这个语句永远不会被执行. 到目前为止, 我们只是增加了标签和" $goto
       "语句的数目. 但现在我们可以执行下列操作:")
    (Ol (Li "在每个标签前写上" $procedure ".")
        (Li "把它后面的冒号替换为分号.")
        (Li "删去每个" $goto ".")))
   (P "随后的讨论中的下面这段对话表明, van Wijngaarden清楚地理解, 到延续传递风格的变换不仅仅是一种消除标签和"
      $goto "的方法:")
   (Blockquote
    (P "MCILROY: ... 恐怕你在消除" $goto "方面走得有点太远了, 因为这实际上改变了值在时间上的存在. "
       "如果每个" $goto "都被一个过程调用取代, 那么这就意味着计算的全部历史都必须被保留下来. "
       "我对这一局限有点担心.")
    (P "VAN WIJNGAARDEN: 我猜你这么说的时候心里想的是过程调用的某种特定实现. "
       "但这种实现之所以这么困难, 只是因为你必须照顾到" $goto
       "语句. 然而, 如果你使用我设计的这个技巧, 那么你会发现程序的实际执行等价于一个语句的集合; "
       "没有任何过程会返回, 因为它总是在结束之前调用另一个过程, "
       "而所有过程的所有结尾都会位于程序的末尾: 一百万或两百万个结尾. "
       "如果有一个过程到达了结尾, 那就是全部的结束; 因此, 你可以停下来. "
       "这意味着你可以这样来实现过程: 它根本不必费心让过程能够返回. "
       "而这正是过程实现的全部困难所在. 这就是为什么这如此简单; 它和" $goto
       "完全一样, 只是换了个说法而已. " (Cites 45)))
   (P "回头看来, van Wijngaarden的报告没有使延续和延续传递风格成为计算机科学的标准概念, 这也许令人惊讶. "
      "参与他的报告的讨论的人包括Dijkstra, Hoare, McCarthy, McIlroy和Strachey, "
      "其他与会者还包括Böhm, Elgot, Landin和Nivat. 但这个想法并没有流传开来. "
      "特别地, 尽管Landin在他自己对Algol 60的处理 " (Cites 15)
      " 中提到了van Wijngaarden的变换, 但他在1970年听F. L. Morris的学术报告时却没有提及这项工作. (见"
      (Ref "sec:fl-morris") ".) 此外, Christopher Strachey从未把这项工作与Wadsworth的延续联系起来, "
      "在他本人对后者的描述 " (Cites 42 43) " 中也没有引用van Wijngaarden. (见"
      (Ref "sec:wadsworth") ".)")
   (P "报告之后的讨论揭示了van Wijngaarden与其他研究者之间深刻的哲学分歧, "
      "特别是van Wijngaarden对抽象句法的厌恶, 以及他认为真过程比函数更基本的信念. "
      "交流上更大的障碍可能是他没有说明CPS变换的动机. 按照M. D. McIlroy的说法:")
   (Blockquote
    (P "我清楚地记得那次报告是一场富有洞见的还原论的精彩表演. ... "
       "van Wijngaarden的论证清晰而令人难忘地闪耀着. ... [但是] 一个想法可以在其全部推论都没有被看到的情况下被理解, "
       "甚至它的提出者也是如此. 由于van Wijngaarden没有给出任何延续传递的实际例子, 也没有任何理论上的应用, "
       "只是把它当作证明一个孤立的, 已知的结果的技巧, 延续本身的价值并没有传达出来. " (Cites 22)))
   (P "此外, van Wijngaarden所发现的实际上是CPS变换, 而不是延续本身" --
      "他在任何地方都没有定义或者以其他方式强调延续这个实际的概念. "
      "这无疑使人难以认识到它与延续在其他场合中的出现之间的任何联系.")
   (P "看来van Wijngaarden本人也再没有使用过延续.")
   (P "关于这次报告的最后一则花絮, 是McIlroy回忆的 " (Cites 22) ":")
   (Blockquote
    (P "这次报告实际上对计算产生了一个直接而重要的后果. 受到" $goto
       "并非必要这一观念的启发, Dijkstra当晚就构造了一些没有" $goto
       "的现实程序的例子, 第二天在茶歇时把它们草草写在餐巾纸上. 在那次练习中, 他设想了一个"
       (Q "quit") "语句 (即CPL和C中的" (Code "break") ") .... "
       "那次茶歇时的闲谈后来酝酿成了计算史上最著名的致编辑的信 " (Cites 10)
       ". 所以, 当van Wijngaarden说" $goto "是不必要的 ... 时, Dijkstra把这一论点引申为"
       $goto "是不方便的. 后一个教训被记住了."))
   (H2. "A. W. Mazurkiewicz" #:id "sec:mazurkiewicz")
   (P "1969年12月, Antoni W. Mazurkiewicz (当时在华沙的Instytut Maszyn Matematycznych) "
      "向IFIP第2.2工作组 (其成员包括Strachey) 的成员分发了一篇题为"
      (Q "Proving Algorithms by Tail Functions") "的工作论文. "
      "其正式发表的版本于1970年4月投给Information and Control, 11月修改, 1971年4月发表 " (Cites 18) ".")
   (P "在这篇论文中, Mazurkiewicz处理的是一种类似自动机的算法概念, 它由一个标签的集合" $E
      ", 一个终止标签的子集" (&sube $T $E) ", 一个状态的集合" $R ", 以及一个从"
      (&c* (@ (&- $E $T)) $R) "到" (&c* $E $R) "的部分迁移函数" $gamma
      "组成. 他提出, 这样一个算法的语义 (他称之为" (Em "尾函数")
      ") 应当是满足"
      (MB (&= (appl $phi $e $x)
              (Choice0
               ((app $phi (appl $gamma $e $x)) (: (Mtext "若&nbsp;") (&notin $e $T)))
               ($x (: (Mtext "若&nbsp;") (&in $e $T))))))
      "的从" (&c* $E $R) "到" $R "的最小部分函数" $phi ".")
   (P "curry化之后, 尾函数就是一个把标签映射到命令延续的环境, "
      "正如在带有标签和" $goto "命令的命令式语言的延续语义中那样. "
      "然而, Mazurkiewicz的算法概念是一种如此受限的程序设计语言" -- "一种没有任何层次结构的语言"
      -- "以至于他的工作并没有揭示出延续的多少一般性质. "
      "例如, 其中没有哪个句法实体的意义必须是一个接受延续的函数. 此外, 如果把一个算法看作" $while "命令"
      (MB (split1 $while (&notin $e $T) $do (&:= (tu0 $e $x) (appl $gamma $e $x))) ",")
      "其中变量" $e "和" $x "分别取遍标签和状态, 那么尾函数恰好就是这个命令的直接语义.")
   (P "因此, 很难说Mazurkiewicz的工作是延续的一次发现还是一个先驱. "
      "可以肯定的是, 它启发了Wadsworth后来的工作. (见" (Ref "sec:wadsworth") ".)")
   (P "1972年, Mazurkiewicz又发表了两篇关于尾函数技术的论文 " (Cites 19 20) ".")
   (H2. "F. L. Morris" #:id "sec:fl-morris")
   (P "1970年11月, F. Lockwood Morris (当时是Stanford University的研究生, 在撰写学位论文期间于University of Essex任教) "
      "在伦敦的Queen Mary College做了一次学术报告, 题为" (Q "The Next 700 Formal Language Descriptions")
      " (影射Peter Landin的" (Q "The Next 700 Programming Languages") " " (Cites 17)
      ", 而正是Landin邀请Morris做这次报告的). 在报告中, Morris给出了一个按值调用的函数式语言的多种定义性解释器, "
      "并扩展到包含赋值和标签.")
   (P "报告时分发的讲义发表在本刊本期 " (Cites 26)
      ". 在这份讲义的最后一个解释器中, 延续被用来处理Gedanken " (Cites 35)
      " 中的那种标签和跳转. 具体地说, Morris所说的" (Em "转储")
      " (之所以这样称呼, 是因为它们是Landin的转储的抽象) 就是表达式延续, 而他所说的"
      (Em "标签值") "就是命令延续.")
   (P "与SECD机一样, 但与Morris称为"
      (Eval $prime) ", " (Eval $Prime) "和" (Eval $tprime) "的那些"
      (Q "循环") "解释器不同, 使用延续的解释器所定义的是一个按值调用的语言, "
      "而不论编写它的语言使用的是按值调用还是按名调用.")
   (P "回顾自己的工作, Morris评论道:")
   (Blockquote
    (P "我认为, 我用延续来编程的主要灵感来自Lisp 1.5 Programmer's Manual " (Cites 21)
       " 中描述的三个函数: " (Code "prop") ", " (Code "sassoc") "和" (Code "search")
       " .... 我不记得见过McCarthy或者其他任何人在编程例子中做同样的事情, 但这也许发生过. " (Cites 25)))
   (P "他认为, Snobol " (Cites 11) " 和Cogent " (Cites 34)
      " 中的失败机制也在较小程度上启发了他. 在发现延续之前, 他一直在研究Snobol的一个定义, 这个定义")
   (Blockquote
    (P "... 我记得, 只不过是把这样一个想法付诸实施: 每个函数都需要两个延续参数, "
       "一个用于成功的情形, 一个用于失败的情形. 我认为选择两个延续比只用一个更容易被认出来. " (Cites 25)))
   (P "本文作者有幸出席了Morris的报告. 那是我第一次接触到延续的使用, "
      "也第一次认识到定义性解释器有许多风格, 它们的抽象程度和循环程度各不相同. "
      "这些想法是我自己关于定义性解释器的工作 " (Cites 36) " 的起源, 而这项工作最终在很大程度上普及了延续.")
   (H2. "C. P. Wadsworth" #:id "sec:wadsworth")
   (P "我们的故事的下一段用第一人称来讲最为简单: 1970年12月访问Edinburgh University期间, "
      "我与Rod Burstall和Chris Wadsworth (当时是Oxford University的研究生) 有过一次谈话, "
      "其间我概述了Lockwood Morris在Queen Mary的学术报告. Wadsworth一领会到Morris的想法的实质, 就惊呼"
      (Q "这正是我一直在研究的东西") ".")
   (P "事实上, Wadsworth已经发现了用延续来描述标签和" $goto
      "的行为, 并且很快意识到, 这种方法也足以描述按值调用以及其他约束求值顺序的构造. "
      "但他使用的不是定义性解释器, 而是Dana Scott当时新提出的格论语义 " (Cites 39 40)
      " 中的指称定义. 用他的话来说:")
   (Blockquote
    (P "整个1969&ndash;70年, 我一直在Christopher Strachey的指导下, 尝试 [为跳转] 得到一个好的指称语义 "
       "(当时称为数学语义). 我们设计了各种" (Q "精巧")
       "的方案, 但没有一个让我们觉得是令人满意的."))
   (P "以及:")
   (Blockquote
    (P "后来我偶然看到了A. Mazurkiewicz的一篇论文 " (Cites 18)
       " ... 它给了我们所需要的火花. 我为由此产生的概念/方法创造了" (Q "continuation")
       "这个术语. " (Cites 47))
    (P "另一个火花是此前几个月 (1969&ndash;70) 的苦苦挣扎, 它使我开始" (Q "倒着思考")
       ", 尽管当时还看不出如何用指称的方式来表达它. 阅读Mazurkiewicz的论文给了我关键的洞见, "
       "它把某种困难而混乱的东西变成了如此简单的东西! 那个突然的洞见就是: 为"
       (Q "程序其余部分的意义") "引入一个概念. " (Cites 48)))
   (P "以及关于" (Q "continuations") "这个词:")
   (Blockquote
    (P "找到合适的词常常是催化剂, 对我来说就是如此. 一旦我创造了这个词, 一切都豁然开朗, "
       "其余的东西 (语义域, 语义方程, 等等) 在短短几天之内就随之而来了. "
       "有了这个词, 书写, 讨论和传播都变得容易而自然 (尽管我好几次想过, 要是有个更短的词就好了!). "
       (Cites 48)))
   (P "Wadsworth推迟了发表他关于延续的工作, 而去从事他的学位论文课题 " (Cites 46) ", 即"
      $lambda "演算的指称模型和图归约.")
   (Blockquote
    (P "除了事情被耽搁的通常原因之外 ..., Strachey认为, 一个有前途的想法在发表之前, "
       "最好先与之相处并试用一段时间" -- "这在今天 (或者当时?) 并不是主流的做法! "
       "我想, 他认为一个想法的提出者在用可能只有一时价值的结果去打扰世界之前, "
       "应当给自己一些时间去检验它, 并把它打磨得相当完善. " (Cites 48)))
   (P "最终, Strachey于1973年5月在Institut de Recherche d'Informatique et d'Automatique的一次研讨会上描述了这些想法; "
      "其书面版本由IRIA出版 " (Cites 42) ", 一个经过修订并略有扩充的版本则作为Oxford Programming Research Group的报告出现 "
      (Cites 43) ". 具体地说, 这些报告给出了一个带有标签和跳转的命令式语言的延续风格的指称定义, "
      "其中包括跳出嵌在表达式中的块的跳转. 这些文本大部分是Strachey写的, 但其背后的"
      (Q "延续方法") "要归功于Wadsworth. (尽管用作示例的语言不包括过程, 但看来Wadsworth是理解如何处理函数过程的.)")
   (H2. "J. H. Morris" #:id "sec:jh-morris")
   (P "1971年上半年, James H. Morris, Jr. (当时在University of California at Berkeley" --
      "他是F. L. Morris的远房表亲) 向Communications of the ACM投了一篇论文, "
      "其中描述了针对一种类Algol语言 (具体地说是Algol 60的一个相当大的子集) 的程序的CPS变换 " (Cites 28)
      ". 这一变换与van Wijngaarden的变换类似, 区别在于: 它描述得更详细, 避免了对嵌套块的错误处理, "
      "并且把函数过程和真过程同等对待, 而不是在一个预备步骤中把函数过程转换为真过程.")
   (P "Morris还指出, 除了消除标签和" $goto
      "之外, 这一变换还能消除那些返回复杂结果 (例如数组, 过程或标签) 的过程的出现 "
      "(假设把它应用于一个允许这类过程的更丰富的语言).")
   (P "一位审稿人认识到, 这篇论文的基本思想已经被van Wijngaarden先行提出了, 结果论文被拒. "
      "作为替代, Morris发表了一封简短的致编辑的信 " (Cites 29)
      ", 其中没有详细描述这一程序变换, 但展示了它可以用来消除返回复杂值的过程. "
      "(这封信还指出, 被变换后的程序若采用常规的基于栈的实现, 很快就会耗尽它的栈.)")
   (P "回头看来, Morris评论道:")
   (Blockquote
    (P "我实在记不起我最初发现延续方法的详细过程了. 不过, 我最初是把它构想为一种纯粹的" $lambda
       "演算技术的, 这无疑是在与Peter Landin的" $J
       "算子相处了好几年之后 (它一定也为其他发现者做好了铺垫). "
       "我费力地把这个想法翻译成了Algol 60, 以便让读者更容易理解它. " (Cites 30)))
   (H2. "M. J. Fischer" #:id "sec:fischer")
   (P "在1972年1月于新墨西哥州Las Cruces举行的ACM Conference on Proving Assertions about Programs上, "
      "Michael J. Fischer (当时在MIT) 发表了一篇题为" (Q "Lambda Calculus Schemata") "的论文 " (Cites 12)
      ". (一个最终的, 更完整的版本刊载于本刊本期 " (Cites 13)
      ".) 在这篇论文中, 他用条件表达式以及未解释的常量和原始函数扩展了按值调用的" $lambda
      "演算; 并且描述了把这个函数式语言变换为延续传递风格的一种变换.")
   (P "Fischer的目的是表明, 任意程序都可以 (通过CPS变换) 变换为一种能用栈来实现的形式, "
      "也就是说, 在一个过程执行期间分配的存储可以在该过程退出时被删除. "
      "当然, 代价 (正如J. H. Morris " (Cites 29) " 所指出的) 是栈直到程序执行结束之前都不会弹出.")
   (P "Fischer的论文值得注意, 因为它给出了关于延续的语义的第一个证明, "
      "即CPS变换在适当的意义上保持意义. 这一结果所处的设定是" $lambda
      "表达式指称闭包. (在" $lambda
      "表达式指称连续函数的指称语义设定下关于延续的意义的结果, 还要再过好几年才出现 "
      (Cites 23 37 24 38) ".)")
   (H2. "S. K. Abdali" #:id "sec:abdali")
   (P "随着Fischer " (Cites 12) " 的论文于1月, J. H. Morris " (Cites 29) " 和Reynolds " (Cites 36)
      " 的论文于8月相继问世, 到1972年底, 延续已经广为人知. 尽管如此, 此后至少还有一次发现.")
   (P "1973年2月, S. Kamal Abdali (当时是University of Wisconsin的研究生, 在撰写学位论文期间于New York University任教) "
      "在俄亥俄州Columbus举行的第一届Computer Science Conference上宣读了一篇短文. "
      "在这次报告中, Abdali描述了一种新颖的语言定义形式, 其中Algol 60程序被翻译成无类型" $lambda
      "演算. 这项工作随后被投给了第一届ACM Symposium on Principles of Programming Languages, "
      "但由于其扩展摘要没有描述对过程的任何处理而被拒. 当年夏天晚些时候, 这项工作 (包括对过程的处理) "
      "作为一份初步报告发表了 " (Cites 1) ". Abdali随后转到纽约州Troy的Rensselaer Polytechnic Institute, "
      "并于1974年在那里完成了他在Wisconsin的学位论文 " (Cites 2) ".")
   (P "据Abdali说, J. Barkley Rosser及其追随者 (包括他的学生George Petznick, 即Abdali的博士导师)")
   (Blockquote
    (P "... 认为Landin在建立Algol 60与" $lambda "演算之间的对应时所借助的对" $lambda
       "演算的扩展 " (Cites 15) ", 使得这一对应难以用来推导程序的性质. 因此, 我的任务是把程序设计构造翻译成"
       (Q "纯") "的" $lambda "演算. 例如, 赋值要用代换来建模, 而避免使用存储器, 地址以及取数和存数操作的概念. "
       (Cites 5)))
   (P "为了处理Algol 60的命令式方面, Abdali设计了一种很像CPS变换的翻译. 他说, 延续的想法 (他称之为"
      (Q "程序余部") ")")
   (Blockquote
    (P "... 是受到J. H. Morris的学位论文 " (Cites 27)
       " 的启发, 特别是试图让其中第38&ndash;39页上的纲要真正行得通. "
       "延续随后开辟了处理块结构以及跳转和标签的道路. 延续的力量和意义在克服按名调用的困难时得到了证实; "
       "这一构造是用直接延续和远程延续来阐明的, 它们分别指称调用上下文和被调用上下文. " (Cites 5)))
   (P "Abdali首次把他的程序余部与先前 (F. L. Morris和Wadsworth) 对延续的发现联系起来, "
      "是在由他的学位论文产生的已发表论文 " (Cites 3 4)
      " 中. 后来, 他在与Franz Winkler " (Cites 6) " 和David S. Wise " (Cites 7)
      " 的合作中使用了他对类Algol语言建模的方法.")
   (H2. "结论" #:id "sec:conclusion")
   (P "总之, 就本文作者所知, 延续或与之密切相关的概念于1964年由van Wijngaarden首次发现, "
      "在1970年和1971年间于各种各样的场合中" -- "无论是学术上的还是地理上的" --
      "被反复地重新发现, 此后又偶尔被重新发现.")
   (P "主要的谜团在于, 为什么van Wijngaarden的早期工作未能被广泛理解. "
      "人们可以猜测, 但不太可能确切地知道了, 特别是在Strachey (1975年5月18日) "
      "和van Wijngaarden (1987年2月7日) 相继去世之后.")
   (P "尽管如此, 延续的早期历史尖锐地提醒我们: 原创的想法很少一诞生就具有完全的一般性, "
      "而它们的交流也并不总是一件简单直接的事情.")
   (H2 "致谢")
   (P "感谢Kamal Abdali, Jaco de Bakker, Olivier Danvy, Edsger Dijkstra, Matthias Felleisen, "
      "Andrzej Filinski, Michael Fischer, Dan Friedman, Peter Landin, Antoni Mazurkiewicz, "
      "John McCarthy, Douglas McIlroy, Lockwood Morris, James Morris, Peter Naur, Dana Scott, "
      "Tom Steel, Guy Steele, Carolyn Talcott, Mads Tofte和Chris Wadsworth, "
      "他们的评论和回忆使本文得到了极大的改进.")
   (H2 "参考文献")
   (Bib
    (list "Abdali, S. Kamal. " (I "A Simple Lambda-Calculus Model of Programming Languages")
          ". AEC R &amp; D Report COO-3077-28, New York University (1973).")
    (list "Abdali, S. Kamal. " (I "A Combinatory Logic Model of Programming Languages")
          ". 博士学位论文, University of Wisconsin (1974).")
    (list "Abdali, S. Kamal. A lambda-calculus model of programming languages &mdash; I. simple constructs. "
          (I "Journal of Computer Languages") ", 1 (1976) 287&ndash;301.")
    (list "Abdali, S. Kamal. A lambda-calculus model of programming languages &mdash; II. jumps and procedures. "
          (I "Journal of Computer Languages") ", 1 (1976) 303&ndash;320.")
    (list "Abdali, S. Kamal. 给J. C. Reynolds的电子邮件. (1993年7月21日).")
    (list "Abdali, S. Kamal and Winkler, Franz. " (I "A Lambda-Calculus Model for Generating Verification Conditions")
          ". Technical Report CS-8104, Rensselaer Polytechnic Institute (1981年6月).")
    (list "Abdali, S. Kamal and Wise, David S. Standard, storeless semantics for ALGOL-style block structure and call-by-name. "
          "见Melton, Austin (编), " (I "Mathematical Foundations of Programming Semantics")
          ", Lecture Notes in Computer Science 239, Springer-Verlag, Berlin (1986) 1&ndash;19.")
    (list "Clinger, William, Friedman, Daniel P., and Wand, Mitchell. A scheme for a higher-level semantic algebra. "
          "见Nivat, Maurice and Reynolds, John C. (编), " (I "Algebraic Methods in Semantics")
          ", Cambridge University Press, Cambridge, England (1985) 237&ndash;250.")
    (list "Dijkstra, Edsger W. Recursive programming. " (I "Numerische Mathematik") ", 2 (1960) 312&ndash;318.")
    (list "Dijkstra, Edsger W. Go To statement considered harmful. " (I "Communications of the ACM")
          ", 11, 3 (1968年3月) 147&ndash;148. 致编辑的信.")
    (list "Farber, David J., Griswold, Ralph E., and Polonsky, Ivan P. SNOBOL, a string manipulation language. "
          (I "Journal of the ACM") ", 11, 1 (1964年1月) 21&ndash;30.")
    (list "Fischer, Michael J. Lambda calculus schemata. 见"
          (I "Proceedings of an ACM Conference on Proving Assertions about Programs") " (1972) 104&ndash;109.")
    (list "Fischer, Michael J. Lambda-calculus schemata. " (I "Lisp and Symbolic Computation")
          ", 6, 3/4 (1993) 257&ndash;285. 刊于本期.")
    (list "Landin, Peter J. The mechanical evaluation of expressions. " (I "The Computer Journal")
          ", 6, 4 (1964年1月) 308&ndash;320.")
    (list "Landin, Peter J. A correspondence between ALGOL 60 and Church's lambda-notation. "
          (I "Communications of the ACM") ", 8, 2&ndash;3 (1965年2月&ndash;3月) 89&ndash;101 and 158&ndash;165.")
    (list "Landin, Peter J. " (I "A Generalization of Jumps and Labels")
          ". Report, UNIVAC Systems Programming Research (1965年8月29日).")
    (list "Landin, Peter J. The next 700 programming languages. " (I "Communications of the ACM")
          ", 9, 3 (1966年3月) 157&ndash;166.")
    (list "Mazurkiewicz, Antoni W. Proving algorithms by tail functions. " (I "Information and Control")
          ", 18, 3 (1971年4月) 220&ndash;226.")
    (list "Mazurkiewicz, Antoni W. Iteratively computable relations. "
          (I "Bulletin de l'Acad&eacute;mie Polonaise des Sciences S&eacute;rie des Sciences Math&eacute;matiques, Astronomiques et Physiques")
          ", 20, 9 (1972) 793&ndash;798.")
    (list "Mazurkiewicz, Antoni W. Recursive algorithms and formal languages. "
          (I "Bulletin de l'Acad&eacute;mie Polonaise des Sciences S&eacute;rie des Sciences Math&eacute;matiques, Astronomiques et Physiques")
          ", 20, 9 (1972) 799&ndash;803.")
    (list "McCarthy, John " (I "et al") ". " (I "LISP 1.5 Programmer's Manual")
          ". MIT Press, Cambridge, Massachusetts (1962).")
    (list "McIlroy, M. Douglas. 给J. C. Reynolds的电子邮件. (1993年7月14日).")
    (list "Milne, Robert. " (I "The Formal Semantics of Computer Languages and their Implementations")
          ". 博士学位论文, Oxford University (1974). Report PRG-13 and Technical Microfiche TCF-2.")
    (list "Milne, Robert and Strachey, Christopher. " (I "A Theory of Programming Language Semantics")
          ". Chapman and Hall, London (1976). 共两卷. 亦由John Wiley, New York出版.")
    (list "Morris, F. Lockwood. 给J. C. Reynolds的电子邮件. (1993年7月13日).")
    (list "Morris, F. Lockwood. The next 700 formal language descriptions. " (I "Lisp and Symbolic Computation")
          ", 6, 3/4 (1993) 249&ndash;256. 原稿日期为1970年11月.")
    (list "Morris, Jr., James H. " (I "Lambda-Calculus Models of Programming Languages")
          ". 博士学位论文, MIT (1968年12月). Report No. MAC-TR-57.")
    (list "Morris, Jr., James H. Eliminating non-local transfers from ALGOL-like languages. (1971). 未发表.")
    (list "Morris, Jr., James H. A bonus from van Wijngaarden's device. " (I "Communications of the ACM")
          ", 15, 8 (1972年8月) 第773页.")
    (list "Morris, Jr., James H. 给J. C. Reynolds的电子邮件. (1993年7月22日).")
    (list "Naur, Peter. The design of the GIER ALGOL compiler, part I. " (I "BIT")
          ", 3 (1963) 124&ndash;140. 重印于Goodman, Richard (编), " (I "Annual Review in Automatic Programming")
          ", Vol. 4, Pergamon Press, Oxford (1964) 49&ndash;85.")
    (list "Naur, Peter " (I "et al") ". Report on the algorithmic language ALGOL 60. "
          (I "Communications of the ACM") ", 3, 5 (1960年5月) 299&ndash;314.")
    (list "Naur, Peter " (I "et al") ". Revised report on the algorithmic language ALGOL 60. "
          (I "Communications of the ACM") ", 6, 1 (1963年1月) 1&ndash;17.")
    (list "Reynolds, John C. An introduction to the COGENT programming system. 见"
          (I "Association for Computing Machinery Proceedings of the 20th National Conference") " (1965) 422&ndash;436.")
    (list "Reynolds, John C. GEDANKEN &ndash; a simple typeless language based on the principle of completeness and the reference concept. "
          (I "Communications of the ACM") ", 13, 5 (1970年5月) 308&ndash;319.")
    (list "Reynolds, John C. Definitional interpreters for higher-order programming languages. 见"
          (I "Proceedings of the ACM Annual Conference") " (1972) 717&ndash;740.")
    (list "Reynolds, John C. On the relation between direct and continuation semantics. "
          "见Loeckx, Jacques (编), " (I "Automata, Languages and Programming")
          ", Lecture Notes in Computer Science 14, Springer-Verlag, Berlin (1974) 141&ndash;156.")
    (list "Reynolds, John C. Semantics of the domain of flow diagrams. " (I "Journal of the ACM")
          ", 24, 3 (1977年7月) 484&ndash;503.")
    (list "Scott, Dana S. Outline of a mathematical theory of computation. 见"
          (I "Proceedings of the Fourth Annual Princeton Conference on Information Sciences and Systems")
          " (1970) 169&ndash;176.")
    (list "Scott, Dana S. " (I "Outline of a Mathematical Theory of Computation")
          ". Technical Monograph PRG-2, Oxford University Computing Laboratory (1970年11月).")
    (list "Steele Jr., Guy Lewis and Sussman, Gerald Jay. " (I "LAMBDA: The Ultimate Imperative")
          ". AI Memo 353, Massachusetts Institute of Technology (1976年3月10日).")
    (list "Strachey, Christopher. A mathematical semantics which can deal with full jumps. 见"
          (I "Th&eacute;orie des Algorithmes, des Langages et de la Programmation")
          ", IRIA (INRIA), Rocquencourt, France (1973) 175&ndash;191.")
    (list "Strachey, Christopher and Wadsworth, Christopher P. "
          (I "Continuations, A Mathematical Semantics for Handling Full Jumps")
          ". Technical Monograph PRG-11, Oxford University Computing Laboratory (1974年1月).")
    (list "Sussman, Gerald Jay and Steele Jr., Guy Lewis. " (I "SCHEME: An Interpreter for Extended Lambda Calculus")
          ". AI Memo 349, Massachusetts Institute of Technology (1975年12月).")
    (list "van Wijngaarden, Adriaan. Recursive definition of syntax and semantics. 见Steel, Jr., T. B. (编), "
          (I "Formal Language Description Languages for Computer Programming")
          ", North-Holland, Amsterdam (1966) 13&ndash;24.")
    (list "Wadsworth, Christopher P. " (I "Semantics and Pragmatics of the Lambda-Calculus")
          ". 博士学位论文, Oxford University (1971年9月).")
    (list "Wadsworth, Christopher P. 给Amr A. Sabry的电子邮件. (1992年12月24日).")
    (list "Wadsworth, Christopher P. 给J. C. Reynolds的电子邮件. (1993年7月22日)."))
   ))
