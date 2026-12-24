#lang racket
(provide rabbit_p8)
(require "rabbit_defs.rkt")
(define rabbit_p8
  (list
   (PageHead "22")
   (P (Code "(SUBST-CANDIDATE ARG VAR BOD)") "是一个谓词, 它为真, 当且仅当在体"
      (Code "BOD") "中尝试将变量" (Code "VAR") "代换为参数" (Code "ARG")
      "看起来是合法的. 这个谓词" (Em "非常保守")
      ", 因为没有从糟糕的选择中撤回的设施. 决策基于以下条件作出:")
   (P "[1] 必须没有对该变量的" (Code "ASET")
      "引用. (这过于严格, 但是要正确地检查是复杂的, 而在实践中几乎没有什么差别.)")
   (P "[2] 以下三个条件之一必须成立:")
   (P "[2a] 对该变量至多有一个引用. (具有可能的副作用的代码不能被重复. "
      "例外情况是存在的, 例如, 如果有两个引用, 分别在一个" (Code "IF")
      "的两个分枝中, 以至于只有一个可以被执行. 这很难检测, "
      "而放宽这一限制很可能不值得.)")
   (P "[2b] 参数是常量或者变量. (这总是安全的, "
      "因为常量或者变量的开销不会比引用它所取代的变量的开销更糟.)")
   (P "[2c] 参数是一个" (Code "LAMBDA") "表达式, 并且以下二者之一成立:")
   (P "[2c1] 有不多于一个引用. (这里再次测试这一点, 是因为" (Code "SUBST-CANDIDATE")
      "中存在调试开关, 它们可以独立地控制各种测试, 以帮助定位bug.)")
   (P "[2c2] 该" (Code "LAMBDA") "表达式的体是一个组合, 其所有后代都是常量或者变量, "
      "并且该组合的参数数目 (不算函数) 不超过该" (Code "LAMBDA")
      "表达式所接受的参数数目. (这里的想法是, 将" (Code "LAMBDA")
      "表达式代换到某个组合的函数位置, "
      "之后将使得可以归约为一个不比原来的组合更糟的组合. 如果对变量" (Code "VAR")
      "的引用出现在" (Code "BOD")
      "内函数位置以外的地方, 那么这个测试是一个糟糕的启发式规则, "
      "因为那样就会制作数个闭包而不是一个, 但是对于通常由宏展开所产生的代码, "
      "它是非常好的. 回想起来, 或许" (Code "ENV-ANALYZE") "应该在" (Code "READ-REFS")
      "和" (Code "WRITE-REFS") "之外维护第三个属性, 例如称为" (Code "NON-FN-REFS")
      ". 它将是" (Code "READ-REFS") "中出现在组合的函数位置以外的地方的那个子集. 那么"
      (Code "SUBST-CANDIDATE") "就可以使用这一信息. 或者, " (Code "META-SUBSTITUTE")
      "可以在遍历体的结点树时跟踪一个变量是否在函数位置被遇到, "
      "而对于不在这种位置且具有多于一个引用的变量, 拒绝将其代换为" (Code "LAMBDA")
      "表达式. 然而, 这又可能会阻碍其他的优化.)")
   (Listing "22")
   (PageHead "23")
   (P (Code "REANALYZE1") "对给定的结点调用" (Code "PASS1-ANALYZE") ". 参数" (Code "T")
      "意味着优化处于生效状态, 所以必须在" (Code "ENV-ANALYZE") "和"
      (Code "TRIV-ANALYZE") "之后调用" (Code "EFFS-ANALYZE") " (" (Code "EFFS-ANALYZE")
      "的信息只被优化器使用). 参数" (Code "*REANALYZE*")
      "规定是否应该强制对所有后代结点进行重新分析, "
      "或者对当前结点的重新分析是否就足够了. 这个变量通常包含符号" (Code "ONCE")
      ", 意味着只重新分析当前结点. " (Code "META-EVALUATE")
      "通常会确保, 在分析一个结点之前, 其所有的后代结点都已被分析. 因此, "
      "最初的第1趟分析是增量地发生的, 与元求值过程交织在一起.")
   (P "开关" (Code "*REANALYZE*") "可以被设置为符号" (Code "ALL")
      ", 以强制在分析结点本身之前重新分析该结点的所有后代. "
      "提供这种能力是为了测试优化器中的某些bug. 如果增量分析由于某种原因而失败, "
      "那么后代结点可能就不会包含正确的信息 (例如, 它们的信息槽可能是空的!). "
      (Code "ALL") "设置确保得到一致的分析. 如果优化器的行为因" (Code "*REANALYZE*")
      "包含的是" (Code "ONCE") "还是" (Code "ALL")
      "而不同, 那么就牵涉到增量分析的问题. 这个开关对于隔离这样的bug一直非常有用.")
   (P "接下来的一组函数是" (Code "META-SUBSTITUTE")
      "的实用工具, 它们与副作用的集合打交道.")
   (P (Code "EFFS-INTERSECT") "取两个副作用集合的交. 它就像" (Code "INTERSECT")
      "一样, 只不过它也知道两个特殊的集合" (Code "ANY") "和" (Code "NONE") ".")
   (P (Code "EFFECTLESS") "是对于空的副作用集合为真的谓词.")
   (P (Code "EFFECTLESS-EXCEPT-CONS") "是对于除了可能有" (Code "CONS")
      "副作用之外为空的副作用集合为真的谓词.")
   (P (Code "PASSABLE") "接受一个结点和两个副作用的集合, 后者应该是来自某个其他结点的"
      (Code "EFFS") "和" (Code "AFFD") "集合. " (Code "PASSABLE")
      "是一个谓词, 如果给定的结点 (在标准的求值顺序中, 它原本先于第二个结点) "
      "可以合法地推迟到第二个结点被求值之后, 那么它就为真. 也就是说, 它为真, "
      "当且仅当在代换过程中第一个结点可以" (Q "越过") "第二个结点.")
   (Listing "23")
   (PageHead "24")
   (P (Code "META-SUBSTITUTE") "接受结点树" (Code "ARG") ", 变量名" (Code "VAR")
      ", 以及另一棵结点树" (Code "BOD") ", 并在任何可能的地方将" (Code "BOD") "内"
      (Code "VAR") "的出现代换为" (Code "ARG")
      "的副本. 这个过程的复杂性几乎完全来自于确定" (Q "任何可能的地方") "的范围的必要性.")
   (P (Code "META-SUBSTITUTE") "仅仅将" (Code "ARG") "的" (Code "EFFS") "和"
      (Code "AFFD") "槽展开, 以使其易于引用, 进行一项错误检查, 然后将责任推给内部的"
      (Code "LABELS") "例程" (Code "SUBSTITUTE") ", 由它来做真正的工作.")
   (P (Code "SUBSTITUTE") "在结点树的结构上递归. 在每个结点, 它首先检查" (Code "VAR")
      "是否在该结点的" (Code "REFS") "集合中. 这纯粹是一个效率上的hack: 如果"
      (Code "VAR") "不在这个集合中, 那么它就不可能出现在树中该结点之下的任何地方, 所以"
      (Code "SUBSTITUTE") "可以省去对结点树的该部分进行完整的递归搜索的工作.")
   (P (Code "SUBSTITUTE") "还与" (Code "META-EVALUATE")
      "合谋, 玩了另一个效率上的花招来节省工作. 每当" (Code "SUBSTITUTE") "实际上将"
      (Code "VAR") "的一个出现替换为" (Code "ARG") "的一个副本时, " (Code "ARG")
      "的这个副本的" (Code "METAP") "标志将会被关闭 (设置为" (Code "NIL") "). 接着"
      (Code "SUBSTITUTE") "沿着结点树向上传播" (Code "METAP")
      "标志; 当一个结点的所有子结点都已应用过" (Code "SUBSTITUTE") "之后, 如果当前结点的"
      (Code "METAP") "标志仍是设置着的, 那么就将其设置为子结点的标志的" (Code "AND")
      ". 因此, 任何在其下方发生过代换的结点, 其" (Code "METAP")
      "标志都将被重置. 更切中要点的是, 任何在代换之后其" (Code "METAP")
      "标志仍然设置着的结点, 其下方都没有发生过代换. 于是在尝试过所有的代换之后, "
      "可以将" (Code "META-EVALUATE") "应用于" (Code "BOD") " (这发生在"
      (Code "META-COMBINATION-LAMBDA") "中), 而" (Code "META-EVALUATE")
      "将只需要重新考察" (Code "BOD")
      "中已经改变的那些部分. 特别地, 如果没有代换成功, 那么" (Code "META-EVALUATE")
      "将根本不需要重新考察" (Code "BOD") ".")
   (P "如果该变量在该结点处或其之下被引用, 那么就根据结点的类型分成各种情形.")
   (P "对于" (Code "CONSTANT") ", 不需要采取行动.")
   (P "对于" (Code "VARIABLE") ", 除非该变量匹配" (Code "VAR")
      ", 否则不采取行动; 在匹配的情形下, 该结点被擦除, 并制作" (Code "ARG")
      "的一个副本取而代之返回. 原来的" (Code "ARG") "的" (Code "SUBSTP") "槽被设置为给"
      (Code "META-COMBINATION-LAMBDA")
      " (见其说明) 的一个标志, 以让它知道至少有一次代换成功了.")
   (P "对于" (Code "LAMBDA") ", 只有在" (Code "ARG") "除了可能的" (Code "CONS")
      "之外没有副作用的情况下, 才能在体中进行代换. 这是因为" (Code "LAMBDA")
      "表达式的求值 (以产生闭包) 并不必然会在正确的时间导致" (Code "ARG")
      "中的副作用的求值. " (Code "LAMBDA") "作为" (Code "COMBINATION")
      "中的函数而出现的特殊情形, 在下面单独处理.")
   (P "对于" (Code "IF") ", 会尝试在谓词中进行代换. 只有当" (Code "ARG")
      "可以越过谓词时, 才会在另外两棵子树中尝试代换. {译注: 这个条件还不够. 如果"
      (Code "ARG") "有副作用, 而" (Code "VAR")
      "只出现在一个分支中, 那么代换之后, 走另一个分支时副作用就不会发生. 例如, "
      "在ITS上运行的RABBIT 571将"
      (Code "(LAMBDA (P) ((LAMBDA (X) (IF P X 0)) (PRINT 'A)))") "优化为"
      (Code "(LAMBDA (P) (IF P (PRINT 'A) '0))") ".}")
   (P "对于" (Code "ASET'") "或" (Code "CATCH") ", 会尝试在体中进行代换. 对于"
      (Code "LABELS") "也是如此, 但是还会尝试在带标签的函数定义中进行代换.")
   (Listing "24")
   (PageHead "24.1")
   (P "最为复杂的情形是" (Code "COMBINATION") ". 首先确定 (在变量" (Code "X") "中) "
      (Code "ARG") "是否能够正确地越过该组合的" (Em "所有") "参数. (除非可以越过"
      (Em "所有") "参数, 否则不可能代换进" (Em "任何")
      "参数, 因为此时尚未决定以何种顺序来对它们求值. 这一决策是下面的"
      (Code "CONVERT-COMBINATION")
      "的自由选择.) 如果可以, 那么就尝试在除了函数本身以外的所有参数中进行代换. "
      "然后区分两种函数. 如果它不是" (Code "LAMBDA") ", 那么就使用对" (Code "SUBSTITUTE")
      "的直接的递归调用. 如果是, 那么就尝试在该" (Code "LAMBDA") "的" (Em "体") "中 ("
      (Em "而不是") "在该" (Code "LAMBDA") "本身中; 在" (Code "LAMBDA") "中进行代换需要"
      (Code "ARG") "是" (Code "EFFECTLESS-EXCEPT-CONS")
      "的, 但是在这种特殊情形下, 我们知道该" (Code "LAMBDA")
      "表达式将会立即被调用, 所以即便" (Code "ARG") "具有副作用也没有关系) 进行代换.")
   (Listing "24.1")
   (PageHead "25")
   (P (Code "COPY-CODE") "被" (Code "META-SUBSTITUTE")
      "用来制作表示代码的结点树的副本. 它以恰当的额外参数来调用" (Code "COPY-NODES") ".")
   (P (Code "COPY-NODES") "做真正的工作. 参数" (Code "ENV") "类似于" (Code "ALPHATIZE")
      "所接受的参数" (Code "ENV") ". 然而, " (Code "COPY-NODES") "并不在" (Code "ENV")
      "中查找变量; 维护" (Code "ENV") "只是为了将其安装在新结点中以供调试. 参数"
      (Code "RNL") "是变量的" (Q "重命名列表")
      ". 当复制一个绑定变量的结点时, 会为副本创建新的变量. " (Code "RNL")
      "提供了从原来的代码中的" (Em "生成的")
      "名字到副本中的生成的名字的映射 (与此相对的是" (Code "ENV") ", 它将" (Em "用户")
      "名映射到副本中的生成的名字). 因此, 当复制一个" (Code "LAMBDA")
      "结点时, 会生成新的名字, 并使用" (Code "PAIRLIS") "将新名字与旧结点的"
      (Code "LAMBDA\\VARS") "配对, 将新的序对添加到" (Code "RNL") ".")
   (P "一个有助于调试的巧妙花招是, 新名字是通过将旧名字用作" (Code "GENTEMP")
      "的参数来生成的. 以这种方式, 生成的变量的名字包含了它是如何创建的历史. 例如, "
      (Code "VAR-34-73-156") "是通过复制绑定" (Code "VAR-34-73") "的" (Code "LAMBDA")
      "结点而创建的, 而后者又是从绑定" (Code "VAR-34") "的结点复制而来的. "
      (Code "CATCH") "和" (Code "LABELS") "变量的副本也以相同的方式生成.")
   (P "大的" (Code "EQCASE") "处理不同类型的结点. 然后将结果给予" (Code "NODIFY")
      ", 即与为" (Code "ALPHATIZE") "创建结点的例程相同的例程. 回忆一下, "
      (Code "NODIFY") "将" (Code "METAP") "槽初始化为" (Code "NIL")
      "; 随后而来的下一次元求值将会导致在新的副本上进行第1趟分析.")
   (P "请特别注意, " (Code "LAMBDA") "结点的" (Code "UVARS") "列表被" (Em "复制")
      "了, 其原因与" (Code "ALPHA-LAMBDA") "制作副本的原因相同: "
      (Code "META-COMBINATION-LAMBDA") "可能会破坏性地更改它.")
   (Listing "25")
   (PageHead "26")
   (P "接下来的几个函数处理由第1趟所产生, 分析和优化的结点树, "
      "将其转换为另一种表示. 这种新的表示是一种与结点树非常相似的树结构, "
      "但是具有用于第2趟分析的不同部件. 我们将其称为" (Q "cnode树") ". " (Q "c") "代表"
      (Q "Continuation-passing style") " (延续传递风格): "
      "因为转换过程将结点树变换为一种使用延续传递来表示程序内的控制流和数据流的形式.")
   (P "我们定义了一集用于构造cnode树的新数据类型. " (Code "CNODE") "数据类型类似于"
      (Code "NODE") "数据类型; 其中一个部件" (Code "CFORM")
      "包含一个变体结构, 它特定于该" (Code "CNODE") "所表示的编程构造.")
   (P "类型" (Code "CVARIABLE") ", " (Code "CLAMBDA") ", " (Code "CIF") ", "
      (Code "CASET") ", " (Code "CLABELS") "和" (Code "CCOMBINATION")
      "大致对应于第1趟中与它们相对的不带C的类型.")
   (P "类型" (Code "TRIVIAL") "被用来表示在第1趟中由" (Code "TRIV-ANALYZE")
      "指定为平凡的 (" (Code "TRIVP") "槽 = " (Code "T") ") 代码片段; " (Code "NODE")
      "部件就是该平凡代码的第1趟结点树. "
      "这是第1趟的结点树的一部分在转换过程中幸存下来并在第2趟中使用的唯一情形.")
   (P (Code "CONTINUATION") "就像" (Code "CLAMBDA") "一样, 只不过它只有一个约束变量"
      (Code "VAR") ". 这个变量永远不可能出现在" (Code "CASET") "中, 所以"
      (Code "CONTINUATION") "类型没有" (Code "ASETVARS") "槽; 所有其他的槽都类似于"
      (Code "CLAMBDA") "结构中的那些.")
   (P (Code "RETURN") "结构就像" (Code "CCOMBINATION") "一样, 只不过"
      (Code "CCOMBINATION") "可以调用一个" (Code "CLAMBDA")
      ", 后者可以接受任意数目的参数, 而" (Code "RETURN") "只可以在单个值上调用一个"
      (Code "CONTINUATION") ". 因此, " (Code "RETURN") "没有" (Code "CCOMBINATION") "的"
      (Code "ARGS") "槽 (它是一个cnode的列表), 取而代之的是两个槽" (Code "CONT") "和"
      (Code "VAL") ", 每个都是一个cnode.")
   (P "(回想起来, 这多少是一个设计错误. 其动机是, 作为语言的基本语义的结果, "
      "闭包的世界可以被二分为" (Code "LAMBDA") "闭包和延续闭包: 一个世界被用来将值"
      (Q "向下") "传递到函数之中, 而另一个被用来将值从函数中" (Q "向上")
      "传递. 组合也可以类似地二分, "
      "而我认为在数据类型中反映这种区分以强制执行这种二分并进行错误检查会是有用的. "
      "然而, 事实证明, 第2趟中有大量的代码必须写两次, 每个" (Q "世界")
      "各一次, 因为所涉及的数据类型是不同的. 如果为" (Code "CLAMBDA") "和"
      (Code "CONTINUATION")
      "使用单一的结构, 带有一个额外的槽来标志它是哪一种, 那会更好. "
      "那么第2趟中的大多数代码就可以在这个结构上操作, 而不管它属于哪个" (Q "世界")
      ", 在意这一点的代码则可以检查该标志.)")
   (Listing "26")
   (PageHead "27")
   (P (Code "CNODIFY") "之于cnode树, 正如" (Code "NODIFY") "之于结点树. 它接受一个"
      (Code "CFORM") ", 并在其周围包裹一个" (Code "CNODE") "结构.")
   (P (Code "CONVERT") "是转换过程的主函数; 它由" (Code "COMPILE") "在第1趟的结果 ("
      (Code "META-VERSION") ") 上调用. " (Code "CONVERT")
      "根据要转换的结点的类型进行分派, 往往会调用某个专家, "
      "而该专家可能会递归地回调它以转换子结点. " (Code "CONT") "可以是一个cnode, 或者"
      (Code "NIL") ". 如果它是一个cnode, 那么该cnode就是一个延续的代码, "
      "这个延续要接收由待转换的代码所产生的值作为其值. 也就是说, 当" (Code "CONVERT")
      "完成为给定结点 (" (Code "CONVERT") "的第一个参数) 产生代码时, 实际上就创建了一个"
      (Code "RETURN") ", 它导致所生成的代码的值被返回给由" (Code "CONT") " ("
      (Code "CONVERT") "的第二个参数) 所表示的代码. 有时候这个" (Code "RETURN")
      " cnode是显式创建的 (例如对于" (Code "CONSTANT") "和" (Code "VARIABLE")
      "结点), 有时候则只是隐式的, 通过将" (Code "CONT") "向下传递给一个专家转换器.")
   (P "如果第1趟进行了优化, 那么" (Code "MP") "是" (Code "T") ", 否则是" (Code "NIL")
      ". 这个参数只是为了调试的目的: " (Code "CONVERT") "将其与第1趟结点的"
      (Code "METAP") "槽进行比较, 以便检测增量优化和分析过程的任何失败. "
      (Code "CONVERT") "还作出其他一些一致性检查.")
   (Listing "27")
   (PageHead "28")
   (P (Code "MAKE-RETURN") "接受一个" (Code "CFORM") " (类型" (Code "TRIVIAL") ", "
      (Code "CVARIABLE") ", ...之一) 和一个延续, 并构造将" (Code "CFORM")
      "的值恰当地返回给该延续的代码. 首先将" (Code "CFORM") "给予" (Code "CNODIFY")
      ". 如果延续事实上是" (Code "NIL")
      " (意味着没有), 那么就返回这个新的cnode; 否则就构造一个" (Code "RETURN") " cnode.")
   (P (Code "CONVERT-LAMBDA-FM") "接受一个" (Code "LAMBDA") "结点, 并将其转换为一个"
      (Code "CLAMBDA") " cnode. 两者是同构的, 只不过引入了一个额外的变量作为"
      (Code "CLAMBDA") "的额外的第一个形参. 概念上说, 当该" (Code "CLAMBDA")
      "在运行时被调用时, 这个变量将被绑定到一个延续; 这个延续就是意图要接收该"
      (Code "CLAMBDA") "的体的值的延续. 这是通过创建一个新的变量名" (Code "CONT-nnn")
      "来完成的, 它被添加到lambda变量之中. 从它制作出一个新的" (Code "CVARIABLE")
      "结点, 而当" (Code "LAMBDA") "结点的体要被递归地转换时, 将其作为延续给予"
      (Code "CONVERT") ".")
   (P (Code "CNAME") "参数被" (Code "CONVERT-COMBINATION")
      "用于一个特殊的优化技巧, 将在下面描述.")
   (P (Code "CONVERT-IF") "区分数种情形, 以简化转换后的代码. 首先, 如果整个" (Code "IF")
      "结点是平凡的, 那么可以为其创建一个简单的" (Code "CTRIVIAL")
      "结点. 否则, 一般的策略是生成将给定的延续绑定到一个变量并对谓词求值的代码. "
      "这个谓词接收一个延续, 该延续将考察所得到的值 (以一个" (Code "CIF")
      "), 然后执行后件或者备选项, 它们都使用该约束变量作为延续来转换. "
      "将原来的延续绑定到一个变量的原因是, 如果将其用于对" (Code "CONVERT")
      "的两次分开的调用, 那么它就会被重复, 从而导致为其生成重复的代码. "
      "这种一般策略的示意图是:"
      (CodeB "NODE = (IF a b c)   and   CONT = k   becomes

((CLAMBDA (q)
   (RETURN (CONTINUATION (p)
             (CIF p
                  (RETURN q b)
                  (RETURN q c)))
           a))
 k)")
      "现在有两种特殊情形容许简化. 首先, 如果给定的延续已经是一个cvariable, "
      "那么就没有理由创建一个新的来绑定它. 这消除了外层的" (Code "CCOMBINATION") "和"
      (Code "CLAMBDA") ". 其次, 如果谓词" (Code "a") "是平凡的 (但是整个" (Code "IF")
      "不是, 因为后件" (Code "b") "或者备选项" (Code "c") "是非平凡的), 那么绑定"
      (Code "p") "的" (Code "CONTINUATION") "就是不必要的.")
   (Listing "28")
   (PageHead "29")
   (P "所有这些是这样完成的. 首先, 如果有必要, " (Code "CVAR") "和" (Code "PVAR")
      "被绑定到生成的名字, " (Code "CVAR") "用于绑定延续, 而" (Code "PVAR")
      "用于绑定谓词的值. 然后, " (Code "ICONT") "和" (Code "IPRED") " (" (Q (Code "I"))
      "是" (Q "internal")
      " (内部) 的助记符) 分别被绑定到用于后件和备选项的两次转换以及用于" (Code "CIF")
      "的谓词的cnode. 接着, " (Code "CIF") "被绑定到" (Code "CIF")
      "代码的cnode, 包括后件和备选项的转换. 最后, 使用" (Code "FOO") "作为中间媒介, "
      (Code "CONVERT-IF")
      "首先有条件地安排非平凡谓词的转换, 然后有条件地安排非cvariable的延续的绑定. "
      "所有这一切的结果作为原来的" (Code "IF") "结点的最终转换而返回.")
   (P (Code "CONVERT-ASET") "相当直接, 只不过和" (Code "IF") "结点一样, 对平凡的结点 (由"
      (Code "TRIVP") "槽确定) 作了特殊处理.")
   (P (Code "CATCH") "构造可以被看成是用户在" (Q (Code "LAMBDA") "世界") "和"
      (Q "延续世界") "之间的唯一接口. " (Code "CONVERT-CATCH")
      "以这样一种方式来安排其转换, 以完全消除" (Code "CATCH") ". 因为"
      (Code "CONTINUATION")
      " cnode为所涉及的延续提供了显式的表示, 所以在这个层次上没有必要拥有一种显式的"
      (Code "CCATCH") "之类的cnode. 一般的想法是:"
      (CodeB "NODE = (CATCH a b)   and   CONT = k   becomes

((CLAMBDA (q)
   ((CLAMBDA (a) (RETURN q b))
    (CLAMBDA (*IGNORE* V) (RETURN q V))))
 k)")
      "在给定的延续" (Code "k") "已经是一个cvariable的情形下, 不需要将其绑定到一个新的"
      (Code "q") ". 请注意 (经过重命名的) 用户catch变量" (Code "a") "被绑定到一个"
      (Code "CLAMBDA") ", 它忽略其自己的延续, 并将参数" (Code "V") "返回给该"
      (Code "CATCH") "的延续. 因此, 用户变量" (Code "a") "并不是被绑定到一个实际的"
      (Code "CONTINUATION") ", 而是被绑定到一个小小的" (Code "CLAMBDA") ", 它在"
      (Code "CLAMBDA") "世界和" (Code "CONTINUATION") "世界之间恰当地进行对接. "
      (Code "CVAR") "和" (Code "ICONT") "的用法类似于它们在" (Code "CONVERT-IF")
      "中的用法.")
   (Listing "29")
   (PageHead "30")
   (P (Code "CONVERT-LABELS") "简单地转换所有带标签的函数定义, 每个都使用" (Code "NIL")
      "作为延续. 这反映了这样一个事实, 即没有代码直接接收闭合这些定义的结果; 相反, "
      "它们只是成为环境的一部分. " (Code "LABELS") "的体使用给定的延续来转换.")
   (P "为了使第2趟分析和代码生成器简单得多, 禁止在由" (Code "LABELS") "绑定的变量上使用"
      (Code "ASET'") ". "
      "这是由RABBIT所强加的任意限制 (出于我这方面的懒惰以及想要专注于更加重要的问题的愿望), "
      "而不是SCHEME语言所固有的. 这一限制在实践中不会被注意到, " "因为人们根本就很少使用"
      (Code "ASET'") ", 更不用说在" (Code "LABELS") "变量上了.")
   (P (Code "COMBINATION")
      "结点的转换是所有情形中最为复杂的. 首先, 平凡的组合就直接成为一个" (Code "TRIVIAL")
      " cnode. 否则, 总体的想法是, 每个参数都被转换, "
      "而给予该转换的延续是所有后续参数的转换. 最后一个参数的转换所使用的延续, "
      "会使用所生成的延续的所有约束变量来执行函数对参数的调用. "
      "最终的结果是这样一段代码, 它对一个参数求值, 将一个变量绑定到结果, "
      "对下一个参数求值, 等等, 最后使用这些结果来执行函数调用.")
   (P "为了简化所生成的代码, 参数被划分为两类. 一类由平凡的参数和" (Code "LAMBDA")
      "表达式构成 (这个类恰恰就是 " (Cite "Imperative") " 中所定义的" (Q "可平凡求值")
      "的表达式的类), 而另一类由剩余的参数构成. "
      "如一般理论中那样使用相继的延续所进行的相继转换, 只在后一类参数上执行. "
      "可平凡求值的表达式则连同非平凡参数值的约束变量一起, "
      "被包含在最终的函数调用之中. 例如, 我们可能会有这样的东西:"
      (CodeB "NODE = (FOO (CONS A B) (BAR A) B (BAZ B))   and   CONT = k   becomes

(RETURN (CONTINUATION (x)
          (RETURN (CONTINUATION (y)
                    (FOO k (CONS A B) x B y))
                  (BAZ B)))
        (BAR A))")
      "其中" (Code "FOO") ", " (Code "(CONS A B)") "和" (Code "B") "是平凡的, 但是"
      (Code "(BAR A)") "和" (Code "(BAZ B)") "不是.")
   (Listing "30")
   (PageHead "31")
   (P "两类的分离由外层的" (Code "DO") "循环来完成. " (Code "DELAY-FLAGS")
      "是一个由标志构成的列表, 描述了代码是否由于是可平凡求值的而可以被" (Q "延迟")
      " (不使用串接起来的延续进行转换). 三个" (Code "DO") "循环中的内层循环 (它在变量"
      (Code "A") ", " (Code "D") "和" (Code "Z") "上循环, " (Em "而不是") (Code "A") ", "
      (Code "D") "和" (Code "F") "!) 接着使用" (Q "被延迟")
      "的参数和所生成的延续变量来构造最终的函数调用. "
      "用于变量的名字是相应结点的名字, 它们由" (Code "NODIFY") "生成. 最后, 中间的"
      (Code "DO") "循环 (它最后执行, 因为" (Q "内层") "的" (Code "DO") "循环出现在"
      (Q "中间") "循环的初始化中, 而不是其体中) 生成串接起来的延续, "
      "以相反的顺序转换不可延迟的参数, 以便由内而外地生成转换的结果.")
   (P "其净效果是, 非平凡的参数从左到右求值, 而平凡的参数也是如此 (碰巧的是, "
      "这是由于MacLISP的语义), 但是两类是混合在一起的. "
      "这就是RABBIT利用SCHEME语义的地方, 该语义规定组合的参数可以以任何顺序求值. "
      "这也是" (Code "CHECK-COMBINATION-PEFFS") "试图检测违反这条规则的情况的原因.")
   (P "一个特殊的技巧是, 如果给定的延续是一个变量, 而组合具有形式"
      (Code "((LAMBDA ...) ...)") ", 那么就安排使用给定的延续作为转换" (Code "LAMBDA")
      "的体的延续, 而不是使用在" (Code "LAMBDA") "的变量列表中为延续而引入的额外变量 (见"
      (Code "CONVERT-LAMBDA-FM")
      "). 这实际上构成了将一个延续变量代换为另一个的优化, 很像"
      (Code "META-COMBINATION-LAMBDA") "可以将一个变量代换为另一个. (事实证明, "
      "这是唯一重要的要在第2趟cnode代码上进行的优化; "
      "与其为第2趟的cnode树构建一个完整的优化器, "
      "或者安排使优化器可用于两种数据结构, 不如微调组合的转换来得更容易.) "
      "这一代换是通过将一个非" (Code "NIL") "的" (Code "CNAME") "参数传递给"
      (Code "CONVERT-LAMBDA-FM") "来实现的, 该参数由形式"
      (Code "(AND (NULL (CDR A)) ...)") "计算出来.")
   (Listing "31")
   (PageHead "32")
   (P "一旦构造好第2趟的cnode树, 就以与第1趟分析非常相似的方式来执行第2趟分析. "
      "和以前一样, 会调用相继的例程, 它们递归地处理代码树并上下传递信息, "
      "填充各种槽, 并将属性放到变量名的属性表上.")
   (P "第一个例程" (Code "CENV-ANALYZE") "类似于" (Code "ENV-ANALYZE")
      ", 但是在一些重要的方面有所不同. 会为每个cnode填充两个槽. 槽" (Code "ENV")
      "自顶向下地计算, 而" (Code "REFS") "自底向上地计算.")
   (P (Code "ENV") "是环境, 一个对该cnode可见的约束变量的列表. 结点树中的" (Code "ENV")
      "槽是一个" (Em "映射") " (一个alist), 但是这个" (Code "ENV") "只是一个列表. "
      (Em "参数") (Code "ENV") "被用于" (Code "CVARIABLE") "和" (Code "CASET")
      "结点的分析. 包含cnode的" (Em "槽") (Code "ENV")
      "只是为了调试的目的, 它从未被RABBIT本身所使用.")
   (P (Code "REFS") "类似于结点树的" (Code "REFS")
      "槽: 它是在该cnode上方被绑定并在其下方被引用的变量的集合. "
      "它与第1趟分析的不同之处在于, "
      "为命名延续而引入的变量以及由延续所绑定的变量也被考虑在内. 然而, 在"
      (Code "TRIVIAL") " cnode的情形下, " (Code "REFS") "恰恰就是所包含的结点的那些.")
   (P (Code "CENV-ANALYZE") "的参数" (Code "FNP") "不是" (Code "NIL")
      ", 当且仅当给定的cnode出现在" (Code "CCOMBINATION") "或" (Code "RETURN") " cnode的"
      (Q "函数性位置") ". 当遇到变量时会使用这个参数; " (Code "VARIABLE-REFP")
      "属性被放到属性表上, 当且仅当" (Code "FNP") "是" (Code "NIL") ", 这指明该变量在"
      (Q "变量 (非函数) 位置") "被引用. 这一信息将会被下一个阶段" (Code "BIND-ANALYZE")
      "使用.")
   (Listing "32")
   (PageHead "32.1")
   (Listing "32.1")
   (PageHead "33")
   (P (Code "CENV-TRIV-ANALYZE") "的唯一目的, 是遍历" (Code "TRIVIAL")
      " cnode的代码, 寻找出现在函数位置以外的地方的变量, 以便放上恰当的"
      (Code "VARIABLE-REFP") "属性. 请注意类型" (Code "LAMBDA") "和" (Code "LABELS")
      "并不出现在" (Code "EQCASE")
      "表达式中, 因为具有这些类型的结点永远不可能出现在平凡表达式中.")
   (P (Code "CENV-CCOMBINATION-ANALYZE") "是一个简单的例程, 它分析" (Code "CCOMBINATION")
      " cnode; 它之所以是一个单独的例程, 仅仅是因为它在" (Code "CENV-ANALYZE")
      "中不止一个地方被使用. 可以通过在" (Code "CENV-ANALYZE") "中使用" (Code "LABELS")
      "来将其做成局部的子例程, 但是我纯粹出于排印上的原因而选择了不这样做.")
   (Listing "33")
   (PageHead "34")
   (P "绑定分析是第2趟中最为复杂的阶段. "
      "它为每个函数确定在运行时是否需要为其准备闭包结构 (如果需要, "
      "那么还要确定该闭包结构是否必须包含指向代码的指针); "
      "它为每个变量确定它是否可能被运行时的闭包结构所引用; "
      "并且它为每个函数确定参数将如何传递给它 (因为对于" (Q "外部世界")
      "不可见的内部函数, 编译器可以采用任意的参数传递约定以优化寄存器的使用; "
      "特别地, 从未被引用的参数甚至永远不需要被实际传递). "
      "如果流分析确定了给定的变量总是表示给定的函数性 (" (Code "CLAMBDA")
      ") 表达式 (的闭包), 那么就创建一个" (Code "KNOWN-FUNCTION")
      "属性, 将该变量与该函数直接联系起来, 以供代码生成器之用.")
   (P (Code "BIND-ANALYZE") "只是一个简单的分派, 分派给许多专家之一, 每种" (Code "CNODE")
      "类型各有一个专家. " (Code "TRIVIAL") "和" (Code "CVARIABLE")
      " cnode被直接处理, 因为它们很简单.")
   (P "参数" (Code "FNP") "是" (Code "NIL") ", " (Code "EZCLOSE") "或" (Code "NOCLOSE")
      ", 分别取决于, 如果" (Code "CNODE") "事实上具有类型" (Code "CLAMBDA") " (或"
      (Code "CONTINUATION")
      "), 那么需要的是完全的闭包结构, 没有代码指针的闭包结构, 还是不需要闭包结构. "
      "通常它是" (Code "NIL") ", 除非由父" (Code "CLABELS") "或" (Code "CCOMBINATION")
      " cnode另行确定.")
   (P "参数" (Code "NAME") "只有在" (Code "CNODE") "参数具有类型" (Code "CLAMBDA") "或"
      (Code "CONTINUATION") "时才有意义. 如果不是" (Code "NIL")
      ", 那么它是用于该cnode的一个建议的名字. 这个名字之后将被代码生成器用作标签. "
      "使用建议的名字而不是生成的名字 (事实上如果建议的名字是" (Code "NIL")
      ", 那么就会生成一个) 的唯一原因, 是为了在调试时更容易追踪事物.")
   (P (Code "REFD-VARS")
      "是一个实用例程. 给定一个变量集合, 它返回其中实际被引用的那些变量的子集 (由"
      (Code "ENV-ANALYZE") "和" (Code "CENV-ANALYZE") "所设置的" (Code "READ-REFS") "和"
      (Code "WRITE-REFS") "属性来确定).")
   (Listing "34")
   (PageHead "35")
   (P "对于" (Code "CLAMBDA") " cnode, " (Code "BIND-ANALYZE-CLAMBDA")
      "首先分析体. 然后计算该cnode的" (Code "CLOVARS") "部件. 如果将会为该"
      (Code "CLAMBDA")
      "创建运行时的闭包结构, 那么它所引用的任何变量显然都被一个闭包所引用. 否则, "
      "只有其体的" (Code "CLOVARS") "被包含在该集合中.")
   (P (Code "TVARS")
      "部件是其参数将以非标准的方式传递的那些形参的集合. 非标准的参数传递只用于"
      (Code "NOCLOSE") "类型的函数 (尽管原则上它也可以用于" (Code "EZCLOSE")
      "类型的函数). 在这种情形下, 只有被引用的变量 (由" (Code "REFD-VARS")
      "确定) 才会被实际传递. 代码生成器将" (Code "TVARS") "用于两个目的: 在编译该"
      (Code "CLAMBDA") "本身时, " (Code "TVARS")
      "被用来确定哪些参数在哪些寄存器中; 而在编译对该函数的调用时, " (Code "TVARS")
      "确定要加载哪些寄存器 (见" (Code "LAMBDACATE") ").")
   (P (Code "FNP") "槽只是使用" (Code "FNP") "形参来填充. 如果没有为" (Code "NAME")
      "槽建议名字, 那么就生成一个任意的名字.")
   (P (Code "BIND-ANALYZE-CONTINUATION") "完全类似于" (Code "BIND-ANALYZE-CLAMBDA") ".")
   (P (Code "BIND-ANALYZE-CIF") "直接地递归分析其子cnode, 然后将它们的" (Code "CLOVARS")
      "的并作为其自身的" (Code "CLOVARS") "向上传递.")
   (P (Code "BIND-ANALYZE-CASET") "试图对由诸如以下的代码所产生的隐晦情形稍微聪明一点:"
      (CodeB "(ASET' FOO (LAMBDA ...))") "其中延续是一个" (Code "CONTINUATION")
      " cnode (而不是" (Code "CVARIABLE") "). 那么就知道, 由该" (Code "CONTINUATION")
      "所绑定的变量 (" (Em "而不是") "由该" (Code "CASET") "所设置的变量!!) 将会以该"
      (Code "CLAMBDA") "表达式 (的闭包) 作为其值. 这使得可以创建" (Code "KNOWN-FUNCTION")
      "属性, 等等. 这一分析非常类似于由" (Code "BIND-ANALYZE-RETURN")
      "所执行的分析 (见下). 除此以外, " (Code "CASET") "的分析是简单的; "
      (Code "CLOVARS") "部件仅仅是子cnode的" (Code "CLOVARS") "槽的并.")
   (Listing "35")
   (PageHead "36")
   (P "由于互相引用的函数的可能性, " (Code "CLABELS") "的绑定分析非常棘手. 例如, 设单个"
      (Code "CLABELS") "绑定了两个名为" (Code "FOO") "和" (Code "BAR") "的"
      (Code "CLAMBDA") "表达式. 设" (Code "FOO") "的体引用" (Code "BAR") ", 而"
      (Code "BAR") "的体引用" (Code "FOO") ". " (Code "FOO") "和" (Code "BAR") "的"
      (Code "FNP") "类型应该是" (Code "NIL") ", " (Code "EZCLOSE") "还是"
      (Code "NOCLOSE") "? 如果其中任何一个具有类型" (Code "EZCLOSE")
      ", 那么另一个也必须如此; 但是这个决策不能顺序地作出. 如果有一个必须具有类型"
      (Code "NIL") ", 那就更加复杂了.")
   (P "这里使用了一种近似的解决方案, 以免必须求解复杂的联立约束. 我们任意地规定, " "单个"
      (Code "CLABELS") "的所有函数都应该具有相同的" (Code "FNP")
      "类型. 如果有任何一个必须具有类型" (Code "NIL")
      ", 那么它们就全都如此. 否则, 就暂时假定它们全都可以具有类型" (Code "NOCLOSE")
      ". 如果这个假定被否证, 那么就回溯性地修补分析.")
   (P (Code "BIND-ANALYZE-CLABELS") "的外层" (Code "DO") "循环创建"
      (Code "KNOWN-FUNCTION") "属性, 并 (在变量" (Code "EZ")
      "中) 确定是否有任何带标签的函数需要完全的闭包结构. "
      "(这可以在分析这些函数之前完成, 因为它完全由前一个阶段所创建的"
      (Code "VARIABLE-REFP") "属性来确定.) 接着内层" (Code "DO")
      "循环分析这些函数. 当这完成之后, 如果" (Code "EZ") "是" (Code "NOCLOSE")
      ", 而结果它终究应该是" (Code "EZCLOSE") ", 那么第三个" (Code "DO")
      "循环就强行修补带标签的函数的" (Code "CLAMBDA") " cnode, 而" (Code "AMAPC")
      "形式创建" (Code "LABELS-FUNCTION") "属性, 作为给代码生成器的标志.")
   (P (Code "BIND-ANALYZE-RETURN") "简单地递归分析延续和返回值, 然后归并两个"
      (Code "CLOVARS") "集合, 以产生其自身的" (Code "CLOVARS")
      "集合. 一种特殊情形是两个子cnode分别是" (Code "CONTINUATION") "和" (Code "CLAMBDA")
      "; 那么就会做特殊的工作, 因为已知由该" (Code "CONTINUATION")
      "所绑定的变量将总是表示该" (Code "CLAMBDA")
      "表达式 (的闭包). 一个险恶的技巧是, 如果结果该" (Code "CLAMBDA") "可以具有类型"
      (Code "NOCLOSE") ", 那么该" (Code "CONTINUATION") "的" (Code "TVARS")
      "槽就被强行设置为" (Code "NIL")
      " (即空集). 这是因为实际上不会传递参数. (代码生成器中的" (Code "LAMBDACATE")
      "例程也知道这一事实.)")
   (Listing "36")
   (PageHead "37")
   (P (Code "BIND-ANALYZE-CCOMBINATION")
      "首先分析组合的函数位置. 然后它区分三种情形: 平凡的函数, " (Code "CLAMBDA")
      "表达式函数, 以及所有其他的.")
   (P "在平凡函数的情形下, 延续 (它是" (Code "ARGS") "中的第二项) 可以以"
      (Code "FNP = NOCLOSE") "来分析, 因为编译本质上将会变成"
      (Q "计算所有其他的参数, 应用平凡函数, 然后将结果给予延续") ". 一个看起来像"
      (CodeB "(a-trivial-function (CONTINUATION (var) ...) arg1 ... argn)") "的"
      (Code "CCOMBINATION") ", 其编译几乎就像它是"
      (CodeB "((CONTINUATION (var) ...) (a-trivial-function arg1 ... argn))")
      "一样, 所以延续当然可以被当作具有类型" (Code "NOCLOSE") "来处理.")
   (P "在" (Code "CLAMBDA") "表达式的情形下, 所有的参数都被分析, 然后" (Code "AMAPC")
      "表达式再次遍历该" (Code "CLAMBDA") "的" (Code "TVARS") "列表, 从" (Code "TVARS")
      "集合中移除每个这样的变量, 其相应的参数已被分析证明是" (Code "NOCLOSE") "类型的"
      (Code "KNOWN-FUNCTION") ". 这是因为对于这样的函数, 在运行时不会传递实际的参数, "
      "所以没有必要分配用以传递该参数的寄存器.")
   (P "在第三种情形下, 参数由" (Code "BIND-CCOMBINATION-ANALYZE") "直接地分析.")
   (P (Code "BIND-CCOMBINATION-ANALYZE") "做分析一个" (Code "CCOMBINATION")
      "的参数并更新该" (Code "CCOMBINATION") " cnode的" (Code "CLOVARS") "槽的脏活. 如果"
      (Code "VARS") "不是" (Code "NIL") ", 那么它就是处于该" (Code "CCOMBINATION")
      "的函数位置的" (Code "CLAMBDA") "表达式的变量. 在分析参数时, 会恰当地将"
      (Code "KNOWN-FUNCTION") "属性放到变量上, 并为对" (Code "BIND-ANALYZE")
      "的递归调用确定" (Code "FNP") "的正确的值. 如果" (Code "VARS") "是" (Code "NIL")
      ", 那么这段代码依赖于MacLISP中" (Code "(CDR NIL)=NIL") "这一事实.")
   (Listing "37")
   (PageHead "38")
   (P (Code "DEPTH-ANALYZE") "分配用以将参数传递给" (Code "NOCLOSE")
      "函数的寄存器, 即用于与" (Code "TVARS")
      "集合的元素相对应的参数. 分配寄存器所使用的是一种不聪明的栈规范. "
      "每个函数都被指派一个" (Q "深度") ", 对于其" (Code "FNP") "为" (Code "NIL") "或"
      (Code "EZCLOSE") "的函数, 它是零 (这样的函数在标准寄存器" (Code "**ONE**") "到"
      (Code "**EIGHT**") "中接受其参数, 假定" (Code "**NUMBER-OF-ARG-REGS**")
      "是8, 就如在当前的SCHEME实现中那样). 对于一个" (Code "NOCLOSE")
      "函数, 其深度本质上是该" (Code "NOCLOSE")
      "函数出现于其体中的那个函数的深度, 加上属于那个函数的" (Code "TVARS")
      "的数目 (如果它具有类型" (Code "NOCLOSE")
      "), 或者它所使用的标准参数寄存器的数目 (如果它是" (Code "NIL") "或"
      (Code "EZCLOSE") "). 例如, 考虑这段代码:"
      (CodeB "(CLAMBDA (C X Y)
  ((CLAMBDA (K F Z)
     ((CLAMBDA (Q W V)
        ...)
      CONT-57 '3 '4))
   (CONTINUATION (V) ...)
   (CLAMBDA (H) ...)
   'FOO))")
      "设外层的" (Code "CLAMBDA") "由于某种原因具有类型" (Code "EZCLOSE")
      ". 其深度是0. 直接处于其内的两个" (Code "CLAMBDA") "表达式和" (Code "CONTINUATION")
      "具有深度3 (假定该" (Code "CONTINUATION") "和第二个" (Code "CLAMBDA") "具有类型"
      (Code "NOCLOSE") " " -- " 第一个" (Code "CLAMBDA") "肯定是). 于是最内层的"
      (Code "CLAMBDA") "具有深度4 (因为" (Code "Z") "将会在" (Code "TVARS") "中 " -- " "
      (Code "K") "和" (Code "F") "则不会, 因为它们是" (Code "NOCLOSE") "函数的名字, 假定"
      (Code "K") "和" (Code "F") "没有" (Code "WRITE-REFS") "属性).")
   (P "每个函数还附有一个" (Code "MAXDEP")
      "值, 它实际上是该函数所使用的寄存器的数目, 包括其内的所有" (Code "NOCLOSE")
      "函数. 它只在代码生成器中的一个地方使用, "
      "即为了编译RABBIT的输出的MacLISP编译器的利益而生成" (Code "SPECIAL")
      "声明. 对于大多数构造, 它就是所有子cnode的深度的数值最大值. 为此目的, "
      "cnode的最大深度作为" (Code "DEPTH-ANALYZE") "的值而返回.")
   (Listing "38")
   (PageHead "39")
   (P "正如" (Code "DEPTH-ANALYZE") "为变量指派寄存器中的位置 (" (Q "栈位置") "), "
      (Code "CLOSE-ANALYZE") "为变量指派cons出来的 (" (Q "堆分配")
      "的) 环境结构中的位置. 一般的想法是, 如果一个可访问的变量的值不在寄存器中, "
      "那么它就在处于寄存器" (Code "**ENV**")
      "中的结构里. 根据编译器的一时兴致, 这个结构原则上可以是任何结构. "
      "RABBIT的兴致是非常不聪明的; " (Code "**ENV**")
      "的结构总是一个简单的变量值的列表. 因此, " (Code "**ENV**")
      "结构中的变量总是通过一系列" (Code "CDR") "操作, 然后一个" (Code "CAR")
      "操作来访问.")
   (P "(更加聪明的做法将是把环境维护为向量的链表, 每个向量表示一个非空的轮廓. "
      "那么一个变量就可以这样来访问: 先是一系列" (Q (Code "CDR"))
      "操作, 其数目等于绑定与引用之间的轮廓的数目 (而不是变量的数目), "
      "随后是对轮廓向量的单个索引操作. " (Q (Code "CDR"))
      "操作的数目可以通过为这种轮廓操作的结果设置一种" (Q "缓存")
      "来减少; 这样的缓存事实上将会等价于许多Algol实现中所使用的" (Q "display")
      ". 如果维护这样的display, 那么一个变量就可以仅仅通过两层的索引操作来访问.)")
   (P "在编译器之内, 环境结构也被表示为一个简单的列表, "
      "其中变量的名字占据着其值在运行时环境中将要占据的位置.")
   (P "对于每个" (Code "CLAMBDA") ", " (Code "CONTINUATION") "和" (Code "CLABELS")
      ", 会填充一个称为" (Code "CONSENV")
      "的槽, 它是一个列表, 表示在要为该构造构造闭包之时 (如果有的话), "
      "环境结构将会是什么样子. 这是通过遍历cnode树, "
      "并对环境表示做恰恰是在运行时将会对真正的环境所做的事情来完成的.")
   (P "存在这样一个问题, "
      "即一个变量最初可能处于寄存器中 (例如因为它是作为参数传递的), "
      "但是必须被转移到cons出来的环境结构中, "
      "因为该变量被一个要构造的闭包的代码所引用. 有两种情形: 该变量或者没有"
      (Code "WRITE-REFS") "属性, 或者有.")
   (P "如果没有, 那么该变量的值处于两个或者更多的地方就没有问题, "
      "所以只是按照需要将其复制并cons到环境中. 一个函数的" (Code "CLOSEREFS")
      "槽就是在构造该闭包之前必须添加到cons出来的环境的这种变量的列表.")
   (P "如果该变量确实有" (Code "WRITE-REFS") ", 那么该变量的值必须具有单一的" (Q "家")
      ", 以防止在更改它时出现不一致. (这远比安排每个" (Code "ASET'")
      "操作都更新变量值的所有现存副本要容易.) 我们安排这样的变量, "
      "如果它们被闭包所引用 (在绑定它们的" (Code "CLAMBDA") "的" (Code "CLOVARS")
      "集合中), 那么就将" (Em "只") "存在于cons出来的环境之中. 因此, 对于每个"
      (Code "CLAMBDA") ", " (Code "ASETVARS") "集合就是lambda变量中具有"
      (Code "WRITE-REFS") "并处于" (Code "CLOVARS") "集合中的那个子集. 在执行该"
      (Code "CLAMBDA") "的体之前, "
      "由代码生成器所插入的一段代码会将这些变量立即从其寄存器转移到cons出来的环境中, "
      "此后寄存器中的值永远不再被引用.")
   (Listing "39")
   (PageHead "40")
   (P "对于每个" (Code "CLABELS") ", 会计算一个称为" (Code "FNENV")
      "的集合. 这完全是一个效率上的hack, 它试图安排使得为一个" (Code "CLABELS")
      "所构造的数个闭包共享环境结构. 会计算所需要的所有变量的并, 而在运行时, "
      "在构造任何闭包之前, 这些变量全都被cons到环境上. 我们希望这些集合的交是大的, "
      "以使得总的环境cons比为每个带标签的闭包cons单独的环境要少.")
   (P (Code "FILTER-CLOSEREFS") "是一个实用例程, 给定一个变量集合和一个环境表示, "
      "它返回这些变量中那些尚未处于环境中, 并且不表示已知的" (Code "NOCLOSE")
      "函数的变量的子集. (那些已经处于cons出来的环境中的变量, 或者确实表示"
      (Code "NOCLOSE") "函数的变量, 当然不需要添加到那个cons出来的环境.)")
   (P (Code "CLOSE-ANALYZE") "的参数" (Code "CENV") "是当执行" (Code "CNODE")
      "的代码时将会存在的cons出来的环境 (在" (Code "**ENV**")
      "中) 的表示. 唯一有意思的处理发生于" (Code "CLAMBDA") ", " (Code "CONTINUATION")
      "和" (Code "CLABELS") " cnode.")
   (P (Code "CLAMBDA") "的" (Code "CLOSEREFS") "是那些被该" (Code "CLAMBDA")
      "所引用并且尚未处于" (Code "CENV") "中的变量, 只要该" (Code "CLAMBDA") "不具有类型"
      (Code "NOCLOSE") ". " (Code "ASETVARS") "恰恰是具有" (Code "WRITE-REFS") "并且处于"
      (Code "CLOVARS") "中的那些" (Code "VARS") ".")
   (P (Code "CONTINUATION") "的处理是类似的. 作为一项一致性检查, 我们确保约束变量没有"
      (Code "WRITE-REFS") " (" (Code "ASET'") "应该不可能引用" (Code "CONTINUATION")
      "的约束变量).")
   (P "对于" (Code "CLABELS") ", 首先计算" (Code "FNENV") "集合并将其添加到"
      (Code "CENV") ". 然后使用这个新的" (Code "CENV") "来处理该" (Code "CLABELS")
      "的定义和体.")
   (Listing "40")
   (PageHead "41")
   (P "我们现在来到代码生成器, 它总共约占构成RABBIT的所有代码的四分之一. "
      "部分原因是, 许多在概念上单一的代码在数个地方被重复 (部分是由于那个设计错误, " "即"
      (Code "CCOMBINATION") "和" (Code "RETURN") "结点, 或者" (Code "CLAMBDA") "和"
      (Code "CONTINUATION") "结点, 被区别对待; "
      "也因为一个强大的文本编辑器使得为各种目的制作代码的副本非常容易!). "
      "其余的原因只是代码生成相当棘手, 需要检查特殊情形. 会进行一定量的窥孔优化; "
      "这与其说是为了改善输出代码的效率, "
      "不如说是为了使输出代码对于调试RABBIT的人类来说更容易阅读. "
      "输出代码中很大一部分 (或许百分之十到二十) 仅仅是各种注释, "
      "意图帮助RABBIT的调试者弄清楚发生了什么.")
   (P "代码生成器中的一个问题是, 大多数函数需要能够返回" (Em "两个")
      "东西: 为给定的cnode树所生成的代码, 以及在cnode树中遇到的, "
      "其代码要在之后单独生成的函数的列表. 我们以一个风格上的技巧来解决这个问题, "
      "即显式地使用延续传递风格. 代码生成器中的许多函数都接受一个名为" (Q (Code "C"))
      "的参数. 这个参数本身是一个双参数的函数: 所生成的代码, "
      "以及被推迟的函数的列表. 被给予" (Code "C") "的函数应该计算其两个结果, 然后调用"
      (Code "C") ", 将这两个结果作为参数给予它. (在实践中, 得到参数" (Code "C")
      "的函数也会得到参数" (Code "FNS")
      ", 它是一个被推迟的函数的列表; 该函数应该将其被推迟的函数添加到这个列表"
      (Code "FNS") "上, 并将扩充后的" (Code "FNS") "列表连同所生成的代码一起给予"
      (Code "C") ".)")
   (P "在代码生成器之内经常传递的其他参数有: " (Code "CENV")
      " (cons出来的环境的一个表示); " (Code "BLOCKFNS") ", 一个描述在这个" (Q "块") "或"
      (Q "模块") "中一起编译的外部函数的列表 (它被用来编译直接的" (Code "GOTO")
      ", 而不是对外部函数的更加昂贵的调用, 其理论是, "
      "数个函数可以在单个模块中一起编译, 就像InterLISP的" (Q "块编译器")
      "那样; 然而, 这一理论目前并没有实现, 所以" (Code "BLOCKFNS") "总是只有一个条目); "
      (Code "PROGNAME") ", 一个在运行时将会以当前模块的MacLISP " (Code "SUBR")
      "指针作为其值的符号 (这个" (Code "SUBR") "指针被cons到编译后的函数的闭包中, "
      "所以任何构造闭包的代码片段都将需要引用这个符号的值); 以及" (Code "RNL") ", 即"
      (Q "重命名列表") ", "
      "一个将内部变量名与访问它们的代码片段配对的alist (当要生成引用一个变量的代码时, "
      "如果在" (Code "RNL") "中找到该变量, 那么就使用" (Code "RNL")
      "中的代码片段, 否则就输出对该变量名本身的引用 (因此它是全局的)).")
   (P (Code "COMPILATE") "是代码生成器的最顶层例程. " (Code "FN")
      "是要编译的函数的cnode树. 最顶层的cnode当然应该具有类型" (Code "CLAMBDA") "或"
      (Code "CONTINUATION") ". 对于" (Code "CLAMBDA") ", 对" (Code "REGSLIST")
      "的调用为对参数的引用设置初始的" (Code "RNL") " (重命名列表). 另外, 当"
      (Code "COMP-BODY") "返回了代码之后 (" (Code "COMPILATE") "中最内层的"
      (Code "LAMBDA") "表达式就是给予" (Code "COMP-BODY") "的参数" (Code "C") "), 会调用"
      (Code "SET-UP-ASETVARS") "来负责将" (Code "ASETVARS")
      "集合中的变量复制到cons出来的环境中. " (Code "CONTINUATION")
      "的代码是类似的, 只不过" (Code "CONTINUATION") "没有" (Code "ASETVARS")
      ", 并且只有一个约束变量.")
   (Listing "41")))
