#lang racket
(provide rabbit_p9)
(require "rabbit_defs.rkt")
(define rabbit_p9
  (list
   (PageHead "42")
   (P (Code "**ARGUMENT-REGISTERS**") "是用以传递参数的标准" (Q "寄存器")
      "的一个列表. 在标准的SCHEME实现中, 这个列表是:"
      (CodeB "(**ONE** **TWO** **THREE** **FOUR**
    **FIVE** **SIX** **SEVEN** **EIGHT**)"))
   (P (Code "DEPROGNIFY1")
      "是一个窥孔优化器. 它接受一个MacLISP形式, 并返回一个MacLISP形式的" (Em "列表")
      ". 想法是, 如果给定的形式是" (Code "(PROGN ...)") ", 那么就剥去关键字"
      (Code "PROGN") "; 此外, 任何无关的计算 (在最终位置以外的地方对变量或者常量的引用) "
      "都会被移除. (当" (Code "ATOMFLUSHP") "为" (Code "NIL")
      "时, 它抑制符号的移除, 在某些情形下这些符号可能是MacLISP的" (Code "PROG")
      "标签.) 这样做的目的是避免" (Code "PROGN") "形式的多重嵌套:"
      (CodeB "(PROGN (PROGN a b) (PROGN (PROGN c (PROGN d e) f) g))") "任何要构造一个"
      (Code "PROGN") ", 而其中又带有由另一个例程所生成的部件" (Code "Q")
      "的代码生成例程, 一般会说:"
      (CodeB "\"(PROGN (SETQ FOO 3) @(DEPROGNIFY Q) (GO ,THE-TAG))") (Q (Code "@"))
      "意味着由对" (Code "DEPROGNIFY") " (它实际上是一个展开为对" (Code "DEPROGNIFY1")
      "的调用的宏) 的调用所返回的形式的" (Em "列表") ", 将被代换到由" (Q (Code "\""))
      "算子所构造的列表" (Code "(PROGN ...)")
      "之中. 于是代码生成器不会产生上面所展示的嵌套的" (Code "PROGN") "代码, 而是会产生:"
      (CodeB "(PROGN a b c d e f g)") "这在调试RABBIT的输出时要容易阅读得多.")
   (P (Code "TEMPLOC") "是一个小小的实用工具, 给定寄存器的编号 (在由"
      (Code "DEPTH-ANALYZE") "所使用的" (Code "DEP") "排序中), 它返回该寄存器的名字. "
      (Code "**CONT+ARG-REGS**") "与" (Code "**ARGUMENT-REGISTERS**") "相同, 只不过名字"
      (Code "**CONT**") "被附加到了前面. " (Code "**CONT**") "被认为是寄存器0. 如果"
      (Code "N") "大于最高的标准参数寄存器的编号, 那么就会发明一个形式为"
      (Q (Code "-N-")) "的新的寄存器名. 于是额外的临时寄存器被称为" (Code "-11-") ", "
      (Code "-12-") ", " (Code "-13-") ", 等等.")
   (Listing "42")
   (PageHead "43")
   (P (Code "ENVCARCDR") "接受一个表示cons出来的环境的变量集合" (Code "VARS")
      ", 以及一个旧的重命名列表" (Code "RNL") ", 并为这些变量向" (Code "RNL")
      "添加新的条目, 提供访问环境结构的代码片段. 例如, 设" (Code "RNL") "是" (Code "NIL")
      ", 而" (Code "VARS") "是" (Code "(A B C)") ". 那么" (Code "ENVCARCDR")
      "会产生列表:"
      (CodeB "((C . (CAR (CDR (CDR **ENV**))))
 (B . (CAR (CDR **ENV**)))
 (A . (CAR **ENV**)))")
      "其中每个变量都与一小段代码配对, 这段代码可以被用来在运行时访问它. 然而, "
      "这个例子并不十分正确, 因为在这些小段的代码上会调用窥孔优化器" (Code "DECARCDRATE")
      "; " (Code "DECARCDRATE") "会折叠" (Code "CAR") "-" (Code "CDR")
      "链以使其更容易阅读, 所以" (Code "ENVCARCDR") "真正的结果将会是:"
      (CodeB "((C . (CADDR **ENV**))
 (B . (CADR **ENV**))
 (A . (CAR **ENV**)))"))
   (Listing "43")
   (PageHead "44")
   (P (Code "REGSLIST") "接受一个" (Code "CLAMBDA") " cnode, 一个开关" (Code "AVP")
      ", 以及一个重命名列表" (Code "RNL") ". 它将描述如何访问该" (Code "CLAMBDA")
      "的参数的新条目附加到" (Code "RNL") "上. 这之所以复杂, 是因为有三种情形. (1) "
      (Code "NOCLOSE") "函数在非标准的寄存器中接受其参数. (2) 不多于"
      (Code "**NUMBER-OF-ARGUMENT-REGISTERS**") " (" (Code "**ARGUMENT-REGISTERS**")
      "列表的长度) 个参数的其他函数在标准寄存器中接受其参数. (3) "
      "所有其他的函数在第一个参数寄存器 (" (Code "**ONE**") ") 中接受参数的一个"
      (Em "列表") ", 只不过延续在" (Code "**CONT**") "中. 开关" (Code "AVP") "说明"
      (Code "ASETVARS") "的元素是否应该被包括在内 (非nil意味着" (Em "不") "包括).")
   (P "作为一个例子, 设该" (Code "CLAMBDA") "是一个" (Code "NOCLOSE") ", 其"
      (Code "DEP = 12") "而" (Code "TVARS = (A B C D)") ", 并设" (Code "AVP = T") "而"
      (Code "RNL = NIL") ". 那么结果将会是:"
      (CodeB "((D . -15-) (C . -14-) (B . -13-) (A . -12-))") "作为另一个例子, 设该"
      (Code "CLAMBDA") "具有类型" (Code "EZCLOSE") ", 其" (Code "VARS = (K X Y Z)") "而"
      (Code "ASETVARS = (Y)") ", 并设" (Code "AVP = T") "而" (Code "RNL = ((A . -12-))")
      ". {译注: 原文此处写作" (Code "AVP = NIL")
      ", 与下面的结果以及源码矛盾, 应为笔误.} 那么结果将会是:"
      (CodeB "((Z . **THREE**) (X . **ONE**) (K . **CONT**) (A . -12-))"))
   (P (Code "SET-UP-ASETVARS") "接受一段代码 (" (Code "CLAMBDA") "的体的代码), 一个"
      (Code "ASETVARS") "集合" (Code "AV") ", 以及一个重命名列表. 如果没有"
      (Code "ASETVARS") ", 那么就只返回该代码, 否则返回一个" (Code "PROGN")
      "形式, 它在该代码之前有一个" (Code "SETQ") ", 将" (Code "ASETVARS") "添加到环境. ("
      (Code "LOOKUPICATE") "接受一个变量和一个" (Code "RNL")
      ", 并返回一段用来引用该变量的代码.) 例如, 设我们有:"
      (CodeB "CODE = (GO FOO)
AV = (A C)
RNL = ((C . -14-) (B . -13-) (A . -12-))")
      "那么" (Code "SET-UP-ASETVARS") "会返回代码:"
      (CodeB "(PROGN (SETQ **ENV** (CONS -12- (CONS -14- **ENV**))) (GO FOO))"))
   (Listing "44")
   (PageHead "45")
   (P "在延续传递风格中, 函数并不返回值; 相反, 它们将一个延续应用于该值. 因此, "
      (Code "CLAMBDA") "表达式的体是一个不被期望产生值的形式. 另一方面, "
      "这样的形式将会具有确实产生值的子形式, 例如对变量的引用.")
   (P "于是在代码生成器中要处理的形式可以划分为产生值的那些和不产生值的那些. "
      "最初总是会着手处理后者, 即作为" (Q "函数") "的体; 之后才会见到前者. "
      (Code "COMP-BODY") "接受一个无值的形式并编译它. 例程" (Code "ANALYZE")
      ", 我们之后会看到它, 处理有值的形式.")
   (P (Code "COMP-BODY") "是一个到现在为止已经熟悉的主题的实例: 它仅仅根据" (Code "BODY")
      "的类型分派给某个专家例程. 在" (Code "CLABELS") "的情形下, 它首先编译该"
      (Code "CLABELS") "的体 (如果该" (Code "CLABELS")
      "是无值的, 那么其体本身也是无值的, 所以使用对" (Code "COMP-BODY")
      "的递归调用), 然后转到" (Code "PRODUCE-LABELS") ". 对于" (Code "CCOMBINATION") "或"
      (Code "RETURN") ", 它根据函数是" (Code "TRIVFN") ", " (Code "CLAMBDA") " (或"
      (Code "CONTINUATION") "), 还是别的什么东西, 进行一个三路 (对于" (Code "RETURN")
      "则是两路) 的子分派.")
   (P (Code "PRODUCE") "系列的例程为无值的形式产生代码. " (Code "PRODUCE-IF")
      "在谓词 (它将产生一个值) 上调用" (Code "ANALYZE")
      ", 而在后件和备选项 (它们不产生值, 因为整个" (Code "CIF") "不产生值) 上调用"
      (Code "COMP-BODY") ". 由此得到的三段代码分别被称为" (Code "PRED") ", " (Code "CON")
      "和" (Code "ALT") ". 然后将它们给予" (Code "CONDICATE")
      ", 由它生成要输出的MacLISP " (Code "COND") "形式.")
   (Listing "45")
   (PageHead "46")
   (P (Code "PRODUCE-ASET") "首先在体上调用" (Code "ANALYZE")
      ", 该体必须产生一个值 (以赋值给" (Code "CASET") "变量). 然后有两种情形, 取决于"
      (Code "CASET\\CONT") "是否是一个" (Code "CONTINUATION") ".")
   (P "如果是, 那么就编译该延续的体 (使用" (Code "COMP-BODY") "), 然后调用"
      (Code "LAMBDACATE") "来生成对该延续的调用. 例程" (Code "OUTPUT-ASET") "使用由"
      (Code "LOOKUPICATE") "所提供的环境位置, 为" (Code "CASET") "变量生成实际的MacLISP "
      (Code "SETQ") " (或者其他的构造). 总而言之, 这种情形非常类似于带有显式的"
      (Code "CONTINUATION") "的" (Code "RETURN") ", 只不过就在延续被调用之前插入了一个"
      (Code "SETQ") ".")
   (P "如果" (Code "CASET\\CONT") "不是一个" (Code "CONTINUATION") ", 那么就在"
      (Code "CASET\\CONT") "上调用" (Code "ANALYZE") ", 然后输出一段代码, 它将"
      (Code "**FUN**") "设置为该延续, 将" (Code "**ONE**") " (它在"
      (Code "**ARGUMENT-REGISTERS**") "的car中) 设置为体的值 (在此之前还会使用"
      (Code "OUTPUT-ASET") "设置" (Code "CASET") "变量), 并执行" (Code "(RETURN NIL)")
      ", 这是用于调用延续的SCHEME运行时协议.")
   (Listing "46")
   (PageHead "47")
   (P (Code "PRODUCE-LABELS") "接受一个已经编译好的体" (Code "LBOD") ". "
      (Code "FNENV-FIX") "是一个 (可能为空的) 代码片段的列表, "
      "这些代码片段将会通过添加所有要构造的闭包所共有的变量来修补cons出来的环境 (这个集合由"
      (Code "CLOSE-ANALYZE") "计算, 并放在" (Code "CLABELS") "的" (Code "FNENV")
      "槽中). 用于这种添加的代码由" (Code "CONS-CLOSEREFS") "从变量的列表构建.")
   (P "然后有三种情形, 取决于要构造的闭包的类型 (" (Code "NOCLOSE") ", " (Code "EZCLOSE")
      "或" (Code "NIL") "). 设该" (Code "CLABELS") "是:"
      (CodeB "(CLABELS ((FOO (LAMBDA ...))
          (BAR (LAMBDA ...)))
  &lt;body>)")
      "让我们来粗略地看看对于每种情形会产生什么代码.")
   (P "对于" (Code "NIL")
      "类型 (完全的闭包), 想法仅仅是以标准形式创建所有的闭包 (但是带有空的环境), "
      "将它们全都添加到cons出来的环境, 然后回过头来, 用所得到的新环境, "
      "加上任何所需要的其他变量, 来强行改写闭包的环境部分. 现在标准的闭包看起来就像"
      (Code "(CBETA &lt;value of progname> &lt;tag> . &lt;environment>)")
      ". (在运行时, progname的值将会是该模块的MacLISP " (Code "SUBR")
      "指针; 标签标识该模块中特定的例程.) 在" (Code "DO") "循环中, " (Code "FNS")
      "累积函数定义 (要在之后单独编译), " (Code "RP") "累积用以强行改写闭包的"
      (Code "RPLACD") "形式, 而" (Code "CB") "累积" (Code "CBETA")
      "列表的构造子. 对于我们的例子, 所生成的代码看起来就像:"
      (CodeB "((LAMBDA (FOO BAR)
   (SETQ **ENV** (CONS ... (CONS X43 **ENV**)...))
   (RPLACD (CDDR BAR) (CONS ... (CONS X72 **ENV**)...))
   (RPLACD (CDDR FOO) (CONS ... (CONS X69 **ENV**)...))
   &lt;body>)
 (LIST 'CBETA ?-453 'FOO-TAG)
 (LIST 'CBETA ?-453 'BAR-TAG))")
      "其中" (Code "?-453") "是包含该" (Code "CLABELS") "的模块的" (Code "PROGNAME")
      ", 而" (Code "FOO-TAG") "和" (Code "BAR-TAG") "是用于" (Code "FOO") "和"
      (Code "BAR") "的标签 (其名字实际上看起来会像" (Code "FNVAR-91")
      "). (现在事实上对于类型" (Code "NIL") "的" (Code "CLABELS") ", "
      (Code "CLOSE-ANALYZE") "会创建空的" (Code "FNENV") ", 所以第一个" (Code "SETQ")
      "事实上不会出现. 然而, 关于" (Code "FNENV") "的形式的决策只是一个启发式规则, 所以"
      (Code "PRODUCE-LABELS") "被写得能够应对" (Code "FNENV") "以及各个带标签的函数的"
      (Code "CLOSEREFS") "的任何可能的选择. 以这种方式, " (Code "CLOSE-ANALYZE")
      "中的启发式规则就可以自由地调整, 而不必更改" (Code "PRODUCE-LABELS") ".)")
   (P "对于" (Code "EZCLOSE") "情形, " (Q "闭包")
      "只需要包含环境, 而不需要也包含代码指针. 然而, "
      "这里需要一个技巧来构建循环的环境. 当将带标签的函数添加到环境时, "
      "我们必须以某种方式cons进一个对象; 但是我们想要这个对象可能就是环境本身! "
      "我们转而所做的是, 制作一个由标签构成的列表, 之后再用环境来" (Code "RPLACD")
      "这个列表cell. 标签从未被使用, 但是对于调试是有用的. "
      "这种方法还使得代码非常类似于" (Code "NIL") "情形, 唯一的差别在于原子"
      (Code "CBETA") "和" (Code "PROGNAME") "的值没有被cons到每个闭包上.")
   (Listing "47")
   (PageHead "48")
   (P "一个问题是, 这些" (Q "闭包") "与通常的" (Code "EZCLOSE")
      "闭包的形式并不相同, 后者没有标签. 这就是" (Code "BIND-ANALYZE") "所创建的"
      (Code "LABELS-FUNCTION") "属性的目的; 当生成对" (Code "EZCLOSE") "函数的调用时, "
      (Code "LABELS-FUNCTION") "属性的存在指明了" (Q "闭包")
      "本身并不是环境, 而其cdr才是. (不使用包含标签的cell也是可能的, 办法是转而以"
      (Code "NIL") "为值来制作环境, 然后将" (Q "闭包")
      "构造为简单的环境, 然后再回过头来用闭包对象强行改写" (Em "环境")
      "结构, 而不是强行改写闭包对象本身. 不这样做的决定是相当任意的.) 因此, 为"
      (Code "EZCLOSE") "情形所生成的代码看起来就像:"
      (CodeB "((LAMBDA (FOO BAR)
   (SETQ **ENV** (CONS ... (CONS X43 **ENV**)...))
   (RPLACD BAR (CONS ... (CONS X72 **ENV**)...))
   (RPLACD FOO (CONS ... (CONS X69 **ENV**)...))
   &lt;body>)
 (LIST 'FOO-TAG)
 (LIST 'BAR-TAG))")
      "{译注: 原文此处两个" (Code "RPLACD") "的第一个参数写作" (Code "(CDDR BAR)") "和"
      (Code "(CDDR FOO)")
      ", 这是从前一段代码照搬来的笔误; 按照正文以及源码, 被改写的应该就是" (Code "BAR")
      "和" (Code "FOO") "本身.}")
   (P "在" (Code "NOCLOSE") "情形下, 在运行时不会为带标签的函数制作闭包, 所以代码仅仅由"
      (Code "FNENV-FIX") " (同样, 使用" (Code "CLOSE-ANALYZE") "中当前的启发式规则, 它在"
      (Code "NOCLOSE") "情形下将总是空的) 和体的代码构成:"
      (CodeB "(PROGN (SETQ **ENV** (CONS ... (CONS X43 **ENV**)...)) &lt;body>)")
      "在任何情形下, 当然, 带标签的函数都会被添加到" (Code "FNS") "列表, 该列表被交回给"
      (Code "C") "以供之后编译.")
   (P (Code "PRODUCE-LAMBDA-COMBINATION") "为" (Code "((CLAMBDA ...) arg1 ... argn)")
      "的情形生成代码. 首先执行若干一致性检查, 以确保第2趟分析没有完全走样. " "然后使用"
      (Code "COMP-BODY") "为该" (Code "CLAMBDA")
      "的体生成代码. 接着将所有的参数 (它们当然被期望产生值) 给予" (Code "MAPANALYZE")
      ", 它将依次在每个参数上调用" (Code "ANALYZE")
      ", 并返回所生成的代码片段的一个列表 (在交给" (Code "MAPANALYZE")
      "的延续中, 这里称为" (Code "ARGS") "). 最后, 调用" (Code "LAMBDACATE")
      "来生成在以恰当的方式设置好参数之后进入体的代码. 请注意" (Code "SET-UP-ASETVARS")
      "的使用, 它生成在进入体时将" (Code "ASETVARS")
      "添加到cons出来的环境所必需的任何额外代码. (在这种情况下, "
      "更加复杂的编译器会直接将参数值添加到cons出来的环境, "
      "而不是首先将它们放到寄存器中 (这由" (Code "LAMBDACATE")
      "完成), 然后再将寄存器移动到cons出来的环境中 (这由" (Code "SET-UP-ASETVARS")
      "完成). 然而, 这样做将会破坏" (Code "LAMBDACATE") "和" (Code "SET-UP-ASETVARS")
      "之间的模块性区分. 这些额外的复杂性被认为不值得, 因为在实践中" (Code "ASETVARS")
      "集合反正几乎总是空的.)")
   (Listing "48")
   (PageHead "49")
   (P (Code "PRODUCE-TRIVFN-COMBINATION") "处理像" (Code "(CONS continuation arg1 arg2)")
      "这样的情形, 即其函数位置包含一个" (Code "TRIVFN") "的" (Code "CCOMBINATION")
      ". 首先将所有的参数 (" (Em "不包括") "延续!) 给予" (Code "MAPANALYZE")
      "; 然后根据延续是" (Code "CONTINUATION") "还是" (Code "CVARIABLE")
      "进行分派, 并调用两个专家之一.")
   (P (Code "PRODUCE-TRIVFN-COMBINATION-CONTINUATION") "处理像"
      (Code "(CONS (CONTINUATION (Z) &lt;body>) arg1 arg2)")
      "这样的情形. 这里的想法是近似地将其编译得就像它是"
      (CodeB "((CONTINUATION (Z) &lt;body>) (CONS arg1 arg2))")
      "一样. 也就是说, 对参数求值, 将它们给予平凡函数以产生一个值, "
      "然后将那个值给予延续. 相应地, 使用" (Code "COMP-BODY") "来编译该"
      (Code "CONTINUATION") "的体, 然后" (Code "LAMBDACATE") "负责设置参数 ("
      (Code "LAMBDACATE") "的第四个参数是一个由用以调用平凡函数的MacLISP代码构成的列表) "
      "并调用该 (必然是" (Code "NOCLOSE") "的) " (Code "CONTINUATION") "的体.")
   (Listing "49")
   (PageHead "50")
   (P (Code "PRODUCE-TRIVFN-COMBINATION-CVARIABLE") "处理像"
      (Code "(CONS CONT-43 arg1 arg2)") "这样的情形, 其中平凡函数调用的延续是一个"
      (Code "CVARIABLE") ". 在这种情况下, 将该延续给予" (Code "ANALYZE")
      "以生成用来引用它的MacLISP代码; 然后有两种情形, 取决于该" (Code "CVARIABLE")
      "是否具有" (Code "KNOWN-FUNCTION") "属性. (请注意, 在作出决策之前, " (Code "VAL")
      "命名了用于在参数上调用平凡函数的那段MacLISP代码.)")
   (P "如果该" (Code "CVARIABLE") "表示一个" (Code "KNOWN-FUNCTION")
      ", 那么应该可以通过调整环境, 在寄存器中设置参数, 并跳转到代码来调用它. "
      "首先计算环境调整; " (Code "ADJUST-KNOWNFN-CENV")
      "生成一段MacLISP代码, 它在运行时将会计算延续期望在其中运行的正确的新环境. "
      "然后有两种子情形, 取决于该" (Code "KNOWN-FUNCTION") "是否具有类型"
      (Code "NOCLOSE") ". 如果是, 那么就使用" (Code "LAMBDACATE")
      "在恰当的寄存器中设置参数 (最后一个参数" (Code "NIL") "指明没有" (Q "体")
      ", 而是由" (Code "LAMBDACATE")
      "的调用者承担跳转到代码的责任). 如果不是, 那么就使用" (Code "PSETQIFY")
      ", 因为值将总是进入" (Code "**ONE**") " (它是" (Code "**ARGUMENT-REGISTERS**")
      "的car). 在任何一种情形下, 都会生成一个" (Code "GO")
      "以跳转到该延续的代码 (当然是在当前模块之内).")
   (P "如果该延续不是一个" (Code "KNOWN-FUNCTION")
      ", 那么就使用标准的函数联结机制: 将延续放到" (Code "**FUN**") "中, 将值放到"
      (Code "**ONE**") "中, 然后" (Code "(RETURN NIL)")
      "退出模块, 以请求SCHEME运行时接口以任何恰当的方式来调用该延续.")
   (Listing "50")
   (PageHead "51")
   (P (Code "PRODUCE-COMBINATION") "处理其函数位置既不包含" (Code "TRIVFN") "也不包含"
      (Code "CLAMBDA") "的组合. 将所有的参数, 包括函数位置本身和延续, 给予"
      (Code "MAPANALYZE") ", 从而得到一个由MacLISP代码片段构成的列表" (Code "FORM")
      ". 然后有两种情形. 如果函数位置是一个" (Code "VARIABLE") " (在一个"
      (Code "TRIVIAL") "之内 " -- " 而" (Em "不是") (Code "CVARIABLE") "!), 那么就使用"
      (Code "PRODUCE-COMBINATION-VARIABLE")
      ". 否则生成使用标准的SCHEME运行时接口的代码: 首先将" (Code "**FUN**")
      "设置为函数, 然后在标准参数寄存器中设置参数 (" (Code "PSETQ-ARGS")
      "为此生成代码), 然后将" (Code "**NARGS**") "设置为参数的数目 (这不包括延续), 并以"
      (Code "(RETURN NIL)") "退出模块.")
   (P (Code "PRODUCE-COMBINATION-VARIABLE") "首先确定该变量是否具有"
      (Code "KNOWN-FUNCTION") "属性. 如果有, 那么方法与在"
      (Code "TRIVFN-COMBINATION-CVARIABLE") "中非常相似: 首先计算环境调整, 然后使用"
      (Code "LAMBDACATE") "或" (Code "PSETQ-ARGS-ENV")
      "来调整环境并设置参数, 最后生成一个转到该" (Code "KNOWN-FUNCTION") "的代码片段的"
      (Code "GO") ".")
   (P "如果该变量不是" (Code "KNOWN-FUNCTION") ", 那么它仍然可能在列表" (Code "BLOCKFNS")
      "中 (回忆一下, 它是包括在这个模块中的用户函数的一个列表). 如果是这样, "
      "那么其对代码生成策略的影响大致就像它是一个" (Code "KNOWN-FUNCTION")
      "一样. 环境调整以不同的方式完成, 但是会生成一个转到被调用函数的代码片段的"
      (Code "GO") ".")
   (P "在任何其他的情形下, 使用标准接口. 将" (Code "**FUN**") "设置为函数, 设置参数, 将"
      (Code "**NARGS**") "设置为参数的数目, 然后" (Code "(RETURN NIL)") "退出模块.")
   (Listing "51")
   (PageHead "52")
   (P (Code "ADJUST-KNOWNFN-CENV") "计算用以调整环境的一段代码. " (Code "CENV")
      "是将会在其中使用所生成的代码的那个环境的内部表示 (作为一个变量名的列表). "
      (Code "VAR")
      "是命名要调用的函数的变量的名字, 环境正是为了该函数的缘故而要被调整的. "
      (Code "VARREF") "是一段MacLISP代码, 通过它可以访问" (Code "VAR") "的运行时值. "
      (Code "FNP") "是由" (Code "VAR") "所表示的" (Code "KNOWN-FUNCTION") "的"
      (Code "FNP") "类型. " (Code "LCENV")
      "是该函数的环境的表示. 因此, 所生成的代码应该在给定" (Code "CENV") "的情况下计算"
      (Code "LCENV") ".")
   (P "两种容易的情形是: 当" (Code "LCENV=CENV") "时, 在这种情形下环境不改变; 以及当"
      (Code "LCENV=NIL") "时, 在这种情形下运行时环境也将是" (Code "NIL") ". 否则它根据"
      (Code "FNP") "分解为三种情形.")
   (P "对于" (Code "FNP=NOCLOSE") ", 必定成立的是, " (Code "LCENV") "是" (Code "CENV")
      "的某个尾部; 也就是说, 对于" (Code "NOCLOSE") "函数有一种类似于栈的规范, 所以"
      (Code "CENV") "是通过向" (Code "LCENV") "添加东西而构造的. 因此, 这段代码必须由"
      (Code "**ENV**") "上的若干个" (Code "CDR") "操作构成. 如果这种操作事实上没有产生"
      (Code "LCENV") ", 那么编译器中就存在不一致.")
   (P "对于" (Code "FNP=EZCLOSE") ", 那么可以使用" (Code "VARREF") "来引用运行时的"
      (Q "闭包") "; 如果该函数是一个" (Code "EZCLOSE") "的" (Code "LABELS-FUNCTION")
      " (见" (Code "PRODUCE-LABELS") "), 那么这可能需要一个" (Code "CDR") "操作.")
   (P "对于" (Code "FNP=NIL") ", 那么" (Code "VARREF") "将引用一个完全的闭包; 这个闭包的"
      (Code "CDDDR") "就是环境.")
   (P (Code "PRODUCE-CONTINUATION-RETURN") (Em "在作必要的变更之后 (mutatis mutandis)")
      " 与" (Code "PRODUCE-LAMBDA-COMBINATION")
      "相同. 这是如下事实的一个好例子, 即由于将" (Code "COMBINATION") "和"
      (Code "RETURN") "当作不同的数据类型来处理的早期设计决策, 有许多代码被重复了.")
   (Listing "52")))
