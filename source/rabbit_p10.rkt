#lang racket
(provide rabbit_p10)
(require "rabbit_defs.rkt")
(define rabbit_p10
  (list
   (PageHead "53")
   (P (Code "PRODUCE-RETURN") "和" (Code "PRODUCE-RETURN-1") "一起几乎与"
      (Code "PRODUCE-COMBINATION") "和" (Code "PRODUCE-COMBINATION-VARIABLE")
      "相同, 只不过两个部分之间的划分是不同的, 而且" (Code "BLOCKFNS") "技巧不适用于"
      (Code "RETURN") ".")
   (P (Code "PRODUCE-RETURN") "仅仅在延续和值上分别调用" (Code "ANALYZE") ", 并调用"
      (Code "PRODUCE-RETURN-1") ".")
   (P (Code "PRODUCE-RETURN-1") "检查延续是否是一个" (Code "KNOWN-FUNCTION")
      ". 如果是, 那么就计算环境调整, 并以类似于先前的例程的方式生成代码. 如果不是, "
      "那么就使用 (涉及" (Code "(RETURN NIL)") "的) 标准接口. 请注意检查" (Code "VAL")
      "事实上是否是" (Code "**ONE**") " (" (Code "**ARGUMENT-REGISTERS**")
      "的car); 如果是, 那么就抑制冗余的代码" (Code "(SETQ **ONE** **ONE**)") ".")
   (Listing "53")
   (PageHead "54")
   (P (Code "LAMBDACATE") "生成用以调用" (Code "NOCLOSE") "的" (Code "KNOWN-FUNCTION")
      "的代码. 它安排对参数求值并将其放到正确的寄存器中, 而且还执行一些优化.")
   (P (Code "VARS") "是要被绑定的变量的一个列表. " (Code "TVARS")
      "是那些实际上将会通过寄存器传递的变量 (" (Code "VARS") "的一个子集) 的一个列表, 如"
      (Code "CLAMBDA") "或" (Code "CONTINUATION") "的" (Code "TVARS")
      "槽所规定的那样; 它被用于对" (Code "LAMBDACATE") "的优化的一致性检查. "
      (Code "DEP") "是该函数的寄存器深度 (" (Code "DEP") "槽). " (Code "ARGS")
      "是已经为该函数的参数生成的MacLISP代码片段的一个列表. " (Code "REM")
      "是为了调试的目的而要包括在所生成的代码中的一条注释 (通常是由" (Code "REMARK-ON")
      "所生成的); 这条注释典型地详述此时环境的状态, " "以及哪些变量正在通过寄存器传递. "
      (Code "ENVADJ") "是一段MacLISP代码 (通常由" (Code "ADJUST-KNOWNFN-CENV") "生成), "
      (Code "**ENV**") "要被设置为其值, 以调整环境. " (Code "BODY")
      "可以是一个MacLISP代码片段的" (Em "列表")
      ", 它们构成该已知函数的体, 要在设置好参数之后执行 (典型地是由于像"
      (Code "((LAMBDA ...) ...)") "这样的组合); 或者它可以是" (Code "NIL") ", 这意味着"
      (Code "LAMBDACATE") "的调用者意图生成一个转到该代码的" (Code "GO") ".")
   (P (Code "LAMBDACATE") "将" (Code "ARGS") "划分为三类: (1) 本身就是" (Code "NOCLOSE")
      "的" (Code "KNOWN-FUNCTION") "的参数 " --
      " 这样的参数实际上没有作为MacLISP数据对象的实际的运行时表示, "
      "所以根本不会被传递; (2) 其相应的变量从未被引用的参数 " -- " 它们被累积在"
      (Code "EFFARGS") "中, 这是一个仅仅为了效果而求值的参数的列表 (据推测, "
      "优化器已经消除了那些没有副作用的未被引用的参数); 以及 (3) "
      "其值被需要并且要通过寄存器传递的参数 " -- " 它们被累积在" (Code "REALARGS")
      "中, 而相应的变量则被累积在" (Code "REALVARS") "中.")
   (P "当这个循环完成时, " (Code "REALVARS") " (的反转) 应该等于" (Code "TVARS")
      ", 因为它就是实际传递的参数的集合.")
   (P "所生成的代码首先对所有的" (Code "EFFARGS")
      " (如果有的话) 求值, 然后将所有恰当的寄存器设置为" (Code "REALARGS") " (这段代码由"
      (Code "PSETQ-TEMPS") "生成), 然后 (在注释" (Code "REM") "之后) 执行" (Code "BODY")
      " (如果它是" (Code "NIL") ", 那么就是空的).")
   (P "例如, 考虑为"
      (CodeB "((LAMBDA (F A B) ... (F A) ...)
 (LAMBDA (X) ...)
 (CONS X Y)
 (PRINT Z))")
      "生成代码, 其中" (Code "F") "表示一个" (Code "NOCLOSE") "的"
      (Code "KNOWN-FUNCTION") ", 而" (Code "B") "从未被引用. 那么对" (Code "LAMBDACATE")
      "的调用可能看起来就像这样:")
   (Listing "54")
   (PageHead "55")
   (P (CodeB "(LAMBDACATE '(F A B)
            '(A)
            12
            '(&lt;illegal> (CONS X43 Y69) (PRINT Z91))
            &lt;remark>
            **ENV**
            &lt;body>)")
      "其中" (Code "&lt;illegal>") "是一个永远不应该被查看的对象 (见"
      (Code "ANALYZE-CLAMBDA") "); " (Code "X43") ", " (Code "Y69") "和" (Code "Z91")
      "是引用变量" (Code "X") ", " (Code "Y") "和" (Code "Z") "的代码片段; "
      (Code "&lt;remark>") "是某个注释; 假定环境调整是平凡的; 而" (Code "&lt;body>")
      "是该" (Code "LAMBDA") "的体的代码. 所生成的代码看起来会像是这样:"
      (CodeB "(PROGN
  (PRINT Z91)
  (SETQ -12- (CONS X43 Y69))
  &lt;remark>
  &lt;body>)")
      "请注意" (Code "LAMBDACATE")
      "明确地利用了这一事实, 即组合的参数的执行可以任意地重新排序.")
   (P "各种" (Code "PSETQ") "...例程生成代码以执行并行" (Code "SETQ")
      ", 即将数个值同时赋值给数个寄存器. {译注: "
      "原文写作将数个值同时赋值给数个值 (assignment of several values to several values), "
      "当为笔误.} 这种并行的本性是重要的, "
      "因为某些值可能会引用其他正在被赋值的寄存器, 而一系列顺序的赋值可能行不通.")
   (P "这里的主要例程是" (Code "PSETQIFY")
      ", 它接受一个参数的列表 (在运行时执行时将会生成值的MacLISP代码片段) "
      "和一个相应的寄存器的列表. 根据所涉及的值的数目, 使用两种不同的方法之一. "
      "方法2产生更好的代码 (只有当人们理解了将把MacLISP代码编译为PDP-10机器语言的MacLISP编译器的性质时, "
      "这才是显然的). 不幸的是, 碰巧在编写RABBIT时, MacLISP编译器中有一个bug, "
      "使得它经常发现自己无法编译由方法2所生成的代码. 此外, "
      "MacLISP编译器的主要维护者休假一年. 出于这个原因, 发明了方法3, 它总是行得通, "
      "但是就所产生的PDP-10代码而言要昂贵得多. "
      "(我只为这个例程操心过这种低层次的细节, "
      "因为它所产生的代码对于整个代码生成器而言是核心的, 所以其效率最为重要.) "
      "为了达到最好的代码, 我凭经验确定了, 只要所涉及的值少于五个, "
      "方法2就从未失败. 我或许还可以补充说, 曾经使用过一个方法1, "
      "它碰巧触发了MacLISP编译器中的另一个不同的bug; "
      "方法2是在试图绕过那第一个bug时发明的! "
      "现在MacLISP编译器的维护者 (Jon L White) 已经回来了, "
      "或许很快就可以从RABBIT中移除方法3; "
      "但是我认为这个故事可以作为以务实的工程来绕过眼前障碍 (也被称为"
      (Q "权宜之计 (kludge)") ") 的一个绝佳例子.")
   (Listing "55")
   (PageHead "56")
   (P "方法2本质上使用局部的MacLISP " (Code "LAMBDA")
      "变量在赋值给寄存器之前临时地命名这些值, 而方法3使用全局变量. "
      "(方法2产生更好的代码, "
      "是因为MacLISP编译器可以将局部变量一个接一个地分配在栈上, "
      "然后以相反的顺序将它们弹出到" (Q "寄存器") "中.) 两种方法都执行两种窥孔优化: (1) "
      "如果一个值-寄存器序对要求将该寄存器设置为其自身的内容, 那么就消除那个"
      (Code "SETQ") ". (2) 如果这种消除将" (Code "SETQ") "的数目减少到零或一, 那么就产生"
      (Code "NIL") "或者单个" (Code "SETQ") ", 而不是更加复杂而一般的代码片段.")
   (P "作为例子, " (Code "(PSETQIFY '(-12- -12- (CDR -13-)) '(-11- -12- -13-))")
      "会产生:"
      (CodeB "((LAMBDA (Q-43 Q-44)
   (SETQ -13- Q-44)
   (SETQ -11- Q-43))
 -12-
 (CDR -13-))")
      "(注意" (Code "(SETQ -12- -12-)") "被消除了), 而"
      (CodeB "(PSETQIFY '(-23- -21- -24- -25- -22-) '(-21- -22- -23- -24- -25-))")
      "会产生:"
      (CodeB "(PROG ()
  (DECLARE (SPECIAL -21--TEMP -22--TEMP -23--TEMP -24--TEMP -25--TEMP))
  (SETQ -25--TEMP -22-)
  (SETQ -24--TEMP -25-)
  (SETQ -23--TEMP -24-)
  (SETQ -22--TEMP -21-)
  (SETQ -21--TEMP -23-)
  (SETQ -25- -25--TEMP)
  (SETQ -24- -24--TEMP)
  (SETQ -23- -23--TEMP)
  (SETQ -22- -22--TEMP)
  (SETQ -21- -21--TEMP))")
      "{译注: 原文中这段代码的" (Code "DECLARE") "形式少了一个右括号, 已补上.}")
   (P "使用" (Code "PROG") "的唯一理由是, 这样就可以为了MacLISP编译器的利益而将"
      (Code "DECLARE") "形式包括进来.")
   (P "这里的例子稍微有些不正确; " (Code "PSETQIFY") "实际上产生一个MacLISP形式的"
      (Em "列表") ", 以使得当没有产生" (Code "SETQ") "时, 所得到的" (Code "NIL")
      "被解释为根本没有代码.")
   (P "原则上说, 冗余的" (Code "SETQ") "的消除应该在选择使用哪种方法之前执行, "
      "以便最大限度地有机会使用更加高效的方法2. 我选择不这样做, "
      "只是为了使两种方法保持为不同的代码片段, 从而易于替换.")
   (Listing "56")
   (PageHead "57")
   (P (Code "PSETQ-ARGS") "是一个方便的例程, 它以" (Code "**ENV**") "作为"
      (Code "ENVADJ") "来调用" (Code "PSETQ-ARGS-ENV") ", 因为知道之后冗余的"
      (Q (Code "(SETQ **ENV** **ENV**)")) "将会被消除.")
   (P (Code "PSETQ-ARGS-ENV") "接受一个参数的集合和一个环境调整, 并安排调用"
      (Code "PSETQIFY")
      "以设置标准的参数寄存器. 回忆一下, 如何完成这件事取决于参数的数目是否超过"
      (Code "**NUMBER-OF-ARG-REGS**") "; 如果超过, 那么就在" (Code "**ONE**")
      "中传递参数 (除了延续) 的一个" (Em "列表") ". " (Code "**ENV+CONT+ARG-REGS**") "与"
      (Code "**ARGUMENT-REGISTERS**") "相同, 只不过名字" (Code "**ENV**") "和"
      (Code "**CONT**") "都被附加到了前面. " (Code "**ENV**")
      "和参数寄存器被并行地赋值, 这一点可能相当关键, "
      "因为参数值的计算很可能会引用环境中的变量, "
      "而环境调整则可能取自驻留在某个参数寄存器中的闭包.")
   (P (Code "PSETQ-TEMPS") "类似于" (Code "PSETQ-ARGS-ENV")
      ", 但是用于标准的参数传递寄存器以外的寄存器. 它像前面一样接受" (Code "ARGS") "和"
      (Code "ENVADJ") ", 但是还接受一个深度" (Code "DEP")
      ", 它是要赋值的第一个寄存器的编号. 使用" (Code "TEMPLOC")
      "来生成寄存器的名字, 然后附加上" (Code "**ENV**") ", 再由" (Code "PSETQIFY")
      "做真正的工作.")
   (P (Code "MAPANALYZE")
      "是一个简单的循环, 它在一个cnode树的列表上进行映射, 并在每棵树上调用"
      (Code "ANALYZE") ". 由" (Code "ANALYZE") "所返回的结果的一个列表被给予" (Code "C")
      ". 此外, " (Code "FNS") "在对" (Code "ANALYZE")
      "的各个调用之间依次传递, 以使得所有要在之后编译的函数都会被正确地累积起来.")
   (Listing "57")
   (PageHead "58")
   (P (Code "ANALYZE") "是为了编译一段被期望产生值的代码而调用的例程. " (Code "ANALYZE")
      "本身主要是对专家的分派. 对于" (Q "平凡") "形式的" (Q "简单") "情形, 使用"
      (Code "TRIVIALIZE") "来生成代码. 对于" (Code "CVARIABLE") "的简单情形, "
      (Code "ANALYZE") "仅仅使用" (Code "LOOKUPICATE") "来获得用于变量引用的代码.")
   (P (Code "ANALYZE-CLAMBDA") "根据" (Code "FNP") "有三种情形. 对于类型" (Code "NIL")
      ", 生成代码以创建形式为"
      (Code "(CBETA &lt;value of progname> &lt;tag> . &lt;environment>)") "的完全闭包. "
      (Code "CONS-CLOSEREFS") "生成将" (Code "CLOSEREFS")
      "添加到现存的cons出来的环境的代码, 以制作这个闭包. 对于类型" (Code "EZCLOSE")
      ", 只创建环境部分, 同样使用" (Code "CONS-CLOSEREFS") ". 对于类型" (Code "NOCLOSE")
      ", 所生成的" (Q "代码") "根本就不应该被引用 " --
      " 它甚至不会真正作为一个参数被传递 " -- " 所以将给调试者的一条小小的消息作为"
      (Q "代码") "返回, 它当然绝不能出现在模块的最终代码中. 对于所有三种情形, "
      "该函数的代码都被添加到" (Code "FNS") "列表以供之后编译.")
   (P (Code "ANALYZE-CONTINUATION") "本质上与" (Code "ANALYZE-CLAMBDA") "相同.")
   (Listing "58")
   (PageHead "59")
   (P (Code "ANALYZE-CIF") "仅仅在谓词, 后件和备选项上递归调用" (Code "ANALYZE")
      ", 然后使用" (Code "CONDICATE") "来构造一个MacLISP " (Code "COND") "形式.")
   (P (Code "ANALYZE-CLABELS") "在该" (Code "CLABELS") "的体上递归调用" (Code "ANALYZE")
      ", 然后调用" (Code "PRODUCE-LABELS") "来完成其余的工作. (与其他的"
      (Code "PRODUCE-") "函数不同, " (Code "PRODUCE-LABELS")
      "并不依赖于生成不产生值的代码. 它接受一个已经编译好的体, "
      "并在其周围构建用以构造互相引用的函数的框架. 如果该体是使用" (Code "COMP-BODY")
      "来编译的, 那么由" (Code "PRODUCE-LABELS")
      "所生成的代码将不产生值; 但是如果该体是使用" (Code "ANALYZE")
      "来编译的, 那么它就会产生值.)")
   (Listing "59")
   (PageHead "60")
   (P (Code "ANALYZE-CCOMBINATION") "要求函数是一个" (Code "CLAMBDA")
      " (因为如果不是的话, 那么就有某种对于延续传递风格来说太过复杂的事情在发生). "
      "在该" (Code "CLAMBDA") "的体上调用" (Code "ANALYZE")
      ", 然后在所有的参数上调用 (使用" (Code "MAPANALYZE") "); 最后使用"
      (Code "LAMBDACATE") "来生成代码. (" (Code "LAMBDACATE") "非常类似于"
      (Code "PRODUCE-LABELS")
      ", 因为它被交给一个体, 而所生成的代码是否产生值, 只取决于该体是否产生值.)")
   (P (Code "ANALYZE-RETURN") "本质上就像" (Code "ANALYZE-CCOMBINATION") "一样.")
   (Listing "60")
   (PageHead "61")
   (P (Code "LOOKUPICATE")
      " (对于这个函数或者任何其他函数的名字的选择, 我不作任何道歉; 只需说, "
      "在SCHEME解释器中已经存在一个名为" (Code "LOOKUP") "的函数) 接受一个变量名"
      (Code "VAR") "和一个重命名列表" (Code "RNL")
      ", 并返回一段用来引用该变量的MacLISP代码. 如果" (Code "RNL")
      "中有该变量的一个条目, 那么那个条目就包含所要的代码. "
      "否则必须构造一个全局变量引用. 这将仅仅是对该MacLISP变量的引用, 除非它是一个"
      (Code "TRIVFN") "的名字. 在这种情形下, 会构造一个" (Code "GETL") "形式. (这是一个"
      (Em "很大的权宜之计") ", 它并不总是行得通, 而之所以这样做, "
      "是由于SCHEME解释器中将MacLISP函数与SCHEME函数对接起来的一个相当不干净的hack.)")
   (P (Code "CONS-CLOSEREFS") "构造一段MacLISP代码, 它将会把集合" (Code "CLOSEREFS")
      "中的所有变量cons到" (Code "**ENV**") "的值上. 这是一个简单的循环, 它使用"
      (Code "LOOKUPICATE") "来生成代码, 并构造一条对" (Code "CONS") "的调用的链. 例如, "
      (Code "(CONS-CLOSEREFS '(A B C) NIL)") "会产生:"
      (CodeB "(CONS A (CONS B (CONS C **ENV**)))") "请注意" (Code "REVERSE")
      "的使用, 它保持了一种为其他例程所假定的顺序.")
   (P (Code "OUTPUT-ASET") "接受两段代码: " (Code "VARREF") ", 它引用一个变量, 以及"
      (Code "BODY") ", 它产生要赋值给该变量的值. 从" (Code "VARREF")
      "的形式中推断出对该变量赋值的手段. (这意味着" (Code "OUTPUT-ASET") "知道所有可能由"
      (Code "LOOKUPICATE") "返回的, " (Em "更不用说") "可能出现在" (Code "RNL")
      "中的代码的形式.) 例如, 如果引用是" (Code "(CADR (CDDDDR **ENV**))") ", 那么"
      (Code "OUTPUT-ASET") "会生成" (Code "(RPLACA (CDR (CDDDDR **ENV**)) &lt;body>)")
      ".")
   (Listing "61")
   (PageHead "62")
   (P (Code "CONDICATE") "接受一个" (Code "IF") "条件式的三个部件, 并构造一个MacLISP "
      (Code "COND") "形式. 它还执行一个简单的窥孔优化:"
      (CodeB "(COND (a b)
      (T (COND (c d) ...)))")
      "变成:" (CodeB "(COND (a b) (c d) ...)") "此外, 使用" (Code "DEPROGNIFY")
      "来利用MacLISP的" (Code "COND") "子句隐式地是" (Code "PROGN") "形式这一事实. 于是:"
      (CodeB "(CONDICATE '(NULL X) '(PROGN (PRINT X) Y) '(COND ((NULL Y) X) (T FOO)))")
      "会产生:" (CodeB "(COND ((NULL X) (PRINT X) Y) ((NULL Y) X) (T FOO))"))
   (P (Code "DECARCDRATE") "是一个窥孔优化器, 它试图折叠一段MacLISP代码中的" (Code "CAR")
      "/" (Code "CDR") "链以使其更加可读. 例如:"
      (CodeB "(CAR (CDR (CDR (CAR (CDR (CAR (CDR (CDR (CDR (CDR X))))))))))") "会变成:"
      (CodeB "(CADDR (CADR (CADDDR (CDR X))))") "任意的启发式规则是, " (Q (Code "A"))
      "应该只在一个" (Q (Code "C...R")) "复合的开头出现. " (Code "DECARCDRATE")
      "还知道MacLISP通常定义了长达四个的" (Code "CAR") "/" (Code "CDR") "复合.")
   (Listing "62")
   (PageHead "63")
   (P (Code "TRIVIALIZE") "是处理平凡形式的那个版本的" (Code "ANALYZE")
      ". 回忆一下, 这些形式被表示为第1趟的结点树, 而不是第2趟的cnode树. "
      (Code "TRIVIALIZE") "的任务是接受这样一棵结点树, 并生成产生值的代码. 回忆一下, "
      "平凡形式的子形式本身必须是平凡的.")
   (P "对于" (Code "CONSTANT") ", 生成该常量的值的一个加引号的副本.")
   (P "对于" (Code "VARIABLE") ", 使用" (Code "LOOKUPICATE") "来生成对该变量的引用.")
   (P "对于" (Code "IF") ", 各个部件被递归地给予" (Code "TRIVIALIZE") ", 然后使用"
      (Code "CONDICATE") "来生成一个MacLISP " (Code "COND") "形式.")
   (P "对于" (Code "ASET") ", 使用" (Code "LOOKUPICATE") "来生成对该" (Code "ASET")
      "变量的引用, 并通过递归调用" (Code "TRIVIALIZE") "来生成体的代码; 然后"
      (Code "OUTPUT-ASET") "为该" (Code "ASET") "生成代码.")
   (P "对于" (Code "COMBINATION") ", 函数必须或者是" (Code "TRIVFN") ", 或者是"
      (Code "LAMBDA") "表达式. 对于前者, 在为所有的参数生成代码之后, "
      "生成一个简单的MacLISP函数调用. 对于后者, 在为参数和" (Code "LAMBDA")
      "的体生成代码之后, 调用" (Code "TRIV-LAMBDACATE") ".")
   (P (Code "TRIV-LAMBDACATE") "可以说是" (Code "LAMBDACATE")
      "的一个平凡版本. 参数被划分为两类, "
      "即被引用的那些和未被引用的那些 (不会出现被引用的参数是一个"
      (Code "KNOWN-FUNCTION") "的情况). 当这完成之后, 就生成一个MacLISP "
      (Code "((LAMBDA ...) ...)")
      "形式, 任何未被引用的参数 (它们据推测具有副作用) 位于其前. 例如:"
      (CodeB "(TRIV-LAMBDACATE '(V1 V2 V3)
                 '((CAR X) (PRINT Y) (CDR Z))
                 '(PROGN (PRINT V1) (LIST V1 V3)))")
      "应该会产生:"
      (CodeB "(PROGN
  (PRINT Y)
  ((LAMBDA (V1 V3)
     (COMMENT (VARS = (A C)))
     (PRINT V1)
     (LIST V1 V3))
   (CAR X)
   (CDR Z)))")
      "请注意MacLISP的" (Code "LAMBDA") "体是一个隐式的" (Code "PROGN") ". "
      (Code "TRIV-LAMBDACATE") "还利用了能够任意地重新排序组合的参数的执行的能力.")
   (Listing "63")
   (PageHead "64")
   (P "我们已经考察了整个代码生成器, 现在转向高层的控制例程. "
      (Code "COMPILATE-ONE-FUNCTION") "是代码生成器的最高层入口, 由" (Code "COMPILE")
      "调用. 它接受一棵代码树和该函数的用户名, 并返回一段完整的MacLISP代码, "
      "这段代码构成用于该用户函数的一个模块. 它生成一个全局名字以用作模块名 ("
      (Code "PROGNAME") "), 并调用" (Code "COMPILATE-LOOP") " (它真的应该是一个"
      (Code "LABELS") "函数, 但是那样的话就太大而纸上放不下了). "
      "最后一个参数是一个由两个MacLISP形式构成的列表; "
      "一个使得一个SCHEME的已编译闭包形式 (一个" (Code "CBETA")
      "列表) 被放到用户名的值cell中, 以使得它将是一个全局定义的SCHEME函数, "
      "另一个则为了调试的目的而创建一个将" (Code "PROGNAME") "与" (Code "USERNAME")
      "联系起来的属性.")
   (P (Code "COMPILATE-LOOP") "反复地调用" (Code "COMPILATE") ", 给予它" (Code "FNS")
      "列表上的下一个函数. 当然, 对" (Code "COMPILATE") "的调用可能会导致新的条目出现在"
      (Code "FNS") "列表上. " (Code "COMPILATE-LOOP") "进行迭代, 直到" (Code "FNS")
      "列表收敛到空. 在此过程中, 它接受每一段所生成的代码, 并将它们串在一起作为"
      (Code "PROGBODY") ". 它还在" (Code "TMAX") "中计算所有" (Code "MAXDEP")
      "槽的最大值; 这是唯一使用" (Code "MAXDEP") "槽的地方.")
   (P "当" (Code "FNS")
      "耗尽时, 就构造一个模块. 它包含一条注释, 一个用以定义MacLISP函数的MacLISP "
      (Code "DEFUN") "形式, 一个将" (Code "SUBR") "指针放到" (Code "PROGNAME")
      "的值cell中的" (Code "SETQ") "形式 (为了创建" (Code "CBETA")
      "形式的代码的利益), 以及额外的" (Q "东西") ". " (Code "TMAX")
      "被用来生成模块中所使用的所有临时变量的一个列表; 会创建一个MacLISP "
      (Code "SPECIAL") "声明来告知MacLISP编译器.")
   (P (Code "USED-TEMPLOCS") "接受一个" (Code "TMAX")
      "值, 并生成直到该编号的所有临时寄存器 (其名字具有形式" (Code "-nn-")
      "; 不包括标准参数寄存器) 的名字.")
   (Listing "64")
   (PageHead "65")
   (P (Code "REMARK-ON") "接受一个" (Code "CLAMBDA") "或" (Code "CONTINUATION")
      "的cnode, 并生成一条注释, 其中包含有关调用该函数的相关信息. "
      "这条注释据推测将会被插入到输出代码中, 以引导调试过程.")
   (P (Code "MAP-USER-NAMES")
      "接受一个内部变量名的列表, 并返回这些变量相应的用户名的一个列表, 由"
      (Code "USER-NAME")
      "属性确定. (如果一个变量是内部生成的变量, 例如用于延续的, 那么它将没有"
      (Code "USER-NAME") "属性, 而会使用内部名字本身.)")
   (Listing "65")))
