#lang racket
(provide rabbit_p11)
(require "rabbit_defs.rkt")
(define rabbit_p11
  (list
   (PageHead "66")
   (P "接下来的几页包含处理文件的例程. " (Code "COMFILE")
      "接受一个文件名, 并编译该文件中的所有代码, "
      "产生一个由适合给予MacLISP编译器的MacLISP代码构成的输出文件. "
      "它还计算编译该文件所需要的CPU时间.")
   (P (Code "FN")
      "得到给定的文件名, 它已经按照ITS/MacLISP的标准约定经过处理和补上缺省部分. "
      (Code "RT") "和" (Code "GCT") "保存运行时间和gc运行时间的信息.")
   (P (Code "IFILE") "和" (Code "OFILE") "得到由" (Code "OPEN") "函数所创建的MacLISP"
      (Q "文件对象") ", 该函数打开由其第一个参数所指定的文件. (输出文件名最初是"
      (Q (Code "_RABB_ OUTPUT")) ", 符合一个ITS标准. 之后会将其重命名.)")
   (P (Code "*GLOBAL-GEN-PREFIX*") "被初始化为文件名的一个函数, 即"
      (Q (Code "directory=firstname")) ". 这是为了保证, "
      "倘若两个不同的已编译SCHEME代码文件一起被加载到同一个SCHEME中, "
      "为它们所生成的全局符号不会冲突. (请注意" (Code "SYMEVAL")
      "的使用. 这之所以是必要的, 是因为MacLISP允许名字在两种不同的上下文中使用, "
      "一种意指" (Q "函数性") "的值, 另一种则意指" (Q "变量")
      "的值. SCHEME并不作出这种区分, 并且试图使函数性的值可用, "
      "但是没有一致地做到这一点. "
      "这是由SCHEME和MacLISP之间语义上的根本差异所导致的一个问题. 对于像"
      (Code "DEFAULTF") "和" (Code "TYO") "这样在MacLISP中用于两种目的的变量, 有必要使用"
      (Code "SYMEVAL") "来指明所要的是变量, 而不是函数.)")
   (P (Code "(SYMEVAL 'TYO)")
      "引用的是终端的文件对象; 它被用来在编译文件时向用户打印出消息. "
      "各种信息也被打印到文件中, 包括标识和时间戳. 打印到输出文件中的" (Code "DECLARE")
      "形式包含标准参数寄存器的名字, 以及" (Code "**ENV**") ", " (Code "**FUN**") "和"
      (Code "**NARGS**") ". (这就是为什么" (Code "USED-TEMPLOCS")
      "不需要生成标准参数寄存器的名字 " -- " 这个单一的全局声明涵盖了它们.) 第二个"
      (Code "DECLARE") "形式向MacLISP编译器定义了一个称为" (Code "DISPLACE")
      "的函数, 出于与SCHEME宏的实现有关的隐晦原因.")
   (P (Code "TRANSDUCE")
      "完成处理输入文件的主要工作. 当它完成时, 另一个时间戳被打印到输出文件中, "
      "以便可以确定所消耗的真实时间; 然后计算并打印运行时间的统计数字, "
      "以及 (如果有的话) 出现的错误的数目. 接着输出文件被重命名为"
      (Q (Code "firstname LISP"))
      "并关闭. 返回统计消息, 以使得它将作为终端上的最后一条消息打印出来.")
   (Listing "66")
   (PageHead "67")
   (P (Code "TRANSDUCE") "逐个处理来自" (Code "IFILE") "的形式, 调用"
      (Code "PROCESS-FORM") "在每个形式上做真正的工作. " (Code "PROCESS-FORM")
      "可能会将结果打印到" (Code "OFILE") "上, 也可能会返回一个要保存的" (Q "杂项形式")
      "的列表. {译注: 原文为random forms, 这里的random是黑客行话, "
      "意思是杂七杂八的, 不属于特定类别的, 与随机性无关.}")
   (P (Q "杂项形式") "这回事, 与正在编译的文件可能包含不是函数定义的形式这一事实有关. "
      "人们期望的是, 当加载该文件时, 这些形式会在加载过程中被求值, "
      "而如果是解释器加载原来的源形式的文件, 那么事实上确实如此.")
   (P "现在MacLISP提供了一种在已编译文件之内对杂项形式求值的设施, 但是它们是作为"
      (Em "MacLISP") "形式来求值的, 而不是作为" (Em "SCHEME")
      "形式. 为了绕过这整个问题, 我选择了另一种解决方案. "
      "文件中的所有杂项形式都被累积起来, 然后作为一个名为" (Q (Code "INIT-firstname"))
      "的函数的体来编译. 以这种方式, 一旦加载了已编译的代码, 用户就应该说"
      (Code "(INIT-firstname)") ", 以使得这些杂项形式被求值.")
   (P "这个想法本来会完美地行得通, "
      "只不过文件中典型地有大量的杂项形式 (宏定义会创建一两个杂项形式以及该宏函数的定义). "
      "将所有的杂项形式一起放到单个函数中, "
      "往往会创建一个对于RABBIT来说太大而无法编译的函数, 考虑到PDP-10的内存限制. "
      "因此, " (Code "TRANSDUCE") "中用于此目的的四行代码已经通过在每行开头加上"
      (Q (Code ";")) "而被注释掉了.")
   (P "最终的解决方案是, 将每个杂项形式都编译为其自己的函数, "
      "并安排所有这些小函数串接起来; 每个函数执行一个杂项形式, 然后调用下一个. 对"
      (Code "INIT-firstname") "的调用启动这条链.")
   (P "那么, 这就是" (Code "TRANSDUCE") "中的大" (Code "DO")
      "循环的目的: 为杂项形式构造所有的小函数. " (Code "PROCESS-FORM")
      "的第三个参数可以是" (Code "NIL") ", 这会抑制在终端上打印任何消息; "
      "这使得用户不必看到数十或者数百条关于编译这些初始化函数的无趣消息. 然而, "
      "为了使用户不会因长时间的停顿而感到惊慌, 会首先打印一条消息, "
      "说明有多少个杂项形式.")
   (P (Code "READIFY") "实现了如下的MacLISP约定, 即如果" (Em "变量") (Code "READ")
      "的值是非nil的, 那么那个值就是要使用的读入函数; 而如果它是" (Code "NIL") ", 那么"
      (Em "函数") (Code "READ") "就是读入函数. (例如, 这个" (Q "钩子")
      "就是CGOL得以工作的方法.)")
   (Listing "67")
   (PageHead "68")
   (P (Code "PROCESS-FORM") "接受一个形式, 一个输出文件, 以及一个说明是否要" (Q "吵闹")
      "的开关. 该形式被归入许多特殊情形之一, 并相应地处理. 所返回的值是一个供"
      (Code "TRANSDUCE") "保存以待之后处理的" (Q "杂项形式") "的列表.")
   (P "原子虽然相当没用, 但会被直接转送到输出文件.")
   (P (Code "DEFINE") "形式定义了要编译的函数, 它被给予" (Code "PROCESS-DEFINE-FORM")
      ". 这是有意思的情形, 我们将在下一页讨论它.")
   (P "从MacLISP流传下来的一个特殊的hack是, 形式" (Code "(PROGN 'COMPILE ...)")
      " (以及对于SCHEME来说, 类似的" (Code "(BLOCK 'COMPILE ...)")
      ") 应该被这样处理, 即该" (Code "PROGN") " (或" (Code "BLOCK")
      ") 的第一个子形式之后的所有子形式, 都应该像是它们作为" (Q "顶层")
      "形式从文件中读入的那样来处理. 例如, "
      "这允许一个宏调用生成多于一个要编译的形式. 有必要累积对" (Code "PROCESS-FORM")
      "的各个调用的所有结果, 以便可以将它们集中地返回.")
   (P (Code "PROCLAIM")
      "形式包含一个要由RABBIT在编译时求值的形式的集合. 求值是这样完成的: 构造一个"
      (Code "LAMBDA") "形式, 使用SCHEME的原语" (Code "ENCLOSE")
      "来创建一个闭包, 然后调用该闭包. 作为一项特殊的服务, 变量" (Code "OFILE")
      "对于被求值的形式是可见的, 以使得它如果想要的话可以将信息打印到输出文件.")
   (P (Code "DECLARE") "形式意图是要被MacLISP编译器看到的, 所以它被直接传递下去.")
   (P (Code "COMMENT") "形式仅仅被消除. (也可以直接将其传递过去而没有任何害处.)")
   (P (Code "DEFUN") "形式被直接传递, 以供MacLISP编译器编译.")
   (P "是宏调用的形式会被展开并重新处理. 作为一个特殊的hack, 其中是对" (Code "DEFMAC")
      ", " (Code "SCHMAC") "或" (Code "MACRO")
      "的调用的那些还会被求值 (MacLISP求值就够了), "
      "以使得所定义的宏可用于编译文件中后面对它的调用.")
   (P "任何其他的形式都被认为是" (Q "杂项") "的, 并被返回给" (Code "TRANSDUCE") ", "
      (Em "倘若") (Code "*BUFFER-RANDOM-FORMS*") "是非" (Code "NIL")
      "的. 提供这个开关, 是为了应对有必要强制在文件的早期输出某个杂项形式 (例如一个"
      (Code "ALLOC")
      "形式) 的情况. 在这种情形下, 任何杂项形式都必须是既可以由MacLISP求值, "
      "也可以由SCHEME求值的. (这一要求就是RABBIT具有像" (Q (Code "(SET' FOO ...)"))
      "这样的杂项形式的原因; " (Code "SETQ") "对于SCHEME是不可接受的, 而" (Code "ASET'")
      "对于MacLISP是不可接受的, 但是" (Code "SET'")
      "碰巧在两种语言中都能用来设置全局变量.) RABBIT自身在第1页的一个" (Code "PROCLAIM")
      "形式中将" (Code "*BUFFER-RANDOM-FORMS*") "设置为" (Code "NIL") ".")
   (Listing "68")
   (PageHead "69")
   (P (Code "PROCESS-DEFINE-FORM") "对SCHEME所允许的三种" (Code "DEFINE") "格式消除歧义:"
      (CodeB "(DEFINE FOO (LAMBDA (X Y) ...))
(DEFINE FOO (X Y) ...)
(DEFINE (FOO X Y) ...)")
      "并构造一个处于标准形式的恰当的" (Code "LAMBDA") "表达式.")
   (P (Code "PROCESS-DEFINITION") "接受这个" (Code "LAMBDA")
      "表达式, 并在一些错误检查之后编译它. 然后它进行清理, 并且如果想要的话, "
      "在控制台上打印一条消息, 大意是该函数已被成功编译.")
   (P (Code "CLEANUP")
      "被用来清除由编译过程所遗留下来的不再需要的垃圾 (但是它们在编译期间是有用的, "
      "不论是对于编译本身, 还是仅仅为了在编译过程失败时进行调试).")
   (P (Code "REPLACE") "与这样的宏有关, 它们用展开后的形式取代对其的调用, "
      "但是保留足够的信息来撤销这一点. " (Code "REPLACE") "撤销它, 并丢弃所保存的信息. ("
      (Code "DISPLACE") "设施通常反正是关闭的, "
      "它只被用来在编译器本身在SCHEME解释器下运行时使其运行得更快. "
      "当RABBIT还运行得不够好以至于无法编译自身时, 这有很大的用处!)")
   (P (Code "GENFLUSH") "从MacLISP的" (Code "OBARRAY") "中移除由" (Code "GENTEMP")
      "所创建的所有临时生成的符号.")
   (P (Code "MAPATOMS") "形式从" (Code "OBARRAY")
      "上的每个原子中移除所示的那些属性. 与精确记录哪些原子被创建了这样的属性相比, "
      "这花费更多的时间, 但是占用更少的空间.")
   (Listing "69")
   (PageHead "70")
   (P (Code "SEXPRFY") "和" (Code "CSEXPRFY")
      "是调试辅助工具, 它们接受一棵结点树或cnode树, "
      "并产生其所表示的代码的一个相当可读的S-表达式版本. 它们被先前所定义的" (Code "SX")
      "和" (Code "CSX") "宏使用. " (Code "SEXPRFY") "的" (Code "USERP")
      "开关规定在这种构造中应该使用内部变量名还是用户变量名.")
   (Listing "70")
   (PageHead "71")
   (P (Code "CHECK-NUMBER-OF-ARGS") "被" (Code "COMPILE") "和" (Code "ALPHA-COMBINATION")
      "用来确保函数调用和定义在函数所接受的参数的数目上是一致的. 如果检测到不匹配, "
      "就会发出警告. 这项检查常常会捕获各种打字错误. 参数" (Code "DEFP") "是"
      (Code "NIL") ", 除非这个调用是代表一个定义而不是一个调用. 使用" (Code "DEFINED")
      "属性只是为了能够给出更加全面的警告.")
   (P (Code "*EXPR") "和" (Code "*LEXPR") "是适合在" (Code "PROCLAIM")
      "形式中使用的两个特殊形式, "
      "用来声明某些名字引用的是MacLISP函数而不是SCHEME函数. 一个例子, 用于"
      (Code "PRINT-SHORT") ", 出现在RABBIT的第1页上.")
   (P (Code "DUMPIT") "为RABBIT建立一个简单的用户界面. "
      "在将已编译的RABBIT加载到SCHEME运行时系统之后, 调用" (Code "(DUMPIT)")
      "会初始化RABBIT, 然后挂起MacLISP环境, "
      "挂起时所给的参数是一个用以转储内存映像的ITS命令. "
      "当之后加载并恢复这个内存映像时, " (Code "DUMPIT") "会打印" (Q (Code "FILE NAME:"))
      "并读入一行. 用户所需要做的全部事情, "
      "就是键入一个文件名和一个回车来编译该文件. 当这完成时, 对" (Code "QUIT")
      "的调用会杀死RABBIT作业.")
   (P (Code "STATS") "打印出在" (Code "*STAT-VARS*") "中所列出的计数器里累积的统计数字. "
      (Code "RESET-STATS") "重置所有的计数器.")
   (Listing "71")))
