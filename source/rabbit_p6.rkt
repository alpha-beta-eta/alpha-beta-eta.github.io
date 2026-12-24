#lang racket
(provide rabbit_p6)
(require "rabbit_defs.rkt")
(define rabbit_p6
  (list
   (H2 #:attr* '((id "appendix")) "附录")
   (P "我们在这里呈现RABBIT的完整的可工作的源代码, 它用SCHEME写成. (代码的清单由" (Q "@")
      "清单生成器产生, 它由Richard M. Stallman, Guy L. Steele Jr. "
      "以及其他贡献者编写.)")
   (P "代码呈现在相继的奇数页上. 对代码的注解在其对面的偶数页上. "
      "清单的末尾有一份索引, 指明了每个函数定义于何处. {译注: 在本译文中, "
      "清单的每一页都以该页的页眉为标题, 先给出注解, 再给出代码. "
      "清单原本的行号已略去. 末尾的索引由译者根据代码重新生成.}")
   (P "应该强调的是, RABBIT并不是以效率为特定目标来编写的. 相反, "
      "首要的目标是清晰性, 易于调试, 以及在开发过程中对于不断变化的算法的适应性. "
      "许多信息被生成, 从未被编译过程所使用, 然后被丢弃, "
      "这仅仅是为了如果出现某种故障, 可以更容易地进行事后分析. "
      "用于编译的信息往往被保留得比必要的更久. 总体的方法是创建一个大的数据结构, "
      "然后一步一步地填充槽, 从不丢弃任何东西, 即便它可能不再被需要.")
   (P "算法的速度可以得到提高, 尤其是优化器, 它往往不必要地重新计算信息. 然而, "
      "确定重新计算是否必要将会使算法变得杂乱, 使其更难以阅读和修改, "
      "所以这就省略了. 类似地, 某些改进可以极大地减少所使用的空间. "
      "RABBIT中较大的函数在内存为256K字的PDP-10上只能勉强被编译. 然而, "
      "我们认为值得将额外的信息尽可能长久地保留为可用的.")
   (P "RABBIT的实现大概花费了三个人月. 这包括丢弃原来的优化器并完全重写它, "
      "以及在SCHEME语言发生某些变化时作出适应. 大约一个人月的工作之后, "
      "没有优化器的RABBIT就可以运行了. "
      "论文是在优化器的第一个版本被证实能够工作之后写成的. "
      "剩余的时间则花费在分析第一个优化器的缺陷, 编写第二个版本, 适应语言的变化, "
      "进行性能测量, 以及在RABBIT自身以外的程序上测试RABBIT.")
   (P "RABBIT的主要模块大致是这样组织的:")
   (Outline
    '(0 ("COMFILE" "TRANSDUCE" "PROCESS-FORM") "(簿记和文件处理)")
    '(1 ("COMPILE") "(编译一个函数定义)")
    '(2 ("ALPHATIZE") "(转换输入, 重命名变量)")
    '(3 ("MACRO-EXPAND") "(展开宏形式)")
    '(2 ("META-EVALUATE") "(源到源的优化)")
    '(3 ("PASS1-ANALYZE") "(初步的代码分析)")
    '(4 ("ENV-ANALYZE") "(环境分析)")
    '(4 ("TRIV-ANALYZE") "(平凡性分析)")
    '(4 ("EFFS-ANALYZE") "(副作用分析)")
    '(3 ("META-IF-FUDGE") "(变换嵌套的IF表达式)")
    '(3 ("META-COMBINATION-TRIVFN") "(常量折叠)")
    `(3 ("META-COMBINATION-LAMBDA") ,(Span "(" $beta "转换)"))
    '(4 ("SUBST-CANDIDATE") "(代换的可行性)")
    '(4 ("META-SUBSTITUTE") "(代换, 归并)")
    '(2 ("CONVERT") "(转换为延续传递风格)")
    '(2 ("CENV-ANALYZE") "(环境分析)")
    '(2 ("BIND-ANALYZE") "(绑定分析)")
    '(2 ("DEPTH-ANALYZE") "(寄存器分配)")
    '(2 ("CLOSE-ANALYZE") "(环境结构设计)")
    '(2 ("COMPILATE-ONE-FUNCTION") "(生成代码, 产生一个模块)")
    '(3 ("COMPILATE") "(为一个子例程生成代码)")
    '(4 ("COMP-BODY") "(编译过程体)")
    '(4 ("ANALYZE") "(生成产生值的代码)")
    `(4 ("TRIVIALIZE") ,(Span "(生成" (Q "平凡") "的代码)")))
   (P "{译注: 最后一行的" (Code "TRIVIALIZE") ", 原文写作" (Code "TRIV-ANALYZE")
      ", 应为笔误: 生成平凡代码的例程是" (Code "TRIVIALIZE") " (见" (Pg "63") ").}")
   (PageHead "1")
   (P "那些" (Code "DECLARE") "形式是为了MacLISP编译器的利益, "
      "它将处理编译这个文件的结果 (即RABBIT编译自己的结果). "
      "前几个形式涉及开关的设置, MacLISP编译器之内的内存分配, "
      "以及加载在编译时必须可用的辅助函数.")
   (P "大块的" (Code "SPECIAL") "声明包含了文件中每个SCHEME函数的名字. 这是必要的, "
      "因为全局变量的运行时表示是MacLISP的" (Code "SPECIAL")
      "变量. 编译后的函数对象将驻留在MacLISP的值cell之中, "
      "而SCHEME函数通过这些cell互相引用.")
   (P "第二集" (Code "SPECIAL") "声明 (其名字以" (Q (Code "*"))
      "开头和结尾的变量) 指定了RABBIT全局使用的变量. 它们分为三类: "
      "包含SCHEME解释器的属性, 并作为编译器的参数的变量 (例如"
      (Code "**ARGUMENT-REGISTERS**")
      "); 主要用于调试目的, 用来控制某些编译器操作的开关 (例如" (Code "*FUDGE*")
      "); 以及某些函数的自有变量, 被用来生成对象或者收集统计数据 (例如"
      (Code "*GENTEMPNUM*") "和" (Code "*DEPROGNIFY-COUNT*") ").")
   (P (Code "PROCLAIM") "形式之于RABBIT, 正如" (Code "DECLARE")
      "形式之于MacLISP编译器. 它们为正在编译该文件的那个RABBIT化身提供声明. "
      "当RABBIT在正在被编译的文件中遇到" (Code "PROCLAIM")
      "形式时, 就会执行其子形式. (我们之后将会看到这是如何完成的.)")
   (Listing "1")
   (PageHead "2")
   (P "变量" (Code "*EMPTY*") "被初始化为一个独一无二的对象 (一个car为" (Code "*EMPTY*")
      "的列表单元 " -- " 这是为了没有其他对象能够与它" (Code "EQ")
      ", 但是在打印出来时又可以轻易地被识别), 它被用来初始化结构的部件. "
      "(我们之后将会看到这样的结构是如何定义的.) 我们不使用例如" (Code "NIL")
      "来表示空的部件, 因为" (Code "NIL") "可能是该部件的一个有意义的值. 谓词"
      (Code "EMPTY") "对于这个独一无二的对象为真.")
   (P (Code "TRIVFN") "是一个对于" (Q "平凡")
      "函数为真的谓词. 如果一个函数是MacLISP原语 (" (Code "EXPR") ", " (Code "SUBR") "或"
      (Code "LSUBR") "), 或者通过" (Code "*EXPR") "或" (Code "*LEXPR")
      "声明被宣告为原始的, 那么它就是平凡的.")
   (P (Code "(INCREMENT FOO)") "展开为代码" (Code "(ASET' FOO (+ FOO 1))") ".")
   (P (Code "CATENATE")
      "是一个可以想成是函数的实用宏. 给定任意数目的S-表达式, 它产生一个原子符号, "
      "其打印名是这些S-表达式的打印名的拼接. " "通常这些S-表达式将会是原子符号或者数字."
      (CodeB "(CATENATE 'FOO '- 43)  =>  FOO-43") (Code "GENTEMP")
      "被用来以指定的前缀生成一个新的唯一的符号. 全局变量" (Code "*GENTEMPNUM*")
      "从零开始并单调递增. 每次对" (Code "GENTEMP") "的调用都将前缀, 一个连字符, 以及"
      (Code "*GENTEMPNUM*")
      "的一个新值拼接起来. 因为所生成的符号的数字后缀随时间而递增, "
      "所以我们可以确定符号是以什么顺序生成的. 我们还将为不同的目的使用不同的前缀, "
      "以使得我们可以分辨出是编译器的哪个部分生成了给定的符号. 对于调试的目的而言, "
      "这些信息可能是无价的; 从出现在数据结构中的符号的名字, "
      "我们可以确定该结构是如何以及以什么顺序创建的. "
      "(这些生成的符号本身主要被用作简单的标记, 或者简单的结构 (属性表). "
      "打印名的使用相当于为每个标记或结构标上类型和创建的时间戳. "
      "类似LISP的语言鼓励包含这样的信息.)" (CodeB "(GENTEMP 'NODE)  =>  NODE-2534")
      "所有生成的符号的列表被维护在" (Code "*GENTEMPLIST*") "中. 可以调用"
      (Code "GENFLUSH") "来从MacLISP的obarray中切除所有生成的符号; 在编译一个大文件时, "
      "这周期性地是必要的, 以使得不需要的符号可以被垃圾回收. "
      "这些符号最初之所以会被intern到obarray上, "
      "是为了易于调试 (我们可以从调试断点以名字来引用它们). " (Code "GEN-GLOBAL-NAME")
      "被用来生成供编译后的代码用作运行时名字的符号. 出于测试的目的, "
      "这样的名字的前缀最初是" (Q (Code "?"))
      ", 但是会由文件转换器根据正在被编译的文件的名字来初始化. "
      "这使得分别编译的文件可以加载在一起, 而不必担心命名冲突.")
   (Listing "2")
   (PageHead "3")
   (P (Code "WARN") "是一个宏, 被用来打印关于正在被编译的不正确程序的通知. 它生成对"
      (Code "PRINT-WARNING")
      "的调用, 后者维护错误消息的计数和列表, 并打印消息, 以及任何相关联的有用的量."
      (CodeB "(WARN |FOO is greater than BAR| FOO BAR)") "将会打印 (假定" (Code "FOO")
      "和" (Code "BAR") "的值是" (Code "43") "和" (Code "15") ")"
      (CodeB ";Warning: FOO is greater than BAR
; 43
; 15")
      (Code "WARN") "只被用来报告正在被编译的程序中的错误. MacLISP的" (Code "ERROR")
      "函数则被用来发出编译器的内部不一致的信号.")
   (P (Code "ASK") "是一个宏, 它打印一条消息, 然后等待回答. 通常" (Code "NIL") "意味着"
      (Q "否") ", 而任何其他东西意味着" (Q "是") ".")
   (P (Code "SX") "和" (Code "CSX")
      "是调试辅助工具, 它们以可读的形式打印编译器内部的中间数据结构. 它们利用了"
      (Code "SPRINTER") " (MacLISP的" (Code "GRIND") "美观打印包的一部分) 以及下面定义的"
      (Code "SEXPRFY") "和" (Code "CSEXPRFY") ".")
   (P (Code "EQCASE") "宏提供了一个简单的分派控制结构. 第一个形式求值为一个项目, "
      "而关键字与该项目匹配的子句会被执行. 如果没有子句匹配, 就会发生错误. 例如:"
      (CodeB "(EQCASE TRAFFIC-LIGHT
  (RED (PRINT 'STOP))
  (GREEN (PRINT 'GO))
  (YELLOW (PRINT 'ACCELERATE) (CRASH)))")
      "展开为代码:"
      (CodeB "(COND ((EQ TRAFFIC-LIGHT 'RED) (PRINT 'STOP))
      ((EQ TRAFFIC-LIGHT 'GREEN) (PRINT 'GO))
      ((EQ TRAFFIC-LIGHT 'YELLOW) (PRINT 'ACCELERATE) (CRASH))
      (T (ERROR '|Losing EQCASE| TRAFFIC-LIGHT 'FAIL-ACT)))"))
   (Listing "3")
   (PageHead "4")
   (P "接下来的一组宏实现了带有具名部件的带类型的数据结构. " (Code "ACCESSFN") ", "
      (Code "CLOBBER") "和" (Code "HUNKFN")
      "使得可以定义非常一般的结构访问函数. 它们的精确操作与这里的阐述没有直接关系; "
      "说它们附属于下一页的" (Code "DEFTYPE") "宏就够了.")
   (P (Code "DEFTYPE") "定义带有具名部件的结构化" (Q "数据类型")
      ". 这些结构被实现为MacLISP的hunk. "
      "(hunk本质上是一种具有多于两个指针部件的列表单元; 可以将其想成是短的, "
      "固定长度的向量. hunk以函数" (Code "(CXR n hunk)")
      "来访问, 它返回hunk的第n个部件. " (Code "(RPLACX n hunk newval)")
      "类似地更改第n个部件. 因此" (Code "CXR") "和" (Code "RPLACX") "类似于" (Code "CAR")
      "/" (Code "CDR") "和" (Code "RPLACA") "/" (Code "RPLACD") ".)")
   (P "每个hunk的第0号槽是为" (Q "属性表")
      "保留的; RABBIT中没有使用这一功能. 第1号槽总是包含一个原子符号, "
      "它是类型的名字. 因此, 每个结构都明确地带有其类型. 形式" (Code "(HUNKFN TYPE 1)")
      "创建了一个称为" (Code "TYPE")
      "的函数 (实际上是宏), 当应用于hunk时, 它将取出第1号槽. "
      "hunk的第2号及之后的槽被用来包含具名部件. 结构" (Em "并不")
      "包含部件的名字. (然而, "
      "作为类型的名字的符号确实在其属性表上带有一个部件名的列表. "
      "这对于调试的目的是有用的. 例如, 有一个包可以美观打印结构化的数据类型, "
      "将部件明确地展示为名字-值的序对, 它就使用了这一信息.)")
   (Listing "4")
   (PageHead "5")
   (P "例如, 考虑形式" (CodeB "(DEFTYPE LAMBDA (UVARS VARS BODY))") "它定义了一个称为"
      (Code "LAMBDA") "的结构化数据类型, 具有三个具名部件" (Code "UVARS") ", "
      (Code "VARS") "和" (Code "BODY") ". 它还定义了一系列用于操作这个数据类型的宏.")
   (P "对于访问, 定义了宏" (Code "LAMBDA\\UVARS") ", " (Code "LAMBDA\\VARS") "和"
      (Code "LAMBDA\\BODY") ". 它们各自接受单个参数, 即一个类型为" (Code "LAMBDA")
      "的数据结构, 并返回恰当的部件. {译注: 原文此处写作类型为" (Code "VARIABLE")
      "的数据结构, 应为笔误.} (" (Code "TYPE") "函数也可以应用于这个数据对象, 并将返回"
      (Code "LAMBDA") ".)")
   (P "对于构造, 定义了宏" (Code "CONS-LAMBDA") ". 例如, 形式:"
      (CodeB "(CONS-LAMBDA (UVARS = LIST1)
             (VARS = LIST2))")
      "将会构造一个" (Code "LAMBDA") "结构, 其" (Code "TYPE") ", " (Code "UVARS") ", "
      (Code "VARS") "和" (Code "BODY") "槽分别被初始化为" (Code "LAMBDA") ", "
      (Code "LIST1") "的值, " (Code "LIST2") "的值, 以及" (Q "空对象") " (回忆上面的"
      (Code "EMPTY") "谓词). 在" (Code "CONS-xxx")
      "形式中, 任何部件名 (可能一个也没有!) 都可以被初始化, "
      "而任何没有提到的部件都将被初始化为空对象. (" (Q (Code "="))
      "符号是纯粹的句法糖, 有助于记忆. 它们可以省略.)")
   (P "对于部件的更改, 定义了宏" (Code "ALTER-LAMBDA") ". 例如, 形式"
      (CodeB "(ALTER-LAMBDA FOO
              (UVARS := LIST1)
              (BODY := (LIST A B)))")
      "将会更改" (Code "FOO") "的值 (它应该是一个" (Code "LAMBDA") "结构 " --
      " 不会对此进行检查) 的" (Code "UVARS") "和" (Code "BODY") "部件, 使其分别为"
      (Code "LIST1") "和" (Code "(LIST A B)") "的值. 单个" (Code "ALTER-xxx")
      "形式可以修改任何非零数目的部件. (" (Q (Code ":=")) "符号也是纯粹的句法糖.)")
   (P "使用这些结构定义的一大优点是, 在程序的开发期间非常容易添加或者删除部件. "
      "特别地, 当一个新部件被添加到一个类型时, "
      "没有必要找出该类型的对象的所有创建实例; "
      "它们会直接自动地将新的槽初始化为空对象. "
      "只有程序中与新部件的使用相关的部分才需要改变.")
   (Listing "5")
   (PageHead "6")
   (P "这一页上有两组实用函数. 一组操作属性表, 而另一组操作以列表表示的对象集合.")
   (P "对于" (Code "(ADDPROP SYM VAL PROP)") ", 符号" (Code "SYM") "的" (Code "PROP")
      "属性应该是一个由东西构成的列表. 如果对象" (Code "VAL")
      "还不是该列表的成员, 那么就将其添加到这个列表.")
   (P (Code "DELPROP") "执行" (Code "ADDPROP")
      "的逆操作; 它从作为符号的属性而找到的列表中移除一个对象.")
   (P (Code "(SETPROP SYM VAL PROP)") "将属性-值的序对" (Code "PROP") ", " (Code "VAL")
      "放到" (Code "SYM") "的属性表上; 但是如果" (Code "SYM") "已经具有一个"
      (Code "PROP") "属性, 那么这就是一个错误, 除非新值与现有的值相同 (即" (Code "EQ")
      "). 也就是说, 冗余的" (Code "SETPROP") "是允许的, 但冲突的则不允许.")
   (P (Code "(ADJOIN ITEM SET)") "产生新集合" (Code "SET") $cup "{" (Code "ITEM") "}.")
   (P (Code "UNION") "产生两个集合的并.")
   (P (Code "INTERSECT") "产生两个集合的交.")
   (P (Code "(REMOVE ITEM SET)") "产生新集合" (Code "SET") $- "{" (Code "ITEM") "}.")
   (P (Code "(SETDIFF SET1 SET2)") "产生集合" (Code "SET1") $- (Code "SET2") ".")
   (P "所有的集合运算都以非破坏性的方式完成; 也就是说, 给定的参数不会被修改. 例子:"
      (CodeB "(ADJOIN 'A '(A B C)) => (A B C)
(ADJOIN 'A '(B C D)) => (A B C D)
(UNION '(A B C) '(B D F)) => (D F A B C)
(INTERSECT '(A B C) '(B D F)) => (B)
(REMOVE 'B '(A B C)) => (A C)
(SETDIFF '(A B C) '(B D F)) => (A C)"))
   (Listing "6")
   (PageHead "7")
   (P (Code "PAIRLIS") "函数类似于LISP 1.5手册中的同名函数, 但并不完全相同. 差异在于, "
      "所产生的关联表的序对是2元素的列表, 而不是单个的cons. 这样做纯粹是为了使由"
      (Code "PAIRLIS") "产生的结构在打印时更加可读; 我们认为调试的便利值得额外的"
      (Code "CONS") "和访问时间."
      (CodeB "(PAIRLIS '(A B C) '(X Y Z) '((F P) (G Q)))
    =>  ((C Z) (B Y) (A X) (F P) (G Q))")
      (Code "COMPILE") "函数是编译器的主要顶层函数. 它负责按照顺序调用编译器的每个阶段. "
      (Code "NAME") "是函数的名字 (一个原子符号), 而" (Code "LAMBDA-EXP")
      "是相应的lambda表达式; 例如, 它们可以轻易地从SCHEME的" (Code "DEFINE")
      "形式中提取出来. " (Code "SEE-CRUD") "对于正常的处理为" (Code "NIL")
      ", 对于调试的目的则为" (Code "T") ". " (Code "OPTIMIZE")
      "是一个控制是否应该调用优化阶段的开关; 它可以是" (Code "T") ", " (Code "NIL")
      "或者" (Code "MAYBE") " (意味着询问 (人类) 调试者).")
   (P (Code "COMPILE") "之内的总体流程如下: 检查参数的数目; 将" (Code "ALPHATIZE")
      "应用于lambda表达式, 以产生第1趟的数据结构; 可选地优化这个数据结构; "
      "执行第1趟的分析; 将第1趟的数据结构转换为第2趟的 (延续传递风格的) 数据结构; "
      "执行第2趟的分析; 生成代码. " (Code "COMPILE")
      "的值是由代码生成器所产生的MacLISP代码.")
   (P (Code "PASS1-ANALYZE")
      "是一个单独的函数, 以使得它可以被优化器用来重新分析新创建的子表达式.")
   (P (Code "CL") "是一个调试工具. " (Code "(CL FOO)") "导致函数" (Code "FOO")
      " (它应该在编译器已被加载到其中的正在运行的SCHEME里得到定义) 被编译. "
      "各种调试设施, 例如" (Code "SEE-CRUD") ", 都会启用. 这是通过使用"
      (Code "TEST-COMPILE") "来完成的.")
   (Listing "7")
   (PageHead "8")
   (P "这里是用于第1趟的中间表示的结构化数据类型. 程序的每个片段都被表示为一个"
      (Code "NODE") ", 它带有与之关联的各种信息. " (Code "FORM") "部件是具有类型"
      (Code "CONSTANT") ", " (Code "VARIABLE") ", " (Code "LAMBDA") ", " (Code "IF") ", "
      (Code "ASET") ", " (Code "CATCH") ", " (Code "LABELS") "或" (Code "COMBINATION")
      "之一的结构. 这个结构保存特定于给定类型的程序结点的信息, 而" (Code "NODE")
      "结构本身保存程序结构的每个结点都需要的信息. (可以将" (Code "FORM")
      "部件想成是PASCAL的记录变体.)")
   (P (Code "ALPHATIZE") "例程及其伙伴接受函数的S-表达式定义 (一个lambda表达式), 并使用"
      (Code "NODE") "结构制作其副本. 这个副本和该S-表达式一样, 是一棵树. "
      "后续的分析例程都将在这棵树上递归, 沿着树上下传递信息, "
      "或者从父结点向子结点分发信息, 或者整理来自子结点的信息以传递回父结点. "
      "有些信息必须在树中横向地从一个分枝移动到另一个分枝; "
      "这完全是通过使用符号的属性表来完成的, "
      "通常是为变量的重命名而生成的那些符号 (既然所有横向的信息都与变量引用相关联 " --
      " 这并非偶然!).")
   (P "函数" (Code "NODIFY") "被用来构造结点, 其中某些槽会得到恰当的初始化. 特别地, "
      (Code "METAP") "槽被初始化为" (Code "NIL") ", 指明该结点尚未被"
      (Code "META-EVALUATE")
      "处理; 这一事实之后将在优化器中使用. 会为该结点生成一个名字, "
      "并将该结点放到该名字的属性表上. 这个属性只是为了调试的目的; 给定结点的名字, "
      "我们可以轻易地得到该结点. 名字本身也可能会被" (Code "CONVERT-COMBINATION")
      "用于另一个目的, 即表示作为该结点所表示的形式的值的中间量.")
   (Listing "8")
   (PageHead "9")
   (P (Code "ALPHATIZE")
      "接受一个要转换的S-表达式和一个环境. 后者是由2元素的列表构成的列表; "
      "每个2元素的列表都具有形式 (用户名 新名字). "
      "这被用来将每个变量重命名为一个唯一的名字. 唯一的名字在" (Code "ALPHA-LAMBDA") ", "
      (Code "ALPHA-LABELS") "和" (Code "ALPHA-CATCH")
      "之内生成, 在那里会遇到变量的绑定. 新名字的配对被附加到当时的环境的前端, "
      "而其结果被用作转换体的环境.")
   (P (Code "ALPHATIZE") "仅仅根据形式的类型, 分派给针对各种类型的子函数之一. "
      "它也会检测实际上是宏调用的形式, 并通过调用" (Code "MACRO-EXPAND")
      "来展开它们, 后者返回用以取代宏调用的形式. (" (Code "BLOCK")
      "被作为单独的特殊情形来处理. 在解释器中, " (Code "BLOCK")
      "是被特殊处理的, 而不是经过一般的" (Code "MACRO")
      "机制. 这纯粹是为了速度. 在编译器中将" (Code "BLOCK")
      "定义为宏可能会使编译器在其中运行的解释器产生混乱, "
      "所以我们决定在编译器中也简单地将" (Code "BLOCK") "作为特殊情形来处理.) "
      (Code "ALPHATIZE") "允许S-表达式包含以" (Code "NODE")
      "形式出现的已经转换过的代码; 这一事实被优化器所利用 (见下面的"
      (Code "META-IF-FUDGE") "), 但是在最初的转换中没有用处.")
   (P (Code "ALPHA-ATOM") "为数字以及特殊符号" (Code "NIL") "和" (Code "T") "创建"
      (Code "CONSTANT") "结构. 否则, 就创建一个" (Code "VARIABLE")
      "结构. 如果该符号 (它最好是一个符号!) 出现在环境中, 那么就使用新名字, "
      "否则使用该符号本身. 槽" (Code "GLOBALP") "被设置为" (Code "T")
      ", 当且仅当该符号不在环境中.")
   (P (Code "ALPHA-LAMBDA") "为所有的约束变量生成新名字. 然后它在使用" (Code "PAIRLIS")
      "将用户名/新名字的序对添加到环境之后, 转换其体. 其结果被用来制作一个"
      (Code "LAMBDA") "结构. 会为" (Code "UVARS") "槽制作变量列表的一个" (Em "副本")
      "; 它必须被复制, 因为之后" (Code "META-COMBINATION-LAMBDA")
      "可能会从该列表中剪掉一些元素. 如果是这样, 那么它也会剪掉" (Code "VARS")
      "中相应的成员, 不过那个列表是由" (Code "ALPHA-LAMBDA") "新cons出来的.")
   (Listing "9")
   (PageHead "10")
   (P (Code "ALPHA-IF") "简单地转换谓词, 后件和备选项, 并制作一个" (Code "IF") "结构.")
   (P (Code "ALPHA-ASET") "检查第一个参数是否未加引号. (目前RABBIT不允许计算出来的"
      (Code "ASET")
      "变量. 自从RABBIT写成以来, 这种计算出来的变量事实上已被SCHEME语言所禁止 "
      (Cite "Revised Report")
      ".) 为了简单起见, 它也不允许更改作为MacLISP原语的名字的全局变量. "
      "这一限制只与PDP-10 MacLISP的SCHEME实现的权宜性质有关, "
      "并不是该语言的一个本质问题. 这里使用的是" (Code "ERROR") "函数而不是"
      (Code "WARN") ", 因为这些问题难以纠正, 而且很少发生. 除了这些困难之外, "
      (Code "ALPHA-ASET") "与变量上的" (Code "ALPHA-ATOM")
      "非常相似; 它在环境中查找, 转换体, 然后构造一个" (Code "ASET") "结构.")
   (P (Code "ALPHA-CATCH") "为约束变量生成新名字" (Q (Code "CATCHVAR-nn"))
      ", 将其附加到环境上, 并转换体; 然后它构造一个" (Code "CATCH") "结构.")
   (P (Code "ALPHA-LABELS") "为所有的约束变量生成新名字" (Q (Code "FNVAR-n"))
      "; 然后它使用" (Code "PAIRLIS") "在" (Code "LENV")
      "中构造新的环境. 接着它使用这个环境转换所有被绑定的函数定义以及体. "
      "以这种方式, 所有的函数名对于所有的函数都是可见的. 然后创建一个" (Code "LABELS")
      "结构.")
   (Listing "10")
   (PageHead "11")
   (P (Code "ALPHA-LABELS-DEFN") "解析一条" (Code "LABELS")
      "定义子句. SCHEME语言的一项扩展 (就在 " (Cite "Revised Report")
      " 发表之后作出!) 允许" (Code "LABELS") "定义采取" (Code "DEFINE")
      "所允许的三种形式中的任何一种. 因此, 这个" (Code "LABELS") "形式实际上将"
      (Code "FOO") ", " (Code "BAR") "和" (Code "BAZ") "定义为等价的函数:"
      (CodeB "(LABELS ((FOO (LAMBDA (X Y) (BLOCK (PRINT X) (+ X Y))))
         (BAR (X Y) (PRINT X) (+ X Y))
         ((BAZ X Y) (PRINT X) (+ X Y)))
  (LIST (FOO 1 2) (BAR 1 2) (BAZ 1 2)))")
      (Code "ALPHA-BLOCK") "实现了" (Code "BLOCK") "的标准宏定义. " (Code "(BLOCK x)")
      "就是" (Code "x") ", 而" (Code "(BLOCK x . y)") "展开为:"
      (CodeB "((LAMBDA (A B) (B)) x (LAMBDA () (BLOCK . y)))") (Code "MACRO-EXPAND")
      "接受一个宏调用, 并将其展开为用以取代该宏调用的新形式. "
      "在PDP-10 MacLISP的SCHEME实现中, 有三种不同的宏. 类型" (Code "MACRO") "和"
      (Code "AMACRO") "由MacLISP代码定义, 所以其定义函数使用MacLISP原语" (Code "FUNCALL")
      "来调用. 类型" (Code "SMACRO")
      "由处于一个原子符号的值cell中的SCHEME代码定义; 因此使用" (Code "SYMEVAL")
      "来获取该值cell的内容, 然后调用这个SCHEME函数.")
   (P (Code "ALPHA-COMBINATION")
      "转换一个组合的所有子形式, 制作由它们构成的列表, 并创建一个" (Code "COMBINATION")
      "结构. 如果函数位置包含一个变量, 那么它会使用" (Code "CHECK-NUMBER-OF-ARGS")
      "进行一致性检查, 以确保存在正确数目的参数.")
   (Listing "11")
   (PageHead "12")
   (P "一旦S-表达式的函数定义被复制为一棵" (Code "NODE") "树, " (Code "COMPILE")
      "就会调用" (Code "PASS1-ANALYZE") "来填充各种信息. (如果要进行优化, 那么"
      (Code "COMPILE") "会转而调用" (Code "META-EVALUATE") ". " (Code "META-EVALUATE")
      "则以一种我们之后将会考察的协同例程式的方式来调用" (Code "PASS1-ANALYZE") ".) "
      (Code "PASS1-ANALYZE") "则依次调用" (Code "ENV-ANALYZE") ", " (Code "TRIV-ANALYZE")
      "和" (Code "EFFS-ANALYZE")
      ". 它们中的每一个都具有大致相同的结构. 每一个都接受一个结点和一个称为"
      (Code "REDOTHIS") "的标志. 通常" (Code "REDOTHIS") "是" (Code "NIL")
      ", 而信息尚未被安装到结点之中, 所以例程会着手分析该结点并安装恰当的信息.")
   (P "然而, 当由优化器调用时, 结点中可能已经有信息了, "
      "但是该信息可能由于优化变换而是不正确的或者过时的. 如果" (Code "REDOTHIS") "不是"
      (Code "NIL") ", 那么给定的结点" (Em "必须") "被重新分析, 即便信息已经存在. 如果"
      (Code "REDOTHIS") "事实上是符号" (Code "ALL")
      ", 那么给定结点的所有后代都必须被重新分析. 否则, 只有给定的结点需要重新分析, "
      "再加上任何根本没有安装过信息的后代. "
      "我们之后将会看到这些机制在优化器中是如何使用的.")
   (P (Code "ENV-ANALYZE") "的目的是为每个结点填充槽" (Code "REFS") "和" (Code "ASETS")
      ". "
      "前者是在该结点上方被绑定并在该结点处或其之下被引用的所有变量的新名字的集合 (以列表表示), "
      "而后者 (前者的一个子集) 是在该结点处或其之下出现于" (Code "ASET")
      "中的这种名字的集合. 这些列表是递归地计算的. " (Code "CONSTANT")
      "结点没有这样的引用; " (Code "VARIABLE") "结点 (其中" (Code "GLOBALP") " = "
      (Code "NIL") ") 引用其自身的变量. " (Code "ASET") "结点将其变量添加到其体的"
      (Code "ASET")
      "列表中. 大多数其他种类的结点仅仅将其直接后代的列表归并在一起. 为了满足"
      (Q "在该结点上方被绑定") "的要求, 那些绑定变量的结构 (" (Code "LAMBDA") ", "
      (Code "CATCH") ", " (Code "LABELS") ") 会从这两个集合中过滤掉它们自己的约束变量.")
   (P "作为一个例子, 考虑这个函数:"
      (CodeB "(LAMBDA (X)
  ((LAMBDA (Y)
     ((LAMBDA (W)
        (ASET' Z (* X Y)))
      (ASET' Y (- Y 1))))
   (- X 3)))")
      (Code "(- X 3)") "的结点将会具有" (Code "REFS") "列表" (Code "(X)") "和"
      (Code "ASET") "列表" (Code "()") ". " (Code "Z") "上的" (Code "ASET")
      "的结点将会具有" (Code "REFS=(X Y)") " (或许是" (Code "(Y X)") ") 和"
      (Code "ASETS=()") "; " (Code "Z") "并不出现在" (Code "ASETS")
      "列表中, 因为它没有在上方被绑定. 组合" (Code "((LAMBDA (W) ...) ...)")
      "的结点将会具有" (Code "REFS=(X Y)") "和" (Code "ASETS=(Y)") ". lambda表达式"
      (Code "(LAMBDA (Y) ...)") "的结点将会具有" (Code "REFS=(X)") "和" (Code "ASETS=()")
      ", 因为" (Code "Y") "被过滤掉了.")
   (Listing "12")
   (PageHead "12.1")
   (P "应该容易看出, 结点树的最顶层结点必然具有" (Code "REFS=()") "和" (Code "ASETS=()")
      ", 因为没有变量在其上方被绑定. 这一事实在" (Code "COMPILE")
      "中被用于一致性检查. (在写下上面这最后一句话之后, "
      "我注意到事实上并没有进行这项一致性检查, 而它是个好主意. 在安装之后, "
      "这项检查立即捕捉到了优化器中的一个微妙的bug. 一致性检查是有回报的!)")
   (P (Code "ENV-ANALYZE")
      "所完成的另一个目的是, 在约束变量的新名字上安装几个有用的属性. 两个属性"
      (Code "READ-REFS") "和" (Code "WRITE-REFS") ", 为每个变量积累引用它的"
      (Code "VARIABLE") "结点的集合, 以及引用它的" (Code "ASET")
      "结点的集合. 这些列表对于优化器非常重要. 非空的" (Code "WRITE-REFS")
      "集合还需要代码生成器采取特殊的行动.")
   (P "当遇到一个" (Code "LAMBDA") "结点时, 该结点被放到每个新名字的" (Code "BINDING")
      "属性之下, 而用户名被放到" (Code "USER-NAME") "属性之下; 它们只被用于调试.")
   (Listing "12.1")))
