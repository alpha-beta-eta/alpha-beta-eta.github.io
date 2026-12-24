#lang racket
(provide rabbit_p7)
(require "rabbit_defs.rkt")
(define rabbit_p7
  (list
   (PageHead "13")
   (P (Code "TRIV-ANALYZE") "为每个结点填充" (Code "TRIVP") "槽. 这是一个标志, 如果不是"
      (Code "NIL") ", 那么它指明由该结点及其后代所表示的代码是" (Q "平凡")
      "的, 即它可以作为简单的宿主机 (MacLISP) 代码来执行, 因为没有涉及SCHEME闭包. "
      "常量和变量是平凡的, 而具有平凡参数和可证明为平凡的函数的组合也是平凡的. "
      "尽管lambda表达式一般说来是非平凡的 (因为必须构造闭包), 但是对于"
      (Code "((LAMBDA ...) ...)")
      ", 即其函数为lambda表达式的组合, 我们作了特殊处理. 这之所以可能, "
      "是因为代码生成器实际上不会为该lambda表达式生成闭包. "
      "这是我们将会反复遇到的三分法的第一个例子. 组合被划分为三种: "
      "函数位置是lambda表达式的, 函数位置是平凡的MacLISP原语 (满足谓词" (Code "TRIVFN")
      ") 的, 以及所有其他的.")
   (P "一般说来, 所有其他的表达式是平凡的, 当且仅当其所有子部分都是平凡的. 请注意"
      (Code "LABELS")
      "是平凡的, 当且仅当其体是平凡的; 被绑定的函数的非平凡性不影响这一点.")
   (P "平凡性标志被第2阶段用来控制到延续传递风格的转换. 这又影响代码生成器, "
      "它将平凡的形式直接地编译为MacLISP代码, "
      "而不使用非平凡的SCHEME代码所需要的更为复杂的技术. "
      "完全避免平凡性分析也是有可能的; 最终的结果只不过是不那么优化的最终代码.")
   (Listing "13")
   (PageHead "14")
   (P (Code "EFFS-ANALYZE") "分析代码的副作用. 在每个结点中, 四个槽" (Code "EFFS") ", "
      (Code "AFFD") ", " (Code "PEFFS") "和" (Code "PAFFD")
      "会被填充. 每个都是一个副作用的集合, 它可以是符号" (Code "NONE")
      ", 意味着没有副作用; " (Code "ANY")
      ", 意味着所有可能的副作用; 或者一个由特定的副作用名字构成的列表. "
      "每个这样的名字规定了可能的副作用的一个类别. 典型的名字有" (Code "ASET") ", "
      (Code "RPLACD") "和" (Code "FILE") " (它意味着输入/输出事务).")
   (P "四个槽" (Code "EFFS") ", " (Code "AFFD") ", " (Code "PEFFS") "和" (Code "PAFFD")
      "涉及它们所在的结点及其下方的所有结点. 因此, "
      "每一个都是通过取所有直接后代的相应集合的并, "
      "然后再加入由当前结点所导致的任何效应来计算的.")
   (P (Code "EFFS") "是在当前结点处或其之下可能会引起的副作用的集合; " (Code "PEFFS")
      "是可以被" (Em "证明") "会在该结点处或其之下发生的副作用的集合. 由于RABBIT的无知, "
      "它们可能会有所不同. 例如, 组合" (Code "(RPLACA A B)") "的结点将会把副作用名字"
      (Code "RPLACA") "同时加入" (Code "EFFS") "和" (Code "PEFFS") ", 因为RABBIT知道"
      (Code "RPLACA") "会引起" (Code "RPLACA")
      "副作用 (它是如何知道的将在之后讨论). 另一方面, 对于组合" (Code "(FOO A B)")
      ", 其中" (Code "FOO") "是某个用户函数, RABBIT只能猜测" (Code "FOO")
      "可能会引起任何可以想象的副作用, 但是不能证明. 因此" (Code "EFFS") "将被强制为"
      (Code "ANY") ", 而" (Code "PEFFS") "则不会.")
   (P (Code "AFFD") "是有可能影响当前结点或其后代的求值的副作用的集合. 例如, "
      (Code "RPLACA") "副作用可能会影响" (Code "(CAR X)") "的求值, 但是另一方面, "
      (Code "RPLACD") "副作用则不会. " (Code "PAFFD")
      "是可以证明这一点的相应的副作用集合. (这个集合的" (Q "证明") "在意义上不如"
      (Code "PEFFS") "那么严格. 名字" (Code "RPLACA") "会被放进" (Code "(CAR X)") "的"
      (Code "PAFFD") "集合, 即便用户可能知道, 虽然他的程序中有对" (Code "RPLACA")
      "的调用, 但是没有一个会修改" (Code "X") ". 不管怎么说, " (Code "PEFFS") "和"
      (Code "PAFFD") "只被" (Code "CHECK-COMBINATION-PEFFS")
      "用来警告用户潜在的冲突, 并没有其他用途. 另一方面, " (Code "EFFS") "和"
      (Code "AFFD") "被优化器用来防止不恰当的代码移动. 因此, " (Code "EFFS") "和"
      (Code "AFFD") "必须是悲观的, 只在安全的一侧犯错; 而" (Code "PEFFS") "和"
      (Code "PAFFD") "是乐观的, 以使得用户不会被过多的警告消息所烦扰.)")
   (P (Code "CONS") "副作用受到特殊的处理. 引起" (Code "CONS")
      "副作用的结点不能被重复, 因为每个实例都将创建一个新对象; 但是, 虽然两个"
      (Code "RPLACA") "副作用不能不按顺序执行, 两个" (Code "CONS") "副作用却可以.")
   (P "变量的" (Code "AFFD") "和" (Code "PAFFD")
      "的计算取决于该变量是否是全局的. 如果是, 那么" (Code "SETQ") "和" (Code "RPLACD")
      "可能会影响它 (" (Code "RPLACD")
      "之所以会出现, 是由于PDP-10 MacLISP实现的特异之处); 否则, 如果确实有任何"
      (Code "ASET") "引用它 (在这种情形下" (Code "ENV-ANALYZE") "将会留下"
      (Code "WRITE-REFS") "属性), 那么" (Code "ASET")
      "可能会影响它; 再否则, 没有什么能够影响它. 类似的评论对于" (Code "ASET") "结点的"
      (Code "EFFS") "和" (Code "PEFFS") "的计算也成立. 名字" (Code "SETQ")
      "适用于全局变量的修改, 而" (Code "ASET") "适用于局部变量.")
   (Listing "14")
   (PageHead "15")
   (P "(尽管可以认为允许在变量上使用" (Code "ASET'")
      "是不干净的, 而像PLASMA中那样使用cell在语义上更加整洁, "
      "但是由于词法作用域的规则, 确实总是可以确定给定的变量是否在" (Code "ASET'")
      "中被使用过. 以这种方式, 我们可以说变量被编译器划分为两类: 隐含地是cell的, "
      "以及不是的.)")
   (P "闭包 (" (Code "LAMBDA") "表达式) 会引起" (Code "CONS")
      "副作用. 这与其说是因为SCHEME程序依赖于能够在闭包上执行" (Code "EQ")
      " (在SCHEME的语义中规定这一点是否合理尚不清楚), "
      "不如说是因为在一个闭包就足够的时候没有理由创建两个闭包. 将" (Code "CONS") "加入"
      (Code "EFFS") "将会防止优化器创建这样的重复代码. 相同的想法对于" (Code "LABELS")
      "也成立 (其内部有" (Code "LAMBDA") "表达式).")
   (P "请注意" (Code "LAMBDA") "结点" (Em "并不")
      "将来自其体的集合的信息添加到其四个集合中. 这是因为" (Code "LAMBDA")
      "表达式的求值并不会立即对体求值. 只有在之后, 当所得到的闭包被调用时, "
      "体才会被执行.")
   (P (Code "EFFS-UNION") "给出两个副作用集合的并. 它知道特殊符号" (Code "NONE") "和"
      (Code "ANY") ".")
   (P (Code "EFFS-ANALYZE-IF") "为" (Code "IF")
      "结点计算副作用集合. 之所以将其做成单独的函数, 仅仅是因为它的代码过于庞大; "
      "它必须为四个集合中的每一个执行三路的并.")
   (P (Code "EFFS-ANALYZE-COMBINATION") "为" (Code "COMBINATION")
      "结点计算副作用集合. 首先分析函数, 然后是参数. " "四个集合在所有参数上的并被积累在"
      (Code "EF") ", " (Code "AF") ", " (Code "PEF") "和" (Code "PAF") "中. 会调用"
      (Code "CHECK-COMBINATION-PEFFS") "来警告用户任何可能违反"
      (Q "SCHEME有权选择以何种顺序对组合的子形式求值")
      "这条规则的情况. 最后, 根据函数位置的形式, 有三种情形.")
   (P "如果它是一个变量, 那么就在该变量名的属性表上搜索关于该函数的信息. "
      "(为局部变量生成的名字永远不会有任何这样的信息; 因此只会为全局变量找到信息.) "
      "这一信息被用来扩充集合. (一种没有在RABBIT中使用的聪明技术是, 对于诸如"
      (Code "((LAMBDA (F) &lt;body1>) (LAMBDA (...) &lt;body2>))") "这样的情形, 其中"
      (Code "F") "表示一个" (Q "已知函数") " (见下面对于" (Code "BIND-ANALYZE")
      "的描述), 安排将" (Code "&lt;body2>") "的副作用信息放到" (Code "F")
      "的属性表上, 以帮助" (Code "&lt;body1>") "中的优化.)")
   (P "如果函数位置是一个" (Code "LAMBDA") "表达式, 那么该" (Code "LAMBDA")
      "表达式的体的四个集合被并入该" (Code "COMBINATION")
      "结点的四个集合. 这是因为在这种情形下, 我们知道" (Code "LAMBDA")
      "表达式的体将会在执行该" (Code "COMBINATION") "结点的过程中被执行.")
   (P "在任何其他情形下, 会计算出一个未知的函数, 所以必须假定对于" (Code "EFFS") "和"
      (Code "AFFD") "而言任何副作用都是可能的.")
   (Listing "15")
   (PageHead "16")
   (P (Code "CHECK-COMBINATION-PEFFS") "检查一个组合的所有参数形式 (包括函数位置), "
      "看它们在副作用方面是否都互相独立. 如果不是, 就会发出警告. "
      "这是因为SCHEME的语义规定参数可以以任何顺序求值, 而用户不能依赖于特定的顺序.")
   (P "测试是通过比较该组合之内的所有参数对来进行的. 如果一个参数的副作用" (Q "可证明")
      "地能够影响另一个参数的求值, 或者如果它们都引起同一类别的副作用 (除了"
      (Code "CONS") ", 它是特殊的), 那么结果可能会取决于它们以何种顺序被求值. "
      "这个测试并不是完全严格的, 可能会在两个方向上出错, "
      "但是一个以合理方式编写的SCHEME程序" (Q "很可能") "会满足这个测试.")
   (P "这项检查由" (Code "EFFS-ANALYZE-COMBINATION") "中的开关" (Code "*CHECK-PEFFS*")
      "控制. 之所以提供这个开关, 是因为经验性的测试表明, "
      "执行该测试会使编译减慢百分之二十到三十. "
      "该测试在捕捉编程错误方面已被证明是有价值的, 所以通常是打开的, "
      "但是在编译人们对其有信心的程序时, 可以为了速度而将其关闭.")
   (P (Code "EFFDEF") "是一个展开为若干" (Code "DEFPROP")
      "形式的宏. 它被用来定义关于原始函数的副作用信息. 例如:"
      (CodeB "(EFFDEF CADR NONE (RPLACA RPLACD))") "陈述了" (Code "CADR")
      "不引起副作用, 并且" (Q "可证明") "地受到" (Code "RPLACA") "和" (Code "RPLACD")
      "类别的副作用的影响. 类似地:" (CodeB "(EFFDEF MEMQ NONE (RPLACA RPLACD) T)") "为"
      (Code "MEMQ") "规定了相同的信息, 但是" (Q (Code "T")) "意味着以常量参数对"
      (Code "MEMQ") "的调用可以被" (Q "折叠")
      " (即被求值, 而转而编译其结果), 尽管有某些副作用可能会影响它. "
      "这代表了一种判断, 即极不可能有人会编写一个程序来修改要给予" (Code "MEMQ")
      "的常量参数.")
   (Listing "16")
   (PageHead "17")
   (P "这一页包含许多标准原始函数的副作用信息的声明. 用来作出这些声明的" (Code "EFFDEF")
      "宏在前一页中得到了描述. {译注: 清单中的" (Code "(EFFDEF RPLACD (RPLACA) NONE)")
      "应为" (Code "(EFFDEF RPLACD (RPLACD) NONE)") ". 由于这个错误, 优化器会将"
      (Code "CDR") "移到" (Code "RPLACD") "之后: 在ITS上运行的RABBIT 571将"
      (Code "(LAMBDA (X) ((LAMBDA (Y) (BLOCK (RPLACD X 1) Y)) (CDR X)))") "应用于"
      (Code "(1 . 2)") ", 编译后得到" (Code "1") ", 而解释执行得到" (Code "2") ".}")
   (Listing "17")
   (PageHead "18")
   (P (Code "ERASE-NODE") "和" (Code "ERASE-ALL-NODES") "是用来调用" (Code "ERASE-NODES")
      "的方便的助记宏.")
   (P (Code "ERASE-NODES") "被优化器用来销毁由于某种优化而从程序树中移除的结点. 如果"
      (Code "ALLP") "是" (Code "NIL") " (" (Code "ERASE-NODE")
      "), 那么只有给定的结点被擦除; 如果它是" (Code "T") " (" (Code "ERASE-ALL-NODES")
      "), 那么给定的结点以及所有直接和间接的后代都被擦除.")
   (P "擦除一个结点可能涉及从属性表中移除某些属性. "
      "这对于维护这些属性的一致性是必要的. 例如, 如果擦除一个" (Code "VARIABLE")
      "结点, 那么就必须从该变量名的" (Code "READ-REFS")
      "属性中移除该结点. 优化器依赖于这一点, "
      "以使得例如它可以确定对一个变量的所有引用是否都已被擦除.")
   (P "应该顺便注意到, 原则上, 给定变量上的" (Code "ASET")
      "的所有出现都可能被擦除, 从而将其" (Code "WRITE-REFS") "属性减少为" (Code "NIL")
      ". 因为" (Code "VARIABLE") "结点上的" (Code "EFFS-ANALYZE") "计算使用了"
      (Code "WRITE-REFS") "属性, 所以在优化器移除了所有的" (Code "ASET") "结点之后, "
      (Code "VARIABLE") "结点的" (Code "AFFD") "集合中可能仍然会有" (Code "ASET")
      ". 由于优化器的树遍历规范, 这些" (Code "VARIABLE")
      "结点不会立即被重新分析. 然而, 这不会造成损害; 它只可能会导致优化器之后在考察"
      (Code "VARIABLE")
      "结点时比必要的更加谨慎. (如果这没有道理, 请在读过对优化器的描述之后再回来.)")
   (P "标志" (Code "*TESTING*") "被用来确定是否要从结点名字的" (Code "NODE")
      "属性中移除该结点. 在调试时, 保留这一信息以追踪优化器的行动是非常有用的; "
      "但是在为" (Q "生产")
      "目的编译一个大函数时, 被丢弃的结点可能会使内存膨胀, 所以必须从" (Code "NODE")
      "属性中移除它们, 以使得它们可以被LISP垃圾回收.")
   (Listing "18")
   (PageHead "19")
   (P (Code "META-EVALUATE") "是优化器的顶层函数. 它接受一个结点, "
      "并为一个等价的程序返回一个结点 (不必是同一个).")
   (P "结点中的" (Code "METAP") "标志被用来控制重新分析. " (Code "META-EVALUATE")
      "首先检查这个标志, 如果给定结点的" (Code "METAP") "标志不是" (Code "NIL")
      ", 意味着该结点已经被恰当地优化过了, 那么就立即返回该结点. 否则, "
      "它会更加仔细地考察该结点.")
   (P "关于优化器的组织的一些规则:")
   (P "[1] 由对" (Code "META-EVALUATE") "的调用所" (Em "返回") "的结点, 总是会设置其"
      (Code "METAP") "标志.")
   (P "[2] 在使用一个结点的后代中的任何信息之前, 这些后代必须被元求值.")
   (P "[3] 如果一个结点设置了其" (Code "METAP")
      "标志, 那么其所有的后代也都是如此. 而且, " (Code "REANALYZE1")
      "已经被应用于该结点, 所以由第1趟分析 (" (Code "ENV-ANALYZE") ", "
      (Code "TRIV-ANALYZE") "和" (Code "EFFS-ANALYZE") ") 所填充的所有信息都是最新的.")
   (P "当" (Code "COMPILE") "调用" (Code "META-EVALUATE") "时, 所有的" (Code "METAP")
      "标志都是" (Code "NIL") ", 并且尚未进行过第1趟分析. 粗略地说, "
      (Code "META-EVALUATE") "递归地调用自身, 自底向上地对结点树进行元求值. "
      "在对一个结点的所有后代进行元求值之后, 它应用" (Code "REANALYZE1")
      "以对该结点执行第1趟分析, 设置" (Code "METAP")
      "标志, 并返回该结点. 如果发生了非平凡的优化, 那么这一规范可以有例外.")
   (P "如果一个" (Code "IF") "结点的 (经过元求值的) 谓词部分本身是一个" (Code "IF")
      "结点 (并且设置了调试开关" (Code "*FUDGE*") "), 那么就会调用"
      (Code "META-IF-FUDGE") ". 如果它是常量, 那么该常量的值被用来选择后件" (Code "CON")
      "或者备选项" (Code "ALT") ". 然后另一个被擦除, 而该" (Code "IF")
      "结点本身也被擦除. 接着返回所选择的部件结点 (它已经被元求值过了). 统计计数器"
      (Code "*DEAD-COUNT*") "对这种" (Q "死代码消除") "优化的发生进行计数.")
   (P "另外两种有意思的情形是函数位置包含平凡函数或者" (Code "LAMBDA") "结点的"
      (Code "COMBINATION") "结点. " (Code "META-COMBINATION-TRIVFN") "和"
      (Code "META-COMBINATION-LAMBDA") "分别处理这些情形.")
   (Listing "19")
   (PageHead "20")
   (P "对于嵌套在另一个" (Code "IF") "之内的" (Code "IF")
      ", 会执行注释中所展示的变换. 这涉及构造一个具有恰当形式的S-表达式, 然后调用"
      (Code "ALPHATIZE") "来将其转换为一棵结点树. (结点树可以直接构造, 但是调用"
      (Code "ALPHATIZE") "更容易. 这就是为什么如果" (Code "ALPHATIZE")
      "在S-表达式中遇到一个" (Code "NODE") "就仅仅返回它; " (Code "META-IF-FUDGE")
      "会在其构造的S-表达式中插入各种结点.) 原来的两个" (Code "IF")
      "结点被擦除, 统计计数器" (Code "*FUDGE-COUNT*")
      "递增, 而新的表达式被元求值, 并取代嵌套的" (Code "IF") "结点而返回.")
   (P "(统计计数器表明, 这种优化以适中的频率进行, 产生于诸如" (Code "(IF (AND ...) ...)")
      "这样的情形.)")
   (P (Code "META-COMBINATION-TRIVFN")
      "对所有的参数执行标准的递归元求值, 然后检查该组合是否可以被" (Q "折叠")
      ". 如果所有的参数都是常量, 并且该函数没有副作用而且不会受到副作用的影响, "
      "或者具有" (Code "OKAY-TO-FOLD")
      "属性, 那么这就是可能的. 如果情况如此, 那么该函数被应用于参数, "
      "该组合结点及其后代被擦除, 统计计数器" (Code "*FOLD-COUNT*")
      "加一, 而包含其结果的一个新的" (Code "CONSTANT")
      "结点被创建并被元求值. 这通常可能发生于" (Code "(NOT NIL)") "=>" (Code "T")
      ", 或者" (Code "(+ 3 4)") "=>" (Code "7") ", 或者"
      (Code "(MEMQ 'BAR '(FOO BAR BAZ))") "=>" (Code "'(BAR BAZ)")
      ". 如果不允许这种优化, 那么就执行通常的重新分析并设置" (Code "METAP") "标志.")
   (P "(统计计数器表明, 即使在像RABBIT这样非常大的程序中, "
      "这种优化也只进行了不到十二次. 这可能是由于我的编程风格, "
      "或者是因为在RABBIT的代码中能够展开为可折叠代码的宏非常少.)")
   (Listing "20")
   (PageHead "21")
   (P (Code "META-COMBINATION-LAMBDA") "在具有形式" (Code "((LAMBDA ...) ...)")
      "的组合上执行数种有趣的优化. 它由数个调试开关控制, 并维护数个统计计数器, "
      "我们不会进一步描述它们.")
   (P "首先, 所有的参数, 但" (Em "不") "包括" (Code "LAMBDA") "表达式, 由第一个"
      (Code "DO") "循环来元求值. 接着, 该" (Code "LAMBDA") "结点的体被元求值, 并在第二个"
      (Code "DO") "循环中保存在变量" (Code "B") "里. 这个循环在" (Code "LAMBDA")
      "变量和相应的参数上迭代. 对于每个变量-参数对, " (Code "SUBST-CANDIDATE")
      "确定该参数是否" (Q "很可能") "可以合法地代换体中该变量的出现. 如果是, 那么就调用"
      (Code "META-SUBSTITUTE") "来尝试这样的代换. 当循环结束时, " (Code "B")
      "拥有执行了所有可能的代换的体. 然后再次对这个体进行元求值. "
      "(这样做的原因将在之后对" (Code "META-SUBSTITUTE") "的讨论中解释.)")
   (P "接着, 会尝试消除" (Code "LAMBDA")
      "变量. 如果一个变量没有剩余的引用, 并且参数或者没有副作用, "
      "或者已被成功地代换, 那么该变量及其相应的参数就可以被消除. "
      "(如果一个参数具有副作用, 那么只有在对相应变量的引用不超过一个的情况下, "
      (Code "SUBST-CANDIDATE") "才会许可尝试代换. 如果代换失败, 那么该参数不可以被消除, "
      "因为其副作用不能丢失. 如果代换成功, 那么该参数" (Em "必须")
      "被消除, 因为副作用不能重复.) "
      "一项一致性检查确保该变量事实上在体内没有被引用, 这由体的" (Code "REFS") "和"
      (Code "ASETS") "槽来确定; 然后删除该参数和变量, 并擦除该参数的结点.")
   (P "当所有可能的变量-参数对都已被消除时, 就有两种情形. 如果" (Code "LAMBDA")
      "没有剩余的变量, 那么包含它的组合可以被替换为该" (Code "LAMBDA")
      "结点的体. 在这种情形下, " (Code "LAMBDA") "和" (Code "COMBINATION")
      "结点被擦除. 否则, " (Code "LAMBDA") "和" (Code "COMBINATION")
      "结点被重新分析, 并设置其" (Code "METAP") "标志.")
   (P "(统计计数器表明, 当RABBIT编译自己时, 这三种优化会进行数百次. 之所以如此, "
      "是因为许多标准的宏都利用闭包来确保宏代码的局部变量不会与用户变量冲突. "
      "这些闭包往往可以被编译器代换到代码之中并消除.)")
   (Listing "21")))
