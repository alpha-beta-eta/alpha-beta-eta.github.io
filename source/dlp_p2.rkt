#lang racket
(provide dlp_p2)
(require "dlp_defs.rkt" "dlp_listing.rkt")
(define (Pin n . x*)
  (Dt (Span "(" n ") ") (apply Span x*)))
(define (BTable . x*) (apply CTable #:attr* '((border "1") (cellpadding "4")) x*))
(define (CRow . x*) (apply Row (map C x*)))
(define $log (Mi "log"))
(define $phi1 (_ $phi $1))
(define $phi2 (_ $phi $2))
(define (Sig str) (Mi str #:attr* '((mathvariant "normal"))))
(define dlp_p2
  (list
   (H2 "附录: 原型LISP处理器技术规约" #:attr* '((id "appendix")))
   (P "1978年11月的原型LISP处理器的工作名称为SIMPLE (Small Integrated Micro-Processor for Lisp Expressions, "
      "用于Lisp表达式的小型集成微处理器). 我们在此呈现完整的技术规约, 电路示意图以及微码. "
      "请记住, 这只是一个意在检验所涉想法的原型, 并不构成一个完整的可用处理器. 不过, 我们预期, 只要它真的能工作, "
      "就应该能够执行一些小而有趣的完整LISP程序.")
   (H3 "外部引脚规约")
   (P "SIMPLE预期连接到一个提供256个11位的字的存储器系统. 每个字划分为三个类型位" (C "T0-T2") "和八个地址位" (C "A0-A7")
      ". SIMPLE通过三十三个引脚与外部世界通信:")
   (Dl
    (Pin "11" (C* "IT0-IT2" "IA0-IA7") " (输入) [输入类型, 输入地址]")
    (Dd "来自存储器系统的输入数据.")
    (Pin "11" (C* "OT0-OT2" "OA0-OA7") " (输出) [输出类型, 输出地址]")
    (Dd "送往存储器系统的输出数据. 地址和写数据根据" (C "ADR") "和" (C "WRITE") "引脚在" (C "OA0-OA7")
        "上多路复用. (只有当探测控制为零时, 输出焊盘才实际包含这些信息" -- "见下文.)")
    (Pin "2" (C* "ADR" "WRITE") " (输出)")
    (Dd "当" (C "ADR") "为高时, 输出" (C "OA0-OA7") "包含给存储器系统的一个地址; 在这种情况下" (C "OT0-OT2") "是无关的. 当"
        (C "WRITE") "为高时, 输出" (C* "OT0-OT2" "OA0-OA7") "包含给存储器系统的写数据. 在这两种情况下, 控制信号从高变到低之后, "
        "输出都会保持一小段时间, 以允许恰当地锁存数据. 当两条线都为低时, 预期存储器系统将最近一次锁存的地址的存储器数据呈现给输入引脚"
        (C* "IT0-IT2" "IA0-IA7") ". SIMPLE从不同时升高" (C "ADR") "和" (C "WRITE")
        ". 没有握手过程; 假定存储器能够在所用的时钟周期时间之内响应, 或者在必要时能够使用" (C "FREEZE") "信号.")
    (Pin "3" (C "PC0-PC2") " (输入) [探测控制]")
    (Dd "这些信号仅用于测试, 通常接地. 输出引脚" (C* "OT0-OT2" "OA0-OA7") "和" (C "ADR")
        "通常包含给存储器系统的地址或写数据以及" (C "ADR") "信号. 若是探测控制" (C "PC0-PC2")
        "非零, 那么芯片内部的各种信号就会转而被选通到这些输出引脚上.")
    (Pin "1" (C "STUFF") " (输入)")
    (Dd "这个信号仅用于测试, 通常接地. 若是这个信号为高, 那么充当内部控制器的" (Q "微PC") "的状态位就会被强制地从输入引脚"
        (C* "IT0-IT2" "IA0-IA2") "装入. 同样的六位被用来装入两个微PC. 以这种方式, "
        "可以强制控制器进入任何给定的状态, 并探测所产生的输出信号. (这个设施也用来初始化芯片; 为此, 输入引脚"
        (C* "IT0-IT2" "IA0-IA2") "都应该为零.)")
    (Pin "1" (C "FREEZE") " (输入)")
    (Dd "这个信号仅用于测试, 通常接地. 若是这个信号为高, 那么控制器就在同一个状态中循环, 而不是前进. 这个信号让位于"
        (C "STUFF") ".")
    (Pin "2" (C* "PHI1" "PHI2") " (输入)")
    (Dd "两相非重叠时钟信号.")
    (Pin "2" (C* "VDD" "GND") " (输入)")
    (Dd "电源线."))
   (P "总计 (33) 个引脚.")
   (H3 "指令集")
   (P "SIMPLE所处理的" (Q "指令集") "实际上是SCHEME, 即LISP的一种方言, 的一个经过修改的版本. 这些树状的表达式本质上就是LISP的S表达式, "
      "构成了通常的LISP代码的一个稍微" (Q "编译") "过的版本. 这种编译的主要效果是预先计算变量在环境之中的位置, "
      "从而使得变量引用不需要搜索. 这又进而简化了环境以及过程的结构.")
   (P "当芯片初始化时, 它取一个给定的表达式 (它是如何给出的将在下面描述), 并使用一个空环境来对其求值. "
      "如果这个求值终止了, 那么求值的结果就被存储在存储器里, 芯片停机, 其求值器在一个死状态中循环. "
      "如果用光了存储器 (即在256个字中的最后一个被cons掉之后), 芯片也会停机, 其存储管理器在一个死状态中循环.")
   (P "当芯片被要求对一个表达式求值时, 它检视3位的类型域. 这提供了八个" (Q "操作码") ":"
      (CTable #:attr* '((cellpadding "4"))
       (Row "0 = 常量列表" "4 = 过程")
       (Row "1 = 常量符号" "5 = 条件 (if-then-else)")
       (Row "2 = 变量引用" "6 = 过程调用")
       (Row "3 = 常量闭包" "7 = 引用的常量")))
   (P "字的地址部分根据类型的不同有着不同的用途. 对于类型2, 它是所要引用的变量在环境中的位置的负数 (二的补码), "
      "其中环境的第一个元素编号为1 (因此以" (&- $1) "来引用). 对于类型0, 1, 3, 5和6, 地址指向两个连续的字中的第一个; "
      "第一个是cdr, 第二个是car. 对于类型4和7, 地址指向单独的一个字 (一个包含单个指针的记录), 为了与前一种情况兼容而称之为"
      (Q "cdr") ".")
   (P "对于类型0 (列表), 1 (符号) 或3 (闭包) 的对象求值就得到该对象本身; 这样的对象是" (Q "自求值")
      "的. (请注意, 这里符号与变量" (Em "不是") "一回事; 这种用法已经" (Q "编译掉")
      "了. 符号在这里的唯一用途在于它们是原子性的, 与之相对的是列表, 列表不是原子性的.)")
   (P "对于类型7 (引用) 求值返回该对象的cdr. 以这种方式, 任何对象, 而不仅仅是列表, 符号或者闭包, "
      "都可以作为常量数据包括在程序之中.")
   (P "对于类型2 (变量引用) 求值沿着环境链接 (取CDR), 其次数比表达式指针的地址部分中的数字的负数少一. 然后它取car, "
      "并返回这样找到的值.")
   (P "对于类型4 (过程) 求值得到指向一个新分配的字对的指针. 这个指针具有类型3 (闭包). 字对的car包含过程的cdr; 这是过程的代码体. "
      "字对的cdr包含当前环境 (即对于该过程对象求值时所处的环境). 以这种方式, 代码和环境绑在了一起 (成为一个闭包, 或者"
      (Q "FUNARG") "), 以便之后应用.")
   (P "条件 (类型5) 指向一个两个字的单元, 其cdr指向另一个两个字的单元. 条件对象的car是谓词表达式 (IF), cadr是后件表达式 (THEN), "
      "而cddr是备选项表达式 (ELSE). 首先对谓词表达式求值; 根据其结果是非NIL还是NIL, 接着对后件或者备选项求值, "
      "而丢弃另外那一个, 以产生条件的值.")
   (P "过程调用 (类型6) 是其中最复杂的. 它是一个长度不定的列表, 由cdr指针链接起来. 除了最后一个之外, 每个cdr指针必须具有类型0 (列表). "
      "最后一个cdr指针应该具有零地址和" (Em "非") "零的类型. 这最后的类型指明了所要执行的操作. 在沿着列表取CDR的过程中, "
      "SIMPLE对于car中的每个表达式求值, 保存所得的值. 这些值可以作为所要执行的操作的参数. 可用的操作有:"
      (CTable #:attr* '((cellpadding "4"))
       (Row "0 = &lt;更多参数>" "4 = ATOM")
       (Row "1 = CAR" "5 = PROGN")
       (Row "2 = CDR" "6 = LIST")
       (Row "3 = CONS" "7 = FUNCALL")))
   (P "对于操作" (C* "CAR" "CDR") "和" (C "ATOM") "应该有一个参数; 对于" (C "CONS") "则是两个. 对此不作检查. 对于"
      (C* "PROGN" "LIST") "和" (C "FUNCALL") "可以有任意非零数目的参数.")
   (P (C* "CAR" "CDR" "CONS" "ATOM") "和" (C "LIST") "是标准的LISP原始操作. " (C "LIST") "实际上是一个" (C "REVERSE-LIST")
      ", 因为它产生的是参数按照相反顺序排列的列表; 只有当参数的计算具有可能互相干扰的副作用时, 这一点才要紧. " (C "PROGN")
      "是一个标准的LISP原语, 它对任意数目的参数求值, 并只返回最后一个. 这只在使用了副作用时才有用. "
      "它被包括在原型之中主要是为了在" (C "EQ") "从设计中去掉之后顶替它, 因为" (C "PROGN")
      "幸运地平凡到了不需要额外微码的地步 (它与" (C "POPJ") "代码共享一个字).")
   (P (C "FUNCALL") "是调用用户过程 (实际上是闭包) 的操作. 最后一个参数 (" (Em "不是") "第一个!) 必须是一个闭包 (" (Em "不") "对此作检查!), "
      "它被应用于前面的参数. (" (Em "不") "作任何检查来看是否提供了正确数目的参数!) 闭包的体 (car) 在这样一个环境中被求值, "
      "该环境是通过将" (Em "所有") "参数接续 (NCONC) 到闭包的环境 (cdr) 的前面而产生的. 以这种方式, 实现了SCHEME或ALGOL中那样的"
      (Q "词法作用域") ". (因为相继的变量的集合是用" (C "NCONC")
      "接在一起的, 而不是cons到一个显示表上, 所以原型处理器中的环境取值的简单列表的形式, 而不是值的桶的列表的形式. "
      "这样做是为了变量引用可以仅仅是" (Q (Span "往回" $n "个")) ", 而不是" (Q (Span "往回" $n "个并往右" $j "个"))
      ".) 请注意, 闭包自身与其他参数一起被加到了环境之中. 以这种方式, 过程可以递归地引用自身.")
   (P "作为一个例子, 要求对表达式"
      (Cb "(APPEND '(A B C) '(D E F))")
      "求值的一个表达式, 包括" (C "APPEND") "自身的定义, 展示于附图之中.")
   (Fig fig-append (C "(APPEND '(A B C) '(D E F))") "的SIMPLE表达式")
   (H3 "初始化")
   (P "芯片的初始化方式是在升高" (C "STUFF") "的同时将输入引脚" (C* "IT0-IT2" "IA0-IA2") "保持为低, 并让时钟步进几个周期. 然后应该降低"
      (C "STUFF") ". 只要在某个时钟周期中" (C "FREEZE") "也为低, 芯片就会运行.")
   (P "存储器的初始内容应该如下:"
      (BTable
       (HRow "位置" "内容" "备注")
       (Row "0" (C "0|000") "NIL的cdr部分 (指向NIL)")
       (Row "1" (C "0|000") "NIL的car部分 (指向NIL)")
       (Row "2" (C "x|xxx") "T的cdr部分")
       (Row "3" (C "x|xxx") "T的car部分")
       (Row "4" (C "0|nnn") "自由存储的起点")
       (Row "5" (C "exp") "所要求值的表达式")
       (Row "6" (C "x|xxx") "为求值的结果保留")))
   (P "记号" (Q (C "t|aaa")) "的意思是一个类型为" (Q (C "t")) "而地址为" (Q (C "aaa")) "的指针. {译注: 原文将这个记号写作"
      (C "t|a") ".}")
   (P "NIL必须位于位置0, 而T位于位置2. 它们被内建谓词" (C "ATOM") "用作返回值. 请注意, NIL被视为一个列表. 位置5应该包含所要求值的表达式. "
      "表达式中额外的单元可以在适当的情况下占据位置6以上的其他存储器字. 位置4应该指向初始表达式中所使用的最后一个字. "
      "位置4所指向的字之后的字被假定为自由的, 可供" (Q "垃圾回收器") "分配. (实际上, SIMPLE没有垃圾回收器. 一旦存储已被分配过一遍, 它就倒地死去.) "
      "实际的自由存储指针并不维护在位置4中; 位置4一般是不变的. 它只用来初始化芯片内部的自由存储指针. 位置6为求值的结果保留; "
      "如果对位置5中的表达式的求值终止了, 那么所得的指针就被写入位置6, 处理器停机.")
   (H3 "寄存器/逻辑层次的描述")
   (P "在内部, SIMPLE组织成两个部分. 一个部分, EVAL, 关心的是求值算法. 另一个部分关心的是存储管理, 称为GC. 思考这种划分的一种方式是, "
      "GC提供了一集" (Q "子例程") ", EVAL使用它们来与存储器系统打交道. 以这种方式, "
      "EVAL可以基于一个链接列表的存储器系统来处理代码求值的细节. GC则以通常的" (Q "线性数组") "存储器系统来实现这个存储器系统.")
   (P "EVAL和GC这两个部分的每一个自身又划分为两个部分: 寄存器和控制器. 寄存器为类型/指针字提供存储, "
      "并在每个部分中由一条公共总线相连. 每个控制器都是一个以PLA加上一些杂项逻辑实现的有限状态机. 每个PLA都组织成一个微码ROM, 由一个"
      (Q "微PC") "来寻址, 并产生一集控制信号, 其中包括寄存器控制以及指示下一个状态的新的微PC.")
   (P "EVAL拥有五个寄存器, 称为V (Value, 值), X (Expression, 表达式), N (Environment, 环境), L (List of arguments, 参数的列表) 以及"
      "C (Control stack, 控制栈). 每个寄存器都可以盛放一个十一位的字, 由三个类型位" (C "T0-T2") "和八个地址位" (C "A0-A7")
      "构成. (因此这些位被称为" (C* "VT0" "VT1" "XA0" "NA6") "等等.) 它们由一条称为E总线的公共总线连接在一起. "
      "这些寄存器中的任何一个都可以从总线装入 (根据信号" (C* "LDV" "LDX" "LDN" "LDL" "LDC") ") 或者读出到总线 (根据信号"
      (C* "RDV" "RDX" "RDN" "RDL" "RDC") "). {译注: 原文写作从总线读出 (read from the bus), 应为笔误.} 此外, 寄存器X还有与之关联的递增逻辑. 信号" (C "RDX+")
      "致使X的内容加上1读出到E总线上. (这个递增器构成了EVAL的" (Q "ALU") "的" (Q "算术") "部分.) 类型位并不参与递增, 参与的只有地址位. "
      "(如果X的地址位全为一, 那么对X递增会读出全为零的地址部分, 但不会读出递增了的类型.)")
   (P "GC拥有三个半寄存器, 称为P, Q, R和S. 它们由一条称为G总线的公共总线相连. 它们可以从G总线装入 (根据信号"
      (C* "LDP" "LDQ" "LDR" "LDS") ") 并读回到G总线上 (根据信号" (C* "RDP" "RDQ" "RDR")
      "). 寄存器S不能读回到G总线上. 输出焊盘O通常由寄存器S的内容驱动; 因此寄存器S充当输出焊盘的锁存器. 寄存器P像寄存器X一样, "
      "有着与之关联的递增逻辑; P的内容加上1可以根据信号" (C "RDP+") "读出到G总线上. "
      "寄存器P的特殊之处 (不同于X) 还在于它的类型位总是零. 读出寄存器P总是强制将零送到" (C "GT0-GT2")
      "上, 而装入P总是丢弃类型位.")
   (P "以下是EVAL和GC的两个控制器所产生的信号的完整列表. (不幸的是, 连字符" (Q (C "-"))
      "既用作信号名中的分隔字符, 又用来指示以连续数字结尾的一系列信号名. 这两种情况可以通过连字符之前是否出现数字来区分.)")
   (BTable
    (HRow "EVAL" "信号名" "备注")
    (Row "6" (C "ENSTATE0-ENSTATE5") "下一状态")
    (Row "6" (C "EOSTATE0-EOSTATE5") "旧 (当前) 状态")
    (Row "2" (C* "ET-DISP" "EAZ-ETZ-DISP") "分派选择器")
    (Row "5" (C* "LDV" "LDX" "LDN" "LDL" "LDC") "寄存器装入控制")
    (Row "6" (C* "RDV" "RDX" "RDX+" "RDN" "RDL" "RDC") "寄存器读出控制")
    (Row "4" (C "GCOP0-GCOP3") "GC操作 (GC OPeration) 请求")
    (Row "3" (C "LIT0-LIT2") "三位的字面值")
    (Row "2" (C* "EA-LIT" "ET-LIT") "字面值读出控制")
    (Row "34" "个信号总计" ""))
   (Br)
   (BTable
    (HRow "GC" "信号名" "备注")
    (Row "6" (C "GNSTATE0-GNSTATE5") "下一状态")
    (Row "6" (C "GOSTATE0-GOSTATE5") "旧 (当前) 状态")
    (Row "2" (C* "GCOP-DISP" "GA-ZERO-DISP") "分派选择器")
    (Row "4" (C* "LDP" "LDQ" "LDR" "LDS") "寄存器装入控制")
    (Row "4" (C* "RDP" "RDP+" "RDQ" "RDR") "寄存器读出控制")
    (Row "3" (C* "CONN-I" "CONN-EA" "CONN-ET") "内部总线连接")
    (Row "1" (C "STEP-EVAL") "推进EVAL控制器")
    (Row "2" (C* "ADR" "WRITE") "存储器控制")
    (Row "28" "个信号总计" ""))
   (P "实际上, 某些信号只在其反相 (低电平有效) 的状态下被需要; 我们没有使用额外的零散反相器, 而是将PLA的编程反相, "
      "这样信号就以低电平有效的意义从PLA出来. 因此, 从PLA出来的实际上是这些信号: "
      (C* "-ENSTATE3" "-ENSTATE4" "-ENSTATE5" "-GNSTATE2" "-GNSTATE3" "-GNSTATE4" "-GNSTATE5") "和" (C "-STEP-EVAL")
      ". (这是连字符在信号名中的第三种用法: 前导连字符的意思是" (Q "低电平有效") "或者" (Q "反相") "的信号.)")
   (P "两个控制器并行地受时钟驱动. 在每一步, 每个控制器都锁存一个新的状态. 这个新的状态可以来自三个来源之一: 旧状态 (OSTATE), "
      "下一状态 (NSTATE), 或者输入焊盘 (I). 如果" (C "STUFF") "为高, 它就来自I. 如果" (C "STUFF") "为低而" (C "FREEZE")
      "为高, 它就来自OSTATE. 否则的话, 它来自NSTATE.")
   (P "上面的叙述包含两处不准确. 一处是EVAL控制器使用的不是" (C "FREEZE") ", 而是" (C "FREEZE-EVAL") ", 后者是计算为"
      (C "FREEZE") "和" (C "-STEP-EVAL") "的或 (OR) 的一个信号. 因此, EVAL控制器实际上在" (C "FREEZE") "为高或者" (C "STEP-EVAL")
      (Em "没有") "被GC控制器置起 (即" (C "-STEP-EVAL") (Em "被") "置起) 时使用OSTATE; 以这种方式, GC可以控制EVAL的推进.")
   (P "另一处不准确是每个控制器都有两条分派控制线, 它们可以致使NSTATE在进入FREEZE/STUFF选择器之前被修改. "
      "如果其中一条被置起 (两条都被置起的情况永远不应该出现), 那么特定的控制信号就与NSTATE的低位作或运算, 以产生新的状态 (如果"
      (C "STUFF") "和" (C "FREEZE") "如此选择的话). 这个设施为控制器的" (Q "微码")
      "提供了条件分派: 如果微字在NSTATE的低位提供了零位, 那么下一条微指令就根据所指定的控制信号来选取. 某些控制信号可以有效地被屏蔽, "
      "做法是在NSTATE中与这些信号相对应的位置指定一位. 可以对之进行分派的控制信号, 以及与之相对应的分派选择器, 有:"
      (BTable
       (HRow "控制器" "选择器" "所选择的与NSTATE作或运算的信号" "")
       (Row "EVAL" (C "ET-DISP") (C "ET0-ET2") "(8路分派)")
       (Row "EVAL" (C "EAZ-ETZ-DISP") (C* "EA-ZERO" "ET-ZERO") "(4路分派)")
       (Row "GC" (C "GCOP-DISP") (C "GCOP0-GCOP3") "(16路分派)")
       (Row "GC" (C "GA-ZERO-DISP") (C "GA-ZERO") "(2路分派)")))
   (P "如果E总线上的地址位 (" (C "EA0-EA7") ") 全为零, 那么" (C "EA-ZERO") "就被置起. 类似地, 如果E总线上的类型位 ("
      (C "ET0-ET2") ") 全为零, 那么" (C "ET-ZERO") "就被置起. (这一组中原本还要有第三个信号, 称为" (C "EQV")
      ", 若是E总线上的地址等于寄存器V中的地址则置起. 在设计的后期它被去掉了以节省面积. 然而, 它留下了一个后遗症: 对"
      (C "EA-ZERO") "和" (C "ET-ZERO") "的4路分派影响的是NSTATE的位3和4, 而不是位4和5, 这打破了预期的一般设计规则, 即分派影响的是NSTATE的低"
      $n "位.) 如果G总线上的所有地址位都为零, 那么" (C "GA-ZERO") "就被置起.")
   (P "EVAL控制器可以将特定的常量读出到E总线上, 而不是读出某个寄存器的内容. 这是通过置起" (C "EA-LIT") "或" (C "ET-LIT")
      "来做到的. 它们分别将地址" (C "(0,0,0,0,LIT0,LIT1,LIT2,0)") "读出到" (C "EA0-EA7") "上, 以及将" (C "LIT0-LIT2") "读出到"
      (C "ET0-ET2") "上. 以这种方式, 可以指定任何的常量类型, 以及一个小范围的" (Em "偶数")
      "地址 (八进制的0, 2, 4, 6, 10, 12, 14, 16" -- "结果只用到了前四个).")
   (P "GC控制器可以以特定的方式连接总线. 信号" (C "CONN-I") "将输入焊盘I连接到G总线; 因此输入焊盘对于G总线而言充当了一个"
      (Q "只读寄存器") ", 这与S寄存器 (输出焊盘通常与之相连) 充当一个" (Q "只写寄存器") "大致相同. 信号" (C "CONN-EA")
      "将E总线和G总线的地址位连接在一起; 类似地, " (C "CONN-ET") "独立地连接E总线和G总线的类型位. "
      "当它们如此相连时, EVAL和GC之中应该只有一个尝试将某个东西读出到其总线上; 另一个于是可以从这个来源装入一个或多个寄存器. "
      "因此, 这个总线连接设施为两组寄存器之间提供了双向的通信; 不过, 每个EVAL步骤只可以使用一个方向. "
      "之所以能够分别指定地址和类型的连接, 是因为GC经常会从G总线向E总线提供一个地址, 而与此同时EVAL会使用" (C "ET-LIT")
      "向E总线提供类型位.")
   (P "所有从PLA出来的信号都穿过一个称为探测多路复用器的结构. 在外部信号" (C "PC0-PC2") "的控制之下, 这些信号可以被选通到输出焊盘"
      (C* "OT0-OT2" "OA0-OA7") "和" (C "ADR") ", 用于外部测试的目的.")
   (P "信号" (C "PC0-PC2") "从二进制被解码为7中选1, 产生互斥的信号" (C* "PCA" "PCB" "PCC" "PCD" "PCE" "PCF") "和" (C "-PROBE")
      ". " (C "-PROBE") "通常是置起的 (" (C "PC0-PC2 = 000") "), 它允许输出焊盘正常地发挥作用. 其他的信号将内部信号选通到焊盘上, 如下:")
   (BTable
    (HRow "焊盘" "PCA=001" "PCB=010" "PCC=011" "PCD=101" "PCE=110" "PCF=111" "探测总线")
    (CRow "ADR" "GOSTATE5" "-GNSTATE5" "LDR" "RDQ" "---" "---" "GP6")
    (CRow "OT0" "GOSTATE4" "-GNSTATE4" "LDQ" "LDP" "---" "---" "GP5")
    (CRow "OT1" "GOSTATE3" "-GNSTATE3" "RDP" "RDP+" "---" "---" "GP4")
    (CRow "OT2" "GOSTATE2" "-GNSTATE2" "CONN-ET" "CONN-EA" "---" "---" "GP3")
    (CRow "OA0" "GOSTATE1" "GNSTATE1" "CONN-I" "-STEP-EVAL" "ADR" "WRITE" "GP2")
    (CRow "OA1" "GOSTATE0" "GNSTATE0" "GA-ZERO-DISP" "GCOP-DISP" "LDS" "RDR" "GP1")
    (CRow "OA2" "EOSTATE5" "-ENSTATE5" "LDC" "RDL" "---" "---" "EP6")
    (CRow "OA3" "EOSTATE4" "-ENSTATE4" "LDL" "RDN" "GCOP3" "GCOP2" "EP5")
    (CRow "OA4" "EOSTATE3" "-ENSTATE3" "LDN" "RDV" "GCOP1" "GCOP0" "EP4")
    (CRow "OA5" "EOSTATE2" "ENSTATE2" "LDV" "RDX+" "LIT2" "LIT1" "EP3")
    (CRow "OA6" "EOSTATE1" "ENSTATE1" "RDX" "LDX" "LIT0" "ET-LIT" "EP2")
    (CRow "OA7" "EOSTATE0" "ENSTATE0" "EAZ-ETZ-DISP" "ET-DISP" "EA-LIT" "RDC" "EP1"))
   (P "当" (C "PC0-PC2 = 100") "时, 输出焊盘不由任何来源驱动. 此外, 表格中的条目" (Q (C "---"))
      "指示的是不被驱动的输出. (原本的意图是所探测的OSTATE和NSTATE位的编号应该遵循OT和OA位的顺序. 在设计工作最后关头的匆忙之中, "
      "探测线意外地接反了. 这" (Q "只是") "一个优雅与否的问题" -- "探测多路复用器仍然会完成它的工作.)")
   (P "必须控制不止几个门的信号 (例如寄存器控制) 实际上被用来驱动超级缓冲器. 信号首先与" (C "PHI1")
      "作与非 (NAND) 运算, 然后用来控制一个反相的超级缓冲器. 超级缓冲器允许穿过寄存器阵列的长控制线被更快地驱动; "
      "尽管这在原型中也许并非必要, 但在一个拥有40位寄存器的更大版本中这很可能是一个好主意. 以" (C "PHI1") "来选通意在允许在"
      (C "PHI2") "期间对总线线路预充电, 若是想要这样做的话; 但是后来决定在原型中略去预充电.")
   (H3 "SIMPLE的微码")
   (P "我们在此呈现两个控制器的微码. 阅读时请记住, 这两个机器是并行地受时钟驱动的, 但是EVAL只在被来自GC的" (C "STEP-EVAL")
      "信号步进时才前进 (更确切地说, 在没有被" (C "-STEP-EVAL") "抑制时).")
   (P "基本的协议是GC处于一个循环之中, 不断地根据当前的EVAL微码字所请求的操作" (C "GCOP") "来执行" (C "GCOP-DISP")
      ". 当GC执行完所请求的操作时, 它步进EVAL, 然后返回其循环.")
   (P "EVAL基本上可以请求五种操作: " (C* "NOP" "CAR/CDR" "CONS/XCONS" "RPLACD") "以及装入/存储Q.")
   (P (C "NOP") "的意思是" (Q "什么也不做") "; 它用于EVAL只是想要在E总线上挪动东西的时候. GC花费两个周期来执行一个" (C "NOP")
      ": 一个用来对" (C "GCOP") "进行分派, 一个用来做" (C "STEP-EVAL") ". (两个控制器的同步性使得这两个操作不能同时进行. "
      "有避免这个问题的方法, 它们应该在全规模的版本中使用. 在原型中, 我们想要避免复杂的时序问题.) 因此, EVAL至多以GC的一半速度前进.")
   (P (C "CAR/CDR") "操作请求GC对存储器执行一个" (C "CAR") "或" (C "CDR") "操作. 这提供了许多变种, 以优化E总线和G总线之间的数据挪动. "
      "一般的约定是, 在一个" (C "CAR/CDR") "操作之后, 操作的结果留在Q中, 而原来的操作数留在R中. 基本的" (C "CAR") "和" (C "CDR")
      "操作从E总线取得其操作数; 结果留在Q中. " (C* "CDRQ" "CARQ" "CARR")
      "变种从所指示的寄存器 (Q或R) 取得其操作数, 并将结果返回到E总线 (也将其放进Q中). " (C* "CDRRX" "CARRX" "CDRQX")
      "变种从所指示的寄存器取得其操作数, 将结果放进Q中, 并且不尝试使用E总线. 以这种方式, EVAL可以请求GC做一些有用的事情, "
      "而与此同时用E总线做别的事情.")
   (P (C "CONS") "操作从E总线接受一个car指针, 取Q的内容作为cdr指针, 然后分配一个包含该car和cdr的新的两个字的单元. 指向结果的指针, "
      "带有类型0 (列表), 被留在Q中.")
   (P (C "RPLACDR") "操作改动R所指向的单元的cdr, 使之成为从E总线传来的指针.")
   (P "装入/存储Q的操作允许EVAL访问Q寄存器. " (C "RDQ") "请求GC将Q的内容传回到E总线. " (C "RDQA")
      "只要求地址位; EVAL通常使用" (C "ET-LIT") "从字面值提供类型位. " (C "LDQ") "将E总线的内容塞进Q中. (请注意, 名字" (C "RDQ")
      "和" (C "LDQ") "意在使人联想到标准的寄存器控制信号; 但是在这个上下文中它们" (Em "并不是") "这样的信号, 而是" (C "GCOP")
      "域的特定的值, 它们请求GC应用其同名的寄存器控制信号.)")
   (P (C "RDQCDRRX") "是" (C "RDQ") "和" (C "CDRRX") "的一种结合, 在少数特殊情形下有用; 也就是说, 执行一个" (C "CDRRX") ", 然后将Q的"
      (Em "旧") "内容传回到E总线. 这个操作打破了Q和R的约定: Q的确被置为" (C "CDRRX") "的结果, 但是R被用来包含Q的旧值, 而不是"
      (C "CDRRX") "的操作数.")
   (P "之所以有" (C "CAR/CDR") "操作的如此复杂的变种, 说来奇怪, 与几何布局的约束有关. 原型的原始设计只有三条" (C "GCOP")
      "控制线, 因而有八种可能的请求 (" (C* "NOP" "CAR" "CDR" "CONS" "XCONS" "RDQ" "RDQA")
      "以及一个未使用的备用). 在这种设计之下, EVAL需要大约80个字的微码, 而GC只需要大约30个字. 这种不平衡会使得EVAL的PLA大得过分, "
      "而整个项目会具有一种尴尬的形状. 因此, 我们决定寻找EVAL中常见的操作序列, 并将其做成单个的GC操作, 从而缩小EVAL, 并通过添加额外的"
      (Q "子例程") "来扩展GC. 使得EVAL只比GC大一点点, 这实现了更好的平衡以及总体上为矩形的形状.")
   (P "初始化协议有点奇特. EVAL从状态" (C "INIT") "开始, 而GC从状态" (C "GC")
      "开始; 这两个状态都是状态零. EVAL所做的第一件事是将一个类型为2的指针放进寄存器C中 (在这个上下文中, 类型2是一个"
      (Q "返回地址") "代码). 这个2也被选通到地址位中, 从而在那里提供了一个4. 这个4对于放进C中的值而言是无关的, 但是GC需要它, "
      "GC会在那个周期中连接E总线和G总线. 这个4被用来取得初始的自由存储指针, 并且也被放进Q中, 这样EVAL之后就可以请求" (C "CARQ")
      "以从位置5得到所要求值的表达式. EVAL也将寄存器N初始化为包含NIL (一个零类型/零地址的指针). 这一切都相当地像权宜之计, "
      "但是特定的魔数的多重用途使得初始化在每个PLA中只占据两个微字.")
   (P "多重的魔数也用在" (C "ATOM") "的实现之中. 符号" (C "T") "必须位于存储器中的位置2, 因为在生成结果" (C "T") "时, "
      "同一个字面值1既被用来生成类型 (1 = SYMBOL), 又被用来生成地址 (1的两倍 = 2). 类似地, 0类型和0地址被用于" (C "NIL")
      ". 不幸的是, 这导致了" (C "(ATOM (ATOM <任意列表>))") " = " (C "NIL") ", 尽管在LISP中" (C "NIL")
      "被定义为一个原子. 这是原型设计中的一个缺陷. 在前面的图中, 我们将NIL展示为一个符号, 而不是一个列表. "
      "理想情况下, 它应该被当作一个特殊的对象, 根据上下文的不同既是列表又是原子.")
   (P "寄存器C总是包含用于递归求值的控制栈. 需要保存的量被cons到这个栈上. 将栈单元链接起来的cdr指针通常具有类型0 (列表), "
      "但是有时具有其他的类型代码, 这些类型代码编码了EVAL微码之中的" (Q "返回地址") ". 在标签为" (C "POPJ")
      "的状态, EVAL控制器对C中内容的类型代码进行分派. 这指明了从对EVAL的" (Q "递归调用") "返回时接下来做什么. 最初放进C中的类型2 ("
      (Q (C "TOPLEVEL")) ") 的指针指明, 在将求值的结果存储到存储器位置6之后, EVAL应该" (Q "倒地死去") ", 因为表达式的求值已经完成.")
   (P "微码以一种" (Q "LISP式") "的形式写成, 即一个由四样东西构成的列表. 第一样东西是符号" (C "*UCODE")
      ", 它指示这是微码. 第二样东西是控制器的名字 (" (C "EVAL") "或" (C "GC") "), 这段微码就是为它而写的.")
   (P "第三样东西是以符号" (C "FIELDS") "开头的一个列表. 这是对微字的所有域的名字和大小的声明. 如果一个声明是一个符号 (例如"
      (C "LDV") "), 那么它就是单独一位的名字. 如果它是一个列表, 那么列表的car是域的名字. 列表的cadr可以是一个数字, "
      "即以位计的域的宽度; 其后可选地跟着" (C "NSTATE") "或" (C "OSTATE") " (它们指示微汇编器对这些域作特殊处理). "
      "如果cadr不是一个数字, 那么域名之后会跟着若干个项. 这样的项的数目必须是二的幂, 而这些项是域的可能的二进制值的名字 (或者名字的列表). "
      "例如, 在EVAL微码中, " (C "LIT") "的声明指示它拥有8个值 (因此是" (&= (ap (_ $log $2) $8) $3)
      "位宽). {译注: 原文此处写作" (&= (ap (_ $log $2) $3) $8) ", 应为笔误.} 名字" (C* "LIST" "EV2") "和" (C "NIL") "在" (C "LIT")
      "域的上下文中都指示值0; " (C "CLOSURE") "和" (C "RESULT") "在该上下文中都指示值3; " (C "IF") "指示值5; 如此等等.")
   (P "第四样东西是以符号" (C "CODE") "开头的一个列表; 跟在这个符号后面的是微码本身, 即一系列的项. 符号是一个标签, "
      "代表接下来的那条微指令的地址 (例如" (C "INIT") "或" (C "POPJ1") "). 列表是形成单独一个微码字的一集信号. 一般而言, 像" (C "LDC")
      "这样的信号被置起, 当且仅当其名字" (C "LDC") "出现在微指令中. 多位的域由域名和值所构成的列表来指定 (例如" (C "(LIT IF2)")
      "为" (C "LIT") "域指定值1, 其意思是" (C* "LIT0=0" "LIT1=0" "LIT2=1") ").")
   (P "在" (C "FIELDS") "声明中标记为" (C "NSTATE") "和" (C "OSTATE") "的域由微汇编器特殊处理. OSTATE就是当前状态的地址. NSTATE可以由"
      (C "(GOTO <tag>)") "明确地指定, 或者由以下规则隐式地指定: 省略" (C "(GOTO <tag>)") "意味着下一状态是" (Em "文本上")
      "接下来的那条微指令. (这" (Em "并不") "蕴涵微指令拥有连续的" (Q "地址") ", 而只是说一条微指令在其NSTATE域中拥有另一条的地址.) "
      "在为所有的指令指派了地址之后, 微汇编器自动地填充NSTATE和OSTATE域.")
   (P "微指令的地址可以由一个" (Q (C "=")) "指定来约束 (这个想法借自DEC用于KL10微码的微汇编器, "
      "很大程度上是因为分派技术是从KL10所用的那种借来的, 而Steele对KL10的微编程有一些经验). "
      "这个地址对齐设施主要用于对齐分派表. 像" (Q (C "(= % 1 * *)")) "这样的指定意味着, 接下来的四条 (二的"
      "&lt;*的数目>次幂) 微指令的地址被约束为依次以100, 101, 110, 111结尾. 因此, 一个明确的1 (或者0, 但是这在实践中从未用过) "
      "强制地址的一位为1 (0), 而一个" (C "*") "则指示两者均可使用, 并且所有的组合按照字典序用于文本上相继的指令. 在二的"
      "&lt;*的数目>次幂条指令之后, 人们写下" (Q (C "(= %)")) "以标记表的结束; 这被微汇编器用于错误检查. 字符" (Q (C "%"))
      "可以是任意的单个字符; 它被用来确保两个" (Q (C "=")) "指定相匹配, 也被用在微码的汇编清单中以展示分派表被放置在了哪里. 作为例子, 位于"
      (C "ATOM1") "的指定" (C "(= + 1 * 1)") "致使下一条指令拥有一个以二进制的101结尾的地址, 而文本上紧随其后的那一条则位于一个以111结尾的地址.")
   (P "如果跟在" (Q (C "=")) "后面的是一个数字, 而不是一个单字符的符号 (例如" (Q (C "(= 0)"))
      "), 那么接下来的那条微指令的地址就被强制为该数字. 在这种情况下, 位置被强制的那条指令之后不跟着与之相匹配的" (Q (C "="))
      "构造. 在接下来的清单中, 这被用来强制每个控制器的第一条指令位于位置0.")
   (Cc ucode-eval)
   (Cc ucode-gc)
   (P "{译注: 我们根据上面的规约编写了一个寄存器层次的模拟器来运行这份微码, 发现" (C "GC") "中有一处错误. 标签" (C "CAR2")
      "处的" (C "(RDP+ LDS)") "以及" (C "CARQ1") "之后的" (C "(RDP+ LDS)") "将car的地址放进了寄存器S, 但是没有置起" (C "ADR")
      ", 因而存储器系统并没有锁存这个地址, 所有的" (C "CAR") "类操作读到的都是先前锁存的地址的内容. 下面的汇编清单 (八进制地址04和10) 也是如此. "
      "将" (C "ADR") "补进这两条微指令之后, 对于前面图中的表达式求值得到" (C "(A B C D E F)")
      ". 不过, 因为没有垃圾回收, 这个求值所需的存储超出了256个字, 模拟时需要更大的存储器; 若将第一个列表缩短为" (C "(A)")
      ", 那么256个字就足够了.}")
   (P "为" (C "EQ") "操作所计划的逻辑的一个残余幸存了下来, 即在实际的EVAL微码中仍然使用了名字" (Q (C "EAZ-ETZ-EQV-DISP"))
      ", 而不是更加正确的" (Q (C "EAZ-ETZ-DISP")) ".")
   (P "也许可以注意到, 这份代码被抠得很紧, 以在几条不同的代码路径之间共享指令 (例如位于" (C "IF1A") "和" (C "FUN4")
      "的指令). 这并非偶然. 微汇编器寻找具有相同值 (除了OSTATE域之外) 的已汇编微字, 并在汇编清单中将其标记出来, "
      "恰恰就是为了在想要时可以将这样的指令合并.")
   (P "实际用来产生原型的PLA编程的汇编清单转载于此. 这份清单被设计为既可以由人来读 (因此排成了列), 也可以由LISP来读 (因此加上了括号). "
      "清单中的所有数字都是" (Em "八进制") "的. 每个程序的清单是单独一个列表, 以符号" (C "UCODE") "和程序的名字 (" (C "EVAL") "或"
      (C "GC") ") 开头. 接着是包含该程序所需的微码存储器的最大字数; 这实际上是二的&lt;NSTATE域的大小>次幂. 在此之后是指明微字宽度的一条注释.")
   (P "接下来是由微汇编器指派的所有域的定义. (这些定义与信号从PLA出来的顺序毫无关系. 它们只是指示微汇编器将每个域的值放在了每个已汇编的微字中的何处. "
      "从汇编清单产生PLA编程的软件会以一种任意指定的方式来置换这些位, 以适应布局. 它也会自动地将诸如" (C "-STEP-EVAL")
      "这样的位的编程反相. 以这种方式, 所写的微码可以在正的意义上, 而不是在负的 (低电平有效) 意义上提及这些位.)")
   (P "每个域定义都拥有单词" (C "FIELD") ", 一个在该域的每个位的位置上为1位而在其他地方为0位的数值, 以及一个4元列表. 这个4元列表包含域的名字; 域的类型 ("
      (C* "BIT" "NSTATE" "OSTATE") ", 或者来自声明的符号值的列表); 域的宽度; 以及从右边开始度量的域在已汇编微字中的位置.")
   (P "如果一个域多于一位宽, 那么汇编器就自动地为该域的每个位定义名字, 方法是有条不紊地将十进制数字附加到域名之后, 并从左到右为该域的位编号.")
   (P "跟在域定义之后的是已汇编的指令, 按照地址顺序排列 (一般而言, 这与指令在输入程序中的文本顺序不会相同). 对于每条指令, "
      "列出的是地址; 已汇编的微字的值; 如果该指令是某个分派表的一部分则有单个字符, 或者如果该指令的位置由"
      (Q (C "(= <number>)")) "所强制则有一个" (Q (C "!")) ", 否则为一个空格; 如果该指令拥有一个或多个标签, "
      "那么则有该标签或者标签的列表, 后面跟着一个冒号; 符号形式的指令; 以及一个箭头" (Q (C "=>")) ", 后面跟着NSTATE域中的地址.")
   (P "跟在已汇编的指令之后的是一个备注, 指示已汇编微字的实际数目. 这不必大于所用的最后一个地址 (尽管在这里展示的实际情形中是这样的), "
      "因为微汇编器可能会在地址空间中留下空隙以容纳分派表.")
   (P "清单之前和之后的注释是由微汇编器生成的时间戳信息.")
   (Cb listing-head)
   (Cb listing-eval)
   (Cb listing-gc)
   (Cb listing-tail)
   (H3 "逻辑层次的电路图")
   (P "最后, 我们给出SIMPLE原型处理器的一集完整的逻辑层次的电路图. 这些图的几何近似地反映了物理布局. 应该特别注意的是, 尽管"
      (C "WRITE") "信号在受" (C "PHI2") "时钟驱动之后从PLA的顶部出来, 这样它就可以与其他信号一起进入探测多路复用器, 但是它也在受"
      (C "PHI2") "时钟驱动" (Em "之前") "从PLA的" (Em "底部") "出来, 并直接去往" (C "WRITE")
      "输出焊盘. 因此, 这个信号出现在输出焊盘上要比原本可能预期的早半个时钟周期. 时序图应该会让外部的存储器信号变得清楚.")
   (P "这些电路被设计为占据最小的面积, 几乎没有考虑速度. 寄存器单元是OM2数据芯片 " (Cite "Mead 1978") " " (Cite "Johannsen 1978")
      " 中所用的寄存器单元的一种修改. 许多其他的结构基于 " (Cite "Mead 1978") " 和 " (Cite "Hon 1978")
      " 中所讨论的想法. 特别地, 输出焊盘和PLA结构取自 " (Cite "Hon 1978") " 中所描述的一个库.")
   (P "对于不熟悉所用符号的那些读者, 这里有一个简短的 (并且是近似的!) 解释. 符号")
   (Fig fig-pass)
   (P "表示一个传输 (增强型) 晶体管. 当栅极电压为高 (" (C "VDD") ") 时, 两臂X和Y实际上是相连的; 当其为低 (" (C "GND")
      ") 时, X和Y实际上是断开的.")
   (P "主体填实的晶体管符号表示经过离子注入工艺处理从而总是导通的晶体管 (耗尽型). 在SIMPLE中, 它总是以特定的配置来使用, 以得到电阻的效果:")
   (Fig fig-resistors)
   (P "上面的前两个符号可以互换使用; 其中任何一个的意图都是表示一个接到" (C "VDD") "的电阻, 如第三个符号所示.")
   (P "这样的耗尽型晶体管被用来构建逻辑门. 例如, 这个电路是一个反相器. 若是输入X为高 (接近" (C "VDD") "), 输出就会为低 (接近"
      (C "GND") "), 反之亦然. (增强型晶体管导通时的电阻要比耗尽型晶体管低得多. 因此, 当X为高时, 这两个晶体管形成一个分压器, 使得输出足够接近 (但并不真的处于) "
      (C "GND") ".) 这个电路由所示的三角形逻辑符号表示 (它略去了到" (C "VDD") "和" (C "GND") "的必要但无趣的连接细节).")
   (Fig fig-inverter)
   (P "对于这个想法的一个扩展允许人们容易地构造一个NAND门, 即这样一个电路, 其输出为高当且仅当并非两个输入都为高. "
      "这个电路根据上下文由两个逻辑符号中的某一个表示 (以强调两种记号中的一种或另一种, 它们根据DeMorgan律是等价的).")
   (Fig fig-nand)
   (P "篇幅的限制不允许我们展示完整的几何布局图. 不过, 跟在逻辑层次的图之后的是单个寄存器单元的几何布局.")
   (Fig fig-eval-registers "EVAL的寄存器")
   (Fig fig-bus "总线互连")
   (Fig fig-gc-registers "GC的寄存器")
   (Fig fig-eval-drivers "EVAL的驱动器")
   (Fig fig-gc-drivers "GC的驱动器")
   (Fig fig-eval-next "EVAL的下一状态")
   (Fig fig-gc-next "GC的下一状态")
   (Fig fig-eval-mux "EVAL的探测多路复用器")
   (Fig fig-gc-mux "GC的探测多路复用器")
   (Fig fig-output "输出多路复用器和探测选择")
   (H4 "寄存器单元")
   (Fig fig-reg-symbol "符号")
   (Fig fig-reg-circuit "电路")
   (P (B "描述") ": 这是一个一位的寄存器单元. 信号" (Sig "LD") "在" $phi1 "期间从总线装入单元. 信号" (Sig "RD") "在" $phi1
      "期间以单元驱动总线. 单元在" $phi2 "期间得到刷新.")
   (H4 "输出寄存器")
   (Fig fig-regout-symbol "符号")
   (Fig fig-regout-circuit "电路")
   (P (B "描述") ": 一个" (Q "只写") "的寄存器单元. 寄存器的内容持续可用. 这意在用于为输出焊盘锁存数据.")
   (H4 "带有递增器的寄存器")
   (Fig fig-reginc-symbol "符号")
   (Fig fig-reginc-circuit "电路")
   (P (B "描述") ": 一个带有递增逻辑的寄存器单元. 信号" (Sig "RD+") "会将单元的内容加上" (Sig "CIN") "读出到总线上, 并生成" (Sig "COUT")
      ". 进位链是为最小面积而设计的, 因而很慢.")
   (H4 "带有递增器的寄存器" -- "低位")
   (Fig fig-lowinc-symbol "符号")
   (Fig fig-lowinc-circuit "电路")
   (P (B "描述") ": 这个单元与" (Sig "REG&nbsp;INC") "相像, 但是假定" (Sig "CIN") "被强制为1. 因此它适合于所要递增的域的低位.")
   (H4 "REG INC (没有INC)")
   (Fig fig-noinc-symbol "符号")
   (Fig fig-noinc-circuit "电路")
   (P (B "描述") ": 这只是一个设计为与" (Sig "REG&nbsp;INC") "一起使用的普通寄存器单元. " (&d* $phi1 (Sig "RD")) "和"
      (&d* $phi1 (Sig "RD+")) "中的任何一个都会将 (未递增的!) 内容读出到总线上.")
   (H4 "零寄存器")
   (Fig fig-zero-symbol "符号")
   (Fig fig-zero-circuit "电路")
   (P (B "描述") ": 这是一个与" (Sig "REG&nbsp;INC") "一起使用的哑寄存器单元. 它在装入时丢弃位, 并且在读出时总是提供零.")
   (H4 "受时钟驱动的驱动器")
   (Fig fig-driver-symbol "符号")
   (Fig fig-driver-circuit "电路")
   (P (B "描述") ": 这只是一个NAND门加上一个反相的超级缓冲器. 它意在驱动长的信号线, 并且仅在" $phi1 "期间 (例如, 这样在" $phi2
      "期间可以对总线预充电).")
   (H4 "存储器周期时序")
   (Fig fig-timing "存储器周期时序")
   (H4 "寄存器单元布局")
   (Fig fig-layout "寄存器单元布局")
   (P "多晶硅和扩散层的最小线宽为6微米. 金属的最小线宽为9微米. 当单元水平地复制时, 相邻单元的总线接触是叠加的.")
   (H2 "参考文献" #:attr* '((id "references")))
   (Ul
    (Bib "Backus 1978" "Backus, John. " (Q "Can Programming Be Liberated from the von Neumann Style? A Functional Style and Its Algebra of Programs.")
         " Comm. ACM 21, 8 (1978年8月), 613-641.")
    (Bib "Baker 1978" "Baker, Henry B., Jr. " (I "List Processing in Real Time on a Serial Computer")
         ". Comm. ACM 21, 4 (1978年4月), 280-294.")
    (Bib "Berkeley 1964" "Berkeley, Edmund C., and Bobrow, Daniel G. (Eds.) " (I "The Programming Language LISP: Its Operation and Applications")
         ". Information International, Inc. (Cambridge, 1964).")
    (Bib "Bobrow 1973" "Bobrow, Daniel G. and Wegbreit, Ben. " (Q "A Model and Stack Implementation of Multiple Environments.")
         " Comm. ACM 16, 10 (1973年10月), 591-603.")
    (Bib "Caples 1925" "Caples, John. " (Q "They Laughed When I Sat Down At the Piano But When I Started to Play!&mdash;")
         " 为U.S. School of Music所作的广告. 重印于Rowsome, Frank Jr. "
         (I "They Laughed When I Sat Down: An informal history of advertising in words and pictures")
         ". Bonanza Books (New York, 1959), 第153页.")
    (Bib "Conrad 1974" "Conrad, William R. " (I "A compactifying garbage collector for ECL's non-homogeneous heap")
         ". Technical Report 2-74. Center for Research in Computing Technology, Harvard U. (Cambridge, 1974年2月).")
    (Bib "Galley 1975" "Galley, S.W. and Pfister, Greg. " (I "The MDL Language")
         ". Programming Technology Division Document SYS.11.01. Project MAC, MIT (Cambridge, 1975年11月).")
    (Bib "Greenblatt 1974" "Greenblatt, Richard. " (I "The LISP Machine")
         ". Artificial Intelligence Working Paper 79, MIT (Cambridge, 1974年11月).")
    (Bib "Hansen 1969" "Hansen, Wilfred J. " (Q "Compact List Representation: Definition, Garbage Collection, and System Implementation.")
         " Comm. ACM 12, 9 (1969年9月), 499-507.")
    (Bib "Hart 1964" "Hart, Timothy P., and Evans, Thomas G. " (Q "Notes on implementing LISP for the M-460 computer.")
         " 收于Berkeley and Bobrow, " (I "The Programming Language LISP") ", 191-203.")
    (Bib "Hon 1978" "Hon, Robert, and Sequin, Carlo. " (I "A Guide to LSI Implementation") ". Xerox PARC (Palo Alto, 1978年9月).")
    (Bib "Johannsen 1978" "Johannsen, David L. " (Q "Our Machine: A Microcoded LSI Processor.")
         " Proceedings of MICRO-11 11th Annual Microprogramming Workshop (1978年11月). SIGMICRO Newsletter 9, 4 (1978年12月), 1-7.")
    (Bib "Knight 1974" "Knight, Tom. " (I "The CONS Microprocessor")
         ". Artificial Intelligence Working Paper 80, MIT (Cambridge, 1974年11月).")
    (Bib "Levin 1974" "Levin, Michael. " (I "Mathematical Logic for Computer Scientists")
         ". MIT Project MAC TR-131 (Cambridge, 1974年6月).")
    (Bib "LISP Machine 1977" "The LISP Machine Group: Bawden, Alan; Greenblatt, Richard; Holloway, Jack; Knight, Thomas; Moon, David; and Weinreb, Daniel. "
         (I "LISP Machine Progress Report") ". AI Memo 444. MIT AI Lab (Cambridge, 1977年8月).")
    (Bib "McCarthy 1962" "McCarthy, John, et al. " (I "LISP 1.5 Programmer's Manual") ". The MIT Press (Cambridge, 1962).")
    (Bib "McDermott 1974" "McDermott, Drew V. and Sussman, Gerald Jay. " (I "The CONNIVER Reference Manual")
         ". AI Memo 295a. MIT AI Lab (Cambridge, 1974年1月).")
    (Bib "Mead 1978" "Mead, Carver A., and Conway, Lynn A. " (I "Introduction to VLSI Systems") " (草稿). (1978). 将于1979年出版.")
    (Bib "Minsky 1963" "Minsky, M. L. " (I "A LISP garbage collector using serial secondary storage")
         ". Artificial Intelligence Memo No. 58 (修订版), MIT (Cambridge, 1963年12月).")
    (Bib "Morris 1978" "Morris, F. Lockwood. " (Q "A Time- and Space-Efficient Garbage Compaction Algorithm.")
         " Comm. ACM 21, 8 (1978年8月), 662-665.")
    (Bib "Saunders 1964" "Saunders, Robert A. " (Q "The LISP system for the Q-32 computer.")
         " 收于Berkeley and Bobrow, " (I "The Programming Language LISP") ", 220-231.")
    (Bib "Schorr 1967" "Schorr, H., and Waite, W. M. " (Q "An efficient machine-independent procedure for garbage collection in various list structures.")
         " Comm. ACM 10, 8 (1967年8月), 501-506.")
    (Bib "Steele 1976a" "Steele, Guy Lewis Jr., and Sussman, Gerald Jay. " (I "LAMBDA: The Ultimate Imperative")
         ". AI Memo 353. MIT AI Lab (Cambridge, 1976年3月).")
    (Bib "Steele 1976b" "Steele, Guy Lewis Jr. " (I "LAMBDA: The Ultimate Declarative")
         ". AI Memo 379. MIT AI Lab (Cambridge, 1976年11月).")
    (Bib "Steele 1977" "Steele, Guy Lewis Jr. " (I "Compiler Optimization Based on Viewing LAMBDA as Rename plus Goto")
         ". 硕士学位论文. MIT (Cambridge, 1977年5月).")
    (Bib "Steele 1978a" "Steele, Guy Lewis Jr., and Sussman, Gerald Jay. " (I "The Revised Report on SCHEME: A Dialect of LISP")
         ". MIT AI Memo 452 (Cambridge, 1978年1月).")
    (Bib "Steele 1978b" "Steele, Guy Lewis Jr., and Sussman, Gerald Jay. "
         (I "The Art of the Interpreter; or, The Modularity Complex (Parts Zero, One, and Two)")
         ". MIT AI Memo 453 (Cambridge, 1978年1月).")
    (Bib "Steele 1979" "Steele, Guy Lewis Jr., and Sussman, Gerald Jay. " (Q "Storage Management in a LISP-Based Processor.")
         " Proc. Caltech Conference on Very Large Scale Integration (Pasadena, 1979年1月).")
    (Bib "Sussman 1975" "Sussman, Gerald Jay, and Steele, Guy Lewis Jr. " (I "SCHEME: An Interpreter for Extended Lambda Calculus")
         ". AI Memo 349. MIT AI Lab (Cambridge, 1975年12月).")
    (Bib "Wand 1977" "Wand, Mitchell. " (I "Continuation-Based Program Transformation Strategies")
         ". Technical Report 61. Computer Science Department, Indiana University (Bloomington, 1977年3月).")
    (Bib "Wegbreit 1974" "Wegbreit, Ben, et al. " (I "ECL Programmer's Manual")
         ". Technical Report 23-74. Center for Research in Computing Technology, Harvard U. (Cambridge, 1974年12月).")
    (Bib "Weinreb 1978" "Weinreb, Daniel, and Moon, David. " (I "LISP Machine Manual (Preliminary Version)")
         ". MIT AI Lab (Cambridge, 1978年11月)."))))
