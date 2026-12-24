#lang racket
(provide rabbit_p4)
(require "rabbit_defs.rkt")
(define rabbit_p4
  (list
   (Sec "9" "例子: 迭代阶乘的编译")
   (P "这里我们将提供编译一个简单函数" (Code "IFACT")
      " (迭代阶乘) 的完整例子, 以展示在分析代码的过程中会计算哪些量. "
      "我们需要一些记号来表示所涉及的数据结构. "
      "程序的每个结点都由一个小的数据结构来表示, 它有一个类型和若干具名的部件. "
      "(在实际的实现中, 一个结点被表示为两个这样的结构; "
      "其中一个包含所有程序结点所共有的具名部件, "
      "另一个包含特定于给定结点类型的部件. 我们在这里将略过这一细节.) 例如, "
      (Code "LAMBDA") "表达式被表示为类型为" (Code "LAMBDA") "的结构, 其部件名为"
      (Code "UVARS") " (用户变量名), " (Code "VARS") " (经过" $alpha "转换的名字), "
      (Code "BODY") " (表示体的结点), " (Code "ENV")
      " (结点的环境), 等等. 我们将数据结构表示为其类型的名字, "
      "部件则写在其下方并缩进, 每个部件名之后有冒号. 例如:"
      (CodeB "LAMBDA
    UVARS:  (A B)
    VARS:   (VAR-43 VAR-44)
    BODY:   COMBINATION
                ARGS: VARIABLE
                          VAR:   F
                      VARIABLE
                          VAR:   VAR-44
                      VARIABLE
                          VAR:   VAR-43")
      "请注意一个部件的值本身也可以是一个结构. 这些结构总是排列成一棵树, "
      "所以不需要关于环的记号. 在一个部件包含一个由东西构成的列表的情形下, "
      "我们将把这些东西写成LISP列表, 除非这些东西是结构, "
      "在那种情形下我们将简单地把它们竖直地堆叠着写, 如上面的例子所示. "
      "为了节省空间, 在任何单一的图示中, 我们将只展示所关心的具名部件. "
      "在一系列的图示中, 部件可能看起来时而出现时而消失, "
      "但是在实践中它们全都同时存在.")
   (P "我们的例子的源代码:"
      (CodeB "(DEFINE IFACT
  (LAMBDA (N)
    (LABELS ((F (LAMBDA (M A)
                  (IF (= M 0) A
                      (F (- M 1) (* M A))))))
      (F N 1))))")
      $alpha "转换过程复制程序并产生一棵由结构构成的树. 所有的约束变量都被重命名, 而"
      (Code "VARIABLE") "结点引用这些新名字. " (Code "VARIABLE") "结点中的"
      (Code "GLOBALP") "部件不是" (Code "NIL") ", 当且仅当该引用指向一个全局变量. "
      (Code "ENV")
      "部件不过是一个将变量的用户名关联到新名字的a-list; 这个a-list是在转换期间, "
      "随着在" (Code "LAMBDA") ", " (Code "LABELS") "和" (Code "CATCH")
      "结点处创建新名字而计算出来的."
      (CodeB "LAMBDA
    ENV:    ()
    UVARS:  (N)
    VARS:   (VAR-1)
    BODY:
        LABELS
            ENV:        ((N VAR-1))
            UFNVARS:    (F)
            FNVARS:     (FNVAR-2)
            FNDEFS:
                LAMBDA
                    ENV:    ((F FNVAR-2) (N VAR-1))
                    UVARS:  (M A)
                    VARS:   (VAR-3 VAR-4)
                    BODY:   IF
                                ENV:    ((A VAR-4) (M VAR-3) (F FNVAR-2) (N VAR-1))
                                PRED:   COMBINATION
                                            ENV:    ***   (see below)
                                            ARGS:   VARIABLE
                                                        ENV:    ***
                                                        VAR:    =
                                                        GLOBALP: T
                                                    VARIABLE
                                                        ENV:    ***
                                                        VAR:    VAR-3
                                                        GLOBALP: NIL
                                                    CONSTANT
                                                        ENV:    ***
                                                        VALUE:  0
                                CON:   VARIABLE
                                           ENV:    ***
                                           VAR:    VAR-4
                                           GLOBALP: NIL
                                ALT:   COMBINATION
                                           ENV:    ***
                                           ARGS:   VARIABLE
                                                       ENV:    ***
                                                       VAR:    FNVAR-2
                                                       GLOBALP: NIL
                                                   COMBINATION
                                                       ENV:    ***
                                                       ARGS:   VARIABLE
                                                                   ENV:    ***
                                                                   VAR:    -
                                                                   GLOBALP: T
                                                               VARIABLE
                                                                   ENV:    ***
                                                                   VAR:    VAR-3
                                                                   GLOBALP: NIL
                                                               CONSTANT
                                                                   ENV:    ***
                                                                   VALUE:  1
                                                   COMBINATION
                                                       ENV:    ***
                                                       ARGS:   VARIABLE
                                                                   ENV:    ***
                                                                   VAR:    *
                                                                   GLOBALP: T
                                                               VARIABLE
                                                                   ENV:    ***
                                                                   VAR:    VAR-3
                                                                   GLOBALP: NIL
                                                               VARIABLE
                                                                   ENV:    ***
                                                                   VAR:    VAR-4
                                                                   GLOBALP: NIL
            BODY:   COMBINATION
                        ENV:    ((F FNVAR-2) (N VAR-1))
                        ARGS:   VARIABLE
                                    ENV:    ((F FNVAR-2) (N VAR-1))
                                    VAR:    FNVAR-2
                                    GLOBALP: NIL
                                VARIABLE
                                    ENV:    ((F FNVAR-2) (N VAR-1))
                                    VAR:    VAR-1
                                    GLOBALP: NIL
                                CONSTANT
                                    ENV:    ((F FNVAR-2) (N VAR-1))
                                    VALUE:  1")
      "请读者想象, 在图示中出现" (Code "***") "的地方, 出现的是表达式"
      (CodeB "((A VAR-4) (M VAR-3) (F FNVAR-2) (N VAR-1))") "应该清楚的是, " (Code "ENV")
      "部件是如何基于在" (Code "LAMBDA") "和" (Code "LABELS")
      "结点处绑定的变量计算出来的. " (Code "ENV") "信息沿着树向下传播到"
      (Code "VARIABLE") "结点, 在那里它被用来为原来的代码所用的名字提供正确的新名字.")
   (P "初步分析的第一步是确定被引用的变量:"
      (CodeB "LAMBDA
    REFS:   ()
    VARS:   (VAR-1)
    BODY:
        LABELS
            REFS:       (VAR-1)
            FNVARS:     (FNVAR-2)
            FNDEFS:
                LAMBDA
                    REFS:   (FNVAR-2)
                    VARS:   (VAR-3 VAR-4)
                    BODY:   IF
                                REFS:   (FNVAR-2 VAR-3 VAR-4)
                                PRED:   COMBINATION
                                            REFS:   (VAR-3)
                                            ARGS:   VARIABLE
                                                        REFS:   ()
                                                        VAR:    =
                                                        GLOBALP: T
                                                    VARIABLE
                                                        REFS:   (VAR-3)
                                                        VAR:    VAR-3
                                                        GLOBALP: NIL
                                                    CONSTANT
                                                        REFS:   ()
                                                        VALUE:  0
                                CON:   VARIABLE
                                           REFS:   (VAR-4)
                                           VAR:    VAR-4
                                           GLOBALP: NIL
                                ALT:   COMBINATION
                                           REFS:   (FNVAR-2 VAR-3 VAR-4)
                                           ARGS:   VARIABLE
                                                       REFS:   (FNVAR-2)
                                                       VAR:    FNVAR-2
                                                       GLOBALP: NIL
                                                   COMBINATION
                                                       REFS:   (VAR-3)
                                                       ARGS:   VARIABLE
                                                                   REFS:   ()
                                                                   VAR:    -
                                                                   GLOBALP: T
                                                               VARIABLE
                                                                   REFS:   (VAR-3)
                                                                   VAR:    VAR-3
                                                                   GLOBALP: NIL
                                                               CONSTANT
                                                                   REFS:   ()
                                                                   VALUE:  1
                                                   COMBINATION
                                                       REFS:   (VAR-3 VAR-4)
                                                       ARGS:   VARIABLE
                                                                   REFS:   ()
                                                                   VAR:    *
                                                                   GLOBALP: T
                                                               VARIABLE
                                                                   REFS:   (VAR-3)
                                                                   VAR:    VAR-3
                                                                   GLOBALP: NIL
                                                               VARIABLE
                                                                   REFS:   (VAR-4)
                                                                   VAR:    VAR-4
                                                                   GLOBALP: NIL
            BODY:   COMBINATION
                        REFS:    (FNVAR-2 VAR-1)
                        ARGS:   VARIABLE
                                    REFS:   (FNVAR-2)
                                    VAR:    FNVAR-2
                                    GLOBALP: NIL
                                VARIABLE
                                    REFS:   (VAR-1)
                                    VAR:    VAR-1
                                    GLOBALP: NIL
                                CONSTANT
                                    REFS:   ()
                                    VALUE:  1")
      (Code "REFS") "部件是在该结点处或其之下所引用的所有" (Em "局部")
      "变量的列表. 请注意一般说来, 一个结点的" (Code "REFS") "部件是其子结点的"
      (Code "REFS") "部件的并 (将它们当作集合来考虑). 以这种方式, 信息从"
      (Code "VARIABLE") "结点向上筛. 在" (Code "LAMBDA") ", " (Code "LABELS") "或"
      (Code "CATCH") "处, 在该结点绑定的变量会从向上筛的" (Code "REFS")
      "中过滤掉. 外层函数的" (Code "REFS") "必然总是" (Code "()")
      ", 这是一个有用的错误检查. 在这个例子中, 我们看到" (Code "VAR-1") " (" (Code "N")
      ") 没有被函数" (Code "FNVAR-2") " (" (Code "F")
      ") 引用. 这指明了, 这个函数的闭包不需要在其环境中包含" (Code "VAR-1")
      "的值. (我们实际上不会将这一信息用于此目的, "
      "因为之后的分析将确定这个函数不需要为其构造闭包.) "
      "对于每个结点还会计算另一个部件" (Code "ASETVARS")
      ", 它包含在该结点处或其之下出现于" (Code "ASET'")
      "中的变量的集合. 我们从图示中省略了这一信息, 因为其值在所有情形下都是空集. "
      "某些属性也被放在每个变量的属性表上, 这里没有展示它们.")
   (P "下一趟找出平凡的子形式:"
      (CodeB "LAMBDA
    TRIVP:  NIL
    VARS:   (VAR-1)
    BODY:
        LABELS
            TRIVP:      NIL
            FNVARS:     (FNVAR-2)
            FNDEFS:
                LAMBDA
                    TRIVP:  NIL
                    VARS:   (VAR-3 VAR-4)
                    BODY:   IF
                                TRIVP:  NIL
                                PRED:   COMBINATION
                                            TRIVP:  T
                                            ARGS:   VARIABLE
                                                        TRIVP:  T
                                                        VAR:    =
                                                        GLOBALP: T
                                                    VARIABLE
                                                        TRIVP:  T
                                                        VAR:    VAR-3
                                                        GLOBALP: NIL
                                                    CONSTANT
                                                        TRIVP:  T
                                                        VALUE:  0
                                CON:   VARIABLE
                                           TRIVP:  T
                                           VAR:    VAR-4
                                           GLOBALP: NIL
                                ALT:   COMBINATION
                                           TRIVP:  NIL
                                           ARGS:   VARIABLE
                                                       TRIVP:  T
                                                       VAR:    FNVAR-2
                                                       GLOBALP: NIL
                                                   COMBINATION
                                                       TRIVP:  T
                                                       ARGS:   VARIABLE
                                                                   TRIVP:  T
                                                                   VAR:    -
                                                                   GLOBALP: T
                                                               VARIABLE
                                                                   TRIVP:  T
                                                                   VAR:    VAR-3
                                                                   GLOBALP: NIL
                                                               CONSTANT
                                                                   TRIVP:  T
                                                                   VALUE:  1
                                                   COMBINATION
                                                       TRIVP:  T
                                                       ARGS:   VARIABLE
                                                                   TRIVP:  T
                                                                   VAR:    *
                                                                   GLOBALP: T
                                                               VARIABLE
                                                                   TRIVP:  T
                                                                   VAR:    VAR-3
                                                                   GLOBALP: NIL
                                                               VARIABLE
                                                                   TRIVP:  T
                                                                   VAR:    VAR-4
                                                                   GLOBALP: NIL
            BODY:   COMBINATION
                        TRIVP:  NIL
                        ARGS:   VARIABLE
                                    TRIVP:  T
                                    VAR:    FNVAR-2
                                    GLOBALP: NIL
                                VARIABLE
                                    TRIVP:  T
                                    VAR:    VAR-1
                                    GLOBALP: NIL
                                CONSTANT
                                    TRIVP:  T
                                    VALUE:  1")
      "常量和变量总是平凡的, 而平凡的组合 (只涉及MacLISP原语) 则被找出来. "
      "和以前一样, 在这一趟中信息从下方向上筛. "
      "在RABBIT中还没有探索过的一种可能性是, 将整个的SCHEME函数 (例如" (Code "FNVAR-2")
      ") 分离出来, 确定它作为一个整体是平凡的, 将其编译为一个简单的MacLISP "
      (Code "SUBR") ", 并将其作为原语来引用. 这样又会使得例如" (Code "LABELS")
      "的体中的组合" (Code "(F N 1)") "变得平凡.")
   (P "副作用的分析仅仅确定了没有副作用存在, 对于我们的例子而言无甚趣味. "
      "优化趟没有找到值得进行的变换. 我们将跳过这些步骤, "
      "直接来到转换为延续传递风格的步骤. 作为一个简单的S-表达式, 其结果可以写成:"
      (CodeB "(LAMBDA (CONT-5 VAR-1)
  (LABELS ((FNVAR-2
            (LAMBDA (CONT-6 VAR-3 VAR-4)
              (IF (= VAR-3 0)
                  (CONT-6 VAR-4)
                  (FNVAR-2 CONT-6
                           (- VAR-3 1)
                           (* VAR-3 VAR-4))))))
    (FNVAR-2 CONT-5 VAR-1 1)))")
      "在将其写成数据结构的树时, 我们使用类型为" (Code "CLAMBDA") "等的结构, 而不是"
      (Code "LAMBDA") "等, 以防止混淆. 平凡的形式由类型为" (Code "TRIVIAL")
      "的结构来表示, 它带有指向之前的数据结构的指针. "
      "我们在以下的图示中将不会写出这样的数据结构, 而只是写下一个S-表达式, "
      "以提醒该平凡形式是什么. 类型" (Code "RETURN") "和" (Code "CONTINUATION") "类似于"
      (Code "CCOMBINATION") "和" (Code "CLAMBDA")
      ", 但是如上面所讨论的, 为了方便和一致性检查的目的而加以区分."
      (CodeB "CLAMBDA
    VARS:   (CONT-5 VAR-1)
    BODY:   CLABELS
                FNVARS: (FNVAR-2)
                FNDEFS: CLAMBDA
                            VARS:   (CONT-6 VAR-3 VAR-4)
                            BODY:   CIF
                                        PRED:   TRIVIAL
                                                    (= VAR-3 0)
                                        CON:    RETURN
                                                    CONT:   CVARIABLE
                                                                VAR:    CONT-6
                                                    VAL:    TRIVIAL
                                                                VAR-4
                                        ALT:    CCOMBINATION
                                                    ARGS:   TRIVIAL
                                                                FNVAR-2
                                                            CVARIABLE
                                                                VAR:    CONT-6
                                                            TRIVIAL
                                                                (- VAR-3 1)
                                                            TRIVIAL
                                                                (* VAR-3 VAR-4)
                BODY:   CCOMBINATION
                            ARGS:   TRIVIAL
                                        FNVAR-2
                                    CVARIABLE
                                        VAR:    CONT-5
                                    TRIVIAL
                                        VAR-1
                                    TRIVIAL
                                        1")
      "转换后的第一趟分析像以前那样计算" (Code "ENV") "和" (Code "REFS")
      "部件, 这次包括了为表示延续而引入的变量. 在这种情形下" (Code "ENV")
      "并不是a-list, 而只是一个变量的列表, 因为并没有发生重命名. " (Code "ENV")
      "信息在树遍历期间从上方向下筛, 而在返回的路上" (Code "REFS") "信息向上筛. 对于"
      (Code "TRIVIAL") "结点, " (Code "REFS") "信息取自该" (Code "TRIVIAL")
      "结点所引用的转换前的结点; 这里展示这一" (Code "REFS")
      "信息作为提醒. 和以前一样, 一个结点的" (Code "REFS") "信息总是" (Code "ENV")
      "信息的子集."
      (CodeB "CLAMBDA
    ENV:    ()
    REFS:   ()
    VARS:   (CONT-5 VAR-1)
    BODY:   CLABELS
                ENV:    (CONT-5 VAR-1)
                REFS:   (CONT-5 VAR-1)
                FNVARS: (FNVAR-2)
                FNDEFS:
                    CLAMBDA
                        ENV:    (FNVAR-2 CONT-5 VAR-1)
                        REFS:   (FNVAR-2)
                        VARS:   (CONT-6 VAR-3 VAR-4)
                        BODY:   CIF
                                    ENV:    ***
                                    REFS:   (FNVAR-2 CONT-6 VAR-3 VAR-4)
                                    PRED:   TRIVIAL
                                                REFS:   (VAR-3)
                                                (= VAR-3 0)
                                    CON:    RETURN
                                                ENV:    ***
                                                REFS:   (CONT-6 VAR-4)
                                                CONT:   CVARIABLE
                                                            ENV:    ***
                                                            REFS:   (CONT-6)
                                                            VAR:    CONT-6
                                                VAL:    TRIVIAL
                                                            REFS:   (VAR-4)
                                                            VAR-4
                                    ALT:    CCOMBINATION
                                                ENV:    ***
                                                REFS:   (FNVAR-2 CONT-6 VAR-3 VAR-4)
                                                ARGS:   TRIVIAL
                                                            REFS:   (FNVAR-2)
                                                            FNVAR-2
                                                        CVARIABLE
                                                            ENV:    ***
                                                            REFS:   (CONT-6)
                                                            VAR:    CONT-6
                                                        TRIVIAL
                                                            REFS:   (VAR-3)
                                                            (- VAR-3 1)
                                                        TRIVIAL
                                                            REFS:   (VAR-3 VAR-4)
                                                            (* VAR-3 VAR-4)
                BODY:   CCOMBINATION
                            ENV:    (FNVAR-2 CONT-5 VAR-1)
                            REFS:   (FNVAR-2 CONT-5 VAR-1)
                            ARGS:   TRIVIAL
                                        REFS:   (FNVAR-2)
                                        FNVAR-2
                                    CVARIABLE
                                        ENV:    (FNVAR-2 CONT-5 VAR-1)
                                        REFS:   (CONT-5)
                                        VAR:    CONT-5
                                    TRIVIAL
                                        REFS    (VAR-1)
                                        VAR-1
                                    TRIVIAL
                                        REFS:   ()
                                        1")
      "请读者想象, 在出现" (Code "***") "的地方, 写的是表达式"
      (CodeB "(CONT-6 VAR-3 VAR-4 FNVAR-2 CONT-5 VAR-1)")
      "在这一趟中还进行了另一项操作, "
      "即为所有在函数位置以外的地方被引用的变量打上标志. 这包括" (Code "VAR-1") ", "
      (Code "VAR-3") ", 等等; 但是" (Code "FNVAR-2") (Em "并不")
      "在其中. 这在下面将会很重要.")
   (P "下一趟确定在每个结点处或其之下由闭包所引用的所有变量, "
      "并且也决定哪些函数将会实际被闭合. 它确定了" (Code "FNVAR-2")
      "不需要闭合, 因为它只在函数位置被引用 (由前一趟确定), "
      "并且没有被任何其他闭包所引用. 因此, 这个函数中根本不会创建任何闭包, "
      "所以所有计算出来的变量集合都是空的. 这一趟还为外层函数指派了名字" (Code "F-7")
      ", 供之后用作标签.")
   (P "第三趟计算每个函数的" (Q "深度")
      ", 它决定了要通过哪些寄存器或者其他位置来为每个函数传递参数. 在这种情形下, "
      "外层的" (Code "CLAMBDA") "被指派了深度0, 而带有标签" (Code "FNVAR-2")
      "的那个被指派了深度2, 因为它没有闭合, 并且包含在一个深度为0, "
      "具有2个参数的函数之中. 以这种方式, 寄存器以纯粹类似于栈的方式分配; "
      "所有闭合的函数的深度都是0, 而所有未闭合的函数的深度, "
      "由包含它的函数的深度和参数数目来确定.")
   (P "思考这个技巧的一种方式如下. "
      "一个闭包由指向一段代码的指针和一集在闭合之时确定的值构成. 当闭包被调用时, "
      "我们执行代码, 并使以下东西对其可用: (a) 这一集值 (它的环境), 以及 (b) "
      "一些额外的参数. 以不同的方式来切分这些部件, 我们可以将其想成是调用裸的代码, "
      "并将所有的值都作为参数提供; 我们在某些寄存器中传递参数, "
      "而在另外一些寄存器中传递环境的值. 再换一种说法, "
      "如果我们能够确定闭合的函数的每个调用者都能够在调用之时重构必要的环境 (因为必要的值反正对它也是可用的), "
      "那么我们就可以避免在函数本应闭合的地方构造闭包, "
      "而是安排每个调用者通过规定的寄存器来传递环境. 正如之前所提及的, "
      "编译器在确定环境的格式时具有完全的自由!")
   (P "碰巧的是, 标签为" (Code "FNVAR-2") "的函数并没有引用" (Code "CONT-5") "或"
      (Code "VAR-1") ", 所以这一论证在这里并不重要. 我们确定了以下的寄存器指派将会适用:"
      (CodeB "CONT-5      **CONT**
VAR-1       **ONE**
FNVAR-2     &lt;none>
CONT-6      **TWO**
VAR-3       **THREE**
VAR-4       **FOUR**")
      (NoteRef "continuation-variable-hack")
      " 我们将在下面看到, 这会导致对值的一些不必要的倒腾; "
      "更加复杂的寄存器指派技术在这里会是有用的. (" (Cite "Declarative")
      " 中概述了一种, 但是它还没有被实现. 亦见 " (Cite "Wulf") " 和 " (Cite "Johnsson")
      ".)")
   (P "转换后的第四趟分析为闭合的函数确定环境的格式. 既然这个例子中没有闭合的函数, "
      "这一分析在这里就没什么趣味.")
   (P "最后, 我们准备好生成代码了. 考虑S-表达式形式:"
      (CodeB "(LAMBDA (CONT-5 VAR-1)
  (LABELS ((FNVAR-2
            (LAMBDA (CONT-6 VAR-3 VAR-4)
              (IF (= VAR-3 0)
                  (CONT-6 VAR-4)
                  (FNVAR-2 CONT-6
                           (- VAR-3 1)
                           (* VAR-3 VAR-4))))))
    (FNVAR-2 CONT-5 VAR-1 1)))")
      "所遇到的第一个函数是外层的那个 (名为" (Code "F-7") "). 在分析其体时, 我们注意到"
      (Code "LABELS") ", 并将所有带标签的函数 (也就是" (Code "FNVAR-2")
      ") 放到有待处理的函数的队列上. 然后我们分析" (Code "LABELS")
      "的体. 这是一个组合, 所以我们分析每个参数, 为每一个产生代码. 每个参数必须是"
      (Code "TRIVIAL") ", (" (Code "C") ")" (Code "VARIABLE") ", 或者 (" (Code "C") ")"
      (Code "LAMBDA") "表达式. (我们将把这一可能性的集合称为" (Q "元平凡")
      "的, 其意思就是 " (Cite "Imperative") " 中的" (Q "平凡") "的意思.) 变量"
      (Code "FNVAR-2") "指向一个没有闭合的已知函数, 所以我们不需要设置" (Code "**FUN**")
      ". 其他的参数可以分别作为" (Code "**CONT**") ", " (Code "**ONE**") "和常量"
      (Code "1") "来引用. 它们要通过寄存器" (Code "**TWO**") ", " (Code "**THREE**") "和"
      (Code "**FOUR**") " (由寄存器分配趟确定) 传递给" (Code "FNVAR-2") ". 因此"
      (Code "F-7") "的代码看起来像这样:"
      (CodeB "F-7     ((LAMBDA (Q-40 Q-41 Q-42)
           (SETQ **FOUR** Q-42)
           (SETQ **THREE** Q-41)
           (SETQ **TWO** Q-40))
         **CONT** **ONE** '1)
        (GO FNVAR-2)")
      "第一个形式使用标准的" (Q "同时赋值") "构造来设置参数. 第二个形式分支到"
      (Code "FNVAR-2") "的代码. 因为所调用的是一个已知函数, 所以没有必要设置"
      (Code "**NARGS**") ". 因为" (Code "FNVAR-2") "不需要闭包, 所以没有必要设置"
      (Code "**ENV**") ".")
   (P "队列上下一个要处理的函数是" (Code "FNVAR-2") ". 它的体是一个" (Code "IF")
      " (实际上是一个" (Code "CIF") "); 这被编译为一个" (Code "COND")
      ", 包含谓词, 后件和备选项的代码:"
      (CodeB "(COND (&lt;predicate> &lt;consequent>)
      (T &lt;alternative>))")
      "谓词保证是元平凡的. 在这个例子中, 它是一个平凡的组合; "
      "通过恰当地改变所有的变量引用来对其进行编译, 产生" (Code "(= **THREE** '0)") ".")
   (P "后件涉及调用一个处于" (Code "**TWO**") "中的未知延续. 返回的值处于"
      (Code "**FOUR**") "中. 所产生的代码是:"
      (CodeB "(SETQ **FUN** **TWO**)
(SETQ **ONE** **FOUR**)
(RETURN NIL)")
      (Code "(RETURN NIL)")
      "退出模块, 将控制传递给SCHEME解释器中的分派器, 而后者将安排调用该延续.")
   (P "备选项的代码类似于" (Code "F-7") "的体的代码, 因为我们所调用的是已知函数"
      (Code "FNVAR-2") ". 所生成的代码是:"
      (CodeB "((LAMBDA (Q-43 Q-44)
   (SETQ **FOUR** Q-44)
   (SETQ **THREE** Q-43))
 (- **THREE** '1)
 (* **THREE** **FOUR**))
(GO FNVAR-2)")
      "参数的设置本来应该涉及将" (Code "**TWO**") "复制到" (Code "**TWO**")
      ", 但是一个窥孔优化消除了那个" (Code "SETQ") ".")
   (P "将所有这些放在一起, " (Code "FNVAR-2") "的代码是:"
      (CodeB "FNVAR-2 (COND ((= **THREE** '0)
               (SETQ **FUN** **TWO**)
               (SETQ **ONE** **FOUR**)
               (RETURN NIL))
              (T ((LAMBDA (Q-43 Q-44)
                    (SETQ **FOUR** Q-44)
                    (SETQ **THREE** Q-43))
                  (- **THREE** '1)
                  (* **THREE** **FOUR**))
               (GO FNVAR-2)))")
      "(我们略过了一些窥孔优化没有讲, 它们消除了出现在诸如" (Code "COND")
      "子句这样的地方中的" (Code "PROGN") ".)")
   (P "没有更多的函数要处理了, 所以我们现在创建最终的模块. "
      "最终的输出带有由RABBIT为调试目的而插入的注释, "
      "以及由RABBIT为了MacLISP编译器的利益而提供的声明, 看起来像这样:"
      (CodeB "(PROGN
  'COMPILE
  (COMMENT MODULE FOR FUNCTION IFACT)
  (DEFUN ?-37 ()
    (PROG ()
        (DECLARE (SPECIAL ?-37))
        (GO (PROG2 NIL (CAR **ENV**) (SETQ **ENV** (CDR **ENV**))))
      F-7
        (COMMENT (DEPTH = 0) (FNP = NIL) (VARS = (CONT-5 N)))
        ((LAMBDA (Q-40 Q-41 Q-42)
           (SETQ **FOUR** Q-42)
           (SETQ **THREE** Q-41)
           (SETQ **TWO** Q-40))
         **CONT** **ONE** '1)
        (COMMENT (DEPTH = 2) (FNP = NOCLOSE) (VARS = (CONT-6 M A)))
        (GO FNVAR-2)
      FNVAR-2
        (COMMENT (DEPTH = 2) (FNP = NOCLOSE) (VARS = (CONT-6 M A)))
        (COND ((= **THREE** '0)
               (SETQ **FUN** **TWO**)
               (SETQ **ONE** **FOUR**)
               (RETURN NIL))
              (T ((LAMBDA (Q-43 Q-44)
                    (SETQ **FOUR** Q-44)
                    (SETQ **THREE** Q-43))
                  (- **THREE** '1)
                  (* **THREE** **FOUR**))
               (COMMENT (DEPTH = 2) (FNP = NOCLOSE) (VARS = (CONT-6 M A)))
               (GO FNVAR-2)))))
  (SETQ ?-37 (GET '?-37 'SUBR))
  (SETQ IFACT (LIST 'CBETA ?-37 'F-7))
  (DEFPROP ?-37 IFACT USER-FUNCTION))")
      "在插入的注释中, " (Code "FNP")
      "指的是正在进入或者正在被调用的函数是否闭合 (可能性有" (Code "NIL") ", "
      (Code "NOCLOSE") "和" (Code "EZCLOSE") "). " (Code "VARS")
      "是被传递的变量, 以原始源代码中的名字来表达, "
      "除了那些由CPS转换所引入的变量之外. 形式" (Code "(SETQ IFACT ...)")
      "为全局定义的函数" (Code "IFACT") "构造闭包. " (Code "DEFPROP") "形式提供调试信息.")
   (P "这个例子中有意思的地方在于平凡子形式的分离, 以及对于函数" (Code "FNVAR-2")
      "的分析, 它使得可以用" (Code "GO") "来调用这个函数. 考察输出代码将会表明, "
      (Code "FNVAR-2") "被编码为一个迭代的循环. 尽管寄存器分配还有不尽如人意之处, "
      "但是内层循环所做的倒腾出人意料地少. (这应该与 " (Cite "Declarative")
      " 中为这个函数所提议的代码相比较.)")
   (P "对于那些更喜欢" (Q "真正") "的机器语言的人, "
      "我们将MacLISP代码以一种看似合理的方式转写为我们假想的机器语言:"
      (CodeB "IFACT:  PUSH CONT                ;CONT contains the return address
        PUSH ONE
        PUSH 1
        POP FOUR
        POP THREE
        POP TWO
        GOTO FNVAR2
FNVAR2: JUMP-IF-ZERO THREE,FNV2A
        MOVE ONE,FOUR
        RETURN (TWO)             ;return to address in TWO
FNV2A:  MOVE TEMP,THREE          ;TEMP is used to evaluate
        ADD TEMP,1               ; trivial forms
        PUSH TEMP
        MOVE TEMP,THREE
        MUL TEMP,FOUR
        PUSH TEMP
        POP FOUR
        POP THREE
        GOTO FNVAR2")
      "{译注: 按照上文的语义, 这里的" (Code "JUMP-IF-ZERO THREE,FNV2A") "似乎应该是在"
      (Code "THREE") (Em "不为") "零时跳转, 而" (Code "ADD TEMP,1")
      "应该是减去1. 代码保持原样.}")
   (P "尽管这并不是世界上紧凑得最令人印象深刻的代码, "
      "但是它再次展示了内层循环的本质上迭代的结构. "
      "主要的问题在于缺乏对于哪些寄存器在何时被使用的分析. "
      "撇开分配寄存器的问题不谈, 我们至少可以确定, 在什么时候, "
      "为设置参数而进行的寄存器赋值可以顺序地而非同时地进行.")
   (P "还有其他一些显然的优化没有进行, 例如消除就在标签" (Code "FNVAR-2") "之前的"
      (Code "(GO FNVAR-2)")
      ". 尽管这并不困难, 但是我们知道MacLISP编译器会为我们处理这件事; "
      "既然它不是一个很有意思的问题, 我们就放过了它.")
   (Sec "10" "性能测量")
   (P "RABBIT具有计量运行时使用情况, 以及控制是否使用优化器中的某些选项的设施. "
      "标准的测试用例一直是RABBIT编译自己 (!); "
      "通过运行这一任务的被解释版本和被编译版本, 我们作了一些比较. "
      "我们还测试了两个不同的编译后版本, "
      "其中的代码是分别在使用和不使用优化器的情况下产生的.")
   (P "经测量, 未优化的编译后代码相对于被解释的代码的总体速度增益为25倍. "
      "排除垃圾回收时间的速度增益比为17, 而垃圾回收时间的比为34. "
      "(SCHEME解释器要做大量的cons. "
      "单纯的运行时间比17大致是标准的LISP编译器在非数值代码上的典型水平.)")
   (P "经测量, 优化后的编译代码与未优化的编译代码的总体速度比为1.2. "
      "排除垃圾回收的速度比为1.37, 而垃圾回收时间的比为1.07. 我们的结论是, "
      "尽管优化可能会消除闭包, 但是cons的量减少得很少, "
      "因为第2阶段的闭包分析反正已经消除了来自该源头的大多数cons. "
      "由于一个变量被代换为另一个变量而带来的寄存器倒腾的消除, 很可能更加重要.")
   (P "将这些数字结合起来, "
      "就得到优化后的编译代码相对于被解释的代码的总体速度比大约为30.")
   (P "现在转向与运行时间相对的编译时间的分析, "
      "我们发现使用优化器大约使编译的开销加倍. 用一个更加聪明的优化器, "
      "或许有可能减少这一开销; 目前RABBIT浪费了许多时间, 不必要地重做某些分析. "
      "排除垃圾回收, 优化器所需要的额外时间只是总体编译时间的一半, "
      "但是垃圾回收时间变成了三倍, 因为优化器会一再地复制程序的部分.")
   (P "还有一项错误检查也非常昂贵; 它将一个组合的每个参数与每个其他参数相互检查, "
      "以检查可能的副作用冲突 (这就是" (Code "EFFS-ANALYZE") "中的" (Q "宽松")
      "分析, 以及由" (Code "CHECK-COMBINATION-PEFFS")
      "所作的测试). 使用这项错误检查使编译时间增加了百分之三十.")
   (Sec "11" "与其他工作的比较")
   (P "我们所知的与我们的工作类似的唯一的其他工作, 是 " (Cite "Wand and Friedman")
      " 中的工作. 他们使用一种来自范畴论的称为分解 (factorization) "
      "的技术来分离平凡的表达式. 就他们所走到的地步而言, "
      "他们的工作类似于我们的工作; 他们已经编写了一个LISP代码的编译器, "
      "产生使用延续的输出代码. 然而, "
      "他们指出他们不能正确地将被编译的代码与被解释的代码对接. 而且, "
      "尽管他们使用延续, 但是他们并没有普遍地使用闭包, "
      "事实上没有线索表明他们的源语言允许闭包, 或者函数可以作为数据对象. (事实上, "
      "在他们给出的几个例子中存在相反的证据, 这些例子涉及表达式"
      (CodeB "(MAPCAR (QUOTE (LAMBDA ...)) ...)") "它们似乎表明, "
      "他们没有作出将函数当作数据对象来处理与将函数的表示当作数据来处理之间的关键区分.) "
      "Wand和Friedman确实认识到了尾递归的重要性, "
      "但是没有提及词法作用域的必要性 (或许是将其视为理所当然). "
      "我们感到范畴论的贡献可能会提供有趣的分析程序的新方法, "
      "但是也感到Wand和Friedman在所引用的工作中没有彻底地探索它, "
      "因为他们甚至没有探索闭包本身的问题.")
   (P "关系稍微更远一些的是IBM T.J. Watson研究实验室的Carter等人的工作. " (Cite "Carter")
      " 这一工作在精神上是类似的, 因为它使用复杂运算符的" (Q "宏定义")
      ", 将其集成到正在被编译的程序之中, 随后进行优化所得代码的源到源的程序变换. "
      "然而, 他们主要处理的是复杂的数据操作 (例如字符串拼接) 的定义, "
      "而本报告只处理环境和控制的操作. (另外, 作为品味的问题, 我们发现SCHEME比 "
      (Cite "Carter")
      " 中所用的低层次的PL/I方言更为简单和易于处理, 部分是因为它贴近lambda演算, "
      "部分是因为SCHEME从LISP那里继承了处理其自身程序的表示的自然能力.)")
   (Sec "12" "结论和未来的工作")
   (P "词法作用域, 尾递归, 在概念上将函数 (相对于函数的表示) 当作数据对象来处理, "
      "以及写下" (Q "匿名") "函数的能力, 使得SCHEME成为表达程序变换和优化的优秀语言. "
      "命令式的构造可以轻易地由应用式的定义来建模. "
      "匿名函数使得避免代码的不必要重复和变量名的冲突变得容易. "
      "具有这些性质的语言不仅在初步的优化层次上有用, "
      "而且对于表达关于求值顺序以及临时量的存储的决策结果也有用. "
      "这些性质使得SCHEME成为不亚于任何其他语言的UNCOL候选者. "
      "函数和函数调用的恰当处理导致了优秀的命令式低层代码的生成.")
   (P "我们强调了将函数当作数据对象来处理的能力. 我们应该指出, "
      "有人可能会想要一个非常简单的运行时环境, 它不支持复杂的环境结构, "
      "甚至不支持栈. 这样的最终环境并不排除使用这里所描述的技术. 许多优化导致了"
      (Code "LAMBDA") "表达式的消除; CPS转换之后的分析则消除了闭合许多剩余的"
      (Code "LAMBDA") "表达式的需要. 我们可以使用RABBIT的宏和内部表示来" (Em "描述")
      "中间的代码变换, 并要求最终代码实际上不创建任何闭包. 作为一个具体的例子, "
      "想象用SCHEME来编写一个操作系统, "
      "以机器字作为数据论域 (并将函数排除在运行时的数据论域之外). "
      "我们仍然可以有意义地写下, 例如:"
      (CodeB "(IF (OR (STOPPED (PROCESS I))
        (AWAITING-INPUT (PROCESS I)))
    (SCHEDULE-LOOP (+ I 1))
    (SCHEDULE-PROCESS I))")
      "尽管这段代码的中间展开在概念上将会涉及将函数用作数据对象, "
      "但是优化将会把最终代码归约为在运行时不需要闭包的形式.")
   (P "我们想要尝试的一个实验是, 使用CGOL " (Cite "Pratt")
      " 作为RABBIT的前端, 它是一个解析类ALGOL句法并产生LISP代码的程序. "
      "其结果将是一个类ALGOL语言的编译器, 它通过以下过程来产生代码: "
      "解析 (由CGOL进行); 宏展开, 优化, 以及MacLISP代码的输出 (由RABBIT进行); "
      "以及PDP-10机器语言的生成 (由MacLISP编译器进行).")
   (P "我们尚未处理或者尚未在RABBIT中实现的有趣问题包括: 数据操作原语的编译, "
      "这种原语之间的相互作用, 最一般形式的过程集成, 以及复杂的寄存器分配. "
      "一个特别有趣的问题是数据类型分析. "
      "这样的分析将会解决目前RABBIT不容易解决的某些问题. 例如, 考虑代码片段:"
      (CodeB "(IF (OR A B) X Y)") "宏展开和优化阶段会将其归约为:"
      (CodeB "(IF A (IF A X Y) (IF B X Y))") "困难在于, RABBIT没有办法知道, 凭借外层"
      (Code "IF") "中对于" (Code "A") "的测试, 在第一个内层" (Code "IF") "中" (Code "A")
      "已知是非空的. 如果它能够认识到这一点, 那么代码将会归约为更为合理的:"
      (CodeB "(IF A X (IF B X Y))") "请将此与前面所呈现的" (Code "(IF (AND ...) ...)")
      "的情形作比较.")
   (P "一个特别恼人的困难涉及" (Code "CATCH")
      "与以表达式代换变量的优化之间的相互作用. 问题在于, "
      "如果一个具有副作用的表达式被代换到某个地方, "
      "而那个地方是在对未知函数的调用返回之后才被求值的 (而它原本是写在通常在该调用之前被求值的地方), "
      "并且如果在该未知函数之内执行了" (Code "CATCH")
      ", 而其逃逸函数随后被调用了不止一次, "
      "那么这个具有副作用的表达式将会被求值两次而非一次. "
      "没有任何可能的方法来判定这是否会发生, 除了对所有未知的函数调用都心怀恐惧. "
      "在实践中, 这会挫败大多数优化. 我们在RABBIT中忽略了这一困难. 它很可能表明, "
      "逃逸函数甚至比我们之前所相信的还要更加难以处理. "
      "如果我们可以坚持要求逃逸函数被调用不超过一次 (或者不如说, 要求从一个"
      (Code "CATCH") "返回不超过一次, 这意味着如果使用逃逸函数, 那么必须动态地处于该"
      (Code "CATCH")
      "的体之内), 那么情况就不会这么糟糕. 如果强制执行这一限制, 或者如果禁止"
      (Code "CATCH") ", 那么事实上就没有延续可以被调用超过一次, 而这连同其他合适的限制, "
      "解释了大多数语言为何能够使用栈而非树来作为其控制栈.")))
