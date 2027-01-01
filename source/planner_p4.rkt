#lang racket
(provide planner_p4)
(require "planner_defs.rkt")
;x evaluates to y
(define (Ev x y . html*)
  (apply P (C x) "求值为" (C y) html*))
(define planner_p4
  (list
   (Sec "4.5" "表达式中的函数")
   (SSec "4.5.1" "函数的定义")
   (P "下面给出各种表达式的值的例子:")
   (Indent
    (Ev "a" "a")
    (Ev "(a b c)" "(a b c)")
    (Ev "<+ 1 2>" "3")
    (Ev "[3 {rest (a c)}]" "[3 c]")
    (Ev "(a b <+ 2 3>)" "(a b 5)")
    (Ev "(a b {quote (a b)})" "(a b a b)")
    (P "如果" (C "a") "的值为" (C "3") ", 那么" (C "([(.a)] b)") "求值为" (C "([(3)] b)")))
   (SSec "4.5.1.1" "控制函数")
   (SSec "4.5.1.1.1" "条件")
   (Proc "<UNFALSE |x|>"
         "如果" (C "|x|") "不为假, 那么其值为" (C "|x|") "的值, 否则失败."
         (Cb "
<define unfalse
  <function [x]
    <cond
      [.x]
      [¬\"else\" <fail>]>>>
"))
   (Proc "<OR? -disjuncts->"
         "依次求值每个析取支, 直到其中有一个不为假, 这时它就作为函数" (C "OR?") "的值返回. 否则, 函数"
         (C "OR?") "的值为假."
         (Cb "
!%<block (<oblist or!-> <oblist>)>

<define or?
  <function out [¬\"rest\" 'a]
    <repeat [[v <>]]
      <cond
        [<empty? .a>
         <.out .v>]>
      <_ :v <eval <1 .a>>>
      <cond
        [.v
         <.out .v>]>
      <chop a>>>>

!%<end-block>
"))
   (Proc "<OR -disjuncts->"
         "与" (C "OR?") "完全一样, 只是如果" (C "-disjuncts-") "之中没有一个不为假, 那么就产生一个简单失败."
         (Cb "
!%<block (<oblist or!-> <oblist>)>

<define or
  <function [¬\"rest\" 'a]
    <unfalse <or? !.a>>>>

!%<end-block>
"))
   (Proc "<AND? -conjuncts->"
         "依次求值每个合取支, 除非其中有一个为假, 这时它返回假值. 否则, 它返回最后一个合取支的值."
         (Cb "
!%<block (<oblist and!-> <oblist>)>

<define and?
  <function out [¬\"rest\" 'a]
    <repeat [[v ¬\"true\"]]
      <cond
        [<empty? .a>
         <.out .v>]>
      <_ :v <eval <1 .a>>>
      <cond
        [<not? .v>
         <.out <>>]>
      <chop a>>>>

!%<end-block>
"))
   (Proc "<AND -conjuncts->"
         "与" (C "AND?") "完全一样, 只是如果" (C "-conjuncts-") "之一为假, 那么就产生一个简单失败."
         (Cb "
!%<block (<oblist and!-> <oblist>)>

<define and
  <function [¬\"rest\" 'a]
    <unfalse <and? !.a>>>>

!%<end-block>
"))
   (Proc "<NOT? |x|>"
         "如果" (C "|x|") "为假, 那么为真, 否则为" (C "|x|")
         ". {译注: 按照下面的定义, 后一种情况的值应该是" (C "<>") ", 即假.}"
         (Cb "
<define not?
  <function [x]
    <cond
      [.x <>]
      [¬\"else\" ¬\"true\"]>>>
"))
   (Proc "<NOT |x|>"
         "如果" (C "|x|") "为假, 那么为真, 否则失败."
         (Cb "
<define not
  <function [x]
    <unfalse <not? .x>>>>
"))
   (Proc "<COND +checker+ +activation-name+ -clauses->"
         (P "是这个语言的条件语句. 每个子句具有形式" (C "[predicate -body-]") "或者形式"
            (C "#DECLARE [[-declarations-] predicate -body-]")
            ". 依次求值每个子句的谓词, 直到其中有一个不为假. 然后, 依次求值这个子句的其余元素, 并以最后一个元素的值作为函数"
            (C "COND") "的值. 如果所有的谓词都为假, 那么函数" (C "COND") "的值为假. 函数" (C "COND")
            "归功于John McCarthy.")
         (Indent
          (Ev "<cond [<> 5]>" "<>")
          (Ev "<cond [<> 5] [¬\"else\" 6]>" "6"))
         (P "如果在一个子句前面使用了运算符" (C "|") ", 那么这个子句的谓词可以在下一个子句的谓词之前或之后求值, "
            "也可以与之并行地求值. 第一个收敛到假以外的任何东西的谓词赢得竞赛. 对于子句不加区分地使用" (C "|")
            "会有显然的时序错误.")
         (Indent
          (P (C "<cond |[3 a] [4 b]>") "求值为" (C "a") "或者" (C "b"))))
   (Proc "<CATCH
  +activation-name+
  [-declarations-]
  |x|
  [|k| ¬\"TUPLE\" |v|]
  -body->"
         (P "建立一个捕获点, 然后尝试求值" (C "|x|") ". 如果" (C "|x|")
            "的求值带着一个异常退出回来, 那么捕获点被移除, " (C "|k|") "被绑定到退出的类型, 并且" (C "-body-")
            "被求值. 如果控制越过了" (C "-body-") "的末尾, 那么异常退出重新开始. "
            "当前已定义的异常返回具有以下参数元组:")
         (Indent
          (P (C "[¬\"RESTORE\" |activation| -values-]") "用于以" (C "-values-") "复原失败点" (C "|activation|") ".")
          (P (C "[¬\"EXIT-CALL\" |f| |arguments|]") "用于对" (C "|f|") "的非局部退出调用. 表达式" (C "|f|")
             "可以是一个活动, 也可以是一个汇合点.")
          (P (C "[¬\"EXIT\" |activation| |values|]") "用于以" (C "-values-") "非局部地退出到" (C "|activation|") ".")
          (P (C "[¬\"AGAIN\" |activation|]") "用于" (C "|activation|") "的非局部重新迭代.")
          (P (C "[¬\"TERMINATE\"]") "用于进程的终止."))
         (P "例如,")
         (Cb "
<prog []
  <prog foo []
    <catch []
      <.foo 3 a>
      ;\"exit .foo with 3 and a\"
      [k ¬\"rest\" v]
      <cond
        [<is? .k ¬\"exit\">
         <.bar
           <print (caught exiting with .v)>>]>>>
  4>
")
         (P "打印" (C "(caught exiting with [3 a])") ", 然后求值为" (C "4")
            ". {译注: 代码中的" (C ".bar") "并没有被绑定, 疑为" (C ".foo") "之误.}")
         (Cb "
<+
  <catch []
    4
    [k ¬\"rest\" v]
    <cond
      [<is? .k ¬\"fail\">
       <print \"you can't get here!\">]>>
  <print 5>
  <fail>>
")
         (P "打印" (C "5") ", 然后失败而不再打印任何东西.")
         (Cb "
<catch []
  <+ <print 4> <fail>>
  [k ¬\"rest\" v]
  <cond
    [<is? .k ¬\"fail\">
     <print (caught failure)>]>>
")
         (P "会打印" (C "4") ", 打印" (C "(caught failure)") ", 然后继续失败."))
   (Proc "<FAILPOINT
  +checker+
  +activation-name+
  [-declarations-]
  |expr|
  [+message+ +activation+]
  -body->"
         (P "建立一个失败点, 然后求值" (C "|expr|") ". 如果求值没有产生失败, 那么函数" (C "FAILPOINT") "的值就是"
            (C "|expr|") "的值. 如果" (C "|expr|")
            "的求值或者某个后续的求值最终失败回到了这个失败点, 那么失败点被撤销, 标识符" (C "|message|")
            "被绑定到失败消息, 标识符" (C "|activation|") "在失败是朝向更高层次的活动时被绑定到真, 并且"
            (C "-body-") "被求值. {译注: 原文的形式中" (C "+message+") "写作" (C "+messag+") ", 应为笔误.}")
         (Cb "
<failpoint [] <fail> [m a]
  <print hello>>
")
         (P "打印" (C "hello") ", 然后重新开始失败.")
         (Cb "
<failpoint [] 3 [m a]
  <print 4>>
")
         (P "求值为" (C "3") ", 但是如果有失败回溯到了这里, 那么就会打印" (C "4") ".")
         (Cb "
<prog foo
  <failpoint [] 9 [m a]
    <.foo a>
    ;\"exit .foo with a\">
  <fail>>
")
         (P "求值为" (C "a") "."))
   (Proc "<RESTORE |activation| -values->"
         (P "会复原由" (C "|activation|") "命名的失败点, 并以" (C "-values-") "退出它. 如果" (C "|activation|")
            "不是一个失败点的活动, 那么这是一个错误. 函数" (C "RESTORE") "归功于Drew McDermott.")
         (Cb "
<prog way-out [[a 3]]
  <print
    <failpoint out [] .a [m a]
      <cond
        [<is .a 5>
         <.way-out .a>]
        [¬\"else\"
         <restore .out .a>]>>>
  <inc!-persistent a>
  <fail>>
")
         (P "将" (C "a") "初始化为" (C "3") ", 打印" (C "3") ", 将" (C "a") "递增到" (C "4")
            ", 失败回到失败点之中, 复原失败点, 打印" (C "4") ", 将" (C "a") "递增到" (C "5")
            ", 失败回到失败点之中, 最终以值" (C "5") "退出" (C ".way-out")
            ". 下面的函数并不代表良好的编程实践, 也不是原创的, 但是它的确刻画了" (C "RESTORE") "的使用. 函数"
            (C "<CHANCES |identifier| |exceeded|>") "在每次有失败传播经过它时都会递减" (C "|identifier|")
            "的值, 直到" (C "|identifier|") "的值变得小于或等于零, 这时" (C "|exceeded|") "就会被求值.")
         (Cb "
!%<block (<oblist chances!-> <oblist>)>

<define chances
  <function ['i ¬\"optional\" ['e '<error>]]
    <failpoint f [] <> [¬\"optional\"]
      <_ :.i <- ..i 1>>
      <cond
        [<is <less= 0> ..i>
         <eval .e>]
        [¬\"else\"
         <restore .f ..i>]>>>>

!%<endblock>
"))
   (Proc "<RULE
  +checker+ +activation-name+ [-declarations-]
  |x| -clauses- -¬\"ELSE\"- -not-found->"
         (P "(其中" (C "+activation-name+") "和" (C "+checker+") "是可选的) 给出了表达式" (C "|x|")
            "的一条规则. 每个子句具有形式" (C "[|pattern| -body-]") "或者形式"
            (C "#DECLARE [[-declarations-] |pattern| -body-]") ". 将" (C "|x|")
            "的值与每个子句的模式进行匹配, 直到找到一个匹配. 如果子句中只有一个元素, 那么函数" (C "RULE") "的值为"
            (C "<>") ", 即假. 否则, 其值为子句的最后一个元素的值. 如果没有模式匹配, 那么函数" (C "RULE") "的值为"
            (C "-not-found-") "的值 (若其存在), 或者为" (C "<>") " (即" (C "FALSE") "). 如果一个子句前面有"
            (C "|") ", 那么这个子句的" (C "|pattern|") "可以在下一个子句的模式之前或之后与" (C "|x|")
            "匹配, 也可以与之并行地匹配. 如果有不止一个" (C "|pattern|") "匹配, 那么首先匹配的那个赢得竞赛.")
         (Indent
          (Ev "<rule [] 3 [!=fix]>" "<>" ", 即假")
          (Ev "<rule [x] a [_x (.x .x)]>" "(a a)")
          (Ev "<rule [] c [d e]>" "<>")
          (Ev "<rule [] h [1 a] [h b] [3 c]>" "b")
          (Ev "<rule [] <- 3 1> [1 b] [<+ 1 1> c] ¬\"else\" 5>" "c")
          (Ev "<rule [] a [b 3] ¬\"else\" 7>" "7")
          (Ev "<rule [] a [b 3]>" "<>" ", 即假")
          (P (C "<rule [] 5 |[<greater 3> \"big\"] [<less 7> \"small\"]>") "可能求值为" (C "\"big\"")
             "或者" (C "\"small\"") ".")))
   (SSec "4.5.1.1.2" "块")
   (Proc "<DECLARE -declarations->"
         "在调用" (C "DECLARE") "的进程之内声明新的顶层局部标识符. 它返回所声明的标识符的一个列表.")
   (Proc "<ACTOR-CALLER
  |object|
  |tail|
  |locative|
  |choice|
  |pattern|
  |bindings-for-pattern|>"
         "使得函数能够在特殊情形下高效地调用模式匹配器来将" (C "|pattern|") "与对象进行匹配.")
   (Proc "<CALL
  |junction-name|
  [<|f| -send-args-> |state-path-for-f| |recommendation-for-f|]
  |g|>"
         (P "将标识符" (C "|junction-name|") "绑定到由" (C "CALL") "所定义的汇合点, 然后以指定的参数调用"
            (C "|f|") ". 表达式" (C "|f|") "可以是以下任何一种:")
         (Indent
          (P "一个标号函数, 它会被调用.")
          (P "一个进程, 它会被恢复执行.")
          (P "一个函数, 它会被调用.")
          (P "一个端口, " (C "-send-args-") "会在其中排队.")
          (P "一个活动, 它会被退出.")
          (P "一个汇合点, 它会被调用.")
          (P "一个模式, 它会尝试一次模式导向的调用."))
         (P "推荐必须具有以下形式之一:")
         (Indent
          (P (C "[¬\"USE\" -pats-]") "说的是必须使用与模式" (C "-pats-") "之一匹配的函数.")
          (P (C "[¬\"TRY\" -pats-]") "说的是要尝试与模式" (C "-pats-") "匹配的函数.")
          (P (C "[¬\"FILTER\" |h|]") "说的是函数")
          (Cb "
<|h|
  <CANDIDATES FUNCTION |f| |state-path-for-f|>>
")
          (P "全都要被调用 (可能是并行地)."))
         (P "一个普通的函数调用" (C "<|f| -args->") "等价于")
         (Cb "
<CALL
  <|f| -args->
  <FUNCTION [y] .y>>
")
         (P "其中" (C "y") "是任意的标识符. 参数" (C "|g|") "作为函数的形式归功于Jerry Sussman. 然而, 如果"
            (C "|g|") "具有形式" (C "[|function| |state-path|]") ", 那么它允许一种经由" (C "|state-path|")
            "的模式导向的恢复执行. {译注: 原文此处" (C "|state-path|") "漏掉了末尾的" (C "|") ".} 我们可以定义一个" (C "n") "和"
            (C "d") "的函数" (C "idivide") ", 它返回" (C "n") "除以" (C "d") "的整数除法的商和余数.")
         (Cb "
<define idivide
  <function idivide [n d]
    <repeat [[r .n] [q 0]]
      <cond
        [<is? <less .d> .r>
         <.idivide .q .r>
         ;\"exit .idivide with .q and .r\"]>
      <_ :r <- .r .d>>
      <inc q>>>>
")
         (P "{译注: 原文的代码中" (C "<less .d>") "写作" (C "<less .n>") ", " (C "<- .r .d>") "写作"
            (C "<- .n .r>") ", 与下面的结果不符, 应为笔误.}")
         (P "现在如果我们进行求值, 那么")
         (Indent
          (Ev "[a !{idivide 7 3!} b]" "[a 2 1 b]"))
         (Cb "
<call
  <idivide 7 3>
  <function [a b]
    <print .a>
    <print .b>>>
")
         (P "打印" (C "2") ", 然后打印" (C "1") "."))
   (Proc "<CALL
  |junction-name|
  <|f| -arguments->
  |g|
  |state-path|>"
         (P "(其中" (C "|f|") "是一个标号过程) 退出到定义标号函数" (C "|f|") "的层次, 然后以指定的"
            (C "-arguments-") "调用" (C "|f|") ". 表达式" (C "<|f| -arguments->") "是")
         (Cb "
<CALL
  <|f| -arguments->
  <FUNCTION OUT [¬\"TUPLE\" X] <.OUT !.X>>>
")
         (P "的缩写. 标号过程和汇合点是标号的推广. 标号过程使用块声明中的" (C "¬\"LABELS\"")
            "构造来定义. 见" (C "PROG") "之下的例子. 如果调用" (C "CALL") "的进程被恢复执行, 那么函数" (C "|g|")
            "就被应用于所接收到的值. 执行" (C "<.|junction-name| -send-args->") "会退出到定义"
            (C "|junction-name|") "的层次, 然后调用" (C "<|g| -send-args->") ". 如果可选参数" (C "|g|")
            "没有出现, 并且" (C "|f|") "定义于另一个进程之中, 那么调用" (C "CALL") "的进程就被终止."))
   (Proc "<TEMPORARY |junction-name| <|f| -arguments-> |g|>"
         (P "对于" (C "|f|") "做一次" (C "CALL") ", 使得从调用点到" (C "|f|")
            "的退出这一作用域之内的所有暂时的副作用都被撤销. {译注: 原文的形式中" (C "-arguments-") "漏掉了末尾的"
            (C "-") ", 下文的" (C "STRAIGHTEN") "和" (C "PERSISTENT") "亦然.}")
         (Cb "
<prog [[x 0]]
  <temporary
    <<function []
       <_ _x 4>
       ;\"tentatively set x to 4\">>>
  ;\"x is restored to 0 because the
    call was temporary\"
  .x>
")
         (P "求值为" (C "0") "."))
   (Proc "<TEMPORIZE |activation| -values->"
         (P "以" (C "-values-") "退出" (C "|activation|") ", 撤销" (C "|activation|")
            "的作用域之内的所有暂时的副作用.")
         (Cb "
<prog [[x 0]]
  <prog out []
    <_ _x 4>
    ;\"tentatively set x to 4\"
    <temporize .out>
    ;\"exit the activation .out undoing all
      the tentative actions in
      the scope of the activation\">
  .x>
")
         (P "求值为" (C "0") ".")
         (Cb "
<prog [[x 0]
       ¬\"labels\"
       [f <function [] .x>]
       ;\"define f to be a label
         function of no
         arguments that returns the
         value of x\"]
  <_ _x 4>
  ;\"tentatively set x to 4\"
  <temporize .f>
  ;\"invoke the label function .f
    undoing every thing which
    is tentative that has been done since
    .f
    was defined\">
")
         (P "求值为" (C "0") ". {译注: 原文的第一条注释漏掉了末尾的引号, 最后一条注释中" (C "since") "之后的"
            (C ".f") "缺失而留下了一个空行.}")
         (Cb "
<prog [[x 0]]
  <call out
    <<function [w]
       <_ _x .w>
       <temporize .out .x>>
     4>
    <function [y]
      <print .x>
      <print .y>>>>
")
         (P "会打印" (C "0") ", 然后打印" (C "4") "."))
   (Proc "<STRAIGHTEN <|f| -arguments->>"
         (P "对于" (C "|f|") "做一次" (C "CALL") ", 使得简单失败不会在从调用点到" (C "|f|")
            "的退出这一作用域之内被捕获. 函数" (C "STRAIGHTEN")
            "产生于我与Jeff Hill和Terry Winograd的讨论. 在语法分析的文法中, 一个非常相似的概念被称为"
            (Q "fast back") ". 表达式" (C "!s|form|") "是" (C "<STRAIGHTEN |form|>") "的缩写.")
         (Cb "
<prog [[a 3] b]
  <_ <vel _a _b> 4>
  <print .a>
  <cond
    [<is? .a 4>
     <fail>]>
  .b>
")
         (P "将值" (C "4") "赋给" (C "a") ", 打印" (C "4") ", 失败回到" (C "vel") "之内, 将" (C "a")
            "复原为具有值" (C "3") ", 将值" (C "4") "赋给" (C "b") ", 打印" (C "3") ", 然后最终求值为" (C "4") ".")
         (Cb "
<prog [[a 3] b]
  !s<_ <vel _a _b> 4>
  <print .a>
  <cond
    [<is? .a 4>
     <fail>]>
  .b>
")
         (P "将值" (C "4") "赋给" (C "a") ", 打印" (C "4") ", 失败回退时穿过" (C "_")
            ", 因为它已经被拉直了, 但在此过程中将" (C "a") "复原为具有值" (C "3") ", 因而整个" (C "prog") "失败."))
   (Proc "<STRAIGHTEN-UP |activation|>"
         "通过设立一个将简单失败转换为" (C "<FAIL |activation|>") "的失败点来将探查拉直."
         (Cb "
<define straighten-up
  <function [activation]
    <failpoint .activation
      [message activa]
      <cond
        [<not? <or? .message .activa>>
         <fail <> .activation>]>>>>
")
         (P "{译注: 原文的代码中" (C ".activa") "写作" (C ",activa") ", 应为笔误.}"))
   (Proc "<PERSISTENT |junction-name| <|f| -arguments-> |g|>"
         (P "对于" (C "|f|") "做一次" (C "CALL") ", 使得从调用点到" (C "|f|")
            "的退出这一作用域之内的所有改变都是持久的. 也就是说, 它们不会因回溯而自动消失. 表达式" (C "!p|form|")
            "是" (C "<PERSISTENT |form|>") "的缩写.")
         (Cb "
<prog out [[a 3] b]
  <failpoint [] <> [m a]
    <cond
      [<is? .a 3>
       <.out \"win\">]
      [¬\"else\"
       <print [a changed to .a]>
       <.out \"lose\">]>>
  <_ <vel _a _b> 4>
  <print .a>
  <fail>>
")
         (P "将" (C "a") "初始化为" (C "3") ", 暂时地将" (C "a") "改变为" (C "4") ", 打印" (C "4")
            ", 失败回到" (C "vel") "之内, 将" (C "a") "复原为" (C "3") ", 暂时地将" (C "b") "改变为" (C "4")
            ", 打印" (C "3") ", 失败回到失败点, 注意到" (C "a") "仍然是" (C "3") ", 于是以" (C "\"win\"")
            "退出活动" (C ".out") ".")
         (Cb "
<prog out [[a 3] b]
  <failpoint [] <> [m a]
    <cond
      [<is? .a 3>
       <.out \"win\">]
      [¬\"else\"
       <print [a changed to .a]>
       <.out \"lose\">]>>
  !p<_ <vel _a _b> 4>
  <print .a>
  <fail>>
")
         (P "将" (C "a") "初始化为" (C "3") ", 将" (C "a") "改变为" (C "4") ", 打印" (C "4")
            ", 失败回到失败点之中, 注意到" (C "a") "不再是" (C "3") ", 于是以" (C "\"lose\"") "退出活动"
            (C ".out") ". {译注: 原文此处" (Q "不再是3") "写作" (Q "不再是4") ", 应为笔误.}"))
   (Proc "<IS? |pattern| |expression| |is-table| |is-apply-table|>"
         "为真仅当" (C "|pattern|") "匹配" (C "|expression|") "的值. " (C "|is-table|") "必须是一个"
         (C "TYPE-VECTOR") ", " (C "|is-apply-table|") "也必须如此. 函数" (C "IS") "维护两个局部标识符"
         (C "TABLE!-IS") "和" (C "APPLY-TABLE!-IS") ", 它们分别被绑定到" (C "|is-table|") "和"
         (C "|is-apply-table|") ".")
   (Proc "<IS |pattern| |expression| |is-table| |is-apply-table|>"
         "如果" (C "|pattern|") "匹配" (C "|expression|") "的值, 那么为真, 否则产生一个简单失败.")
   (Proc "<_ |pattern| |expression|>"
         "是一个赋值语句. 函数" (C "_") "的值是" (C "|expression|") "的值."
         (Cb "
<block (<oblist assign!-> <oblist>)>

<define _
  <function ['pattern value]
    <eval !'<is .pattern '.value>>
    .value>>

<endblock>
"))
   (Proc "<MATCH? |pattern1| |pattern2|>"
         "如果" (C "|pattern1|") "匹配" (C "|pattern2|") ", 那么为真, 否则为假.")
   (Proc "<MATCH |pattern1| |pattern2|>"
         "如果" (C "|pattern1|") "匹配" (C "|pattern2|") ", 那么为真, 否则产生一个简单失败.")
   (Proc "<EVAL |x| |b| |apply-table|>"
         "求值" (C "|x|") ", 使用绑定" (C "|b|") "来查找标识符的值, 使用" (C "|apply-table|")
         "来根据对象的类型应用对象. " (C "|apply-table|") "必须是一个" (C "TYPE-VECTOR") ". 函数" (C "EVAL")
         "维护局部标识符" (C "TABLE!-EVAL") "和" (C "APPLY-TABLE!-EVAL") "以分别存放当前的"
         (C "|eval-table|") "和" (C "|apply-table|") ".")
   (Proc "<QUOTE |x|>"
         "是" (C "|x|") ". 我们可以将" (C "<QUOTE |x|>") "缩写为" (C "'|x|") ". 例如, "
         (C "<prog [[x 1]] '<+ .x 5>>") "求值为" (C "<+ .x 5>") ". 请注意, 根据以下定义, " (C "QUOTE")
         "对其参数进行写保护."
         (Cb "
<define quote <function ['x] .x>>
"))
   (Proc "<SUPPRESS |x|>"
         "抑制形式" (C "|x|") "的求值. 我们可以将" (C "<SUPPRESS |x|>") "缩写为" (C "!'|x|") ". 例如, "
         (C "<prog [[x 1]] !'<+ .x 5>>") "求值为" (C "<+ 1 5>") ".")
   (Proc "<PROG +checker+ +activation-name+ |declaration-specification| -body->"
         (P "(其中" (C "+activation-name+") "和" (C "+checker+") "是可选的) 是一个具名的程序块. "
            (C "|declaration-specification|") "具有形式")
         (Cb "
[-ordinary-declarations-
 ¬\"LABELS\" -label-declarations-
 ¬\"INTERNALS\" -internal-declarations-]
")
         (P "其中" (C "LABELS") "和" (C "INTERNALS") "是可选的. {译注: 原文此处" (C "-label-declarations-")
            "漏掉了末尾的" (C "-") ".}")
         (Indent
          (P "每个" (C "|internal-declaration|") "具有以下形式:")
          (Indent
           (P (C "[|f| <FUNCTION |formal-parameters| -body->]") ", 标识符" (C "|f|")
              "被声明为一个内部函数. 作为内部函数, 它对于包含它的那个过程的局部标识符具有特殊的访问权. 标识符"
              (C "|f|") "的值不可以被改变. 以下构造在将" (C "|f|") "声明为内部的那个过程之内是非常高效的:")
           (Cb "
<|f| -arguments->
{|f| -arguments-}
!{|f| -arguments-!}
")
           (P "内部函数提供了一种快速的公共子表达式求值手段. 内部函数的当前形式归功于Peter Bishop和Dave Reed."))
          (P "每个" (C "|ordinary-declaration|") "具有以下形式:")
          (Indent
           (P (C "[|attribute-specification| -bindings-]") "导致绑定中的标识符以适当的"
              (C "|attribute-specification|") "重新绑定")
           (P "其中每个绑定必须具有以下两种形式之一:")
           (Indent
            (P (C "|identifier|") "表明标识符被重新绑定, 并且没有被赋值")
            (P (C "[|identifier| |value|]") "以初始的" (C "|value|") "重新绑定" (C "|identifier|"))
            (P "其中" (C "|attribute-specification|") "必须是以下之一:")
            (Indent
             (P (C "|attribute|") ", 其中每个" (C "|attribute|") "必须是以下之一:")
             (Indent
              (P (C "|pattern|") "表明标识符的值必须匹配" (C "|pattern|") ". 一个常见的模式是"
                 (C "<OF-TYPE |type-name|>") " (缩写为" (C "!=|type-name|") "), 其表明标识符的值必须具有类型"
                 (C "|type-name|") ".")
              (P (C "¬\"SPECIAL\"") "表明每个标识符都是特殊的, 意即它可以用作其他过程中的自由标识符"))
             (P (C "[-attributes-]")))))
          (P "每个" (C "|label-declaration|") "具有形式")
          (Indent
           (P (C "[|f| |function|]") ", 于是执行" (C "<|f| -arguments->") "会导致控制退出到声明" (C "|f|")
              "的点, 并且" (C "|function|") "被应用于求值后的" (C "-arguments-") ".")))
         (P "如果控制从函数" (C "PROG")
            "的底部落出, 那么它以体的最后一个语句的值作为它的值. 如果作为过程来调用, 那么标号会退出到绑定该标号的活动.")
         (Cb "
<prog foo [[x 1]
           ¬\"labels\"
           [nonfatal
             <function [z]
               <print (non-fatal .z)>
               <_ :x a>
               <again .foo>>]
           [fatal
             <function [z]
               <print (fatal .z)>
               <.foo lose>
               ;\"exit .foo with
                 lose\">]]
  ;\"we have two label procedures
    nonfatal and fatal\"
  <prog bar [[y .x] [x 1]]
    <cond
      [<is? .y 1>
       <.nonfatal first-time>]
      [¬\"else\"
       <.fatal second-time>]>>>
")
         (P "的求值如下:")
         (Indent
          (P "进入" (C "foo"))
          (P (C "x") "被初始化为" (C "1"))
          (P "标号" (C "fatal") "和" (C "nonfatal") "被绑定")
          (Indent
           (P "进入" (C "bar"))
           (P (C "y") "被初始化为" (C "1"))
           (P (C "x") "被初始化为" (C "1"))
           (P (C "<.nonfatal first-time>") "被调用, 导致我们退出" (C "BAR")))
          (P "打印" (C "(non-fatal first-time)"))
          (P (C "x") "被改变为" (C "a"))
          (Indent
           (P "进入" (C "bar"))
           (P (C "y") "被初始化为" (C "a"))
           (P (C "x") "被初始化为" (C "1"))
           (P (C "<.fatal second-time>") "被调用, 导致我们退出" (C "FOO")))
          (P "打印" (C "(fatal second-time)"))
          (P "以值" (C "lose") "退出" (C "foo"))))
   (Proc "<BLOCKBIND
  +checker+ +activation-name+ [-declarations-]
  [¬\"BIND\" |block-bindings|
           |relative-bindings|
           |block-name|
           |block-declarations|
           |againer|]
  -body->"
         (P "与" (C "PROG") "完全一样, 只是在执行" (C "-body-") "之前, 建立一个名字" (C "|block-name|")
            "和一集块风格 (例如" (C* "PROG" "FOR") "等) 的绑定" (C "|block-declarations|") ", 其间使用"
            (C "|relative-bindings|") "来查找任何自由标识符的值. 所得的绑定环境被绑定到标识符"
            (C "|block-bindings|") ". 如果" (C "<AGAIN |block-name|>") "被调用, 那么" (C "|againer|")
            "就被调用. 函数" (C "BLOCKBIND") "对于编写解释器是有用的. 我们可以如下定义" (C "REPEAT") ":")
         (Cb "
<define repeat
  <function p2
    [¬\"bind\" b1 ['name 'decs ¬\"rest\" 'bd]]
    ;\"let b1 be the bindings before p2 was entered
      and let name be the name of the repeat,
      decs be its declarations,
      and bd be its body\"
    <blockbind p1 [[iter .bd]]
      ;\"let iter be the rest of the body
        to be evaluated\"
      [¬\"bind\" b2
        .b1
        .name
        .decs
        <prog []
          <_ :iter .bd>
          ;\"if <again .name>
            is executed,
            then reinitialize
            iter\"
          <again .p1>>]
      <cond
        [<empty? .iter>
         ;\"if the body .iter is empty\"
         <_ :iter .bd>
         ;\"set iter to be the whole body\"
         <again .p1>]>
      <eval <1 .iter> .b2>
      <chop iter>
      ;\"set the body iter to the rest of itself\"
      <again .p1>>>>
"))
   (Proc "<PROCBIND
  +checker+ +activation-name+ [-declarations-]
  [¬\"BIND\" |procedure-bindings|
           |relative-bindings|
           |procedure-name|
           |procedure-declarations|]
  -body->"
         "与" (C "BLOCKBIND") "完全一样, 只是它接受过程风格的声明 (例如" (C "FUNCTION") "和" (C "ACTOR")
         "), 而不是" (C "PROG") "风格的声明.")
   (SSec "4.5.1.1.3" "逃逸")
   (Proc "<CALL
  |junction-name|
  <|activation| -values->
  |f|
  |state-path|>"
         (P "以给定的值离开活动" (C "|activation|") ". 表达式" (C "<|activation| -values->") "是")
         (Cb "
<CALL
  <|activation| -values->
  <FUNCTION [X] .X>>
")
         (P "的缩写, 其中" (C "X") "是任意的标识符. 如果调用" (C "CALL") "的进程被恢复执行, 那么函数" (C "|f|")
            "就被应用于所接收到的值. 如果可选参数" (C "|f|") "没有出现, 并且" (C "+activation-name+")
            "定义于另一个进程之中, 那么调用" (C "CALL") "的进程就被终止."))
   (Proc "<AGAIN |junction-name| |activation| |f|>"
         (P "重新迭代" (C "|activation|") ". 如果" (C "|activation|") "是另一个进程中的一个活动, 那么调用"
            (C "AGAIN") "的进程会将函数" (C "|f|") "应用于它被恢复执行时所带的值. 如果可选参数" (C "|f|")
            "没有出现, 并且" (C "|activation|") "定义于另一个进程之中, 那么调用" (C "AGAIN")
            "的进程就被终止. 在" (C "|activation|") "的所有声明都被处理之前, 执行" (C "<AGAIN |activation|>")
            "是非法的.")
         (Cb "
<prog foo []
  <print 1>
  <again .foo>>
")
         (P "打印" (C "1") ", 然后打印" (C "1") ", 打印" (C "1") ", 等等.")
         (Cb "
<prog bar [[a <again .bar>] [b 3]]
  <print (you can't get here)>>
")
         (P "导致一个错误."))
   (Proc "<FAIL>"
         "在匹配中产生一个简单失败.")
   (Proc "<FAIL |message|>"
         "导致一个失败, 带有要向上报告的一个" (C "|message|") ". 带有消息的失败只能被函数" (C "FAILPOINT")
         "捕获, 上面已经解释过它了.")
   (Proc "<FAIL |message| |place| |f|>"
         "产生一个到" (C "|place|") "的失败, 然后从那里产生一个带有" (C "|message|") "的失败. " (C "|place|")
         "可以是一个进程, 也可以是一个活动. 函数" (C "|f|")
         "被应用于因被另一个进程恢复执行而接收到的任何参数. 例如, 在一个活动为" (C "|a|")
         "并且是以模式导向的调用来调用的函数内部深处, 执行" (C "<fail ¬\"caller\" |a|>")
         "会示意不应该再尝试其他备选的函数.")))
