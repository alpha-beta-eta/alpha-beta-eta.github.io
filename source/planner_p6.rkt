#lang racket
(provide planner_p6)
(require "planner_defs.rkt")
;(Ev "代码" "结果") 代码求值为结果. (Is "代码" "结果") 代码是结果.
(define (Ev x y) (P (C x) "求值为" (C y) "."))
(define (Is x y) (P (C x) "是" (C y) "."))
(define planner_p6
  (list
   (SSec "4.5.1.2" "数据函数")
   (SSec "4.5.1.2.1" "专门函数")
   (SSec "4.5.1.2.1.1" "结构函数")
   (Proc "<STRUCTURE? |x|>"
         "为真, 仅当" (C "|x|") "的存储类型是向量, 列表, 栈, 环或者节点."
         (Cb "
<define structure?
  <function [x]
    <rule [] <storage .x>
      [<either
         vector
         list
         stack
         ring
         node>
       ¬\"true\"]
      ¬\"else\"
      <>>>>
"))
   (Proc "<EMPTY? |x|>"
         "为真, 仅当" (C "|x|") "是一个空结构."
         (Cb "
<define empty?
  <function [x]
    <and?
      <structure? .x>
      <==? <length .x> 0>>>>
"))
   (Proc "<MONAD? |x|>"
         "为真, 仅当" (C "|x|") "是不可分解的. 换言之, " (C "|x|") "不是一个结构, 或者它是空的."
         (Cb "
<define monad?
  <function [x]
    <or?
      <not? <structure? .x>>
      <empty? .x>>>>
"))
   (Proc "<CLOSURE |procedure| |free-variables|>"
         "返回" (C "|procedure|") "的闭包, 其中自由变量绑定到构造闭包之时它们所具有的值. "
         (C "CLOSURE") "原语允许过程拥有自有变量. 它们使得我们能够轻易地构造诸如GPS中的那种生成器."
         (P "函数" (C "twice") "将接受一个函数" (C "f") "作为参数, 并返回一个将" (C "f")
            "应用于其参数两次的函数.")
         (Cb "
<define twice
  <function [f]
    <closure <function [x] <.f <.f .x>>> f>>>
")
         (Cb "
<<prog [[x 3]]
   <<closure <function [] .x> x>>>>
")
         (P "求值为" (C "3") ".")
         (Cb "
<prog [a [b 1]]
  <_ :a <closure <function [] .b> b>>
  <_ :b 2>
  <.a>>
")
         (P "求值为" (C "1") ".")
         (Cb "
<prog [[x 4]]
  <prog [[y <closure <function [] .x> x>]
         [x 0]]
    <.y>>>
")
         (P "求值为" (C "4") ". {译注: 第一个和第三个例子中的声明, 原文分别写作" (C "[x 3]") "和" (C "[x 4]")
            ", 应为笔误. 另外, 第一个例子的尖括号似乎多了一层.}")
         (P "设我们想要将一个生成器" (C "|f|") "定义为" (C "<elements |x|>") ", 使得每次对" (C "<|f|>")
            "求值时, 它都返回" (C "|x|") "的一个新元素.")
         (Cb "
<define elements
  <function [x]
    <closure
      <function []
        <prog [[next <1 .x>]]
          <chop x>
          .next>>
      x>>>
")
         (P "现在如果我们求值:")
         (Cb "
<prog [[f <elements (a b c)>]]
  <print <.f>>
  ;\"a is printed\"
  <print <.f>>
  ;\"b is printed\">
"))
   (Proc "<REST |x| |n| +not-found+>"
         "返回取" (C "|x|") "的剩余部分" (C "|n|") "次的结果. 如果无法取" (C "|x|") "的剩余部分" (C "|n|")
         "次, 那么就对" (C "+not-found+") "求值."
         (Ev "<rest [a 4 d f] 2>" "[d f]")
         (Is "<1 <rest <node [1 a] [2 b]>>>" "b")
         (Is "<rest <rest [a 4 d f] 2> -1>" "[4 d f]")
         (P "如果" (C "|n|") "是正的, 那么" (C "<rest <rest |x| |n|> <- |n|>>") "要么是错误, 要么等同于" (C "|x|")
            ". 带有负的" (C "|n|") "的函数" (C "REST") "只可以应用于元组指针, 向量指针和节点指针. 它不可以应用于列表指针."))
   (Proc "<GET |indicator| |object| +not-found+>"
         "返回" (C "|object|") "在" (C "|indicator|") "之下的值, 如果这样的值存在的话. 否则, 它返回"
         (C "not-found") "的值. 整数指示符具有特殊的性质, 使得几乎可以互换地用列表, 向量和节点来构成结构. 表达式"
         (C "<|integer| |object| +not-found+>") "是" (C "<GET |integer| |object| +not-found+>") "的缩写."
         (Ev "<3 (a b c)>" "c")
         (Is "<-1 <rest [a b c d] 3>>" "b")
         (Is "<2 <rest <node [foo 1] [3 a] [2 b]>>>" "a")
         (Ev "<2 [a (b c) d]>" "(b c)")
         (Ev "<get foo <node [foo 1] [4 a]>>" "1"))
   (Proc "<GET!-NO-monitor |indicator| |object| +not-found+>"
         "与" (C "get") "完全类似, 只是" (C "|object|") "之下弧名为" (C "|indicator|") "的位置的监视不会被触发.")
   (Proc "<WAIT-GET |indicator| |object|>"
         "类似于" (C "GET") ", 只是如果" (C "|object|") "在" (C "|indicator|") "之下还没有任何东西, 那么进程将被挂起, 直到有某个东西被"
         (C "PUT") "到" (C "|object|") "的" (C "|indicator|") "之下.")
   (Proc "<AT |i| |o| +not-found+>"
         "返回对象" (C "|o|") "的指示符" (C "|i|") "之下的值的位置."
         (Ev "<putloc <at 2 [a 4]> 8>" "[a 8]"))
   (Proc "<AT |o|>"
         "在" (C "|o|") "是原子时是指向标识符" (C "|o|") "的值的定位符, 在" (C "|o|") "是列表时是指向" (C "|o|")
         "的剩余部分的定位符.")
   (Proc "<ARC |o| |indicator| +not-found+>"
         "是从对象" (C "|o|") "出发的名为" (C "|indicator|") "的弧, 如果存在这样的弧的话. 否则, 就对"
         (C "+not-found+") "求值.")
   (Proc "<INITIAL |o| +not-found+>"
         "是对象" (C "|o|") "的初始节点弧, 如果它有的话. 否则, 它返回" (C "+not-found+") "的值.")
   (Proc "<NEXT |x| +not-found+>"
         "返回对象" (C "|o|") "的" (C "|x|") "之后的下一条弧, 如果存在的话. 否则, 它返回" (C "+not-found+") "的值.")
   (Proc "<END? |o|>"
         "为真, 仅当" (C "|o|") "是一个没有叶子从其引出的末端节点.")
   (Proc "<LAST? |x|>"
         "为真, 仅当" (C "|x|") "是节点的最后一条弧.")
   (Proc "<INDICATOR |x|>"
         "是弧" (C "|x|") "的指示符."
         (Is "<indicator <initial <node [a 3] [4 \"r\"]>>>" "a"))
   (Proc "<HEAD |x|>"
         "是弧" (C "|x|") "的头部的对象."
         (Is "<head <arc <put 3 [larger 2] [smaller 4]> smaller>>" "3"))
   (Proc "<TAIL |x|>"
         "是弧" (C "|x|") "的尾部的对象."
         (Is "<tail <arc <node [a 3] [4 \"r\"]> a>>" "3"))
   (Proc "<LOCATIVE |x|>"
         "是存放弧" (C "|x|") "末端的对象的位置.")
   (Proc "<COPY |x|>"
         "将完全地复制" (C "|x|") ".")
   (Proc "<==? |x| |y|>"
         "为真, 仅当" (C "|x|") "和" (C "|y|") "是同一个对象.")
   (Proc "<=? |x| |y|>"
         "为真, 仅当" (C "|x|") "和" (C "|y|") "作为结构打印出来是相同的."
         (Cb "
<define =?
  <function equal [x y]
    <equal1 .x .y .equal>>>

<define equal1
  <function equal1 [x y equal]
    <cond
      [<or? <monadic? .x> <monadic? .y>>
       <cond
         [<==? .x .y>
          ¬\"true\"]
         [¬\"else\"
          <.equal <>>]>]
      [<==? <type .x> <type .y>>
       <repeat []
         <cond
           [<empty? .x>
            <cond
              [<empty? .y>
               <.equal1 ¬\"true\">]
              [¬\"else\"
               <.equal <>>]>]
           [<empty? .y>
            <.equal <>>]>
         <prog out []
           <equal1
             <1 .x
                <cond
                  [<has? 1 .y>
                   <.equal <>>]
                  [¬\"else\"
                   <.out>]>>
             <1 .y
                <.equal <>>>
             .equal>>
         <chop x>
         <chop y>>]
      [¬\"else\"
       <.equal <>>]>>>
"))
   (Proc "<SIMILAR? |x| |y|>"
         "为真, 仅当" (C "|x|") "和" (C "|y|") "在它们各自的正的指示符之下具有相似的值. 例如, "
         (C "(3 \"a4\" [!\"a])") "相似于" (C "[3 (!\"a !\"4) \"a\"]") "."
         (Cb "
<define similar?
  <function sim [x y]
    <similar1 .x .y .sim>>>

<define similar1
  <function sim1 [x y sim]
    <cond
      [<or? <monadic? .x> <monadic? .y>>
       <cond
         [<=? .x .y>
          ¬\"true\"]
         [¬\"else\"
          <.sim <>>]>]
      [¬\"else\"
       <repeat []
         <cond
           [<empty? .x>
            <cond
              [<empty? .y>
               <.sim1 ¬\"true\">]
              [¬\"else\"
               <.sim <>>]>]
           [<empty? .y>
            <.sim <>>]>
         <prog out []
           <similar1
             <1 .x
                <cond
                  [<has? 1 .y>
                   <.sim <>>]
                  [¬\"else\"
                   <.out>]>>
             <1 .y
                <.sim <>>>
             .sim>>
         <chop x>
         <chop y>>]>>>
")
         (P "{译注: " (C "similar?") "的定义中的" (C "similar1") ", 原文写作" (C "simlar1") ", 应为笔误.}"))
   (Proc "<ISOMORPHIC? |x| |y|>"
         "为真, 仅当" (C "|x|") "和" (C "|y|") "作为图是同构的."
         (Cb "
<define isomorphic?
  <function iso [x y]
    <iso1 .x .y .iso>>>

<define iso1
  <function [x y iso]
    <cond
      [<==? <type .x> <type .y>>
       <prog out []
         <sub-iso1
           <initial
             .x
             <.out>
             ;\"if .x has no arcs then exit .out\">
           .y
           .iso>>
       <prog out []
         <sub-iso1
           <initial
             .y
             <.out>>
           .x
           .iso>>
       ¬\"true\"]
      [¬\"else\"
       <.iso1 <>>]>>>

<define sub-iso1
  <function sub-iso-n [x-arc y iso]
    <repeat []
      <iso1
        <tail .x-arc>
        <get <indicator .x-arc>
             .y
             <.iso <>>
             ;\"if .y does not have a arc with
               <indicator .x-arc> then,
               exit .iso with <>\">
        .iso>
      <_ :x-arc
         <next
           .x-arc
           <.sub-iso-n>
           ;\"exit .sub-iso-n if there are no
             more x-arcs\">>>>>
")
         (P "{译注: " (C "sub-iso1") "末尾赋值的目标" (C ":x-arc") ", 原文写作" (C ".x-arc") ", 应为笔误.}"))
   (Proc "<PUT!-PERSISTENT |object| -properties->"
         "将性质放到" (C "|object|") "上. 形式为" (C "[|indicator| |v|]") "的性质将值" (C "|v|") "放到"
         (C "|indicator|") "之下. 形式为" (C "[|indicator|]") "的性质从对象中删除" (C "|indicator|")
         ". 整数指示符具有特殊的性质, 使得几乎可以互换地用列表, 向量和节点来构成结构."
         (Ev "<put <node [a 4] [3.5 c]> [a b] [3.5] [[e] 9]>" "#node [[a b] [[e] 9]]")
         (Ev "<put (a 4) [1 \"c\"]>" "(\"c\" 4)")
         (P "性质可以放到MATCHLESS的任何数据类型上. 例如, " (C "<put 3 [size small]>") "将值" (C "small")
            "放到定点数" (C "3") "的指示符" (C "size") "之下. 将任意一份数据与任意另一份数据关联起来的能力是非常有用的. "
            "例如, Gerry Sussman曾指出注释可以用这种方式实现. 一个表达式已经被化简到了何种程度也可以记录下来. 例如, 我们可以用"
            (C "<put '<+ 3 4> [simplified canonically]>") "来表明" (C "'<+ 3 4>") "已经被规范地化简了."))
   (Proc "<PUT!-TENTATIVE |object| -properties->"
         "与" (C "PUT") "完全类似, 只是" (C "|object|") "的性质会在回溯时恢复.")
   (Proc "<PUT!-NO-MONITOR |object| -properties->"
         "与" (C "PUT!-PERSISTENT") "完全类似, 只是相应位置的监视不会被触发.")
   (Proc "<PUTREST!-PERSISTENT |x| |y| |n| +not-found+>"
         "将列表" (C "<rest |x| |n|>") "的" (C "REST") "改变为" (C "|y|") ", 其中" (C "|y|") "必须是一个列表. 如果"
         (C "<rest |x| <+ |n| 1>>") "不是一个列表, 那么就对" (C "+not-found+") "求值."
         (Ev "<putrest (3 a) (4 5)>" "(3 4 5)"))
   (Proc "<PUTREST!-TENTATIVE |x| |y| |n| +not-found+>"
         "与" (C "PUTREST") "完全类似, 只是" (C "|x|") "会在回溯时恢复."
         (Cb "
<define putrest!-tentative
  <function [x ¬\"optional\"
             [y ()]
             [n 0]
             [not-found !'<error>]]
    <failpoint [[save <rest .x .n>]]
      <putrest .x .y .n .not-found>
      [¬\"optional\"]
      <putrest .x .save .n>>>>
"))
   (Proc "<CHOP!-PERSISTENT |x| |n| +not-found+>"
         "将标识符" (C "|x|") "赋值为取其当前值的剩余部分" (C "|n|") "次的结果. 函数" (C "CHOP")
         "是在MITRE为LISP的一个变体而发明的."
         (Cb "
!%<block (<oblist chop!-> <oblist>)>
<define chop
  <function ['x
             ¬\"optional\"
             [n 1]
             ['not-found '<error>]]
    <_ :.x
       <rest ..x .n .not-found>>>>
!%<end-block>
")
         (Cb "
<prog [[v (1 2)]]
  <chop v>>
")
         (P "求值为" (C "(2)") "."))
   (Proc "<CHOP!-TENTATIVE |x| |n| +not-found+>"
         "类似于" (C "CHOP") ", 只是其结果会在回溯时被撤销. {译注: 原文此处写作" (Q "are not undone")
         " (不会被撤销), 应为笔误.}"
         (Cb "
!%<block (<oblist chop!-> <oblist>)>
<define chop
  <function ['x
             ¬\"optional\"
             [n 1]
             ['not-found '<error>]]
    <_ _.x <rest ..x .n .not-found>>>>
!%<end-block>
"))
   (Proc "<LENGTH |x|>"
         "返回" (C "|x|") "的值的长度."
         (Ev "<length (a b c)>" "3")
         (Cb "
<define length
  <function ln [x]
    <for [[n 0]]
         [[¬\"in\" <?> .x]
          [¬\"final\" <.ln .n>
           ;\"exit .ln with .n\"]]
      <inc n>>>>
")
         (P "{译注: 原文中" (C "for") "的第二个向量的右方括号位于" (C "<inc n>") "之后, 应为笔误.}"))
   (Proc "<INDEX |x|>"
         "返回" (C "|x|") "的剩余索引. 函数" (C "INDEX") "只对向量和节点有定义."
         (Is "<index <rest <rest [a e !\"e e f g] 2> 3>>" "5"))
   (Proc "<TOP |x| |n| +not-found+>"
         "是" (C "<REST |x| <- |n| <INDEX |x|>> +not-found+>") ".")
   (Proc "<BOTTOM |x| |n| +not-found+>"
         "是" (C "<REST |x| <- <LENGTH |x|> |n|> +not-found+>") ".")
   (Proc "<UNIQUIZE |value|>"
         "返回一个指向" (C "|value|") "的唯一副本的指针. 函数" (C "UNIQUIZE") "可以用来在计算中节省空间和时间. 表达式"
         (C "<UNIQUIZE |value|>") "可以缩写为" (C "!¬|value|") ". 函数" (C "UNIQUIZE") "归功于Peter Bishop."
         (Is "<uniquize \"efg\">" "¬\"efg\"")
         (Is "<uniquize (a !\"b [\"e\" 3])>" "¬(a !\"b ¬[¬\"e\" 3])")
         (Cb "
<prog [[x [a b c]]]
  <==?
    <uniquize .x>
    <uniquize <copy .x>>>>
")
         (P "为真."))
   (Proc "<UNIQUELY? |x|>"
         "为真, 仅当" (C "|x|") "是" (C "|x|") "的一个唯一创建的副本, 即" (C "<==? |x| <UNIQUIZE |x|>>") ".")
   (Proc "<INCREASING? -elements->"
         "为真, 仅当" (C "-elements-") "是按照唯一表达式上的全序以递增的次序排列的.")
   (Proc "<SUBSTITUTE |x| |pattern| |z|>"
         "用" (C "|x|") "的值代换" (C "|z|") "中所有匹配" (C "|pattern|") "的表达式."
         (Ev "<substitute a !=atom (1 (x z))>" "(a (a a))")
         (Cb "
!%<block (<oblist substitute!-> <oblist>)>

<define substitute
  <function [x 'p z]
    <subst
      .x
      <eval !'<actor [] .p>>
      .z>>>

<define subst
  <function [x p z]
    <rule [] .z
      [<.p>
       .x]
      [<monadic>
       .z]
      [<linear {?}>
       <<type .z>
        <subst .x .p <1 .z>>
        {subst .x .p <rest .z>}>]
      [<?>
       .z]>>>

!%<end-block>
"))
   (Proc "<MEMBER? |pat| |struc|>"
         "是" (C "|struc|") "的首个元素匹配" (C "|pat|") "的尾部, 如果存在这样的尾部的话, 否则是" (C "<>") "."
         (Ev "<member? !=atom [3 4.5 (a) b 6 c]>" "[b 6 c]")
         (Cb "
!%<block (<oblist member?> <oblist>)>

<define member?
  <function ['p s]
    <member1
      <eval !'<actor [] .p>>
      .s>>>

<define member1
  <function out [p s]
    <repeat []
      <cond
        [<is <empty> .s>
         <.out <>>]
        [<is <.p> <1 .s>>
         <.out .s>]>
      <chop s>>>>

!%<end-block>
")
         (P "{译注: 最后一行原文写作" (C "!%<endblock>") ", 应为笔误.}"))
   (SSec "4.5.1.2.1.1.1" "列表")
   (Proc "<LIST!-CONSTRUCTOR -values->"
         "构造一个由" (C "-values-") "构成的列表. 它等价于" (C "(-values-)") ".")
   (SSec "4.5.1.2.1.1.2" "向量")
   (P "任何包围在" (Q (C "(")) "和" (Q (C ")")) "之内的表达式求值为一个列表. 任何包围在" (Q (C "[")) "和" (Q (C "]"))
      "之内的表达式求值为一个向量.")
   (Proc "<IVECTOR |n| |fcn|>"
         "创建一个隐式向量, 其长度为" (C "|n|") "的值, 其条目" (C "i") "初始化为" (C "<|fcn| i>") "."
         (Cb "
<define ivector
  <product vector vector [n f]
    [[i <thru 1 .n>] [<.f .i>]]>>
")
         (Cb "
<ivector
  3
  <function [i] .i>>
")
         (P "求值为" (C "[1 2 3]") "."))
   (Proc "<ITUPLE |n| |fcn|>"
         "创建一个确定元组, 其长度为" (C "|n|") "的值, 其条目" (C "i") "初始化为" (C "<|fcn| i>")
         ". 确定元组只能作为声明中标识符的初始值, 作为确定元组的元素, 或者作为函数的参数而创建.")
   (Proc "
<INDEFINITE type [-declarations-]
            [-for-specifications-
             [¬\"EXIT\" |out-name|]
             [¬\"ADJOIN\" |expression|]]
  -body->
"
         "创建一个不定元组, 办法是建立一个for循环, 元组的元素在其中逐个生成, 使得条件得到满足. "
         "不定元组只能作为声明中标识符的初始值, 作为确定元组的元素, 或者作为函数的参数而创建. "
         "不定元组是传递在运行时递增地生成的参数的一种好办法. 在" (C "-declarations-") "中不可以声明元组. 对"
         (C "<.|out-name|>") "求值将导致" (C "INDEFINITE") "带着所生成的元组返回."
         (Cb "
<indefinite
  [[!=fix [i 1]]]
  ;\"declare i to be a fixed point
    number initialized to 1\"
  [[¬\"inc\" i ¬\"thru\" .n]
   ;\"increment i thru .n\"
   [¬\"adjoin\" .i]
   ;\"each time through the loop adjoin the value
     of i to the tuple\"]
  ;\"the body of the loop is empty\">
")
         (P "求值为" (C "[1 2 3 4]") ", 如果标识符" (C "n") "具有值" (C "4") "."))
   (Proc "<UNSHARE |x| |tail-of-x|>"
         "在顶层创建" (C "|x|") "的值的一个副本. " (C "|tail-of-x|") "的值必须能够由" (C "|x|")
         "的值通过反复应用函数" (C "REST") "而得到. 函数" (C "UNSHARE") "的值与其参数是相等的, 但并不是同一的."
         (Ev "<unshare [1 x (y 2.0)]>" "[1 x (y 2.0)]")
         (Cb "
<prog [[!=vector [x [a (4)]]]]
  <is? <== <2 .x>> <2 <unshare .x>>>>
")
         (P "求值为真."))
   (Proc "<VECTOR!-CONSTRUCTOR -values->"
         "构造一个由" (C "-values-") "构成的向量. 它等价于" (C "[-values-]") ".")
   (SSec "4.5.1.2.1.1.3" "字符串")
   (Proc "<STRING!-CONSTRUCTOR -values->"
         "构造一个由" (C "-values-") "构成的字符串."
         (Cb "
<string
  \"Run\"
  \" \"
  \"Dick\"
  \" \"
  \"run\"
  !\".>
")
         (P "求值为" (C "\"Run Dick run.\"") "."))
   (SSec "4.5.1.2.1.1.4" "图")
   (Proc "<NODE!-CONSTRUCTOR -properties->"
         "构造一个具有" (C "-properties-") "的节点.")
   (Proc "<SHARE |node| |indicator| |locative|>"
         "将使得" (C "|node|") "的" (C "|indicator|") "之下的位置与位置" (C "|locative|") "共享. 函数" (C "SHARE")
         "归功于Peter Bishop.")
   (SSec "4.5.1.2.1.1.5" "类")
   (Proc "<CLASS!-CONSTRUCTOR -elements->"
         "将构造一个具有" (C "-elements-") "的类.")
   (SSec "4.5.1.2.1.2" "原子")
   (Proc "<ATOM!-CONSTRUCTOR |string|>"
         "是根oblist上打印名为" (C "|string|") "的原子.")
   (Proc "<ATOM!-CONSTRUCTOR |string| |path| +not-found+>"
         "是oblist的路径" (C "|path|") "中打印名为" (C "|string|") "的原子. 如果可选参数" (C "+not-found+")
         "没有出现, 并且" (C "|path|") "上没有打印名为" (C "|string|") "的原子, 那么就在" (C "<1 |path|>")
         "中创建一个新的原子.")
   (Proc "<PNAME |atom|>"
         "是" (C "|atom|") "的打印名, 它是一个唯一的字符串."
         (Is "<pname hello!-dolly!->" "¬\"hello\""))
   (SSec "4.5.1.2.1.3" "字和数函数")
   (Proc "<BITS |s| |p|>"
         "定义一个" (C "|s|") "位的字段, 它距离字的右端" (C "|p|") "位.")
   (Proc "<SIGNED-BITS |s| |p|>"
         "定义一个" (C "|s|") "位的带符号字段, 它距离字的右端" (C "|p|") "位.")
   (Proc "<BYTE |s| |p| |e|>"
         "返回一个字节指针, 它指向" (C "|e|") "所指向的字中距离右端" (C "|p|") "位的" (C "|s|") "位字节.")
   (Proc "<INC!-PERSISTENT |var| |delta|>"
         "将标识符" (C "|var|") "的值增加" (C "|delta|") ", 并将结果存储在" (C "|var|") "之中. " (C "INC")
         "的体将被放入一个单独的词法块之中, 以使标识符冲突不会发生."
         (Cb "
!%<block (<oblist inc!-> <oblist>)>
<define inc
  <function ['x]
    <_ :.x <+ ..x 1>>>>
!%<end-block>
"))
   (Proc "<INC!-TENTATIVE |var| |delta|>"
         "类似于" (C "INC") ", 只是" (C "|var|") "会在回溯时恢复. {译注: 原文此处将" (C "INC") "写作" (C "DEC")
         ", 应为笔误.}"
         (Cb "
!%<block (<oblist inc!-> <oblist>)>
<define inc!-tentative
  <function ['x]
    <_ _.x <+ ..x 1>>>>
!%<end-block>
"))
   (Proc "<DEC!-PERSISTENT |var| |delta|>"
         "将标识符" (C "|var|") "的值减少" (C "|delta|") ", 并将结果存储在" (C "|var|") "之中."
         (Cb "
!%<block (<oblist dec!-> <oblist>)>
<define dec
  <function ['x]
    <_ :.x <- ..x 1>>>>
!%<end-block>
"))
   (Proc "<DEC!-TENTATIVE |var| |delta|>"
         "类似于" (C "DEC") ", 只是" (C "|var|") "会在回溯时恢复."
         (Cb "
!%<block (<oblist dec!-> <oblist>)>
<define dec!-tentative
  <function ['x]
    <_ _.x <- ..x 1>>>>
!%<end-block>
"))
   (Proc "<ASCENDING? -elements->"
         "为真, 仅当" (C "-elements-") "处于升序. 函数" (C "ASCENDING?") "归功于Gordon Benedict."
         (Cb "
<define ascending?
  <function out [¬\"rest\" x]
    <cond
      [<is? <empty> .x>
       <.out ¬\"true\">]
      [¬\"else\"
       <repeat []
         <cond
           [<is? <empty> <rest .x>>
            <.out ¬\"true\">]
           [<not? <is?
                    <greater <1 .x>>
                    <2 .x>>>
            <.out <>>]>
         <chop x>>]>>>
"))
   (Proc "<DESCENDING? -elements->"
         "为真, 仅当" (C "-elements-") "处于降序.")
   (Proc "<IDIVIDE |dividend| -divisors->"
         "计算" (C "|dividend|") "除以" (C "-divisors-") "的" (C "|quotient|") "和" (C "|remainder|") "."
         (Ev "[a !{idivide 7 3!} 69]" "[a 2 1 69]")
         (Cb "
<call
  <idivide 11 4>
  <function [q r]
    <print .q>
    <print .r>>>
;\"prints 2 and then prints 3\"
"))
   (Proc "<+ -numbers->"
         "是" (C "-numbers-") "的和."
         (Is "<+ 3 4 -5>" "2"))
   (Proc "<* -numbers->"
         "是" (C "-numbers-") "的积."
         (Is "<* 5 6>" "30"))
   (Proc "<ABS |n|>"
         "是" (C "|n|") "的绝对值."
         (Is "<abs -3>" "3"))
   (Proc "<EXPT |base| |exponent|>"
         "是取幂."
         (Is "<expt 2 3>" "8"))
   (Proc "<- |subtrahend| -subtractors->"
         "是" (C "|subtrahend|") "减去" (C "-subtractors-") "."
         (Is "<- 3 2>" "1")
         (Is "<- -5>" "5")
         (Is "<- 3 9>" "-6"))
   (Proc "</ |dividend| -divisors->"
         "是" (C "|dividend|") "除以" (C "-divisors-") "所得的浮点数."
         (P (C "</ 4>") "是" (C ".25") ". {译注: 原文此处写作" (C ".5") ", 应为笔误.}")
         (Is "</ 12 3>" "4.0")
         (Is "</ 3 2>" "1.5")
         (Is "</ 30 2 5>" "3.0"))
   (Proc "<MAX -values->"
         "是" (C "-values-") "的最大值."
         (Is "<max -3 <+ 4 .1> 4>" "4.1"))
   (Proc "<MIN -values->"
         "是" (C "-values-") "的最小值.")))
