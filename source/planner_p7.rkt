#lang racket
(provide planner_p7)
(require "planner_defs.rkt")
(define planner_p7
  (list
   (SSec "4.5.1.2.1.4" "代数")
   (Proc "<!+ -terms->"
         "构造诸项的和."
         (Cb "
<!+ '<* <expt x 2> 3>
    3
    '<* 2 x>
    '<* 4 x>
    4
    '<expt x 2>>
")
         "求值得到"
         (Cb "
<+ 7
   <* 6 x>
   <* 4 <expt x 2>>>
"))
   (Proc "<!* -factors->"
         "构造诸因子的积."
         (Cb "<!* 3 <!+ x 2> <!+ x -2> x>")
         "求值得到"
         (Cb "
<+ <* 3 <expt x 3>>
   <* -12 x>>
"))
   (SSec "4.5.1.2.1.5" "定位符")
   (Proc "<IN |location|>"
         "返回" (C "|location|") "的内容作为其值."
         (P (C "<prog [[x 1]] <in <at x>>>") "求值得到" (C "1") "."))
   (Proc "<GENLOC |x|>"
         "生成一个新的位置 (它不在栈上), 其中存放着" (C "|x|") "的位置."
         (P (C "<in <genloc 3>>") "求值得到" (C "3") "."))
   (Proc "<PUTLOC!-PERSISTENT |location| |value|>"
         "将" (C "|value|") "存储到" (C "|location|") "中, 并返回" (C "|value|")
         ". 它等价于" (C "<_ <smash |location|> |value|>") "."
         (P (C "<prog [x] <putloc <at x> 1>>") "将" (C "x") "赋值为" (C "1") "."))
   (Proc "<PUTLOC!-TENTATIVE |location| |value|>"
         "与" (C "PUTLOC") "完全一样, 只不过" (C "|location|") "在回溯时会被恢复."
         (Cb "
<define putloc!-tentative
  <function [location value]
    <failpoint
      [[save <in .location>]]
      <putloc .location .value>
      [¬\"optional\"]
      <putloc .location .save>>>>
"))
   (Proc "<VALUE |theta| |bindings|>"
         "是作为" (C "|theta|") "的值的那个标识符的值."
         (Cb "
<prog [[¬\"special\" [x 1]] [y .x]]
  <value .y>>
")
         "求值得到" (C "1") ".")
   (SSec "4.5.1.2.1.6" "栈")
   (P "栈遵循后进先出的存储规矩.")
   (Proc "<STACK +checker+>"
         "返回一个新创建的栈的名字, 该栈用于存储符合" (C "+checker+") "的元素.")
   (Proc "<PUSH |stack| -values->"
         "将" (C "-values-") "压入" (C "|stack|") ". " (C "PUSH") "的值是" (C "|stack|") ".")
   (Proc "<POP |stack| |number| +not-found+>"
         "从" (C "|stack|") "中弹出" (C "|number|") "个元素, 并将其作为" (C "POP")
         "的诸值返回. 元素出栈的顺序与其入栈的顺序相反."
         (Cb "
(1 !{pop
       <push <stack> a b c d>
       3!})
")
         "求值得到" (C "(1 d c b)") ". {译注: 原文此处的" (C "3") "写作" (C "e") ", 应为笔误.}")
   (SSec "4.5.1.2.1.7" "环")
   (P "元素可以从环的任意一端插入和移除.")
   (Proc "<RING +checker+>"
         "返回一个新创建的环的名字, 该环用于存储适当类型的元素.")
   (Proc "<FRONT |ring| |number| +not-found+>"
         "返回" (C "|ring|") "前端的" (C "|number|") "个元素.")
   (Proc "<REAR |ring| |number| +not-found+>"
         "返回" (C "|ring|") "后端的" (C "|number|") "个元素.")
   (Proc "<INSERT-FRONT |ring| -values->"
         "将" (C "-values-") "插入到" (C "|ring|") "的前端.")
   (Proc "<INSERT-REAR |ring| -values->"
         "将" (C "-values-") "插入到" (C "|ring|") "的后端.")
   (Proc "<DELETE-FRONT |ring| |number| +not-found+>"
         "从" (C "|ring|") "的前端删除" (C "|number|") "个元素, 并返回它们."
         (P (C "[a !{delete-front <insert-rear <ring> 1 2 3> 2!} b]") "是" (C "[a 1 2 b]") ".")
         (P (C "[a !{delete-rear <insert-rear <ring> 1 2 3> 2!} b]") "是" (C "[a 3 2 b]") "."))
   (Proc "<DELETE-REAR |ring| |number| +not-found+>"
         "从" (C "|ring|") "的后端删除" (C "|number|") "个元素, 并返回它们.")
   (SSec "4.5.1.2.1.8" "字符")
   (Proc "<CHARACTER>" "匹配任意的字符.")
   (Proc "<LOWER>" "匹配二十六个小写字母字符中的任意一个.")
   (Proc "<UPPER>" "匹配二十六个大写字母字符中的任意一个.")
   (Proc "<DIGIT>" "匹配任意的数字字符.")
   (Proc "<ALPHABETIC>"
         "匹配任意的字母字符."
         (Cb "
<define alphabetic
  <actor [ ]
    <either <lower> <upper>>>>
"))
   (SSec "4.5.1.2.1.9" "输入输出")
   (P "{译注: 原文此节的编号也是4.5.1.2.1.8, 与上一节重复; 论文的目录没有列出" (Q "字符")
      "这一节, 而将本节编号为4.5.1.2.1.8.}")
   (P "输入输出通过通道进行. 读入的原子名在称为oblist的目录中查找.")
   (Proc "<CHANNEL |direction| |place| |place-dependent|>"
         "返回一个通往所指名的" (C "|place|") "的, 具有所指定的" (C "|direction|")
         "的通信通道. " (C "|direction|") "可以是" (C "¬\"READ\"") "或者" (C "¬\"PRINT\"") ".")
   (Proc "<CLOSE -channels->"
         "终止所指名的" (C "-channels-") "上的事务.")
   (Proc "<RESET -channel->"
         "重置" (C "|channel|") ".")
   (Proc "<PRINC |s| |channels|>"
         "按照字面打印" (C "|s|") " (它必须是字符串或者字符). 它既不在其两侧加上引号, 也不以其他方式转换"
         (C "|s|") ".")
   (Proc "<PRIN1 |x| [-channels-] |path| |print-table| |macro-table|>"
         "相对于" (C "|path|") "在诸输出通道上打印" (C "|x|") "的值, 并将其作为函数" (C "PRINT")
         "的值返回. 各种类型按照" (C "|print-table|") "中定义的打印函数来打印. 函数" (C "PRINT")
         "维护三个特殊标识符: " (C* "PATH!-PRINT" "TABLE!-PRINT" "MACROS!-PRINT") "和"
         (C "CHANNELS!-PRINT") ". {译注: 原文如此, 实际上列出了四个.} " (C "|print-table|") "必须是一个"
         (C "TYPE-VECTOR") ". " (C "|macro-table|") "必须是一个" (C "CHARACTER-VECTOR")
         ", 其条目为" (C* "¬\"NEVER\"" "¬\"BEGINING\"") "或者" (C "¬\"ALWAYS\"") "."
         (Cb "
!%<block (<oblist print!-> <oblist>)>
<define prin1
  <function [x ¬\"optional\"
             [¬\"special\" [channels .channels]]
             [¬\"special\" [path .path]]
             [¬\"special\" [table .table]]
             [¬\"special\" [macros .macros]]]
    <<getc <type .x> .table> .x>>>
!%<end-block>
")
         (P "向量的打印函数是:")
         (Cb "
<function out [y]
  <cond
    [<empty? .y>
     <princ \"[ ]\">
     <.out .y>]
    [¬\"else\"
     <princ !\"[
            ;\"print the open bracket which
              will be closed by ]\">
     <repeat [[x .y]]
       <prin1 <1 .x>>
       <chop x>
       <cond
         [<empty? .x>
          <princ
            ;\"close the [\"
            !\"]>
          <.out .y>]>
       <princ !\" >
       ;\"print a space\">]>>
"))
   (Proc "<PRINT |x| |path| |print-table| |channels|>"
         "打印一个回车换行, 打印" (C "|x|") ", 然后打印一个空格. " (C "|print-table|") "必须是一个"
         (C "TYPE-VECTOR") "."
         (Cb "
<define print
  <function [x ¬\"optional\"
             [¬\"special\" [path .path]]
             [¬\"special\" [table .table]]
             [¬\"special\" [channels .channels]]]
    <princ \" \">
    <prin1 .x>
    <princ \" \">>>
"))
   (Proc "<OBLIST>" "是根oblist.")
   (Proc "<OBLIST |trailer| +not-found+>"
         "是具有所指定的" (C "|trailer|") "的oblist. 如果可选参数" (C "+not-found+")
         "没有出现, 并且不存在具有" (C "|trailer|") "的oblist, 那么就创建一个.")
   (Proc "<TRAILER |atom|>"
         "是" (C "|atom|") "所在的oblist的名字. 根oblist上的原子的尾标是" (C "<>") ".")
   (Proc "<ON |string| |path|>"
         "返回" (C "|path|") "中第一个其上存在着打印名为" (C "|string|")
         "的原子的oblist, 如果有这样的oblist的话. 否则, 它返回" (C "<>") ".")
   (Proc "<LINK |atom| |path| |string|>"
         "在" (C "|path|") "的第一个元素上创建打印名为" (C "|string|") "的链接. 如果" (C "|path|")
         "上已经存在打印名为" (C "|string|") "的原子, 那么这是一个错误. " (C "|path|") "和"
         (C "|string|") "都是可选的."
         (Cb "
<prog [ ]
  <link top!-middle!-bottom
        (<oblist me!->)
        \"tmb\">
  tmb!-me>
")
         "求值得到" (C "top!-middle!-bottom") ".")
   (Proc "<BLOCK |path|>"
         "开始一个新的词法块, 其中原子在" (C "|path|") "上查找. 函数" (C "BLOCK") "归功于Jerry Sussman.")
   (Proc "<END-BLOCK>"
         "关闭当前的词法块, 将" (C "PATH!-READ") "恢复为其先前的值.")
   (Proc "<READCH |channel| +not-found+>"
         "从" (C "|channel|") "中移除下一个字符. 如果没有字符了, 那么就对" (C "+not-found+") "求值.")
   (Proc "<NEXTCH |channel| +not-found+>"
         "是" (C "|channel|") "中的下一个字符. " (C "NEXTCH") "不修改通道. 如果没有字符了, 那么就对"
         (C "+not-found+") "求值.")
   (Proc "<READ |channel| |path| +not-found+ |macros| |syntax|>"
         "返回输入" (C "|channel|") "中的下一个表达式, 其中不在" (C "|path|") "上的原子在"
         (C "|path|") "的第一个元素中创建. 宏字符由" (C "|macros|") "中的单参数函数定义, "
         (C "|macros|") "必须具有类型" (C "VECTOR-OF-CHARACTERS") ". 函数的参数是触发它的宏字符. "
         "每个字符的词法句法类由" (C "|syntax|") "定义, 它也必须是一个" (C "CHARACTER-VECTOR")
         ". 读取表的想法归功于John White. 如果通道上没有更多的表达式了, 那么就对" (C "+not-found+")
         "求值. 函数" (C "READ") "维护特殊的局部标识符"
         (C* "CHANNEL!-READ" "PATH!-READ" "NOT-FOUND!-READ" "MACROS!-READ") "和" (C "SYNTAX!-READ")
         ", 它从中获得适当的信息. " (C "READ") "的定义是:"
         (Cb "
!%<block (<oblist read!-> <oblist>)>

<define read
  <function [¬\"optional\"
             [¬\"special\" [channel .channel]]
             [¬\"special\" [path .path]]
             [¬\"special\"
              ['not-found
               '<error ¬\"end-of-file-reached\">]]
             [¬\"special\" [table .table]]
             [¬\"special\" [syntax .syntax]]]
    <prog loop [character]
      <_ :character <nextch>>
      ;\"let character be next character about
        to be read\"
      <cond
        [<is? <getc .character .syntax> ¬\"ignore\">
         <again .loop>]>
      <<getc <readch> .table> .character>>
    ;\"execute the read procedure associated
      with the first character\">>

!%<end-block>
"))
   (P "以下是为读取器预先定义的宏字符:")
   (Indent
    (P (C "#|type| |object|") "读取" (C "|object|") ", 然后试图将其转换为" (C "|type|")
       ". 例如, " (C "#complex [3 4]") "将会尝试把" (C "[3 4]") "转换为类型" (C "complex") ".")
    (P (C "!#FALSE") "是唯一的对象" (C "FALSE") ".")
    (P (C "!#NODE +rest-index+ [-properties-]") "是一个节点, 其中每个" (C "|property|")
       "都具有形式" (C "[|indicator| |value|]") ".")
    (P (C "!#PROPERTIES |object| [-properties-]") "是一个带有性质的对象, 其中每个" (C "|property|")
       "都具有形式" (C "[|indicator| |value|]") ".")
    (P (C "!#ARC [|object| |indicator|]") "是一条从" (C "|object|") "出发的, 名字为"
       (C "|indicator|") "的弧.")
    (P (C "!|character|") "读作单个字符. " (C "!") "充当不能直接输入的字符的转义.")
    (P (C "!!") "是感叹号字符. 这是输入字符" (C "!") "的唯一方法.")
    (P (C "%|form|") "读取" (C "|form|") ", 对其求值, 并将该值用作所读取的表达式. " (C "%")
       "宏归功于Chris Reeve.")
    (P (C "!%|form|") "读取" (C "|form|") ", 对其求值, 然后假装实际读取的是空字符串. " (C "!%")
       "宏归功于Chris Reeve. 宏字符" (C "!%") "使得我们能够在读取的同时产生副作用. 例如:")
    (Indent
     (P (C "!%<block |path|>") "致使读取器将后续的项读入" (C "|path|") ", 直到遇到与之匹配的"
        (C "!%<end-block>") "."))
    (P (C "$") "终止命令.")
    (P (C "\"|string|\"") "是一个字符串.")
    (P (C "!\"|character|") "是单个字符.")
    (P (C "¢|character|") "读取" (C "|character|") ", 就好像它不是特殊字符一样. 换言之, "
       (C "¢|character|") "对于字面读取器而言是一个普通的字母字符, 就好像"
       (C "<getc |character| |syntax|>") "是" (C "¬\"alphabetic\"") "一样.")
    (P (C "(-elements-)") "是一个列表. " (C "!\"(") "的读取函数是:")
    (Cb "
<function [c]
  ;\"the value will be a list\"
  <list
    {indefinite [x]
      ;\"construct a tuple of indefinite size
        made out of the values of x\"
      [[¬\"adjoin\" .x]
       [¬\"exit\" out]]
      <call
        <read>
        <function [¬\"rest\" t]
          <cond
            [<is? <length .t> 2>
             ;\"read has returned with
               two values\"
             <rule [ ] <1 .t>
               [;\"first of .t matches (\"
                !\")
                ;\"the first value is
                  a right paren\"
                <.out>]
               ¬\"else\"
               <error \"mismatched left\">>]
            [¬\"else\"
             <_ :x <1 .t>>]>>>}>>
")
    (P (C "!\")") "的读取函数是:")
    (Cb "
<function out [c]
  ;\"exit with two values so that any
    function which
    calls this one will know
    something is fishy\"
  <.out
    ;\"this should match (\"
    !\")
    <>>>
")
    (P (C "[-elements-]") "是一个向量.")
    (P (C "![-elements-!]") "是一个同质向量. 这个记号归功于Chris Reeve和Gerry Sussman.")
    (P (C "<-elements->") "是一个元素形式.")
    (P (C "{-elements-}") "是一个段形式.")
    (P (C "!{-elements-!}") "是一个多值段形式.")
    (P (C "||form|") "是" (C "#ALLOW-PARALLEL |form|") ".")
    (P (C "!||form|") "是" (C "#ESSENTIAL-PARALLEL |form|") ".")
    (P (C "|atom|!-") "强迫" (C "|atom|") "被读入到根oblist之中.")
    (P (C "|atom|!-|trailer|") "将" (C "|atom|") "读入到具有" (C "|trailer|")
       "的oblist之中. 如果键入以下内容:")
    (Cb "
<prog [ ]
  foo!-thesis!-
  bar!-preface!-thesis!-
  !%<block (<oblist preface!-thesis!->
            <oblist thesis!->)>
  (mumble hello!- foo bar 3 thesis preface)
  !%<end-block>>
")
    (P "那么它将求值得到")
    (Cb "
(mumble!-preface!-thesis
 hello
 foo!-thesis
 bar!-preface!-thesis
 3
 thesis
 preface!-thesis)
")
    (P (C "(-expressions- |element| ; |comment| -more-expressions-)") ". " (C "!\";") "的读取函数是:")
    (Cb "<function out [character] <.out !\"; <read>>>")
    (P (C "(-expressions- |element| !; |intent| -more-expressions-)") ". " (C "!\"!;") "的读取函数是:")
    (Cb "<function out [character] <.out !\"!; <read>>>"))
   (P "以下的前缀宏字符是预先定义的.")
   (Indent
    (P (C "'|expression|") "是" (C "<QUOTE |expression|>") ". " (C "'") "宏归功于John White. 字符"
       (C "'") "的读取函数是:")
    (Cb "<function [character] !'<quote <read>>>")
    (P (C "!'|form|") "是" (C "<SUPPRESS |form|>") ", 它抑制对" (C "|form|") "的调用. " (C "!\"!'")
       "的读取函数是:")
    (Cb "<function [character] !'<suppress <read>>>")
    (P (C "¬|value|") "是" (C "|value|") "的一个唯一的副本. " (C "!\"¬") "的读取函数是:")
    (Cb "<function [character] <uniquize <read>>>")
    (P (C "!¬|value|") "是" (C "<UNIQUIZE |value|>") ". " (C "!\"!¬") "的读取函数是:")
    (Cb "<function [character] !'<uniquize <read>>>")
    (P (C "!=|atom|") "是" (C "<OF-TYPE |atom|>") ".")
    (P (C "&|form|") "是" (C "<GATE |form|>") ".")
    (P (C "!t<-elements->") "是" (C "<TEMPORARY <-elements->>") ".")
    (P (C "!t{-elements-}") "是" (C "{TEMPORARY <-elements->}") ".")
    (P (C "!s<-elements->") "是" (C "<STRAIGHTEN <-elements->>") ".")
    (P (C "!s{-elements-}") "是" (C "{STRAIGHTEN <-elements->}") ".")
    (P (C "!p<-elements->") "是" (C "<PERSISTENT <-elements->>") ".")
    (P (C "!p{-elements-}") "是" (C "{PERSISTENT <-elements->}") ". 宏字符" (C* "!t" "!s") "和"
       (C "!p") "归功于Peter Bishop.")
    (P (C ".|identifier|") "是" (C "<VALUE |identifier|>") ".")
    (P (C "!.|identifier|") "是" (C "{VALUE |identifier|}") ".")
    (P (C ",|identifier|") "是" (C "<GLOBAL |identifier|>") ".")
    (P (C "!,|identifier|") "是" (C "{GLOBAL |identifier|}")
       ". {译注: 原文在这两条中都漏掉了" (C "|identifier|") "末尾的竖线.}")
    (P (C "_|identifier|") "是" (C "<ALTER!-TENTATIVE |identifier|>") ".")
    (P (C "!_|identifier|") "是" (C "{ALTER!-TENTATIVE |identifier|}") ".")
    (P (C ":|identifier|") "是" (C "<ALTER!-PERSISTENT |identifier|>") ".")
    (P (C "!:|identifier|") "是" (C "{ALTER!-PERSISTENT |identifier|}") ".")
    (P (C "?|identifier|") "是" (C "<GIVEN |identifier|>") ".")
    (P (C "!?|identifier|") "是" (C "{GIVEN |identifier|}") "."))
   (SSec "4.5.1.2.2" "保护")
   (Proc "<UNPROTECT |x| |u|>"
         "允许按照用途" (C "|u|") "访问对象" (C "x") ", 用途可以是:"
         (Indent
          (P (C "¬\"write\"") "代表写")
          (P (C "¬\"execute\"") "代表执行"))
         (P "限制对于一份数据的访问确保了它不会被用于非预期的目的. 例如, 可以用它来保证检查例程不会修改它们本应检查其中错误的数据."))
   (Proc "<PROTECT |x| |u|>"
         "限制" (C "|x|") "可以被投入的用途, 即不允许用途" (C "|u|") ", 它可以是"
         (C* "¬\"READ\"" "¬\"PUT\"") "或者" (C "¬\"WRITE\"") ". 用途" (C "¬\"PUT\"")
         "防止放上非数值的指示符, 而" (C "¬\"WRITE\"") "则保护数值的指示符."
         (Cb "
<put <2 <protect (a (3 4)) ¬\"write\">>
     [1 a]>
")
         "导致一个写保护错误."
         (P (C "<rest <protect (a 2 b) ¬\"write\">>") "返回带有写保护的" (C "(2 b)") "."))
   (Proc "<PROTECTION |x|>"
         "返回由对" (C "|x|") "的访问的保护模式构成的向量."
         (P (C "<protection <rest <protect (a 2 b) ¬\"write\">>>") "是" (C "[¬\"write\"]")
            ". {译注: 原文在此处的" (C "¬\"write\"") "以及前面的一处" (C "¬\"WRITE\"")
            "中漏掉了末尾的引号.}"))
   (SSec "4.5.1.2.3" "监视")
   (Proc "<MONITOR |l| |f| |u|>"
         "以函数" (C "|f|") "针对用途" (C "|u|") "监视位置" (C "|l|")
         ". 用途可以是由以下任意几项构成的列表:"
         (Indent
          (P (C "¬\"READ\"") "代表读")
          (P (C "¬\"EXECUTE\"") "代表执行")
          (P (C "¬\"WRITE\"") "代表写"))
         (P "如果一个进程试图使用一个受监视的位置, 那么就对" (C "<f |l| |u| |x|>")
            "求值. 如果正在尝试的是写操作, 那么" (C "x")
            "是正要存储的值. 如果正在完成的是函数的执行操作, 那么" (C "x")
            "是正要返回的诸值的元组. 如果正在完成的是演员的执行操作, 那么" (C "x")
            "是所匹配的对象. 监视的实现方式在逻辑上等价于在指示符" (C "MONITORS") "之下创建一条从位置"
            (C "|l|") "到位置" (C "|l|") "的监视器列表的弧. Dave Reed发明了实际使用的更为高效的方法. "
            "监视器对于实现各种各样的过程性数据是有用的. 例如, 它们被用来实现语言中的断点. "
            "以下过程将会把所有存储到特殊标识符" (C "x") "中的值构成一个列表 (称为" (C "history-of-x") ").")
         (Cb "
<monitor
  <at x>
  <function [l u v]
    <_ :history-of-x (.v !.history-of-x)>>
  ¬\"write\">
")
         (P "接下来我们想要描述如何使用监视器来实现一个归功于Peter Landin的想法, 他称之为流. "
            "这个想法是, 列表的元素应该能够动态地计算, 而不是必须一次性全部计算出来. 例如, 在调试之中, "
            "列表的元素或许可以在需要时通过从电传打字机输入而增量地计算. 我们可以按照以下方式构造这样一个列表"
            (C "|l|") ":")
         (Cb "
<monitor
  (0)
  ;\"the 0 is a dummy which will
    be replaced with the first
    element read\"
  ,f
  ¬\"read\">
")
         (P "这里我们将" (C "f") "定义为:")
         (Cb "
<define f
  <function [l u v]
    <monitor
      <rest
        <_ (<replace <read>>
            {replace (0)})
           .l>>
      ,f
      ;\"monitor the rest of the list with f\"
      ¬\"read\">>>
")
         (P "现在" (C "<1 |l|>") "是所读取的第一个表达式, " (C "<2 |l|>") "是第二个, 等等."))
   (Proc "<UNMONITOR |l| |pat|>"
         "解除所有匹配" (C "|pat|") "的函数对位置" (C "|l|") "的监视.")
   (SSec "4.5.1.2.4" "类型")
   (Proc "<RETRACT |x|>"
         "返回值" (C "|x|") "回缩到定义它的类型的结果. 在原始类型的对象上, 函数" (C "RETRACT") "是恒等函数.")
   (Proc "<STORAGE |x|>"
         "返回" (C "|x|") "的原始存储分配类型. 原始存储类型是"
         (C* "LIST" "VECTOR" "STRING" "HOMOGENOUS-VECTOR" "STACK" "RING" "ATOM" "ACTIVATION"
             "JUNCTION" "LABEL" "PROCESS")
         "和" (C "NODE") ".")
   (Proc "<TYPE |x|>"
         "返回" (C "|x|") "的动态类型.")
   (Proc "<DECLARED |x|>"
         "返回" (C "|x|") "所声明的属性. 函数" (C "DECLARED") "在决定如何展开宏时是有用的.")
   (Proc "<GETC |apparent-indicator| |object| +not-found+>"
         "按照" (C "<TYPE |object|>") "的结构定义, 获取" (C "|object|") "的"
         (C "|apparent-indicator|") "成分.")
   (Proc "<ATC |apparent-indicator| |object| +not-found+>"
         "按照" (C "<TYPE |object|>") "的结构定义, 返回一个指向" (C "|object|") "的"
         (C "|apparent-indicator|") "成分的定位符.")
   (Proc "<PUTC!-PERSISTENT |object| -properties->"
         "按照" (C "<TYPE |object|>") "的结构定义, 将" (C "-properties-") "放到" (C "|object|") "上.")
   (Proc "<PUTC!-TENTATIVE |object| -properties->"
         "与" (C "PUTC") "完全一样, 只不过" (C "|object|") "的性质在回溯时会被恢复.")
   (SSec "4.5.1.2.5" "同步")
   (Proc "<LOCK -lock-specifications->"
         "试图满足" (C "-lock-specifications-") ", 其中每个锁规格必须是以下之一:"
         (Indent
          (P (C "|location|") "意味着, 如果" (C "|location|") "尚未上锁, 那么就要将其锁上.")
          (P (C "[¬\"RELOCK\" |location|]") "意味着, 即便" (C "|location|")
             "已经上锁, 也要将其重新锁上.")
          (P (C "[¬\"UNLOCKED\" |location|]") "意味着" (C "|location|") "必须是未上锁的."))
         (P "调用函数" (C "LOCK") "的进程会被挂起, 直到所有的" (C "-lock-specifications-")
            "都得到满足. 设我们有一个数据库, 它在被修改时有时会暂时处于不一致的状态. 我们想要设置锁, "
            "使得任意多的进程可以同时读取该数据库, 但是一次只有一个进程能够修改它. 设每个数据库除了"
            (C "CONTENT") "成分之外, 还有一个" (C "READLOCK") "成分和一个" (C "WRITELOCK") "成分.")
         (Cb "
<define read-data-base
  <function rdb [data-base]
    <prog [current-content]
      <lock
        [¬\"unlocked\" <atc writelock .data-base>]
        [¬\"relock\" <atc readlock .data-base>]>
      ;\"in order to read the data base
        the writelock must
        be off and the readlock
        must be relocked\"
      <_ :current-content <getc content .data-base>>
      <unlock <atc readlock .data-base>>
      ;\"is done after the process stops reading\"
      <.rdb .current-content>
      ;\"exit .rdb with .current-content\">>>

<define write-data-base
  <function [data-base new-content]
    <lock <atc writelock .data-base>>
    <lock <atc readlock .data-base>>
    ;\"in order to write the data base the writelock
      must be locked and
      then readlock must be locked\"
    <putc .data-base [content .new-content]>
    <unlock
      <atc writelock .data-base>
      <atc readlock .data-base>>
    ;\"is done after the process stops writing\">>
"))
   (Proc "<LOCKER +checker+ +activation-name+ [-lock-specifications-] -body->"
         "试图达成" (C "-lock-specifications-") ", 执行" (C "-body-") ", 然后解锁由"
         (C "-lock-specifications-") "锁上的所有位置, 其中" (C "+activation-name+") "和"
         (C "+checker+") "是可选的. 函数" (C "LOCKER") "利用" (C "CATCH") "来保证在退出"
         (C "+activation-name+") "时诸锁会被解开. 我们可以按照以下方式完成上面的例子:"
         (Cb "
<define read-data-base
  <function [data-base]
    <locker [ ]
      [[¬\"unlocked\" <atc writelock .data-base>]
       [¬\"relock\" <atc readlock .data-base>]]
      <getc content .data-base>>>>

<define write-data-base
  <function [data-base new-content]
    <locker [ ]
      [<atc writelock .data-base>]
      <locker [ ]
        [<atc readlock .data-base>]
        <putc .data-base
              [content .new-content]>>>>>
"))
   (Proc "<LOCKED? -locations->"
         "试图锁上作为其参数的诸位置. 如果这些位置无法锁上, 那么函数" (C "LOCKED?") "返回" (C "<>") ".")
   (Proc "<UNLOCK -locations->"
         "解锁诸位置.")
   (SSec "4.5.1.3" "调试")
   (P "{译注: 论文的目录将本节与下一节的编号和次序对调, 即4.5.1.3为" (Q "标识符") ", 4.5.1.4为" (Q "调试")
      "; 这里依照正文.}")
   (Proc "<ERROR |message|>"
         "将会打印出消息, 并进入一个错误循环."
         (Cb "
!%<block (<oblist error!-> <oblist>)>

<define error
  <function [¬\"optional\" [message ¬\"none\"]]
    <print (¬\"error-message:\" .message) ,console>
    ;\"print the message on the console channel\"
    <repeat [¬\"special\" loop]
      [[old-out .out]
       ;\"save the old value of out in old-out\"
       [¬\"special\" [culprit <frame 3>]]
       ;\"the culprit activation is the one three frames back\"
       ¬\"labels\"
       [¬\"special\"
        [out
         <function [¬\"optional\" [n 1]]
           ;\"the label procedure out handles
             exits from error loops\"
           <cond
             [<is? <less 1> .n>
              <again .loop>]
             [¬\"else\"
              <.old-out <- .n 1>>]>>]]]
      <print <eval <read>>>>>>

!%<end-block>
"))
   (Proc "<DEBUG |status|>"
         "将会把调试状态设置为" (C "|status|") ". 状态可以是" (C "¬\"on\"") "或者" (C "¬\"off\"") ".")
   (Proc "<BINDINGS |p|>"
         "是进程" (C "|p|") "当前的绑定集合.")
   (Proc "<FRAME>"
         "是调用它的进程当前的活动帧.")
   (Proc "<FRAME |place|>"
         "在" (C "|place|") "是进程时是" (C "|place|") "的最后一个活动, 在" (C "|place|")
         "是活动时就是" (C "|place|") ".")
   (Proc "<FRAME |place| |n|>"
         "是从" (C "|place|") "往回数" (C "|n|") "帧的活动帧.")
   (Proc "<PROCEDURE |frame|>"
         "是" (C "|frame|") "的过程.")
   (Proc "<NAME |procedure|>"
         "在" (C "|procedure|") "有名字时是其名字, 否则是" (C "<>") ".")
   (Proc "<PROCNAME |frame|>"
         "是" (C "|frame|") "的过程的名字. 它等价于" (C "<NAME <PROCEDURE |frame|>>") ".")
   (Proc "<ARGS |frame|>"
         "是" (C "|frame|") "的参数的元组.")
   (SSec "4.5.1.4" "标识符")
   (Proc "<ASSIGNED? |var| |b|>"
         "为真, 仅当标识符" (C "|var|") "在绑定" (C "|b|") "之内已经被赋值.")
   (Proc "<UNASSIGN |var| |b|>"
         "使得" (C "|var|") "在绑定" (C "|b|") "之内未赋值.")
   (Proc "<BOUND? |var| |b|>"
         "为真, 仅当标识符" (C "|var|") "在绑定" (C "|b|") "之内是被绑定的.")
   (SSec "4.5.2" "函数使用的例子")
   (P "下面定义了函数" (C "factorial") ", 以说明产生值的函数的句法. 在进入" (C "REPEAT") "时, "
      (C "temp") "立即被绑定到" (C "1") ".")
   (Cb "
<define factorial
  <function factorial [n]
    <repeat [[temp 1]]
      <cond
        [<is? <less 1> .n>
         <.factorial .temp>
         ;\"exit .factorial with .temp\"]>
      <_ :temp <* .n .temp>>
      <dec n>>>>
")
   (P "使用" (C "for") "语句, 我们可以按照以下方式定义" (C "factorial") ":")
   (Cb "
<define factorial
  <function fact [n]
    <for [[temp 1]]
         [[¬\"dec\" n ¬\"thru\" 1]
          [¬\"final\"
           <.fact .temp>
           ;\"exit .fact with .temp\"]]
      <_ :temp <* .n .temp>>>>>
")
   (P "{译注: 原文漏掉了最后一条注释的开引号.}")
   (P "因此, " (C "<factorial 3>") "的值是" (C "6") ", 而" (C "<factorial <+ 2 2>>") "的值是"
      (C "24") ".")))
