#lang racket
(provide planner_p5)
(require "planner_defs.rkt")
;4.5.1.1.4 - 4.5.1.1.5, scan pages 122-139
(define planner_p5
  (list
   (SSec "4.5.1.1.4" "重复")
   (Proc "
<REPEAT
  +checker+ +activation-name+ [-declarations-]
  -body->
"
         "其中" (C "+activation-name+") "和" (C "+checker+") "是可选的, 它反复执行体, 直到通过调用函数"
         (C "CALL") "或" (C "AGAIN") "之一退出体. 以repeat进行迭代式编程有一个优点, 即所有循环必然是嵌套的. "
         "可以用" (C "<.+activation-name+ x>") "以值" (C "x") "退出repeat循环, 其中"
         (C "+activation-name+") "是该repeat循环的名字. 在" (C "-declarations-") "处理完之后执行"
         (C "<AGAIN .+activation-name+>") "会将控制转移到" (C "-body-") "的第一个元素.")
   (Proc "
<FOR
  +checker+ +activation-name+ [-declarations-]
  [[¬\"INITIAL\" -initial-action-]
   [¬\"STEP\" -step-action-]
   [¬\"TEST\" |predicate| -test-action-]]
  -body->
"
         (P "其中" (C "+activation-name+") "和" (C "+checker+") "是可选的, 它被定义为以下内容的缩写:")
         (Cb "
<PROG +checker+ +activation-name+ [-declarations-]
  -initial-action-
  <REPEAT []
    <COND
      [|predicate|
       -test-action-
       <.+activation-name+ <>>
       ;\"exit .+activation-name+ with <>\"]>
    -body-
    -step-action->>
")
         (P "{译注: 原文第二行写作" (C "-intial-action-") ", 应为笔误.}")
         (P "可以用" (C "<.+activation-name+ |x|>") "以值" (C "|x|") "退出FOR循环, 其中"
            (C "+activation-name+") "是该FOR循环的名字. 执行" (C "<AGAIN +activation-name+>")
            "会跳转到上面的展开中标有" (C "AGAIN") "的地方. 另外, 我们还有"))
   (Proc "
<FOR +checker+ +activation-name+ [-declarations-]
  [[¬\"INITIAL\" -initial-action-]
   [¬\"TEST\" |predicate| -test-action-]
   [¬\"LIST\" |item| ¬\"IF\" |condition|]
   [¬\"STEP\" -step-action-]]
  -body->
"
         (P "其中" (C "+activation-name+") "和" (C "+checker+") "是可选的, 它和前面描述的FOR循环类似, "
            "只是for语句的值是所有使得条件为真的项的列表. 它等价于以下内容, 不过其实现要高效得多, "
            "因为对于值中的每个项只做一次cons.")
         (Cb "
<FOR
  +checker+
  +activation-name+
  [-declarations-
   [COLLECTED ()]]
  ;\"declare COLLECTED to be initialized to ()\"
  [[¬\"INITIAL\" -initial-action-]
   [¬\"TEST\"
    |predicate|
    -test-action-
    <.+activation-name+ .COLLECTED>
    ;\"exit .+activation-name+
      with .collected\"]
   [¬\"STEP\"
    <COND
      [|condition|
       ;\"add |item| onto the end of
         COLLECTED if condition
         is met\"
       <_ :COLLECTED
          (!.COLLECTED |item|)>]>
    -step-action-]]
  -body->
")
         (P "除了能够列出所产生的元素, 我们还可以将其追加 (append) 或者拼接 (concatenate) 起来."))
   (Proc "
<FOR +checker+ +activation-name+ [-declarations-]
  [[¬\"ON\" |pattern| |value| -final-action-]]
  -body->
"
         (P "其中" (C "+activation-name+") "和" (C "+checker+") "是可选的, 每当模式匹配"
            (C* "value" "<REST value>" "<REST value 2>") "等等时, 它就执行一次循环体, 直到"
            (C "<REST value n>") "变为空.")
         (Cb "
<FOR
  +checker+ +activation-name+
  [-declarations- [X |value|]]
  [[¬\"TEST\"
    <IS? <EMPTY> .X>
    ;\"if X is empty then quit\"
    -final-actions-]
   [¬\"STEP\"
    ;\"set X to the rest of X\"
    <CHOP X>]]
  <COND
    [<IS? |pattern| .X>
     -body-
     ;\"if |pattern| matches X
       execute -body-\"]>>
"))
   (Proc "
<FOR +checker+ +activation-name+ [-declarations-]
  [[¬\"IN\" |pattern| |value| -final-action-]]
  -body->
"
         (P "其中" (C "+activation-name+") "和" (C "+checker+") "是可选的, 每当模式匹配"
            (C* "<1 |value|>" "<1 <REST |value|>>" "<1 <REST |value| 2>>")
            "等等时, 它就执行一次循环体, 直到" (C "<REST |value| n>") "变为空. FOR循环的"
            (C "¬\"IN\"") "变体是为LISP II发明的. 以上表达式等价于:")
         (Cb "
<FOR +checker+ +activation-name+
  [-declarations- [X |value|]]
  [[¬\"TEST\"
    <IS? <EMPTY> .X>
    ;\"if X is empty then quit\"
    |final-actions|]
   [¬\"STEP\"
    ;\"set X to the rest of X\"
    <CHOP X>]]
  <COND
    [<IS? |pattern| <1 .X>>
     -body-
     ;\"if |pattern| matches the
       first element of X
       then execute -body-\"]>>
")
         (P "例如, 我们可以定义一个返回列表之逆的函数如下:")
         (Cb "
<define reverse
  <function rev [x]
    <for [first [answer ()]]
      [[¬\"in\" :first .x]
       [¬\"final\"
        <.rev .answer>
        ;\"exit .rev with .answer\"]]
      <_ :answer
         (.first !.answer)>>>>
")
         (P "因此" (C "<reverse (a b c)>") "是" (C "(c b a)") ". 以下函数返回其参数中的定点数的列表:")
         (Cb "
<define numbers
  <function [x]
    <for [[!=fix first]]
      [[¬\"in\" :first .x]
       [¬\"list\" .first]]>>>
")
         (P "{译注: 原文最后一行写作" (C "[¬\"list\" .x]") ", 应为笔误, 要收集的项是"
            (C ".first") ", 而" (C ".x") "是整个参数.}")
         (P "因此" (C "<numbers (4 a (3 4) 5.0 6 [3])>") "是" (C "(4 6)") "."))
   (Proc "
<FOR +checker+ +activation-name+ [-declarations-]
  [[¬\"INC\" |j| ¬\"BY\" |i| ¬\"UNTIL\" |predicate|]]
  -body->
"
         (P "等价于")
         (Cb "
<FOR +checker+ +activation-name+ [-declarations-]
  [[¬\"TEST\" |predicate|]
   [¬\"STEP\" <INC |j| |i|>]]
  -body->
"))
   (Proc "
<FOR +checker+ +activation-name+ [-declarations-]
  [[¬\"INC\" |j| ¬\"BY\" |i| ¬\"THRU\" |limit|]]
  -body->
"
         (P "等价于")
         (Cb "
<FOR +checker+ +activation-name+
  [-declarations-
   [S <ABS |i|>]
   [L |limit|]]
  ;\"S is the absolute value of the step
    size which is frozen on entrance
    to the FOR loop\"
  ;\"the limit L is also frozen
    on entrance to the FOR loop\"
  [[¬\"INC\" |j| ¬\"BY\" .S
    ¬\"UNTIL\"
    <IS? <GREATER .L> |j|>]]
  -body->
"))
   (Proc "
<FOR +checker+ +activation-name+ [-declarations-]
  [[¬\"DEC\" |j| ¬\"BY\" |i| ¬\"UNTIL\" |predicate|]]
  -body->
"
         (P "等价于")
         (Cb "
<FOR +checker+ +activation-name+ [-declarations-]
  [[¬\"TEST\" |predicate|]
   [¬\"STEP\" <DEC |j| |i|>]]
  -body->
"))
   (Proc "
<FOR +checker+ +activation-name+ [-declarations-]
  [[¬\"DEC\" |j| ¬\"BY\" |i| ¬\"THRU\" |limit|]]
  -body->
"
         (P "等价于")
         (Cb "
<FOR +checker+ +activation-name+
  [-declarations-
   [S <ABS |i|>]
   [L |limit|]]
  [[¬\"DEC\" |j| ¬\"BY\" .S
    ¬\"UNTIL\"
    <IS? <LESS .L> |j|>]]
  -body->
"))
   (Proc "
<FOR +checker+ +activation-name+ [-declarations-]
  [[¬\"THRU\" |limit|]]
  -body->
"
         (P "等价于:")
         (Cb "
<FOR +checker+ +activation-name+
  [-declarations- [I 1]]
  [[¬\"INC\" I ¬\"THRU\" <ABS |limit|>]]
  -body->
"))
   (SSec "4.5.1.1.5" "多进程")
   (P "同时存在不止一个MATCHLESS进程往往是方便的, 也更高效. 所谓进程, 我们指的是一个程序计数器连同一个栈. "
      "以下功能需要原语:")
   (Ol (Li "创建进程")
       (Li "使其运行")
       (Li "终止进程")
       (Li "中断进程")
       (Li "单步执行进程"))
   (Proc "<STEP |p| |n| |condition|>"
         "将进程" (C "|p|") "执行" (C "|n|") "个基本步, 除非" (C "|condition|")
         "得到满足, 在这种情况下它立即返回. 函数" (C "STEP") "的值是进程" (C "|p|")
         "中实际执行的基本步的数目. 函数" (C "STEP")
         "的存在意味着PLANNER函数在格论的意义上未必是单调的. 我们说一个函数" (C "f") "被包含于一个函数"
         (C "g") ", 如果每当" (C "<f x>") "收敛时" (C "<g x>") "就收敛, 而且" (C "<f x> = <g x>")
         ". 我们说一个函数" (C "h") "是单调的, 如果每当" (C "x") "被包含于" (C "y") "时, "
         (C "<h x>") "就被包含于" (C "<h y>") ". {译注: 原文此处写作" (C "<f x>") "和" (C "<f y>")
         ", 应为笔误.}")
   (Proc "<INVOKE |junction-name| |p| |n| |condition| |f|>"
         "执行进程" (C "|p|") ", 历经" (C "|n|") "次完整的过程调用, 除非" (C "|condition|")
         "得到满足, 在这种情况下值是已完成的调用的数目. 在此情形下" (C "|condition|")
         "是一个函数, 它被应用于调用所返回的值. 在" (C "|p|")
         "的调用完成之后, 控制返回到原来的进程, 在那里" (C "|f|") "被应用于" (C "|p|")
         "中最后一次调用所返回的值.")
   (Proc "<PROCESS |f| |top-activation| |scheduler|>"
         (P "创建一个新的进程, 它以" (C "|f|") "开始执行. 表达式" (C "<PROCESS>")
            "返回在其中执行该表达式的进程的名字. 进程使我们能够拥有多个控制位置. "
            "我们可以在某些进程中保持我们在问题求解过程中的位置, 同时推进其他进程. 如果" (C "|f|")
            "是一个函数, 那么该进程期望在首次进入时是以" (C "|f|") "的参数恢复的. 如果" (C "|f|")
            "具有形式" (C "[|g| |port|]") ", 那么它将挂在" (C "|port|") "上等待, 并将函数" (C "|g|")
            "应用于它从" (C "|port|") "中取出的值的容器. " (C "|top-activation|")
            "指定了为启动新进程必须复制一个现有进程的多少内容. 复制一个进程使我们能够保存其当前状态, "
            "而仍然允许其继续执行. 该进程由进程" (C "|scheduler|") "调度. 函数" (C "PROCESS")
            "的值是所创建的进程的名字. 垃圾收集器在回收一个进程的存储之前会终止该进程. "
            "如果一个进程从其顶部返回或者失败, 那么它就被终止. 函数" (C "|f|")
            "可以随其所愿地处理正常的返回和失败. 一个进程具有以下的外显成分:")
         (Indent
          (P (C "¬\"STATUS\"") "是进程的状态. 状态是以下之一:")
          (Cb "
¬\"RESUMEABLE\" ¬\"STOPPED\" ¬\"RUNNABLE\" ¬\"RUNNING\"
¬\"TERMINATED\"
")
          (P "{译注: 原文写作" (C "¬\"RUNABLE\"") ", 这里与后文代码中的" (C "¬\"runnable\"") "统一.}")
          (P (C "¬\"SCHEDULER\"") "是进程的调度器.")
          (P (C "¬\"RUNTIME\"") "是记在进程账上的运行时间.")
          (P (C "¬\"TIMERS\"") "是进程的定时器的列表. 定时器的结构在上面关于中断的那一节 (" (SecRef "4.4.5") ") 中有解释.")))
   (Proc "
<CALL
  |junction-name|
  <|p| -send-args->
  |function|
  |state-path|>
"
         (P "以参数" (C "-send-args-") "从控制上次离开进程" (C "|p|")
            "的地方恢复其执行, 并挂起调用进程的执行. 当被" (C "CALL")
            "语句挂起的进程自身后来被恢复时, 所收到的参数就作为参数传给" (C "|function|")
            ". 如果可选参数" (C "|function|") "不出现, 那么调用" (C "CALL") "的进程就被终止. 表达式"
            (C "<|p| -send-args->") "是以下内容的缩写")
         (Cb "
<CALL
  <|p| -send-args->
  <FUNCTION OUT [¬\"TUPLE\" X] <.OUT !.X>>>
")
         (P "{译注: 原文此处写作" (C "FUNCTON") ", 应为笔误.}")
         (P "例如, " (C "<<process foo> 2 a>") "导致" (C "<foo 2 a>") "在一个新的进程中执行."))
   (P "使用不止一个进程的一个例子是计算一个表达式的边缘 (fringe). 一个表达式的边缘被定义为移除了所有内部括号的该表达式. 例如, "
      (C "(a (b) c)") "的边缘是" (C "(a b c)") ", 而" (C "((a (((b) c))))") "的边缘是" (C "(a b c)")
      ". 我们猜想, 若不使用原语" (C* "CONS" "LABEL") "或" (C "FUNCTION")
      ", 这个问题在纯LISP中是无法解决的. 我们想要编写一个高效的程序来测试两个s-表达式是否具有相同的边缘. "
      "这个问题类似于测试一个上下文无关文法的两棵推导树是否生成了相同的字符串. 函数" (C "fringe?")
      "本身并没有什么意思. 其重要性在于这样一个事实, 即当一个问题求解器试图同时从两个不同的研究领域中提取信息时, "
      "会产生非常相似的控制问题. 我们希望能够在恢复其中一个研究空间中的计算的同时, 保持我们在另一个研究空间中的位置. "
      "多个进程赋予了我们所需要的能力. 以下" (C "fringe?") "定义的对称形式归功于Bob Frankston.")
   (Cb "
<define fringe?
  <function out [x y]
    <prog
      [[px
        <process tree-walk>
        ;\"create a process which begins execution
          with the function tree-walk\"]
       [py <process tree-walk>]]
      <.px .x <process>>
      <.py .y <process>>
      <repeat [temporary]
        <cond
          [<==? <_ :temporary <.px>> <.py>>
           <cond
             [<is? .temporary ()>
              <.out ¬\"true\">]>]
          [¬\"else\" <.out <>>]>>>>>

<define tree-walk
  <function [x p]
    <.p>
    ;\"the first thing to do is to resume
      the main process with no arguments\"
    <tree-walk1 .x .p>
    ;\"after doing the complete
      tree walk resume the
      main process with the
      special value ()\"
    <.p ()>>>

<define tree-walk1
  <function [x p]
    <cond
      [<empty? .x>
       ;\"if the structure is
         empty then return
         and try to find another atom\"]
      [<is? !=atom .x>
       ;\"resume the main process with the
         atom we have found\"
       <.p .x>]
      [¬\"else\"
       <tree-walk1 <1 .x> .p>
       ;\"find the atoms in the
         first element of .x\"
       <tree-walk1 <rest .x> .p>
       ;\"find the atoms in the rest
         of .x and then
         return to finding atoms on
         the remaining branches\"]>>>
")
   (P "{译注: 原文中" (C "tree-walk1") "的两处递归调用漏掉了第二个参数" (C ".p") ".}")
   (Proc "<PORT>"
         (P "创建一个包含两个成分的结构:")
         (Indent
          (P (C "EXPORTS!-PORT") "是一个环, 它保存着在端口中等待的出口容器的队列.")
          (P (C "IMPORTERS!-PORT") "是一个环, 它保存着等待从端口中取出容器的进程的队列."))
         (P "在任何时候, 其中一个环或者两个环都可能为空. 我们的端口概念源自Rudy Krutar, Bob Balzer和无数的操作系统. "
            "想法在于端口充当一个可以进行贸易的通道, 某些进程通过它出口, 而另一些进程进口别的进程所出口的东西. "
            "这种贸易是完全集装箱化的. 表达式" (C "<CALL <|port| -values->>") "会将" (C "-values-")
            "置于" (C "|port|") "中的一个容器里. 当一个进程从端口进口时, 它会得到一个值的容器, 以应用某个函数于这些值. "
            "空容器是允许的, 在这种情况下不会有参数传给进口者的函数."))
   (P "使用多个进程的另一个例子出现在有两台行式打印机和若干想要打印表达式的进程的场合. 设"
      (C "<PORT-TO-PRINTERS>") "是要打印的东西所出口到的端口. 此外, 令" (C "<PRINT-CHANNEL1>") "和"
      (C "<PRINT-CHANNEL2>") "分别是打印机1和打印机2的通道.")
   (Cb "
<define printer
  <function [print-channel]
    <repeat []
      ;\"remove the next element
        from the print-port,
        print it
        on the print channel,
        and repeat\"
      <call
        []
        [<function [x]
           <print
             .x
             .print-channel>>
         <port-to-printers>]>>>>

<define setup-printers
  <function []
    <call
      <<process printer>
       ;\"create a process for driving
         the first printer and pass it
         its print channel\"
       <print-channel1>>
      []>
    <call
      <<process printer>
       <print-channel2>>
      []>>>
")
   (P "在调用了" (C "<setup-printers>") "之后, " (C "<<port-to-printers> |x|>") "将导致" (C "|x|")
      "进入队列, 并在轮到它时由其中一台打印机打印.")
   (P "现在我们想要展示如何使用端口而不是恢复来完成" (C "fringe?") ".")
   (Cb "
<define fringe?
  <function out [x y]
    <prog
      [[port-x <port>]
       [port-y <port>]
       [px
        <process [tree-walk .port-x]>
        ;\"create a process which begins execution
          hanging on .port-x
          with the function tree-walk\"]
       ;\"at this point an activation of .px is waiting
         in .port-x\"
       [py <process [tree-walk .port-y]>]
       ;\"at this point an activation of .py is waiting
         in .port-y\"]
      <call
        <.port-x .x .port-x>
        ;\"export .x .port-x to
          the port .port-x\"
        [.port-x]
        ;\"wait for a container of values
          from .port-x\">
      ;\"at this point an activation of
        .px is waiting
        in .port-x\"
      <call <.port-y .y .port-y> [.port-y]>
      ;\"at this point an activation
        of .py is waiting
        in .port-y\"
      <repeat [temporary]
        <cond
          [<==?
             |<_ :temporary
                 <call
                   <.port-x>
                   [.port-x]>>
             ;\"the | allows the two
               arguments of ==? to be computed in parallel
               and thus allows the processes .px and .py
               to run in parallel to find the next atoms
               in .x and .y\"
             <call
               <.port-y>
               ;\"export
                 an empty container
                 to .port-y\"
               [.port-y]
               ;\"wait for a container
                 on .port-y\">>
           <cond
             [<is? .temporary ()>
              <.out ¬\"true\">]>]
          [¬\"else\" <.out <>>]>>>>>

<define tree-walk
  <function [x p]
    <call
      <.p>
      ;\"export an empty container of values
        to the port .p\"
      [.p]
      ;\"wait for a container of values
        on the port p\">
    <tree-walk1 .x .p>
    ;\"after doing the complete tree walk
      export () on the port .p\"
    <call
      <.p ()>
      ;\"insert () in the port .p\"
      [.p]
      ;\"wait for a container of values in
        the port .p\">>>

<define tree-walk1
  <function [x p]
    <cond
      [<empty? .x>
       ;\"if the structure is
         empty then return
         and try to find another atom\"]
      [<is? !=atom .x>
       ;\"resume the main process with the
         atom we have found\"
       <call
         <.p .x>
         ;\"insert .x in the port .p\"
         [.p]
         ;\"wait for a container
           of values
           in the port .p\">]
      [¬\"else\"
       <tree-walk1 <1 .x> .p>
       ;\"find the atoms in the first
         element of .x\"
       <tree-walk1 <rest .x> .p>
       ;\"find the atoms in the rest of
         .x and then
         return to finding atoms on
         the remaining branches\"]>>>
")
   (P "{译注: 与前面一样, 原文中" (C "tree-walk1") "的两处递归调用漏掉了第二个参数" (C ".p") ".}")
   (Proc "<WAIT-CALL <|p| -send-args-> |function|>"
         "与" (C "CALL") "完全一样, 只是它愿意等待, 直到" (C "|p|") "变得可恢复.")
   (Proc "|<|p| -args->"
         "可能会创建一个新的进程, 在其中求值" (C "<|p| -args->")
         ", 与原来进程的正常顺序的求值并行. 前一句中的第一个" (C "|") "不是元语言的. 例如, "
         (C "<* |<foo 3 4> <bar 3 5> |<+ .x 7> <g 2 2>>") "启动对于" (C "<foo 3 4>")
         "的求值, 并可能并行地求值" (C "<bar 3 5>") ". 在" (C "<bar 3 5>") "求值完成之后, 它启动对于"
         (C "<+ .x 7>") "的求值, 并可能并行地求值" (C "<g 2 2>") ". 当所有的值都计算出来之后, 就进入函数"
         (C "*") ".")
   (Proc "!|<|p| -args->"
         (P "与" (C "|<|p| -args->") "完全一样, 只是如果一个分支被阻塞, 那么保证另一个分支能够尝试继续执行.")
         (Cb "
<prog foo []
  <+
    !|<stop>
    <.foo 3>
    ;\"exit .foo with 3\">>
")
         (P "求值为" (C "3") "."))
   (Proc "<FORK <|p| -args->>"
         (P "以参数" (C "-args-") "从控制上次离开被挂起的进程" (C "|p|")
            "的地方恢复其执行, 并且并行地继续调用进程的执行. 它是以下内容的缩写")
         (Cb "<CALL <|p| -args-> []>")
         (P "例如, " (C "<fork <<process foo> <bar> a>>") "导致" (C "<foo <bar> a>")
            "在一个新的进程中与调用进程并行地执行. 函数" (C "FORK") "的值是" (C "|p|")
            ". 可运行的进程的列表保存在标识符" (C "RUNNABLE!-SCHEDULER")
            "的全局值之中. 初始的调度器由以下处理器驱动, 它处理经过了一定量的运行时间时的"
            (C "RUNTIME") "中断:")
         (Cb "
!%<block (<oblist scheduler!-> <oblist>)>

<function []
  <prog twiddle
    [victem [¬\"global\" runnable deserving]]
    ;\"the processes that are still deserving to
      be run are kept in
      the identifier 'deserving'\"
    <locker [] <getc lock schedule-queue>
      ;\"lock the schedule variables while
        they are being changed\"
      <cond
        [<empty? .deserving>
         <_ :deserving .runnable>
         <again .twiddle>]>
      <_ (:victem !:deserving) .deserving>
      <cond
        [<is?
           <getc ¬\"status\" .victem>
           ¬\"runnable\">
         ;\"if the status is
           runnable then
           change it to running\"
         <putc
           .victem
           [¬\"status\" ¬\"running\"]>]
        [¬\"else\"
         <again .twiddle>]>
      ;\"this scheduler is strictly first in
        first out\"
      <continue .victem>
      <locker [] <getc lock schedule-queue>
        <putc
          .victem
          [status ¬\"runnable\"]>>>>>

!%<end-block>
")
         (P "{译注: 这里的缩进依照原文的括号. 原文的缩进则将" (C "<continue .victem>") "和第二个"
            (C "locker") "与第一个" (C "locker") "对齐, 似乎表明第一个" (C "locker")
            "本应在注释" (C "\"this scheduler ...\"") "之前闭合.}"))
   (Proc "<TERMINATE -processes->"
         "导致" (C "-processes-") "被停止, 其栈被展开, 其定时器和闹钟被取消, "
         "然后被置于一种之后不能被恢复, 中断或继续的状态. 当一个进程返回或失败到其顶层时, 它自动地被终止.")
   (Proc "<STOP |p|>"
         "停止进程" (C "|p|") ", 其方式使得它之后可以被继续或中断.")
   (Proc "<CONTINUE |p|>"
         "导致进程" (C "|p|") "从其被停止的地方继续执行.")
   (Proc "<SUSPEND |junction-name| |function|>"
         (P "挂起调用它的进程的执行. 它是以下内容的缩写")
         (Cb "<CALL |junction-name| [] |function|>")
         (P "如果该进程之后被恢复, 那么它以将" (C "|function|") "应用于所收到的参数开始执行."))
   (Proc "<INTERRUPT |junction-name| |p| <|f| -arguments-> |g|>"
         "将中断进程" (C "|p|") ", 以" (Em "在进程" (C "|p|") "中") "求值函数" (C "|f|") "对于" (C "-arguments-")
         "的应用. 如果" (C "|f|") "正常返回, 那么其值就作为参数给予" (C "|g|")
         ". 否则的话, " (C "|g|") "将被应用于恢复它时所用的参数. 原语" (C "INTERRUPT")
         "允许定义在格论的意义上不单调的函数.")))
