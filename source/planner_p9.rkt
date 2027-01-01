#lang racket
(provide planner_p9)
(require "planner_defs.rkt")
;typewriter text centred at (x, y) and rotated by a degrees
(define (:rcode x y a str)
  (list 'g (list (list 'transform (format "rotate(~a ~a ~a)" a x y)))
        (:code x y str #:anchor "middle")))
;several lines of code centred vertically at y
(define (:codes x y dy . str*)
  (define y0 (- y (* dy 1/2 (- (length str*) 1))))
  (for/list ([str str*] [i (in-naturals)])
    (:code x (+ y0 (* i dy)) str)))
;a front face w*h at (x, y) with its label
(define (Face x y w h str)
  (list (:rect x y w h)
        (:code (+ x (/ w 2)) (+ y (/ h 2)) str #:anchor "middle")))
(define (Arr x1 y1 x2 y2) (:seg x1 y1 x2 y2 #:arrow? #t))
(define fig-invocation
  (let ()
    (define (kind name)
      (list name "  [-DECLARATIONS-]" "  PAT 1" "  -BODY->"))
    (define x* '(160 310 460 610))
    (apply
     diagram 611 270
     `(,(:seg 160 1 610 1)
       ,(:seg 1 36 610 36)
       ,(:seg 1 136 610 136)
       ,(:seg 1 186 610 186)
       ,(:seg 1 268 610 268)
       ,(:seg 1 36 1 268)
       ,@(map (lambda (x) (:seg x 1 x 268)) x*)
       ,(:label 235 18 "询问")
       ,(:label 385 18 "插入")
       ,(:label 535 18 "删除")
       ,(:label 80 86 "定理的种类")
       ,(:label 80 161 "模式导向的调用")
       ,(:label 80 216 "由数据库操作触发的")
       ,(:label 80 238 "模式导向的调用")
       ,@(apply :codes 172 86 20 (kind "<CONSEQUENT"))
       ,@(apply :codes 322 86 20 (kind "<ANTECEDENT"))
       ,@(apply :codes 472 86 20 (kind "<ERASING"))
       ,(:code 235 161 "<[GOAL PAT 2]>" #:anchor "middle")
       ,(:code 385 161 "<[ASSERT PAT 2]>" #:anchor "middle")
       ,(:code 535 161 "<[ERASE PAT 2]>" #:anchor "middle")
       ,(:code 235 227 "<GOAL PAT 2>" #:anchor "middle")
       ,(:code 385 227 "<ASSERT PAT 2>" #:anchor "middle")
       ,(:code 535 227 "<ERASE PAT 2>" #:anchor "middle")))))
(define fig-worlds
  (apply
   diagram #:scale 0.88 700 655
   `(,(:code 110 88 "<WORLD S1>")
     ,(Arr 166 108 166 250)
     ,(Arr 188 108 368 212)
     ,(:rcode 152 180 90 "[ON B A]")
     ,(:rcode 285 148 30 "[AT A P1]")
     ,(:code 133 268 "ASSERTED")
     ,(:code 373 222 "ASSERTED")
     ,@(Face 506 63 101 76 "B")
     ,@(Face 506 139 101 75 "A")
     ,(:path "M 506 63 L 553 16 L 654 16 L 654 168 L 607 214 M 607 63 L 654 16 M 607 139 L 654 92")
     ,(:code 556 234 "P1" #:anchor "middle")
     ,(:label 350 300 "初始世界, 其中B在A上, 而A处于位置P1")
     ,(:code 110 374 "<WORLD S2 S1>")
     ,(Arr 133 392 31 495)
     ,(Arr 150 392 150 550)
     ,(Arr 198 392 275 525)
     ,(Arr 225 391 388 484)
     ,(:rcode 70 437 -45 "[LEFT-OF B A]")
     ,(:rcode 164 470 90 "[ON B A]")
     ,(:rcode 247 449 60 "[ON B A]")
     ,(:rcode 313 426 30 "[AT A P1]")
     ,(:code 5 510 "ASSERTED")
     ,(:code 126 568 "ERASED")
     ,(:code 250 540 "ASSERTED")
     ,(:code 393 490 "ASSERTED")
     ,@(Face 475 402 87 66 "B")
     ,@(Face 562 402 88 66 "A")
     ,(:path "M 475 402 L 519 358 L 694 358 L 694 424 L 650 468 M 562 402 L 606 358 M 650 402 L 694 358")
     ,(:code 606 485 "P1" #:anchor "middle")
     ,(:label 350 610 "下推的世界, 其中B已经移到了A的左边. 注意, 从这个世界的观点来看,")
     ,(:label 350 634 "A仍然处于P1. 然而, B不再处于A上."))))
(define planner_p9
  (list
   (Ch "5" "PLANNER")
   (P "PLANNER形式系统包含了一集统一的问题求解原语, 它们在一个多进程的回溯控制结构之下运行. "
      "这个形式系统本身独立于任何特定的问题求解领域. 在所提供的信息没有精确指明应该做什么的那些情形下, "
      "形式系统的原语会在计算过程之中作出默认的决定. 然而, 作为一个原则问题, "
      "每个原语都允许一个连续统的表达, 从完全没有偏好一直到恰好指定一种选择. "
      "这个形式系统意在用作一个基体, 必要的领域相关的知识可以嵌入其中. "
      "许多原语依赖于副作用来达成其目的. 尽管副作用的使用与某些关于良好语言设计的理论相左, "
      "但是它们在PLANNER中的使用效果很好. 这个形式系统通过使用专门的例程来满足目标和作出演绎, 从而鼓励模块化的编程.")
   (P "PLANNER这个名字来源于这样一种愿望, 即创造一个易于表达行动计划 (plan) 的形式系统. "
      "在这个形式系统之中构造一个计划和构造一个PLANNER定理是一回事. 将计划和演绎混合起来相当容易. "
      "条件性的计划得到了明确的支持, 在失败的情况下进行回溯的能力也是如此.")
   (P "考虑一个匹配模式" (C "[IMPLIES |x| |y|]") "的陈述. 这个陈述有数种祈使性的用法.")
   (Indent (P "st1: 如果我们能够演绎出" (C "|x|") ", 那么我们就能够演绎出" (C "|y|") "."))
   (P "在PLANNER之中, 陈述st1会表达为" (C "<ANTECEDENT [] |x| <ASSERT |y|>>")
      ", 它的意思是声明" (C "|x|") "为一个定理的前件, 使得若是" (C "|x|")
      "在某个时候以一种允许该定理被激活的方式得到断言, 那么" (C "|y|") "就被断言.")
   (Indent (P "st2: 如果我们想要演绎出" (C "|y|") ", 那么就建立一个首先演绎出" (C "|x|") "的子目标."))
   (P "在PLANNER之中, 陈述st2会表达为"
      (Cb "
<CONSEQUENT [] |y|
  <GOAL |x|>
  <ASSERT |y|>>
")
      "它的意思是声明" (C "|y|") "为一个定理的后件, 使得若是子目标" (C "|x|")
      "能够使用任意的定理建立起来, 那么后件" (C "|y|") "就被断言.")
   (P "我们也可以断言" (C "<CLAUSE [] [NOT |x|] |y|>") ", 这是一个子句, 它说的是" (C "[not |x|]") "或者" (C "|y|")
      "成立. PLANNER具有面向目标的原语以使用和操纵以上所有的变体. "
      "出于某些目的, 任何一种变体都可能比其他变体更加有用. "
      "祈使性的信息和启发式可以更容易地在过程性的变体之中得到表达. "
      "例如, 关于何时我们应该创建子目标" (C "x") "以实现" (C "y") "的启发式信息可以更容易地并入一个"
      (C "CONSEQUENT") "定理之中. (另一方面, 我们可以更容易地从" (C "<CLAUSE [] x [NOT y] c d>") "演绎出" (C "<CLAUSE [] c d>")
      ".) 当然了, 这种区分并不是泾渭分明的, 因为这两种断言可以通过作出关于命令的动作的断言而组合起来.")
   (Sec "5.1" "PLANNER形式")
   (SSec "5.1.1" "分层回溯控制结构")
   (P "PLANNER使用这样一种控制结构, 其中调用的层次得以保留, 于是一个计算可以回溯到一个它已经从中返回的活动. "
      "回溯保持块结构的嵌套. 它只是简单地以相反的顺序遍历已经执行过的语句. 原始函数"
      (C "FAIL") "和" (C "FAILPOINT") "使得回溯过程能够得到控制. 形式" (C "<FAIL>") "产生一个简单失败, 其会回溯到最近执行的形式"
      (Cb "
<FAILPOINT +activation-name+ [-declarations-]
  |expression|
  [|message| |activation|]
  -body->
")
      "其中" (C "|message|") "被绑定到失败的消息, 而谓词会被求值以试图找到一个为真的. 例如"
      (Cb "
<prog [[x 3]]
  <+
    <prog foo []
      <failpoint []
        .x
        [¬\"optional\"]
        <.foo <_ :x 4>>
        ;\"exit .foo with 4\">>
    ;\"the first time through the above expression
      has .x as its value\"
    <cond
      [<is? 3 .x>
       <fail>]
      [¬\"else\"
       5]>>>
")
      "求值为" (C "<+ 4 5>") ", 也就是" (C "9") ". 标识符" (C "x") "被声明为一个初始化为" (C "3") "的定点整数. "
      (C "<failpoint [] .x [¬\"optional\"] <_ :x 4>>") "的值为" (C "3") ". 当对于" (C "+")
      "的调用的第二个参数被求值时, 条件表达式检测到" (C "x") "绑定到了" (C "3")
      ", 于是产生一个简单失败. 这个失败带着消息" (C "<>") " (即" (C "FALSE") ") 回溯到对于" (C "FAILPOINT")
      "的调用. 标识符" (C "x") "被赋以值" (C "4") ", 然后计算的剩余部分正常地进行下去.")
   (P "PLANNER的顶层函数是一个读取, 求值, 打印循环. 当所读取的表达式被成功求值时, "
      "整个调用的层次就被遗忘, 值被打印出来, 然后这个过程重复进行.")
   (P "实现分层回溯控制结构的最直接的方式之一是使用一个回溯栈, 回溯信息即存储于其上. "
      "唯一微妙的地方出现在执行退出的时候, 此时在退出之前必须将临时量推入回溯栈. "
      "另一种直接的实现方法是根本不要栈, 而是将所有的活动帧都保存在被垃圾回收的存储之中. "
      "栈实现的优点在于它保持一个较小的工作集, 并且不会引起垃圾回收. "
      "沼泽 (swamp) 实现的优点在于它在概念上更加干净, 也更加灵活. "
      "理想的实现是能够以任意一种方式运行. 在栈方式下, 活动记录就只是栈上的元组.")
   (P "使用回溯控制结构有一个重要的附带好处, 即它允许我们更容易地进行调试. 我们可以使用以下的控制原语.")
   (Proc "<STEP |p| |n| |condition|>"
         "执行进程" (C "|p|") "共" (C "|n|") "个基本步骤, 除非" (C "|condition|")
         "得到满足, 在这种情况下它返回已经完成的基本步骤的数目. 如果" (C "|n|")
         "是负的, 那么进程就会" (Em "倒着") "执行! 这使得我们能够通过向前和向后运行来逐步逼近bug, 直到找到bug为止.")
   (Proc "<INVOKE |p| |n| |condition|>"
         "执行进程" (C "|p|") "共" (C "|n|") "次过程调用, 除非" (C "|condition|")
         "得到满足, 在这种情况下它停下来并返回已经完成的过程调用的数目. 同样, 如果" (C "|n|")
         "是负的, 那么进程就倒着运行.")
   (SSec "5.1.2" "PLANNER函数形式")
   (P "PLANNER中的函数形式为" (C "FUNCTION") "和" (C "ACTOR") ". 语义上唯一的变化在于PLANNER的函数形式能够处理模式导向的调用.")
   (P "以下的例子说明了函数形式的句法. 下面定义的函数" (C "AMONG") "是一个普遍有用的PLANNER函数. "
      (C "AMONG") "所做的是相继返回作为其参数给出的结构的各个元素. 例如, " (C "<among [E A]>") "返回" (C "E")
      "作为它的值. 但是, 如果一个简单失败回溯到它, 那么它就返回" (C "A")
      "作为它的值并继续计算. 但是, 如果又有另一个简单失败回溯, 那么它就允许这个失败继续传播而穿过函数" (C "AMONG") ". 函数"
      (C "AMONG") "在这里的特定使用方式并没有达成任何在LISP中不能轻易做到的事情. 我们给出这个例子是因为它足够简单, 可以容易地理解. "
      "要将" (C ".list") "中第一个大于" (C "5") "的元素作为值赋给标识符" (C "x") ", 一种方式是"
      (Cb "
<is
  ({?} <all <greater 5> :x> {?})
  .list>
")
      "另一种方式是" (C "<is _x <larger <among .list> 5>>") " {译注: 原文此处写作" (C "<is _x <larger 5 <among .list>>>")
      ", 与下面" (C "larger") "的定义不合, 应为笔误.}, 其中"
      (Cb "
<define among
  <function munger [list]
    <prog [first]
      <failpoint forward []
        <>
        ;\"establish a failpoint and return <>\"
        [m a?]
        ;\"on backtracking let m be the message and a? be true if
          the failure will propagate through\"
        <cond
          [<not? <is? .m <>>>
           ;\"if the message is not <>
             then restart the failure\"]
          [<is? .m <>>
           ;\"the message is <>\"
           <restore .forward>
           ;\"start going forward again
             with the failpoint restored\"]>>
      <cond
        [<empty? .list>
         ;\"if list is empty generate a
           simple failure out of among\"
         <fail <> .munger>]
        [¬\"else\"
         <_ <linear :first !:list> .list>
         ;\"set first to the first of .list and
           list to the rest of .list\"
         <.munger .first>
         ;\"exit .munger with .first\"]>>>>

<define larger
  <function [a b]
    <cond
      [<is? <greater .b> .a>
       ;\"if a is greater than b then return a\"
       .a]
      [¬\"else\"
       ;\"otherwise generate a failure with the message <>\"
       <fail <>>]>>>
")
      "因此" (C "<larger <among (2 4 6)> 5>") "的值为" (C "6") ".")
   (SSec "5.1.3" "PLANNER定理")
   (P "PLANNER允许过程由一个模式来调用, 这个模式陈述了该过程应该达成什么.")
   (P "目前这个语言之中定义了四种定理, 以满足在过程体中作出的请求:"
      (Ol (Li "后件定理, 用于满足目标. 后件定理是最为基本的, 也就是说它们可以轻易地用来模拟其他两种定理.")
          (Li "前件定理, 用于演绎出断言的结论.")
          (Li "擦除定理, 用于从某个断言不再为真这一事实演绎出结论.")
          (Li "化简定理, 用于化简表达式.")))
   (Fig fig-invocation "模式导向的调用与数据库操作. 注意: 在所有情形之下, " (C "PAT 1") "都必须匹配" (C "PAT 2") ", 调用才能成功.")
   (SSec "5.1.3.1" "后件")
   (P (Cb "
<CONSEQUENT
  -type- +activation-name+
  |declaration-specification|
  |consequent-pattern|
  -body->
")
      "求值为一个过程, 其声明" (C "|consequent-pattern|") "是一个定理的后件, 这个定理可以用来试图建立匹配模式"
      (C "|consequent-pattern|") "的目标. 这个定理是否真的成功地建立了目标取决于其体. "
      "一般来说, 一个后件类型的定理所采取的第一个动作是试图拒绝目标. "
      "为了拒绝不可能达到的目标而分析目标的推论, 其重要性我们怎么强调也不过分. "
      "即便没有检测到任何荒谬之处, 这些推论也往往正是建立目标所需要的那些陈述. 一个以原子" (C "consequent")
      "开头的定理能够得到调用的唯一方式是通过模式导向的调用:"
      (Cb "
<CALL
  [<[GOAL |goal-pattern|]>
   |recommendation|
   |state-path|]>
")
      "它试图满足目标" (C "|goal-pattern|") ", 其中" (C "|consequent-pattern|") "匹配" (C "|goal-pattern|") ", 并且后件定理在由"
      (C "|state-path|") "指定的数据库之中. 函数" (C "CONSEQUENT") "定义为:"
      (Cb "
<FUNCTION +checker+ +activation-name+
  [¬\"PATTERN\"
   [|declarations| [GOAL |consequent-pattern|]]]
  -body->
"))
   (P "以下的定理是说, 如果我们的目标是证明" (C "x") ", 并且我们已经证明了" (C "w") "蕴涵" (C "x")
      ", 那么我们就应该将证明" (C "w") "作为我们的目标."
      (Cb "
<consequent [x w] ?x
  <current [implies ?w ?x]>
  <goal .w>>
"))
   (P "以下的定理是说, 两个东西如果是同一的, 那么就是相等的."
      (Cb "<consequent [x] [= ?x ?x]>"))
   (P "有了这个后件定理, 求值以下的表达式将导致:"
      (Cb "
<prog [a]
  ;\"declare an identifier a\"
  <goal [= ?a 3]>
  ;\"a gets the value 3 since a is linked to the
    identifier x in the consequent theorem\">

<prog [a c]
  ;\"declare a and c\"
  <prog [b]
    ;\"declare b\"
    <goal [= ?a ?b]>
    ;\"a is linked to b\"
    <goal [= ?b ?c]>
    ;\"b is linked to c\">
  <goal [= ?A 3]>
  ;\"a gets the value 3 and so
    therefore c gets the value 3\">
"))
   (SSec "5.1.3.2" "前件")
   (P (Cb "
<ANTECEDENT
  +checker+
  |declaration-specification|
  |antecedent-pattern|
  -body->
")
      "求值为一个定理, 其声明" (C "|antecedent-pattern|") "是一个定理的前件, 由这个前件出发, 体可以得出结论. "
      "这个定理可以用来试图从一个匹配前件的陈述已经得到断言这一事实演绎出推论. 一个以原子" (C "antecedent")
      "开头的定理能够得到调用的唯一方式是通过模式导向的调用:"
      (Cb "
<CALL
  [<[ASSERT |assert-pattern|]>
   |recommendation|
   |state-path|]>
")
      "它从" (C "|assert-pattern|") "得出结论, 其中" (C "|assert-pattern|") "匹配" (C "|antecedent-pattern|")
      ", 前件定理满足" (C "|recommendation|") ", 并且前件定理在由" (C "|state-path|") "指定的数据库之中. 函数" (C "ANTECEDENT") "定义为:"
      (Cb "
<FUNCTION +checker+ +activation-name+
  [¬\"PATTERN\"
   [|declarations| [ASSERT |antecedent-pattern|]]]
  -body->
"))
   (P "以下的定理是说, 如果我们断言了某个具有形式" (C "[not [implies X Y]]") "的东西, 那么我们就应该演绎出" (C "X") "."
      (Cb "
<antecedent [x y]
  [not [implies _x _y]]
  <assert .x>>
"))
   (P "以下的定理是说, 如果某个具有形式" (C "[marry |x| |y|]") "的东西得到断言, 那么" (C "[bachelor |x|]") "就应该被擦除."
      (Cb "
<antecedent [x y]
  [marry _x _y]
  <erase [bachelor .x]>>
"))
   (SSec "5.1.3.3" "擦除")
   (P (Cb "
<ERASING
  -type-
  |declaration-specification|
  |erasing-pattern|
  -body->
")
      "可以用来试图从一个匹配模式" (C "|erasing-pattern|") "的陈述已经被擦除这一事实演绎出推论. 一个" (C "erasing")
      "种类的函数能够得到调用的唯一方式是通过表达式"
      (Cb "
<CALL
  [<[ERASE |erase-pattern|]>
   |recommendation|
   |state-path|]>
")
      "它表达了这样的事实, 即世界发生了一个影响到" (C "|erase-pattern|") "的变化, 其中" (C "|erase-pattern|") "匹配"
      (C "|erasing-pattern|") ". 函数" (C "ERASING") "定义为:"
      (Cb "
<FUNCTION +checker+ +activation-name+
  [¬\"PATTERN\"
   [|declarations| [ERASE |erasing-pattern|]]]
  -body->
"))
   (P "以下的定理是说, 如果某个具有形式" (C "[alive x]") "的东西被擦除, 那么" (C "[dead x]") "就应该得到断言."
      (Cb "
<erasing [x]
  [alive _x]
  <assert [dead .x]>>
"))
   (Sec "5.2" "PLANNER函数")
   (SSec "5.2.1" "数据原语")
   (P "下面给出PLANNER中的一些函数, 并附有对其目的的简要解释. 它们的使用例子紧跟在下面的原语定义之后给出. "
      "如果不尝试去理解这些例子, 那么或许就不可能理解这些原语, 因为这个语言是高度递归的. "
      "一般来说, PLANNER会记住它在所有层次上正在做的一切事情, 除非受命忘记这种信息的某个部分. "
      "当一个简单失败出现时, 语言的默认反应是回溯到它所作出的最后一个决定, 然后作出另一种选择.")
   (Proc "<CANDIDATES |kind| |pattern| |state-path|>"
         "是与" (C "|pattern|") "具有相同坐标并且在由" (C "|state-path|") "定义的局部数据库之中的" (C "|kind|") "候选. "
         (C "CANDIDATES") "是数据库的基本检索函数. 如果不想在一开始就一次性构造所有的候选, 那么候选也可以增量地生成. "
         "所检索的数据的种类可以是:"
         (Ul (Li (C "CURRENT") ", 用于断言")
             (Li (C "FUNCTION") ", 用于函数")))
   (SSec "5.2.1.1" "断言")
   (Proc "
<ASSERT!-TENTATIVE
  |statement| |rec| [¬\"PATH\" |state-path|] [¬\"ALREADY\" |already-current|]>
"
         (P "将" (C "|statement|") "放入由" (C "|state-path|") "定义的数据库之中, 并试图根据推荐" (C "|rec|")
            "得出结论. 推荐是可选的; 默认的推荐是" (C "[¬\"TRY\"]") ", 它说的是不要尝试任何定理. "
            "如果陈述已经在数据库之中, 那么" (C "|already-current|") "就会被求值. 如果" (C "|already-current|") "的值为"
            (C "¬\"REASSERT\"") ", 那么" (C "|statement|") "就在" (C "|state-path|") "的第一个元素之中得到断言. 特性" (C "¬\"reassert\"")
            "归功于Drew McDermott. 否则的话, 函数" (C "ASSERT") "导致带有性质的陈述" (C "statement") "被插入一个数据库之中, 这个数据库是" (C "|state-path|")
            "的第一个元素. 然后"
            (Cb "
<CALL
  [<[ASSERT |statement|]>
   |state-path|
   |rec|]>
")
            "被求值以从" (C "statement") "得出结论. 如果对于" (C "DRAW") "的调用最终失败, 那么" (C "|statement|") "就会从数据库之中移除. 参数"
            (C "|already-current|") "归功于Peter Bishop. 推荐是可选的. 函数" (C "ASSERT")
            "的值是一条弧, 其从包含该断言的状态出发, 并以该断言作为指示符. {译注: 原文的形式中" (C "¬\"PATH\"")
            "漏掉了后一个引号, 下面的" (C "ASSERT!-PERSISTENT") "亦然.}")
         (P (Cb "
<assert
  <put
    [subset a b]
    [difficulty trivial]>>
")
            "断言集合" (C "a") "是集合" (C "b") "的子集, 并将值" (C "trivial") "放在指示符" (C "difficulty") "之下."))
   (Proc "
<ASSERT!-PERSISTENT
  |statement| |rec| [¬\"PATH\" |state-path|] [¬\"ALREADY\" |already-current|]>
"
         "与" (C "ASSERT!-TENTATIVE") "完全相似, 除了在回溯时" (C "|statement|") "不会从" (C "|state-path|") "之中撤回.")
   (P "具有形式" (C "<CLAUSE [declarations] -alternatives->") "的表达式代表一个断言, 其中先声明变量, 后面跟着诸逻辑选项. 例如"
      (Cb "
<assert
  <clause [[<set> x y z]]
    [not [subset ?x ?y]]
    [not [subset ?y ?z]]
    [subset ?x ?z]>>
")
      "以声明式的形式断言子集关系对于集合而言是传递的. 换言之, 它等价于"
      (Cb "
<assert
  <clause [[<set> x y z]]
    [implies
      [and
        [subset ?x ?y]
        [subset ?y ?z]]
      [subset ?x ?z]]>>
"))
   (P "另一种断言是其变量会因被绑定而消耗掉的断言. 例如, 如果我们将John在某处这一断言翻译为"
      (C "<assert <closure <clause [] [at John ?x]> x>>") ", 那么" (C "<goal [at John store]>") "就会导致" (C "x")
      "被绑定到原子" (C "store") ". 此后, " (C "<goal [at John home]>") "就会失败, 因为标识符" (C "x")
      "已经在绑定到原子" (C "store") "时消耗掉了. 以上的问题是由Gene Charniak提出的.")
   (P "W. Bledsoe建议尝试证明" (C "[all a [some b [p b a]]]") "可由" (C "[some x [all y [p x y]]]") "推出这个问题."
      (Cb "
<assert <clause [y] [p [x0] ?y]>>
<prog [b]
  <goal <clause [p ?b [a0]]>>>
")
      (C "b") "得到值" (C "[x0]") ".")
   (P "表达式" (C "<clause [y] [p [x0] ?y]>") "是断言" (C "[some x [all y [p x y]]]") "的断言Skolem形式, 其中" (C "x0") "是对应于" (C "x")
      "的Skolem函数. 表达式" (C "<clause [p ?b [a0]]>") "是" (C "[all a [some b [p b a]]]") "的目标Skolem形式, 其中" (C "a0") "是对应于" (C "a")
      "的Skolem函数. 另一方面, 如果我们试图从" (C "[all a [some b [p b a]]]") "推导出" (C "[some x [all y [p x y]]]") ", 那么我们就会失败:"
      (Cb "
<assert <clause [a] [p [b0 ?a] ?a]>>
<prog [x]
  <goal <clause [p ?x [y0 ?x]]>>>
")
      "标识符" (C "x") "无法被绑定. PLANNER的多种类的" $omega "阶量词演算允许空的论域的可能性. "
      "例如, 如果我们假设所有的神 (god) 都是神祇 (deity), 那么并不能推出存在一个神是神祇. 也就是说, "
      (C "[some [in g god] [deity g]]") "并不能由" (C "[all [in g god] [deity g]]") "推出. 因此, 我们不能如此轻易地证明神的存在. 然而, "
      (C "[some [in g god] [deity g]]") "的确可由" (C "[some [in g god] [mythical g]]") "和"
      (C "[all [in g god] [implies [mythical g] [deity g]]]") "推出."
      (Cb "
<assert [mythical [g0]]>
<assert
  <clause [[<god> g]]
    [not [mythical ?g]]
    [deity ?g]>>
<prog [[<god> x]]
  <temprog []
    <assert <clause [] [not [deity ?x]]>>
    ;\"assert that there are no gods which
      have the property of being deities\"
    <prog [literal1 literal2]
      <current
        <clause
          <all
            [deity <?>]
            _literal2>
          <?>>>
      <current
        <clause
          <all
            [not [deity <?>]]
            _literal1>
          <box>>>
      <assert
        <resolve
          .literal1
          .literal2>>>
    ;\"resolve a clause which contains an element
      which matches [deity <?>] and
      a singleton clause
      whose element matches
      [not [deity <?>]] producing
      <clause [] [not [mythical ?x]]> which
      is then asserted\"
    <prog [literal1 literal2]
      <current
        <clause
          <all
            [mythical <?>]
            _literal1>
          <box>>>
      <current
        <clause
          <all
            [not [mythical <?>]]
            _literal2>
          <box>>>
      <assert
        <resolve
          .literal1
          .literal2>>>
    ;\"resolve two singleton clauses;
      one containing
      a positive instance of mythical and
      one a negative instance.
      this binds x to [g0] and produce a
      clause which is written <box>\"
    <current <box>>
    ;\"thus we have derived the null clause which
      is a contradiction\">
  <assert <clause [] [deity .x]>>>
;\"assert [deity [g0]]\"
"))
   (SSec "5.2.1.2" "擦除")
   (Proc "
<ERASE!-TENTATIVE
  |statement| |rec| [¬\"PATH\" |state-path|] [¬\"NOT-FOUND\" |not-found|]>
"
         (P "试图在数据库中的" (C "|state-path|") "里找到一个匹配" (C "|statement|") "的断言" (C "|a|") ". 如果找到了这样一个断言" (C "|a|")
            ", 那么它就被擦除, 并且"
            (Cb "
<CALL
  [<[ERASE |a|]>
   |recommendation|
   |state-path|]>
")
            "被求值以评估这个变化的影响. 如果没有找到这样的断言, 那么" (C "|not-found|")
            "就被求值. 如果这个变化陈述失败, 或者一个失败回溯到函数" (C "ERASE") ", 那么" (C "|a|")
            "就会被重新插入数据库之中, 而整个过程则以数据库中的另一个陈述重复进行. 函数" (C "ERASE")
            "的值是一条弧, 其从" (C "|state-path|") "的一个元素出发, 并以一个匹配" (C "|pattern|") "的陈述作为指示符. 读者应该小心, 不要将函数" (C "ERASE")
            "被调用以从数据库之中移除某个东西时所发生的事情与一个" (C "ASSERTION")
            "失败并因此从数据库之中移除曾经断言的东西时所发生的事情相混淆. 函数" (C "ERASE")
            "可能会尝试进行模式导向的调用以演绎出删除的推论, 而" (C "ASSERT") "则不会. 参数" (C "|not-found|") "归功于Peter Bishop.")
         (P (C "<erase [on-top-of brick1 brick2]>") "擦除" (C "brick1") "在" (C "brick2") "顶上这一事实."))
   (Proc "
<ERASE!-PERSISTENT
  |statement| |rec| [¬\"PATH\" |state-path|] [¬\"NOT-FOUND\" |not-found|]>
"
         "与函数" (C "ERASE!-TENTATIVE") "完全相似, 除了从" (C "|state-path|") "之中删除的断言在回溯时不会被重新插入.")
   (SSec "5.2.1.3" "目标")
   (Proc "<CURRENT? |pattern| |state-path|>"
         (P "测试当前在" (C "|state-path|") "之中是否有一个匹配" (C "|pattern|") "的陈述. 如果有这样一个陈述, 那么"
            (C "|pattern|") "中的标识符就会被绑定到适当的值. 如果没有这样的陈述, 那么" (C "CURRENT?") "返回假. 如果一个简单失败回溯到函数" (C "CURRENT")
            ", 那么曾被绑定的标识符就被解除绑定, 然后整个过程以数据库中的另一个陈述重复进行.")
         (P "PLANNER的设计使得判定一个匹配" (C "pattern") "的陈述是否在数据库之中所花的时间本质上独立于已经断言的无关陈述的数目. "
            "一个结构的一个坐标由某个原子, 数字或字符串处于该结构的某个位置来定义. "
            "当一个s-表达式得到断言时, PLANNER会记住在这个s-表达式之中出现的每个坐标. "
            "两个表达式在检索时只在它们具有相同坐标的程度上相似. 函数" (C "<MERGE |w| |l|>") "会将" (C "|w|") "合并到列表" (C "|l|") "之中. 考虑简单的断言"
            (C "<assert .z [¬\"path\" (.s1)]>") ", 其中" (C "s1") "绑定到一个状态而" (C "z") "绑定到" (C "¬[a [b c]]") ", 它会导致以下的变化:"
            (Cb "
<put
  <position 1 current>
  [a
   <merge
     .z
     <get a
       <position 1 current>
       (0)
       ;\"if the bucket is empty then,
         initialize it with
         an empty list\">>]>

<put
  <position 1 <position 2 current>>
  [b
   <merge
     .z
     <get b
       <position
         1
         <position 2 current>>
       (0)>>]>

<put
  <position 2 <position 2 current>>
  [c
   <merge
     .z
     <get c
       <position
         2
         <position 2 current>>
       (0)>>]>

<put .s1 [.z ¬\"asserted\"]>
"))
         (P "类存储在位置" (C "¬\"class\"") "之下的桶中. 因此, 断言" (C "<assert .w [¬\"path\" (.s1)]>") ", 其中" (C "w") "绑定到"
            (C "[nonempty <class e f>]") ", 将会导致:"
            (Cb "
<put
  <position 1 current>
  [nonempty
   <merge
     .w
     <get nonempty
       <position 1 current>
       (0)
       ;\"if the bucket is empty then,
         initialize it with
         an empty list\">>]>

<put
  <position ¬\"class\" <position 2 current>>
  [e
   <merge
     .w
     <get e
       <position
         ¬\"class\"
         <position 2 current>>
       (0)>>]>

<put
  <position ¬\"class\" <position 2 current>>
  [f
   <merge
     .w
     <get f
       <position
         ¬\"class\"
         <position 2 current>>
       (0)>>]>

<put .s1 [.w ¬\"asserted\"]>
"))
         (P "子句在其顶层是类. 例如, 子句" (C "<clause [] [not [on a b]] [on a c]>") "将会存储在" (C "[not [on a b]]") "和" (C "[on a c]")
            "的坐标之下. 在索引时, 表达式中的变量会被忽略. 因此, 两个除了变量更换之外都相同的表达式被认为是等价的. "
            "当某个坐标之下的桶超过一个阈值时, 这个桶可以通过成对地取坐标来进一步划分. "
            "我们不将陈述存储在所有可能的坐标组合之下的唯一原因是我们负担不起使用那么多的空间. "
            "将最近的断言存储在桶的前面也倾向于加快检索. 如果对于断言施加一个全序, 那么桶就可以被排序. "
            "Richard Greenblatt构造了断言上的一个巧妙的全序, 它还具有将新的断言存储在桶的前面的优点. "
            "这个全序是随着断言的作出而增量地构造出来的. 如果MATCHLESS具有高效的并行处理能力, "
            "那么检索甚至还可以更快, 因为我们会并行地对于坐标进行查找. 我们可以想象一种具有多个程序计数器的机器, "
            "其中每个程序计数器都能够中断其他程序计数器的执行. 然而, 以目前的技术来看, "
            "分时使用少数几个非常快的物理处理器似乎更为经济. 为了效率, 子句以一种特殊的方式存储. 表达式"
            (C "<CURRENT |pattern| |state-path|>") "的值是一条弧, 其从" (C "|state-path|")
            "中包含该断言的状态出发, 指示符的名字是一个匹配" (C "|pattern|") "的断言.")
         (Fig fig-worlds "树结构的世界")
         (P (Cb "
<current?
  [subset a b]
  [¬\"use\" <has [difficulty trivial]>]>
")
            "为真, 仅当已经证明了" (C "a") "是" (C "b") "的子集, 并且在指示符" (C "difficulty") "之下有值" (C "trivial") ". 我们将使用前缀运算符"
            (C "?x") "表示" (C "<GIVEN x>") ", 以代表量词演算的变量. 变量的概念与标识符的概念不同, 因为变量具有全局的作用域.")
         (P "给定:"
            (Cb "
<assert
  <put
    <clause [[<object> x] [<set> y z]]
      [subset [f ?x] ?y]
      [subset ?y ?z]>
    [difficulty hard]>>
")
            "以上的陈述是说, 对于所有的对象" (C "x") "和集合" (C* "y" "z") ", " (C "[f x]") "是" (C "y") "的子集或者" (C "y") "是" (C "z") "的子集. 求值:"
            (Cb "
<prog [[<set> w u]]
  <current
    <clause [subset _w _u] <?>>>>
")
            "其求值为"
            (Cb "
<clause
  [[<object> x]]
  [subset [f ?x] [f ?x]]>
")
            (C "w") "得到值" (C "[f ?x]") ", " (C "u") "得到值" (C "[f ?x]") "."))
   (Proc "<CURRENT |pattern| |state-path|>"
         "与" (C "CURRENT?") "完全相似, 除了如果它用尽了当前在" (C "|state-path|") "之中匹配" (C "|pattern|")
         "的对象, 那么它会产生一个简单失败而不是返回假. " (C "CURRENT") "的值是一个节点, 其为" (C "|state-path|") "中一个匹配" (C "|pattern|") "的断言的性质列表.")
   (Proc "<GOAL |goal-pattern| |rec| [¬\"PATH\" |state-path|]>"
         (P "试图根据推荐" (C "|rec|") "达到" (C "|goal-pattern|") ". 推荐是可选的; 默认的推荐是" (C "[¬\"USE\" ¬\"CURRENT\" <?>]")
            ", 它的意思是搜索数据库以查看是否有某个已经证明的东西匹配" (C "|goal-pattern|") ", 若有则使用它, 否则就尝试任何后件匹配"
            (C "|goal-pattern|") "的后件定理. {译注: 原文的形式中, 结尾的" (C ">") "之前多了一个" (C "|") ", 下面的" (C "GOAL?") "亦然.} 推荐" (C "|rec|") "必须具有以下两种形式之一:")
         (P "1: " (C "[¬\"USE\" ¬\"CURRENT\" -pats-]") " {译注: 原文此处" (C "CURRENT") "误作" (C "CURRRENT") ".} 等价于"
            (Cb "
<COND
  [<CURRENT? |goal-pattern| |state-path|>]
  [¬\"ELSE\"
   <CALL
     [<[GOAL |goal-pattern|]>
      [¬\"USE\" -pats-]
      |state-path|]>]>
"))
         (P "2: " (C "[¬\"USE1\" ¬\"CURRENT\" -pats-]") "等价于"
            (Cb "
<COND
  [<CURRENT? |goal-pattern| |state-path|>]
  [¬\"ELSE\"
   <CALL
     [<[GOAL |goal-pattern|]>
      [¬\"USE\" -pats-]
      |state-path|]>]>
"))
         (P "推荐" (C "¬\"USE1\"") "归功于Pat Winston. Alan Kay曾提议, 可以轻易地改变PLANNER的句法, 使得每个表达式都是一个目标. 这样一来, 我们就不写"
            (C "<GOAL x>") ", 而是简单地写" (C "x") ". Alan的提议具有简化语言的优点. 我们不这样做的一个原因在于, "
            "模式导向的调用要比显式给出被调用函数的名字的直接调用低效一些. 任何偏好另外那种句法的人都可以轻易地通过一个平凡的宏将所有的函数调用"
            (C "<f args>") "展开为" (C "<[f args]>") ".")
         (P "假设我们知道零是一个整数, 并且如果" $n "是一个整数, 那么" (&+ $n $1) "是一个整数. 我们想要找到一个不是零的整数" $j "."
            (Cb "
<assert [integer 0]>

<assert
  <consequent [n]
    [integer [+ ?n 1]]
    <goal [integer ?n]>>>

<prog [[<non 0> j]]
  <goal [integer ?j]>>
")
            (C "j") "得到值" (C "[+ 0 1]") "."))
   (Proc "<GOAL? |goal-pattern| |rec| [¬\"PATH\" |state-path|]>"
         "与" (C "GOAL") "完全相似, 除了如果它用尽了选项, 那么它会返回" (C "<>") "而不是回溯.")
   (Proc "<GOALS>"
         "返回当前活跃的目标的说明的一个列表作为它的值.")
   (Proc "<SUBGOAL -clauses->"
         "试图依次将每个子句的第一个元素与当前活跃的目标的列表的元素进行匹配. "
         "如果一个子句的第一个元素匹配, 那么执行就以该子句的其余元素继续下去.")))
