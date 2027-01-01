#lang racket
(provide planner_p13)
(require "planner_defs.rkt")
;blocks in oblique projection: front faces are s by s, the depth vector is (d, -d)
(define s 80)
(define d 54)
(define (front x y name)
  (list (:rect x y s s)
        (:code (+ x (/ s 2)) (+ y (/ s 2)) name #:anchor "middle" #:size 15)))
(define (top x y)
  (:path (format "M ~a ~a l ~a ~a h ~a l ~a ~a" x y d (- d) s (- d) d)))
(define (side x y)
  (:path (format "M ~a ~a l ~a ~a v ~a l ~a ~a" (+ x s) y d (- d) s (- d) d)))
(define (facts x y . str*)
  (for/list ((str str*) (i (in-naturals)))
    (:code x (+ y (* 20 i)) str)))
(define stick-2
  (apply
   diagram 300 230
   `(,@(front 40 64 "a") ,@(front 120 64 "b")
     ,(top 40 64) ,(top 120 64) ,(side 120 64)
     ,@(facts 60 166 "[block a]" "[block b]" "[glued a b]"))))
(define stick-3
  (apply
   diagram 380 290
   `(,@(front 40 64 "a") ,@(front 120 64 "b") ,@(front 200 64 "c")
     ,(top 40 64) ,(top 120 64) ,(top 200 64) ,(side 200 64)
     ,@(facts 60 166
              "[block a]" "[block b]" "[block c]"
              "[glued a b]" "[glued b c]" "[between a b c]"))))
(define not-stick
  (apply
   diagram 470 240
   `(,@(front 220 144 "a") ,@(front 300 144 "b") ,@(front 300 64 "c")
     ;the top of a is partly hidden by c
     ,(:path (format "M 220 144 l ~a ~a H 300" d (- d)))
     ,(top 300 64) ,(side 300 64) ,(side 300 144)
     ,@(facts 8 104
              "[block a]" "[block b]" "[block c]"
              "[glued a b]" "[glued b c]" "[not [between a b c]]"))))
(define planner_p13
  (list
   (SSec "7.2.2.4.3" "找到棍子的描述")
   (P "设我们有以下数据库:")
   (Cb "
[block a]
[block b]
[glued a b]
")
   (P "根据以下行动记录, 上面的数据库表示一根棍子:")
   (Cb "
<goal [stick a b]>
  <new [UNASSIGNED UNASSIGNED UNASSIGNED]
    ;\"we have three new identifiers that do not have values\"
    consequent: [stick <given UNASSIGNED a> <given UNASSIGNED b>]
    cond
      <current [glued <given a> <given b>]>
      <return t>>
")
   (P "现在设数据库是:")
   (Cb "
[block a]
[block b]
[block c]
[glued a b]
[glued b c]
[between a b c]
")
   (P "我们得到以下行动记录:")
   (Cb "
<goal [stick a c]>
  [new UNASSIGNED UNASSIGNED UNASSIGNED]
  consequent: [stick <given a> <given c>]
  cond
    <current [glued <given a> <given c>]>
    fail
  <current [block <given a>]>
  <goal [glued <value a> <_ UNASSIGNED b>]>
  <current [between <value a> <value b> <given c>]>
  <goal [stick <value b> <value c>]>
    [new UNASSIGNED UNASSIGNED UNASSIGNED]
    consequent: [stick <given b> <given c>]
    cond
      <proved [glued <given b> <given c>]>
      <return t>
")
   (Fig stick-2 "图1")
   (Fig stick-3 "图2")
   (Fig not-stick "图3")
   (P "通过变元化, 我们得到以下行动记录树:")
   (Cb "
<goal [stick u v]>
  [new x y z]
  consequent c1: [stick ?x ?z]
  <cond
    [&<goal [glued ?x ?z]>
     <.c1 t>
     ;\"exit .c1 with t\"]>
  <current [block ?x]>
  <goal [glued .x _y]>
  <current [between .x .y ?z]>
  <goal [stick .y .z]>
    [new x1 y1 z1]
    consequent c2: [stick ?x1 ?z1]
    <cond
      [&<goal [glued ?x1 ?z1]>
       <.c2 t>
       ;\"exit .c2 with t\"]>
    <current [block ?x1]>
    <goal [glued .x1 _y1]>
    <current [between .x1 .y1 ?z1]>
    <goal [stick .y1 .z1]>
")
   (P "通过将不可区分的节点等同起来, 我们得到以下后件定理, 它就是棍子的描述.")
   (Cb "
<define stick-description
  <consequent c
    [x y z]
    [stick ?x ?z]
    <cond
      [&<goal [glued ?x ?z]>
       <.c t>
       ;\"exit .c with t\"]>
    <current [block ?x]>
    <goal [glued .x _y]>
    <current [between .x .y ?z]>
    <goal [stick .y .z]>>>
")
   (SSec "7.2.2.4.4" "迭代地求Fibonacci数")
   (P "有时可以通过过程抽象来提高一个过程的效率. 例如, 考虑下面定义的图式" (C "f") "的行动记录.")
   (Cb "
<define f
  <function [n]
    <cond
      [<or <P .n> <P <S .n>>>
       <ONE>]
      [¬\"else\"
       <A <f <S .n>>
          <f <S <S .n>>>>]>>>
")
   (P "我们将使用这样的缩写: " (C "<f¬0 x>") "是" (C "x") ", 而" (C "<f¬n+1 x>") "是" (C "<f <f¬n x>>")
      ", 其中" (C "f") "是一个函数. 因此, " (C "<f¬2 x>") "是" (C "<f <f x>>")
      ". 上面的图式的行动记录是:")
   (Cb "
if <or <P <S¬0 n>> <P <S¬1 n>>>
  then <ONE>
  else
    <A
      if <or <P <S¬1 n>> <P <S¬2 n>>>
        then <ONE>
        else
          <A
            if <or <P <S¬2 n>> <P <S¬3 n>>>
              then <ONE>
              else...
            if <or <P <S¬3 n>> <P <S¬4 n>>>
              then <ONE>
              else...>
      if <or <P <S¬2 n>> <P <S¬3 n>>>
        then <ONE>
        else
          <A
            if <or <P <S¬3 n>> <P <S¬4 n>>>
              then <ONE>
              else...
            if <or <P <S¬4 n>> <P <S¬5 n>>>
              then <ONE>
              else...>>
")
   (P "通过过程抽象, 我们可以得到一个等价于" (C "f") "的函数" (C "f1")
      ". 这个函数是通过将行动记录树中某些不在同一分支上的节点等同起来而得到的. "
      "{译注: 下面的代码中这个函数仍然命名为" (C "f") ", 而没有写作" (C "f1") ".}")
   (Cb "
<define f
  <function out [n]
    <cond
      [<or <P .n> <P <S .n>>>
       <.out <ONE> <ONE>>]
      [¬\"else\"
       <call
         <f <S .n>>
         <function [down1 down2]
           <.out
             <A .down1 .down2>
             .down1>>>]>>>
")
   (P "另一种方法是使用递归图式的一些理论. 上面定义的函数" (C "f") "在图式上等价于下面定义的函数" (C "ff") ".")
   (Cb "
<define ff
  <function ff [n]
    <for [[x 0] [y 0]]
         [[¬\"test\" <P .n> <.ff .x> ;\"exit .ff with .x\"]
          [¬\"step\" <_ :n <S .n>>]]
      <_ [:x :y] <tuple <A .x .y> .x>>
      ;\"the previous statement is just a tricky way to
        simultaneously accomplish <_ :x <A .x .y>>
        and <_ :y .x>\">>>
")
   (P "注意到第" $n "个Fibonacci数" (C "<fib n>") "可以定义如下.")
   (Cb "
<define fib
  <function [n]
    <cond
      [<or <is? 1 .n> <is? 2 .n>>
       1]
      [¬\"else\"
       <+ <fib <- .n 1>>
          <fib <- .n 2>>>]>>>
")
   (P "{译注: 原文的最后一行写作" (C "<+ <fib <- .n 1>> <- .n 2>>") ", 漏掉了第二个" (C "fib") ", 应为笔误.}")
   (P "使用这样的解释, 即" (C "<ONE>") "是" $1 ", " (C "<P x>") "测试" (C "x") "是否为" $1 ", 而"
      (C "A") "是加法, 我们看到函数" (C "fib") "可以迭代地重写.")
   (P "过程抽象的过程非常像一种推广形式的编译. 编译版本与解释版本之间的关系可以非常微妙. "
      "在经典的编译器中, 这种关系要直接得多. 每当语言的解释器改变时, 编译器也必须改变. "
      "事实上, 解释器和编译器是本质上同一个程序的两种模式: 一个解释器-编译器. "
      "在编译模式下, 它会真正为源代码产生编译后的代码; 在解释模式下, 它会采取与编译模式下将产生的编译后的代码相对应的动作. "
      "解释器-编译器可以用MATCHLESS编写, 使得在编译模式下MATCHLESS骨架以编译后的代码为值. "
      "解释器-编译器的一个问题在于它们苦于双重解释的低效. 在解释模式下, 解释器-编译器并不直接解释表达式, "
      "而是解释那些在编译模式下将产生代码的骨架. 这个问题可以通过为解释模式编译解释器-编译器来解决. "
      "我们想要尝试以一种更加非平凡的方式将这个想法扩展到PLANNER, 使得会创建目标来产生编译后的代码.")
   (SSec "7.2.2.4.5" "定义一个数据类型")
   (P "对于演员, 我们可以沿着同样的路线来对行动记录进行过程抽象. 例如, 如果我们得到以下的演员行动记录")
   (Cb "
[<when
   [[ ]]
   [<atomic>]
   [<when
      [[ ]]
      [<atomic>]
      [<when
         [[ ]]
         [<atomic>]>]>
    {when
      [[ ]]
      [<atomic>]
      [<when
         [[ ]]
         [<atomic>]
         [<when
            [[ ]]>
          {when
            [[ ]]
            [<atomic>]}]>]}]>]
")
   (P "那么通过将等价的节点等同起来, 我们就得到演员" (C "expr") ", 其中")
   (Cb "
<define expr
  <actor [ ]
    <when
      [[ ]]
      [<atomic>]
      [[<expr> {expr}]]>>>
")
   (P "{译注: 原文的最后一行写作" (C "{[<expr> {expr}]]>>>") ", 开头的" (C "{") "应为" (C "[") "之误.}")
   (P "Goodstein有许多关于递归程序性质的归纳证明. John McCarthy是最早推广使用递归归纳来证明程序性质的人之一. "
      "进行递归归纳最容易的方法是为每个递归方程至少提供一个谓词. "
      "Robert Floyd提议将一阶量词演算中的谓词附加到流程图的边上, 以便为程序性质的证明提供子目标. "
      "一般来说, 我们更愿意以更加构造性的方式进行, 并用PLANNER而不是某种形式的量词演算来编写意图. "
      "寻找一阶逻辑中一个句子的直觉主义证明, 与寻找一个实现该公式的递归函数是同一个问题. "
      "既然PLANNER的逻辑系统是非常构造性的, 一个PLANNER定理的证明就蕴涵着能够写出这样的过程, "
      "其计算目标中的标识符由于目标得到确立而取得的值. "
      "意图是朝着构造进程执行于其中的环境的模型所迈出的第一步. 我们需要发展出增强意图的表达力的好方法. "
      "目前, 计算的模型必须由正在执行的进程之内的意图来表达, 这使得我们难以获得进程执行的模型的全局视图. "
      "我们最感兴趣的意图的应用, 是用它们来提供子目标, 以使我们能够推导出其中带有循环的PLANNER定理. "
      "我们称一个意图" (C "i") (Em "刻画") "一个函数" (C "f") ", 如果每当" (C "<f x>") "收敛时, "
      (C "<equal <f x> y>") "当且仅当" (C "<i x y>") "为真. "
      "很久以前, John McCarthy和其他人提议通过一劳永逸地证明过程是正确的来解决调试问题. "
      "McCarthy和他的学生使用归纳证明了某些编译器是正确的. "
      "实现这一提议的最重要的实际困难在于, 对于许多用高级语言编写的函数" (C "f") ", 似乎所有刻画" (C "f")
      "的意图都至少与" (C "f") "一样长, 因为判断" (C "<f x>") "的值正确与否的唯一方法就是将一个等价的计算从头再做一遍. "
      "这样的函数的一个好例子是LISP中的" (C "eval") ". 函数" (C "eval")
      "是没有简单的声明式输入输出刻画的函数的一个极端例子. "
      "自动程序编写中的一个真正的挑战, 是从答案的导数必须等价于输入这一判据出发, 开发出一个符号积分例程. "
      "构造这样一个例程的一种方法, 是利用Risch的一些结果, 它们是关于积分的形式作为被积函数的形式的函数必定是怎样的. "
      "{译注: 原文此处写作the form of the integrand as a function of the form of the integrand, 前一个integrand应为integral之误.} "
      "就阶乘函数而言, 有两种显然的方法来计算这个函数: 使用递归或者使用循环. "
      "在其他情况下, 如何找到一个充分不同的等价程序就不那么显然了. "
      "我们称一个意图" (C "i") "由一个函数" (C "f") (Em "蕴涵") ", 如果每当" (C "<f x>") "收敛时, 若"
      (C "<equal <f x> y>") ", 则" (C "<i x y>") "为真. "
      "当我们只对函数的某个性质感兴趣, 而不想费力去完全刻画它时, 被蕴涵的意图是有用的. "
      "例如, 我们可能并不关心一个确定如何堆叠立方体的函数是否总是将红色的立方体放在它试图建造的塔的底部. "
      "或者, 我们可能有兴趣证明一个分时系统的调度程序在其向用户分配时间方面通过了某种公平性测试. "
      "被蕴涵的意图的另一个潜在用途, 是提供子目标来证明一个在并行计算中使用加锁和解锁以及不受限制地使用赋值的给定函数确实是确定性的.")
   (P "一个更严重的问题是, 我们常常无法发展出合理的被蕴涵的总体意图. 考虑尝试为一个国际象棋程序编写意图. "
      "我们可以要求该程序下的棋是合规则的, 但这是最不重要的考虑. 我们如何才能写出大意为该程序应该下出好棋的意图呢? "
      "有一个完全平凡的程序, 给定充足的时间和存储, 它会下出完美的棋. 然而, 所需的时间和存储的量是极其不切实际的. "
      "有人可能会相信, 编写总体意图的问题只困扰博弈程序. 然而, 在尝试为机器人编写总体意图时也会出现同样的问题. "
      "我们可以详细地规定机器人应该能够执行的有限多个基本过程. "
      "在给定的情形之下, 可能存在某种隐晦的方式使得这些过程相互作用, 从而为某个问题提供解答. "
      "然而, 因为机器人没有解决一个非常困难的问题就去责怪它, 这并不公平. 因此, 我们又一次在编写现实的总体意图上遇到了问题.")
   (SSec "7.2.3" "通过推导罐装循环的体来教授过程")
   (P "如果控制结构的类型是先验地已知的, 那么函数的其余部分常常可以被推导出来. "
      "所需的控制结构常常是一种非常常用的循环, 例如MATCHLESS中的" (C "FOR") "循环, 列表的树结构上的递归, 或者PLANNER中诸如"
      (C* "TRY" "FIND") "或" (C "EXHAUST") "这样的循环之一. 我们将把诸如以上这样的循环称为" (Q "罐装")
      "循环, 因为当我们需要为一个例程找一个控制结构时, 常常会将它们取出来整个地使用. "
      "使用罐装循环的方法正是Kleene为直觉主义逻辑的构造性实现函数所使用的方法. 设我们知道关于谓词"
      (C "[REVERSE? x y]") "的以下定理, 该谓词的意思是" (C "y") "是" (C "x") "的反转. 例如, "
      (C "[reverse? aa aa]") "和" (C "[reverse? [1 2 [3 4]] [[3 4] 2 1]]") "为真. 和之前一样, "
      (C "'") "用于抑制调用, 而单子 (monad) 被定义为原子, 数, " (C "[ ]") "或者" (C "[ ]")
      ". {译注: 原文此处两次写出" (C "[ ]") ", 其中之一可能本应是另一种括号.} 下面使用的函数" (C "IDENTITY") "是恒等函数.")
   (Cb "
<define th69
  <consequent
    [a b c]
    [reverse? ?a ?b]
    <cond
      [<hasval? a>
       <cond
         [&<goal !'<monad? .a>>
          ;\"if a is a monad then b should be equal to a\"
          <goal !'<is? .a ?b>>]
         [¬\"else\"
          <goal !'<not !'<monad? .a>>>
          <goal [reverse? !'<rest .a> _c]>
          ;\"otherwise let c be the reverse of the rest of a\"
          <goal !'<is? ['{identity .c} !'<1 .a>] ?b>>]>]
      [¬\"else\" <fail>]>>>
")
   (P "我们想要找到一个函数" (C "reverse") "使得" (C "[reverse? x [reverse x]]")
      "总为真. 上面的定理提示我们尝试使用列表上的线性归纳作为控制结构. 应用于函数" (C "reverse") "的线性归纳的图式是:")
   (Cb "
<define reverse
  <function [x]
    !'<cond
        [!'<monad? .x>
         <temprog [Y]
           <assert !'<monad? .x>>
           <goal [reverse? .x _Y]>
           ;\"find a Y which is the reverse of the monad
             x and return it as value\"
           .Y>]
        [¬\"else\"
         <temprog [Y]
           <assert !'<not !'<monad? .x>>>
           <assert [reverse?
                     !'<rest .x>
                     !'<reverse !'<rest .x>>]>
           <goal [reverse? .x _Y]>
           .Y>]>>>
")
   (P "上面的表达式求值为以下定义:")
   (Cb "
<define reverse
  <function [x]
    <cond
      [<monad? .x>
       .x]
      [¬\"else\"
       [{identity <reverse <rest .x>>}
        <1 .x>]]>>>
")
   (SSec "7.2.4" "各种方法的比较")
   (P "从表面上看, 关于通过告知来教授过程并没有太多可说的. 应该自顶向下地教授过程, 还是应该首先教授原语, 这并不总是清楚的. "
      "然而, 这种方法的基本要点是简单而直接的. 不幸的是, 教师并不总是知道所要教授的过程的代码. "
      "他可能正沉浸于一厢情愿的想法, 希望找到一个具有某些性质的过程. 罐装循环的方法常常适用于这样的情况. "
      "尝试使用罐装循环的方法有这样的问题, 即必须假设控制结构. 常常非常难以猜测哪种控制结构会被证明是合适的. "
      "另外, 罐装循环的方法抽象地处理问题, 而不是处理其中标识符绑定到实际值的特定例子. "
      "抽象方法的优点在于, 如果它成功了, 那么就会由过程的构造而知道它具有某些性质. "
      "另一方面, 在具体的情况下常常更容易看出该做什么. 向某人展示如何做某事常常比告诉他如何做更加容易. "
      "部分原因在于必要的描述性语言还没有得到充分的发展, 所以我们使用" (Q "肢体语言")
      ". 过程抽象的方法是将若干具体的情况合并成一个假设的一般过程. 然后, 必须通过单独的论证来确立这个一般过程的性质. "
      "如果例子的行动记录是由诸如PLANNER这样的面向目标的语言产生的, 那么沿着行动记录就会有一些点, 在这些点处已知某些谓词为真. "
      "这些谓词表达了某个目标在该点处被确立为真这一事实. "
      "常常可以通过数学归纳表明, 当抽象出来的过程经过这些点时, 其中相应的性质总为真. "
      "以这种方式, 问题求解器可以拥有其问题求解过程的一个部分模型. 这些模型可以用PLANNER自然地表达. "
      "另外, 过程抽象的方法还有这样的优点, 即不必事先假设控制结构. "
      "问题求解器常常会具备求解某一类问题中任何一个问题的基本问题求解能力. 但是, 他不会知道自己具有这种能力. "
      "编写一个可以表明能够求解这类问题的过程, 使得问题求解器能够在其之前工作的基础上自举. "
      "过程抽象本身就是过程嵌入原理的进一步证据. 要将这个原理作为一个研究纲领来实行, 需要一种高层次的面向目标的形式系统. "
      "PLANNER以及我们对这个语言所作的一些润饰, 是朝着实现过程嵌入原理所迈出的最初几步.")
   (Sec "7.3" "当前的问题与未来的工作")
   (P "目前我们有处理程序中以下几种" (Q "bug") "或" (Q "局部改变") "的机制:")
   (P (B "节点的错误等同") ": 如果行动记录的两个节点被错误地等同为相同的, 那么这个错误可以根据区分这两个节点的新的行动记录来纠正.")
   (P (B "变元化") ": 可以通过将过程的一些常量变为变量来使过程更加一般.")
   (P (B "补丁") ": 有时可以通过将新的意图引入现有的例程来将其转换为想要的过程. "
      "补丁由新的意图在其所处的环境中被INTENDER求值时所生成的代码产生. "
      "当然, 在普通的意图无法得到验证的地方, 就要怀疑有bug.")
   (P "我们需要找到改进现有机制的方法, 并找到处理其他种类的bug和局部改变的方法. "
      "另外, 过程抽象必须加以推广, 以接受更高层次的行动记录, 并在进行抽象时更好地利用现有的过程性知识.")
   ))
